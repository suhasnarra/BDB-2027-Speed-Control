# Where a route breaks: splits a rep into stem, break, exit and after, for the interactive tool and the play video.
# A turn is a run of frames turning faster than w_settle in one direction, never measured across a plant. The cut is the
# route's largest turn toward its own side. The break runs from the start of the cut, or the slowdown before it, to the
# slowest point; the exit is the first acceleration out of it.
suppressMessages(library(dplyr))
FIELD_WIDTH <- 160 / 3   # yards; the sidelines are y = 0 and y = FIELD_WIDTH

CUT_RULES <- list(
  w_settle = 25,           # deg/s: below this = going straight
  turn_frac = 0.4,         # cut onset where s x |turn rate| climbs above this x its peak
  min_turn = 20,           # deg: smaller turns are drift
  max_turn = 135,          # deg: larger turns are turn-backs, excluded
  plant_speed = 1.0,       # yd/s: slower = planted (heading undefined)
  plant_flip = 90,         # deg: heading flip across a plant that makes it a reverse
  gap_frames = 2,          # merge same-direction turning runs split by up to this many frames
  valley_frac = 0.5,       # split a run at a turn-rate valley below this x the smaller peak
  plateau_frac = 0.3,      # split a > max_turn run where the turn rate settles below this x its peak
  min_peak_sep = 4,        # frames between peaks / on a plateau for a split
  min_dist = 0.5,          # yd from the start before a cut can count
  accel_end_frac = 0.25,
  min_exit_frames = 5,  
  min_heading_speed = 1 
)

# The side each drill breaks to, from the receiver's view
ROUTE_SIDE <- c(SLOT_SAIL_ROUTE_RIGHT = "right", SPEED_OUT_ROUTE_LEFT = "left", POST_CORNER_ROUTE_RIGHT = "right")
MIN_CUT_ANGLE <- 10   # deg: a smaller cut, or one to the wrong side, is noise

roll_mean <- function(x, k = 3) {
  if (length(x) < 2) return(x)
  zoo::rollapply(x, width = k, FUN = mean, partial = TRUE, align = "center", na.rm = TRUE)
}

# central difference (one-sided at the ends)
cdiff <- function(x, t) {
  n <- length(x)
  if (n < 2) return(rep(0, n))
  i_lo <- c(1, seq_len(n - 2), n - 1)
  i_hi <- c(2, seq_len(n - 2) + 2, n)
  (x[i_hi] - x[i_lo]) / (t[i_hi] - t[i_lo])
}

#' Smoothed path, speed, tangential acceleration and distance of each rep (rows with dx, dy, t_rel, s).
add_route_features <- function(d, k = 3) {
  d %>% group_by(event_id) %>% arrange(t_rel, .by_group = TRUE) %>%
    mutate(dx_s = roll_mean(dx, k), dy_s = roll_mean(dy, k), s_smooth = roll_mean(s, k), a_tan = roll_mean(cdiff(s_smooth, t_rel), k),
           dist = c(0, cumsum(sqrt(diff(dx_s)^2 + diff(dy_s)^2)))) %>% ungroup()
}

#' Last exit frame: where acceleration falls below accel_end_frac of its peak, at least min_exit_frames long.
exit_end_index <- function(a_tan, from, lim, accel_end_frac = 0.25, min_exit_frames = 5) {
  if (from > lim) return(lim)
  seg <- from:lim
  ap  <- which.max(a_tan[seg])
  end <- if (a_tan[seg][ap] <= 0) from else {
    j <- which(seq_along(seg) > ap & a_tan[seg] < accel_end_frac * a_tan[seg][ap])[1]
    if (is.na(j)) lim else seg[j] - 1L
  }
  min(lim, max(end, from + min_exit_frames - 1L))
}

# Drop the stance before the first movement.
trim_stance <- function(raw, group_col = "event_id", min_start_speed = 1.0) {
  raw %>% group_by(across(all_of(group_col))) %>% arrange(time, .by_group = TRUE) %>%
    mutate(first_move = which(s >= min_start_speed)[1]) %>%
    filter(!is.na(first_move), row_number() >= pmax(1, first_move - 2)) %>%
    ungroup() %>% select(-first_move)
}

# Rotate each rep so its first `ref_dist` yards point along +x. Rotation only,
# never mirroring, so + heading change = left turn and - = right turn.
rotate_reps <- function(raw, group_col = "event_id", ref_dist = 3) {
  raw %>%
    group_by(across(all_of(group_col))) %>% arrange(time, .by_group = TRUE) %>%
    mutate(t_rel = as.numeric(difftime(time, first(time), units = "secs")),
           d_tmp = sqrt((x - x[1])^2 + (y - y[1])^2),
           k_tmp = coalesce(which(d_tmp >= ref_dist)[1], n()),
           a_tmp = -atan2(y[k_tmp] - y[1], x[k_tmp] - x[1]),
           dx = (x - x[1]) * cos(a_tmp) - (y - y[1]) * sin(a_tmp),
           dy = (x - x[1]) * sin(a_tmp) + (y - y[1]) * cos(a_tmp)) %>%
    ungroup() %>% select(-d_tmp, -k_tmp, -a_tmp)
}

# heading change between consecutive frames (deg, + = left), zero while slow
heading_steps <- function(d, r = CUT_RULES) {
  h <- atan2(cdiff(d$dy_s, d$t_rel), cdiff(d$dx_s, d$t_rel)) * 180 / pi
  dh <- c(0, ((diff(h) + 180) %% 360) - 180)
  moving <- d$s_smooth >= r$min_heading_speed & c(TRUE, d$s_smooth[-nrow(d)] >= r$min_heading_speed)
  ifelse(moving, dh, 0)
}

# split one run (indices) at turn-rate valleys between clear peaks
split_valleys <- function(idx, wabs, r = CUT_RULES) {
  if (length(idx) < 2 * r$min_peak_sep) return(list(idx))
  v <- wabs[idx]; n <- length(v)
  pk <- which(v >= c(-Inf, v[-n]) & v >= c(v[-1], -Inf))
  pk <- pk[!duplicated(cumsum(c(1, diff(pk) > 1)))]          # one peak per plateau
  if (length(pk) < 2) return(list(idx))
  # keep only peaks separated by a real valley; split at the deepest valley first
  best <- NULL; best_ratio <- Inf
  for (i in seq_len(length(pk) - 1)) for (j in (i + 1):length(pk)) {
    if (pk[j] - pk[i] < r$min_peak_sep) next
    m <- pk[i] - 1 + which.min(v[pk[i]:pk[j]])
    ratio <- v[m] / min(v[pk[i]], v[pk[j]])
    if (ratio < best_ratio) { best_ratio <- ratio; best <- m }
  }
  if (is.null(best) || best_ratio >= r$valley_frac) return(list(idx))
  c(split_valleys(idx[1:best], wabs, r), split_valleys(idx[(best + 1):n], wabs, r))
}

# A turn-back that flows straight into a steady bend (a tight wrap into a second cut) has no valley: the turn rate drops from its peak onto a
# plateau. Split where |turn rate| falls below plateau_frac x the peak and stays
# there for min_peak_sep frames (and the same before the peak). Used only on
# runs over max_turn, so ordinary cuts are never split.
split_plateau <- function(idx, wabs, r = CUT_RULES) {
  v <- wabs[idx]; n <- length(v); p <- which.max(v); lim <- r$plateau_frac * v[p]
  low <- v < lim; k <- r$min_peak_sep
  after <- which(seq_len(n) > p & low)
  after <- after[vapply(after, function(j) j + k - 1 <= n && all(low[j:(j + k - 1)]), logical(1))]
  before <- which(seq_len(n) < p & low)
  before <- before[vapply(before, function(j) j - k + 1 >= 1 && all(low[(j - k + 1):j]), logical(1))]
  cuts <- c(if (length(before)) max(before), if (length(after)) min(after) - 1L)
  if (!length(cuts)) return(list(idx))
  bounds <- sort(unique(c(0L, cuts, n)))
  lapply(seq_len(length(bounds) - 1), function(i) idx[(bounds[i] + 1):bounds[i + 1]])
}

#' All turns in one rep (rows sorted by t_rel). Returns one row per turn: on,
#' off, apex, angle (deg, + = left), plant, cut, reason, side.
find_turns <- function(d, r = CUT_RULES) {
  n <- nrow(d); s <- d$s_smooth
  dh <- heading_steps(d, r); dt <- median(diff(d$t_rel)); w <- dh / dt
  out <- list()
  # 1. plants
  slow <- s < r$plant_speed
  if (any(slow)) {
    rl <- rle(slow); e <- cumsum(rl$lengths); b <- e - rl$lengths + 1
    for (k in which(rl$values)) {
      if (b[k] == 1 || e[k] == n) next
      before <- max(1, b[k] - 3):(b[k] - 1); after <- (e[k] + 1):min(n, e[k] + 3)
      hb <- atan2(sum(sin(atan2(cdiff(d$dy_s, d$t_rel), cdiff(d$dx_s, d$t_rel))[before])), sum(cos(atan2(cdiff(d$dy_s, d$t_rel), cdiff(d$dx_s, d$t_rel))[before])))
      ha <- atan2(sum(sin(atan2(cdiff(d$dy_s, d$t_rel), cdiff(d$dx_s, d$t_rel))[after])), sum(cos(atan2(cdiff(d$dy_s, d$t_rel), cdiff(d$dx_s, d$t_rel))[after])))
      flip <- ((ha - hb) * 180 / pi + 180) %% 360 - 180
      if (abs(flip) >= r$plant_flip)
        out[[length(out) + 1]] <- tibble(on = b[k], off = e[k], apex = b[k] - 1L + which.min(s[b[k]:e[k]]),
                                         angle = flip, plant = TRUE, turn_back = FALSE)
    }
  }
  # 2-3. turning runs between plants, split at valleys
  sgn <- ifelse(w > r$w_settle, 1L, ifelse(w < -r$w_settle, -1L, 0L))
  rl <- rle(sgn); e <- cumsum(rl$lengths); b <- e - rl$lengths + 1
  runs <- tibble(on = b, off = e, sgn = rl$values) %>% filter(sgn != 0)
  if (nrow(runs) > 1) {          # merge same-sign runs with short gaps and no plant between
    m <- runs[1, ]
    for (i in 2:nrow(runs)) {
      j <- nrow(m); gap <- (m$off[j] + 1):(runs$on[i] - 1)
      if (runs$sgn[i] == m$sgn[j] && runs$on[i] - m$off[j] - 1 <= r$gap_frames && !any(slow[gap]))
        m$off[j] <- runs$off[i] else m <- bind_rows(m, runs[i, ])
    }
    runs <- m
  }
  # a run over max_turn is a turn-back: split off any steady bend before / after
  # it (split_plateau); the piece holding the peak turn rate stays the turn-back
  # whatever its own angle. Everything else is split at valleys.
  pieces <- list(); tb <- logical(0)
  for (i in seq_len(nrow(runs))) {
    idx0 <- runs$on[i]:runs$off[i]
    if (abs(sum(dh[idx0])) > r$max_turn) {
      pk <- idx0[which.max(abs(w[idx0]))]
      for (p in split_plateau(idx0, abs(w), r)) {
        if (pk %in% p) { pieces <- c(pieces, list(p)); tb <- c(tb, TRUE) }
        else for (q in split_valleys(p, abs(w), r)) { pieces <- c(pieces, list(q)); tb <- c(tb, FALSE) }
      }
    } else for (q in split_valleys(idx0, abs(w), r)) { pieces <- c(pieces, list(q)); tb <- c(tb, FALSE) }
  }
  for (k in seq_along(pieces)) {
    idx <- pieces[[k]]; ang <- sum(dh[idx])
    if (abs(ang) < r$min_turn && !tb[k]) next
    out[[length(out) + 1]] <- tibble(on = min(idx), off = max(idx),
                                     apex = min(idx) - 1L + which.max((s * abs(w))[idx]),
                                     angle = ang, plant = FALSE, turn_back = tb[k])
  }
  if (!length(out)) return(tibble())
  bind_rows(out) %>% arrange(on) %>%
    mutate(turn_back = coalesce(turn_back, FALSE), dist_at_on = d$dist[on],
           cut = !plant & !turn_back & abs(angle) <= r$max_turn & dist_at_on >= r$min_dist,
           reason = case_when(plant ~ "plant-and-reverse", turn_back | abs(angle) > r$max_turn ~ "turn-back (> 135 deg)",
                              dist_at_on < r$min_dist ~ "release footwork", TRUE ~ "cut"),
           side = ifelse(angle > 0, "left", "right"))
}

#' Break / exit frames of one cut, from the size of |turn|,
#' bounded by the previous turn's end and the next turn's start.
cut_phases <- function(d, cut, prev_off, next_on, r = CUT_RULES) {
  n <- nrow(d); s <- d$s_smooth; a <- d$a_tan
  w <- abs(heading_steps(d, r)) / median(diff(d$t_rel)); an <- s * w * pi / 180
  apex <- cut$apex; thr <- r$turn_frac * an[apex]
  cutting <- an >= thr & w > r$w_settle
  lo <- max(prev_off + 1L, cut$on - 10L, 1L); hi <- min(n, next_on - 1L)
  low_before <- which(!cutting[lo:apex])
  turn_on <- if (length(low_before)) lo - 1L + max(low_before) + 1L else lo
  pre <- if (apex - 1 > lo) (lo + 1):(apex - 1) else integer(0)
  pk <- pre[s[pre] >= s[pre - 1] & s[pre] >= s[pre + 1]]
  decel_on <- if (length(pk)) max(pk) + 1L else Inf
  c1 <- max(lo, min(turn_on, decel_on, cut$on))
  post <- if (apex < hi) (apex + 1):hi else integer(0)
  done <- post[!cutting[post] & a[post] > 0]
  c2 <- max(cut$off, if (length(done)) done[1] - 1L else hi)
  c2 <- min(c2, hi)
  ex_end <- if (c2 < hi) exit_end_index(a, c2 + 1L, hi, r$accel_end_frac, r$min_exit_frames) else c2
  list(break_idx = c1:c2, exit_idx = if (ex_end > c2) (c2 + 1):ex_end else integer(0))
}

#' First acceleration out of a break: starts at `from`, ends when that
#' acceleration fades (a_tan below accel_end_frac x its FIRST peak), at least
#' min_exit_frames, never past `hi`. A later burst is not part of the exit.
first_accel_exit <- function(a, from, hi, r = CUT_RULES) {
  if (from > hi) return(integer(0))
  post <- from:hi
  pk <- post[which(a[post] >= c(a[post][-1], -Inf) & a[post] > 0)[1]]
  end <- if (is.na(pk)) from else {
    j <- post[post > pk & a[post] < r$accel_end_frac * a[pk]][1]
    if (is.na(j)) hi else j - 1L
  }
  from:min(hi, max(end, from + r$min_exit_frames - 1L))
}

#' The general rule : the break runs from the cut onset or
#' slowdown (whichever is first) to the slowest point, where the receiver
#' switches from slowing to speeding up; the exit is the first acceleration out
#' of it. If he never slows (no switch), the break ends at the turn's apex.
#' 
cut_phases_trough <- function(d, cut, prev_off, next_on, r = CUT_RULES, c1 = NULL) {
  n <- nrow(d); a <- d$a_tan
  if (is.null(c1)) c1 <- cut_phases(d, cut, prev_off, next_on, r)$break_idx[1]
  hi <- min(n, next_on - 1L)
  i <- c1:max(c1, min(hi - 1L, cut$off + 5L))
  sw <- i[a[i] <= 0 & a[pmin(i + 1L, n)] > 0]
  c2 <- if (length(sw)) sw[1] else cut$apex
  c2 <- min(max(c2, c1 + 1L), hi)
  list(break_idx = c1:c2, exit_idx = if (c2 < hi) first_accel_exit(a, c2 + 1L, hi, r) else integer(0))
}

PHASES <- c("stem", "break", "exit", "extra")

# signed heading change (deg, + = left) over a set of frames, from positions
path_turn <- function(x, y) {
  h <- atan2(diff(y), diff(x)); h <- h[is.finite(h)]
  if (length(h) < 3) return(NA_real_)
  sum(((diff(h) + pi) %% (2 * pi)) - pi) * 180 / pi
}

# finish a rep: phase factor, keep flag, cut angle / side per kept cut
label_rep <- function(g, ph, cut_id) {
  g$phase <- factor(ph, levels = PHASES); g$cut_id <- cut_id; g$keep <- cut_id > 0
  ang <- tapply(seq_len(nrow(g)), cut_id, function(i) path_turn(g$dx[i], g$dy[i]))
  g$cut_angle <- ifelse(g$keep, ang[as.character(cut_id)], NA_real_)
  g$cut_side <- ifelse(g$keep, ifelse(g$cut_angle > 0, "left", "right"), NA_character_)
  g
}

#' Label every frame of each rep: phase = stem / break / exit / extra (after the exit).
segment_route_cuts <- function(raw, r = CUT_RULES, sides = ROUTE_SIDE) {
  feat <- raw %>% trim_stance() %>% rotate_reps() %>% add_route_features()
  bind_rows(lapply(split(feat, feat$event_id), function(g) {
    g <- g %>% arrange(t_rel); n <- nrow(g); side <- sides[[g$drill[1]]]
    ph <- rep("stem", n); cid <- rep(0L, n)
    tu <- if (n >= 8) find_turns(g, r) else tibble()
    ok <- if (nrow(tu)) which(tu$cut & tu$side == side) else integer(0)
    if (length(ok)) {
      k <- ok[which.max(abs(tu$angle[ok]))]
      p <- cut_phases_trough(g, tu[k, ], if (k > 1) tu$off[k - 1] else 0L, n + 1L, r)
      ph[p$break_idx] <- "break"; ph[p$exit_idx] <- "exit"
      last <- max(c(p$break_idx, p$exit_idx)); if (last < n) ph[(last + 1):n] <- "extra"
      cid[c(p$break_idx, p$exit_idx)] <- 1L
    }
    drop_noise_cut(label_rep(g, ph, cid), side)
  }))
}

#' Un-label a cut that turns less than MIN_CUT_ANGLE or to the wrong side.
drop_noise_cut <- function(g, side) {
  bad <- g$keep & (abs(g$cut_angle) < MIN_CUT_ANGLE | g$cut_side != side)
  g$phase[bad] <- "stem"; g$keep[bad] <- FALSE
  g
}

# ---- combine reps -----------------------------------------------------------------------------------

# The post-corner bends more gently, so a lower turn rate counts as turning. Its corner cut comes 11-21 yards downfield;
# past CORNER_MAX_DEPTH he is running to the ball, where a bend toward the throw can be larger than the cut.
CORNER_RULES <- modifyList(CUT_RULES, list(w_settle = 10))
CORNER_MAX_DEPTH <- 28

#' Adds phase (stem / break / exit / after) and has_cut to rep_frames() output. tracking = the same reps, untrimmed.
add_phases <- function(frames, tracking) {
  tracking <- copy(tracking)[, depth := abs(x - x[1]), by = rep_id]; corner <- tracking$drill == "POST_CORNER_ROUTE_RIGHT"
  seg <- as.data.table(bind_rows(segment_route_cuts(as_tibble(tracking[!corner])),
                                 segment_route_cuts(as_tibble(tracking[corner & depth <= CORNER_MAX_DEPTH]), CORNER_RULES)))
  seg <- seg[, .(rep_id, time, phase = fifelse(phase == "extra", "after", as.character(phase)))]
  d <- merge(frames, seg, by = c("rep_id", "time"), all.x = TRUE); setorder(d, rep_id, time)
  # frames the cut finder did not see: the stance before its first frame, the run to the ball after its last
  d[, phase := { k <- which(!is.na(phase)); fcoalesce(phase, fifelse(seq_len(.N) < k[1], "stem", "after")) }, by = rep_id]
  d[, has_cut := any(phase == "break"), by = rep_id][]
}
