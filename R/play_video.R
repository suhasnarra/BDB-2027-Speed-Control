# The play video: one NFL route split into stem / break / exit, drawn frame by frame beside the broadcast clip.

#' One player's tracking rows on one play, snap to the end of the play (the last event: out of bounds, tackle, ...),
#' with t = seconds from the snap. Events are kept so the video can mark the throw and the catch.
play_frames <- function(game, play, id, season) {
  g <- fread(data_file(sprintf("game_tracking_%d.csv", season)))[game_id == game & play_id == play & nfl_id == id]
  g[, time := as.POSIXct(time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")]
  setorder(g, time)
  ev <- which(!is.na(g$event) & g$event != "NA")
  i0 <- which(g$event == "ball_snap")[1]; i1 <- max(ev)
  g <- g[i0:i1]
  g[, t := (seq_len(.N) - 1) / HZ][]
}

#' Which way the route breaks (left / right, from the receiver's view): the sign of the heading change from the
#' first 3 yards of the stem to the last frame. + = left in rotate_reps()'s frame.
break_side <- function(f) {
  h <- atan2(diff(f$y), diff(f$x)); d <- cumsum(c(0, sqrt(diff(f$x)^2 + diff(f$y)^2)))
  h0 <- h[which(d[-1] >= 3)[1]]; h1 <- h[length(h)]
  if (((h1 - h0 + pi) %% (2 * pi)) - pi > 0) "left" else "right"
}

#' Stem / break / exit of the route. The break runs on until he is back to his top speed from before it, and the exit
#' starts there.
play_phases <- function(f, side = break_side(f)) {
  raw <- tibble(event_id = 1L, drill = "GAME", time = f$time, x = f$x, y = f$y, s = f$s)
  seg <- as.data.table(segment_route_cuts(raw, sides = c(GAME = side)))
  out <- merge(f, seg[, .(time, phase = fifelse(phase == "extra", "after", as.character(phase)))], by = "time", all.x = TRUE, sort = TRUE)
  out[, phase := { k <- which(!is.na(phase)); fcoalesce(phase, fifelse(seq_len(.N) < k[1], "stem", "after")) }]
  out <- extend_break(out)
  out[, phase := factor(phase, levels = c("stem", "break", "exit", "after"))]
  setattr(out, "side", side)
  out[]
}

#' Break runs on to the first frame where his speed is back to his top speed before the break (the stem's peak);
#' the exit then starts there and keeps its end. If he never gets back to it, the break ends where the exit did.
extend_break <- function(out) {
  b <- which(out$phase == "break"); if (!length(b)) return(out)
  top <- max(out$s[seq_len(b[1])])
  back <- which(seq_len(nrow(out)) > max(b) & out$s >= top)[1]
  ex <- which(out$phase == "exit"); last <- if (length(ex)) max(ex) else max(b)
  if (is.na(back)) back <- last + 1L
  out$phase[b[1]:(back - 1L)] <- "break"
  if (back <= last) out$phase[back:last] <- "exit"
  out
}

#' The route as the receiver sees it: down = yards downfield from the snap spot, lat = yards to the receiver's right,
#' side = the sideline he breaks toward, on the same lat scale.
route_frame <- function(p, play_direction) {
  d <- if (play_direction == "left") -1 else 1
  p[, `:=`(down = (x - x[1]) * d, lat = -(y - y[1]) * d)]
  side_y <- if (attr(p, "side") == "right") { if (d < 0) FIELD_WIDTH else 0 } else { if (d < 0) 0 else FIELD_WIDTH }
  setattr(p, "sideline", -(side_y - p$y[1]) * d)
  p[]
}

PHASE_COL <- c(stem = "#00205B", `break` = "#2a6fdb", exit = "#7FB5E6", after = "#8d897e")
PHASE_NAME <- c(stem = "Stem", `break` = "Break", exit = "Exit", after = "After the Exit")
PHASE_TEXT <- replace(PHASE_COL, c("exit", "after"), c("#3f8fce", "#6d695f"))   # text in the light colours is a shade darker
FIELD_COL <- c(grass = "#dbe3cf", line = "#ffffff", out = "#bfc4b4", bar = "#ddd5c3")

#' Time, position, speed and phase at time tt (seconds from the snap), between the tracked frames; it holds still before and after the play.
play_at <- function(p, tt) {
  tt <- min(max(tt, 0), max(p$t))
  data.table(t = tt, lat = approx(p$t, p$lat, tt)$y, down = approx(p$t, p$down, tt)$y, s = approx(p$t, p$s, tt)$y, phase = as.character(p$phase[findInterval(tt, p$t)]))
}

# 1920 x 1080: clip at the left with the speed readout under it, the curtain at the right. Boxes are x, y, w, h in pixels from the top left.
LAYOUT <- list(w = 1920, h = 1080, header = c(0, 0, 1920, 100), clip = c(24, 104, 960, 521), readout = c(24, 640, 960, 440), curtain = c(990, 100, 930, 980))

# Camera: turn = degrees the field is turned, so downfield runs up and to the right; tilt = degrees looking down (90 = straight down);
# rise = yards of wall for each yd/s.
CAMERA <- list(turn = 53, tilt = 50, rise = 1.25)

#' Field position (yards) and speed (yd/s) to screen position.
project <- function(lat, down, z = 0, cam = CAMERA) {
  a <- cam$turn * pi / 180; e <- cam$tilt * pi / 180
  data.table(px = lat * cos(a) + down * sin(a), py = (down * cos(a) - lat * sin(a)) * sin(e) + z * cam$rise * cos(e))
}

#' When each phase starts and ends (it ends where the next one starts, so the wall has no gaps).
phase_times <- function(p) p[, .(from = min(t)), by = phase][order(from)][, to := shift(from, -1, fill = max(p$t))][]

#' The field in yards: lat from x0 to the sideline, a strip out of bounds past it, down from y0 to y1.
curtain_field <- function(p, sideline) list(x0 = floor(min(p$lat)) - 3, x1 = sideline, x2 = sideline + 4, y0 = min(p$down) - 3, y1 = ceiling(max(p$down)) + 3)

#' The wall up to now, one shape per phase: along the ground, then back along the top (edge = "top").
wall_shapes <- function(past, ph) {
  shape <- function(k, from, to) {
    w <- past[t >= from & t <= to]; if (nrow(w) < 2) return(NULL)
    rbind(cbind(project(w$lat, w$down), phase = k, edge = "ground"), cbind(project(w$lat, w$down, w$s), phase = k, edge = "top")[.N:1])
  }
  rbindlist(Map(shape, as.character(ph$phase), ph$from, ph$to))
}

#' Name of each phase once reached, on the open grass beside the middle of its stretch of the route.
phase_labels <- function(p, ph, tt) {
  k <- ph[from <= tt & phase != "after"]; mid <- (k$from + k$to) / 2
  m <- project(approx(p$t, p$lat, mid)$y, approx(p$t, p$down, mid)$y)
  k[, `:=`(px = m$px + c(stem = 0.7, `break` = 0, exit = -0.7)[as.character(phase)], py = m$py - c(stem = 0.3, `break` = 1.8, exit = 0.8)[as.character(phase)], hj = c(stem = 0, `break` = 0.35, exit = 1)[as.character(phase)])]
}

#' Lines, dots and labels of the throw and the catch, once reached.
curtain_marks <- function(p, tt, throw_t, catch_t) {
  m <- data.table(t = c(throw_t, catch_t), name = c("Throw", "Catch"))[t <= tt]
  if (!nrow(m)) return(NULL)
  m[, c("lat", "down", "s") := lapply(c("lat", "down", "s"), function(k) approx(p$t, p[[k]], t)$y)]
  cbind(m, foot = project(m$lat, m$down), top = project(m$lat, m$down, m$s))
}

#' Print a ggplot into a pixel box of the current device.
print_in <- function(g, box, L = LAYOUT) {
  print(g, vp = grid::viewport(x = grid::unit(box[1] / L$w, "npc"), y = grid::unit(1 - box[2] / L$h, "npc"),
                               width = grid::unit(box[3] / L$w, "npc"), height = grid::unit(box[4] / L$h, "npc"), just = c("left", "top")))
}

#' Curtain panel at time tt. `throw_t`, `catch_t` = seconds from the snap; size = text size in points.
curtain_panel <- function(p, tt, sideline, throw_t, catch_t, size = 19) {
  f <- curtain_field(p, sideline); yards <- seq(0, f$y1, 5); ph <- phase_times(p)
  box <- function(x0, x1) project(c(x0, x1, x1, x0), c(f$y0, f$y0, f$y1, f$y1))
  line <- function(x0, y0, x1, y1) { a <- project(x0, y0); b <- project(x1, y1); data.table(x = a$px, y = a$py, xend = b$px, yend = b$py) }
  # the play so far, with now as its last point
  now <- play_at(p, tt); at <- sort(unique(c(p$t, now$t))); at <- at[at <= now$t]
  past <- data.table(t = at, lat = approx(p$t, p$lat, at)$y, down = approx(p$t, p$down, at)$y, s = approx(p$t, p$s, at)$y)
  wall <- wall_shapes(past, ph); marks <- curtain_marks(p, now$t, throw_t, catch_t)
  foot <- project(past$lat, past$down); route <- project(p$lat, p$down); here <- project(now$lat, now$down)
  names <- phase_labels(p, ph, now$t); turn <- function(x0, y0, x1, y1) { l <- line(x0, y0, x1, y1); atan2(l$yend - l$y, l$xend - l$x) * 180 / pi }
  yl <- project(f$x1 + 1.3, yards); side <- project(f$x1 + 1.3, 2.5); axis <- project(f$x1 + 2.9, 7.5); along <- turn(f$x1, 0, f$x1, 5)   # labels sit on the strip past the sideline
  g <- ggplot() + geom_polygon(data = box(f$x0, f$x1), aes(px, py), fill = FIELD_COL[["grass"]]) + geom_polygon(data = box(f$x1, f$x2), aes(px, py), fill = FIELD_COL[["out"]]) +
    geom_segment(data = line(f$x0, yards, f$x1, yards), aes(x, y, xend = xend, yend = yend), colour = FIELD_COL[["line"]], linewidth = 0.9) +
    geom_segment(data = line(f$x1, f$y0, f$x1, f$y1), aes(x, y, xend = xend, yend = yend), colour = FIELD_COL[["line"]], linewidth = 3.5) +
    geom_text(data = yl, aes(px, py, label = yards), angle = along, colour = MUTED, size = size / .pt * 0.8, family = "Helvetica") +
    annotate("text", x = side$px, y = side$py, label = "Sideline", angle = along, colour = MUTED, fontface = "bold", size = size / .pt * 0.8, family = "Helvetica") +
    annotate("text", x = axis$px, y = axis$py, label = "Yards Downfield", angle = along, colour = MUTED, size = size / .pt * 0.8, family = "Helvetica") +
    geom_path(data = route, aes(px, py), colour = "#ffffff", linewidth = 1.4, linetype = "22")
  if (nrow(wall)) {
    g <- g + geom_polygon(data = wall, aes(px, py, group = phase, fill = phase), alpha = 0.62) +
      geom_path(data = wall[edge == "top"], aes(px, py, group = phase, colour = phase), linewidth = 2.6, lineend = "round") +
      geom_path(data = foot, aes(px, py), colour = DARK, linewidth = 0.8) +
      geom_text(data = names, aes(px, py, label = PHASE_NAME[as.character(phase)], colour = I(PHASE_TEXT[as.character(phase)]), hjust = hj), fontface = "bold", size = size / .pt * 1.1, family = "Helvetica")
  }
  if (!is.null(marks)) g <- g + geom_segment(data = marks, aes(foot.px, foot.py, xend = top.px, yend = top.py), colour = DARK, linewidth = 0.7) +
    geom_point(data = marks, aes(top.px, top.py), shape = 21, size = 5, stroke = 1.8, fill = "white", colour = DARK) +
    geom_text(data = marks, aes(top.px + 0.7, top.py + 0.5, label = sprintf("%s\n%.1f yd/s", name, s)), hjust = 0, vjust = 0, lineheight = 0.95, fontface = "bold", colour = DARK, size = size / .pt, family = "Helvetica")
  lim <- rbind(box(f$x0, f$x1), box(f$x1, f$x2))
  g + geom_point(data = here, aes(px, py), size = 6.5, colour = PHASE_COL[[now$phase]]) + geom_point(data = here, aes(px, py), size = 6.5, shape = 21, fill = NA, colour = "white", stroke = 1.2) +
    scale_fill_manual(values = PHASE_COL, guide = "none") + scale_colour_manual(values = PHASE_COL, guide = "none") +
    coord_equal(xlim = range(lim$px) + c(-0.3, 0.3), ylim = range(lim$py) + c(-0.3, 0.3), expand = FALSE, clip = "off") +
    labs(title = "Speed Curtain", subtitle = "Wall Height Is His Speed at Each Spot on the Route") + theme_void(base_family = "Helvetica") +
    theme(plot.title = element_text(face = "bold", size = size * 1.25, hjust = 0.5, colour = INK), plot.subtitle = element_text(size = size, hjust = 0.5, colour = MUTED, margin = margin(t = 5)),
          plot.background = element_rect(fill = CREAM, colour = NA), plot.margin = margin(8, 14, 8, 14))
}

#' Speed readout: his speed now as a large number over a bar that ends at his top speed on the play, then the time, the phase, the distance to the sideline and the phase colour key.
curtain_readout <- function(p, tt, sideline, size = 20) {
  a <- play_at(p, tt); ph <- a$phase; top <- max(p$s); gap <- sideline - a$lat
  rows <- data.table(y = c(35, 25, 15), lbl = c("Time From the Snap", "Phase", "To the Sideline"), val = c(sprintf("%.1f s", a$t), PHASE_NAME[[ph]], if (gap >= 0) sprintf("%.1f yd", gap) else "Out of Bounds"),
                     col = c(INK, PHASE_TEXT[[ph]], INK))
  key <- data.table(x = c(0, 21, 44, 64), lab = PHASE_NAME, col = PHASE_COL)
  ggplot() +
    annotate("text", x = 0, y = 92, label = "Speed", hjust = 0, fontface = "bold", colour = INK, size = size / .pt * 1.2, family = "Helvetica") +
    annotate("text", x = -0.5, y = 60, label = sprintf("%.1f", a$s), hjust = 0, vjust = 0, fontface = "bold", colour = rows$col[2], size = 96 / .pt, family = "Helvetica") +
    annotate("text", x = 20.5, y = 61, label = "yd/s", hjust = 0, vjust = 0, colour = MUTED, size = size / .pt * 1.4, family = "Helvetica") +
    annotate("rect", xmin = 0, xmax = 100, ymin = 45, ymax = 51, fill = FIELD_COL[["bar"]]) + annotate("rect", xmin = 0, xmax = 100 * a$s / top, ymin = 45, ymax = 51, fill = PHASE_COL[[ph]]) +
    annotate("text", x = 100, y = 56, label = sprintf("Top Speed on the Play: %.1f yd/s", top), hjust = 1, colour = MUTED, size = size / .pt * 0.85, family = "Helvetica") +
    geom_text(data = rows, aes(0, y, label = lbl), hjust = 0, colour = MUTED, size = size / .pt, family = "Helvetica") +
    geom_text(data = rows, aes(100, y, label = val, colour = I(col)), hjust = 1, fontface = "bold", size = size / .pt * 1.2, family = "Helvetica") +
    geom_segment(data = key, aes(x, 3, xend = x + 5, yend = 3, colour = I(col)), linewidth = 3) + geom_text(data = key, aes(x + 7, 3, label = lab), hjust = 0, colour = MUTED, size = size / .pt * 0.85, family = "Helvetica") +
    coord_cartesian(xlim = c(0, 100), ylim = c(0, 98), expand = FALSE, clip = "off") + theme_void() + theme(plot.background = element_rect(fill = CREAM, colour = NA), plot.margin = margin(4, 6, 10, 6))
}

#' Title and subtitle, centred as on the figures.
curtain_header <- function(title, subtitle) ggplot() + theme_void(base_family = "Helvetica") + labs(title = title, subtitle = subtitle) +
  theme(plot.title = element_text(face = "bold", size = 28, hjust = 0.5, colour = INK), plot.subtitle = element_text(size = 18, hjust = 0.5, colour = MUTED, margin = margin(t = 6)),
        plot.background = element_rect(fill = CREAM, colour = NA), plot.margin = margin(14, 22, 4, 22))

#' One full 1920 x 1080 frame for time tt; the video is laid over the clip's box.
write_frame <- function(file, p, tt, sideline, events, title, subtitle, L = LAYOUT) {
  throw_t <- events[label == "Throw", t]; catch_t <- events[label == "Catch", t]
  ragg::agg_png(file, width = L$w, height = L$h, res = 96, background = CREAM)
  print_in(curtain_header(title, subtitle), L$header, L)
  print_in(curtain_panel(p, tt, sideline, throw_t, catch_t), L$curtain, L)
  print_in(curtain_readout(p, tt, sideline), L$readout, L)
  invisible(dev.off())
}
