# Combine reps: who the receivers are, and the speed of every route-drill rep from its first to its last moving frame.
DRILL_ALIAS <- c(SPEED_OUT_LEFT = "SPEED_OUT_ROUTE_LEFT", OVER_THE_SHOULDER_ADJUST = "OVER_SHOULDER_ADJUST")
NOT_ROUTES <- c("FORTY_YARD_DASH", "SHORT_SHUTTLE", "THREE_CONE_DRILL")
GAUNTLET <- "GAUNTLET_DRILL"   # a catching drill, not a route
MIN_DRILL_PLAYERS <- 15L       # drills run by fewer receivers are left out
MOVE_SPEED <- 0.5              # yd/s: a rep runs from its first to its last frame at this speed or faster
ROUTE_SPEED <- 4               # yd/s: nobody walks this fast, so the route has started

#' One row per WR in players.csv: name, class, round and pick (undrafted = UNDRAFTED_PICK).
load_players <- function() {
  p <- fread(data_file("players.csv"), select = c("nfl_id", "display_name", "nfl_position", "draft_year", "draft_round", "draft_overall_pick"))
  p[nfl_position == "WR", .(nfl_id, name = display_name, draft_year, draft_round,
                            pick = fcoalesce(as.integer(draft_overall_pick), UNDRAFTED_PICK))]
}

#' First frame of the route. Some recordings begin while the receiver walks to the line and waits, so go to the first
#' frame at ROUTE_SPEED, then back to the last frame below MOVE_SPEED before it.
route_start <- function(s) {
  fast <- which(s >= ROUTE_SPEED)[1]
  if (is.na(fast)) return(1L)
  still <- which(s[seq_len(fast)] < MOVE_SPEED)
  if (length(still)) max(still) + 1L else 1L
}

#' Tracking rows of every WR combine rep, cut to the route. Reps already at ROUTE_SPEED on their first frame were
#' recorded from mid-route and are dropped.
load_tracking <- function(players) {
  d <- fread(data_file("combine_tracking.csv"),
             select = c("draft_year", "event_id", "nfl_id", "entity_type", "time", "drill_name", "attempt", "x", "y", "s"))
  d <- d[entity_type == "PLAYER" & nfl_id %in% players$nfl_id & !drill_name %in% NOT_ROUTES]
  d[, drill := fcoalesce(unname(DRILL_ALIAS[drill_name]), drill_name)]
  d[, time := as.POSIXct(time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")]
  d[, rep_id := paste(event_id, nfl_id, drill, attempt, sep = "_")]
  setorder(d, rep_id, time)
  d[, .SD[if (drill[1] == GAUNTLET) TRUE else if (s[1] >= ROUTE_SPEED) FALSE else seq_len(.N) >= route_start(s)], by = rep_id]
}

#' The moving part of each rep (first to last frame at MOVE_SPEED or faster), for drills with enough receivers.
#' down = yards downfield and lat = yards to the receiver's right, from the rep's first frame.
rep_frames <- function(tracking) {
  d <- tracking[, { m <- which(s >= MOVE_SPEED); if (length(m) >= 5) .SD[m[1]:m[length(m)]] }, by = rep_id]
  d[, dir := sign(x[.N] - x[1]), by = rep_id]
  d[, `:=`(t = (seq_len(.N) - 1) / HZ, down = (x - x[1]) * dir, lat = -(y - y[1]) * dir), by = rep_id]
  keep <- d[, .(n = uniqueN(nfl_id)), by = drill][n >= MIN_DRILL_PLAYERS, drill]
  d[drill %in% keep]
}

#' Time the ball reaches the receiver, where the ball was tracked (2025 only): its closest approach within 0.5 s of
#' first coming inside `near` yards.
ball_arrival <- function(tracking, near = 1.5) {
  b <- fread(data_file("combine_tracking.csv"), select = c("event_id", "entity_type", "time", "x", "y"))[entity_type == "BALL" & event_id %in% tracking$event_id]
  b[, time := as.POSIXct(time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")]
  m <- merge(tracking[, .(rep_id, event_id, time, x, y)], b[, .(event_id, time, bx = x, by = y)], by = c("event_id", "time"))
  setorder(m, rep_id, time)[, gap := sqrt((x - bx)^2 + (y - by)^2)]
  m[, { k <- which(gap <= near)[1]
    if (!is.na(k)) { w <- k:min(.N, k + HZ / 2); .(catch_time = time[w[which.min(gap[w])]]) } }, by = rep_id]
}
