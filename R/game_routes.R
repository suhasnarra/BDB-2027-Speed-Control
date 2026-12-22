# NFL routes scored with the combine components.
GAME_ROUTES <- c("OUT", "CORNER", "GO", "CROSS", "SLANT", "HITCH", "IN", "POST")
WINDOW <- list(pass_forward = c(15L, 50L), pass_outcome_caught = c(15L, 70L))   # end event -> allowed length in frames
MIN_GAME_ROUTES <- 8L

season_of <- function(game_id) as.integer(substr(game_id, 1, 4)) - (substr(game_id, 5, 6) %in% c("01", "02"))

#' Routes to score: run from wide or the slot with no motion at the snap (combine reps start from a stance), on plays
#' labelled man or zone coverage.
game_plays <- function(plays, ids) {
  plays[nfl_id %in% ids & lined_up_position %in% c("WR", "SLOT_WR") & !(in_motion_at_ball_snap %in% TRUE) & route_ran %in% GAME_ROUTES &
          team_coverage_man_zone %in% c("MAN_COVERAGE", "ZONE_COVERAGE"), .(game_id, play_id, nfl_id, route = route_ran, align = lined_up_position)]
}

#' Speed of each route from the snap to `end`, resampled to N_GRID points like a combine rep.
game_curves <- function(plays, end = "pass_forward") {
  key <- c("game_id", "play_id", "nfl_id"); frames <- WINDOW[[end]]
  resample <- function(s, event) {
    a <- which(event == "ball_snap")[1]; b <- which(event == end)[1]
    if (is.na(a) || is.na(b) || b - a < frames[1] || b - a > frames[2]) return(NULL)
    as.list(setNames(approx(seq(0, 1, length.out = b - a + 1), s[a:b], xout = seq(0, 1, length.out = N_GRID))$y, GRID))
  }
  d <- rbindlist(lapply(intersect(YEARS, unique(season_of(plays$game_id))), function(year) {
    g <- fread(data_file(sprintf("game_tracking_%d.csv", year)), select = c(key, "time", "s", "event"))[plays[, ..key], on = key, nomatch = 0]
    setorderv(g, c(key, "time"))
    g[, resample(s, event), by = key][, season := year] }))
  merge(d, plays, by = key)
}

#' Speed Control of game routes: each curve is centered on the average of the same route, season and alignment in `ref`,
#' projected on the combine components, and scaled by the projections' SD in `ref`. sc = mean of the three components.
score_game_curves <- function(curves, model, ref = curves) {
  group <- c("route", "season", "align")
  mu <- ref[, lapply(.SD, mean), by = group, .SDcols = GRID]
  center <- function(d) as.matrix(d[, ..GRID]) - as.matrix(mu[d[, ..group], on = group, ..GRID])
  W <- sapply(seq_len(nrow(model$choice)), function(j) with(model$choice[j], model$loadings[[drill]][, pc] * sign))
  P <- sweep(center(curves) %*% W, 2, apply(center(ref) %*% W, 2, sd), "/"); colnames(P) <- model$choice$drill
  cbind(curves[, !GRID, with = FALSE], P)[, sc := rowMeans(P)][]
}

#' Rank correlation of combine Speed Control with each receiver's average game score, by route and over all routes, with a
#' 90% bootstrap interval. split_half = agreement of the game score between a receiver's odd and even routes; reliability =
#' the same for all his routes together (Spearman-Brown).
game_transfer <- function(routes, scores, B = 2000L) {
  set.seed(SEED); routes <- routes[order(game_id, play_id)]
  one <- function(d) {
    d <- d[, if (.N >= MIN_GAME_ROUTES) .SD, by = nfl_id]
    w <- merge(d[, .(n = .N, game = mean(sc)), by = nfl_id], scores[, .(nfl_id, speed_control)], by = "nfl_id")
    boot <- replicate(B, { i <- sample.int(nrow(w), replace = TRUE); rho(w$speed_control[i], w$game[i]) })
    h <- dcast(d[, .(sc, half = seq_len(.N) %% 2), by = nfl_id], nfl_id ~ half, value.var = "sc", fun.aggregate = mean)
    data.table(receivers = nrow(w), routes = as.integer(median(w$n)), rho = rho(w$speed_control, w$game),
               lo = quantile(boot, 0.05), hi = quantile(boot, 0.95), split_half = rho(h[[2]], h[[3]]))
  }
  rbind(routes[, one(.SD), by = route], data.table(route = "ALL", one(routes)))[, reliability := 2 * split_half / (1 + split_half)][]
}

#' One game route next to the same receiver's combine drill: his speed in the game, at the combine and the best Speed
#' Control curve, and the percentiles of both on that drill's component. The route runs to the catch, as the combine rep
#' does, and is ranked among completed routes of the same type, season and alignment.
compare_play <- function(play, completed, frames, curves, model, scores, best) {
  ref <- completed[season == play$season & route == play$route & align == play$align]
  dr <- play$drill; label <- DRILL_LABEL[[dr]]; id <- play$nfl_id
  game <- play$curve
  play_z <- score_game_curves(game, model, ref)[[dr]]; ref_z <- score_game_curves(ref, model)[[dr]]
  cu <- curves[[dr]]; year <- scores[nfl_id == id, draft_year]
  own <- colMeans(cu$X[cu$nfl_id == id, , drop = FALSE]) + unlist(cu$class_mean[draft_year == year, ..GRID])
  combine_z <- na.omit(scores[[label]])
  list(curves = data.table(series = rep(c("game", "combine", "best"), each = N_GRID), u = rep(seq(0, 100, length.out = N_GRID), 3),
                           speed = c(unlist(game[, ..GRID]), own, best[drill == dr & draft_year == year][order(grid), best])),
       play_pct = 100 * mean(ref_z <= play_z), n_routes = length(ref_z), season = play$season,
       combine_pct = 100 * mean(combine_z <= scores[nfl_id == id][[label]]), n_receivers = length(combine_z))
}
