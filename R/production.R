# NFL production of each receiver, 2023-25 regular seasons, plays nullified by penalty dropped.
SHRINK_ROUTES <- 150      # strength of the shrinkage prior, in routes
MIN_PRIOR_ROUTES <- 100L  # receivers who set the prior
MIN_ROUTES <- 20L         # fewer career routes than this: no per-route outcomes
GAMES_PER_SEASON <- 17L
SNAPS_PER_GAME <- 65L

#' Every regular-season play in player_play.csv, with its season.
load_plays <- function() {
  g <- fread(data_file("games.csv"), select = c("game_id", "season", "season_type"))[season_type == "REG"]
  p <- fread(data_file("player_play.csv"),
             select = c("game_id", "play_id", "nfl_id", "team_abbr", "possession_team", "play_nullified_by_penalty", "lined_up_position",
                        "in_motion_at_ball_snap", "route_ran", "target", "rec_yards", "pass_result", "team_coverage_man_zone"))
  merge(p[play_nullified_by_penalty != "Y"], g[, .(game_id, season)], by = "game_id")
}

#' Pull a rate toward the 25th percentile of receivers with at least MIN_PRIOR_ROUTES routes.
shrink_rate <- function(count, routes) {
  q <- quantile((count / routes)[routes >= MIN_PRIOR_ROUTES], 0.25, na.rm = TRUE)
  (count + q * SHRINK_ROUTES) / (routes + SHRINK_ROUTES)
}

#' Career totals and rates, one row per receiver (0 routes and 0 snaps are kept: not playing is an outcome).
career_production <- function(plays, players) {
  routes <- plays[nfl_id %in% players$nfl_id & !is.na(route_ran) & route_ran != ""]
  team_pass <- plays[, .(pass = any(!is.na(pass_result) & pass_result != "") | any(!is.na(route_ran) & route_ran != "")),
                     by = .(game_id, play_id, team = possession_team)][pass == TRUE, .(team_pass = .N), by = .(game_id, team)]
  by_game <- merge(routes[, .(routes = .N), by = .(nfl_id, game_id, team = team_abbr)], team_pass, by = c("game_id", "team"))
  participation <- by_game[, .(route_participation = sum(routes) / sum(team_pass)), by = nfl_id]
  totals <- routes[, .(routes = .N, targets = sum(target %in% TRUE), yards = sum(rec_yards, na.rm = TRUE), games = uniqueN(game_id)), by = nfl_id]
  snaps <- fread(data_file("player_career_successes.csv"), select = c("nfl_id", "career_offensive_snaps"))

  d <- Reduce(function(a, b) merge(a, b, by = "nfl_id", all.x = TRUE), list(players, snaps, totals, participation))
  setnames(d, "career_offensive_snaps", "snaps")
  for (v in c("snaps", "routes", "targets", "yards")) set(d, which(is.na(d[[v]])), v, 0L)
  d[, seasons := LAST_SEASON - draft_year + 1L]
  d[, `:=`(snaps_per_season = snaps / seasons, tprr_shrunk = shrink_rate(targets, routes), yprr_shrunk = shrink_rate(yards, routes),
           snap_share = snaps / (SNAPS_PER_GAME * GAMES_PER_SEASON * seasons))]
  ok <- d$routes >= MIN_ROUTES
  d[ok, `:=`(tprr = targets / routes, yprr = yards / routes, targets_per_game = targets / games)]
  d[!ok, route_participation := NA]
  d[order(nfl_id)]
}

COMPOSITE <- c("snaps_per_season", "tprr_shrunk", "yprr_shrunk")

#' Production composite: mean z of snaps per season, targets per route and yards per route.
#' adjusted = TRUE takes each one's residual on log(draft pick) + class first, so it is production beyond draft expectation.
production_composite <- function(d, adjusted = TRUE) {
  rowMeans(sapply(COMPOSITE, function(v) z_score(
    if (adjusted) resid(lm(reformulate(c("log(pick)", "factor(draft_year)"), v), d)) else d[[v]])))
}
