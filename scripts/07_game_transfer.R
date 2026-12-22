# Does Speed Control carry over to NFL games? Every receiver's game routes, one playoff route, and the receivers whose
# game and combine scores differ.
for (f in c("config.R", "combine_reps.R", "production.R", "speed_control.R", "game_routes.R")) source(here::here("R", f))

# Jaxon Smith-Njigba's out route in the 2025 NFC Championship (2nd & 10, 3:05 left)
PLAY <- list(game_id = 2026012501, play_id = 3958, nfl_id = 55884, drill = "SPEED_OUT_ROUTE_LEFT")

frames <- readRDS(out_file("combine_frames.rds"))
curves <- all_drill_curves(frames)[SPEED_CONTROL_DRILLS]
model <- readRDS(out_file("speed_control_model.rds"))
scores <- fread(out_file("speed_control.csv"))
plays <- game_plays(load_plays(), scores$nfl_id)

routes <- score_game_curves(game_curves(plays), model)
transfer <- game_transfer(routes, scores)
fwrite(transfer, out_file("game_transfer.csv"))
print(transfer, digits = 2)

by_receiver <- merge(scores[, .(nfl_id, name, combine_pct = percentile(speed_control))],
  routes[, .(routes = .N, game = mean(sc)), by = nfl_id][routes >= MIN_GAME_ROUTES][, game_pct := percentile(game)], by = "nfl_id")
fwrite(by_receiver[order(-(game_pct - combine_pct))], out_file("game_scores.csv"))
print(by_receiver[name == "Michael Wilson"], digits = 3)

if (!LAST_SEASON %in% season_of(plays$game_id)) stop("no 2025 routes")
row <- fread(data_file("player_play.csv"))[game_id == PLAY$game_id & play_id == PLAY$play_id & nfl_id == PLAY$nfl_id,
                                           .(game_id, play_id, nfl_id, route = route_ran, align = lined_up_position)]
game <- game_curves(row, "pass_outcome_caught")
play <- c(PLAY, list(curve = game, season = game$season, route = game$route, align = game$align))
completed <- game_curves(plays[route == game$route], "pass_outcome_caught")
comparison <- compare_play(play, completed, frames, curves, model, scores, best_curves(curves, model, scores))
saveRDS(comparison, out_file("play_comparison.rds"))
cat(sprintf("Out route: %.0fth percentile of %d completed routes; combine speed out: %.0fth of %d\n",
            comparison$play_pct, comparison$n_routes, comparison$combine_pct, comparison$n_receivers))
