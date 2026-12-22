# Combine tracking -> one row per frame of every WR route rep, trimmed to the route.
for (f in c("config.R", "combine_reps.R")) source(here::here("R", f))

players <- load_players()
frames <- rep_frames(load_tracking(players))
saveRDS(players, out_file("players.rds"))
saveRDS(frames, out_file("combine_frames.rds"))
print(frames[, .(reps = uniqueN(rep_id), receivers = uniqueN(nfl_id)), by = drill][order(-receivers)])
