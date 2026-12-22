# Step 4 of the paper: Speed Control of every receiver, on all receivers and from models fit without him.
for (f in c("config.R", "combine_reps.R", "speed_control.R", "validation.R")) source(here::here("R", f))

players <- readRDS(out_file("players.rds"))
curves <- all_drill_curves(readRDS(out_file("combine_frames.rds")))[SPEED_CONTROL_DRILLS]
model <- readRDS(out_file("speed_control_model.rds"))

ids <- sort(unique(unlist(lapply(curves, `[[`, "nfl_id"))))
scores <- merge(players[, .(nfl_id, name, draft_year, draft_round, pick)], score_receivers(curves, model$choice, model$loadings, ids), by = "nfl_id")
set.seed(SEED)
scores[, held_out := held_out_scores(curves, model, scores)]
scores[, sc := z_score(held_out), by = draft_year]   # the score used in every result: held out, in SDs from the class mean
fwrite(scores, out_file("speed_control.csv"))
print(scores[order(-sc)][1:10, .(name, draft_year, pick, n_drills, sc = round(sc, 2))])
