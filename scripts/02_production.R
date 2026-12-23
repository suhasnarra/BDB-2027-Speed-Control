# NFL play data -> production of every WR with combine route tracking.
for (f in c("config.R", "combine_reps.R", "production.R")) source(here::here("R", f))

players <- readRDS(out_file("players.rds"))
frames <- readRDS(out_file("combine_frames.rds"))
d <- career_production(load_plays(), players[nfl_id %in% frames$nfl_id])
d[, `:=`(production = production_composite(d, adjusted = FALSE), production_adj = production_composite(d))]
d[, production_adj := round(production_adj, 10)]   # equal production stays exactly tied on every computer
fwrite(d, out_file("production.csv"))
cat(nrow(d), "receivers;", d[routes >= MIN_ROUTES, .N], "with", MIN_ROUTES, "or more NFL routes\n")
