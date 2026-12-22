# Speed Control next to draft position: variance explained in career outcomes, and what it is worth in draft picks.
for (f in c("config.R", "validation.R", "redraft.R")) source(here::here("R", f))

scores <- fread(out_file("speed_control.csv"))
d <- merge(scores[, .(nfl_id, name, draft_round, sc, held_out)], fread(out_file("production.csv"))[, !c("name", "draft_round")], by = "nfl_id")

r2 <- draft_vs_speed_control(d)
fwrite(r2, out_file("draft_vs_speed_control.csv"))
print(r2, digits = 3)

cat(sprintf("\nHeld-out Speed Control vs production beyond draft expectation: rank correlation %.2f\n", rho(d$held_out, d$production_adj)))

redraft <- redraft_board(d)
saveRDS(redraft, out_file("redraft.rds"))
fwrite(redraft$board[, .(name, draft_year, pick, redraft_pick, sc, sc_pct, prod_pct)], out_file("redraft.csv"))
cat(sprintf("+1 SD of Speed Control = pick x %.2f (90%% interval %.2f to %.2f)\n", redraft$m, redraft$m_90[1], redraft$m_90[2]))
