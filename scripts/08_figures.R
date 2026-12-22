# The paper's figures, numbered in the order they appear.
if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break   # labels use ² and ρ
for (f in c("config.R", "combine_reps.R", "production.R", "speed_control.R", "plots.R")) source(here::here("R", f))
NAMED <- c("Puka Nacua", "Rashee Rice", "Jayden Reed", "Jaxon Smith-Njigba", "Marvin Mims", "Quentin Johnston", "Jalin Hyatt", "Ryan Flournoy")

scores <- fread(out_file("speed_control.csv"))
d <- merge(scores, fread(out_file("production.csv"))[, .(nfl_id, routes, yards, production_adj)], by = "nfl_id")
curves <- all_drill_curves(readRDS(out_file("combine_frames.rds")))[SPEED_CONTROL_DRILLS]
model <- readRDS(out_file("speed_control_model.rds"))
redraft <- readRDS(out_file("redraft.rds"))

save_figure(fig_sail(sail_reps(load_tracking(readRDS(out_file("players.rds"))), scores), d, c("Quentin Johnston", "Puka Nacua")), "1_slot_sail", 9, 10.5)
save_figure(fig_best_speed_control(best_curves(curves, model, scores)), "2_best_speed_control", 10, 4.8)
save_figure(fig_draft_vs_speed_control(fread(out_file("draft_vs_speed_control.csv"))), "3_draft_vs_speed_control", 12, 6.6)
save_figure(fig_game_transfer(fread(out_file("game_transfer.csv"))), "4_game_transfer", 11, 6.4)
save_figure(fig_play_comparison(readRDS(out_file("play_comparison.rds"))), "5_combine_to_game", 12.5, 6.6)
save_figure(fig_leaderboard(d), "6_leaderboard", 9, 5.2)
save_figure(fig_payoff(d, NAMED), "7_production", 10.5, 5.4)
save_figure(fig_redraft(redraft), "8_redraft", 12.8, 7.2, dpi = 150)
