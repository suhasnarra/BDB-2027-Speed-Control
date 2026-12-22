# Step 3 of the paper: with the three drills fixed, choose the components again inside every fold of a repeated 10-fold
# cross-validation, and compare the result with 1,000 shuffles of production.
for (f in c("config.R", "combine_reps.R", "speed_control.R", "validation.R")) source(here::here("R", f))

curves <- all_drill_curves(readRDS(out_file("combine_frames.rds")))
model <- readRDS(out_file("speed_control_model.rds"))
ran <- unlist(lapply(curves[SPEED_CONTROL_DRILLS], `[[`, "nfl_id"))
d <- fread(out_file("production.csv"))[nfl_id %in% ran]; y <- d$production_adj

set.seed(SEED)
# The reported run also drew 20-, 5- and 3-fold splits; drawing them again keeps the random numbers, and so the results, the same
draws <- lapply(c(20L, 10L, 5L, 3L), function(k) lapply(seq_len(N_SPLITS), function(i) make_even_folds(d$draft_year, k)))
folds <- draws[[2]]
splits <- pmap(folds, prepare_split, curves = curves, ids = d$nfl_id, loadings = model$loadings)
runs <- as.data.table(t(sapply(splits, cv_component_choice, y = y, drills = SPEED_CONTROL_DRILLS, choice = model$choice)))
P_all <- lapply(setNames(names(curves), names(curves)), function(k) pc_matrix(curves[[k]], model$loadings[[k]], d$nfl_id))
test <- shuffle_test(splits[1:5], y, d$draft_year, P_all, SPEED_CONTROL_DRILLS)   # 5 splits per shuffle

fwrite(runs, out_file("cv_splits.csv")); fwrite(test, out_file("cv_shuffle_test.csv"))
cat(nrow(d), "receivers, mean of", N_SPLITS, "splits:\n"); print(runs[, lapply(.SD, mean)], digits = 3)
cat("\nShuffle test:\n"); print(test, digits = 3)
