# Steps 1 and 2 of the paper: which drills and which component of each go into Speed Control.
for (f in c("config.R", "combine_reps.R", "speed_control.R")) source(here::here("R", f))

curves <- all_drill_curves(readRDS(out_file("combine_frames.rds")))
production <- fread(out_file("production.csv"))
ids <- production$nfl_id; y <- production$production_adj

# Step 1: signal of every route drill, and the component of each that tracks production best
loadings <- lapply(curves, fit_loadings)
P <- lapply(names(curves), function(d) pc_matrix(curves[[d]], loadings[[d]], ids)); names(P) <- names(curves)
drills <- rbindlist(lapply(names(P), function(d) { ch <- choose_component(P[[d]], y)
  data.table(drill = d, receivers = sum(!is.na(P[[d]][, 1])), signal = drill_signal(P[[d]], y), pc = ch$pc, sign = ch$sign, pc_rho = ch$rho,
             variance_first_3 = sum(attr(loadings[[d]], "variance"))) }))[order(-signal)]
fwrite(drills, out_file("drill_signals.csv"))
print(drills, digits = 3)

# Step 2: every combination of the drills with signal, on the receivers who ran at least one of them
candidates <- drills[signal > 0]
ran <- rowSums(sapply(P[candidates$drill], function(p) !is.na(p[, 1]))) > 0
Z <- sapply(candidates$drill, function(d) component_z(P[[d]], drills[drill == d, pc], drills[drill == d, sign]))
combos <- test_combinations(Z[ran, ], y[ran])
fwrite(combos, out_file("drill_combinations.csv"))
cat("\nCombinations of the", nrow(candidates), "drills with signal,", sum(ran), "receivers:\n"); print(combos, digits = 3)

choice <- drills[match(SPEED_CONTROL_DRILLS, drill), .(drill, pc, sign)]
saveRDS(list(choice = choice, loadings = loadings), out_file("speed_control_model.rds"))
