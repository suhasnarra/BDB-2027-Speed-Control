# The Speed Control score: speed curves, functional PCA per drill, the choice of drills and components, and scoring.

# ---- speed curves and components --------------------------------------------------------------------

#' One drill's speed curves. X = one row per rep: speed at N_GRID evenly spaced points of the rep, centered on the draft
#' class mean curve (class_mean). rep_time = length of the rep, z-scored within class.
drill_curves <- function(frames, drill) {
  want <- drill
  g <- frames[drill == want, c(as.list(setNames(approx(seq(0, 1, length.out = .N), s, xout = seq(0, 1, length.out = N_GRID))$y, GRID)), n = .N),
              by = .(rep_id, nfl_id, draft_year)]
  g[, rep_time := z_score(n), by = draft_year]
  class_mean <- g[, lapply(.SD, mean), by = draft_year, .SDcols = GRID]
  list(X = as.matrix(g[, ..GRID]) - as.matrix(class_mean[match(g$draft_year, draft_year), ..GRID]),
       nfl_id = g$nfl_id, rep_time = g$rep_time, class_mean = class_mean)
}

#' Curves of every route drill, as a named list.
all_drill_curves <- function(frames) {
  drills <- sort(setdiff(unique(frames$drill), GAUNTLET))
  lapply(setNames(drills, drills), drill_curves, frames = frames)
}

#' Loadings of the first N_PC components of one drill, fit on the reps of train_ids. A component's direction is arbitrary,
#' so it is turned to match `ref` (earlier loadings) when given.
fit_loadings <- function(curves, train_ids = curves$nfl_id, ref = NULL) {
  pca <- prcomp(curves$X[curves$nfl_id %in% train_ids, , drop = FALSE], center = FALSE)
  L <- pca$rotation[, seq_len(N_PC)]; colnames(L) <- PCS
  if (!is.null(ref)) L <- sweep(L, 2, sign(colSums(L * ref)), `*`)
  attr(L, "variance") <- (pca$sdev^2 / sum(pca$sdev^2))[seq_len(N_PC)]
  L
}

#' Each receiver's component scores and rep time on one drill, averaged over his reps.
receiver_pcs <- function(curves, loadings) {
  d <- as.data.table(curves$X %*% loadings); setnames(d, PCS)
  d[, `:=`(nfl_id = curves$nfl_id, rep_time = curves$rep_time)][, lapply(.SD, mean), by = nfl_id]
}

#' receiver_pcs() as a matrix with one row per id (NA = did not run the drill).
pc_matrix <- function(curves, loadings, ids) {
  p <- receiver_pcs(curves, loadings)
  as.matrix(p[match(ids, nfl_id), c(PCS, "rep_time"), with = FALSE])
}

# ---- choosing drills and components -----------------------------------------------------------------

#' Leave-one-out predictions of an OLS fit, in closed form.
loo_predict <- function(X, y) {
  X <- cbind(1, X); fit <- lm.fit(X, y); h <- rowSums((X %*% solve(crossprod(X))) * X)
  y - fit$residuals / (1 - h)
}

#' A drill's signal: rank correlation of production y with its leave-one-out prediction from the drill's PCs and rep time.
drill_signal <- function(P, y) { ran <- !is.na(P[, 1]); rho(loo_predict(P[ran, ], y[ran]), y[ran]) }

#' The component most related to production among `train` (row numbers), and the direction that means more production.
choose_component <- function(P, y, train = seq_along(y)) {
  i <- train[!is.na(P[train, 1])]; r <- apply(P[i, PCS], 2, rho, y[i]); k <- which.max(abs(r))
  list(pc = PCS[k], sign = sign(r[[k]]), rho = r[[k]])
}

#' One drill's component as a z-score on the training receivers' scale; receivers who did not run it get their median.
#' With filled = FALSE those stay NA.
component_z <- function(P, pc, sign, train = seq_len(nrow(P)), filled = TRUE) {
  x <- P[, pc] * sign; z <- (x - mean(x[train], na.rm = TRUE)) / sd(x[train], na.rm = TRUE)
  if (filled) z[is.na(z)] <- median(z[train], na.rm = TRUE)
  z
}

#' Every combination of the candidate drills (columns of Z, filled z-scores): leave-one-out R2 and rank correlation of
#' production with a fit on the combination's average.
test_combinations <- function(Z, y) {
  sets <- unlist(lapply(seq_len(ncol(Z)), function(k) combn(colnames(Z), k, simplify = FALSE)), recursive = FALSE)
  rbindlist(lapply(sets, function(s) { x <- rowMeans(Z[, s, drop = FALSE])
    data.table(drills = paste(s, collapse = " + "), n_drills = length(s), loo_r2 = r_squared(y, loo_predict(x, y)), rho = rho(x, y)) }))[order(-loo_r2)]
}

# ---- scoring ----------------------------------------------------------------------------------------

#' Speed Control of every receiver in ids: the average of the chosen components' z-scores. choice = drill, pc, sign;
#' loadings = named list of reference loadings. Components, scale and median are fit on train_ids only.
#' Returns one column per drill (NA = did not run it), their average and the number of drills run.
score_receivers <- function(curves, choice, loadings, ids, train_ids = ids) {
  train <- which(ids %in% train_ids)
  P <- lapply(choice$drill, function(d) pc_matrix(curves[[d]], fit_loadings(curves[[d]], train_ids, loadings[[d]]), ids))
  z <- function(filled) sapply(seq_along(P), function(j) component_z(P[[j]], choice$pc[j], choice$sign[j], train, filled))
  raw <- z(FALSE); colnames(raw) <- DRILL_LABEL[choice$drill]
  data.table(nfl_id = ids, raw, speed_control = rowMeans(z(TRUE)), n_drills = rowSums(!is.na(raw)))
}

#' Speed curve of an average receiver and of the best Speed Control on each drill, by class. Best = the class mean curve
#' moved along the drill's chosen component to the average score of the drill's top 10% of receivers.
best_curves <- function(curves, model, scores, top_share = 0.10) {
  rbindlist(lapply(seq_len(nrow(model$choice)), function(j) {
    ch <- model$choice[j]; cu <- curves[[ch$drill]]; L <- model$loadings[[ch$drill]][, ch$pc]
    x <- receiver_pcs(cu, model$loadings[[ch$drill]])[[ch$pc]] * ch$sign
    z <- na.omit(scores[[DRILL_LABEL[[ch$drill]]]]); target <- mean(z[z >= quantile(z, 1 - top_share)])
    shift <- ch$sign * (mean(x) + target * sd(x)) * L
    cu$class_mean[, .(drill = ch$drill, grid = seq_len(N_GRID), average = unlist(.SD), best = pmax(0, unlist(.SD) + shift)), by = draft_year, .SDcols = GRID]
  }))
}
