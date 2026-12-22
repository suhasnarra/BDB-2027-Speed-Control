# Out-of-sample checks: cross-validation of the component choice, its shuffle test, the held-out Speed Control score,
# and how much of each career outcome the score explains.
N_FOLDS <- 10L
N_SPLITS <- 50L

#' Fold number of each receiver, balanced by draft class.
make_folds <- function(draft_year, k = N_FOLDS) {
  f <- integer(length(draft_year))
  for (g in unique(draft_year)) { i <- which(draft_year == g); f[i] <- sample(rep_len(seq_len(k), length(i))) }
  f
}

#' The same, dealing the folds out over the classes in one pass, so the folds are also equal in size (used in step 3).
make_even_folds <- function(draft_year, k = N_FOLDS) {
  f <- integer(length(draft_year)); f[order(draft_year, runif(length(draft_year)))] <- rep_len(seq_len(k), length(f)); f
}

#' Run f over x on several cores (no random numbers are drawn inside f).
pmap <- function(x, f, ...) parallel::mclapply(x, f, ..., mc.cores = max(1L, min(8L, parallel::detectCores() - 1L)))

# ---- component choice -------------------------------------------------------------------------------

#' One split's folds, each with its training rows and every drill's PC matrix fit on them.
prepare_split <- function(fold, curves, ids, loadings) lapply(sort(unique(fold)), function(j) {
  train <- which(fold != j)
  list(train = train, P = lapply(setNames(names(curves), names(curves)), function(d)
    pc_matrix(curves[[d]], fit_loadings(curves[[d]], ids[train], loadings[[d]]), ids)))
})

#' Cross-validate one split with the drills fixed: in each fold, choose every drill's component on the training receivers,
#' fit production ~ score on them, and predict the held-out receivers. Returns the rank correlation and R2 of the held-out
#' receivers, and the share of folds that choose the components in `choice`.
cv_component_choice <- function(split, y, drills, choice = NULL) {
  score <- pred <- numeric(length(y)); same <- logical(length(split))
  for (j in seq_along(split)) {
    P <- split[[j]]$P; train <- split[[j]]$train; test <- setdiff(seq_along(y), train)
    ch <- lapply(P[drills], choose_component, y = y, train = train)
    s <- rowMeans(sapply(drills, function(d) component_z(P[[d]], ch[[d]]$pc, ch[[d]]$sign, train)))
    b <- lm.fit(cbind(1, s[train]), y[train])$coefficients
    score[test] <- s[test]; pred[test] <- b[[1]] + b[[2]] * s[test]
    if (!is.null(choice)) same[j] <- all(sapply(drills, function(d) with(choice[drill == d], pc == ch[[d]]$pc && sign == ch[[d]]$sign)))
  }
  c(rho = rho(score, y), r2 = r_squared(y, pred), same_choice = mean(same))
}

#' The three drills the selection rule picks for production y: one component per drill with positive signal, then the
#' set of three whose average tracks y best.
pick_three_drills <- function(P, y) {
  signal <- sapply(P, drill_signal, y = y)
  cand <- if (sum(signal > 0) >= 3) names(signal)[signal > 0] else names(sort(signal, decreasing = TRUE))[1:3]
  Z <- sapply(cand, function(d) { ch <- choose_component(P[[d]], y); component_z(P[[d]], ch$pc, ch$sign) })
  sets <- combn(cand, 3, simplify = FALSE)
  sets[[which.max(sapply(sets, function(s) rho(rowMeans(Z[, s]), y)))]]
}

#' p-values of the cross-validated rank correlation and R2. Each shuffle reassigns production within draft class and repeats
#' the whole procedure: pick three drills on all receivers, hold them fixed, choose components inside each fold.
shuffle_test <- function(splits, y, draft_year, P_all, drills, n_shuffles = 1000L) {
  stat <- function(yy, dr) rowMeans(sapply(splits, cv_component_choice, y = yy, drills = dr))[c("rho", "r2")]
  orders <- lapply(seq_len(n_shuffles), function(b) ave(seq_along(y), draft_year, FUN = function(i) i[sample.int(length(i))]))
  null <- simplify2array(pmap(orders, function(o) stat(y[o], pick_three_drills(P_all, y[o]))))
  observed <- stat(y, drills)
  data.table(statistic = names(observed), observed, null_p95 = apply(null, 1, quantile, 0.95), p = (1 + rowSums(null >= observed)) / (n_shuffles + 1))
}

# ---- held-out scores --------------------------------------------------------------------------------

#' Speed Control of each receiver from models fit without him: 10-fold, averaged over `repeats` splits.
held_out_scores <- function(curves, model, scores, repeats = 20L) {
  ids <- scores$nfl_id; folds <- lapply(seq_len(repeats), function(r) make_folds(scores$draft_year))
  runs <- pmap(folds, function(f) { s <- numeric(length(ids))
    for (j in unique(f)) s[f == j] <- score_receivers(curves, model$choice, model$loadings, ids, ids[f != j])$speed_control[f == j]
    s })
  rowMeans(simplify2array(runs))
}

# ---- career outcomes --------------------------------------------------------------------------------

OUTCOMES <- c("production", "tprr", "yprr", "targets_per_game", "route_participation", "snap_share")
DRAFT <- c("log(pick)", "factor(draft_year)")

#' Cross-validated R2 of y ~ terms (N_FOLDS folds, mean over N_SPLITS splits). The seed is set here so every model is
#' tested on the same splits.
cv_r2 <- function(d, y, terms) {
  set.seed(SEED); f <- reformulate(terms, y)
  mean(replicate(N_SPLITS, { fold <- make_folds(d$draft_year); pred <- numeric(nrow(d))
    for (j in seq_len(N_FOLDS)) pred[fold == j] <- predict(lm(f, d[fold != j]), d[fold == j])
    r_squared(d[[y]], pred) }))
}

#' Share of bootstrap samples of receivers in which the Speed Control slope is positive.
share_positive <- function(d, y, terms, B = 2000L) {
  set.seed(SEED); f <- reformulate(terms, y)
  mean(replicate(B, coef(lm(f, d[sample.int(.N, replace = TRUE)]))[["sc"]]) > 0)
}

#' Per career outcome: R2 of draft pick + class, of held-out Speed Control (sc) alone, and of both together.
draft_vs_speed_control <- function(d) rbindlist(lapply(OUTCOMES, function(y) {
  x <- d[!is.na(get(y)) & !is.na(sc)]
  draft <- cv_r2(x, y, DRAFT); both <- cv_r2(x, y, c("sc", DRAFT))
  data.table(outcome = y, n = nrow(x), draft, alone = cv_r2(x, y, "sc"), both, gain = both - draft,
             alone_positive = share_positive(x, y, "sc"), both_positive = share_positive(x, y, c("sc", DRAFT)))
}))
