# The re-draft: what a receiver's Speed Control is worth in draft position.

#' Fit production = a + b log(pick) + c Speed Control + class. One SD of Speed Control changes production as much as
#' multiplying the pick by m = exp(c / b), so his re-draft pick is pick * m^sc.
#' Returns the drafted receivers' re-draft picks (board), m with its 90% bootstrap interval, and the number of receivers fit.
redraft_board <- function(d, B = 2000L) {
  f <- production ~ log(pick) + sc + factor(draft_year)
  multiplier <- function(x) { b <- coef(lm(f, x)); exp(b[["sc"]] / b[["log(pick)"]]) }
  set.seed(SEED)
  boot <- replicate(B, multiplier(d[sample.int(.N, replace = TRUE)]))
  m <- multiplier(d)
  b <- copy(d)[, sc_pct := percentile(sc), by = draft_year][, prod_pct := percentile(production_adj)][!is.na(draft_round)]
  b[, redraft_pick := pick * m^sc][, log_change := log(pick / redraft_pick)]   # log_change > 0: worth an earlier pick
  list(board = b[order(-log_change)], m = m, m_90 = quantile(boot, c(0.05, 0.95)), n = nrow(d))
}
