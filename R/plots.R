# The paper's figures. Each fig_ function takes tables the scripts wrote and returns a plot.
if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break   # labels use ² and ρ
NAVY <- "#00205B"; BLUE <- "#2a6fdb"; SKY <- "#7FB5E6"; GRAY <- "#7C7E7F"; PALE <- "#aeaa9f"
CREAM <- "#f8f2e4"; INK <- "#000000"; MUTED <- "#4a4843"; DARK <- "#22211f"; RULE <- "#55524b"; TRACK <- "#e4dac3"   # page, text, table text, thin lines, empty bar
BLUES <- c("#eef5fe", "#b6d5f8", "#6aabf1", "#2370cd", "#0f4a96")   # tiles, low to high
pct_blue <- function(p) scales::gradient_n_pal(BLUES)(p / 100)      # over percentiles 0-100
DRILL_NAME <- c(SPEED_OUT_ROUTE_LEFT = "Speed Out", SLOT_SAIL_ROUTE_RIGHT = "Slot Sail", POST_CORNER_ROUTE_RIGHT = "Post-Corner")
THIRDS <- c("Low Speed Control", "Middle", "High Speed Control")
THIRD_COL <- setNames(c(PALE, SKY, NAVY), THIRDS)
thirds <- function(x) cut(x, quantile(x, c(0, 1/3, 2/3, 1), na.rm = TRUE), include.lowest = TRUE, labels = THIRDS)

# The figures' look follows the Wall Street Journal's charts (theme_wsj in ggthemes): cream page, black titles, dotted horizontal grid.
theme_paper <- function(size = 12) theme_minimal(base_size = size, base_family = "Helvetica") +
  theme(plot.background = element_rect(fill = CREAM, colour = NA), panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major = element_line(colour = RULE, linewidth = 0.4, linetype = "dotted"), axis.line.x = element_line(colour = "#121212", linewidth = 0.5),
        text = element_text(colour = INK), axis.text = element_text(size = size * 0.8 + 2, colour = MUTED), axis.title = element_text(face = "bold", size = size + 2),
        plot.title = element_text(face = "bold", size = size * 1.35 + 3, colour = INK, hjust = 0.5), plot.title.position = "plot",
        plot.subtitle = element_text(face = "bold", size = size + 2, colour = MUTED, hjust = 0.5, margin = margin(b = 10)), strip.text = element_text(face = "bold", size = size + 2, colour = INK, hjust = 0),
        plot.caption = element_text(colour = MUTED, hjust = 0, size = size * 0.75), plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.text = element_text(size = size * 0.8 + 2), plot.margin = margin(14, 18, 12, 14))

save_figure <- function(plot, name, width, height, dpi = 200) {
  ggsave(here::here("figures", paste0(name, ".png")), plot, width = width, height = height, dpi = dpi, bg = "white", device = ragg::agg_png)
  cat("figures/", name, ".png\n", sep = "")
}

#' Average vs best Speed Control speed curve on each drill.
fig_best_speed_control <- function(curves) {
  d <- curves[, .(avg = mean(average), best = mean(best)), by = .(drill, grid)][, `:=`(u = 100 * (grid - 1) / (N_GRID - 1), drill = factor(DRILL_NAME[drill], DRILL_NAME))]
  ggplot(d, aes(u)) + geom_ribbon(aes(ymin = avg, ymax = pmax(avg, best), fill = "Faster Than Average")) +
    geom_ribbon(aes(ymin = pmin(avg, best), ymax = avg, fill = "Slower Than Average")) +
    geom_line(aes(y = avg, colour = "Average Receiver"), linewidth = 0.8) + geom_line(aes(y = best, colour = "Best Speed Control"), linewidth = 1.3) +
    facet_wrap(~drill) + scale_fill_manual(values = c(`Faster Than Average` = "#bcd7f2", `Slower Than Average` = "#ddd5c3")) +
    scale_colour_manual(values = c(`Best Speed Control` = NAVY, `Average Receiver` = GRAY), breaks = c("Best Speed Control", "Average Receiver")) +
    scale_y_continuous(limits = c(0, NA)) + labs(x = "Percent of the Rep Completed", y = "Speed (Yards per Second)", title = "Each Route Has Its Own Speed Control Pattern",
      subtitle = "The Speed Pattern That Best Tracks NFL Production,\non the Three Routes in the Speed Control Score",
      caption = "Best Speed Control is drawn at the strength of the top 10% of receivers on each route.") +
    guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) + theme_paper()
}

#' Left: share of receivers who beat their draft expectation, by third of Speed Control. Right: every receiver.
#' label = receivers to name, each with his draft team's logo.
# Where those labels sit (left end, in data units), placed by hand clear of the points.
PAYOFF_SPOTS <- data.table(name = c("Puka Nacua", "Rashee Rice", "Jayden Reed", "Jaxon Smith-Njigba", "Marvin Mims", "Quentin Johnston", "Jalin Hyatt", "Ryan Flournoy", "Arian Smith"),
                           lx = c(1.0, 0.15, 1.1, -1.65, 1.2, -1.95, 0.15, 2.05, -1.95), ly = c(4.55, 3.2, 2.1, 2.4, -1.25, -2.0, -2.0, 3.0, 0.5))
fig_payoff <- function(d, label) {
  d <- copy(d)[, third := thirds(held_out)]
  rho_cv <- cor(d$held_out, d$production_adj, method = "spearman")
  lab <- d[name %in% label | held_out == min(held_out)]   # named stars + the lowest Speed Control
  lab <- merge(merge(lab, PAYOFF_SPOTS, by = "name"), player_art(lab$nfl_id), by = "nfl_id")
  s <- d[, .(n = .N, k = sum(production_adj > 0)), by = third][, `:=`(p = 100 * k / n)]
  a <- ggplot(s, aes(third, p, fill = third)) + geom_col(width = 0.7) + geom_text(aes(label = sprintf("%.0f%%", p)), vjust = -0.4, size = 6, fontface = "bold", colour = NAVY) +
    geom_text(aes(y = 3, label = sprintf("%d of %d", k, n), colour = third), size = 3.5) + scale_colour_manual(values = c(`Low Speed Control` = INK, Middle = INK, `High Speed Control` = "white"), guide = "none") +
    scale_fill_manual(values = THIRD_COL, guide = "none") + scale_x_discrete(labels = function(v) sub(" ", "\n", v)) + scale_y_continuous(limits = c(0, 100)) + labs(x = NULL, y = "Receivers Above Expectation (%)", subtitle = "Share Who Beat Expectation") + theme_paper()
  b <- ggplot(d, aes(held_out, production_adj)) + geom_hline(yintercept = 0, colour = GRAY) + geom_smooth(method = "lm", formula = y ~ x, colour = NAVY, fill = "#c9d3e0", linewidth = 1) +
    geom_segment(data = lab, aes(xend = lx + 0.16, yend = ly), colour = MUTED, linewidth = 0.4) +
    geom_point(aes(fill = third), shape = 21, colour = CREAM, size = 2.8) + geom_point(data = lab, aes(fill = third), shape = 21, colour = INK, stroke = 0.9, size = 2.8) +
    geom_label(data = lab, aes(lx + 0.4, ly, label = name), hjust = 0, size = 3.4, fontface = "bold", colour = INK, fill = CREAM, linewidth = 0, label.padding = unit(0.08, "lines")) +
    geom_point(data = lab, aes(lx + 0.16, ly), size = 13, colour = CREAM) + geom_art(aes(lx + 0.16, ly, image = logo), lab, box_w = 0.36, box_h = 0.36) +
    coord_cartesian(xlim = c(-2, 3.25), ylim = c(-2.3, 5)) +
    scale_fill_manual(values = THIRD_COL, guide = "none") + labs(x = "Speed Control Score (Held Out)", y = "Production Beyond Expectation (SD)", subtitle = sprintf("Every Receiver (Rank Correlation %.2f)", rho_cv)) + theme_paper()
  a + b + plot_layout(widths = c(1, 1.8)) + plot_annotation(title = "NFL Production Increases with Speed Control",
    subtitle = sprintf("Production: Snaps, Targets per Route and Yards per Route Beyond What Draft Pick and Class Predict\nSpeed Control Groups: All %d Receivers Split Into Equal Thirds by Held-Out Speed Control Score", nrow(d)),
    theme = theme_paper() + theme(plot.margin = margin(14, 18, 0.5, 14)))   # no footnote: the panels' own bottom margin is enough
}

#' Every slot sail rep, placed by yards from the sideline (x), yards downfield (depth) and seconds from the catch (tc).
#' The ball is tracked only in 2025; elsewhere the catch is put at the median tracked time (est = TRUE).
sail_reps <- function(tracking, scores) {
  d <- tracking[drill == "SLOT_SAIL_ROUTE_RIGHT"][, el := as.numeric(difftime(time, time[which(s >= MOVE_SPEED)[1]], units = "secs")), by = rep_id]
  d <- merge(d, ball_arrival(d), by = "rep_id", all.x = TRUE); setorder(d, rep_id, time)
  ct <- d[!is.na(catch_time), .(cs = el[which.min(abs(as.numeric(difftime(time, catch_time, units = "secs"))))]), by = rep_id]; med <- median(ct$cs)
  d <- merge(d, ct, by = "rep_id", all.x = TRUE); setorder(d, rep_id, time)
  d[, est := is.na(cs)][est == TRUE, cs := med][, `:=`(tc = el - cs, depth = (x - x[1]) * sign(x[.N] - x[1])), by = rep_id][, x := y]   # this drill breaks to the y = 0 sideline
  sc <- scores[!is.na(sail), .(nfl_id, sail)][, third := thirds(sail)]
  d <- merge(d[el >= 0, .(rep_id, nfl_id, attempt, est, tc, x, depth, s)], sc, by = "nfl_id"); setorder(d, rep_id, tc)
  f <- d[, { i <- which.min(abs(tc)); .(third = third[1], est = est[1], catch_s = s[i], up = depth[.N] - depth[i], after = tc[.N]) }, by = .(rep_id, nfl_id, attempt)]
  list(frames = d, facts = f, n_tracked = nrow(ct))
}

#' Header above each receiver's panels in fig_sail: draft-team logo, headshot, then his facts (L, named by panel).
sail_header <- function(ids, L) {
  h <- merge(data.table(nfl_id = ids, panel = factor(L, L)), player_art(ids), by = "nfl_id")
  ggplot(h) + geom_text(aes(0.44, 0.5, label = panel), hjust = 0, size = 4.6, fontface = "bold", lineheight = 1.05, colour = INK, family = "Helvetica") +
    geom_art(aes(0.17, 0, image = head), h, box_w = 0.9, box_h = 0.72, hjust = 0, vjust = 0) + geom_art(aes(0.07, 0.5, image = logo), h, box_w = 0.52, box_h = 0.55) +
    facet_wrap(~panel) + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") + theme_void() + theme(strip.text = element_blank())
}

#' Slot sail of a low and a high Speed Control receiver: path above, speed below, the rest of his third behind.
#' show = c(low name, high name); each must be in that third.
SAIL_KEY <- c(`Before the Catch` = NAVY, `After the Catch` = BLUE, `Other Receivers in His Third` = PALE)
fig_sail <- function(S, d_prod, show) {
  f <- merge(S$facts, d_prod[, .(nfl_id, name)], by = "nfl_id"); setorder(f, nfl_id, attempt)
  pick1 <- f[match(show, name)]
  pr <- d_prod[match(pick1$nfl_id, nfl_id)]
  L <- setNames(sprintf("%s\n%s\nPick %d · %s NFL Yards", show, pick1$third, pr$pick, format(pr$yards, big.mark = ",", trim = TRUE)), as.character(pick1$third))
  f <- f[third != "Middle"]; d <- S$frames[third != "Middle"][, shown := rep_id %in% pick1$rep_id]
  d[, panel := factor(L[as.character(third)], L)]; setorder(d, rep_id, tc)
  e <- d[shown == TRUE]; at <- e[, .SD[which.min(abs(tc))], by = panel]; end <- merge(e[, .SD[.N], by = panel], f[, .(rep_id, up)], by = "rep_id")
  med <- f[, lapply(.SD, median), by = third, .SDcols = c("catch_s", "up", "after")]; g <- function(k, v) med[third == k][[v]]
  a <- ggplot(mapping = aes(x, depth)) + annotate("segment", x = 0, xend = 0, y = 0, yend = 33, linewidth = 2, colour = GRAY) + annotate("text", x = -0.9, y = 8, label = "Sideline", angle = 90, size = 3.4, colour = MUTED) +
    geom_path(data = d[shown == FALSE], aes(group = rep_id), colour = PALE, linewidth = 0.5, alpha = 0.5) +
    geom_path(data = e[tc <= 0], colour = NAVY, linewidth = 2, lineend = "round") + geom_path(data = e[tc >= 0], colour = BLUE, linewidth = 2, lineend = "round") +
    geom_point(data = at, shape = 21, size = 4.5, fill = "white", colour = NAVY, stroke = 1.6) +
    ggrepel::geom_text_repel(data = at, aes(label = sprintf("Catch\n%.1f yd/s", s)), nudge_x = -5, nudge_y = -6, size = 3.8, fontface = "bold", colour = NAVY, lineheight = 0.95, bg.colour = CREAM, bg.r = 0.15, seed = 1) +
    geom_text(data = end, aes(x = 9.5, y = 31.5, label = sprintf("+%.0f Yards\nAfter the Catch", up)), size = 3.8, fontface = "bold", colour = BLUE, lineheight = 0.95) +
    geom_rect(data = data.table(k = factor(names(SAIL_KEY), names(SAIL_KEY))), aes(xmin = 10, xmax = 11, ymin = -60, ymax = -59, fill = k), inherit.aes = FALSE) +
    scale_fill_manual(values = SAIL_KEY, name = NULL) +
    facet_wrap(~panel) + scale_x_reverse(limits = c(24.5, -1.6), breaks = c(20, 15, 10, 5, 0)) + coord_equal(ylim = c(0, 34)) + labs(x = "Yards from the Sideline", y = "Yards Downfield") + theme_paper() +
    theme(strip.text = element_blank(), legend.position = "top", legend.justification = "left", legend.text = element_text(size = 14), legend.key.size = unit(0.5, "cm"), legend.margin = margin(0, 0, 8, 0))
  b <- ggplot(mapping = aes(tc, s)) + geom_vline(xintercept = 0, colour = GRAY) + geom_path(data = d[shown == FALSE], aes(group = rep_id), colour = PALE, linewidth = 0.5, alpha = 0.7) +
    geom_path(data = e[tc <= 0], colour = NAVY, linewidth = 1.8, lineend = "round") + geom_path(data = e[tc >= 0], colour = BLUE, linewidth = 1.8, lineend = "round") +
    geom_point(data = at, shape = 21, size = 4, fill = "white", colour = NAVY, stroke = 1.5) + facet_wrap(~panel) + coord_cartesian(xlim = c(-5.6, 2.3), ylim = c(0, 10)) + scale_x_continuous(breaks = -5:2) +
    labs(x = "Seconds from the Catch", y = "Speed (Yards per Second)") + theme_paper() + theme(strip.text = element_blank())
  body <- sail_header(pick1$nfl_id, L) / a / b + plot_layout(heights = c(0.32, 2.3, 1), guides = "collect") & theme(legend.position = "top", legend.justification = "left")
  body + plot_annotation(title = "Combine Slot Sail: Low vs High Speed Control", theme = theme_paper(),
    subtitle = sprintf("Left: %s's Rep with the Rest of the Low Speed Control Third.\nRight: %s's Rep with the High Third.", show[1], show[2]),
    caption = "Catch points are estimated.")
}

#' The top receivers by held-out Speed Control, with their production beyond draft expectation.
fig_leaderboard <- function(d, top = 10) {
  n_all <- nrow(d)
  b <- copy(d)[, pct := percentile(sc)][order(-sc)][1:top][, y := top + 1 - .I]
  b[, draft := ifelse(is.na(draft_round), "Undrafted", sprintf("Rd %d, #%d", draft_round, pick))]
  b[, has_prod := routes >= MIN_ROUTES]
  b <- merge(b, player_art(b$nfl_id), by = "nfl_id")
  X <- list(head = 0.36, name = 0.8, cls = 2.77, logo = 3.725, draft = 4.09, pct = 5.72, z = 6.5, prod = 8.38); XR <- 10.03   # columns, and the right edge
  BW <- 1.15   # length of a full bar
  hdr <- data.table(x = c(X$name, X$cls, X$draft, X$pct, X$z, X$prod),
                    lab = c("Receiver", "Class", "Draft", "Speed Control\nPercentile", "Speed Control\n(SD)", "Production vs\nExpected (SD)"),
                    hj = c(0, 0, 0, 0.5, 0, 0))
  pc <- function(v) pmax(-1.2, pmin(1.2, v))
  txt <- function(...) geom_text(..., family = "Helvetica")
  ggplot(b) +
    annotate("segment", x = 0, xend = XR, y = seq_len(top) - 0.5, yend = seq_len(top) - 0.5, colour = RULE, linewidth = 0.4, linetype = "dotted") +
    annotate("segment", x = 0, xend = XR, y = top + 0.5, yend = top + 0.5, colour = INK, linewidth = 0.9) +
    geom_art(aes(X$head, y - 0.5, image = head), b, box_w = 0.55, box_h = 0.35, vjust = 0) + geom_art(aes(X$logo, y, image = logo), b, box_w = 0.38, box_h = 0.3) +
    txt(aes(X$name, y, label = name, size = I(ifelse(nchar(name) > 18, 3.3, 3.9))), hjust = 0, fontface = "bold", colour = INK) +
    txt(aes(X$cls, y, label = draft_year), hjust = 0, size = 3.5, colour = DARK) +
    txt(aes(X$draft, y, label = draft), hjust = 0, size = 3.5, colour = DARK) +
    geom_tile(aes(X$pct, y, width = 1, height = 1, fill = I(pct_blue(pct))), colour = CREAM) +
    txt(aes(X$pct, y, label = round(pct)), size = 4.2, fontface = "bold", colour = "white") +
    geom_rect(aes(xmin = X$z, xmax = X$z + BW, ymin = y - 0.16, ymax = y + 0.16), fill = TRACK) +
    geom_rect(aes(xmin = X$z, xmax = X$z + BW * pmax(0, pmin(1, sc / 2.5)), ymin = y - 0.16, ymax = y + 0.16), fill = SKY) +
    txt(aes(X$z + BW + 0.08, y, label = sprintf("%+.1f", sc)), hjust = 0, size = 3.4, colour = INK) +
    annotate("segment", x = X$prod, xend = X$prod, y = 0.5, yend = top + 0.5, colour = "#8f8b80", linewidth = 0.4) +
    geom_rect(data = b[has_prod == TRUE], aes(xmin = X$prod, xmax = X$prod + BW * pc(production_adj) / 1.2, ymin = y - 0.16, ymax = y + 0.16, fill = production_adj > 0)) +
    txt(data = b[has_prod == TRUE], aes(X$prod + BW + 0.08, y, label = sprintf("%+.2f", production_adj)), hjust = 0, size = 3.4, colour = INK) +
    txt(data = b[has_prod == FALSE], aes(X$prod + 0.08, y, label = sprintf("Under %d NFL Routes", MIN_ROUTES)), hjust = 0, size = 3.1, fontface = "italic", colour = "#7d796f") +
    scale_fill_manual(values = c(`TRUE` = "#1757ac", `FALSE` = "#c23b3c"), guide = "none") +
    txt(data = hdr, aes(x, top + 0.7, label = lab, hjust = hj), size = 3.9, lineheight = 0.9, vjust = 0, fontface = "bold", colour = MUTED) +
    scale_x_continuous(limits = c(0, XR), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, top + 1.5), expand = c(0, 0)) + coord_cartesian(clip = "off") +
    labs(title = sprintf("Speed Control Outliers: Top %d by Draft-Adjusted Production Estimate", top),
         subtitle = sprintf("Held-Out Speed Control Score in SDs from His Draft-Class Mean,\nand Its Percentile Among All WRs. Top %d of %d, 2023-25.", top, n_all),
         caption = "Held out: each receiver is scored by a model fit without him.\nBars are capped at 2.5 SD (Speed Control) and 1.2 SD (production).",
         x = NULL, y = NULL) +
    theme_paper(11) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.text = element_blank())
}

#' Rank correlation of combine Speed Control with game routes, by route type.
ROUTE_LAB <- c(OUT = "Out", CORNER = "Corner", GO = "Go", CROSS = "Cross", SLANT = "Slant", HITCH = "Hitch", IN = "In", POST = "Post", ALL = "All Routes Pooled")
fig_game_transfer <- function(transfer) {
  d <- copy(transfer)[, `:=`(side = route %in% c("OUT", "CORNER"), all = route == "ALL")]
  d[, `:=`(y = 0, lab = sprintf("%s  (%d WRs, ~%d Plays Each)", ROUTE_LAB[route], receivers, routes))]
  d[!(all), y := frank(rho) + 0.6]
  d[, col := fcase(side, NAVY, all, GRAY, default = PALE)]
  d[, txt := gsub("[-+]0\\.00", "0.00", sprintf("%+.2f  [%+.2f, %+.2f]", rho, lo, hi))]
  ggplot(d, aes(y = y)) +
    geom_rect(data = d[(side)], aes(xmin = -Inf, xmax = Inf, ymin = y - 0.5, ymax = y + 0.5), fill = "#eaf3fe") +
    geom_vline(xintercept = 0, colour = "#8a9099", linewidth = 0.6) +
    geom_hline(yintercept = 0.8, colour = RULE, linewidth = 0.4) +
    geom_segment(aes(x = lo, xend = hi, yend = y, colour = I(col)), linewidth = 2.2, lineend = "round") +
    geom_point(aes(x = rho, colour = I(col)), size = 4.2) +
    geom_text(aes(x = -0.98, label = lab, fontface = ifelse(side | all, "bold", "plain")), hjust = 0, size = 4.6, colour = INK, family = "Helvetica") +
    geom_text(aes(x = 0.72, label = txt, colour = I(ifelse(side, NAVY, MUTED))), hjust = 1, size = 3.7, family = "Helvetica") +
    annotate("text", x = 0.02, y = max(d$y) + 0.95, lineheight = 0.95, label = "Shaded: Sideline-Breaking Routes,\nLike the Three Speed Control Drills", hjust = 0, size = 3.5, colour = NAVY, fontface = "bold", family = "Helvetica") +
    scale_x_continuous(limits = c(-0.98, 0.72), breaks = seq(-0.4, 0.4, 0.2), labels = function(x) sprintf("%+.1f", x)) +
    scale_y_continuous(limits = c(-0.6, max(d$y) + 1.5), expand = c(0, 0)) +
    labs(title = "Speed Control Translates to Corners and Outs in Games",
         subtitle = "Rank Correlation Between a Receiver's Combine Speed Control and\nthe Same Speed Pattern on His NFL Routes, with 90% Intervals",
         x = "Rank Correlation (ρ), Combine Score vs Game Routes", y = NULL,
         caption = "Game speed is from snap to throw, compared with the same route type, season and alignment. WRs with 8+ plays of the route.") +
    theme_paper() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank())
}

#' Variance in career outcomes explained by draft position, Speed Control and both.
fig_draft_vs_speed_control <- function(r2) {
  rows <- data.table(outcome = c("production", "tprr", "yprr", "targets_per_game", "route_participation", "snap_share"),
                     label = c("Overall Production", "Targets per Route", "Yards per Route", "Targets per Game", "Route Participation", "Snap Share"),
                     y = c(7.0, 5.8, 4.8, 3.8, 2.1, 1.1), bold = c(TRUE, rep(FALSE, 5)))
  t <- merge(r2, rows, by = "outcome")
  pos <- function(p) ifelse(p >= 0.995, "Positive in >99% of Resamples", sprintf("Positive in %.0f%% of Resamples", 100 * p))
  pct <- function(v, sign = FALSE) ifelse(!sign & v < 0, "~0%", sprintf(if (sign) "%+.1f%%" else "%.1f%%", 100 * v))   # R2 below zero: ~0%
  c3 <- t[, .(outcome, y, x = 3, v = both, big = pct(both), small = paste0(pct(gain, TRUE), " from Speed Control"))]
  d <- rbind(t[, .(outcome, y, x = 1, v = draft, big = pct(draft), small = "")],
             t[, .(outcome, y, x = 2, v = alone, big = pct(alone), small = pos(alone_positive))], c3)
  d[, ink := ifelse(v > 0.2, "white", INK)]; d[, ink2 := ifelse(v > 0.2, "#e3eefc", DARK)]
  hdr <- data.table(x = 1:3, label = c("Draft", "Speed Control", "Draft + Speed Control"),
                    sub = c("Draft Pick and Class", "On Its Own", "Both Together"))
  grp <- data.table(group = c("Production", "Playing Time"), y = c(7.85, 2.85))
  ggplot(d) +
    geom_tile(aes(x, y, fill = v), width = 0.94, height = 0.92, colour = CREAM, linewidth = 1.5) +
    annotate("rect", xmin = 2.53, xmax = 3.47, ymin = 0.6, ymax = 7.52, fill = NA, colour = NAVY, linewidth = 0.9) +
    geom_text(aes(x, y + ifelse(small == "", 0, 0.13), label = big, colour = I(ink)), size = 6.6, fontface = "bold", family = "Helvetica") +
    geom_text(data = d[small != ""], aes(x, y - 0.25, label = small, colour = I(ink2)), size = 3.1, family = "Helvetica") +
    geom_text(data = rows, aes(0.44, y, label = label, fontface = ifelse(bold, "bold", "plain")), hjust = 1, size = 5.1, colour = INK, family = "Helvetica") +
    geom_text(data = grp, aes(-0.55, y, label = group), hjust = 0, size = 4.8, fontface = "bold", colour = GRAY, family = "Helvetica") +
    geom_text(data = hdr, aes(x, 8.32, label = label), size = 6.1, fontface = "bold", colour = INK, family = "Helvetica") +
    geom_text(data = hdr, aes(x, 7.85, label = sub), size = 3.8, colour = MUTED, family = "Helvetica") +
    scale_fill_gradientn(colours = BLUES, values = c(0, .25, .5, .75, 1), limits = c(0, 0.45), oob = scales::squish, guide = "none") +
    scale_x_continuous(limits = c(-0.6, 3.52), expand = c(0, 0)) + scale_y_continuous(limits = c(0.55, 8.57), expand = c(0, 0)) +
    labs(title = "Speed Control Explains Variance in Career Production",
         subtitle = "How Much of Each Outcome Is Explained by Draft Position, by Speed Control, and by Both Together",
         caption = "R² from 10-fold cross-validation; ~0% = no better than predicting the average WR. Overall Production is not adjusted for the draft.\nResamples: share of 2,000 bootstraps with a positive Speed Control slope.") +
    theme_paper() + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.text = element_blank(), axis.title = element_blank())
}

#' One game route next to the same receiver's combine drill and the best Speed Control curve,
#' with his headshot and draft-team logo either side of the title.
fig_play_comparison <- function(pc, id) {
  key <- c(game = "NFC Championship Out Route", combine = "His Combine Rep", best = "Best Speed Control")
  col <- setNames(c(BLUE, GRAY, NAVY), key); lw <- setNames(c(1.7, 1.2, 1.2), key)
  d <- copy(pc$curves)[, series := factor(key[series], key)]
  a <- ggplot(d, aes(u, speed, colour = series, linewidth = series)) + geom_line() +
    scale_colour_manual(values = col) + scale_linewidth_manual(values = lw, guide = "none") + scale_x_continuous(breaks = seq(0, 100, 25)) +
    scale_y_continuous(limits = c(0, NA)) + labs(x = "Percent of the Route Completed", y = "Speed (Yards per Second)") +
    guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 3.2))) + theme_paper() +
    theme(legend.key.width = unit(1.6, "cm"), legend.text = element_text(size = 14.5), legend.position = "top", legend.justification = "left")
  t <- data.table(y = c(2.55, 1.2), v = c(pc$play_pct, pc$combine_pct) / 100,
                  label = c("NFC Championship\nOut Route", "JSN's Combine\nSpeed Out"),
                  big = sprintf("%.0f%%", c(pc$play_pct, pc$combine_pct)),
                  small = c(sprintf("Vs %s Completed\n%d NFL Out Routes", format(pc$n_routes, big.mark = ","), pc$season),
                            sprintf("Vs All %d Combine\nWRs on the Drill", pc$n_receivers)))
  t[, `:=`(ink = ifelse(v > 0.62, "white", INK), ink2 = ifelse(v > 0.62, "#e3eefc", DARK))]
  tb <- ggplot(t) +
    geom_tile(aes(1, y, fill = v), width = 0.94, height = 1.2, colour = CREAM, linewidth = 1.5) +
    geom_text(aes(1, y + 0.2, label = big, colour = I(ink)), size = 7.4, fontface = "bold", family = "Helvetica") +
    geom_text(aes(1, y - 0.25, label = small, colour = I(ink2)), size = 3.5, lineheight = 0.92, family = "Helvetica") +
    geom_text(aes(-0.62, y, label = label), hjust = 0, size = 5.7, lineheight = 0.95, fontface = "bold", colour = INK, family = "Helvetica") +
    annotate("text", x = 0.45, y = 4.0, label = "Speed Control Percentile", size = 6.1, fontface = "bold", colour = INK, family = "Helvetica") +
    annotate("text", x = 0.45, y = 3.5, label = "Higher = Speed Closer to the\nBest Speed Control Pattern", size = 5, lineheight = 0.95, colour = MUTED, family = "Helvetica") +
    scale_fill_gradientn(colours = BLUES, limits = c(0, 1), guide = "none") +
    scale_x_continuous(limits = c(-0.64, 1.5), expand = c(0, 0)) + scale_y_continuous(limits = c(0.5, 4.25), expand = c(0, 0)) +
    theme_void(base_family = "Helvetica")
  p <- (a | tb) + plot_layout(widths = c(2, 1.15)) +
    plot_annotation(title = "Jaxon Smith-Njigba: From the Combine to the NFC Championship",
      subtitle = "His 14-Yard Out on 2nd & 10 with 3:05 Left Against the Rams,\nNext to His Combine Speed Out and the Best Speed Control Pattern",
      caption = "Game speed is from snap to catch.",
      theme = theme_paper())
  art <- player_art(id)
  inch <- function(x) unit(x, "inches"); top <- function(x) unit(1, "npc") - inch(x)
  corner <- function(p, file, left, right) p + inset_element(ggplot() + geom_art(aes(0.5, 0.5, image = file), data.table(file), box_w = 0.95, box_h = 0.8) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") + theme_void(), left, top(1), right, top(0.2), align_to = "full")
  p <- wrap_elements(full = patchworkGrob(p)) + theme(plot.margin = margin(0, 0, 0, 0))
  corner(corner(p, art$head, inch(0.2), inch(1.15)), art$logo, top(1.15), top(0.2)) + plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0)))
}

#' The drafted receivers Speed Control moves furthest up and down.
fig_redraft <- function(rb, k = 10) {
  b <- copy(rb$board)
  pick_side <- function(up) {
    x <- if (up) b[log_change > 0][order(-log_change)] else b[log_change < 0][order(log_change)]
    x[seq_len(min(k, .N))][, `:=`(r = .I, panel = if (up) "Predicted Gems" else "Predicted Overvaluations")]
  }
  t <- rbind(pick_side(TRUE), pick_side(FALSE))[, panel := factor(panel, c("Predicted Gems", "Predicted Overvaluations"))]
  pct_lab <- function(v) sprintf("%.0f%%", pmin(99, pmax(1, round(v))))
  t[, `:=`(spots = sprintf("%s %.1f\u00D7", ifelse(log_change > 0, "\u25B2", "\u25BC"), exp(abs(log_change))), mag = abs(log_change),
           cls = sprintf("%d Class", draft_year), p1 = sprintf("#%d", pick),
           p2 = ifelse(redraft_pick > 262, "#262+", sprintf("#%d", round(redraft_pick))), z1 = pct_lab(sc_pct), z2 = pct_lab(prod_pct))]
  # * = no regular-season routes, so production rests on the shrinkage prior
  t[routes == 0, name := paste0(name, "*")]
  note <- if (t[, any(routes == 0)]) "\n* No regular-season routes run." else ""
  top <- max(t$mag)
  t[, fill := ifelse(log_change > 0, scales::col_numeric(c("#bfe5cd", "#14713f"), c(0, top))(mag),
                               scales::col_numeric(c("#f6c9c4", "#a8302a"), c(0, top))(mag))]
  t[, ink := ifelse(mag >= top / 2, "white", INK)]
  t <- merge(t, player_art(t$nfl_id), by = "nfl_id")
  X <- c(name = 1.12, p1 = 3.88, p2 = 4.61, z1 = 5.48, z2 = 6.47); XR <- 6.96
  hd <- CJ(panel = levels(t$panel), v = names(X), sorted = FALSE)[, `:=`(x = X[v], lab = c(name = "Player", p1 = "Pick", p2 = "Re-Draft", z1 = "Speed\nControl\nPercentile", z2 = "Production\nBeyond\nExp.\nPercentile")[v])]
  hd <- rbind(hd, data.table(panel = levels(t$panel), v = "s", x = 0, lab = c("Times\nEarlier", "Times\nLater")))[, panel := factor(panel, levels(t$panel))]
  num <- function(col) geom_text(data = t, aes(X[[col]], r, label = .data[[col]]), size = 4.4, colour = INK, family = "Helvetica")
  pct <- function(col, v) list(
    geom_tile(data = t, aes(X[[col]], r, fill = I(pct_blue(.data[[v]]))), width = 0.82, height = 1, colour = CREAM, linewidth = 1.2),
    geom_text(data = t, aes(X[[col]], r, label = .data[[col]], colour = I(ifelse(.data[[v]] >= 55, "white", INK))), size = 4.8, fontface = "bold", family = "Helvetica"))
  ggplot(t) +
    geom_tile(aes(0, r, fill = I(fill)), width = 0.82, height = 1, colour = CREAM, linewidth = 1.2) +
    geom_text(aes(0, r, label = spots, colour = I(ink)), size = 4.6, fontface = "bold", family = "Helvetica") +
    annotate("segment", x = -0.41, xend = X[["z1"]] + 0.03, y = seq_len(k) + 0.5, yend = seq_len(k) + 0.5, colour = RULE, linewidth = 0.4, linetype = "dotted") +
    geom_art(aes(0.76, r + 0.5, image = head), t, box_w = 0.62, box_h = 0.46, vjust = 0) + geom_art(aes(3.32, r, image = logo), t, box_w = 0.38, box_h = 0.33) +
    geom_text(aes(X[["name"]], r - 0.13, label = name, size = I(ifelse(nchar(name) > 18, 3.5, 4.2))), hjust = 0, fontface = "bold", colour = INK, family = "Helvetica") +
    geom_text(aes(X[["name"]], r + 0.24, label = cls), hjust = 0, size = 3.2, colour = MUTED, family = "Helvetica") +
    num("p1") + num("p2") + pct("z1", "sc_pct") + pct("z2", "prod_pct") + annotate("segment", x = -0.41, xend = XR - 0.02, y = 0.5, yend = 0.5, colour = INK, linewidth = 0.9) +
    geom_text(data = hd, aes(x, 0.36, label = lab, hjust = ifelse(v == "name", 0, 0.5)), vjust = 0, size = 3.9, fontface = "bold", colour = MUTED, family = "Helvetica", lineheight = 0.9) +
    facet_wrap(~panel, nrow = 1) + scale_y_reverse(limits = c(k + 0.5, -1.4), expand = c(0, 0)) + scale_x_continuous(limits = c(-0.43, XR), expand = c(0, 0)) +
    labs(title = "Speed Control Re-Draft:\nWe Identify Several Well-Known Steals and Underperformers",
         subtitle = sprintf("The %d Drafted WRs Speed Control Moves Furthest Up and Down for Their Pick, 2023-25 Classes Together.\n+1 SD of Speed Control = Re-Drafted About %d%% Earlier", k, round(100 * (1 - rb$m))),
         caption = paste0(sprintf("Re-Draft: actual pick × %.2f ^ (Speed Control z); 262+ = past the last pick. Percentiles: Speed Control within class, production among all %d WRs.", rb$m, rb$n), note)) +
    theme_paper() + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.text = element_blank(), axis.title = element_blank(),
                          strip.text = element_text(size = 20, hjust = 0.5, margin = margin(2, 0, 2, 0)), panel.spacing = unit(1.2, "lines"),
                          plot.title = element_text(size = 23), plot.caption = element_text(hjust = 0.5), plot.margin = margin(8, 8, 6, 8))
}

#' Font for one weight of the thumbnail's typeface: Avenir Next Condensed (macOS), or Helvetica where it is not installed.
thumb_font <- function(style) {
  f <- systemfonts::system_fonts()
  f <- f[f$family == "Avenir Next Condensed" & f$style == style, ]
  if (!nrow(f)) return("Helvetica")
  name <- paste("Thumb", style)
  if (!name %in% systemfonts::registry_fonts()$family) systemfonts::register_font(name, plain = list(f$path[1], f$index[1]))
  name
}

#' Submission thumbnail: the slot sail reps of a low and a high Speed Control receiver, side by side.
#' show = c(left name, right name). Positions are on a 560 x 280 grid from the top left; save_figure's dpi sets the resolution.
fig_thumbnail <- function(S, d_prod, show, w = 560, h = 280, dpi = 100) {
  YD <- 6.3; BASE <- 206; BAR <- 212   # grid units per yard, the line where the routes start, top of the title bar
  f <- merge(S$facts, d_prod[, .(nfl_id, name, pick, yards)], by = "nfl_id"); setorder(f, nfl_id, attempt)
  p <- f[match(show, name)][, `:=`(side = c(w / 2 - 15, w - 15), line = c("#8a94a6", "#4da3ff"), ink = c(NAVY, "white"))]   # side = the sideline
  r <- merge(S$frames[, .(rep_id, tc, x, depth)], p[, .(rep_id, side, line)], by = "rep_id"); setorder(r, side, tc)
  r[, `:=`(px = side - x * YD, py = BASE - depth * YD)]
  at <- r[, .SD[which.min(abs(tc))], by = side]
  txt <- function(x, y, label, px, style, colour, hjust = 0) annotate("text", x = x, y = y, label = label, size = px * 72 / dpi / .pt, family = thumb_font(style), colour = colour, hjust = hjust, vjust = 0)
  box <- function(x1, x2, y1, y2, fill) annotate("rect", xmin = x1, xmax = x2, ymin = y1, ymax = y2, fill = fill)
  px_lwd <- function(px) px * 96 / dpi / .pt * 72.27 / 96   # grid units to ggplot linewidth
  ggplot(r, aes(px, py)) + box(0, w / 2, 0, h, "#e9edf3") + box(w / 2, w, 0, h, NAVY) +
    box(p$side[1], w / 2, 0, BAR, "#aeb7c6") + box(p$side[2], w, 0, BAR, "white") +
    geom_path(aes(group = side, colour = I(line)), linewidth = px_lwd(6.5), lineend = "round", linejoin = "round") +
    geom_point(data = at, aes(colour = I(line)), shape = 21, fill = "white", size = 3, stroke = 1.3) +
    txt(p$side - 250, 31, sprintf("PICK %d", p$pick), 30, "Heavy", p$ink) +
    txt(p$side - 250, 49, toupper(p$name), 13.5, "Bold", p$ink) +
    txt(p$side - 250, 65, paste(format(p$yards, big.mark = ",", trim = TRUE), "yards"), 13.5, "Medium", p$ink) +
    box(0, w, BAR, h, "#071530") + txt(w / 2, 247, "NO DBs, NO PROBLEM", 38, "Heavy", "white", 0.5) +
    txt(w / 2, 268.5, "The Sideline Still Covers Combine Receivers", 16.5, "Demi Bold", "#bcd3f2", 0.5) +
    scale_x_continuous(limits = c(0, w), expand = c(0, 0)) + scale_y_reverse(limits = c(h, 0), expand = c(0, 0)) +
    theme_void() + theme(plot.margin = margin(0, 0, 0, 0))
}
