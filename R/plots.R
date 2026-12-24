# The paper's figures. Each fig_ function takes tables the scripts wrote and returns a plot.
if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break   # labels use ² and ρ
NAVY <- "#00205B"; BLUE <- "#2a6fdb"; SKY <- "#7FB5E6"; GRAY <- "#7C7E7F"; PALE <- "#c3c8cf"
DRILL_NAME <- c(SPEED_OUT_ROUTE_LEFT = "Speed out", SLOT_SAIL_ROUTE_RIGHT = "Slot sail", POST_CORNER_ROUTE_RIGHT = "Post-corner")
THIRDS <- c("Low Speed Control", "Middle", "High Speed Control")
THIRD_COL <- setNames(c(PALE, SKY, NAVY), THIRDS)
thirds <- function(x) cut(x, quantile(x, c(0, 1/3, 2/3, 1), na.rm = TRUE), include.lowest = TRUE, labels = THIRDS)

theme_paper <- function(size = 12) theme_minimal(base_size = size, base_family = "Helvetica") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e6e9ee", linewidth = 0.4),
        text = element_text(colour = "#14213d"), axis.text = element_text(colour = "#5b6068"),
        plot.title = element_text(face = "bold", size = size * 1.35, colour = NAVY, hjust = 0.5), plot.title.position = "plot",
        plot.subtitle = element_text(colour = "#5b6068", hjust = 0.5, margin = margin(b = 10)), strip.text = element_text(face = "bold", size = size, hjust = 0),
        plot.caption = element_text(colour = "#5b6068", hjust = 0, size = size * 0.75), plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), plot.margin = margin(14, 18, 12, 14))

save_figure <- function(plot, name, width, height, dpi = 200) {
  ggsave(here::here("figures", paste0(name, ".png")), plot, width = width, height = height, dpi = dpi, bg = "white", device = ragg::agg_png)
  cat("figures/", name, ".png\n", sep = "")
}

#' Average vs best Speed Control speed curve on each drill.
fig_best_speed_control <- function(curves) {
  d <- curves[, .(avg = mean(average), best = mean(best)), by = .(drill, grid)][, `:=`(u = 100 * (grid - 1) / (N_GRID - 1), drill = factor(DRILL_NAME[drill], DRILL_NAME))]
  ggplot(d, aes(u)) + geom_ribbon(aes(ymin = avg, ymax = pmax(avg, best), fill = "Faster than average")) +
    geom_ribbon(aes(ymin = pmin(avg, best), ymax = avg, fill = "Slower than average")) +
    geom_line(aes(y = avg, colour = "Average receiver"), linewidth = 0.8) + geom_line(aes(y = best, colour = "Best Speed Control"), linewidth = 1.3) +
    facet_wrap(~drill) + scale_fill_manual(values = c(`Faster than average` = "#bcd7f2", `Slower than average` = "#e3e5e8")) +
    scale_colour_manual(values = c(`Best Speed Control` = NAVY, `Average receiver` = GRAY), breaks = c("Best Speed Control", "Average receiver")) +
    scale_y_continuous(limits = c(0, NA)) + labs(x = "Percent of the rep completed", y = "Speed (yards per second)", title = "Each route has its own Speed Control pattern",
      subtitle = "The speed pattern that best tracks NFL production, on the three routes in the Speed Control score",
      caption = "Best Speed Control is drawn at the strength of the top 10% of receivers on each route. Average of the 2023-25 classes.") + theme_paper()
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
    geom_text(aes(y = 3, label = sprintf("%d of %d", k, n), colour = third), size = 3.5) + scale_colour_manual(values = c(`Low Speed Control` = "#14213d", Middle = "#14213d", `High Speed Control` = "white"), guide = "none") +
    scale_fill_manual(values = THIRD_COL, guide = "none") + scale_y_continuous(limits = c(0, 100)) + labs(x = NULL, y = "Receivers above expectation (%)", subtitle = "Share who beat expectation") + theme_paper()
  b <- ggplot(d, aes(held_out, production_adj)) + geom_hline(yintercept = 0, colour = GRAY) + geom_smooth(method = "lm", formula = y ~ x, colour = NAVY, fill = "#dfe9f6", linewidth = 1) +
    geom_segment(data = lab, aes(xend = lx + 0.16, yend = ly), colour = "#5b6068", linewidth = 0.4) +
    geom_point(aes(fill = third), shape = 21, colour = "white", size = 2.8) + geom_point(data = lab, aes(fill = third), shape = 21, colour = "#14213d", stroke = 0.9, size = 2.8) +
    geom_label(data = lab, aes(lx + 0.4, ly, label = name), hjust = 0, size = 3.4, fontface = "bold", colour = "#14213d", fill = "white", linewidth = 0, label.padding = unit(0.08, "lines")) +
    geom_point(data = lab, aes(lx + 0.16, ly), size = 13, colour = "white") + geom_art(aes(lx + 0.16, ly, image = logo), lab, box_w = 0.36, box_h = 0.36) +
    coord_cartesian(xlim = c(-2, 3.25), ylim = c(-2.3, 5)) +
    scale_fill_manual(values = THIRD_COL, guide = "none") + labs(x = "Speed Control score (held out)", y = "Production beyond expectation (SD)", subtitle = sprintf("Every receiver (rank correlation %.2f)", rho_cv)) + theme_paper()
  a + b + plot_layout(widths = c(1, 1.8)) + plot_annotation(title = "Speed Control and NFL Production",
    subtitle = sprintf("Production: snaps, targets per route and yards per route beyond what draft pick and class predict\nSpeed Control groups: all %d receivers split into equal thirds by their held-out Speed Control score (scored without seeing the receiver)", nrow(d)),
    caption = LOGO_NOTE, theme = theme_paper())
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
  ggplot(h) + geom_text(aes(0.44, 0.5, label = panel), hjust = 0, size = 3.9, fontface = "bold", lineheight = 1.05, colour = "#14213d", family = "Helvetica") +
    geom_art(aes(0.17, 0, image = head), h, box_w = 0.9, box_h = 0.72, hjust = 0, vjust = 0) + geom_art(aes(0.07, 0.5, image = logo), h, box_w = 0.52, box_h = 0.55) +
    facet_wrap(~panel) + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") + theme_void() + theme(strip.text = element_blank())
}

#' Slot sail of a low and a high Speed Control receiver: path above, speed below, the rest of his third behind.
#' show = c(low name, high name); each must be in that third.
SAIL_KEY <- c(`Before the catch` = NAVY, `After the catch` = BLUE, `Other receivers in his third` = PALE)
fig_sail <- function(S, d_prod, show) {
  f <- merge(S$facts, d_prod[, .(nfl_id, name)], by = "nfl_id"); setorder(f, nfl_id, attempt)
  pick1 <- f[match(show, name)]
  pr <- d_prod[match(pick1$nfl_id, nfl_id)]
  L <- setNames(sprintf("%s\n%s\nPick %d · %s NFL yards", show, pick1$third, pr$pick, format(pr$yards, big.mark = ",", trim = TRUE)), as.character(pick1$third))
  f <- f[third != "Middle"]; d <- S$frames[third != "Middle"][, shown := rep_id %in% pick1$rep_id]
  d[, panel := factor(L[as.character(third)], L)]; setorder(d, rep_id, tc)
  e <- d[shown == TRUE]; at <- e[, .SD[which.min(abs(tc))], by = panel]; end <- merge(e[, .SD[.N], by = panel], f[, .(rep_id, up)], by = "rep_id")
  med <- f[, lapply(.SD, median), by = third, .SDcols = c("catch_s", "up", "after")]; g <- function(k, v) med[third == k][[v]]
  a <- ggplot(mapping = aes(x, depth)) + annotate("segment", x = 0, xend = 0, y = 0, yend = 33, linewidth = 2, colour = GRAY) + annotate("text", x = -0.9, y = 8, label = "Sideline", angle = 90, size = 3.4, colour = "#5b6068") +
    geom_path(data = d[shown == FALSE], aes(group = rep_id), colour = PALE, linewidth = 0.5, alpha = 0.5) +
    geom_path(data = e[tc <= 0], colour = NAVY, linewidth = 2, lineend = "round") + geom_path(data = e[tc >= 0], colour = BLUE, linewidth = 2, lineend = "round") +
    geom_point(data = at, shape = 21, size = 4.5, fill = "white", colour = NAVY, stroke = 1.6) +
    ggrepel::geom_text_repel(data = at, aes(label = sprintf("Catch\n%.1f yd/s", s)), nudge_x = -5, nudge_y = -6, size = 3.8, fontface = "bold", colour = NAVY, lineheight = 0.95, bg.colour = "white", bg.r = 0.15, seed = 1) +
    geom_text(data = end, aes(x = 9.5, y = 31.5, label = sprintf("+%.0f yards\nafter the catch", up)), size = 3.8, fontface = "bold", colour = BLUE, lineheight = 0.95) +
    geom_rect(data = data.table(k = factor(names(SAIL_KEY), names(SAIL_KEY))), aes(xmin = 10, xmax = 11, ymin = -60, ymax = -59, fill = k), inherit.aes = FALSE) +
    scale_fill_manual(values = SAIL_KEY, name = NULL) +
    facet_wrap(~panel) + scale_x_reverse(limits = c(24.5, -1.6), breaks = c(20, 15, 10, 5, 0)) + coord_equal(ylim = c(0, 34)) + labs(x = "Yards from the sideline", y = "Yards downfield") + theme_paper() +
    theme(strip.text = element_blank(), legend.position = "top", legend.justification = "left", legend.text = element_text(size = 12), legend.key.size = unit(0.5, "cm"), legend.margin = margin(0, 0, 8, 0))
  b <- ggplot(mapping = aes(tc, s)) + geom_vline(xintercept = 0, colour = GRAY) + geom_path(data = d[shown == FALSE], aes(group = rep_id), colour = PALE, linewidth = 0.5, alpha = 0.7) +
    geom_path(data = e[tc <= 0], colour = NAVY, linewidth = 1.8, lineend = "round") + geom_path(data = e[tc >= 0], colour = BLUE, linewidth = 1.8, lineend = "round") +
    geom_point(data = at, shape = 21, size = 4, fill = "white", colour = NAVY, stroke = 1.5) + facet_wrap(~panel) + coord_cartesian(xlim = c(-5.6, 2.3), ylim = c(0, 10)) + scale_x_continuous(breaks = -5:2) +
    labs(x = "Seconds from the catch", y = "Speed (yards per second)") + theme_paper() + theme(strip.text = element_blank())
  body <- sail_header(pick1$nfl_id, L) / a / b + plot_layout(heights = c(0.32, 2.3, 1), guides = "collect") & theme(legend.position = "top", legend.justification = "left")
  body + plot_annotation(title = "Combine Slot Sail: Low vs High Speed Control", theme = theme_paper(),
    subtitle = sprintf("Left: %s's rep with the rest of the low Speed Control third. Right: %s's rep with the high third.", show[1], show[2]),
    caption = paste("Catch points are estimated: the ball is tracked only in 2025. NFL yards are 2023-25.", LOGO_NOTE))
}

#' The top receivers by held-out Speed Control, with their production beyond draft expectation.
fig_leaderboard <- function(d, top = 10) {
  n_all <- nrow(d)
  b <- copy(d)[, pct := percentile(sc)][order(-sc)][1:top][, y := top + 1 - .I]
  b[, draft := ifelse(is.na(draft_round), "Undrafted", sprintf("Rd %d, #%d", draft_round, pick))]
  b[, has_prod := routes >= MIN_ROUTES]
  b <- merge(b, player_art(b$nfl_id), by = "nfl_id")
  X <- list(head = 0.36, name = 0.76, cls = 2.61, logo = 3.33, draft = 3.86, pct = 5.36, z = 6.16, prod = 8.16)
  XR <- 11.01   # right edge: the "under 20 NFL routes" note ends about X$prod + 2.65
  BW <- 1.6
  hdr <- data.table(x = c(X$name, X$cls, X$draft, X$pct, X$z, X$prod + 0.95),
                    lab = c("Receiver", "Class", "Draft", "Speed Control\npercentile", "Speed Control (SD)", "Production vs expected (SD)"),
                    hj = c(0, 0, 0, 0.5, 0, 0.5))
  pc <- function(v) pmax(-1.2, pmin(1.2, v))
  txt <- function(...) geom_text(..., family = "Helvetica")
  ggplot(b) +
    annotate("segment", x = 0, xend = XR, y = seq_len(top) - 0.5, yend = seq_len(top) - 0.5, colour = "#d5d9df", linewidth = 0.4) +
    annotate("segment", x = 0, xend = XR, y = top + 0.5, yend = top + 0.5, colour = "#14213d", linewidth = 0.9) +
    geom_art(aes(X$head, y - 0.5, image = head), b, box_w = 0.55, box_h = 0.35, vjust = 0) + geom_art(aes(X$logo, y, image = logo), b, box_w = 0.36, box_h = 0.29) +
    txt(aes(X$name, y, label = name, size = I(ifelse(nchar(name) > 18, 3.3, 3.9))), hjust = 0, fontface = "bold", colour = "#14213d") +
    txt(aes(X$cls, y, label = draft_year), hjust = 0, size = 3.5, colour = "#3d4450") +
    txt(aes(X$draft, y, label = draft), hjust = 0, size = 3.5, colour = "#3d4450") +
    geom_tile(aes(X$pct, y, width = 0.85, height = 1), fill = NAVY, colour = "white") +
    txt(aes(X$pct, y, label = round(pct)), size = 4.2, fontface = "bold", colour = "white") +
    geom_rect(aes(xmin = X$z, xmax = X$z + BW, ymin = y - 0.16, ymax = y + 0.16), fill = "#eef0f3") +
    annotate("segment", x = X$z + BW / 2, xend = X$z + BW / 2, y = 0.55, yend = top + 0.45, colour = "#b9c0c9", linewidth = 0.4) +
    geom_rect(aes(xmin = X$z + BW / 2, xmax = X$z + BW / 2 + (BW / 2) * pmax(-1, pmin(1, sc / 2.5)), ymin = y - 0.16, ymax = y + 0.16), fill = SKY) +
    txt(aes(X$z + BW + 0.08, y, label = sprintf("%+.1f", sc)), hjust = 0, size = 3.3, colour = "#3d4450") +
    annotate("segment", x = X$prod + 0.6, xend = X$prod + 0.6, y = 0.55, yend = top + 0.45, colour = "#b9c0c9", linewidth = 0.4) +
    geom_rect(data = b[has_prod == TRUE], aes(xmin = X$prod + 0.6, xmax = X$prod + 0.6 + 0.5 * pc(production_adj), ymin = y - 0.16, ymax = y + 0.16, fill = production_adj > 0)) +
    txt(data = b[has_prod == TRUE], aes(X$prod + 1.3, y, label = sprintf("%+.2f", production_adj)), hjust = 0, size = 3.4, colour = "#14213d") +
    txt(data = b[has_prod == FALSE], aes(X$prod + 1.3, y, label = sprintf("under %d NFL routes", MIN_ROUTES)), hjust = 0, size = 3.1, fontface = "italic", colour = "#9aa0a8") +
    scale_fill_manual(values = c(`TRUE` = "#1757ac", `FALSE` = "#c23b3c"), guide = "none") +
    txt(data = hdr, aes(x, top + 0.95, label = lab, hjust = hj), size = 3.2, lineheight = 0.9, vjust = 0.5, fontface = "bold", colour = "#5b6068") +
    scale_x_continuous(limits = c(0, XR), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, top + 1.4), expand = c(0, 0)) +
    labs(title = "Speed Control Leaderboard",
         subtitle = sprintf("Held-out Speed Control score in SDs from his draft-class mean, and its percentile among all WRs. Top %d of %d, 2023-25.", top, n_all),
         caption = sprintf("Held out: each receiver is scored by a model fit without him. Production vs expected: snaps, targets per route and\nyards per route beyond what draft pick and class predict. Shown for WRs with %d+ NFL routes. %s\nBar lengths are capped at 2.5 SD (Speed Control) and 1.2 SD (production); the numbers are not.", MIN_ROUTES, LOGO_NOTE),
         x = NULL, y = NULL) +
    theme_paper(11) + theme(panel.grid.major = element_blank(), axis.text = element_blank())
}

#' Rank correlation of combine Speed Control with game routes, by route type.
ROUTE_LAB <- c(OUT = "Out", CORNER = "Corner", GO = "Go", CROSS = "Cross", SLANT = "Slant", HITCH = "Hitch", IN = "In", POST = "Post", ALL = "All routes pooled")
fig_game_transfer <- function(transfer) {
  d <- copy(transfer)[, `:=`(side = route %in% c("OUT", "CORNER"), all = route == "ALL")]
  d[, `:=`(y = 0, lab = sprintf("%s  (%d WRs, ~%d plays each)", ROUTE_LAB[route], receivers, routes))]
  d[!(all), y := frank(rho) + 0.6]
  d[, col := fcase(side, NAVY, all, GRAY, default = PALE)]
  d[, txt := gsub("[-+]0\\.00", "0.00", sprintf("%+.2f  [%+.2f, %+.2f]", rho, lo, hi))]
  ggplot(d, aes(y = y)) +
    geom_rect(data = d[(side)], aes(xmin = -Inf, xmax = Inf, ymin = y - 0.5, ymax = y + 0.5), fill = "#eaf3fe") +
    geom_vline(xintercept = 0, colour = "#8a9099", linewidth = 0.6) +
    geom_hline(yintercept = 0.8, colour = "#d5d9df", linewidth = 0.4) +
    geom_segment(aes(x = lo, xend = hi, yend = y, colour = I(col)), linewidth = 2.2, lineend = "round") +
    geom_point(aes(x = rho, colour = I(col)), size = 4.2) +
    geom_text(aes(x = -0.86, label = lab, fontface = ifelse(side | all, "bold", "plain")), hjust = 0, size = 3.9, colour = "#14213d", family = "Helvetica") +
    geom_text(aes(x = 0.72, label = txt, colour = I(ifelse(side, NAVY, "#5b6068"))), hjust = 1, size = 3.7, family = "Helvetica") +
    annotate("text", x = 0.02, y = max(d$y) + 0.85, label = "Shaded: sideline-breaking routes, like the three Speed Control drills", hjust = 0, size = 3.5, colour = NAVY, fontface = "bold", family = "Helvetica") +
    scale_x_continuous(limits = c(-0.86, 0.72), breaks = seq(-0.4, 0.4, 0.2), labels = function(x) sprintf("%+.1f", x)) +
    scale_y_continuous(limits = c(-0.6, max(d$y) + 1.1), expand = c(0, 0)) +
    labs(title = "Speed Control in Games",
         subtitle = "Rank correlation between a receiver's combine Speed Control and the same speed pattern on his NFL routes, with 90% intervals",
         x = "Rank correlation (ρ), combine score vs game routes", y = NULL,
         caption = "Game speed from snap to throw, compared with routes of the same type, season and alignment (wide or slot), scored the same way\nas the combine. No pre-snap motion; plays with a man or zone coverage label. WRs with 8+ plays of the route, 2023-25 regular seasons.") +
    theme_paper() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank())
}

#' Variance in career outcomes explained by draft position, Speed Control and both.
fig_draft_vs_speed_control <- function(r2) {
  rows <- data.table(outcome = c("production", "tprr", "yprr", "targets_per_game", "route_participation", "snap_share"),
                     label = c("Overall production", "Targets per route", "Yards per route", "Targets per game", "Route participation", "Snap share"),
                     y = c(7.0, 5.8, 4.8, 3.8, 2.1, 1.1), bold = c(TRUE, rep(FALSE, 5)))
  t <- merge(r2, rows, by = "outcome")
  pos <- function(p) ifelse(p >= 0.995, "positive in >99% of resamples", sprintf("positive in %.0f%% of resamples", 100 * p))
  pct <- function(v, sign = FALSE) ifelse(!sign & v < 0, "~0%", sprintf(if (sign) "%+.1f%%" else "%.1f%%", 100 * v))   # R2 below zero: ~0%
  c3 <- t[, .(outcome, y, x = 3, v = both, big = pct(both), small = paste0(pct(gain, TRUE), " from Speed Control"))]
  d <- rbind(t[, .(outcome, y, x = 1, v = draft, big = pct(draft), small = "")],
             t[, .(outcome, y, x = 2, v = alone, big = pct(alone), small = pos(alone_positive))], c3)
  d[, ink := ifelse(v > 0.2, "white", "#14213d")]; d[, ink2 := ifelse(v > 0.2, "#e3eefc", "#3d4450")]
  hdr <- data.table(x = 1:3, label = c("Draft", "Speed Control", "Draft + Speed Control"),
                    sub = c("draft pick and class", "on its own", "both together"))
  grp <- data.table(group = c("PRODUCTION", "PLAYING TIME"), y = c(7.85, 2.85))
  ggplot(d) +
    geom_tile(aes(x, y, fill = v), width = 0.94, height = 0.92, colour = "white", linewidth = 1.5) +
    annotate("rect", xmin = 2.53, xmax = 3.47, ymin = 0.6, ymax = 7.52, fill = NA, colour = NAVY, linewidth = 0.9) +
    geom_text(aes(x, y + ifelse(small == "", 0, 0.13), label = big, colour = I(ink)), size = 6.6, fontface = "bold", family = "Helvetica") +
    geom_text(data = d[small != ""], aes(x, y - 0.25, label = small, colour = I(ink2)), size = 3.1, family = "Helvetica") +
    geom_text(data = rows, aes(0.44, y, label = label, fontface = ifelse(bold, "bold", "plain")), hjust = 1, size = 4.4, colour = "#14213d", family = "Helvetica") +
    geom_text(data = grp, aes(-0.55, y, label = group), hjust = 0, size = 4.1, fontface = "bold", colour = GRAY, family = "Helvetica") +
    geom_text(data = hdr, aes(x, 8.95, label = label), size = 5.4, fontface = "bold", colour = NAVY, family = "Helvetica") +
    geom_text(data = hdr, aes(x, 8.55, label = sub), size = 3.1, colour = "#5b6068", family = "Helvetica") +
    scale_fill_gradientn(colours = c("#eef5fe", "#b6d5f8", "#6aabf1", "#2370cd", "#0f4a96"), values = c(0, .25, .5, .75, 1), limits = c(0, 0.45), oob = scales::squish, guide = "none") +
    scale_x_continuous(limits = c(-0.6, 3.52), expand = c(0, 0)) + scale_y_continuous(limits = c(0.55, 9.2), expand = c(0, 0)) +
    labs(title = "Percent of Variance in Career Outcomes Explained",
         subtitle = "How much of each outcome is explained by draft position, by Speed Control, and by both together",
         caption = sprintf(paste0("R²: 10-fold cross-validation, repeated 50 times; Speed Control scored out of fold; ~0%% = no better than predicting the average WR.\n",
                                  "Resamples: share of 2,000 bootstraps with a positive Speed Control slope. Overall production: snaps, targets per route and yards per route,\n",
                                  "not adjusted for draft. %d-%d WRs, 2023-25 draft classes."),
                           min(t$n), max(t$n))) +
    theme_paper() + theme(panel.grid.major = element_blank(), axis.text = element_blank(), axis.title = element_blank())
}

#' One game route next to the same receiver's combine drill and the best Speed Control curve,
#' with his headshot and draft-team logo either side of the title.
fig_play_comparison <- function(pc, id) {
  key <- c(game = "NFC Championship out route", combine = "His combine rep", best = "Best Speed Control")
  col <- setNames(c(BLUE, GRAY, NAVY), key); lw <- setNames(c(1.7, 1.2, 1.2), key)
  d <- copy(pc$curves)[, series := factor(key[series], key)]; 
  a <- ggplot(d, aes(u, speed, colour = series, linewidth = series)) + geom_line() +
    scale_colour_manual(values = col) + scale_linewidth_manual(values = lw, guide = "none") + scale_x_continuous(breaks = seq(0, 100, 25)) +
    scale_y_continuous(limits = c(0, NA)) + labs(x = "Percent of the route completed", y = "Speed (yards per second)") +
    guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 3.2))) + theme_paper() +
    theme(legend.key.width = unit(1.6, "cm"), legend.text = element_text(size = 12.5), legend.position = "top", legend.justification = "left")
  t <- data.table(y = c(2.55, 1.2), v = c(pc$play_pct, pc$combine_pct) / 100,
                  label = c("NFC Championship\nOut Route", "JSN's Combine\nSpeed Out"),
                  big = sprintf("%.0f%%", c(pc$play_pct, pc$combine_pct)),
                  small = c(sprintf("vs %s completed\n%d NFL out routes", format(pc$n_routes, big.mark = ","), pc$season),
                            sprintf("vs all %d combine\nWRs on the drill", pc$n_receivers)))
  t[, `:=`(ink = ifelse(v > 0.62, "white", "#14213d"), ink2 = ifelse(v > 0.62, "#e3eefc", "#3d4450"))]
  tb <- ggplot(t) +
    geom_tile(aes(1, y, fill = v), width = 0.94, height = 1.2, colour = "white", linewidth = 1.5) +
    geom_text(aes(1, y + 0.2, label = big, colour = I(ink)), size = 7.4, fontface = "bold", family = "Helvetica") +
    geom_text(aes(1, y - 0.25, label = small, colour = I(ink2)), size = 3.5, lineheight = 0.92, family = "Helvetica") +
    geom_text(aes(-0.62, y, label = label), hjust = 0, size = 5, lineheight = 0.95, fontface = "bold", colour = "#14213d", family = "Helvetica") +
    annotate("text", x = 0.45, y = 4.0, label = "Speed Control Percentile", size = 5.4, fontface = "bold", colour = NAVY, family = "Helvetica") +
    annotate("text", x = 0.45, y = 3.55, label = "higher = speed closer to the\nbest Speed Control pattern", size = 4.3, lineheight = 0.95, colour = "#5b6068", family = "Helvetica") +
    scale_fill_gradientn(colours = c("#eef5fe", "#b6d5f8", "#6aabf1", "#2370cd", "#0f4a96"), limits = c(0, 1), guide = "none") +
    scale_x_continuous(limits = c(-0.64, 1.5), expand = c(0, 0)) + scale_y_continuous(limits = c(0.5, 4.25), expand = c(0, 0)) +
    theme_void(base_family = "Helvetica")
  p <- (a | tb) + plot_layout(widths = c(2, 1.15)) +
    plot_annotation(title = "Jaxon Smith-Njigba: From the Combine to the NFC Championship",
      subtitle = "His 14-yard out on 2nd & 10 with 3:05 left against the Rams, next to his combine speed out and the best Speed Control pattern",
      caption = "Game speed from snap to catch, scored on the speed out pattern and compared with other 2025 out routes on completed passes.",
      theme = theme_paper())
  art <- player_art(id)
  corner <- function(file, w, h) ggplot() + geom_art(aes(0.5, 0.5, image = file), data.table(file), box_w = w, box_h = h) + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + theme_void()
  wrap_elements(full = patchworkGrob(p)) + inset_element(corner(art$head, 1.1, 0.78), 0.01, 0.84, 0.12, 0.995, align_to = "full") +
    inset_element(corner(art$logo, 0.95, 0.75), 0.905, 0.84, 0.995, 0.995, align_to = "full")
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
           cls = sprintf("%d class", draft_year), p1 = sprintf("#%d", pick),
           p2 = ifelse(redraft_pick > 262, "#262+", sprintf("#%d", round(redraft_pick))), z1 = pct_lab(sc_pct), z2 = pct_lab(prod_pct))]
  # * = no regular-season routes, so production rests on the shrinkage prior; the footnote gives their snaps
  none <- t[routes == 0][order(snaps)]
  t[routes == 0, name := paste0(name, "*")]
  note <- if (nrow(none)) sprintf("\n* No regular-season routes run. Career offensive snaps: %s.", paste(none$name, none$snaps, collapse = ", ")) else ""
  top <- max(t$mag)
  t[, fill := ifelse(log_change > 0, scales::col_numeric(c("#bfe5cd", "#14713f"), c(0, top))(mag),
                               scales::col_numeric(c("#f6c9c4", "#a8302a"), c(0, top))(mag))]
  t[, ink := ifelse(mag >= top / 2, "white", "#14213d")]
  blues <- scales::gradient_n_pal(c("#eef5fe", "#b6d5f8", "#6aabf1", "#2370cd", "#0f4a96"))   # over percentiles 0-100
  t <- merge(t, player_art(t$nfl_id), by = "nfl_id")
  X <- c(name = 1.23, p1 = 3.84, p2 = 4.49, z1 = 5.26, z2 = 6.14); XR <- 6.59
  hd <- CJ(panel = levels(t$panel), v = names(X), sorted = FALSE)[, `:=`(x = X[v], lab = c(name = "Player", p1 = "Pick", p2 = "Redraft", z1 = "Speed\nControl\nPercentile", z2 = "Production\nBeyond Exp.\nPercentile")[v])]
  hd <- rbind(hd, data.table(panel = levels(t$panel), v = "s", x = 0, lab = c("Times\nEarlier", "Times\nLater")))[, panel := factor(panel, levels(t$panel))]
  num <- function(col) geom_text(data = t, aes(X[[col]], r, label = .data[[col]]), size = 4.4, colour = "#14213d", family = "Helvetica")
  pct <- function(col, v) list(
    geom_tile(data = t, aes(X[[col]], r, fill = I(blues(.data[[v]] / 100))), width = 0.84, height = 1, colour = "white", linewidth = 1.2),
    geom_text(data = t, aes(X[[col]], r, label = .data[[col]], colour = I(ifelse(.data[[v]] >= 55, "white", "#14213d"))), size = 4.8, fontface = "bold", family = "Helvetica"))
  ggplot(t) +
    geom_tile(aes(0, r, fill = I(fill)), width = 0.9, height = 1, colour = "white", linewidth = 1.2) +
    geom_text(aes(0, r, label = spots, colour = I(ink)), size = 5, fontface = "bold", family = "Helvetica") +
    annotate("segment", x = -0.45, xend = XR, y = seq_len(k) + 0.5, yend = seq_len(k) + 0.5, colour = "#d5d9df", linewidth = 0.4) +
    geom_art(aes(0.83, r + 0.5, image = head), t, box_w = 0.62, box_h = 0.46, vjust = 0) + geom_art(aes(3.35, r, image = logo), t, box_w = 0.38, box_h = 0.33) +
    geom_text(aes(X[["name"]], r - 0.13, label = name, size = I(ifelse(nchar(name) > 18, 3.5, 4.2))), hjust = 0, fontface = "bold", colour = "#14213d", family = "Helvetica") +
    geom_text(aes(X[["name"]], r + 0.24, label = cls), hjust = 0, size = 3.2, colour = "#5b6068", family = "Helvetica") +
    num("p1") + num("p2") + pct("z1", "sc_pct") + pct("z2", "prod_pct") + annotate("segment", x = -0.45, xend = XR - 0.02, y = 0.5, yend = 0.5, colour = "#14213d", linewidth = 0.9) +
    geom_text(data = hd, aes(x, -0.05, label = lab, hjust = ifelse(v == "name", 0, 0.5)), size = 3.2, fontface = "bold", colour = NAVY, family = "Helvetica", lineheight = 0.9) +
    facet_wrap(~panel, nrow = 1) + scale_y_reverse(limits = c(k + 0.5, -0.6), expand = c(0, 0)) + scale_x_continuous(limits = c(-0.47, XR), expand = c(0, 0)) +
    labs(title = "Speed Control Redraft: We Identify Several Well-Known Steals and Underperformers",
         subtitle = sprintf("The 10 drafted WRs Speed Control moves furthest up and down for their pick, 2023-25 classes together.  +1 SD of Speed Control = redrafted about %d%% earlier", round(100 * (1 - rb$m))),
         caption = paste0(sprintf("Times Earlier / Later: actual pick ÷ Redraft pick, or the reverse (the change in log pick), so the same Speed Control moves every pick by the same factor.\nRedraft: actual pick × %.2f ^ (Speed Control z); 262+ = past the last pick. Speed Control is scored out of fold; its percentile is within class. Production beyond expectation:\nsnaps, targets per route and yards per route beyond what draft pick and class predict, as a percentile of the %d WRs in the model. %s", rb$m, rb$n, LOGO_NOTE), note)) +
    theme_paper() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), axis.text = element_blank(), axis.title = element_blank(),
                         strip.text = element_text(face = "bold", size = 18, hjust = 0.5, colour = NAVY, margin = margin(2, 0, 2, 0)), panel.spacing = unit(1.2, "lines"),
                         plot.title = element_text(hjust = 0.5, size = 20), plot.subtitle = element_text(hjust = 0.5), plot.caption = element_text(hjust = 0.5),
                         plot.margin = margin(8, 8, 6, 8))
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
