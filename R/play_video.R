# The play video: one NFL route split into stem / break / exit, drawn frame by frame beside the broadcast clip.

# The panels beside the broadcast clip.
theme_video <- function(size = 12) theme_minimal(base_size = size, base_family = "Helvetica") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e6e9ee", linewidth = 0.4),
        text = element_text(colour = "#14213d"), axis.text = element_text(colour = "#5b6068"),
        plot.title = element_text(face = "bold", size = size * 1.35, colour = NAVY, hjust = 0.5), plot.title.position = "plot",
        plot.subtitle = element_text(colour = "#5b6068", hjust = 0.5, margin = margin(b = 10)), strip.text = element_text(face = "bold", size = size, hjust = 0),
        plot.caption = element_text(colour = "#5b6068", hjust = 0, size = size * 0.75), plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left", legend.title = element_blank(), plot.margin = margin(14, 18, 12, 14))

#' One player's tracking rows on one play, snap to the end of the play (the last event: out of bounds, tackle, ...),
#' with t = seconds from the snap. Events are kept so the video can mark the throw and the catch.
play_frames <- function(game, play, id, season) {
  g <- fread(data_file(sprintf("game_tracking_%d.csv", season)))[game_id == game & play_id == play & nfl_id == id]
  g[, time := as.POSIXct(time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")]
  setorder(g, time)
  ev <- which(!is.na(g$event) & g$event != "NA")
  i0 <- which(g$event == "ball_snap")[1]; i1 <- max(ev)
  g <- g[i0:i1]
  g[, t := (seq_len(.N) - 1) / HZ][]
}

#' Which way the route breaks (left / right, from the receiver's view): the sign of the heading change from the
#' first 3 yards of the stem to the last frame. + = left in rotate_reps()'s frame.
break_side <- function(f) {
  h <- atan2(diff(f$y), diff(f$x)); d <- cumsum(c(0, sqrt(diff(f$x)^2 + diff(f$y)^2)))
  h0 <- h[which(d[-1] >= 3)[1]]; h1 <- h[length(h)]
  if (((h1 - h0 + pi) %% (2 * pi)) - pi > 0) "left" else "right"
}

#' Stem / break / exit of the route. The break runs on until he is back to his top speed from before it, and the exit
#' starts there.
play_phases <- function(f, side = break_side(f)) {
  raw <- tibble(event_id = 1L, drill = "GAME", time = f$time, x = f$x, y = f$y, s = f$s)
  seg <- as.data.table(segment_route_cuts(raw, sides = c(GAME = side)))
  out <- merge(f, seg[, .(time, phase = fifelse(phase == "extra", "after", as.character(phase)))], by = "time", all.x = TRUE, sort = TRUE)
  out[, phase := { k <- which(!is.na(phase)); fcoalesce(phase, fifelse(seq_len(.N) < k[1], "stem", "after")) }]
  out <- extend_break(out)
  out[, phase := factor(phase, levels = c("stem", "break", "exit", "after"))]
  setattr(out, "side", side)
  out[]
}

#' Break runs on to the first frame where his speed is back to his top speed before the break (the stem's peak);
#' the exit then starts there and keeps its end. If he never gets back to it, the break ends where the exit did.
extend_break <- function(out) {
  b <- which(out$phase == "break"); if (!length(b)) return(out)
  top <- max(out$s[seq_len(b[1])])
  back <- which(seq_len(nrow(out)) > max(b) & out$s >= top)[1]
  ex <- which(out$phase == "exit"); last <- if (length(ex)) max(ex) else max(b)
  if (is.na(back)) back <- last + 1L
  out$phase[b[1]:(back - 1L)] <- "break"
  if (back <= last) out$phase[back:last] <- "exit"
  out
}

#' The route as the receiver sees it: down = yards downfield from the snap spot, lat = yards to the receiver's right,
#' side = the sideline he breaks toward, on the same lat scale.
route_frame <- function(p, play_direction) {
  d <- if (play_direction == "left") -1 else 1
  p[, `:=`(down = (x - x[1]) * d, lat = -(y - y[1]) * d)]
  side_y <- if (attr(p, "side") == "right") { if (d < 0) FIELD_WIDTH else 0 } else { if (d < 0) 0 else FIELD_WIDTH }
  setattr(p, "sideline", -(side_y - p$y[1]) * d)
  p[]
}

PHASE_COL <- c(stem = "#00205B", `break` = "#2a6fdb", exit = "#7FB5E6", after = "#c3c8cf")
PHASE_NAME <- c(stem = "Stem", `break` = "Break", exit = "Exit", after = "After the exit")
BALL_FILL <- "#9a5a22"; BALL_EDGE <- "#7a4316"

#' The play at time tt (seconds from the snap): frames up to tt, plus the receiver's interpolated position and speed.
play_at <- function(p, tt) {
  tt <- min(max(tt, 0), max(p$t))
  now <- data.table(t = tt, lat = approx(p$t, p$lat, tt)$y, down = approx(p$t, p$down, tt)$y, s = approx(p$t, p$s, tt)$y,
                    phase = p$phase[findInterval(tt, p$t)])
  past <- rbind(p[t <= tt, .(t, lat, down, s, phase)], now)
  # phase runs joined to the next run, so the drawn line has no gaps
  past[, run := rleid(phase)]
  joins <- past[, .SD[1], by = run][-1][, run := run - 1L]
  list(past = rbind(past, joins)[order(run, t)], now = now)
}

#' One football marker (as in the viewer) centred at (x, y), `w` wide in data units, `asp` = y units per x unit.
ball_shape <- function(x, y, w, asp = 1) {
  u <- seq(-1, 1, length.out = 40)
  data.table(x = x + c(u, rev(u)) * w / 2, y = y + c(1 - u^2, -(1 - rev(u)^2)) * w * 0.36 * asp)
}

#' Route panel: the whole route faint, the part run so far coloured by phase, phase names once reached, the catch.
route_panel <- function(p, tt, sideline, catch_t, size = 17) {
  a <- play_at(p, tt); r <- p[, .(x0 = min(lat, sideline) - 1.5, x1 = max(lat, sideline) + 1, y0 = min(down) - 1, y1 = max(down) + 1.5)]
  lab <- p[phase != "after", .(t = t[ceiling(.N / 2)], lat = lat[ceiling(.N / 2)], down = down[ceiling(.N / 2)], t_on = min(t)), by = phase][t_on <= tt]
  lab[, `:=`(nx = fifelse(phase == "stem", lat - 1.2, lat + 1), ny = fifelse(phase == "exit", down + 1.4, down),
             hj = fifelse(phase == "stem", 1, 0))]
  g <- ggplot() +
    annotate("segment", x = sideline, xend = sideline, y = r$y0, yend = r$y1, colour = "#5b6068", linewidth = 2) +
    annotate("text", x = sideline - 0.5, y = r$y1, label = "Sideline", hjust = 1, vjust = 1, colour = "#5b6068", size = size * 0.3) +
    geom_path(data = p, aes(lat, down), colour = "#e6e9ee", linewidth = 2.4, lineend = "round") +
    geom_path(data = a$past, aes(lat, down, colour = phase, group = run, linewidth = phase == "after"), lineend = "round", linejoin = "round") +
    geom_text(data = lab, aes(nx, ny, label = PHASE_NAME[as.character(phase)], colour = phase, hjust = hj), fontface = "bold", size = size * 0.36)
  if (tt >= catch_t) {
    cp <- p[which.min(abs(t - catch_t))]
    g <- g + geom_polygon(data = ball_shape(cp$lat, cp$down, 1.4), aes(x, y), fill = BALL_FILL, colour = BALL_EDGE, linewidth = 0.6) +
      annotate("text", x = cp$lat, y = cp$down - 1.3, label = "Catch", colour = BALL_EDGE, fontface = "bold", size = size * 0.3, vjust = 1)
  }
  g + geom_point(data = a$now, aes(lat, down), shape = 21, size = 5.5, stroke = 2, fill = "white", colour = "#00205B") +
    scale_colour_manual(values = PHASE_COL, guide = "none") + scale_linewidth_manual(values = c(`FALSE` = 2.6, `TRUE` = 1.6), guide = "none") +
    coord_equal(xlim = c(r$x0, r$x1), ylim = c(r$y0, r$y1), expand = FALSE) +
    labs(title = "Route Path", x = "Yards toward the sideline, from where he lined up", y = "Yards downfield") +
    theme_video(size) + theme(plot.title = element_text(size = size * 1.1, colour = "#14213d", hjust = 0))
}

#' Speed panel: break and exit shaded, speed so far coloured by phase, throw and catch marked, a line at now.
speed_panel <- function(p, tt, events, size = 17) {
  a <- play_at(p, tt); top <- ceiling(max(p$s) + 1); end <- max(p$t)
  band <- p[phase %in% c("break", "exit"), .(t0 = min(t), t1 = max(t) + 0.1), by = phase]
  ph <- p[phase != "after", .(t = (min(t) + max(t) + 0.1) / 2, t_on = min(t)), by = phase][t_on <= tt]
  ev <- events[t <= tt]
  ggplot() +
    geom_rect(data = band, aes(xmin = t0, xmax = t1, ymin = -Inf, ymax = Inf, fill = phase), alpha = 0.12) +
    geom_vline(data = ev, aes(xintercept = t), colour = "#7C7E7F", linetype = "22", linewidth = 0.6) +
    geom_text(data = ev, aes(t, top - 0.2, label = label), colour = "#5b6068", hjust = 1.05, vjust = 1, size = size * 0.28) +
    geom_line(data = p, aes(t, s), colour = "#e6e9ee", linewidth = 2.2) +
    geom_line(data = a$past, aes(t, s, colour = phase, group = run, linewidth = phase == "after"), lineend = "round") +
    geom_text(data = ph, aes(t, 0.5, label = PHASE_NAME[as.character(phase)], colour = phase), fontface = "bold", size = size * 0.34) +
    geom_vline(xintercept = a$now$t, colour = "#00205B", linewidth = 0.4) +
    geom_point(data = a$now, aes(t, s), shape = 21, size = 5.5, stroke = 2, fill = "white", colour = "#00205B") +
    scale_colour_manual(values = PHASE_COL, guide = "none") + scale_fill_manual(values = PHASE_COL, guide = "none") +
    scale_linewidth_manual(values = c(`FALSE` = 2.6, `TRUE` = 1.6), guide = "none") +
    scale_x_continuous(breaks = 0:floor(end), limits = c(0, end + 0.05), expand = expansion(add = c(0.1, 0.1))) +
    scale_y_continuous(breaks = seq(0, top, 2), limits = c(0, top), expand = c(0, 0)) +
    labs(title = "Speed Over the Play",
         x = "Seconds from the snap", y = "Speed (yd/s)") +
    theme_video(size) + theme(plot.title = element_text(size = size * 1.1, colour = "#14213d", hjust = 0))
}

# 16:9 layout (1920 x 1080, as BDB submission videos): title across the top; the clip at the left with speed over
# the play under it, the same width; the route path at the right with a live readout under it.
# Boxes are x, y, w, h in pixels from the top left.
LAYOUT <- list(w = 1920, h = 1080, header = c(0, 0, 1920, 92), clip = c(0, 92, 1180, 640),
               speed = c(0, 732, 1180, 348), route = c(1180, 92, 740, 580), readout = c(1180, 672, 740, 408))

#' Print a ggplot into a pixel box of the current device.
print_in <- function(g, box, L = LAYOUT) {
  print(g, vp = grid::viewport(x = grid::unit(box[1] / L$w, "npc"), y = grid::unit(1 - box[2] / L$h, "npc"),
                               width = grid::unit(box[3] / L$w, "npc"), height = grid::unit(box[4] / L$h, "npc"), just = c("left", "top")))
}

#' Title bar.
header_plot <- function(title, subtitle) ggplot() + theme_void() + labs(title = title, subtitle = subtitle) +
  theme(plot.title = element_text(face = "bold", size = 28, colour = "#00205B", family = "Helvetica"),
        plot.subtitle = element_text(size = 17, colour = "#5b6068", family = "Helvetica", margin = margin(t = 6)),
        plot.title.position = "plot", plot.margin = margin(14, 22, 6, 22))

#' Live readout under the route: time, phase, speed and distance to the sideline, and the phase colour key.
readout_panel <- function(p, tt, sideline, size = 20) {
  a <- play_at(p, tt)$now; ph <- as.character(a$phase)
  left <- (sideline - a$lat) * sign(sideline)   # yards left before the sideline
  rows <- data.table(y = 4:1, lbl = c("Time from the snap", "Phase", "Speed", "To the sideline"),
                     val = c(sprintf("%.1f s", a$t), PHASE_NAME[ph], sprintf("%.1f yd/s", a$s),
                             if (left >= 0) sprintf("%.1f yd", left) else "out of bounds"),
                     col = c("#14213d", PHASE_COL[[ph]], "#14213d", "#14213d"))
  rows[val == "After the exit", col := "#7C7E7F"]
  key <- data.table(x = c(0, 1.05, 1.95, 2.75), lab = PHASE_NAME, col = PHASE_COL)
  ggplot() +
    geom_text(data = rows, aes(0, y, label = lbl), hjust = 0, colour = "#5b6068", size = size * 0.33) +
    geom_text(data = rows, aes(4.2, y, label = val, colour = I(col)), hjust = 1, fontface = "bold", size = size * 0.42) +
    geom_segment(data = key, aes(x = x, xend = x + 0.22, y = -0.1, yend = -0.1, colour = I(col)), linewidth = 3, lineend = "round") +
    geom_text(data = key, aes(x + 0.3, -0.1, label = lab), hjust = 0, colour = "#5b6068", size = size * 0.27) +
    coord_cartesian(xlim = c(0, 4.2), ylim = c(-0.4, 4.4), expand = FALSE, clip = "off") + theme_void() +
    theme(plot.margin = margin(14, 40, 18, 22))
}

#' One full 1920 x 1080 frame for time tt, with the clip's box left white (the video is laid over it).
write_frame <- function(file, p, tt, sideline, events, catch_t, title, subtitle, L = LAYOUT) {
  ragg::agg_png(file, width = L$w, height = L$h, res = 96, background = "white")
  print_in(header_plot(title, subtitle), L$header, L)
  print_in(route_panel(p, tt, sideline, catch_t) + theme(plot.margin = margin(4, 22, 2, 14)), L$route, L)
  print_in(readout_panel(p, tt, sideline), L$readout, L)
  print_in(speed_panel(p, tt, events) + theme(plot.margin = margin(8, 20, 6, 14)), L$speed, L)
  invisible(dev.off())
}
