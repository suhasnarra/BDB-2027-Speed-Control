# The interactive tool: any receiver's combine route path and speed curve on the three Speed Control drills.
# Writes one self-contained page to docs/, which GitHub Pages serves (docs/index.html redirects to it).
for (f in c("config.R", "combine_reps.R", "speed_control.R", "break_phases.R", "player_art.R")) source(here::here("R", f))
VIEWER_PAGE <- here::here("docs", "Combine Speed Control Tool.html")

#' Pictures for the page: each receiver's headshot by nfl_id, and each logo once. logo_id names a receiver's logo.
viewer_art <- function(ids) {
  a <- player_art(ids)[, logo_id := sub("^logo_(.*)\\.png$", "\\1", basename(logo))]
  logos <- unique(a[!is.na(logo), .(logo_id, logo)])
  list(logo_id = a$logo_id, heads = setNames(as.list(image_uri(a$head, 200, 144)), a$nfl_id),
       logos = setNames(as.list(image_uri(logos$logo, 96, 96)), logos$logo_id))
}

#' Everything the page needs. Positions are yards from the start of each rep, not field coordinates.
viewer_data <- function(d, best, scores, ball, art) {
  phase_code <- c(stem = 0L, `break` = 1L, exit = 2L, after = 3L)
  list(
    drills = unname(DRILL_LABEL[SPEED_CONTROL_DRILLS]),
    heads = art$heads, logos = art$logos,
    players = scores[, logo := art$logo_id][order(draft_year, name), .(id = nfl_id, name, year = draft_year, pick, logo, speed_control = round(sc, 2),
                                                speed_out = round(speed_out, 2), corner = round(corner, 2), sail = round(sail, 2))],
    reps = unname(lapply(split(d, d$rep_id), function(q) list(
      ball = round(ball$t[match(q$rep_id[1], ball$rep_id)], 2), side = round(q$side[1], 2), id = q$nfl_id[1], drill = DRILL_LABEL[[q$drill[1]]],
      att = q$attempt[1], cut = q$has_cut[1], x = round(q$lat, 2), y = round(q$down, 2), s = round(q$s, 2), p = unname(phase_code[q$phase])))),
    profiles = unname(lapply(split(best, paste(best$drill, best$draft_year)), function(q)
      list(drill = DRILL_LABEL[[q$drill[1]]], year = q$draft_year[1], target = round(q$best, 3)))))
}

frames <- readRDS(out_file("combine_frames.rds"))
curves <- all_drill_curves(frames)[SPEED_CONTROL_DRILLS]
model <- readRDS(out_file("speed_control_model.rds"))
scores <- fread(out_file("speed_control.csv"))
tracking <- load_tracking(readRDS(out_file("players.rds")))[drill %in% SPEED_CONTROL_DRILLS]

d <- add_phases(frames[drill %in% SPEED_CONTROL_DRILLS], tracking)
d[, side := -(fifelse(drill == "SPEED_OUT_ROUTE_LEFT", FIELD_WIDTH, 0) - y[1]) * dir, by = rep_id]   # the sideline the drill breaks to
ball <- merge(d, ball_arrival(tracking), by = "rep_id")[time == catch_time, .(rep_id, t)]

json <- jsonlite::toJSON(viewer_data(d, best_curves(curves, model, scores), scores, ball, viewer_art(scores$nfl_id)), auto_unbox = TRUE, na = "null", digits = NA)
html <- readLines(here::here("scripts", "viewer_template.html"), warn = FALSE)
dir.create(here::here("docs"), FALSE)
writeLines(sub("/*DATA*/null", gsub("</", "<\\/", json, fixed = TRUE), html, fixed = TRUE), VIEWER_PAGE)
cat(basename(VIEWER_PAGE), ":", uniqueN(d$rep_id), "reps of", nrow(scores), "receivers\n")
