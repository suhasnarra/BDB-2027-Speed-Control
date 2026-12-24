# Player headshots and draft-team logos for the figures and the interactive tool: links from nflverse, pictures from NFL.com and ESPN.
# Downloaded once to output/art; the pictures belong to the NFL and its teams.
NFLVERSE_PLAYERS <- "https://github.com/nflverse/nflverse-data/releases/download/players/players.csv"
NFLVERSE_TEAMS <- "https://raw.githubusercontent.com/nflverse/nflverse-pbp/master/teams_colors_logos.csv"
LOGO_NOTE <- "Logo: the team that drafted him."

#' Download url once to output/art and return the file.
fetch_art <- function(url, name) {
  dir.create(out_file("art"), FALSE); file <- file.path(out_file("art"), name)
  if (!file.exists(file)) download.file(url, file, mode = "wb", quiet = TRUE)
  file
}

#' One row per receiver in ids: his headshot file (NA if he has none) and the logo file of the team that drafted him
#' (NA if undrafted).
player_art <- function(ids) {
  p <- fread(fetch_art(NFLVERSE_PLAYERS, "players.csv"), select = c("nfl_id", "headshot", "draft_team"), colClasses = list(character = "nfl_id"))
  teams <- fread(fetch_art(NFLVERSE_TEAMS, "teams.csv"), select = c("team_abbr", "team_logo_espn"))
  a <- p[match(as.character(ids), nfl_id)][, nfl_id := as.integer(nfl_id)]
  a[headshot != "", head := mapply(fetch_art, sub("f_auto,q_auto", "f_png,w_600", headshot, fixed = TRUE), sprintf("head_%d.png", nfl_id))]
  a[draft_team %in% teams$team_abbr, logo := mapply(fetch_art, teams$team_logo_espn[match(draft_team, teams$team_abbr)], sprintf("logo_%s.png", draft_team))]
  a[, .(nfl_id, head, logo)]
}

#' Picture files as text a web page can hold (WebP data URIs): empty margins cut, at most w x h pixels at their own
#' aspect ratio. NA stays NA.
image_uri <- function(files, w, h) vapply(files, function(f) {
  if (is.na(f)) return(NA_character_)
  im <- magick::image_resize(magick::image_trim(magick::image_read(f)), sprintf("%dx%d", w, h))
  paste0("data:image/webp;base64,", gsub("\n", "", jsonlite::base64_enc(magick::image_write(im, format = "webp", quality = 85)), fixed = TRUE))
}, "", USE.NAMES = FALSE)

#' Draws the picture file in aes(image) at x, y, as large as fits box_w x box_h inches at its own aspect ratio.
#' vjust = 0 stands it on y; rows without a file draw nothing.
GeomArt <- ggproto("GeomArt", Geom, required_aes = c("x", "y", "image"), handle_na = function(data, params) data,
  draw_panel = function(data, panel_params, coord, box_w, box_h, hjust = 0.5, vjust = 0.5) {
    d <- coord$transform(data[!is.na(data$image), ], panel_params)
    do.call(grid::grobTree, lapply(seq_len(nrow(d)), function(i) {
      im <- magick::image_trim(magick::image_read(d$image[i])); size <- magick::image_info(im)
      k <- min(box_w / size$width, box_h / size$height)   # inches per pixel, the same both ways
      im <- magick::image_resize(im, sprintf("%dx%d!", ceiling(400 * k * size$width), ceiling(400 * k * size$height)))   # 400 dpi, for smooth edges
      grid::rasterGrob(as.raster(im), d$x[i], d$y[i], unit(k * size$width, "inches"), unit(k * size$height, "inches"), hjust = hjust, vjust = vjust)
    }))
  })
geom_art <- function(mapping, data, ...) layer(geom = GeomArt, stat = "identity", position = "identity", data = data, mapping = mapping,
                                               inherit.aes = FALSE, show.legend = FALSE, params = list(...))
