# The play GIF: the broadcast clip of one play next to a speed curtain from the tracking: the
# receiver's route on the field, with a wall as tall as he is fast at each spot.
#   Rscript scripts/10_play_video.R path/to/clip.mov      (needs ffmpeg and gifsicle)
# Writes output/jsn_out_route.gif. The finished GIF is figures/0_jsn_out_route.gif.
# The play: https://youtu.be/CgCJ2nBAEaU?t=969
for (f in c("config.R", "break_phases.R", "plots.R", "play_video.R")) source(here::here("R", f))

PLAY <- list(game = 2026012501, play = 3958, id = 55884, season = 2025,
             title = "Jaxon Smith-Njigba's Out Route: Slows Down at the Throw So He Can Turn Upfield After the Catch",
             subtitle = "2025 NFC Championship  ·  2nd & 10, 3:05 Left in the 4th vs the Rams  ·  14-Yard Catch")
# Where the play sits in the clip, in seconds of the clip (read off the video: the ball leaves the ground at the snap,
# and the throw then lines up with the tracking's pass_forward). The clip shows the play from LEAD s before the snap
# to TAIL s after the last tracked frame; before the snap and after the end the panels hold still.
CLIP <- list(snap = 10.35, lead = 1.5, tail = 2.0)
# Frames per second, width in pixels and gifsicle's lossy compression of the GIF, set to keep it under Kaggle's 5 MB image limit.
GIF <- list(fps = 10, width = 1200, lossy = 80)

#' Phase-split route of the play in the viewer's frame, with the throw and catch times (s from the snap).
build_play <- function(pl = PLAY) {
  f <- play_frames(pl$game, pl$play, pl$id, pl$season)
  dir <- fread(data_file("player_play.csv"))[game_id == pl$game & play_id == pl$play & nfl_id == pl$id, play_direction]
  p <- route_frame(play_phases(f), dir)
  ev <- p[event %in% c("pass_forward", "pass_outcome_caught"), .(t, label = c(pass_forward = "Throw", pass_outcome_caught = "Catch")[event])]
  list(p = p, sideline = attr(p, "sideline"), events = ev)
}

#' Panel frames for every GIF frame of the cut clip, into `dir` (frame_0001.png, ...).
render_panels <- function(b, dir, clip = CLIP, fps = GIF$fps) {
  dir.create(dir, FALSE, TRUE); unlink(file.path(dir, "frame_*.png"))
  n <- ceiling((clip$lead + max(b$p$t) + clip$tail) * fps)
  tt <- (seq_len(n) - 1) / fps - clip$lead
  for (i in seq_len(n)) write_frame(file.path(dir, sprintf("frame_%04d.png", i)), b$p, tt[i], b$sideline, b$events, PLAY$title, PLAY$subtitle)
  n
}

#' Cut the clip, fit it into the layout's clip box, lay it over the panel frames, and write a looping GIF with its own
#' 256-colour palette, compressed with gifsicle.
write_gif <- function(src, frames_dir, n, out, clip = CLIP, gif = GIF, L = LAYOUT) {
  start <- clip$snap - clip$lead; dur <- n / gif$fps; b <- L$clip
  fc <- paste0(sprintf("[1:v]fps=%d,scale=%d:%d:force_original_aspect_ratio=decrease,setsar=1[v];", gif$fps, b[3], b[4]),
               sprintf("[0:v][v]overlay=x=%d+(%d-overlay_w)/2:y=%d+(%d-overlay_h)/2,scale=%d:-1:flags=lanczos,split[a][b];", b[1], b[3], b[2], b[4], gif$width),
               "[a]palettegen=stats_mode=full[p];[b][p]paletteuse=dither=none:diff_mode=rectangle[o]")
  args <- c("-y", "-loglevel", "error", "-framerate", gif$fps, "-i", file.path(frames_dir, "frame_%04d.png"),
            "-ss", start, "-t", dur, "-i", shQuote(src), "-filter_complex", shQuote(fc), "-map", "[o]", "-loop", "0", shQuote(out))
  system2("ffmpeg", args)
  system2("gifsicle", c("--batch", "-O3", sprintf("--lossy=%d", gif$lossy), shQuote(out)))
  cat("wrote", out, round(file.size(out) / 1e6, 1), "MB\n")
}

src <- commandArgs(TRUE)[1]
play <- build_play()
frames_dir <- out_file("play_video_frames")
n <- render_panels(play, frames_dir)
write_gif(src, frames_dir, n, out_file("jsn_out_route.gif"))
