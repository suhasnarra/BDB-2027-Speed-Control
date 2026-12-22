# The play video (1920 x 1080): the broadcast clip of one play next to the receiver's route and speed from the tracking.
#   Rscript scripts/10_play_video.R path/to/clip.mov      (needs ffmpeg)
# Writes output/jsn_out_route.mp4. The finished video is figures/0_jsn_out_route.mp4.
# The play: https://youtu.be/CgCJ2nBAEaU?t=969
for (f in c("config.R", "break_phases.R", "plots.R", "play_video.R")) source(here::here("R", f))

PLAY <- list(game = 2026012501, play = 3958, id = 55884, season = 2025,
             title = "Jaxon Smith-Njigba's out route: slows down at the throw so he can turn upfield after the catch",
             subtitle = "2025 NFC Championship  ·  2nd & 10, 3:05 left in the 4th vs the Rams  ·  14-yard catch, brought down inbounds")
# Where the play sits in the clip, in seconds of the clip (read off the video: the ball leaves the ground at the snap,
# and the throw then lines up with the tracking's pass_forward). The clip shows the play from LEAD s before the snap
# to TAIL s after the last tracked frame; before the snap and after the end the panels hold still.
CLIP <- list(snap = 10.35, lead = 1.5, tail = 2.0, fps = 30)

#' Phase-split route of the play in the viewer's frame, with the throw and catch times (s from the snap).
build_play <- function(pl = PLAY) {
  f <- play_frames(pl$game, pl$play, pl$id, pl$season)
  dir <- fread(data_file("player_play.csv"))[game_id == pl$game & play_id == pl$play & nfl_id == pl$id, play_direction]
  p <- route_frame(play_phases(f), dir)
  ev <- p[event %in% c("pass_forward", "pass_outcome_caught"), .(t, label = c(pass_forward = "Throw", pass_outcome_caught = "Catch")[event])]
  list(p = p, sideline = attr(p, "sideline"), events = ev, catch_t = ev[label == "Catch", t])
}

#' Panel frames for every video frame of the cut clip, into `dir` (frame_0001.png, ...).
render_panels <- function(b, dir, clip = CLIP) {
  dir.create(dir, FALSE, TRUE); unlink(file.path(dir, "frame_*.png"))
  n <- ceiling((clip$lead + max(b$p$t) + clip$tail) * clip$fps)
  tt <- (seq_len(n) - 1) / clip$fps - clip$lead
  for (i in seq_len(n)) write_frame(file.path(dir, sprintf("frame_%04d.png", i)), b$p, tt[i], b$sideline, b$events, b$catch_t, PLAY$title, PLAY$subtitle)
  n
}

#' Cut the clip, fit it into the layout's clip box, and lay it over the panel frames.
overlay_video <- function(src, frames_dir, n, out, clip = CLIP, L = LAYOUT) {
  start <- clip$snap - clip$lead; dur <- n / clip$fps; b <- L$clip
  fc <- sprintf("[1:v]fps=%d,scale=%d:%d:force_original_aspect_ratio=decrease,setsar=1[v];[0:v][v]overlay=x=%d+(%d-overlay_w)/2:y=%d+(%d-overlay_h)/2,format=yuv420p[o]",
                clip$fps, b[3], b[4], b[1], b[3], b[2], b[4])
  args <- c("-y", "-loglevel", "error", "-framerate", clip$fps, "-i", file.path(frames_dir, "frame_%04d.png"),
            "-ss", start, "-t", dur, "-i", shQuote(src),
            "-filter_complex", shQuote(fc), "-map", "[o]", "-an", "-c:v", "libx264", "-crf", "18", "-preset", "slow", "-movflags", "+faststart", shQuote(out))
  stopifnot(system2("ffmpeg", args) == 0); cat("wrote", out, round(file.size(out) / 1e6, 1), "MB\n")
}

src <- commandArgs(TRUE)[1]
if (is.na(src) || !file.exists(src)) stop("give the clip's path as the first argument")
play <- build_play()
frames_dir <- out_file("play_video_frames")
n <- render_panels(play, frames_dir)
overlay_video(src, frames_dir, n, out_file("jsn_out_route.mp4"))
