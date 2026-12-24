# Speed Control

How receivers modulate their speed toward the sideline on Combine routes, and why it predicts NFL production that draft position misses.

Suhas Narra and Max Basurto. NFL Big Data Bowl 2027.

Speed Control scores a wide receiver's speed through three out-breaking Combine routes: the speed out, post-corner and slot sail. Each route is turned into a speed curve, functional PCA finds the main ways those curves differ, and the pattern that best tracks NFL production on each route goes into the score. The score is tested out of sample against production beyond draft position, and on the same receivers' NFL routes.

**Interactive tool:** https://suhasnarra.github.io/BDB-2027-Speed-Control-Final/

## Structure

```
R/                          functions
  config.R                    paths and shared settings
  combine_reps.R              Combine tracking, trimmed to the route
  production.R                NFL production, adjusted for draft position
  speed_control.R             speed curves, FPCA, drill and component choice, scoring
  validation.R                cross-validation, shuffle test, career outcomes
  game_routes.R               NFL routes scored with the Combine components
  redraft.R                   Speed Control as draft value
  break_phases.R              stem, break and exit of a route
  player_art.R                player headshots and draft-team logos
  plots.R                     figures
  play_video.R                frames of the play video
scripts/                    the analysis, run in order
  01_prepare_combine.R        trim the Combine reps
  02_production.R             build the production composite
  03_choose_drills_pcs.R      choose drills and components
  04_cross_validate.R         validate the component choice
  05_score_receivers.R        score every receiver out of sample
  06_compare_to_draft.R       compare with draft position, redraft
  07_game_transfer.R          compare with NFL routes
  08_figures.R                draw the figures
  09_viewer.R                 build the interactive tool
  10_play_video.R             build the play video (needs the broadcast clip)
  viewer_template.html        page layout of the interactive tool
figures/                    play video and figures, in the order of the write-up, and the thumbnail
docs/                       the interactive tool, served by GitHub Pages
data/                       competition data (not included)
```

## Running it

Put the competition files in `data/` (see [data/README.md](data/README.md)), then from the repo root:

```r
install.packages(c("data.table", "dplyr", "ggplot2", "ggrepel", "here", "jsonlite", "magick", "patchwork", "ragg", "scales", "systemfonts", "zoo"))
for (f in list.files("scripts", "^0.*R$", full.names = TRUE)) system2("Rscript", f)
```

Results are written to `output/`. Headshots and team logos are downloaded from NFL.com and ESPN through [nflverse](https://github.com/nflverse).
