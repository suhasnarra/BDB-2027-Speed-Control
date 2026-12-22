# Packages, paths and shared settings.
suppressMessages({ library(data.table); library(ggplot2); library(patchwork) })

DATA_DIR <- Sys.getenv("BDB_DATA_DIR", unset = here::here("data"))   # the competition files (see data/README.md)
data_file <- function(name) {
  f <- file.path(DATA_DIR, name)
  if (!file.exists(f)) stop("missing data file: ", f, " (see data/README.md)")
  f
}
out_file <- function(name) { dir.create(here::here("output"), FALSE); here::here("output", name) }

SEED <- 2027L
YEARS <- 2023:2025        # draft classes and NFL seasons in the data
LAST_SEASON <- 2025L
UNDRAFTED_PICK <- 262L    # pick value given to undrafted receivers
HZ <- 10                  # tracking frames per second
N_GRID <- 40L             # points each speed curve is resampled to
N_PC <- 3L                # components kept per drill
PCS <- paste0("pc", seq_len(N_PC))
GRID <- paste0("g", seq_len(N_GRID))

SPEED_CONTROL_DRILLS <- c("SPEED_OUT_ROUTE_LEFT", "POST_CORNER_ROUTE_RIGHT", "SLOT_SAIL_ROUTE_RIGHT")
DRILL_LABEL <- c(SPEED_OUT_ROUTE_LEFT = "speed_out", POST_CORNER_ROUTE_RIGHT = "corner", SLOT_SAIL_ROUTE_RIGHT = "sail")

rho <- function(a, b) cor(a, b, method = "spearman")
r_squared <- function(y, pred) 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
z_score <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
percentile <- function(x) 100 * (frank(x, na.last = "keep") - 0.5) / sum(!is.na(x))
