# ==============================================================================
# run_sample1.R -- builds the Puerto Rico hospital panel, writes it, and tests it
# ==============================================================================
# HOW TO RUN
#   Open sample1_cms_pos_hospital_panel.Rproj in RStudio (or setwd() to this
#   folder) and run source("run_sample1.R"). It takes about 15 seconds.
#
# DATA
#   By default the build reads a synthetic extract that R/make_synthetic_pos_files.R
#   writes to data/raw_synthetic/ on the first run (delete that folder to rewrite
#   it). To build from the CMS files, put the NBER extracts pos1991.dta.zip to
#   pos2005.dta.zip in one folder and run
#       Sys.setenv(POS_RAW_DIR = "path/to/that/folder"); source("run_sample1.R")
#   The known-answer tests run only on the synthetic extract, whose truth is known.
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

message("\n", strrep("=", 74))
message("  SAMPLE 1 -- Medicare-certified hospitals in Puerto Rico, by county and year")
message(strrep("=", 74))

# ── 1. Packages ───────────────────────────────────────────────────────────────
for (pkg in c("data.table", "haven", "ggplot2", "here")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
suppressPackageStartupMessages(library(data.table))

# ── 2. Paths and settings ─────────────────────────────────────────────────────
here::i_am("run_sample1.R")          # stops with a clear message if run from elsewhere
POS_YEARS     <- 1991L:2005L
COUNTY_FILE   <- here::here("data", "reference", "pr_county_ssa_fips.csv")
OUT_DIR       <- here::here("output")
USE_SYNTHETIC <- !nzchar(Sys.getenv("POS_RAW_DIR"))
RAW_DIR       <- if (USE_SYNTHETIC) here::here("data", "raw_synthetic") else Sys.getenv("POS_RAW_DIR")
DATA_SOURCE   <- if (USE_SYNTHETIC) "synthetic extract written by R/make_synthetic_pos_files.R" else
  "CMS Provider of Services files, NBER extracts"

source(here::here("R", "build_hospital_county_panel.R"))
source(here::here("R", "make_synthetic_pos_files.R"))
source(here::here("tests", "test_hospital_panel.R"))

dir.create(OUT_DIR, showWarnings = FALSE)
LOG_FILE <- file.path(OUT_DIR, "run_log.txt")
writeLines(c(paste0("run_sample1.R, ", format(Sys.time(), "%Y-%m-%d %H:%M")),
             paste0("data: ", DATA_SOURCE)), LOG_FILE)

# ── 3. Build and write ────────────────────────────────────────────────────────
if (USE_SYNTHETIC && !file.exists(file.path(RAW_DIR, "synthetic_truth_county_year.csv"))) {
  make_synthetic_pos_files(RAW_DIR, POS_YEARS)
  info("wrote the synthetic extract to data/raw_synthetic/")
}
result <- build_hospital_county_panel(RAW_DIR, POS_YEARS, COUNTY_FILE)
write_hospital_panel_outputs(result, OUT_DIR, DATA_SOURCE)

# ── 4. Test against the known answer (synthetic extract only) ─────────────────
if (USE_SYNTHETIC) {
  message("\n--- tests ---")
  tests <- run_hospital_panel_tests(result, RAW_DIR, POS_YEARS, COUNTY_FILE)
  fwrite(tests, file.path(OUT_DIR, "test_results.csv"))
  if (any(tests$status == "FAIL")) {
    stop(sum(tests$status == "FAIL"), " test(s) failed; see output/test_results.csv.", call. = FALSE)
  }
  ok("all ", nrow(tests), " tests pass")
}
writeLines(utils::capture.output(utils::sessionInfo()), file.path(OUT_DIR, "session_info.txt"))
