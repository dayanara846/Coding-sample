# ==============================================================================
# run_sample2.R -- staggered-adoption evaluation of the move to Medicaid managed
# care, on a simulated panel that follows the real rollout schedule
# ==============================================================================
# HOW TO RUN
#   Open sample2_staggered_did.Rproj in RStudio (or setwd() to this folder) and
#   run source("run_sample2.R"). About two minutes, most of it the Monte Carlo in
#   step 4; Sys.setenv(MC_REPLICATIONS = "50") before sourcing shortens it.
#
# STEPS
#   1. simulate the county panel on the real schedule   R/simulate_rollout_panel.R
#   2. estimate the ATT: two outcomes, five estimators   R/staggered_did_evaluation.R
#   3. write tables, figures and estimate digests         output/
#   4. check the estimators against the planted effect    tests/test_estimator_recovery.R
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

message("\n", strrep("=", 74))
message("  SAMPLE 2 -- staggered DiD evaluation of the move to Medicaid managed care")
message(strrep("=", 74))

# ── Packages: the estimation core is required; BJS and ETWFE are optional ─────
for (pkg in c("data.table", "fixest", "did", "ggplot2", "here")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
for (pkg in c("didimputation", "etwfe")) {
  if (!requireNamespace(pkg, quietly = TRUE)) try(install.packages(pkg), silent = TRUE)
}
suppressPackageStartupMessages(library(data.table))

here::i_am("run_sample2.R")          # stops with a clear message if run from elsewhere
OUT_DIR <- here::here("output")
MC_REPLICATIONS <- as.integer(Sys.getenv("MC_REPLICATIONS", "200"))
source(here::here("R", "simulate_rollout_panel.R"))
source(here::here("R", "staggered_did_evaluation.R"))
source(here::here("tests", "test_estimator_recovery.R"))
dir.create(OUT_DIR, showWarnings = FALSE)
LOG_FILE <- file.path(OUT_DIR, "run_log.txt")
writeLines(paste0("run_sample2.R, ", format(Sys.time(), "%Y-%m-%d %H:%M")), LOG_FILE)
if (!HAS_BJS || !HAS_ETWFE) warn("didimputation or etwfe is missing; that comparison is left out")

# ── 1. Simulate the panel on the real rollout schedule ────────────────────────
schedule <- fread(here::here("data", "cohort_schedule.csv"), colClasses = c(fips = "character"))
stopifnot(nrow(schedule) == 78L, !anyDuplicated(schedule$fips), !anyNA(schedule$cohort_year))
panel <- simulate_rollout_panel(schedule)
validate_panel(panel)
targets <- list(mort_0_64 = planted_targets(panel))
targets$mort_65plus <- list(att = 0, att_weighted = 0,
                            path = copy(targets$mort_0_64$path)[, planted := 0])

# ── 2. Estimate ───────────────────────────────────────────────────────────────
results <- list()
for (o in OUTCOMES$id) {
  message("\n--- ", OUTCOMES[id == o, label], " ---")
  results[[o]] <- estimate_outcome(panel, o)
}

# ── 3. Write ──────────────────────────────────────────────────────────────────
digest <- write_evaluation_outputs(panel, results, targets, OUT_DIR)
support <- results[[1L]]$support
summary_text <- c(summarize_results(digest, results), sprintf(
  "Design: %.0f percent of the ATT's weight is on cells in %s, where one county is the whole comparison group.",
  100 * support[n_comparison == 1L, sum(weight)],
  paste(sort(unique(support[n_comparison == 1L, year])), collapse = " and ")))
writeLines(summary_text, file.path(OUT_DIR, "results_summary.txt"))
for (line in summary_text) info(line)

# ── 4. Test against the planted effect ────────────────────────────────────────
message("\n--- tests (Monte Carlo: ", MC_REPLICATIONS, " replications per scenario) ---")
tests <- run_estimator_tests(schedule, MC_REPLICATIONS)
fwrite(tests$results, file.path(OUT_DIR, "test_results.csv"))
fwrite(tests$monte_carlo, file.path(OUT_DIR, "monte_carlo_summary.csv"))
if (any(tests$results$status == "FAIL")) {
  stop(sum(tests$results$status == "FAIL"), " test(s) failed; see output/test_results.csv.",
       call. = FALSE)
}
ok(sum(tests$results$status == "PASS"), " tests pass and ", sum(tests$results$status == "NOTE"), " note on the design")
writeLines(utils::capture.output(utils::sessionInfo()), file.path(OUT_DIR, "session_info.txt"))
