# ==============================================================================
# test_hospital_panel.R -- known-answer and failure tests for the hospital panel
# ==============================================================================
# Run by run_sample1.R on the synthetic extract, whose true county-year counts are
# written from the hospital roster, independently of the files the build reads.
#   T1  the county-year panel equals the truth in every one of 78 x 15 cells
#   T2  hospital-free counties are zeros, not missing values
#   T3  off-island hospitals with Puerto Rico county names stay out
#   T4  each planted case is placed by the tier it was planted for
#   T5  a duplicate provider-year resolves to the complete record
#   T6  entry and closure dates move the count in the right year
#   T7  an unplaceable record stops the build (Gate B)
#   T8  a record that disappears without a date shows in the stock-flow check
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

run_hospital_panel_tests <- function(result, raw_dir, years, county_table_path) {
  results <- list()
  record <- function(test, passed, detail = "") {
    status <- if (isTRUE(passed)) "PASS" else "FAIL"
    results[[length(results) + 1L]] <<- data.table(test = test, status = status, detail = detail)
    say(status, test, if (nzchar(detail)) paste0("  (", detail, ")") else "")
  }
  truth <- fread(file.path(raw_dir, "synthetic_truth_county_year.csv"),
                 colClasses = c(fips = "character"))
  planted <- fread(file.path(raw_dir, "synthetic_planted_cases.csv"),
                   colClasses = c(provider_number = "character", expected_fips = "character"))
  panel <- result$county_year
  hosp  <- result$hospital_year
  count_columns <- c("n_hospital_records", "n_hospitals", "n_entries", "n_exits",
                     "beds_total", "beds_certified")

  # ── T1, T2 ──────────────────────────────────────────────────────────────────
  compared <- merge(panel[, c("fips", "year", count_columns), with = FALSE], truth,
                    by = c("fips", "year"), all.x = TRUE, suffixes = c("", "_true"))
  for (column in paste0(count_columns, "_true")) {
    set(compared, which(is.na(compared[[column]])), column,
        if (is.integer(compared[[column]])) 0L else 0)
  }
  built <- as.matrix(compared[, count_columns, with = FALSE])
  known <- as.matrix(compared[, paste0(count_columns, "_true"), with = FALSE])
  mismatched <- sum(rowSums(built != known) > 0L)
  record("T1 county-year panel equals the known answer", mismatched == 0L,
         paste0(nrow(compared), " county-years, ", mismatched, " mismatched"))
  record("T2 hospital-free counties are zeros, not NA",
         !anyNA(panel$n_hospitals) && panel[n_hospitals == 0L, .N] == compared[n_hospitals_true == 0L, .N],
         paste0(panel[year == max(year) & n_hospitals == 0L, .N], " of 78 counties without a hospital in ",
                max(years)))

  # ── T3 ──────────────────────────────────────────────────────────────────────
  off_island <- planted[case == "off_island_excluded", provider_number]
  record("T3 off-island hospitals with PR county names are excluded",
         all(startsWith(hosp$provider_number, "40")) && !any(off_island %chin% hosp$provider_number) &&
           sum(result$read_audit$n_offisland_records_with_pr_county_name) > 0L,
         paste0(sum(result$read_audit$n_offisland_records_with_pr_county_name), " records seen and dropped"))

  # ── T4 ──────────────────────────────────────────────────────────────────────
  expected_tier <- c(zip_learned = "zip_learned", provider_history = "provider_history",
                     ssa_county = "ssa_county", coded_fips = "coded_fips",
                     city_fallback_column = "city_name", city_name_contained = "city_name_contained",
                     name_beats_coded_field = "city_name")
  for (i in which(planted$case %chin% names(expected_tier))) {
    case <- planted[i]
    rows <- hosp[provider_number == case$provider_number & (is.na(case$year) | year == case$year)]
    passed <- nrow(rows) > 0L && all(rows$fips == case$expected_fips) &&
      all(rows$placement_tier == expected_tier[[case$case]])
    if (case$case == "name_beats_coded_field") passed <- passed && all(rows$fips_coded != rows$fips)
    record(paste0("T4 ", case$case, " places provider ", case$provider_number), passed,
           paste0(nrow(rows), " record(s) in ", case$expected_fips))
  }

  # ── T5, T6 ──────────────────────────────────────────────────────────────────
  dup <- planted[case == "duplicate_record"]
  kept <- hosp[provider_number == dup$provider_number & year == dup$year]
  record("T5 duplicate provider-year keeps the complete record",
         nrow(kept) == 1L && !is.na(kept$beds_total) && nrow(result$duplicates) == 1L)
  closure <- planted[case == "closure"]
  closed <- hosp[provider_number == closure$provider_number]
  entry <- planted[case == "entry"]
  entered <- hosp[provider_number == entry$provider_number]
  record("T6 entry and closure move the count in their year",
         closed[year == closure$year, is_exit & !active_year_end] &&
           closed[year == closure$year - 1L, active_year_end] &&
           !any(closed[year > closure$year, active_year_end]) &&
           entered[, min(year)] == entry$year && entered[year == entry$year, is_entry & active_year_end])

  # ── T7, T8: change one file, rebuild, and expect the check to fire ─────────
  rebuild_with <- function(modify_year, modify) {
    test_dir <- tempfile("pos_test_")
    dir.create(test_dir)
    on.exit(unlink(test_dir, recursive = TRUE), add = TRUE)
    file.copy(file.path(raw_dir, sprintf("pos%d.dta", years)), test_dir)
    path <- file.path(test_dir, sprintf("pos%d.dta", modify_year))
    haven::write_dta(modify(haven::read_dta(path)), path)
    saved_log <- LOG_FILE
    LOG_FILE <<- NULL
    on.exit(LOG_FILE <<- saved_log, add = TRUE)
    outcome <- NULL
    utils::capture.output(outcome <- tryCatch(
      suppressMessages(build_hospital_county_panel(test_dir, years, county_table_path)),
      error = function(e) e))
    outcome
  }
  unplaceable <- rebuild_with(2000L, function(df) {
    extra <- df[df$prov1680 == "400016", ]
    extra$prov1680 <- "400099"
    extra[, c("prov3225", "prov0115", "fipcnty", "zip_cd")] <- NA_character_
    rbind(df, extra)
  })
  record("T7 an unplaceable record stops the build at Gate B",
         inherits(unplaceable, "error") && grepl("Gate B", conditionMessage(unplaceable)))
  vanished <- rebuild_with(2002L, function(df) df[df$prov1680 != "400016", ])
  residual_2002 <- if (is.list(vanished) && !is.null(vanished$stock_flow))
    vanished$stock_flow[year == 2002L, residual] else NA
  record("T8 a hospital missing from one file shows as a stock-flow residual",
         identical(as.integer(residual_2002), -1L) &&
           vanished$validation[check == "stock-flow residual, island", status] == "WARN",
         paste0("residual in 2002: ", residual_2002))

  rbindlist(results)
}
