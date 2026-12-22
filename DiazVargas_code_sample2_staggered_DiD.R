# ==============================================================================
# CODE SAMPLE 2 -- Staggered difference-in-differences evaluation of a county
# rollout of Medicaid managed care
# Dayanara Diaz Vargas, Northeastern University, diazvargas.d@northeastern.edu
# ==============================================================================
# README
#
# HOW TO RUN
#   Save this file in an empty folder, open R or RStudio, make that folder the
#   working directory, and run
#       source("DiazVargas_code_sample2_staggered_DiD.R")
#   It needs R 4.3 or later and installs data.table, fixest, did and ggplot2 if
#   they are missing; didimputation and etwfe are optional. It takes about 90
#   seconds, most of it the Monte Carlo (Sys.setenv(MC_REPLICATIONS = "50")
#   shortens it), and writes its tables, figures, run log and test results to
#   ./sample2_output/. The same code split into a driver, functions and tests,
#   with the outputs of a run, is in the folder sample2_staggered_did of
#   https://github.com/dayanara846/Coding-sample
#
# PURPOSE
#   Puerto Rico's 1993 health reform moved residents from Medicaid for all, run
#   by public managers, to Medicaid managed care, run by private managers, one
#   cohort of counties at a time between 1994 and 2000. This code estimates the
#   effect of such a staggered rollout on county mortality. It is the
#   estimation core of my job-market paper: Callaway and Sant'Anna (2021) as the
#   primary estimator, with two-way fixed effects (TWFE), Sun and Abraham
#   (2021), Borusyak, Jaravel and Spiess (2024) and Wooldridge (2025) as
#   comparisons.
#
# INPUTS
#   The reform's rollout schedule, in PART 0: 78 counties in cohorts 1994,
#   1995, 1996, 1997, 1998 and, for San Juan, 2000. The outcomes are simulated
#   in PART A: deaths at ages 0-64 and 65 and older per 100,000, Poisson draws
#   around a rate built from county levels, year shocks, persistent AR(1) county
#   shocks and a planted effect. The planted effect on ages 0-64 differs by
#   cohort, grows with exposure and is larger in bigger counties; at ages 65
#   and older it is zero. No real records are used.
#
# METHODS (PART B)
#   Callaway and Sant'Anna group-time ATTs against counties not yet treated (no
#   county is never treated), doubly robust with no covariates, universal base
#   period, multiplier bootstrap with 1,000 draws clustered by county, seed
#   1729. The window is 1990-1999, so San Juan is only a comparison county. The
#   script estimates unweighted and population-weighted ATTs (weights fixed at
#   1990-1993 population), an event study with simultaneous bands, the weights
#   TWFE puts on treated county-years (Frisch-Waugh-Lovell), and the four
#   comparison estimators. Leads are read without a joint pre-test (Roth 2022).
#
# VALIDATION (PART C)
#   With the noise off, every heterogeneity-robust estimator reproduces the
#   planted ATT exactly, and TWFE equals its own weights applied to the planted
#   effects. In a Monte Carlo with 200 replications, Callaway and Sant'Anna is
#   centered on the planted ATT and TWFE misses by about 35 percent. Where every
#   cell has 13 or more comparison counties (1990-1997), 95 percent intervals
#   cover the truth in 94.0 percent of replications and a true zero is rejected
#   in 4.0 percent. In the full window coverage falls to 86 percent, because 46
#   percent of the ATT's weight is on 1998-1999 cells whose only comparison
#   county is San Juan; the tests report this as a note on the design. The
#   other 13 tests pass.
#
# MY CONTRIBUTIONS
#   The research design and the estimation choices are mine: the primary
#   estimator and its comparison group, the base period, clustering by county,
#   coding the 2000 cohort as a comparison county inside the window, the fixed
#   population weights, the comparison estimators, and reading leads without a
#   joint pre-test. The code is condensed from my paper's estimation scripts.
#
# AI ASSISTANCE
#   Claude (Anthropic) wrote most of this code, in this sample and in the
#   estimation scripts it comes from, as a coding assistant working to my
#   specifications. I gave Claude written instructions and examples, read the
#   documentation of did, fixest, didimputation and etwfe and told Claude how
#   to use each package, audited each script and had it corrected where it fell
#   short, and ran the scripts on my county data and checked the results. For
#   this sample, at my direction, Claude condensed the scripts into this file,
#   wrote the simulation and the tests, and drafted this README. The tests ran
#   and passed in a clean R 4.4.3 environment. I am responsible for the code's
#   correctness.
# ==============================================================================

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART 0 -- PACKAGES AND THE ROLLOUT SCHEDULE                             ║
# ╚══════════════════════════════════════════════════════════════════════════╝

for (pkg in c("data.table", "fixest", "did", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
for (pkg in c("didimputation", "etwfe")) {          # optional comparisons
  if (!requireNamespace(pkg, quietly = TRUE)) try(install.packages(pkg), silent = TRUE)
}
suppressPackageStartupMessages(library(data.table))

# The reform's rollout schedule: the year each county's residents moved to Medicaid
# managed care, as used in my paper.
COHORT_SCHEDULE <- "fips,county_name,cohort_year
72001,ADJUNTAS,1995
72003,AGUADA,1996
72005,AGUADILLA,1996
72007,AGUAS BUENAS,1995
72009,AIBONITO,1995
72011,ANASCO,1996
72013,ARECIBO,1995
72015,ARROYO,1994
72017,BARCELONETA,1995
72019,BARRANQUITAS,1995
72021,BAYAMON,1998
72023,CABO ROJO,1998
72025,CAGUAS,1997
72027,CAMUY,1995
72029,CANOVANAS,1994
72031,CAROLINA,1994
72033,CATANO,1998
72035,CAYEY,1995
72037,CEIBA,1994
72039,CIALES,1995
72041,CIDRA,1995
72043,COAMO,1994
72045,COMERIO,1995
72047,COROZAL,1995
72049,CULEBRA,1994
72051,DORADO,1998
72053,FAJARDO,1994
72054,FLORIDA,1995
72055,GUANICA,1997
72057,GUAYAMA,1994
72059,GUAYANILLA,1997
72061,GUAYNABO,1998
72063,GURABO,1997
72065,HATILLO,1995
72067,HORMIGUEROS,1998
72069,HUMACAO,1997
72071,ISABELA,1996
72073,JAYUYA,1995
72075,JUANA DIAZ,1994
72077,JUNCOS,1997
72079,LAJAS,1998
72081,LARES,1995
72083,LAS MARIAS,1995
72085,LAS PIEDRAS,1997
72087,LOIZA,1994
72089,LUQUILLO,1994
72091,MANATI,1995
72093,MARICAO,1995
72095,MAUNABO,1994
72097,MAYAGUEZ,1998
72099,MOCA,1996
72101,MOROVIS,1995
72103,NAGUABO,1997
72105,NARANJITO,1995
72107,OROCOVIS,1995
72109,PATILLAS,1994
72111,PENUELAS,1997
72113,PONCE,1997
72115,QUEBRADILLAS,1995
72117,RINCON,1996
72119,RIO GRANDE,1994
72121,SABANA GRANDE,1998
72123,SALINAS,1994
72125,SAN GERMAN,1998
72127,SAN JUAN,2000
72129,SAN LORENZO,1997
72131,SAN SEBASTIAN,1996
72133,SANTA ISABEL,1994
72135,TOA ALTA,1995
72137,TOA BAJA,1998
72139,TRUJILLO ALTO,1994
72141,UTUADO,1995
72143,VEGA ALTA,1998
72145,VEGA BAJA,1995
72147,VIEQUES,1994
72149,VILLALBA,1995
72151,YABUCOA,1997
72153,YAUCO,1997"

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART A -- THE SIMULATED PANEL                                           ║
# ╚══════════════════════════════════════════════════════════════════════════╝

PLANTED_EFFECT <- list(
  cohort_intercept = c(`1994` = 8, `1995` = 10, `1996` = 12, `1997` = 14, `1998` = 16, `2000` = 18),
  slope_per_year   = 4,      # deaths per 100,000 added each year since entry
  size_gradient    = 0.30)   # proportional change per standard deviation of log population
NO_EFFECT <- list(cohort_intercept = 0 * PLANTED_EFFECT$cohort_intercept,
                  slope_per_year = 0, size_gradient = 0)

simulate_rollout_panel <- function(schedule, years = 1990L:2000L, seed = 1729L,
                                   effect = PLANTED_EFFECT, noise = TRUE) {
  set.seed(seed)
  counties <- schedule[, .(fips, county_name, cohort_year = as.integer(cohort_year))][order(fips)]
  n <- nrow(counties)
  counties[, `:=`(
    population_1990 = pmin(pmax(round(exp(stats::rnorm(n, log(35000), 0.6))), 2000), 230000),
    share_65plus    = stats::runif(n, 0.08, 0.13),
    level_0_64      = stats::rnorm(n, 330, 40),
    level_65plus    = stats::rnorm(n, 4200, 350))]
  counties[county_name == "SAN JUAN", population_1990 := 430000]
  counties[, size_z := as.numeric(scale(log(population_1990)))]
  shocks <- data.table(year = years, shock_0_64 = stats::rnorm(length(years), 0, 4),
                       shock_65plus = stats::rnorm(length(years), 0, 40))
  # AR(1) county shocks (rho = 0.5), years in rows and counties in columns. They are
  # drawn in both modes so the noise-free panel has the counties of the noisy one.
  ar1 <- function(sd, rho = 0.5) {
    e <- matrix(stats::rnorm(length(years) * n, 0, sd), nrow = length(years))
    e[1L, ] <- e[1L, ] / sqrt(1 - rho^2)
    for (t in 2L:length(years)) e[t, ] <- rho * e[t - 1L, ] + e[t, ]
    as.vector(e)
  }
  panel <- merge(merge(CJ(fips = counties$fips, year = years), counties, by = "fips"),
                 shocks, by = "year")
  setorder(panel, fips, year)
  panel[, `:=`(ar_0_64 = ar1(6), ar_65plus = ar1(60))]
  if (!noise) panel[, `:=`(ar_0_64 = 0, ar_65plus = 0)]

  exposure <- panel$year - panel$cohort_year
  panel[, planted_effect_0_64 := fifelse(
    exposure >= 0L,
    (unname(effect$cohort_intercept[as.character(cohort_year)]) + effect$slope_per_year * exposure) *
      (1 + effect$size_gradient * size_z), 0)]
  panel[, population := round(population_1990 * 1.005^(year - 1990L))]
  panel[, population_65plus := round(population * share_65plus)]
  panel[, population_0_64 := population - population_65plus]
  panel[, `:=`(rate_0_64 = level_0_64 - 2 * (year - 1990L) + shock_0_64 + ar_0_64 + planted_effect_0_64,
               rate_65plus = level_65plus - 15 * (year - 1990L) + shock_65plus + ar_65plus)]
  if (noise) {
    panel[, `:=`(deaths_0_64 = stats::rpois(.N, rate_0_64 * population_0_64 / 1e5),
                 deaths_65plus = stats::rpois(.N, rate_65plus * population_65plus / 1e5))]
  } else {
    panel[, `:=`(deaths_0_64 = rate_0_64 * population_0_64 / 1e5,
                 deaths_65plus = rate_65plus * population_65plus / 1e5)]
  }
  panel[, `:=`(mort_0_64 = 1e5 * deaths_0_64 / population_0_64,
               mort_65plus = 1e5 * deaths_65plus / population_65plus)]
  panel[, .(fips, county_name, year, cohort_year, population, population_0_64, population_65plus,
            deaths_0_64, deaths_65plus, mort_0_64, mort_65plus, planted_effect_0_64)]
}

# The estimands, computed from the planted effects with the weights each aggregation
# uses: the ATT counts every treated county-year in the window once; the weighted
# ATT weights by mean 1990-1993 population; the event-study path averages counties
# at each year of exposure, as did's dynamic aggregation does.
planted_targets <- function(panel, window_end = 1999L, pre_period = 1990L:1993L) {
  weights <- panel[year %in% pre_period, .(w = mean(population)), by = fips]
  cells <- merge(panel[cohort_year <= window_end & year >= cohort_year & year <= window_end,
                       .(fips, event_year = year - cohort_year, tau = planted_effect_0_64)],
                 weights, by = "fips")
  latest <- max(panel[cohort_year <= window_end, cohort_year])
  leads <- data.table(event_year = (min(panel$year) - latest):-1L, planted = 0)
  list(att = cells[, mean(tau)], att_weighted = cells[, sum(w * tau) / sum(w)],
       path = rbind(leads, cells[, .(planted = mean(tau)), by = event_year])[order(event_year)])
}

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART B -- ESTIMATION                                                    ║
# ╚══════════════════════════════════════════════════════════════════════════╝

# ──────────────────────────────────────────────────────────────────────────────
# 1. SETUP
# ──────────────────────────────────────────────────────────────────────────────
SEED       <- 1729L          # every bootstrap starts here, so reruns reproduce the SEs
BITERS     <- 1000L          # multiplier-bootstrap draws
ALPHA      <- 0.05
WINDOW     <- 1990L:1999L    # estimation window
PRE_PERIOD <- 1990L:1993L    # population weights are fixed at the pre-reform mean, so
                             # migration the reform caused cannot move them
REF_PERIOD <- -1L            # reference year of the regression event studies

OUTCOMES <- data.table(id    = c("mort_0_64", "mort_65plus"),
                       label = c("Deaths, ages 0-64", "Deaths, ages 65 and older"))
ESTIMATORS <- data.table(
  id    = c("cs", "cs_weighted", "twfe", "sunab", "bjs", "etwfe"),
  label = c("Callaway and Sant'Anna", "Callaway and Sant'Anna, population-weighted",
            "Two-way fixed effects", "Sun and Abraham", "Borusyak, Jaravel and Spiess",
            "Wooldridge extended TWFE"))
ESTIMATOR_COLORS <- c(`Callaway and Sant'Anna` = "#08306b", `Two-way fixed effects` = "#d95f02",
                      `Sun and Abraham` = "#1b9e77", `Borusyak, Jaravel and Spiess` = "#7570b3",
                      `Wooldridge extended TWFE` = "#e7298a")
# Optional estimators degrade: a missing package drops one comparison, never the run.
HAS_BJS   <- requireNamespace("didimputation", quietly = TRUE)
HAS_ETWFE <- requireNamespace("etwfe", quietly = TRUE)
fixest::setFixest_notes(FALSE)

# ──────────────────────────────────────────────────────────────────────────────
# 2. UTILITY HELPERS
# ──────────────────────────────────────────────────────────────────────────────
LOG_FILE <- NULL   # PART D points this at the run log
say <- function(level, ...) {
  line <- sprintf("  [%-4s] %s", level, paste0(c(...), collapse = ""))
  message(line)
  if (!is.null(LOG_FILE)) cat(line, "\n", file = LOG_FILE, append = TRUE, sep = "")
  invisible(line)
}
ok   <- function(...) say("OK", ...)
info <- function(...) say("INFO", ...)
warn <- function(...) say("WARN", ...)

# Runs one estimator. Each distinct warning is logged once instead of lost; an
# optional estimator that fails is left out with its reason, and only a required
# one (the primary) can stop the run.
logged <- function(label, expr, required = FALSE) {
  seen <- character(0)
  tryCatch(withCallingHandlers(expr,
      warning = function(w) {
        text <- substr(gsub("\\s+", " ", conditionMessage(w)), 1L, 150L)
        if (!text %chin% seen) {
          seen <<- c(seen, text)
          warn(label, ": ", text)
        }
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")),
    error = function(e) {
      if (required) stop(label, " failed: ", conditionMessage(e), call. = FALSE)
      warn(label, " failed and is left out: ", conditionMessage(e))
      NULL
    })
}

fmt <- function(x, digits) {
  fifelse(is.finite(x), formatC(x, format = "f", digits = digits, big.mark = ","), "")
}
stars <- function(estimate, se, latex = TRUE) {
  p <- 2 * stats::pnorm(-abs(estimate / se))
  s <- fifelse(is.na(p), "", fifelse(p < 0.01, "***", fifelse(p < 0.05, "**",
                                                              fifelse(p < 0.10, "*", ""))))
  if (latex) fifelse(nzchar(s), paste0("$^{", s, "}$"), "") else gsub("\\*", "\\\\*", s)
}

# ──────────────────────────────────────────────────────────────────────────────
# 3. LOAD + VALIDATE
# ──────────────────────────────────────────────────────────────────────────────
validate_panel <- function(panel) {
  missing_columns <- setdiff(c("fips", "year", "cohort_year", "population", OUTCOMES$id),
                             names(panel))
  if (length(missing_columns)) {
    stop("The panel lacks column(s) ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }
  in_window <- panel[year %in% WINDOW]
  stopifnot(
    "one row per county and year" = !anyDuplicated(panel[, .(fips, year)]),
    "78 counties" = uniqueN(panel$fips) == 78L,
    "balanced inside the window" = all(in_window[, .N, by = fips]$N == length(WINDOW)),
    "every county has one cohort" = !anyNA(panel$cohort_year) &&
      all(panel[, uniqueN(cohort_year), by = fips]$V1 == 1L),
    "the pre-period is observed" = all(PRE_PERIOD %in% panel$year),
    "population is positive" = all(panel$population > 0))
  for (column in OUTCOMES$id) {
    if (!all(is.finite(panel[[column]]) & panel[[column]] >= 0)) {
      stop(column, " has missing or negative values.", call. = FALSE)
    }
  }
  ok("panel: ", uniqueN(panel$fips), " counties x ", length(WINDOW), " years in the window; ",
     "cohorts ", paste(sort(unique(panel$cohort_year)), collapse = ", "))
  invisible(TRUE)
}

# ──────────────────────────────────────────────────────────────────────────────
# 4. BUILD -- one outcome as an estimation frame
# ──────────────────────────────────────────────────────────────────────────────
analysis_frame <- function(panel, outcome, estimation_years = WINDOW) {
  weights <- panel[year %in% PRE_PERIOD, .(w = mean(population)), by = fips]
  d <- merge(panel[year %in% estimation_years, .(fips, year, cohort_year, y = get(outcome))],
             weights, by = "fips")
  # A cohort treated after the window is not yet treated in every year of it, so it
  # is a comparison county and nothing else. Coding it 0 says so; under not-yet-
  # treated comparisons it enters exactly the cells it entered before, and no
  # group without a post-treatment year is requested.
  d[, gname := fifelse(cohort_year > max(estimation_years), 0L, as.integer(cohort_year))]
  d[, `:=`(idnum = as.integer(factor(fips)), treated = as.integer(gname > 0L),
           rel_year = fifelse(gname > 0L, year - gname, NA_integer_))]
  setorder(d, idnum, year)
  d[]
}
pre_treatment_mean <- function(d) d[treated == 1L & year < gname, mean(y)]

# How many comparison counties stand behind each post-treatment cell, and the cell's
# weight in the simple ATT (its cohort's size). Not-yet-treated comparison sets shrink
# as cohorts enter; a cell whose comparison is one county leaves the standard error
# unable to see that county's own noise, which the tests in PART C quantify.
comparison_support <- function(d) {
  cohorts <- d[treated == 1L, .(n_treated = uniqueN(idnum)), by = gname]
  cells <- merge(CJ(gname = cohorts$gname, year = sort(unique(d$year)))[year >= gname],
                 cohorts, by = "gname")
  cells[, n_comparison := vapply(year, function(t) d[gname == 0L | gname > t, uniqueN(idnum)],
                                 integer(1))]
  cells[, weight := n_treated / sum(n_treated)][]
}

# ──────────────────────────────────────────────────────────────────────────────
# 5. ESTIMATE
# ──────────────────────────────────────────────────────────────────────────────
# ── 5a. Callaway and Sant'Anna, the primary estimator ────────────────────────
# Not-yet-treated comparisons, because no county is never treated. The universal
# base period measures every group-time effect, before and after treatment, from
# the cohort's year g-1, so the event study's leads and lags share one baseline and
# its e = -1 coefficient is zero by construction. The bootstrap clusters by county,
# where shocks persist; the reform was assigned by cohort, but six cohorts are too
# few clusters to cluster on. Leads are read with their simultaneous band, and no
# joint pre-test is printed: it has little power at this size, and conditioning on
# passing it distorts the inference that follows (Roth 2022).
run_cs <- function(d, weighted = FALSE, dynamic = TRUE, bootstrap = TRUE, faster = FALSE) {
  set.seed(SEED)
  fit <- did::att_gt(yname = "y", tname = "year", idname = "idnum", gname = "gname",
                     data = as.data.frame(d), panel = TRUE, control_group = "notyettreated",
                     anticipation = 0L, est_method = "dr", base_period = "universal",
                     weightsname = if (weighted) "w" else NULL, alp = ALPHA,
                     bstrap = bootstrap, cband = bootstrap, biters = BITERS,
                     clustervars = "idnum", faster_mode = faster)
  simple <- did::aggte(fit, type = "simple", bstrap = bootstrap, biters = BITERS,
                       cband = FALSE, alp = ALPHA)
  out <- list(att = simple$overall.att, se = simple$overall.se)
  if (dynamic) {
    path <- did::aggte(fit, type = "dynamic", bstrap = bootstrap, biters = BITERS,
                       cband = bootstrap, alp = ALPHA)
    critical <- unname(path$crit.val.egt)
    if (!isTRUE(is.finite(critical) && critical > 0)) critical <- stats::qnorm(1 - ALPHA / 2)
    out$event <- data.table(event_year = as.integer(path$egt), estimate = path$att.egt,
                            std_error = path$se.egt)
    out$event[, `:=`(conf_low = estimate - critical * std_error,
                     conf_high = estimate + critical * std_error)]
    out$critical_value <- critical
  }
  out
}

# ── 5b. Two-way fixed effects, and the weights it puts on treated cells ──────
coefficient_path <- function(fit, pattern) {
  ct <- as.data.table(fixest::coeftable(fit), keep.rownames = "term")
  setnames(ct, 1:3, c("term", "estimate", "std_error"))
  ct[, event_year := suppressWarnings(as.integer(sub(pattern, "\\1", term)))]
  ct[!is.na(event_year), .(event_year, estimate, std_error)]
}

run_twfe <- function(d, dynamic = TRUE) {
  dd <- copy(d)[, post := as.integer(treated == 1L & year >= gname)]
  static <- fixest::feols(y ~ post | idnum + year, data = dd, cluster = ~idnum)
  out <- list(att = unname(stats::coef(static)["post"]), se = unname(fixest::se(static)["post"]))
  if (dynamic) {
    dd[, rel := fifelse(treated == 1L, rel_year, REF_PERIOD)]
    path <- fixest::feols(y ~ i(rel, treated, ref = REF_PERIOD) | idnum + year,
                          data = dd, cluster = ~idnum)
    out$event <- coefficient_path(path, "^rel::(-?[0-9]+).*$")
  }
  out
}

# By Frisch-Waugh-Lovell the static coefficient is sum(r * y) / sum(r^2), with r the
# post indicator net of county and year effects. Since r is orthogonal to both sets
# of fixed effects, the coefficient is a weighted sum of the treated cells' effects
# with weights r / sum(r^2), which sum to one. A treated county-year with r < 0
# enters with a negative weight: typically an early cohort late in its exposure,
# used as a control for later cohorts while its own effect is still growing
# (Goodman-Bacon 2021; de Chaisemartin and D'Haultfoeuille 2020).
twfe_weights <- function(d) {
  dd <- copy(d)[, post := as.integer(treated == 1L & year >= gname)]
  auxiliary <- fixest::feols(post ~ 1 | idnum + year, data = dd)
  dd[, residual := as.numeric(stats::resid(auxiliary))]
  cells <- dd[post == 1L, .(fips, year, weight = residual / sum(dd$residual^2))]
  stopifnot(abs(sum(cells$weight) - 1) < 1e-6)
  cells
}

# ── 5c. Sun and Abraham ──────────────────────────────────────────────────────
# The overall ATT comes from summary(agg = "att"), which applies the estimator's
# interaction weights; averaging the event-time coefficients would discard them.
# Inside the window San Juan is the only county never treated, so each cohort's
# effects are identified from San Juan and from the cohort's own year before entry.
# That makes this estimator noisier here than those using not-yet-treated counties.
run_sunab <- function(d) {
  dd <- copy(d)[, cohort_sa := fifelse(gname == 0L, 10000L, gname)]
  fit <- fixest::feols(y ~ sunab(cohort_sa, year) | idnum + year, data = dd, cluster = ~idnum)
  overall <- summary(fit, agg = "att")$coeftable
  list(att = overall["ATT", "Estimate"], se = overall["ATT", "Std. Error"],
       event = coefficient_path(fit, "^year::(-?[0-9]+)$"))
}

# ── 5d. Borusyak, Jaravel and Spiess imputation ──────────────────────────────
# County and year effects are fitted on untreated county-years only and used to
# impute each treated cell's untreated outcome. The columns carry a prefix because
# didimputation failed on an outcome named y in the research pipeline.
run_bjs <- function(d) {
  frame <- as.data.frame(d[, .(bjs_id = idnum, bjs_year = year, bjs_outcome = y,
                               bjs_cohort = fifelse(gname == 0L, NA_integer_, gname))])
  overall <- didimputation::did_imputation(
    data = frame, yname = "bjs_outcome", gname = "bjs_cohort", tname = "bjs_year",
    idname = "bjs_id", cluster_var = "bjs_id")
  path <- as.data.table(didimputation::did_imputation(
    data = frame, yname = "bjs_outcome", gname = "bjs_cohort", tname = "bjs_year",
    idname = "bjs_id", cluster_var = "bjs_id",
    horizon = 0:max(frame$bjs_year - frame$bjs_cohort, na.rm = TRUE)))
  list(att = overall$estimate[1L], se = overall$std.error[1L],
       event = path[, .(event_year = as.integer(term), estimate, std_error = std.error)])
}

# ── 5e. Wooldridge extended TWFE ─────────────────────────────────────────────
# County fixed effects (ivar) rather than cohort fixed effects: the two agree only
# when no county-year is missing, and every other estimator compares a county with
# itself.
run_etwfe <- function(d) {
  fit <- etwfe::etwfe(fml = y ~ 1, tvar = year, gvar = gname, data = as.data.frame(d),
                      ivar = idnum, vcov = ~idnum, cgroup = "notyet")
  overall <- as.data.table(etwfe::emfx(fit, type = "simple"))
  path <- as.data.table(etwfe::emfx(fit, type = "event"))
  list(att = overall$estimate[1L], se = overall$std.error[1L],
       event = path[, .(event_year = as.integer(as.character(event)), estimate,
                        std_error = std.error)])
}

# ── 5f. One outcome, every estimator ─────────────────────────────────────────
estimate_outcome <- function(panel, outcome) {
  d <- analysis_frame(panel, outcome)
  fits <- list(
    cs          = logged("C&S", run_cs(d), required = TRUE),
    cs_weighted = logged("C&S weighted", run_cs(d, weighted = TRUE, dynamic = FALSE),
                         required = TRUE),
    twfe        = logged("TWFE", run_twfe(d), required = TRUE),
    sunab       = logged("Sun-Abraham", run_sunab(d)),
    bjs         = if (HAS_BJS) logged("BJS", run_bjs(d)) else NULL,
    etwfe       = if (HAS_ETWFE) logged("ETWFE", run_etwfe(d)) else NULL)
  for (k in names(fits)[!vapply(fits, is.null, logical(1))]) {
    ok(sprintf("%-44s ATT %8.2f  (SE %.2f)", ESTIMATORS[id == k, label], fits[[k]]$att,
               fits[[k]]$se))
  }
  list(frame = d, pre_mean = pre_treatment_mean(d), fits = fits, twfe_weights = twfe_weights(d),
       support = comparison_support(d))
}

# ──────────────────────────────────────────────────────────────────────────────
# 6. FORMAT + WRITE
# ──────────────────────────────────────────────────────────────────────────────
# One row per outcome and estimator, with what is needed to read the estimate: the
# pre-treatment mean, the effect as a percent of it, and, because the panel is
# simulated, the planted value the estimator targets.
att_digest <- function(results, targets) {
  rbindlist(lapply(OUTCOMES$id, function(o) {
    r <- results[[o]]
    rbindlist(lapply(ESTIMATORS$id, function(k) {
      fit <- r$fits[[k]]
      if (is.null(fit)) return(NULL)
      planted <- if (k == "cs_weighted") targets[[o]]$att_weighted else targets[[o]]$att
      data.table(outcome = o, estimator = k, att = fit$att, se = fit$se,
                 pre_mean = r$pre_mean, att_percent_of_mean = 100 * fit$att / r$pre_mean,
                 planted_att = planted, gap_to_planted = fit$att - planted,
                 treated_counties = r$frame[treated == 1L, uniqueN(fips)],
                 county_years = nrow(r$frame))
    }))
  }))
}

tex_row <- function(label, cells) paste0(label, " & ", paste(cells, collapse = " & "), " \\\\")
md_row  <- function(label, cells) paste0("| ", label, " | ", paste(cells, collapse = " | "), " |")

wrap_table <- function(format, caption, label, header, body, notes) {
  k <- length(header)
  if (format == "md") {
    return(c(paste0("**", caption, "**"), "", md_row("", header),
             paste0("|---|", strrep("---:|", k)), body, "", paste0("*Notes:* ", notes)))
  }
  c(paste0("% Written by staggered_did_evaluation.R, ", format(Sys.Date())),
    "\\begin{table}[!htbp]", "\\centering", "\\begin{threeparttable}",
    paste0("\\caption{", caption, "}"), paste0("\\label{", label, "}"),
    paste0("\\begin{tabular}{l", strrep("c", k), "}"), "\\toprule",
    tex_row("", header), tex_row("", paste0("(", seq_len(k), ")")), "\\midrule",
    body, "\\bottomrule", "\\end{tabular}",
    "\\begin{tablenotes}[flushleft]", "\\footnotesize",
    paste0("\\item \\textit{Notes:} ", notes), "\\end{tablenotes}",
    "\\end{threeparttable}", "\\end{table}")
}

# Outcomes across the columns; the estimate, its standard error, the baseline and
# the effect as a percent of it down the rows.
build_tables <- function(digest, results, format = c("tex", "md")) {
  format <- match.arg(format)
  latex <- format == "tex"
  row <- if (latex) tex_row else md_row
  value <- function(k, column) digest[estimator == k][match(OUTCOMES$id, outcome)][[column]]
  estimate <- function(k) paste0(fmt(value(k, "att"), 2), stars(value(k, "att"), value(k, "se"), latex))
  std_err  <- function(k) paste0("(", fmt(value(k, "se"), 2), ")")
  subhead  <- function(text) if (latex) c("\\midrule", paste0("\\multicolumn{3}{l}{\\textit{", text,
                                                              "}} \\\\")) else row(paste0("*", text, "*"), c("", ""))
  header <- if (latex) sub("0-64", "0--64", OUTCOMES$label) else OUTCOMES$label
  dash <- if (latex) "--" else "-"
  stars_note <- if (latex) "$^{*}\\,p<0.10$, $^{**}\\,p<0.05$, $^{***}\\,p<0.01$." else
    "\\* p<0.10, \\*\\* p<0.05, \\*\\*\\* p<0.01."
  sample_note <- paste0("Outcomes are deaths per 100,000 residents of each age group in a simulated panel ",
                        "of 78 counties, 1990 to 1999, that follows the reform's rollout schedule. The ",
                        "planted effect on deaths at ages 0", dash, "64 grows with years of exposure; ",
                        "at ages 65 and older it is zero. ")
  main_body <- c(
    row("ATT", estimate("cs")), row("", std_err("cs")),
    row("Pre-treatment mean", fmt(value("cs", "pre_mean"), 1)),
    row("ATT as percent of pre-treatment mean", fmt(value("cs", "att_percent_of_mean"), 1)),
    row("Population-weighted ATT", estimate("cs_weighted")), row("", std_err("cs_weighted")),
    subhead("Planted in the simulation"),
    row("ATT", fmt(value("cs", "planted_att"), 2)),
    row("Population-weighted ATT", fmt(value("cs_weighted", "planted_att"), 2)),
    if (latex) "\\midrule" else NULL,
    row("Treated counties", fmt(value("cs", "treated_counties"), 0)),
    row("County-years", fmt(value("cs", "county_years"), 0)))
  main_notes <- paste0(sample_note, "Average treatment effects on the treated are estimated with ",
                       "Callaway and Sant'Anna (2021) against counties not yet treated, with a ",
                       "universal base period. The population-weighted ATT weights each county by ",
                       "its mean population in 1990", dash, "1993. Standard errors in parentheses ",
                       "come from a multiplier bootstrap with 1,000 draws, clustered by county. ",
                       "Source: simulated data, simulate\\_rollout\\_panel(). ", stars_note)
  keys <- intersect(c("cs", "twfe", "sunab", "bjs", "etwfe"), digest$estimator)
  negative_share <- vapply(OUTCOMES$id, function(o) 100 * results[[o]]$twfe_weights[, mean(weight < 0)],
                           numeric(1))
  comparison_body <- c(
    unlist(lapply(keys, function(k) c(row(ESTIMATORS[id == k, label], estimate(k)),
                                      row("", std_err(k))))),
    if (latex) "\\midrule" else NULL,
    row("Planted ATT", fmt(value("cs", "planted_att"), 2)),
    row("Treated county-years weighted negatively by TWFE (percent)", fmt(negative_share, 1)))
  comparison_notes <- paste0(sample_note, "Each row estimates the ATT on the same panel. Two-way fixed ",
                             "effects regresses the outcome on a post-treatment indicator with county and ",
                             "year fixed effects; Sun and Abraham (2021) weight cohort-by-year effects by ",
                             "cohort shares; Borusyak, Jaravel and Spiess (2024) impute untreated outcomes ",
                             "from untreated county-years; Wooldridge (2025) is extended two-way fixed ",
                             "effects with county fixed effects. Standard errors in parentheses, clustered ",
                             "by county: multiplier bootstrap (1,000 draws) for Callaway and Sant'Anna, ",
                             "analytic for the others. Source: simulated data, simulate\\_rollout\\_panel(). ", stars_note)
  if (!latex) {
    main_notes <- gsub("\\\\_", "_", main_notes)
    comparison_notes <- gsub("\\\\_", "_", comparison_notes)
  }
  list(main = wrap_table(format, "Effect of the move to Medicaid managed care on mortality, simulated panel",
                         "tab:main_att", header, main_body, main_notes),
       comparison = wrap_table(format, "Alternative estimators, simulated panel",
                               "tab:estimators", header, comparison_body, comparison_notes))
}

theme_sample <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")
}

plot_event_study <- function(event, planted_path, y_label) {
  ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3, color = "grey40") +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3, color = "grey40") +
    ggplot2::geom_line(data = planted_path, ggplot2::aes(event_year, planted, linetype = "Planted effect"),
                       color = "#6baed6", linewidth = 0.9) +
    ggplot2::geom_errorbar(data = event[is.finite(conf_low)],
                           ggplot2::aes(event_year, ymin = conf_low, ymax = conf_high),
                           width = 0.2, color = "#08306b", linewidth = 0.5) +
    ggplot2::geom_point(data = event, ggplot2::aes(event_year, estimate,
                        color = "Callaway and Sant'Anna, 95% simultaneous band"), shape = 16, size = 2.6) +
    ggplot2::scale_color_manual(values = "#08306b", name = NULL) +
    ggplot2::scale_linetype_manual(values = "solid", name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(min(event$event_year), max(event$event_year), 1L)) +
    ggplot2::labs(x = "Years since the county moved to Medicaid managed care",
                  y = paste0(y_label, " per 100,000")) +
    theme_sample()
}

plot_estimator_paths <- function(result, planted_path, y_label) {
  paths <- rbindlist(lapply(c("cs", "twfe", "sunab", "bjs", "etwfe"), function(k) {
    event <- result$fits[[k]]$event
    if (is.null(event)) return(NULL)
    event <- event[, .(event_year, estimate)]
    if (!REF_PERIOD %in% event$event_year) event <- rbind(event, data.table(event_year = REF_PERIOD, estimate = 0))
    event[, estimator := ESTIMATORS[id == k, label]]
  }))
  paths[, estimator := factor(estimator, levels = names(ESTIMATOR_COLORS))]
  ggplot2::ggplot(paths, ggplot2::aes(event_year, estimate, color = estimator)) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3, color = "grey40") +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3, color = "grey40") +
    ggplot2::geom_line(data = planted_path, ggplot2::aes(event_year, planted, linetype = "Planted effect"),
                       inherit.aes = FALSE, color = "grey55", linewidth = 0.9) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.6), shape = 16, size = 2.2) +
    ggplot2::scale_color_manual(values = ESTIMATOR_COLORS, name = NULL, drop = TRUE) +
    ggplot2::scale_linetype_manual(values = "solid", name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(min(paths$event_year), max(paths$event_year), 1L)) +
    ggplot2::labs(x = "Years since the county moved to Medicaid managed care",
                  y = paste0(y_label, " per 100,000")) +
    theme_sample() + ggplot2::guides(color = ggplot2::guide_legend(nrow = 2L))
}

write_evaluation_outputs <- function(panel, results, targets, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  digest <- att_digest(results, targets)
  events <- rbindlist(lapply(OUTCOMES$id, function(o) rbindlist(lapply(
    c("cs", "twfe", "sunab", "bjs", "etwfe"), function(k) {
      event <- results[[o]]$fits[[k]]$event
      if (is.null(event)) NULL else copy(event)[, `:=`(outcome = o, estimator = k)]
    }), fill = TRUE)), fill = TRUE)
  events <- merge(events, rbindlist(lapply(OUTCOMES$id, function(o)
    copy(targets[[o]]$path)[, outcome := o])), by = c("outcome", "event_year"), all.x = TRUE)
  fwrite(panel, file.path(out_dir, "simulated_panel.csv"))
  fwrite(digest, file.path(out_dir, "att_estimates.csv"))
  fwrite(events, file.path(out_dir, "event_study_estimates.csv"))
  for (format in c("tex", "md")) {
    tables <- build_tables(digest, results, format)
    writeLines(tables$main, file.path(out_dir, paste0("table_main_att.", format)))
    writeLines(tables$comparison, file.path(out_dir, paste0("table_estimators.", format)))
  }
  main <- "mort_0_64"
  y_label <- OUTCOMES[id == main, label]
  ggplot2::ggsave(file.path(out_dir, "figure_event_study.png"),
                  plot_event_study(results[[main]]$fits$cs$event, targets[[main]]$path, y_label),
                  width = 7.5, height = 4.5, dpi = 200, bg = "white")
  ggplot2::ggsave(file.path(out_dir, "figure_estimator_paths.png"),
                  plot_estimator_paths(results[[main]], targets[[main]]$path, y_label),
                  width = 7.5, height = 4.8, dpi = 200, bg = "white")
  ok("wrote tables (.tex and .md), figures and estimate digests to the output folder")
  digest
}

summarize_results <- function(digest, results) {
  unlist(lapply(OUTCOMES$id, function(o) {
    cs <- digest[outcome == o & estimator == "cs"]
    cw <- digest[outcome == o & estimator == "cs_weighted"]
    tw <- digest[outcome == o & estimator == "twfe"]
    c(sprintf("%s: Callaway and Sant'Anna %.2f (SE %.2f) against a planted %.2f; population-weighted %.2f (SE %.2f) against a planted %.2f.",
              OUTCOMES[id == o, label], cs$att, cs$se, cs$planted_att, cw$att, cw$se, cw$planted_att),
      sprintf("    Two-way fixed effects %.2f (SE %.2f), %.2f from the planted ATT; it weights %.0f percent of treated county-years negatively.",
              tw$att, tw$se, tw$att - tw$planted_att,
              100 * results[[o]]$twfe_weights[, mean(weight < 0)]))
  }))
}

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART C -- TESTS AGAINST THE PLANTED EFFECT                              ║
# ╚══════════════════════════════════════════════════════════════════════════╝

run_estimator_tests <- function(schedule, replications = 200L) {
  results <- list()
  record <- function(test, passed, detail = "", note = FALSE) {
    status <- if (note) "NOTE" else if (isTRUE(passed)) "PASS" else "FAIL"
    results[[length(results) + 1L]] <<- data.table(test = test, status = status, detail = detail)
    say(status, test, if (nzchar(detail)) paste0("  (", detail, ")") else "")
  }
  gap <- function(a, b) abs(a - b) / max(abs(b), 1)

  # ── A. No noise ─────────────────────────────────────────────────────────────
  clean <- simulate_rollout_panel(schedule, noise = FALSE)
  target <- planted_targets(clean)
  saved_log <- LOG_FILE
  LOG_FILE <<- NULL
  fit <- suppressMessages(estimate_outcome(clean, "mort_0_64"))
  LOG_FILE <<- saved_log
  cs <- fit$fits$cs
  record("A1 C&S reproduces the planted ATT", gap(cs$att, target$att) < 1e-8,
         sprintf("%.6f against %.6f", cs$att, target$att))
  record("A2 population-weighted C&S reproduces the planted weighted ATT",
         gap(fit$fits$cs_weighted$att, target$att_weighted) < 1e-8,
         sprintf("%.6f against %.6f", fit$fits$cs_weighted$att, target$att_weighted))
  path <- merge(cs$event, target$path, by = "event_year")
  record("A3 C&S event study reproduces the planted path",
         nrow(path) == nrow(target$path) && max(abs(path$estimate - path$planted)) < 1e-8,
         paste0(nrow(path), " event times"))
  for (k in c("sunab", "bjs", "etwfe")) {
    estimate <- fit$fits[[k]]$att
    if (is.null(estimate)) {
      info("A4 skipped for ", k, ": package not installed")
      next
    }
    record(paste0("A4 ", ESTIMATORS[id == k, label], " reproduces the planted ATT"),
           gap(estimate, target$att) < 1e-5, sprintf("%.6f against %.6f", estimate, target$att))
  }
  cells <- merge(fit$twfe_weights, clean[, .(fips, year, tau = planted_effect_0_64)],
                 by = c("fips", "year"))
  implied <- cells[, sum(weight * tau)]
  record("A5 TWFE equals its own weights applied to the planted effects",
         gap(fit$fits$twfe$att, implied) < 1e-5,
         sprintf("%.4f against %.4f", fit$fits$twfe$att, implied))
  record("A6 TWFE misses the planted ATT by more than 10 percent",
         abs(fit$fits$twfe$att / target$att - 1) > 0.10,
         sprintf("%.2f against a planted %.2f", fit$fits$twfe$att, target$att))
  noisy <- analysis_frame(simulate_rollout_panel(schedule), "mort_0_64")
  default_fit <- suppressWarnings(run_cs(noisy, dynamic = FALSE, bootstrap = FALSE))
  fast_fit <- suppressWarnings(run_cs(noisy, dynamic = FALSE, bootstrap = FALSE, faster = TRUE))
  record("A7 did's faster_mode, used in the Monte Carlo, matches the default code",
         gap(fast_fit$att, default_fit$att) < 1e-8 && gap(fast_fit$se, default_fit$se) < 1e-6)

  # ── B. Monte Carlo ──────────────────────────────────────────────────────────
  # Each replication also estimates the window through 1997, where every cell has
  # at least 13 comparison counties. In the full window the 1998 and 1999 cells
  # have one, so the two windows separate the estimator from that feature of the
  # rollout.
  scenarios <- list(`planted effect` = PLANTED_EFFECT, `no effect` = NO_EFFECT)
  fast_cs <- function(frame) suppressWarnings(suppressMessages(
    run_cs(frame, dynamic = FALSE, bootstrap = FALSE, faster = TRUE)))
  draws <- rbindlist(lapply(seq_len(replications), function(r) {
    if (r %% 50L == 0L) info("Monte Carlo replication ", r, " of ", replications)
    rbindlist(lapply(names(scenarios), function(s) {
      sim <- simulate_rollout_panel(schedule, seed = 100000L + r, effect = scenarios[[s]])
      d <- analysis_frame(sim, "mort_0_64")
      cs <- fast_cs(d)
      cs_1997 <- fast_cs(analysis_frame(sim, "mort_0_64", estimation_years = 1990L:1997L))
      tw <- run_twfe(d, dynamic = FALSE)
      data.table(replication = r, scenario = s,
                 planted_att = planted_targets(sim)$att, cs_att = cs$att, cs_se = cs$se,
                 planted_att_1997 = planted_targets(sim, window_end = 1997L)$att,
                 cs_1997_att = cs_1997$att, cs_1997_se = cs_1997$se,
                 twfe_att = tw$att, twfe_se = tw$se)
    }))
  }))
  z <- stats::qnorm(1 - ALPHA / 2)
  covers <- function(estimate, se, target) mean(abs(estimate - target) <= z * se)
  monte_carlo <- draws[, .(
    replications = .N, planted_att = mean(planted_att),
    cs_mean_gap = mean(cs_att - planted_att),
    cs_mc_se = stats::sd(cs_att - planted_att) / sqrt(.N),
    cs_sd_of_estimates = stats::sd(cs_att - planted_att), cs_mean_se = mean(cs_se),
    cs_coverage = covers(cs_att, cs_se, planted_att),
    cs_rejects_zero = mean(abs(cs_att / cs_se) > z),
    cs_1997_sd_of_estimates = stats::sd(cs_1997_att - planted_att_1997),
    cs_1997_mean_se = mean(cs_1997_se),
    cs_1997_coverage = covers(cs_1997_att, cs_1997_se, planted_att_1997),
    cs_1997_rejects_zero = mean(abs(cs_1997_att / cs_1997_se) > z),
    twfe_mean_gap = mean(twfe_att - planted_att),
    twfe_mc_se = stats::sd(twfe_att - planted_att) / sqrt(.N),
    twfe_coverage = covers(twfe_att, twfe_se, planted_att)), by = scenario]
  effect <- monte_carlo[scenario == "planted effect"]
  null <- monte_carlo[scenario == "no effect"]
  # Rates are judged within three binomial standard errors of their nominal values;
  # below 50 replications they are too noisy to judge and are reported as notes.
  tolerance <- 3 * sqrt(ALPHA * (1 - ALPHA) / replications)
  judged <- replications >= 50L
  record("B1 C&S is centered on the planted ATT", abs(effect$cs_mean_gap) < 3 * effect$cs_mc_se,
         sprintf("mean gap %.2f, Monte Carlo SE %.2f", effect$cs_mean_gap, effect$cs_mc_se))
  record("B2 C&S intervals cover the planted ATT where every cell has 13+ comparison counties",
         abs(effect$cs_1997_coverage - (1 - ALPHA)) <= tolerance, note = !judged,
         sprintf("window 1990-1997: coverage %.3f in %d replications; passes within %.3f of 0.95",
                 effect$cs_1997_coverage, effect$replications, tolerance))
  record("B3 with no planted effect, C&S rejects zero about 5 percent of the time there",
         abs(null$cs_1997_rejects_zero - ALPHA) <= tolerance, note = !judged,
         sprintf("window 1990-1997: rejection rate %.3f; passes within %.3f of 0.05",
                 null$cs_1997_rejects_zero, tolerance))
  record("B4 TWFE's miss is systematic, not noise",
         abs(effect$twfe_mean_gap) > 3 * effect$twfe_mc_se, note = !judged,
         sprintf("mean gap %.2f, Monte Carlo SE %.2f, interval coverage %.3f",
                 effect$twfe_mean_gap, effect$twfe_mc_se, effect$twfe_coverage))
  record("B5 full window: one-county comparison cells make standard errors too small", NA,
         sprintf(paste0("coverage %.3f, rejection of a true zero %.3f; mean SE %.2f against an ",
                        "actual spread of %.2f (window 1990-1997: %.2f against %.2f)"),
                 effect$cs_coverage, null$cs_rejects_zero, effect$cs_mean_se,
                 effect$cs_sd_of_estimates, effect$cs_1997_mean_se, effect$cs_1997_sd_of_estimates),
         note = TRUE)
  list(results = rbindlist(results), monte_carlo = monte_carlo, draws = draws)
}

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART D -- RUN                                                           ║
# ╚══════════════════════════════════════════════════════════════════════════╝

message("\n", strrep("=", 74))
message("  CODE SAMPLE 2 -- staggered DiD evaluation of the move to Medicaid managed care")
message(strrep("=", 74))
MC_REPLICATIONS <- as.integer(Sys.getenv("MC_REPLICATIONS", "200"))
OUT_DIR <- file.path(getwd(), "sample2_output")
dir.create(OUT_DIR, showWarnings = FALSE)
LOG_FILE <- file.path(OUT_DIR, "run_log.txt")
writeLines(paste0("DiazVargas_code_sample2_staggered_DiD.R, ", format(Sys.time(), "%Y-%m-%d %H:%M")), LOG_FILE)
if (!HAS_BJS || !HAS_ETWFE) warn("didimputation or etwfe is missing; that comparison is left out")

# ── Simulate the panel on the real rollout schedule ───────────────────────────
schedule <- fread(text = COHORT_SCHEDULE, colClasses = c(fips = "character"))
stopifnot(nrow(schedule) == 78L, !anyDuplicated(schedule$fips), !anyNA(schedule$cohort_year))
panel <- simulate_rollout_panel(schedule)
validate_panel(panel)
targets <- list(mort_0_64 = planted_targets(panel))
targets$mort_65plus <- list(att = 0, att_weighted = 0,
                            path = copy(targets$mort_0_64$path)[, planted := 0])

# ── Estimate, write, summarize ────────────────────────────────────────────────
results <- list()
for (o in OUTCOMES$id) {
  message("\n--- ", OUTCOMES[id == o, label], " ---")
  results[[o]] <- estimate_outcome(panel, o)
}
digest <- write_evaluation_outputs(panel, results, targets, OUT_DIR)
support <- results[[1L]]$support
summary_text <- c(summarize_results(digest, results), sprintf(
  "Design: %.0f percent of the ATT's weight is on cells in %s, where one county is the whole comparison group.",
  100 * support[n_comparison == 1L, sum(weight)],
  paste(sort(unique(support[n_comparison == 1L, year])), collapse = " and ")))
writeLines(summary_text, file.path(OUT_DIR, "results_summary.txt"))
for (line in summary_text) info(line)

# ── Test against the planted effect ───────────────────────────────────────────
message("\n--- tests (Monte Carlo: ", MC_REPLICATIONS, " replications per scenario) ---")
tests <- run_estimator_tests(schedule, MC_REPLICATIONS)
fwrite(tests$results, file.path(OUT_DIR, "test_results.csv"))
fwrite(tests$monte_carlo, file.path(OUT_DIR, "monte_carlo_summary.csv"))
if (any(tests$results$status == "FAIL")) {
  stop(sum(tests$results$status == "FAIL"), " test(s) failed; see sample2_output/test_results.csv.",
       call. = FALSE)
}
ok(sum(tests$results$status == "PASS"), " tests pass and ", sum(tests$results$status == "NOTE"),
   " note on the design; results are in sample2_output/")
writeLines(utils::capture.output(utils::sessionInfo()), file.path(OUT_DIR, "session_info.txt"))
