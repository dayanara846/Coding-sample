# ==============================================================================
# staggered_did_evaluation.R -- the effect of a staggered county rollout, with
# Callaway and Sant'Anna (2021) as the primary estimator and four comparisons
# ==============================================================================
# DESIGN (from my job-market paper on Puerto Rico's 1993 health reform, which moved
# residents from Medicaid for all, run by public managers, to Medicaid managed care,
# run by private managers, one cohort of counties at a time)
#   Unit: county (78). Time: year, 1990-1999. Treatment: the year a county's
#   residents moved to Medicaid managed care. Every county is eventually treated,
#   so there is no never-treated group and each cohort is compared with counties
#   not yet treated. San Juan entered in 2000, after the window, so inside the
#   window it is only ever a comparison county and is coded that way (gname = 0).
#
# ESTIMATORS
#   C&S    Callaway and Sant'Anna (2021): group-time ATTs against not-yet-treated
#          counties, doubly robust (Sant'Anna and Zhao 2020) with no covariates,
#          universal base period, aggregated with aggte(). Multiplier-bootstrap
#          standard errors clustered by county, seed 1729. PRIMARY. Unweighted (the
#          effect in the average county), with a population-weighted companion
#          (the effect for the average resident).
#   TWFE   two-way fixed effects: a post-treatment indicator with county and year
#          fixed effects. The familiar benchmark; its implicit weights on treated
#          county-years are computed because they explain where it goes wrong.
#   S&A    Sun and Abraham (2021), fixest::sunab(), interaction-weighted ATT.
#   BJS    Borusyak, Jaravel and Spiess (2024), imputation, didimputation.
#   ETWFE  Wooldridge (2025), extended TWFE with county fixed effects, etwfe.
#   The four comparisons use analytic standard errors clustered by county.
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

library(data.table)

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
LOG_FILE <- NULL   # run_sample2.R points this at output/run_log.txt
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
# unable to see that county's own noise, which tests/ quantifies.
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
                       "Source: R/simulate\\_rollout\\_panel.R. ", stars_note)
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
                             "analytic for the others. Source: R/simulate\\_rollout\\_panel.R. ", stars_note)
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
  ok("wrote tables (.tex and .md), figures and estimate digests to output/")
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
