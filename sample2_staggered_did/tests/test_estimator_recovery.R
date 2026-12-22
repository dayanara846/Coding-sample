# ==============================================================================
# test_estimator_recovery.R -- do the estimators find the effect that was planted?
# ==============================================================================
# A  NO NOISE. With the noise switched off parallel trends hold exactly, so each
#    heterogeneity-robust estimator must reproduce the planted ATT to rounding,
#    and TWFE must equal its own weights applied to the planted effects while
#    missing the planted ATT.
# B  MONTE CARLO. With noise, across replications, C&S must be centered on the
#    planted ATT, its 95 percent intervals must cover it about 95 percent of the
#    time, and with no planted effect it must reject zero about 5 percent of the
#    time. TWFE's average miss must be too large to be noise.
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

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
