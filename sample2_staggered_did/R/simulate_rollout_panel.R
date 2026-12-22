# ==============================================================================
# simulate_rollout_panel.R -- a county mortality panel on the reform's rollout
# schedule, with a planted effect, to check the estimators against a known answer
# ==============================================================================
# THE SCHEDULE is the real one (data/cohort_schedule.csv): 78 counties moved from
# Medicaid for all to Medicaid managed care in six cohorts, 1994, 1995, 1996, 1997,
# 1998 and, for San Juan, 2000. Everything else is simulated. Deaths are Poisson
# draws around a latent rate per 100,000,
#     county level + common trend and year shock + AR(1) county shock + planted effect,
# so small counties are noisy, as county death rates are, and shocks persist within
# a county, which is why standard errors are clustered by county.
#
# THE PLANTED EFFECT on deaths at ages 0-64, per 100,000:
#     tau_it = (a_g + b * (t - g)) * (1 + c * z_i)    for t >= g, and 0 before
# The intercept a_g differs by cohort, the slope b makes the effect grow with
# exposure, and z_i, the county's standardized log population, makes it larger in
# bigger counties. Growth with exposure is what biases two-way fixed effects under
# staggered adoption: counties treated earlier serve as controls while their own
# effect is still rising. The size gradient separates the population-weighted ATT
# from the unweighted one. Deaths at ages 65 and older carry no planted effect.
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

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
