# Sample 2: Staggered difference-in-differences evaluation of a county rollout of Medicaid managed care

Dayanara Díaz Vargas, Northeastern University · diazvargas.d@northeastern.edu

## Purpose

Puerto Rico's 1993 health reform moved residents from Medicaid for all, run by public managers, to Medicaid managed care, run by private managers, one cohort of counties at a time between 1994 and 2000. This code estimates the effect of that kind of staggered rollout on county mortality. It is the estimation core of my job-market paper. Callaway and Sant'Anna (2021) is the primary estimator, and two-way fixed effects (TWFE), Sun and Abraham (2021), Borusyak, Jaravel and Spiess (2024) and Wooldridge (2025) are the comparisons.

The sample runs on a simulated county panel that keeps the reform's real rollout schedule and plants a known effect, so every estimate can be checked against the truth.

## Inputs

- `data/cohort_schedule.csv`: the year each of the 78 counties moved to Medicaid managed care, as used in my paper (18 counties in 1994, 27 in 1995, 7 in 1996, 13 in 1997, 12 in 1998, and San Juan in 2000).
- Everything else is simulated by `R/simulate_rollout_panel.R`. Deaths at ages 0–64 and at 65 and older are Poisson draws around a latent rate per 100,000. The rate is built from a county level, a common trend and year shock, a persistent county shock (AR(1), so errors are correlated within county over time) and the planted effect. The planted effect on deaths at ages 0–64 differs by cohort, grows by 4 deaths per 100,000 for each year after entry, and is larger in more populous counties. At ages 65 and older it is zero.

## Methods

- **Estimands.** The ATT averaged over treated county-years in 1990–1999; the event-study path by years since entry; and a population-weighted ATT with weights fixed at each county's 1990–1993 population. The unweighted ATT is the effect in the average county; the weighted one is the effect for the average resident.
- **Callaway and Sant'Anna.** Group-time ATTs against counties not yet treated (every county is eventually treated, so there is no never-treated group), doubly robust with no covariates, universal base period, and a multiplier bootstrap with 1,000 draws clustered by county (seed 1729). San Juan enters in 2000, after the window, so within it San Juan is only a comparison county. Pre-trends are read from the event-study leads with simultaneous bands. No joint pre-test is printed: at this size it has little power, and conditioning on passing it distorts the inference that follows (Roth 2022).
- **Two-way fixed effects**, with its implicit weights on treated county-years computed by Frisch–Waugh–Lovell. The weights show why TWFE misses here. Counties treated early serve as controls for later cohorts while their own effect is still growing, so 32 percent of treated county-years enter with negative weight.
- **Sun and Abraham** through `fixest::sunab()`, aggregated with its interaction weights. **Borusyak, Jaravel and Spiess** imputation through `didimputation`. **Wooldridge's extended TWFE**, with county fixed effects, through `etwfe`. If either optional package is missing, its column drops and the run continues.

## Results on the simulated panel

| | Deaths, ages 0-64 | Deaths, ages 65 and older |
|---|---:|---:|
| ATT, Callaway and Sant'Anna | 22.89\*\*\* | 7.30 |
| | (5.28) | (58.36) |
| Pre-treatment mean | 318.9 | 4,112.1 |
| ATT as percent of pre-treatment mean | 7.2 | 0.2 |
| Population-weighted ATT | 24.64\*\*\* | 36.69 |
| | (4.73) | (54.12) |
| Planted ATT / planted weighted ATT | 17.88 / 20.39 | 0 / 0 |
| Two-way fixed effects | 10.03\*\* (4.92) | 8.47 (47.15) |
| Sun and Abraham | 20.29\*\*\* (4.79) | 3.97 (47.67) |
| Borusyak, Jaravel and Spiess | 24.47\*\*\* (4.19) | 53.39 (40.76) |
| Wooldridge extended TWFE | 24.47\*\*\* (4.29) | 53.39 (41.81) |

Standard errors in parentheses, clustered by county. \* p<0.10, \*\* p<0.05, \*\*\* p<0.01. Full tables with notes are in `output/table_main_att.tex` and `output/table_estimators.tex` (and `.md`). The imputation and extended TWFE estimates coincide, as they should without covariates.

![Event study](output/figure_event_study.png)

The heterogeneity-robust estimates fall between 20.29 and 24.47, within 1.6 standard errors of the planted 17.88. TWFE, at 10.03, falls below the truth by a margin that its own weights explain (next section).

## How I validated the code and results

1. **No noise.** With the noise switched off, parallel trends hold exactly, so a correct estimator must return the planted effect up to rounding. Callaway and Sant'Anna, its weighted version, its event-study path, Sun and Abraham, the imputation estimator and extended TWFE all reproduce the planted ATT of 17.879871. TWFE returns 10.60, which equals its own weights applied to the planted effects, so its gap is fully accounted for by those weights. A further check confirms that the fast code path used in the Monte Carlo gives the default code's estimate.
2. **Monte Carlo, 200 replications per scenario.** Callaway and Sant'Anna is centered on the planted ATT (mean gap 0.56, Monte Carlo standard error 0.56). TWFE misses by 6.31 on average (Monte Carlo standard error 0.40), about 35 percent of the planted effect. In the window 1990–1997, Callaway and Sant'Anna's 95 percent intervals cover the planted ATT in 94.0 percent of replications, and with no planted effect it rejects zero in 4.0 percent.
3. **What the Monte Carlo found about the design.** In the full window, coverage falls to 86 percent and a true zero is rejected 12 percent of the time; the mean standard error is 5.93 against an actual spread of 7.87. The cause is the rollout. By 1998 every county except San Juan has entered, so the 1998 and 1999 cells, 46 percent of the ATT's weight, have one comparison county, and no standard error can see the noise of a one-county comparison group. In the window through 1997 every cell has 13 or more comparison counties and the shortfall disappears, which isolates the cause. The test suite reports this as a note: it is a property of the design, not of the code, and it means the full-window standard errors understate uncertainty.
4. **Mechanical checks.** Runtime checks on the panel (one row per county-year, balance, one cohort per county). The LaTeX tables pass a structural check of column counts, booktabs rules and note placement with no errors. Seeds are fixed, so a rerun reproduces every number.

## My contributions

The research design and the estimation choices are mine: Callaway and Sant'Anna with not-yet-treated comparisons as the primary estimator, the universal base period, clustering by county, coding the 2000 cohort as a comparison county inside the window, fixed pre-period population weights, the set of comparison estimators, and reading leads without a joint pre-test. The estimator code is condensed from my paper's estimation scripts, including fixes from my own runs, such as taking the Sun and Abraham aggregate from its interaction weights rather than averaging event-time coefficients.

## AI assistance

Claude (Anthropic) wrote most of the code in this sample and in the estimation scripts it comes from, as a coding assistant working to my specifications. The analysis is mine. I chose the design and every estimation setting, gave Claude written instructions and examples, read the documentation of did, fixest, didimputation and etwfe and told Claude how to use each package, and audited each script, sending it back for correction where it was wrong. I ran the scripts on my county data and checked the results. For this sample, at my direction, Claude condensed the scripts into one file, wrote the simulation and the tests, and drafted this README. The sample's tests ran and passed in a clean R 4.4.3 environment, and `output/` holds that run. I am responsible for its correctness.

## How to run

R 4.3 or later; data.table, fixest, did, ggplot2 and here install on the first run if missing, and didimputation and etwfe are optional. Open `sample2_staggered_did.Rproj` in RStudio (or `setwd()` to this folder), then

```r
source("run_sample2.R")    # about 90 seconds, most of it the Monte Carlo
```

`Sys.setenv(MC_REPLICATIONS = "50")` before sourcing shortens the Monte Carlo; below 50 replications its rate checks are reported as notes.

## Files

| Path | Content |
|---|---|
| `run_sample2.R` | Driver: simulates, estimates, writes, tests |
| `R/staggered_did_evaluation.R` | Validation, estimation frame, the five estimators, TWFE weights, comparison support, tables and figures |
| `R/simulate_rollout_panel.R` | The simulated panel and the planted estimands |
| `tests/test_estimator_recovery.R` | No-noise and Monte Carlo tests |
| `output/att_estimates.csv`, `event_study_estimates.csv` | Every estimate with its planted value |
| `output/table_*.tex`, `table_*.md`, `figure_*.png` | Tables and figures |
| `output/test_results.csv`, `monte_carlo_summary.csv`, `results_summary.txt` | Validation results |

## Limitations

The outcomes are simulated and my county data are not included, so the numbers here say what the estimators do under a stated data-generating process, not what the reform did. A simulation also checks the code only against the problems it builds in; here those are heterogeneous and growing effects, small noisy counties, persistent county shocks and a thinning comparison group.
