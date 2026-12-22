**Alternative estimators, simulated panel**

|  | Deaths, ages 0-64 | Deaths, ages 65 and older |
|---|---:|---:|
| Callaway and Sant'Anna | 22.89\*\*\* | 7.30 |
|  | (5.28) | (58.36) |
| Two-way fixed effects | 10.03\*\* | 8.47 |
|  | (4.92) | (47.15) |
| Sun and Abraham | 20.29\*\*\* | 3.97 |
|  | (4.79) | (47.67) |
| Borusyak, Jaravel and Spiess | 24.47\*\*\* | 53.39 |
|  | (4.19) | (40.76) |
| Wooldridge extended TWFE | 24.47\*\*\* | 53.39 |
|  | (4.29) | (41.81) |
| Planted ATT | 17.88 | 0.00 |
| Treated county-years weighted negatively by TWFE (percent) | 32.3 | 32.3 |

*Notes:* Outcomes are deaths per 100,000 residents of each age group in a simulated panel of 78 counties, 1990 to 1999, that follows the reform's rollout schedule. The planted effect on deaths at ages 0-64 grows with years of exposure; at ages 65 and older it is zero. Each row estimates the ATT on the same panel. Two-way fixed effects regresses the outcome on a post-treatment indicator with county and year fixed effects; Sun and Abraham (2021) weight cohort-by-year effects by cohort shares; Borusyak, Jaravel and Spiess (2024) impute untreated outcomes from untreated county-years; Wooldridge (2025) is extended two-way fixed effects with county fixed effects. Standard errors in parentheses, clustered by county: multiplier bootstrap (1,000 draws) for Callaway and Sant'Anna, analytic for the others. Source: R/simulate_rollout_panel.R. \* p<0.10, \*\* p<0.05, \*\*\* p<0.01.
