# Code samples

Dayanara Díaz Vargas, PhD candidate in Economics, Northeastern University
diazvargas.d@northeastern.edu · dayanaradiazvargas.com

Two R code samples from my job-market paper, which studies Puerto Rico's move from Medicaid for all, run by public managers, to Medicaid managed care, run by private managers. Each sample runs on its own, needs no data download, and tests its output against a known answer.

Claude (Anthropic) wrote most of the code in both samples, as a coding assistant working to my specifications. The analysis is mine: the research design, the data rules, the estimation choices and the checks. Each sample's README describes what I did and what Claude did.

| Folder | What it shows | Data | Run time |
|---|---|---|---|
| `sample1_cms_pos_hospital_panel/` | Building an analysis dataset from CMS administrative files: fifteen annual files read through one column map, hospitals placed in counties through a gated cascade, duplicates resolved by a stated rule, certified zeros, accounting checks | A synthetic Provider of Services extract that reproduces the real files' problems; the code is written to read the public NBER extracts of the real files | about 15 seconds |
| `sample2_staggered_did/` | Program evaluation with staggered adoption: Callaway and Sant'Anna (2021) against four other estimators, an event study, the weights behind two-way fixed effects, and a Monte Carlo of bias and coverage | A simulated county panel on the reform's real rollout schedule, with a planted effect | about 90 seconds |

Each sample also comes as one self-contained script, `DiazVargas_code_sample1_CMS_hospital_panel.R` and `DiazVargas_code_sample2_staggered_DiD.R`, which runs from an empty folder with `source()` and writes its results next to it.

## Running them

R 4.3 or later. I ran both on R 4.4.3 with data.table 1.18.6, haven 2.5.5, ggplot2 4.0.5, here 1.0.2, fixest 0.14.2, did 2.5.1, didimputation 0.5.1 and etwfe 0.5.0; missing packages install on the first run. Open a sample's `.Rproj` in RStudio (or `setwd()` to its folder) and source its driver:

```r
source("run_sample1.R")   # in sample1_cms_pos_hospital_panel/
source("run_sample2.R")   # in sample2_staggered_did/
```

Each `output/` folder holds the results of a run in a clean R 4.4.3 environment, including `run_log.txt` (every check the run made) and `session_info.txt`. Each sample's README covers its purpose, inputs, methods, validation, my contributions and the AI assistance used.
