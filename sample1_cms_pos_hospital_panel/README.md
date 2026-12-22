# Sample 1: Medicare-certified hospitals in Puerto Rico by county and year, from CMS Provider of Services files

Dayanara Díaz Vargas, Northeastern University · diazvargas.d@northeastern.edu

## Purpose

This code builds a county-by-year panel of Medicare-certified hospitals in Puerto Rico, 1991 to 2005, from the annual CMS Provider of Services (POS) files. In my job-market paper the panel measures how the supply of certified hospitals changed as Puerto Rico moved from Medicaid for all to Medicaid managed care. The script is a condensed version, about 620 lines, of the cleaner in that project.

Most of the work is placing each hospital in the right county. On island records the POS geography fails in three ways, all found in the real 1991–2005 files. The FIPS state field reads 43, which is neither Puerto Rico's FIPS code (72) nor its SSA code (40). The SSA county field is blank. The city field holds barrios and urbanizaciones (Río Piedras, Caparra Heights, Coto Laurel) rather than county names. A hospital placed in the wrong county changes the outcome of a treated unit and nothing downstream can detect it, so placement follows a fixed cascade with two gates that stop the run.

## Inputs

| Input | Content | Access |
|---|---|---|
| `data/reference/pr_county_ssa_fips.csv` | The 78 counties: SSA county code, FIPS code, name | Public codes; included |
| `data/raw_synthetic/` | Synthetic POS files for 1991–2005 in NBER's layout, the true county-year counts, and the planted test cases | Written by `R/make_synthetic_pos_files.R` on the first run |
| Real POS files (optional) | NBER's extracts of the CMS Provider of Services files, `pos1991.dta.zip` to `pos2005.dta.zip` | Public; point `POS_RAW_DIR` at the folder. The reader follows my research pipeline's column map but was not re-run on the real files for this sample |

The synthetic files reproduce, at small scale, the problems of the real ones: record status M and no A in 1991, the category stored as a labelled Stata integer, the corrupted FIPS state field, barrio names, accents and typos in the city field, two date formats, a provider listed twice in one year, terminated hospitals that stay on file, and off-island hospitals whose cities share a Puerto Rico county's name (Salinas, California). Every provider number, bed count and date in them is invented.

## Methods

1. **Read each year through one column map.** Field names live in a table, so a vintage with a different layout needs a new row, not new code. Only accepted records are kept (status A, or M where a vintage has no A), and only POS category 01, hospitals.
2. **Restrict to the island by provider number** (SSA state 40) before any name lookup, so a hospital in Salinas, California never reaches the Puerto Rico name table.
3. **Activity from dates.** A hospital is active at year end if it was certified by 31 December and not terminated by then. Termination reason codes are not used because their code set could not be verified for these vintages.
4. **Place each record**, most reliable source first: (1) the normalized city name, with a table that maps barrios to counties; (2) the coded FIPS county, its state part repaired from the provider number; (3) the SSA county code; (4) a ZIP code learned from records already placed, used only where one county holds at least 95 percent of that ZIP's records; (5) the provider's own placed years, since a hospital does not move. The city name leads because wherever it disagreed with the repaired coded county, the name was right on inspection.
5. **Gates.** Gate A: where the city name and a coded field both resolve, they must agree on at least 95 percent of records. Gate B: every island hospital-year must place, because a county's zero is only a zero if no record is left unplaced.
6. **Deduplicate** provider-years by a stated rule: keep the record active at year end, then the one reporting beds.
7. **Aggregate onto all 78 counties**, so counties without a hospital carry certified zeros. A county's bed total is missing, not undercounted, when an active hospital in it does not report beds.

## How I validated the code and results

- **Runtime checks** stop the run with a message that says what to fix: a missing year, an unknown record status, either gate, duplicate keys, an unbalanced panel.
- **Known-answer tests** (`tests/test_hospital_panel.R`, run by the driver). The generator computes the true county-year counts from its hospital roster, independently of the files the build reads. The build matches them in all 1,170 county-years, and each placement tier places exactly the record planted for it. Two tests change the input and confirm the checks fire. An unplaceable record stops the build at Gate B. A hospital missing from one year's file shows as a stock-flow residual of −1. All 15 tests pass (`output/test_results.csv`).
- **Accounting checks** on every run: an island stock-flow identity (hospitals active at the end of year t equal those active at the end of t−1, plus entrants, minus exits), certified beds above total beds, and providers placed in more than one county.
- **On the synthetic extract**, city name and coded county agree on 97.3 percent of the 546 records where both exist, and all 630 island hospital-years place. The 30 off-island records carrying Puerto Rico county names are kept out. The one planted record with certified beds above total beds is flagged, not edited. `output/run_log.txt` and `output/validation_report.csv` list every check.

## My contributions

I designed the panel and decided its rules: the island restriction by provider number, the order of the placement tiers and the evidence behind it, the zero tolerance for unplaced records, counting hospitals from the date fields only, and the checks. The data problems the synthetic extract plants are ones I found when running the pipeline on the real 1991–2005 files.

## AI assistance

Claude (Anthropic) wrote most of the code in this sample and in the research pipeline it comes from, as a coding assistant working to my specifications. The analysis is mine. I designed the panel and set every data rule and check. I gave Claude written instructions, examples and coding standards for each step, read the documentation of the packages the code uses and told Claude how to call them, and audited each script, sending it back for correction where it was wrong. I ran the pipeline on the real POS files and checked its output. For this sample, at my direction, Claude condensed the pipeline into one script, wrote the synthetic-data generator and the tests, and drafted this README. The sample's tests ran and passed in a clean R 4.4.3 environment, and `output/` holds that run. I am responsible for its correctness.

## How to run

R 4.3 or later; data.table, haven, ggplot2 and here install on the first run if missing. Open `sample1_cms_pos_hospital_panel.Rproj` in RStudio (or `setwd()` to this folder), then

```r
source("run_sample1.R")    # about 15 seconds
```

To build from the real files instead: `Sys.setenv(POS_RAW_DIR = "path/to/folder"); source("run_sample1.R")`. That path was not re-run for this sample. The known-answer tests run only on the synthetic extract.

## Files

| Path | Content |
|---|---|
| `run_sample1.R` | Driver: builds, writes, tests |
| `R/build_hospital_county_panel.R` | The build: column map, readers, placement, gates, deduplication, county-year panel, checks, outputs |
| `R/make_synthetic_pos_files.R` | Writes the synthetic extract and its known answer |
| `tests/test_hospital_panel.R` | Known-answer and failure tests |
| `output/pr_county_year_hospitals.csv` | The county-year panel (78 counties × 15 years) |
| `output/pr_hospital_year_records.csv` | Hospital-year records, with the tier that placed each |
| `output/validation_report.csv`, `read_audit_by_year.csv`, `placement_by_tier_and_year.csv`, `stock_flow_island.csv` | Checks and audits |
| `output/data_dictionary.csv`, `figure_island_hospitals.png` | Column definitions; island totals by year |

## Limitations

POS lists facilities certified for Medicare, while the health reform changed Medicaid delivery, and these vintages carry no usable Medicaid participation field. The ownership codes are not used because they are unreliable for Puerto Rico in these files. Beds are reported as filed.
