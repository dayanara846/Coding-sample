# ==============================================================================
# CODE SAMPLE 1 -- Medicare-certified hospitals in Puerto Rico by county and
# year, built from CMS Provider of Services files
# Dayanara Diaz Vargas, Northeastern University, diazvargas.d@northeastern.edu
# ==============================================================================
# README
#
# HOW TO RUN
#   Save this file in an empty folder, open R or RStudio, make that folder the
#   working directory, and run
#       source("DiazVargas_code_sample1_CMS_hospital_panel.R")
#   It needs R 4.3 or later and installs data.table, haven and ggplot2 if they
#   are missing. It takes about 15 seconds and writes its results, run log and
#   test results to ./sample1_output/. The same code split into a driver,
#   functions and tests, with the outputs of a run, is in the folder
#   sample1_cms_pos_hospital_panel of https://github.com/dayanara846/Coding-sample
#
# PURPOSE
#   Builds a county-by-year panel of Medicare-certified hospitals in Puerto
#   Rico, 1991-2005, from the annual CMS Provider of Services (POS) files. In my
#   job-market paper the panel measures how the supply of certified hospitals
#   changed as Puerto Rico moved from Medicaid for all to Medicaid managed care.
#   Most of the work is placing each hospital in the right county. On island
#   records the FIPS state field reads 43, the SSA county field is blank, and
#   the city field holds barrios (Rio Piedras, Caparra Heights) instead of
#   county names. A hospital placed in the wrong county changes a treated
#   unit's outcome, and nothing downstream can detect it.
#
# INPUTS
#   By default, a synthetic POS extract written by PART B in NBER's layout, with
#   the problems found in the real 1991-2005 files: record status M and no A in
#   1991, a labelled Stata category, the corrupted FIPS state field, barrio
#   names, accents and typos, two date formats, a duplicated provider-year,
#   terminated hospitals that stay on file, and off-island hospitals whose
#   cities share a Puerto Rico county's name (Salinas, California). All
#   identifiers are invented. The 78-county SSA-to-FIPS table is in PART 0.
#   To read the public NBER extracts of the real files instead, run
#       Sys.setenv(POS_RAW_DIR = "<folder with pos1991.dta.zip ... pos2005.dta.zip>")
#   before sourcing. That path follows my research pipeline's column map but
#   was not re-run for this sample.
#
# METHODS (PART A)
#   Each year is read through one column map. Only accepted hospital records
#   are kept, the island is identified by provider number before any name
#   lookup, and activity comes from the certification and termination dates.
#   Each record is placed by a cascade, most reliable source first: city name
#   with a barrio-to-county table, coded FIPS with its state part repaired, SSA
#   code, a ZIP learned from placed records, and the provider's own placed
#   years. Two gates stop the run: city name and coded county must agree on 95
#   percent of records, and every island hospital-year must place. Duplicates
#   are resolved by a stated rule, and the panel covers all 78 counties, so a
#   county without a hospital is a certified zero.
#
# VALIDATION (PART C)
#   Runtime checks stop the run with a message on any broken assumption. The
#   tests compare the panel with true counts that the generator computes from
#   its hospital roster, independently of the files: all 1,170 county-years
#   match, each placement tier places the record planted for it, an unplaceable
#   record stops the build, and a record missing from one file shows as a
#   stock-flow residual. All 15 tests pass.
#
# MY CONTRIBUTIONS
#   I designed the panel and decided its rules: the island restriction, the
#   order of the placement tiers and the evidence behind it, zero tolerance for
#   unplaced records, counting hospitals from dates only, and the checks. The
#   data problems the synthetic extract plants are ones I found running the
#   pipeline on the real files.
#
# AI ASSISTANCE
#   Claude (Anthropic) wrote most of this code, in this sample and in the
#   research pipeline it comes from, as a coding assistant working to my
#   specifications. I gave Claude written instructions, examples and coding
#   standards, read the documentation of the packages used and told Claude how
#   to call them, audited each script and had it corrected where it fell short,
#   and ran and checked the pipeline on the real files. For this sample, at my
#   direction, Claude condensed the pipeline into this script, wrote the
#   synthetic-data generator and the tests, and drafted this README. The tests
#   ran and passed in a clean R 4.4.3 environment. I am responsible for the
#   code's correctness.
# ==============================================================================

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART 0 -- PACKAGES AND REFERENCE DATA                                   ║
# ╚══════════════════════════════════════════════════════════════════════════╝

for (pkg in c("data.table", "haven", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
suppressPackageStartupMessages(library(data.table))

# The 78 counties with SSA county code, FIPS code and name (public codes). SSA and
# FIPS numbering differ and no formula maps one to the other, so this is a table.
PR_COUNTY_TABLE <- "ssa_county,fips,county_name
40010,72001,ADJUNTAS
40020,72003,AGUADA
40030,72005,AGUADILLA
40040,72007,AGUAS BUENAS
40050,72009,AIBONITO
40060,72011,ANASCO
40070,72013,ARECIBO
40080,72015,ARROYO
40090,72017,BARCELONETA
40100,72019,BARRANQUITAS
40110,72021,BAYAMON
40120,72023,CABO ROJO
40130,72025,CAGUAS
40140,72027,CAMUY
40145,72029,CANOVANAS
40150,72031,CAROLINA
40160,72033,CATANO
40170,72035,CAYEY
40180,72037,CEIBA
40190,72039,CIALES
40200,72041,CIDRA
40210,72043,COAMO
40220,72045,COMERIO
40230,72047,COROZAL
40240,72049,CULEBRA
40250,72051,DORADO
40260,72053,FAJARDO
40265,72054,FLORIDA
40270,72055,GUANICA
40280,72057,GUAYAMA
40290,72059,GUAYANILLA
40300,72061,GUAYNABO
40310,72063,GURABO
40320,72065,HATILLO
40330,72067,HORMIGUEROS
40340,72069,HUMACAO
40350,72071,ISABELA
40360,72073,JAYUYA
40370,72075,JUANA DIAZ
40380,72077,JUNCOS
40390,72079,LAJAS
40400,72081,LARES
40410,72083,LAS MARIAS
40420,72085,LAS PIEDRAS
40430,72087,LOIZA
40440,72089,LUQUILLO
40450,72091,MANATI
40460,72093,MARICAO
40470,72095,MAUNABO
40480,72097,MAYAGUEZ
40490,72099,MOCA
40500,72101,MOROVIS
40510,72103,NAGUABO
40520,72105,NARANJITO
40530,72107,OROCOVIS
40540,72109,PATILLAS
40550,72111,PENUELAS
40560,72113,PONCE
40570,72115,QUEBRADILLAS
40580,72117,RINCON
40590,72119,RIO GRANDE
40610,72121,SABANA GRANDE
40620,72123,SALINAS
40630,72125,SAN GERMAN
40640,72127,SAN JUAN
40650,72129,SAN LORENZO
40660,72131,SAN SEBASTIAN
40670,72133,SANTA ISABEL
40680,72135,TOA ALTA
40690,72137,TOA BAJA
40700,72139,TRUJILLO ALTO
40710,72141,UTUADO
40720,72143,VEGA ALTA
40730,72145,VEGA BAJA
40740,72147,VIEQUES
40750,72149,VILLALBA
40760,72151,YABUCOA
40770,72153,YAUCO"

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART A -- THE BUILD                                                     ║
# ╚══════════════════════════════════════════════════════════════════════════╝

# ──────────────────────────────────────────────────────────────────────────────
# 1. SETUP -- constants and the column map
# ──────────────────────────────────────────────────────────────────────────────
POS_HOSPITAL_CATEGORY <- "01"   # POS provider category for hospitals
PR_SSA_STATE  <- "40"           # a CMS provider number begins with the SSA state code
PR_FIPS_STATE <- "72"
AGREEMENT_FLOOR    <- 0.95      # Gate A
UNPLACED_TOLERANCE <- 0L        # Gate B
ZIP_PURITY_FLOOR   <- 0.95      # a ZIP places only if one county holds >= 95% of its records
ZIP_MIN_RECORDS    <- 3L
DATE_PIVOT_YY      <- 31L       # YYMMDD: yy >= 31 is 19yy. Medicare certification began in
                                # 1966 and no date in these files is later than 2005.

# Where each field lives, as data rather than code: a vintage with another layout
# needs a row here, not edits throughout. The prov#### names are those of the NBER
# extracts of the 1991-2005 files; fipstate and fipcnty are the FIPS fields NBER adds.
POS_FIELDS <- data.table(
  field    = c("provider_number", "category", "record_status", "participation_date",
               "termination_date", "beds_total", "beds_certified", "city",
               "ssa_county", "fips_state", "fips_county"),
  column   = c("prov1680", "prov0075", "prov1720", "prov1565", "prov4500",
               "prov0740", "prov0755", "prov3225", "prov2695", "fipstate", "fipcnty"),
  fallback = c(NA, NA, NA, NA, "prov2810", NA, NA, "prov0115", NA, NA, NA),
  required = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
stopifnot(!anyDuplicated(POS_FIELDS$field), !anyDuplicated(POS_FIELDS$column))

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

# A Stata column arrives as haven_labelled; as.character() on it can return the
# label instead of the stored code, so the class is dropped first.
as_chr <- function(x) {
  z <- trimws(as.character(unclass(x)))
  z[!nzchar(z) | z %chin% c("NA", ".", "NaN")] <- NA_character_
  z
}
as_num <- function(x) suppressWarnings(as.numeric(as_chr(x)))
code2  <- function(x) {                     # "1", "01" and 1 are the same category
  z <- as_chr(x)
  n <- suppressWarnings(as.integer(z))
  fifelse(!is.na(n), sprintf("%02d", n), z)
}

# POS dates arrive as YYYYMMDD or YYMMDD, depending on the vintage.
parse_pos_date <- function(x) {
  raw <- as_chr(x)
  out <- rep(as.Date(NA), length(raw))
  long <- which(nchar(raw) == 8L)
  out[long] <- as.Date(raw[long], "%Y%m%d")
  short <- which(nchar(raw) == 6L)
  if (length(short)) {
    yy <- as.integer(substr(raw[short], 1L, 2L))
    century <- ifelse(yy >= DATE_PIVOT_YY, "19", "20")
    out[short] <- as.Date(paste0(century, raw[short]), "%Y%m%d")
  }
  out
}

# City strings carry accents, address prefixes, a trailing "PR" and barrio names.
# Matching is EXACT after normalizing: a fuzzy near-miss that lands in the wrong
# county is worse than an unplaced record, which at least stops the run (Gate B).
normalize_city <- function(x) {
  # Accents go before toupper(), which leaves non-ASCII letters alone in a C locale.
  m <- chartr("\u00c1\u00c9\u00cd\u00d3\u00da\u00d1\u00dc\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc",
              "AEIOUNUAEIOUNU", as_chr(x))
  m <- toupper(m)
  for (prefix in c("URB", "URBANIZACION", "EXT", "BO", "BARRIO", "BDA", "SECT",
                   "SECTOR", "COM", "COMUNIDAD")) {
    m <- sub(paste0("^", prefix, "\\.?\\s+"), "", m)
  }
  m <- sub("\\s+(PUERTO RICO|PR|P\\.R\\.)$", "", m)
  m <- trimws(gsub("\\s+", " ", m))
  # Barrios and sectors are not counties. These are long-standing municipal
  # boundaries, and without them the island's densest hospital cluster (Rio
  # Piedras, Hato Rey, Santurce) does not resolve. Typos are the ones observed.
  m[m %chin% c("MAYAQUEZ", "MAYAGQUEZ")]                  <- "MAYAGUEZ"
  m[m %chin% c("BAYAMO", "BAYOMON")]                      <- "BAYAMON"
  m[m %chin% c("AGUADILA", "AGAUDILLA")]                  <- "AGUADILLA"
  m[m %chin% c("RIO PIEDRAS", "SANTURCE", "HATO REY", "CONDADO", "PUERTO NUEVO",
               "MIRAMAR", "OLD SAN JUAN", "VIEJO SAN JUAN")] <- "SAN JUAN"
  m[m %chin% c("ISLA VERDE", "65TH INFANTRY")]            <- "CAROLINA"
  m[m %chin% "LEVITTOWN"]                                 <- "TOA BAJA"
  m[m %chin% c("CAPARRA", "CAPARRA HEIGHTS", "CAPARRA TERRACE")] <- "GUAYNABO"
  m[grepl("LOMAS VERDES", m)]                             <- "BAYAMON"
  m[grepl("COTO LAUREL", m)]                              <- "PONCE"
  m[grepl("RAMEY", m)]                                    <- "AGUADILLA"
  m[grepl("ROOSEVELT ROADS", m)]                          <- "CEIBA"
  # Punctuation goes last, after every mapping has seen the raw string, so a key
  # containing a digit (65TH INFANTRY) is not destroyed before it can match.
  m <- trimws(gsub("\\s+", " ", gsub("[^A-Z ]", " ", m)))
  m[!nzchar(m)] <- NA_character_
  m
}

ADDRESS_PREFIXES <- c("RES", "RESIDENCIAL", "COND", "CONDOMINIO", "PARC", "PARCELAS",
                      "REPTO", "REPARTO", "JARDINES", "ESTANCIAS", "VILLAS", "ALTURAS",
                      "COLINAS", "CALLE", "AVE", "AVENIDA", "CARR", "CARRETERA", "KM")
strip_address_prefixes <- function(x) {
  for (prefix in ADDRESS_PREFIXES) x <- sub(paste0("^", prefix, "\\.?\\s+"), "", x)
  trimws(x)
}

# Exactly one county name on word boundaries. "PONCE / JUANA DIAZ" names two
# counties and resolves to neither: nothing in the field says which is the site.
county_name_contained <- function(x, counties) {
  hits <- vapply(counties$pattern, grepl, logical(length(x)), x = x)
  hits <- matrix(hits, nrow = length(x))
  one  <- rowSums(hits) == 1L
  out  <- rep(NA_character_, length(x))
  out[one] <- counties$fips[max.col(hits[one, , drop = FALSE], ties.method = "first")]
  out
}

place_by_name <- function(city, counties) {
  normalized <- normalize_city(city)
  fips <- counties$fips[match(normalized, counties$county_name)]
  tier <- fifelse(!is.na(fips), "city_name", NA_character_)
  pending <- which(is.na(fips) & !is.na(normalized))
  if (length(pending)) {
    hit <- counties$fips[match(strip_address_prefixes(normalized[pending]),
                               counties$county_name)]
    fips[pending] <- hit
    tier[pending[!is.na(hit)]] <- "city_name"
  }
  pending <- which(is.na(fips) & !is.na(normalized))
  if (length(pending)) {
    hit <- county_name_contained(normalized[pending], counties)
    fips[pending] <- hit
    tier[pending[!is.na(hit)]] <- "city_name_contained"
  }
  list(fips = fips, tier = tier)
}

# The ZIP field is not documented for these vintages, so it is found by content:
# on island records a ZIP is five digits beginning 006, 007 or 009, and no other
# field looks like that. Finding it this way checks itself on the records it serves.
find_zip_column <- function(df) {
  if (nrow(df) < 20L) return(NA_character_)
  for (candidate in names(df)) {
    v <- as_chr(df[[candidate]])
    v <- v[!is.na(v)]
    if (length(v) < 0.8 * nrow(df) || uniqueN(v) < 5L) next
    if (mean(grepl("^00[679][0-9]{2}$", v)) >= 0.9) return(candidate)
  }
  NA_character_
}

# ──────────────────────────────────────────────────────────────────────────────
# 3. LOAD + VALIDATE -- the county reference table and the raw files
# ──────────────────────────────────────────────────────────────────────────────
load_county_table <- function(csv_text) {
  counties <- fread(text = csv_text, colClasses = "character")
  stopifnot(identical(names(counties), c("ssa_county", "fips", "county_name")),
            nrow(counties) == 78L, !anyDuplicated(counties$fips),
            !anyDuplicated(counties$ssa_county), !anyDuplicated(counties$county_name),
            all(startsWith(counties$fips, PR_FIPS_STATE)),
            all(startsWith(counties$ssa_county, PR_SSA_STATE)))
  counties[, pattern := paste0("(^|[^A-Z])", county_name, "($|[^A-Z])")]
  # The contained-name tier is safe only if no county name sits inside another
  # (Toa Alta and Toa Baja, Vega Alta and Vega Baja). Checked, not assumed.
  nested <- outer(counties$pattern, counties$county_name, Vectorize(grepl))
  stopifnot(sum(nested) == nrow(counties))
  counties[]
}

# Every requested year must have a file: a county with no hospital record in a
# year that was never read is unknown, not zero.
locate_pos_files <- function(raw_dir, years) {
  found <- vapply(years, function(year) {
    candidates <- file.path(raw_dir, paste0("pos", year, c(".dta.zip", ".zip", ".dta", ".csv")))
    hit <- candidates[file.exists(candidates)]
    if (length(hit)) hit[1L] else NA_character_
  }, character(1))
  if (anyNA(found)) {
    stop("No POS file for year(s) ", paste(years[is.na(found)], collapse = ", "),
         " in ", raw_dir, ". Zeros cannot be certified for years that were not read.",
         call. = FALSE)
  }
  found
}

read_pos_file <- function(path) {
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    exdir <- tempfile("pos_")
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
    inner <- utils::unzip(path, exdir = exdir)
    inner <- inner[grepl("\\.(dta|csv)$", inner, ignore.case = TRUE)]
    if (!length(inner)) stop(basename(path), " holds no .dta or .csv file.", call. = FALSE)
    path <- inner[1L]
  }
  df <- if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    fread(path, colClasses = "character")
  } else {
    as.data.table(haven::read_dta(path))
  }
  setnames(df, tolower(names(df)))
  df
}

get_field <- function(df, field_name) {
  spec <- POS_FIELDS[field == field_name]
  value <- if (spec$column %chin% names(df)) as_chr(df[[spec$column]]) else
    rep(NA_character_, nrow(df))
  if (!is.na(spec$fallback) && spec$fallback %chin% names(df)) {
    value <- fcoalesce(value, as_chr(df[[spec$fallback]]))   # per record, not per file
  }
  value
}

# Accepted records only. The 1991 file carries the legacy master status M and no A,
# so the rule falls back to M where A is absent and records which rule it used.
select_accepted <- function(df, year) {
  status <- toupper(get_field(df, "record_status"))
  observed <- sort(unique(stats::na.omit(status)))
  rule <- if ("A" %chin% observed) {
    "accepted_A"
  } else if ("M" %chin% observed) {
    "legacy_master_M"
  } else if (!length(observed)) {
    "status_blank_all_kept"
  } else {
    stop("POS ", year, " has record statuses ", paste(observed, collapse = ", "),
         " but neither A nor M. Inspect the layout before trusting this year.", call. = FALSE)
  }
  keep <- switch(rule, accepted_A = status %chin% "A",
                 legacy_master_M = status %chin% "M", rep(TRUE, nrow(df)))
  list(data = df[keep], rule = rule, n_dropped = sum(!keep))
}

# ──────────────────────────────────────────────────────────────────────────────
# 4. BUILD -- one POS year into island hospital records
# ──────────────────────────────────────────────────────────────────────────────
read_pos_year <- function(path, year, counties) {
  df <- read_pos_file(path)
  missing_columns <- POS_FIELDS[required == TRUE & !column %chin% names(df), column]
  if (length(missing_columns)) {
    stop("POS ", year, " (", basename(path), ") lacks required column(s) ",
         paste(missing_columns, collapse = ", "), ". Add this vintage's names to POS_FIELDS.",
         call. = FALSE)
  }
  n_source <- nrow(df)
  accepted <- select_accepted(df, year)
  df <- accepted$data[code2(get_field(accepted$data, "category")) %chin% POS_HOSPITAL_CATEGORY]

  # The island restriction comes from the provider number, before any name lookup.
  # Several county names are also place names in U.S. states (Salinas, Ponce,
  # Carolina, Florida), so a name lookup run on every record would add off-island
  # hospitals to treated counties. The count of such records is kept as evidence.
  provider <- toupper(gsub("[^0-9A-Za-z]", "", get_field(df, "provider_number")))
  on_island <- nchar(provider) == 6L & startsWith(provider, PR_SSA_STATE)
  n_name_collisions <- sum(!is.na(place_by_name(get_field(df[!on_island], "city"),
                                                counties)$fips))
  df <- df[on_island]
  provider <- provider[on_island]

  # Activity rests on the two date fields only. A hospital is active at year end
  # if it was certified by 31 December and not terminated by then. Termination
  # reason codes are not used: their code set could not be verified for these
  # vintages, and a wrong reading would make hospitals vanish from counties.
  participation <- parse_pos_date(get_field(df, "participation_date"))
  termination   <- parse_pos_date(get_field(df, "termination_date"))
  year_end <- as.Date(sprintf("%d-12-31", year))

  # Geography, tiers 1 to 3 (tiers 4 and 5 need the pooled years; section 5).
  by_name <- place_by_name(get_field(df, "city"), counties)
  county_part <- suppressWarnings(as.integer(get_field(df, "fips_county")))
  coded_fips  <- fifelse(!is.na(county_part) & !county_part %in% c(0L, 999L),
                         paste0(PR_FIPS_STATE, sprintf("%03d", county_part)), NA_character_)
  coded_fips[!coded_fips %chin% counties$fips] <- NA_character_
  state_field <- get_field(df, "fips_state")
  ssa_number  <- suppressWarnings(as.integer(get_field(df, "ssa_county")))
  ssa_fips <- counties$fips[match(paste0(PR_SSA_STATE, sprintf("%03d", ssa_number)),
                                  counties$ssa_county)]
  zip_column <- find_zip_column(df)
  zip <- if (is.na(zip_column)) rep(NA_character_, nrow(df)) else as_chr(df[[zip_column]])
  zip[!grepl("^00[679][0-9]{2}$", zip)] <- NA_character_

  records <- data.table(
    provider_number = provider, year = as.integer(year),
    city_raw = get_field(df, "city"), zip = zip,
    fips_name = by_name$fips, fips_coded = fcoalesce(coded_fips, ssa_fips),
    # On the island the name leads: where the repaired coded county disagrees with
    # the city, the city was right on inspection (Caparra is in Guaynabo, the field
    # says San Juan; Isla Verde is in Carolina, the field says Loiza).
    fips = fcoalesce(by_name$fips, coded_fips, ssa_fips),
    placement_tier = fcase(!is.na(by_name$fips), by_name$tier,
                           !is.na(coded_fips), "coded_fips",
                           !is.na(ssa_fips), "ssa_county", default = NA_character_),
    participation_date = participation, termination_date = termination,
    active_year_end = (is.na(participation) | participation <= year_end) &
      (is.na(termination) | termination > year_end),
    is_entry = !is.na(participation) & year(participation) == year,
    is_exit  = !is.na(termination) & year(termination) == year,
    beds_total = as_num(get_field(df, "beds_total")),
    beds_certified = as_num(get_field(df, "beds_certified")),
    record_status_rule = accepted$rule)

  audit <- data.table(
    year = as.integer(year), file = basename(path), n_source_records = n_source,
    record_status_rule = accepted$rule, n_status_dropped = accepted$n_dropped,
    n_island_hospital_records = nrow(records),
    n_offisland_records_with_pr_county_name = n_name_collisions,
    n_fipstate_not_72_repaired = sum(!is.na(coded_fips) & !state_field %chin% PR_FIPS_STATE),
    zip_column = zip_column)
  list(records = records, audit = audit)
}

# ──────────────────────────────────────────────────────────────────────────────
# 5. BUILD -- pool the years, finish placement, gate, deduplicate
# ──────────────────────────────────────────────────────────────────────────────
# Tier 4. A ZIP learned from records that already placed, accepted only where one
# county holds essentially all of its records; a ZIP straddling two places nothing.
place_by_learned_zip <- function(hosp) {
  learned <- hosp[!is.na(fips) & !is.na(zip), .N, by = .(zip, fips)]
  learned[, zip_records := sum(N), by = zip]
  learned <- learned[N / zip_records >= ZIP_PURITY_FLOOR & zip_records >= ZIP_MIN_RECORDS,
                     .(zip, zip_fips = fips)]
  hosp <- merge(hosp, learned, by = "zip", all.x = TRUE, sort = FALSE)
  hosp[is.na(fips) & !is.na(zip_fips), `:=`(fips = zip_fips, placement_tier = "zip_learned")]
  hosp[, zip_fips := NULL][]
}

# Tier 5. Where a provider placed in some years and not in others (a typo in one
# vintage), its placed years name the county, but only if they all agree.
place_by_provider_history <- function(hosp) {
  history <- hosp[!is.na(fips), .(n_counties = uniqueN(fips), history_fips = fips[1L]),
                  by = provider_number][n_counties == 1L, .(provider_number, history_fips)]
  hosp <- merge(hosp, history, by = "provider_number", all.x = TRUE, sort = FALSE)
  hosp[is.na(fips) & !is.na(history_fips),
       `:=`(fips = history_fips, placement_tier = "provider_history")]
  hosp[, history_fips := NULL][]
}

check_name_coded_agreement <- function(hosp) {
  testable <- hosp[!is.na(fips_name) & !is.na(fips_coded)]
  if (!nrow(testable)) {
    warn("no record carries both a city-name and a coded county; Gate A could not run")
    return(NA_real_)
  }
  agreement <- testable[, mean(fips_name == fips_coded)]
  if (agreement < AGREEMENT_FLOOR) {
    print(testable[fips_name != fips_coded, .N, by = .(city_raw, fips_name, fips_coded)])
    stop(sprintf("Gate A: city name and coded county agree on %.1f%% of %d records, below %.0f%%.",
                 100 * agreement, nrow(testable), 100 * AGREEMENT_FLOOR),
         " At least one source is placing hospitals in the wrong county; the",
         " disagreeing pairs are printed above.", call. = FALSE)
  }
  ok(sprintf("Gate A: city name and coded county agree on %.1f%% of %d records",
             100 * agreement, nrow(testable)))
  agreement
}

check_all_placed <- function(hosp) {
  unplaced <- hosp[is.na(fips)]
  if (nrow(unplaced) > UNPLACED_TOLERANCE) {
    print(unplaced[, .(provider_number, year, city_raw, zip)])
    stop("Gate B: ", nrow(unplaced), " island hospital-year(s) place in no county (listed",
         " above). Their counties' zeros would be unknown, not zero. Add the city",
         " variant to normalize_city() or check the record.", call. = FALSE)
  }
  ok("Gate B: all ", format(nrow(hosp), big.mark = ","), " island hospital-years placed")
  invisible(TRUE)
}

# A provider can appear twice in one annual file; keeping both double counts beds.
# The rule is stated rather than left to row order: prefer the record active at
# year end, then the one reporting beds.
deduplicate_provider_years <- function(hosp) {
  hosp[, `:=`(rank_active = fifelse(active_year_end, 0L, 1L),
              rank_beds = fifelse(is.na(beds_total), 1L, 0L))]
  setorder(hosp, provider_number, year, rank_active, rank_beds)
  duplicates <- hosp[, .N, by = .(provider_number, year)][N > 1L]
  hosp <- unique(hosp, by = c("provider_number", "year"))
  hosp[, c("rank_active", "rank_beds") := NULL]
  list(hosp = hosp, duplicates = duplicates)
}

# ──────────────────────────────────────────────────────────────────────────────
# 6. BUILD -- the county-year panel on a 78-county spine
# ──────────────────────────────────────────────────────────────────────────────
# The spine comes from the reference table, not from POS, so a county with no
# hospital exists in the panel and carries a zero. A county total of beds is NA
# when any active hospital in it does not report beds: an undercount presented as
# a total is worse than a missing value.
build_county_year <- function(hosp, counties, years) {
  totals <- hosp[, .(
    n_hospital_records = .N,
    n_hospitals    = sum(active_year_end),
    n_entries      = sum(is_entry),
    n_exits        = sum(is_exit),
    beds_total     = if (any(active_year_end & is.na(beds_total))) NA_real_ else
      sum(beds_total[active_year_end]),
    beds_certified = if (any(active_year_end & is.na(beds_certified))) NA_real_ else
      sum(beds_certified[active_year_end])), by = .(fips, year)]
  totals[, in_pos := TRUE]
  panel <- merge(CJ(fips = counties$fips, year = as.integer(years)), totals,
                 by = c("fips", "year"), all.x = TRUE)
  # Certified zeros: Gate B has passed, so a county-year without a placed record
  # has no hospital record at all.
  count_columns <- c("n_hospital_records", "n_hospitals", "n_entries", "n_exits")
  for (column in count_columns) set(panel, which(is.na(panel$in_pos)), column, 0L)
  for (column in c("beds_total", "beds_certified")) set(panel, which(is.na(panel$in_pos)), column, 0)
  panel <- merge(panel, counties[, .(fips, county_name)], by = "fips")
  panel[, `:=`(has_hospital = n_hospitals > 0L, in_pos = NULL)]
  setcolorder(panel, c("fips", "county_name", "year"))
  stopifnot(nrow(panel) == 78L * length(years), !anyDuplicated(panel[, .(fips, year)]),
            !anyNA(panel[, ..count_columns]))
  panel[order(fips, year)]
}

# ──────────────────────────────────────────────────────────────────────────────
# 7. VALIDATE -- identities the panel must satisfy
# ──────────────────────────────────────────────────────────────────────────────
# Stock and flow at the island level: hospitals active at the end of year t equal
# those active at the end of t-1, plus entrants still active, minus exits of
# hospitals that were in the stock. A nonzero residual is a hospital that appears
# or disappears without a date, which the count would otherwise absorb silently.
stock_flow_check <- function(hosp) {
  island <- hosp[, .(n_active = sum(active_year_end),
                     n_entries_active = sum(is_entry & active_year_end),
                     n_exits_from_stock = sum(is_exit & !is_entry)), by = year][order(year)]
  island[, residual := n_active - (shift(n_active) + n_entries_active - n_exits_from_stock)]
  island[]
}

build_validation_report <- function(audit, hosp, duplicates, agreement, stock_flow, panel) {
  moved <- hosp[, uniqueN(fips), by = provider_number][V1 > 1L, .N]
  beds_inverted <- hosp[beds_certified > beds_total, .N]
  bad_years <- stock_flow[!is.na(residual) & residual != 0L, year]
  check <- function(name, result, status, detail) {
    data.table(check = name, result = as.character(result), status = status, detail = detail)
  }
  rbind(
    check("years read", nrow(audit), "PASS", paste(range(audit$year), collapse = "-")),
    check("record status rule", paste(unique(audit$record_status_rule), collapse = "; "),
          "INFO", "accepted_A, or legacy_master_M where a vintage has no A"),
    check("Gate A: name and coded county agree", sprintf("%.3f", agreement), "PASS",
          sprintf("floor %.2f", AGREEMENT_FLOOR)),
    check("Gate B: island hospital-years unplaced", 0L, "PASS", "tolerance 0"),
    check("off-island records carrying a PR county name", 
          sum(audit$n_offisland_records_with_pr_county_name), "INFO",
          "excluded by the provider-number restriction"),
    check("FIPS state field repaired from provider number",
          sum(audit$n_fipstate_not_72_repaired), "INFO", "island records whose field is not 72"),
    check("duplicate provider-years resolved", nrow(duplicates), "INFO",
          "kept the record active at year end, then the one reporting beds"),
    check("providers placed in more than one county", moved,
          if (moved == 0L) "PASS" else "WARN", "a hospital does not move"),
    check("records with certified beds above total beds", beds_inverted,
          if (beds_inverted == 0L) "PASS" else "WARN", "reported as filed, not edited"),
    check("stock-flow residual, island", if (length(bad_years)) paste(bad_years, collapse = ", ") else 0L,
          if (length(bad_years)) "WARN" else "PASS",
          "years where hospitals appear or disappear without a date"),
    check("county-year panel", nrow(panel), "PASS",
          sprintf("78 counties x %d years, unique keys, no missing counts", uniqueN(panel$year))))
}

# ╔═══════════════════════════════════════════════════════════════════════════╗
# ║  MAIN ENTRY POINT  (called in PART D and by the tests in PART C)          ║
# ╚═══════════════════════════════════════════════════════════════════════════╝
build_hospital_county_panel <- function(raw_dir, years, county_table_csv) {
  counties <- load_county_table(county_table_csv)
  ok("county reference: 78 counties, SSA and FIPS codes unique")
  files <- locate_pos_files(raw_dir, years)
  pieces <- lapply(seq_along(years), function(i) read_pos_year(files[i], years[i], counties))
  audit <- rbindlist(lapply(pieces, `[[`, "audit"))
  hosp  <- rbindlist(lapply(pieces, `[[`, "records"))
  for (i in seq_len(nrow(audit))) {
    ok(sprintf("POS %d: %3d island hospital records (rule %s, %d dropped by status)",
               audit$year[i], audit$n_island_hospital_records[i],
               audit$record_status_rule[i], audit$n_status_dropped[i]))
  }
  info(sum(audit$n_offisland_records_with_pr_county_name), " off-island hospital records ",
       "carry a Puerto Rico county name and were kept out by the provider-number restriction")

  agreement <- check_name_coded_agreement(hosp)
  hosp <- place_by_provider_history(place_by_learned_zip(hosp))
  check_all_placed(hosp)
  deduplicated <- deduplicate_provider_years(hosp)
  hosp <- deduplicated$hosp
  info(nrow(deduplicated$duplicates), " duplicate provider-year(s) resolved")
  stopifnot(!anyDuplicated(hosp[, .(provider_number, year)]))

  placement <- dcast(hosp[, .N, by = .(year, placement_tier)], year ~ placement_tier,
                     value.var = "N", fill = 0L)
  panel <- build_county_year(hosp, counties, years)
  stock_flow <- stock_flow_check(hosp)
  validation <- build_validation_report(audit, hosp, deduplicated$duplicates, agreement,
                                        stock_flow, panel)
  for (i in which(validation$status == "WARN")) {
    warn(validation$check[i], ": ", validation$result[i], " (", validation$detail[i], ")")
  }
  ok("county-year panel: ", nrow(panel), " rows; ", panel[year == max(year), sum(has_hospital)],
     " of 78 counties hold a certified hospital in ", max(years))

  setcolorder(hosp, c("provider_number", "year", "fips", "placement_tier"))
  list(hospital_year = hosp[order(provider_number, year)], county_year = panel,
       read_audit = audit, placement = placement, stock_flow = stock_flow,
       duplicates = deduplicated$duplicates, validation = validation)
}

# ──────────────────────────────────────────────────────────────────────────────
# 8. FORMAT + WRITE
# ──────────────────────────────────────────────────────────────────────────────
DATA_DICTIONARY <- data.table(
  table = c(rep("county_year", 11L), rep("hospital_year", 8L)),
  column = c("fips", "county_name", "year", "n_hospital_records", "n_hospitals",
             "n_entries", "n_exits", "beds_total", "beds_certified", "has_hospital",
             "data_source",
             "provider_number", "placement_tier", "fips_name", "fips_coded",
             "active_year_end", "is_entry", "is_exit", "record_status_rule"),
  description = c(
    "County FIPS code (72xxx)", "County name, upper case, no accents", "Calendar year of the POS file",
    "Hospital records placed in the county, active or not (terminated hospitals stay on file)",
    "Hospitals active on 31 December: certified by then and not terminated by then",
    "Hospitals whose participation date falls in the year",
    "Hospitals whose termination date falls in the year",
    "Total beds of active hospitals; NA if any active hospital does not report beds",
    "Medicare-certified beds of active hospitals; NA under the same rule",
    "TRUE if n_hospitals > 0", "Synthetic extract or the CMS POS files",
    "CMS provider number (CCN); the first two digits are the SSA state, 40 for Puerto Rico",
    "Which tier placed the record: city_name, city_name_contained, coded_fips, ssa_county, zip_learned, provider_history",
    "County from the city name alone (NA if the name did not resolve)",
    "County from the coded FIPS or SSA field alone (NA if absent)",
    "Active on 31 December of the file year", "Participation date in the file year",
    "Termination date in the file year", "Record-status rule applied to the file year"))

plot_island_totals <- function(panel, data_source) {
  island <- panel[, .(`Hospitals active at year end` = sum(n_hospitals),
                      `Counties with a certified hospital` = sum(has_hospital)), by = year]
  long <- melt(island, id.vars = "year", variable.name = "series", value.name = "value")
  ggplot2::ggplot(long, ggplot2::aes(year, value)) +
    ggplot2::geom_line(color = "#08519c", linewidth = 0.6) +
    ggplot2::geom_point(color = "#08519c", size = 2, shape = 16) +
    ggplot2::facet_wrap(~series, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(1991L, 2005L, 2L)) +
    ggplot2::scale_y_continuous(breaks = function(limits) {   # counts take whole numbers
      step <- max(1, round(diff(limits) / 5))
      seq(ceiling(limits[1L]), floor(limits[2L]), by = step)
    }) +
    ggplot2::labs(x = NULL, y = NULL, caption = paste0("Source: ", data_source, ".")) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold"))
}

write_hospital_panel_outputs <- function(result, out_dir, data_source) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  stamp <- function(d) d[, data_source := data_source][]
  outputs <- list(
    pr_county_year_hospitals.csv = stamp(copy(result$county_year)),
    pr_hospital_year_records.csv = result$hospital_year,
    validation_report.csv        = result$validation,
    placement_by_tier_and_year.csv = result$placement,
    stock_flow_island.csv        = result$stock_flow,
    read_audit_by_year.csv       = result$read_audit,
    data_dictionary.csv          = DATA_DICTIONARY)
  for (name in names(outputs)) {
    fwrite(outputs[[name]], file.path(out_dir, name), dateTimeAs = "ISO")
    ok("wrote ", name, " (", nrow(outputs[[name]]), " rows)")
  }
  ggplot2::ggsave(file.path(out_dir, "figure_island_hospitals.png"),
                  plot_island_totals(result$county_year, data_source),
                  width = 8, height = 3.2, dpi = 200, bg = "white")
  ok("wrote figure_island_hospitals.png")
  invisible(out_dir)
}

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART B -- THE SYNTHETIC POS EXTRACT AND ITS KNOWN ANSWER                ║
# ╚══════════════════════════════════════════════════════════════════════════╝

make_synthetic_pos_files <- function(raw_dir, years = 1991L:2005L, seed = 1729L) {
  set.seed(seed)   # fixes the invented participation dates
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

  # ── 1. The hospital roster (the truth) ─────────────────────────────────────
  roster <- fread(colClasses = "character", text = "
provider_number,fips,city,zip,beds_total,coded_county,note
400001,72127,SAN JUAN,00909,420,127,
400002,72127,RIO PIEDRAS,00921,310,127,barrio
400003,72127,HATO REY,00918,260,127,barrio
400004,72127,SANTURCE,00909,380,127,barrio
400005,72127,San Juan,00917,150,127,mixed case
400006,72127,PUERTO NUEVO,00920,180,127,barrio
400007,72127,CONDADO,00907,120,127,barrio
400008,72127,OLD SAN JUAN,00901,90,127,barrio
400009,72021,BAYAMON,00959,350,021,
400010,72021,Bayam\u00f3n,00961,210,021,accent
400011,72021,LOMAS VERDES,00956,140,021,urbanizacion
400012,72061,URB. CAPARRA HEIGHTS,00968,160,127,name beats coded field (1996 on)
400013,72031,CAROLINA,00985,300,031,
400014,72031,ISLA VERDE,00979,110,087,name beats coded field; enters 2001
400015,72137,LEVITTOWN,00949,130,137,enters 1997
400016,72025,CAGUAS,00725,330,025,
400017,72025,Caguas,00725,180,025,duplicated in 1998
400018,72025,CENTRO MEDICO DE CAGUAS,00725,240,025,county name inside a longer string
400019,72113,PONCE,00728,360,113,
400020,72113,BO. COTO LAUREL,00780,150,113,barrio
400021,72113,SECTOR EL TUQUE,00728,100,,places only through its ZIP
400022,72097,MAYAGUEZ,00680,290,097,
400023,72097,Mayag\u00fcez,00681,200,097,certified beds above total in 2004
400024,72097,MAYAQUEZ,00682,120,097,typo
400025,72013,ARECIBO,00612,250,013,
400026,72013,ARECIBO,00612,150,013,unplaceable in 1999 except through its history
400027,72069,HUMACAO,00791,200,069,
400028,72053,FAJARDO,00738,150,053,
400029,72005,RAMEY,00603,140,005,former base
400030,72037,CEIBA,00735,60,037,
400031,72091,MANATI,00674,190,091,
400032,72035,CAYEY,00736,120,035,
400033,72153,YAUCO,00698,110,153,
400034,72057,GUAYAMA PR,00784,130,057,trailing PR
400035,72075,PONCE / JUANA DIAZ,00795,70,075,two county names: coded field decides
400036,72081,LARES,00669,60,081,closes 30 June 1996
400037,72095,MAUNABO,00707,50,095,withdraws 15 December 2003
400038,72123,SALINAS,00751,80,123,
400039,72141,UTUADO,00641,90,141,
400040,72119,R\u00edo Grande,00745,70,119,accent
400041,72125,SAN GERMAN,00683,120,125,1993-1994 place only through the SSA code
400042,72051,DORADO,00646,80,051,
400043,72145,VEGA BAJA,00693,140,145,city only in the fallback column
")
  roster[, beds_total := as.numeric(beds_total)]
  roster[, beds_certified := beds_total - round(0.05 * beds_total)]
  roster[, participation := as.Date("1966-07-01") +
           sample.int(as.integer(as.Date("1988-12-31") - as.Date("1966-07-01")), .N)]
  roster[, termination := as.Date(NA)]
  roster[provider_number == "400015", participation := as.Date("1997-03-15")]
  roster[provider_number == "400014", participation := as.Date("2001-07-01")]
  roster[provider_number == "400036", termination := as.Date("1996-06-30")]
  roster[provider_number == "400037", termination := as.Date("2003-12-15")]

  # ── 2. One record per hospital and year in which it is on file ─────────────
  records <- roster[, .(year = years[years >= year(participation)]), by = provider_number]
  records <- merge(records, roster, by = "provider_number")
  records[, `:=`(
    fipstate = "43", fipcnty = coded_county, prov2695 = NA_character_,
    prov3225 = city, prov0115 = NA_character_, zip_cd = zip, prov0075 = "01",
    termination_shown = fifelse(!is.na(termination) & year >= year(termination),
                                termination, as.Date(NA)))]
  records[provider_number == "400012" & year < 1996L, fipcnty := NA_character_]
  records[provider_number == "400026" & year == 1999L,
          `:=`(prov3225 = "ARECIVO", zip_cd = NA_character_, fipcnty = NA_character_)]
  records[provider_number == "400041" & year %in% 1993:1994,
          `:=`(prov3225 = NA_character_, fipcnty = NA_character_, prov2695 = "630")]
  records[provider_number == "400043", `:=`(prov3225 = NA_character_, prov0115 = "VEGA BAJA")]
  records[provider_number == "400023" & year == 2004L, beds_certified := beds_total + 10]

  # A duplicate record in 1998 with no city and no beds; the build keeps the full one.
  duplicate <- records[provider_number == "400017" & year == 1998L]
  duplicate[, `:=`(prov3225 = NA_character_, fipcnty = NA_character_,
                   beds_total = NA_real_, beds_certified = NA_real_)]
  # Records the build must drop: a skilled nursing facility (category 02) and two
  # hospitals in U.S. states whose city fields name Puerto Rico counties.
  extra <- data.table(
    provider_number = c("405001", "050555", "100777"),
    prov0075 = c("02", "01", "01"), prov3225 = c("BAYAMON", "SALINAS", "PONCE DE LEON"),
    fipstate = c("43", "06", "12"), fipcnty = c("021", "053", "059"),
    prov2695 = c(NA, "270", "290"), zip_cd = c("00959", "93901", "32455"),
    beds_total = c(120, 230, 25), participation = as.Date("1970-01-01"))
  extra <- extra[, .(year = years), by = names(extra)]
  extra[, beds_certified := beds_total]
  files <- rbindlist(list(records, duplicate, extra), fill = TRUE)

  # ── 3. Write one file per year in that vintage's conventions ───────────────
  for (y in years) {
    f <- files[year == y]
    date_format <- if (y <= 1995L) "%y%m%d" else "%Y%m%d"
    out <- data.frame(
      prov1680 = f$provider_number,
      prov1720 = if (y == 1991L) "M" else "A",
      prov1565 = format(f$participation, date_format),
      prov4500 = ifelse(is.na(f$termination_shown), "",
                        format(f$termination_shown, date_format)),
      prov0740 = f$beds_total, prov0755 = f$beds_certified,
      prov3225 = f$prov3225, prov0115 = f$prov0115, prov2695 = f$prov2695,
      fipstate = f$fipstate, fipcnty = f$fipcnty, zip_cd = f$zip_cd,
      prov0075 = f$prov0075, stringsAsFactors = FALSE)
    if (y >= 1992L) {                     # a stale copy that is not an accepted record
      stale <- out[out$prov1680 == "400001", ]
      stale$prov1720 <- "R"
      stale$prov0740 <- 999
      out <- rbind(out, stale)
    }
    if (y <= 1995L) {
      out$prov0075 <- haven::labelled(as.numeric(out$prov0075),
                                      labels = c(Hospital = 1, `Skilled nursing facility` = 2))
    }
    haven::write_dta(out, file.path(raw_dir, sprintf("pos%d.dta", y)))
  }

  # ── 4. The known answer, from the roster alone ─────────────────────────────
  active <- records[, .(fips, year, beds_total, beds_certified,
                        is_active = participation <= as.Date(sprintf("%d-12-31", year)) &
                          (is.na(termination) | termination > as.Date(sprintf("%d-12-31", year))),
                        is_entry = year(participation) == year,
                        is_exit = !is.na(termination) & year(termination) == year)]
  truth <- active[, .(n_hospital_records = .N, n_hospitals = sum(is_active),
                      n_entries = sum(is_entry), n_exits = sum(is_exit),
                      beds_total = sum(beds_total[is_active]),
                      beds_certified = sum(beds_certified[is_active])), by = .(fips, year)]
  fwrite(truth, file.path(raw_dir, "synthetic_truth_county_year.csv"))

  planted <- data.table(
    case = c("zip_learned", "provider_history", "ssa_county", "coded_fips",
             "city_fallback_column", "city_name_contained", "name_beats_coded_field",
             "name_beats_coded_field", "duplicate_record", "off_island_excluded",
             "off_island_excluded", "closure", "entry"),
    provider_number = c("400021", "400026", "400041", "400035", "400043", "400018",
                        "400012", "400014", "400017", "050555", "100777", "400036", "400015"),
    year = c(NA, 1999L, 1993L, NA, NA, NA, 2000L, 2002L, 1998L, NA, NA, 1996L, 1997L),
    expected_fips = c("72113", "72013", "72125", "72075", "72145", "72025", "72061",
                      "72031", "72025", NA, NA, "72081", "72137"))
  fwrite(planted, file.path(raw_dir, "synthetic_planted_cases.csv"))
  invisible(list(truth = truth, planted = planted))
}

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART C -- KNOWN-ANSWER AND FAILURE TESTS                                ║
# ╚══════════════════════════════════════════════════════════════════════════╝

run_hospital_panel_tests <- function(result, raw_dir, years, county_table_csv) {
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
      suppressMessages(build_hospital_county_panel(test_dir, years, county_table_csv)),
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

# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  PART D -- RUN                                                           ║
# ╚══════════════════════════════════════════════════════════════════════════╝

message("\n", strrep("=", 74))
message("  CODE SAMPLE 1 -- Medicare-certified hospitals in Puerto Rico, by county and year")
message(strrep("=", 74))
POS_YEARS     <- 1991L:2005L
OUT_DIR       <- file.path(getwd(), "sample1_output")
USE_SYNTHETIC <- !nzchar(Sys.getenv("POS_RAW_DIR"))
RAW_DIR       <- if (USE_SYNTHETIC) file.path(OUT_DIR, "synthetic_pos_files") else Sys.getenv("POS_RAW_DIR")
DATA_SOURCE   <- if (USE_SYNTHETIC) "synthetic extract written by make_synthetic_pos_files()" else
  "CMS Provider of Services files, NBER extracts"
dir.create(OUT_DIR, showWarnings = FALSE)
LOG_FILE <- file.path(OUT_DIR, "run_log.txt")
writeLines(c(paste0("DiazVargas_code_sample1_CMS_hospital_panel.R, ", format(Sys.time(), "%Y-%m-%d %H:%M")),
             paste0("data: ", DATA_SOURCE)), LOG_FILE)

if (USE_SYNTHETIC) {
  make_synthetic_pos_files(RAW_DIR, POS_YEARS)
  info("wrote the synthetic extract to sample1_output/synthetic_pos_files/")
}
result <- build_hospital_county_panel(RAW_DIR, POS_YEARS, PR_COUNTY_TABLE)
write_hospital_panel_outputs(result, OUT_DIR, DATA_SOURCE)

if (USE_SYNTHETIC) {               # the known answer exists only for the synthetic extract
  message("\n--- tests ---")
  tests <- run_hospital_panel_tests(result, RAW_DIR, POS_YEARS, PR_COUNTY_TABLE)
  fwrite(tests, file.path(OUT_DIR, "test_results.csv"))
  if (any(tests$status == "FAIL")) {
    stop(sum(tests$status == "FAIL"), " test(s) failed; see sample1_output/test_results.csv.", call. = FALSE)
  }
  ok("all ", nrow(tests), " tests pass; results are in sample1_output/")
}
writeLines(utils::capture.output(utils::sessionInfo()), file.path(OUT_DIR, "session_info.txt"))
