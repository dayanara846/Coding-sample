# ==============================================================================
# build_hospital_county_panel.R -- Medicare-certified hospitals in Puerto Rico by
# county and year, from the CMS Provider of Services (POS) files
# ==============================================================================
# WHAT IT BUILDS
#   hospital_year  one row per Puerto Rico hospital and year (POS category 01,
#                  accepted records), each placed in exactly one county
#   county_year    78 counties x every year read: hospitals active at year end,
#                  entries, exits and beds. A county with no hospital is a
#                  certified zero, never a missing value.
#
# WHY PLACEMENT IS THE HARD PART
#   On island records the POS geography fails in three ways, each found in the
#   1991-2005 files: the FIPS state field reads 43 (neither Puerto Rico's FIPS
#   code, 72, nor its SSA code, 40), the SSA county field is blank, and the city
#   field carries barrios and urbanizaciones (Rio Piedras, Caparra Heights, Coto
#   Laurel) instead of county names. A hospital placed in the wrong county moves
#   the outcome of a treated unit and no later check can see it, so placement is
#   a fixed cascade, most reliable source first, with two gates:
#     1. the city name, normalized, with a table of barrio-to-county variants
#     2. the coded FIPS county, with its state part repaired from the provider number
#     3. the SSA county code, through the 78-county SSA-to-FIPS table
#     4. a ZIP code learned from records already placed (one county per ZIP)
#     5. the provider's own placed years (a hospital does not move)
#   Gate A  where the name and a coded tier both resolve they must agree on at
#           least 95 percent of records; otherwise one of them is misplacing.
#   Gate B  every island hospital-year must place. A county's zero is only a
#           zero if no hospital record is left unplaced in that year.
#
# INPUT    raw_dir: pos{YEAR}.dta, pos{YEAR}.dta.zip or pos{YEAR}.csv in the NBER
#          layout (prov#### column names); data/reference/pr_county_ssa_fips.csv
# OUTPUT   returned as a list; run_sample1.R writes it to output/
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

library(data.table)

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
LOG_FILE <- NULL   # run_sample1.R points this at output/run_log.txt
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
load_county_table <- function(path) {
  if (!file.exists(path)) stop("County reference table not found: ", path, call. = FALSE)
  counties <- fread(path, colClasses = "character")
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
# ║  MAIN ENTRY POINT  (called by run_sample1.R and tests/test_hospital_panel.R) ║
# ╚═══════════════════════════════════════════════════════════════════════════╝
build_hospital_county_panel <- function(raw_dir, years, county_table_path) {
  counties <- load_county_table(county_table_path)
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
    ok("wrote output/", name, " (", nrow(outputs[[name]]), " rows)")
  }
  ggplot2::ggsave(file.path(out_dir, "figure_island_hospitals.png"),
                  plot_island_totals(result$county_year, data_source),
                  width = 8, height = 3.2, dpi = 200, bg = "white")
  ok("wrote output/figure_island_hospitals.png")
  invisible(out_dir)
}
