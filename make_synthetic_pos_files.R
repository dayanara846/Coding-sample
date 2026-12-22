# ==============================================================================
# make_synthetic_pos_files.R -- a small synthetic POS extract to run and test the build
# ==============================================================================
# The CMS Provider of Services files are public but large (about 100,000 records a
# year nationally), so this writes one small file per year in the same layout
# (NBER's prov#### names) with the problems the real 1991-2005 files have:
#   - the 1991 file carries record status M (legacy master) and no A
#   - early vintages store the category as a labelled Stata integer
#   - island records read 43 in the FIPS state field and leave the SSA county blank
#   - city fields carry barrios, urbanizaciones, accents, typos and a trailing "PR"
#   - dates arrive as YYMMDD or YYYYMMDD
#   - a provider can appear twice in one annual file
#   - off-island hospitals carry Puerto Rico county names (Salinas, California)
#   - terminated hospitals stay in later files with their termination date
#
# It also writes the TRUE county-year counts, computed from the roster rather than
# from the files, so tests/test_hospital_panel.R checks the build against a known
# answer, and a list of the planted cases each placement tier must resolve.
# All provider numbers, beds and dates are invented.
#
# AUTHOR: Dayanara Diaz Vargas, with Claude (Anthropic) as coding assistant (see README)
# ==============================================================================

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
