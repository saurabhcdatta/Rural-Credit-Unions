###############################################################################
# RQ11_12_Support_Files.R  --  the files we send to the colleague doing RQ11 and RQ12 (HMDA)
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY
#   The colleague works in the agency HMDA file. To answer RQ11 (mortgage access) and RQ12
#   (appraisals) the same way as the rest of the study, they need six small files from our side:
#     1. usda_2024_rural_counties_all.csv   the rural flag for every county (2024 codes, all years)
#     2. cu_lei_list.csv                    every credit union 2020-2026Q1 with its LEI and rural flags
#        cu_rural_by_year.csv               the same, one row per credit union and year (rural that year?)
#     3. cu_office_county_year.csv          credit union offices by county and year
#        cu_lender_counties.csv             which credit union (by LEI) had an office in which county, by year
#     4. focus_counties.csv                 far-and-dense counties and the four focus regions
#     5. county_population_housing_income.csv   population, owner-occupied homes, income, veterans
#     6. hmda_cu_reporter_counts.csv        credit unions filing HMDA each year, and a first look at coverage
#     7. hmda_lender_types.csv              every HMDA filer by year: credit union / bank / thrift / non-bank
#   Every file is built from PUBLIC data (Call Report, branch file, Census, USDA, and the Philadelphia
#   Fed's HMDA Lender File), so nothing here is confidential. No HMDA loan records are touched.
#   The LEI-to-credit-union link comes from the Lender File's NCUA charter number, so no crosswalk is
#   needed; the OCE HMDA crosswalk can be named in LEI_XWALK_FILE as a check and to fill gaps.
#
# HOW TO USE
#   Fresh R session. Run block 0.1 of rerun_rq1_6_V4.R first (M0_setup.R, 2_rural_counties.R,
#   3_callreport.R), so PANEL_FILE, CACHE_DIR, OUT_DIR, dl(), county, sites and cr exist.
#   Then run this file ONE BLOCK AT A TIME and look at every ## LOOK line.
#   Two files must be saved by hand once in data/raw (the script tells you exactly which):
#     - hmda-2018-present.xlsx, the Philadelphia Fed HMDA Lender File (block S.3)
#     - arc_counties.xlsx, the Appalachian Regional Commission county list (block S.8)
#   Everything is written to  output/rq11_12_support/
#
# BLOCKS
#   S.0  set-up and checks
#   S.1  file 1: rural county list (with the HMDA geography fixes for Alaska and Connecticut)
#   S.2  the credit union universe each year, and which are rural
#   S.3  the HMDA Lender File (Philadelphia Fed), saved by hand
#   S.4  check that the Lender File's NCUA number is our charter number
#   S.5  files 2 and 7: LEI for each credit union; every HMDA filer's lender type
#   S.6  file 3: offices by county and year; credit unions by county and year
#   S.7  file 5: county population, housing, income, veterans
#   S.8  file 4: focus counties
#   S.9  file 6: credit unions reporting HMDA, and a first look at rural coverage
#   S.10 README and a list of what was written
###############################################################################

## ---- S.0  set-up and checks --------------------------------------------------------------------
suppressPackageStartupMessages(library(data.table))
CODE <- "C:/Users/SDatta/OneDrive - NCUA/Rural_CUs/code"
if (!exists("PANEL_FILE") || !exists("dl")) source(file.path(CODE, "M0_setup.R"))
stopifnot("run block 0.1 of rerun_rq1_6_V4.R first (county, sites, cr)" = all(sapply(c("county", "sites", "cr"), exists)))
stopifnot("county needs fips, uic24, rural24" = all(c("fips", "uic24", "rural24") %in% names(county)))
stopifnot("sites needs cu_number, qidx, fips" = all(c("cu_number", "qidx", "fips") %in% names(sites)))

SUP   <- file.path(OUT_DIR, "rq11_12_support"); dir.create(SUP, recursive = TRUE, showWarnings = FALSE)
YEARS <- 2020:2025                                   # HMDA years
Q_LAST <- 2026L * 4L + 1L                            # 2026Q1, the study's latest quarter
TERR  <- c("60", "66", "69", "72", "78")

## OPTIONAL CHECK: the OCE HMDA crosswalk the fair-lending screen uses (join_number/cu_number + LEI).
## If the file is there, S.5 uses it to check the Lender File's links and to fill any gaps.
## Set to NULL to skip. It is internal, so it stays on the network like everything else here.
LEI_XWALK_FILE <- "//hqwinfs1/economist/Projects/HMDA/Agency Data/HMDA XWALK/hmda_xwalk_2002-2025.dta"

## a small helper: write a CSV and say how many rows went out
put <- function(x, f) { fwrite(x, file.path(SUP, f)); cat(sprintf("  wrote %-40s %8s rows\n", f, format(nrow(x), big.mark = ","))) }
cat("Writing to:", SUP, "\n")                                                                   ## LOOK

## ---- S.1  FILE 1: rural county list ----------------------------------------------------------
## The study's rural flag: 2024 Urban Influence Codes 3, 6, 7, 8, 9 (12 CFR 1026.35). One list, all years.
## Two HMDA geography fixes, so every HMDA county code finds a match:
##   Alaska: HMDA 2020-2021 uses Valdez-Cordova (02261); from 2022 it is split into 02063 and 02066.
##   Connecticut: HMDA 2020-2021 uses the old counties (09001-09015); from 2022 the planning regions.
##   Connecticut has no rural counties under either system, so the old counties go in as non-rural.
keep <- intersect(c("fips", "state", "county_name", "uic24", "rural24"), names(county))
rc <- copy(county[, ..keep])
setnames(rc, c("fips", "uic24", "rural24"), c("county_fips", "uic2024", "rural"))
rc[, `:=`(rural = as.integer(rural), hmda_years = "2020-2025", note = "")]
n_rural_states <- rc[rural == 1L & !substr(county_fips, 1, 2) %in% TERR & substr(county_fips, 1, 2) <= "56", .N]
cat("Rural counties in the states and DC:", n_rural_states, "(must be 1556)\n")                ## LOOK
stopifnot(n_rural_states == 1556L)

if (!"02261" %in% rc$county_fips) {
  rc <- rbind(rc, data.table(county_fips = "02261", rural = rc[county_fips %in% c("02063", "02066"), max(rural)],
                             hmda_years = "2020-2021", note = "Valdez-Cordova; split into 02063/02066 from 2022"), fill = TRUE)
  rc[county_fips %in% c("02063", "02066"), hmda_years := "2022-2025"]
}
ct_old <- sprintf("090%02d", seq(1, 15, 2))
rc <- rbind(rc, data.table(county_fips = setdiff(ct_old, rc$county_fips), rural = 0L, hmda_years = "2020-2021",
                           note = "Connecticut old county; Connecticut has no rural counties"), fill = TRUE)
rc[substr(county_fips, 1, 2) == "09" & note == "", `:=`(hmda_years = "2022-2025", note = "Connecticut planning region")]
setorder(rc, county_fips)
rc[, .N, by = .(rural, hmda_years)][order(rural, hmda_years)]                                  ## LOOK
put(rc, "usda_2024_rural_counties_all.csv")
RURAL_F <- rc[rural == 1L, county_fips]

## ---- S.2  the credit union universe each year, and which are rural ---------------------------
## Same rules as the rest of the study: charter types 1 and 2, no asset floor (so the 2026Q1 count
## is 474, of which 463 have at least $1m). HQ county comes from the Call Report; county_code 0
## (2020Q2-2021Q1) is filled from the same credit union's neighbouring quarters, as in 3_callreport.R.
hdr  <- names(haven::read_dta(PANEL_FILE, n_max = 0))
cols <- intersect(c("cu_number", "join_number", "cu_name", "year", "quarter", "cu_type", "assets_tot", "state_code", "county_code"), hdr)
pn <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(cols))))
pn[, `:=`(qidx = as.integer(year) * 4L + as.integer(quarter), cu_type = suppressWarnings(as.integer(as.character(cu_type))))]
pn <- pn[qidx >= 2019L * 4L + 1L & qidx <= Q_LAST & cu_type %in% c(1L, 2L) & !is.na(assets_tot)]
setorder(pn, cu_number, qidx)
pn[, county_code := as.numeric(county_code)][county_code == 0, county_code := NA]
pn[, state_code  := as.numeric(state_code)][state_code == 0, state_code := NA]
pn[, county_code := nafill(nafill(county_code, "locf"), "nocb"), by = cu_number]
pn[, state_code  := nafill(nafill(state_code,  "locf"), "nocb"), by = cu_number]
pn[, hq_fips := sprintf("%02d%03d", as.integer(state_code), as.integer(county_code))]
if (exists("FIPS_FIX")) pn[FIPS_FIX, on = .(hq_fips = old), hq_fips := i.new]
pn[, rural_hq := as.integer(hq_fips %in% county[rural24 == 1L, fips])]   # exactly as rerun_rq1_6_V4.R counts the 474

## keep Q4 of each HMDA year (the year-end picture) plus 2026Q1
cu_yr <- pn[qidx %in% c(YEARS * 4L + 4L, Q_LAST)]
cu_yr[, year := fifelse(qidx == Q_LAST, 2026L, as.integer(year))]
cu_yr[, .(credit_unions = uniqueN(cu_number), rural = uniqueN(cu_number[rural_hq == 1L]),
          rural_1m_plus = uniqueN(cu_number[rural_hq == 1L & assets_tot >= 1e6])), by = year]   ## LOOK -- 2026: rural 474, 1m+ 463
stopifnot(cu_yr[year == 2026L & rural_hq == 1L, uniqueN(cu_number)] == 474L)

## ---- S.3  the HMDA Lender File (Philadelphia Fed, "Avery file"), saved by hand once ------------
## The CFPB stopped producing the HMDA Reporter Panel; the Lender File replaces it and is better
## for us. One row per HMDA filer per year (2018-2025), with the LEI, the regulator (CODE), the
## institution type (TYPE: 10-14 banks, 20-23 thrifts, 30-33 credit unions, 40-41 independent
## mortgage companies) and, for credit unions, the NCUA charter number (NCUA). So the LEI-to-credit-
## union link comes straight from the file: no crosswalk needed.
## Save it from https://www.philadelphiafed.org/surveys-and-data/consumer-finance-data/home-mortgage-disclosure-act-lender-file
## ("2018-2025 HMDA Lender File", hmda-2018-present.xlsx) into data/raw, under that name.
AVERY_FILE <- file.path(CACHE_DIR, "hmda-2018-present.xlsx")
stopifnot("save hmda-2018-present.xlsx in data/raw first (see the comment above)" = file.exists(AVERY_FILE))
readxl::excel_sheets(AVERY_FILE)                                                              ## LOOK -- one data sheet expected
av <- as.data.table(readxl::read_excel(AVERY_FILE, sheet = 1, guess_max = 50000))
setnames(av, tolower(names(av)))
need <- c("year", "lei", "code", "type", "ncua", "assets")
stopifnot("Lender File is missing a column we need -- check the sheet" = all(need %in% names(av)))
av <- av[, .(year = as.integer(year), lei = toupper(trimws(lei)), agency_code = as.integer(code),
             type = as.integer(type), ncua = suppressWarnings(as.integer(ncua)),
             assets_k = as.numeric(assets), lender_name = if ("namet" %in% names(av)) namet else NA_character_,
             lar_records = if ("lar" %in% names(av)) as.numeric(lar) else NA_real_)]
av <- av[year %in% YEARS & nzchar(lei)]
av[, lender_type := fcase(type %between% c(30L, 33L), "Credit union",
                          type %between% c(10L, 14L), "Bank",
                          type %between% c(20L, 23L), "Thrift",
                          type %between% c(40L, 41L), "Non-bank (independent mortgage company)",
                          agency_code == 5L,          "Credit union",
                          default = "Unknown")]
av[, .(filers = .N, credit_unions = sum(lender_type == "Credit union"), ncua_filed = sum(agency_code == 5L),
       cu_with_ncua_id = sum(lender_type == "Credit union" & ncua > 0, na.rm = TRUE)), by = year][order(year)]   ## LOOK -- every year 2020-2025 present
stopifnot(av[, uniqueN(year)] == length(YEARS))

## ---- S.4  check that the Lender File's NCUA number is our charter number --------------------------
## The NCUA field should be the credit union's charter number (cu_number in the Call Report).
## Check it: almost every NCUA number in the Lender File should be a credit union in our panel.
## If join_number matches better, the script uses join_number instead and says so.
ids <- av[ncua > 0, unique(ncua)]
rate_cu   <- mean(ids %in% pn$cu_number)
rate_join <- if ("join_number" %in% names(pn)) mean(ids %in% as.integer(pn$join_number)) else NA
cat(sprintf("NCUA numbers found as cu_number: %.1f%% | as join_number: %s\n", 100 * rate_cu,
            if (is.na(rate_join)) "n/a" else sprintf("%.1f%%", 100 * rate_join)))               ## LOOK -- expect 95%+ on one of them
KEY <- if (!is.na(rate_join) && rate_join > rate_cu) "join_number" else "cu_number"
cat("Linking on:", KEY, "\n")                                                                  ## LOOK
if (KEY == "join_number") {
  jmap <- unique(pn[, .(ncua = as.integer(join_number), cu_number)])
} else {
  jmap <- unique(pn[, .(ncua = as.integer(cu_number), cu_number)])
}

## ---- S.5  FILE 2: LEI for each credit union ---------------------------------------------------
## Route 1: the Lender File (NCUA number -> charter). Route 2 (optional): your own crosswalk, used only
## to fill credit unions the Lender File leaves without an LEI, and as a check on route 1.
m1 <- merge(unique(av[ncua > 0, .(lei, ncua, year)]), jmap, by = "ncua")[, .(cu_number, lei, year)]
m1 <- m1[order(cu_number, -year)][, .(lei = lei[1], n_leis = uniqueN(lei)), by = cu_number]   # latest LEI per credit union
cat("Credit unions with more than one LEI over 2020-2025 (latest kept):", m1[n_leis > 1L, .N], "\n")   ## LOOK -- a handful (re-registrations)
m1[, route := "1 HMDA Lender File"]

m2 <- data.table(cu_number = integer(), lei = character(), route = character())   # empty unless the crosswalk is found
cat("OCE crosswalk found:", !is.null(LEI_XWALK_FILE) && file.exists(LEI_XWALK_FILE), "\n")   ## LOOK -- FALSE = check skipped (path not reachable)
if (!is.null(LEI_XWALK_FILE) && file.exists(LEI_XWALK_FILE)) {
  xw <- as.data.table(haven::zap_labels(if (grepl("\\.dta$", LEI_XWALK_FILE)) haven::read_dta(LEI_XWALK_FILE) else fread(LEI_XWALK_FILE)))
  setnames(xw, tolower(names(xw)))
  idc <- intersect(c("cu_number", "join_number", "charter"), names(xw))[1]; lc <- intersect("lei", names(xw))[1]
  stopifnot("crosswalk needs cu_number or join_number, and lei" = !is.na(idc) && !is.na(lc))
  xw <- unique(xw[, .(id = as.integer(get(idc)), lei = toupper(trimws(as.character(get(lc)))))])[!is.na(id) & nzchar(lei)]
  if (idc == "join_number" && "join_number" %in% names(pn)) {
    xw <- merge(xw, unique(pn[, .(id = as.integer(join_number), cu_number)]), by = "id")
  } else xw[, cu_number := id]
  m2 <- unique(xw[, .(cu_number, lei)])
  ## check: where both routes give an LEI, do they agree?
  chk <- merge(m1[, .(cu_number, lei_avery = lei)], m2, by = "cu_number")
  cat(sprintf("Crosswalk check: %d credit unions in both | LEI agrees for %.1f%%\n",
              chk[, uniqueN(cu_number)], 100 * chk[, any(lei == lei_avery), by = cu_number][, mean(V1)]))   ## LOOK -- expect ~100%
  m2 <- m2[!cu_number %in% m1$cu_number][, .SD[1], by = cu_number][, route := "2 own crosswalk"]
}
xw_all <- rbind(m1[, .(cu_number, lei, route)], m2[, .(cu_number, lei, route)])
xw_all <- xw_all[order(lei, route)][, .SD[1], by = lei]                       # one credit union per LEI
xw_all[, .N, by = route]                                                                       ## LOOK
cat("Credit unions with an LEI:", nrow(xw_all), "\n")                                          ## LOOK -- roughly 1,700-2,000 (HMDA filers)

## credit unions in the Lender File that did not link to our panel: check by hand (should be few)
un5 <- av[lender_type == "Credit union" & !lei %in% xw_all$lei, .(lei, ncua, lender_name, agency_code, type, last_year = year)][order(lei, -last_year)][, .SD[1], by = lei]
cat("Lender File credit unions not linked to the panel:", nrow(un5), "\n")                    ## LOOK -- written to unlinked_cu_hmda_lenders.csv
put(un5, "unlinked_cu_hmda_lenders.csv")

## one row per credit union (latest picture) ...
last <- cu_yr[order(cu_number, -qidx)][, .SD[1], by = cu_number]
cu_lei <- merge(last[, .(cu_number, last_year = year, hq_fips, assets_latest = assets_tot)],
                cu_yr[, .(rural_hq_2026q1 = as.integer(any(rural_hq == 1L & year == 2026L)),
                          rural_hq_any_2020_2025 = as.integer(any(rural_hq == 1L & year <= 2025L))), by = cu_number], by = "cu_number")
if ("cu_name" %in% names(last)) cu_lei <- merge(cu_lei, last[, .(cu_number, cu_name)], by = "cu_number")
cu_lei <- merge(cu_lei, xw_all[, .(cu_number, lei, lei_source = route)], by = "cu_number", all.x = TRUE)
setcolorder(cu_lei, intersect(c("cu_number", "cu_name", "hq_fips", "lei", "lei_source", "rural_hq_2026q1",
                                "rural_hq_any_2020_2025", "assets_latest", "last_year"), names(cu_lei)))
cu_lei[, .(credit_unions = .N, with_lei = sum(!is.na(lei))), by = rural_hq_2026q1]           ## LOOK -- rural_hq_2026q1 = 1 must be 474 rows
stopifnot(cu_lei[rural_hq_2026q1 == 1L, .N] == 474L)
put(cu_lei, "cu_lei_list.csv")

## ... and one row per credit union and year (rural THAT year: use this for the coverage count by year)
cu_rural_by_year <- merge(cu_yr[year <= 2025L, .(cu_number, year, hq_fips, rural_hq, assets_tot)], xw_all[, .(cu_number, lei)], by = "cu_number", all.x = TRUE)
put(cu_rural_by_year, "cu_rural_by_year.csv")

## ... and every HMDA filer's type by year, so banks, thrifts, credit unions and non-banks separate cleanly
lt <- merge(av[, .(year, lei, lender_type, type, agency_code, ncua, assets_k, lender_name)],
            xw_all[, .(lei, cu_number)], by = "lei", all.x = TRUE)
lt[!is.na(cu_number), lender_type := "Credit union"]                          # catches CU-owned filers coded otherwise
lt[, .N, by = .(year, lender_type)][order(year, lender_type)] |> dcast(year ~ lender_type, value.var = "N")   ## LOOK
put(lt, "hmda_lender_types.csv")
## ---- S.6  FILE 3: offices by county and year; credit unions by county and year ----------------
## Offices = headquarters + branches (ATMs are not offices), at year end, credit unions in the universe only.
QQ  <- data.table(year = YEARS, qidx = YEARS * 4L + 4L)
off <- merge(sites[qidx %in% QQ$qidx & !is.na(fips), .(cu_number, qidx, fips)], QQ, by = "qidx")
off <- off[cu_yr[, .(cu_number, qidx)], on = .(cu_number, qidx), nomatch = 0L]
## Alaska: match HMDA's codes (02261 for 2020-2021; 02063 and 02066 from 2022). An office in the old
## county is counted in both new parts from 2022 -- a small approximation, noted in the README.
off[year <= 2021L & fips %in% c("02063", "02066"), fips := "02261"]
ak <- off[year >= 2022L & fips == "02261"]
off <- rbind(off[!(year >= 2022L & fips == "02261")], ak[, fips := "02063"], copy(ak)[, fips := "02066"])
office_cy <- off[, .(cu_offices = .N, cu_providers = uniqueN(cu_number)), by = .(county_fips = fips, year)]
grid <- CJ(county_fips = rc$county_fips, year = YEARS)
office_cy <- merge(grid, office_cy, by = c("county_fips", "year"), all.x = TRUE)
office_cy[is.na(cu_offices), `:=`(cu_offices = 0L, cu_providers = 0L)]
office_cy[, has_cu_office := as.integer(cu_offices > 0L)]
office_cy <- merge(office_cy, rc[, .(county_fips, rural)], by = "county_fips")
office_cy[rural == 1L, .(rural_counties = .N, with_office = sum(has_cu_office), offices = sum(cu_offices)), by = year]   ## LOOK -- about 790-800 with an office
put(office_cy[, .(county_fips, year, rural, cu_offices, cu_providers, has_cu_office)], "cu_office_county_year.csv")

cu_cty <- unique(off[, .(cu_number, county_fips = fips, year)])
cu_cty <- merge(cu_cty, xw_all[, .(cu_number, lei)], by = "cu_number", all.x = TRUE)
cat("Credit-union-county-year rows:", nrow(cu_cty), "| share with an LEI:", round(100 * mean(!is.na(cu_cty$lei)), 1), "%\n")   ## LOOK
put(cu_cty[, .(lei, cu_number, county_fips, year)], "cu_lender_counties.csv")

## ---- S.7  FILE 5: county population, housing, income, veterans ---------------------------------
## Population every year from Census population estimates (2025 if the file is there, else 2024 carried).
## Housing, income and veterans from ACS 2019-2023 five-year, the vintage the maps use (one file).
CENSUS <- "https://www2.census.gov/programs-surveys/popest/datasets/"
rd_pop <- function(f) {
  x <- fread(f, colClasses = "character", encoding = "Latin-1", showProgress = FALSE)[as.integer(SUMLEV) == 50L]
  x[, fips := sprintf("%02d%03d", as.integer(STATE), as.integer(COUNTY))]
  pc <- grep("^POPESTIMATE[0-9]{4}$", names(x), value = TRUE)
  m <- melt(x[, c("fips", pc), with = FALSE], id.vars = "fips", variable.factor = FALSE)
  m[, .(fips, year = as.integer(sub("POPESTIMATE", "", variable)), pop = as.numeric(value))]
}
f24 <- dl(paste0(CENSUS, "2020-2024/counties/totals/co-est2024-alldata.csv"), file.path(CACHE_DIR, "co-est2024-alldata.csv"))
popy <- rd_pop(f24)
f25 <- file.path(CACHE_DIR, "co-est2025-alldata.csv")
f25 <- tryCatch(dl(paste0(CENSUS, "2020-2025/counties/totals/co-est2025-alldata.csv"), f25), error = function(e) NA)
if (!is.na(f25)) popy <- rbind(popy[year <= 2024L], rd_pop(f25)[year == 2025L])
popy <- popy[year %in% YEARS]
cat("Population years found:", paste(sort(unique(popy$year)), collapse = ", "), "\n")       ## LOOK -- 2025 is carried from 2024 if missing
pop_cy <- CJ(county_fips = rc$county_fips, year = YEARS)
pop_cy[, pop_year_used := pmin(year, max(popy$year))]
pop_cy <- merge(pop_cy, popy[, .(county_fips = fips, pop_year_used = year, pop)], by = c("county_fips", "pop_year_used"), all.x = TRUE)

ACS_V <- c("B01003_001E",                    # total population
           "B25001_001E",                    # housing units
           "B25003_001E", "B25003_002E",     # occupied units; owner-occupied
           "B19013_001E",                    # median household income
           "B21001_001E", "B21001_002E")     # civilian adults 18+; veterans
ACS_H <- file.path(CACHE_DIR, "acs_county_2023_hmda.json")
ACS_URL <- sprintf("https://api.census.gov/data/2023/acs/acs5?get=NAME,%s&for=county:*&key=%s",
                   paste(ACS_V, collapse = ","), Sys.getenv("CENSUS_API_KEY"))
acs_ok <- function(f) file.exists(f) && file.size(f) > 1e5 && startsWith(readChar(f, 2L, useBytes = TRUE), "[[")
if (!acs_ok(ACS_H)) {
  try(download.file(ACS_URL, ACS_H, method = "curl", quiet = TRUE), silent = TRUE)
  if (!acs_ok(ACS_H)) { if (file.exists(ACS_H)) file.remove(ACS_H)
    stop("The proxy blocked the Census API. Open this address in Edge, press Ctrl+S and save it as\n  ", ACS_H,
         "\nthen re-run this block. (The address contains your key: do not share it.)\n  ", ACS_URL) }
}
j <- jsonlite::fromJSON(ACS_H); acs <- as.data.table(j[-1, , drop = FALSE]); setnames(acs, j[1, ])
for (v in ACS_V) acs[, (v) := as.numeric(get(v))]
acs[B19013_001E < 0, B19013_001E := NA]                                    # Census uses -666666666 for "no estimate"
acs <- acs[, .(county_fips = paste0(state, county), acs_pop = B01003_001E, housing_units = B25001_001E,
               occupied_units = B25003_001E, owner_occupied = B25003_002E, median_hh_income = B19013_001E,
               adults_18plus = B21001_001E, veterans = B21001_002E)]
cat("ACS counties:", nrow(acs), "\n")                                                           ## LOOK -- about 3,220
cph <- merge(pop_cy, acs, by = "county_fips", all.x = TRUE)
cph[, acs_vintage := "2019-2023 five-year"]
cph[year == 2024L & !is.na(pop), .(counties = .N, missing_acs = sum(is.na(owner_occupied)))]   ## LOOK -- missing = CT old counties and a few code changes
put(cph[, .(county_fips, year, pop, pop_year_used, housing_units, occupied_units, owner_occupied, median_hh_income,
            adults_18plus, veterans, acs_vintage)], "county_population_housing_income.csv")

## ---- S.8  FILE 4: focus counties --------------------------------------------------------------
## Two groups the study singled out (rural counties only):
##   far_dense  : the far-and-dense counties from map 13 (maps_density.R writes the list)
##   high_need  : no credit union office AND in the worst third of rural counties on at least two of
##                broadband, households without a car, and poverty (the overlap in maps 5-8)
## High-need counties get a region: Appalachia (ARC county list), Lower Mississippi (AR, LA, MS),
## Georgia, East Texas (Texas, east of 96.5 degrees W), or Other.
MAPD <- if (exists("MAP_DIR")) MAP_DIR else file.path(OUT_DIR, "maps")
fd_file <- file.path(MAPD, "far_and_dense_counties.csv")
stopifnot("far_and_dense_counties.csv not found -- run maps_density.R first" = file.exists(fd_file))
fd <- fread(fd_file, colClasses = c(fips = "character"))[, fips := sprintf("%05d", as.integer(fips))]
cat("Far-and-dense counties:", nrow(fd), "(expect 62)\n")                                     ## LOOK

acs0 <- file.path(CACHE_DIR, "acs_county_2023.json")                       # the file maps.R saved
stopifnot("acs_county_2023.json not found -- run the ACS block of maps.R first" = file.exists(acs0))
j0 <- jsonlite::fromJSON(acs0); a0 <- as.data.table(j0[-1, , drop = FALSE]); setnames(a0, j0[1, ])
for (v in grep("^B", names(a0), value = TRUE)) a0[, (v) := as.numeric(get(v))]
a0 <- a0[, .(county_fips = paste0(state, county), broadband = 100 * B28002_004E / B28002_001E,
             no_car = 100 * B08201_002E / B08201_001E, poverty = 100 * B17001_002E / B17001_001E)]
fc <- merge(rc[rural == 1L & hmda_years != "2020-2021" & !substr(county_fips, 1, 2) %in% c("60", "66", "69", "72", "78"),   # states + DC only (1,556)
               .(county_fips, state, county_name)], a0, by = "county_fips", all.x = TRUE)
cat("Rural counties in the focus file:", nrow(fc), "(expect 1,556)\n")                       ## LOOK
## office presence at the latest quarter (Alaska parts take the old county's value)
has_now <- unique(sites[qidx == Q_LAST & !is.na(fips) & cu_number %in% cu_yr[year == 2026L, cu_number], fips])
if ("02261" %in% has_now) has_now <- c(has_now, "02063", "02066")
fc[, no_office := as.integer(!county_fips %in% has_now)]
worst <- function(x, bad_high) { q <- quantile(x, c(1/3, 2/3), na.rm = TRUE); if (bad_high) x > q[2] else x <= q[1] }
fc[, n_worst := rowSums(cbind(worst(broadband, FALSE), worst(no_car, TRUE), worst(poverty, TRUE)), na.rm = TRUE)]
fc[, `:=`(high_need = as.integer(no_office == 1L & n_worst >= 2L), far_dense = as.integer(county_fips %in% fd$fips))]

## county centres and names (Census): used for East Texas and to match the ARC list by name
co_file <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
              file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cen_all <- fread(co_file, colClasses = "character")
cen <- cen_all[, .(county_fips = paste0(STATEFP, COUNTYFP), lon = as.numeric(LONGITUDE))]

## Appalachia: the Appalachian Regional Commission's list of 423 counties.
## Downloaded from ARC (https://arc.gov/appalachian-counties-served-by-arc/) into data/raw the first time.
## If the download is blocked, open that page, click the Excel link, and save the file in data/raw
## as arc_counties.xlsx -- the block then reads it from there.
arc_f <- list.files(CACHE_DIR, "^arc_counties\\.(xlsx|csv)$", full.names = TRUE)[1]
if (is.na(arc_f)) {
  arc_f <- file.path(CACHE_DIR, "arc_counties.xlsx")
  ok <- tryCatch({ download.file("https://arc.gov/wp-content/uploads/2021/11/Appalachian-Counties-Served-by-ARC_2021.xlsx",
                                 arc_f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(arc_f) || file.size(arc_f) < 5000) { if (file.exists(arc_f)) file.remove(arc_f); arc_f <- NA_character_ }
}
arc <- character()
if (is.na(arc_f)) {
  cat("*** ARC list not downloaded and not in", CACHE_DIR, "-- save it by hand as arc_counties.xlsx (see note above).\n")
} else {
  ## the sheet may have title rows above the header: find the first row with a 'county' cell
  raw <- if (grepl("xlsx$", arc_f)) as.data.table(readxl::read_excel(arc_f, col_names = FALSE, col_types = "text", .name_repair = "minimal")) else
           fread(arc_f, header = FALSE, colClasses = "character")
  hr <- which(apply(head(raw, 30), 1, function(r) any(grepl("county", r, ignore.case = TRUE))))[1]
  if (is.na(hr)) hr <- 1L
  ax <- raw[(hr + 1L):.N]; setnames(ax, make.unique(tolower(trimws(as.character(unlist(raw[hr]))))))
  print(head(ax, 3))                                                                           ## LOOK -- what the ARC columns are
  fcol <- grep("fips", names(ax), value = TRUE)[1]
  if (!is.na(fcol)) {                                         # route 1: a FIPS column
    arc <- sprintf("%05d", as.integer(gsub("\\D", "", ax[[fcol]])))
  } else {                                                    # route 2: match state + county name to Census names
    scol <- grep("^state", names(ax), value = TRUE)[1]; ccol <- grep("county", names(ax), value = TRUE)[1]
    nm <- function(x) gsub("[^a-z]", "", gsub(" (county|city|parish|borough)$", "", tolower(trimws(x))))
    key_cen <- cen_all[, .(county_fips = paste0(STATEFP, COUNTYFP), k = paste(tolower(STNAME), nm(COUNAME)))]
    st_full <- setNames(tolower(state.name), state.abb)       # ARC may give "KY" or "Kentucky"
    s <- tolower(trimws(ax[[scol]])); s <- ifelse(toupper(s) %in% state.abb, st_full[toupper(s)], s)
    ax[, k := paste(s, nm(get(ccol)))]
    ax <- merge(ax, key_cen, by = "k", all.x = TRUE)
    if (any(is.na(ax$county_fips))) { cat("ARC names not matched to a FIPS code:\n"); print(ax[is.na(county_fips), c(scol, ccol), with = FALSE]) }  ## LOOK
    arc <- ax[!is.na(county_fips), county_fips]
  }
  arc <- unique(arc[!grepl("NA", arc)])
  cat("ARC counties read:", length(arc), "(expect 423) from", basename(arc_f), "\n")           ## LOOK
}
fc <- merge(fc, cen, by = "county_fips", all.x = TRUE)
st2 <- substr(fc$county_fips, 1, 2)
fc[, region := fcase(high_need == 0L, "",
                     county_fips %in% arc, "Appalachia",
                     st2 %in% c("05", "22", "28"), "Lower Mississippi",
                     st2 == "13", "Georgia",
                     st2 == "48" & lon > -96.5, "East Texas",
                     default = "Other high-need")]
fc[, focus_area := fcase(region %in% c("Appalachia", "Lower Mississippi", "Georgia", "East Texas"), region,
                         far_dense == 1L, "Far and dense",
                         region == "Other high-need", "Other high-need",
                         default = "Other rural")]
pop24 <- pop_cy[year == 2024L, .(county_fips, pop)]
fc <- merge(fc, pop24, by = "county_fips", all.x = TRUE)
fc[, .(counties = .N, people_m = round(sum(pop, na.rm = TRUE) / 1e6, 2), far_dense = sum(far_dense)), by = focus_area][order(-counties)]   ## LOOK
put(fc[, .(county_fips, state, county_name, focus_area, far_dense, high_need, no_office, n_worst_of_3 = n_worst,
           broadband_pct = round(broadband, 1), no_car_pct = round(no_car, 1), poverty_pct = round(poverty, 1), pop_2024 = pop)],
    "focus_counties.csv")

## ---- S.9  FILE 6: credit unions reporting HMDA, and a first look at coverage ------------------
## From the Lender File: how many credit unions filed HMDA each year (NCUA-filed, plus those over
## $10bn filing with the CFPB), and how many of that year's RURAL credit unions filed.
cu_leis <- unique(xw_all$lei)
rep_n <- lt[, .(ncua_filed = uniqueN(lei[agency_code == 5L]),
                cu_cfpb_filed = uniqueN(lei[agency_code == 9L & lei %in% cu_leis]),
                cu_all = uniqueN(lei[lender_type == "Credit union"])), by = year]
rur <- merge(cu_rural_by_year[rural_hq == 1L], unique(av[, .(year, lei, in_hmda = 1L)]), by = c("year", "lei"), all.x = TRUE)
cov <- rur[, .(rural_cus = uniqueN(cu_number), rural_cus_in_hmda = uniqueN(cu_number[in_hmda %in% 1L]),
               rural_assets_bn = round(sum(assets_tot) / 1e9, 1), rural_assets_in_hmda_bn = round(sum(assets_tot[in_hmda %in% 1L]) / 1e9, 1)), by = year]
rep_n <- merge(rep_n, cov, by = "year")[order(year)]
rep_n[, `:=`(pct_rural_cus_in_hmda = round(100 * rural_cus_in_hmda / rural_cus, 1),
             pct_rural_assets_in_hmda = round(100 * rural_assets_in_hmda_bn / rural_assets_bn, 1))]
print(rep_n)                                                                                    ## LOOK -- the coverage figure for the memo
put(rep_n, "hmda_cu_reporter_counts.csv")
## ---- S.10  README and a list of what was written --------------------------------------------
readme <- c(
  "RQ11/RQ12 support files -- Rural Credit Unions Study (ROAD Act Sec. 909), NCUA OCE",
  paste("Built", format(Sys.time(), "%Y-%m-%d %H:%M"), "from public data only; no HMDA loan records used."),
  "",
  "usda_2024_rural_counties_all.csv  county_fips, state, county_name, uic2024, rural (1/0), hmda_years, note.",
  "    2024 Urban Influence Codes 3,6,7,8,9 = rural (12 CFR 1026.35); use for every year. Adds 02261 (Alaska, 2020-21)",
  "    and Connecticut's old counties (2020-21, non-rural) so every HMDA county code matches.",
  "cu_lei_list.csv  one row per credit union (charter types 1-2) present 2020-2026Q1: cu_number, cu_name, hq_fips, lei,",
  "    lei_source (1 HMDA Lender File / 2 OCE crosswalk), rural_hq_2026q1 (474 = 1), rural_hq_any_2020_2025, assets_latest, last_year.",
  "cu_rural_by_year.csv  cu_number, year (2020-2025, Q4), hq_fips, rural_hq that year, assets_tot, lei.",
  "cu_office_county_year.csv  county_fips, year (Q4), rural, cu_offices (HQ + branches), cu_providers, has_cu_office.",
  "    Alaska: an office in 02261 is counted in both 02063 and 02066 from 2022. Connecticut old counties have no office data (non-rural).",
  "cu_lender_counties.csv  lei, cu_number, county_fips, year: that credit union had an office in that county at year end.",
  "focus_counties.csv  rural counties only: focus_area (Appalachia / Lower Mississippi / Georgia / East Texas = high-need region;",
  "    Far and dense; Other high-need; Other rural), far_dense, high_need (no office and worst third of rural counties on 2+ of",
  "    broadband, no car, poverty), the three measures, pop_2024.",
  "county_population_housing_income.csv  county_fips, year, pop (Census estimates; pop_year_used shows carry-forward),",
  "    housing_units, occupied_units, owner_occupied, median_hh_income, adults_18plus, veterans (ACS 2019-2023 five-year).",
  "hmda_cu_reporter_counts.csv  by year: NCUA-filed HMDA reporters, credit unions filing with the CFPB, all credit unions,",
  "    and rural credit unions (that year) found in the HMDA Lender File, by count and by assets.",
  "hmda_lender_types.csv  every HMDA filer by year: lei, lender_type (Credit union / Bank / Thrift / Non-bank), Lender File TYPE,",
  "    agency_code, ncua (charter), assets_k (thousands), lender_name, cu_number where linked. Source: Philadelphia Fed HMDA Lender File.",
  "unlinked_cu_hmda_lenders.csv  credit unions in the Lender File that did not link to the Call Report panel (check by hand).")
writeLines(readme, file.path(SUP, "README.txt"))
data.table(file = list.files(SUP), kb = round(file.size(list.files(SUP, full.names = TRUE)) / 1024))   ## LOOK -- the files to send
cat("\nDone. Send everything in", SUP, "to the colleague (it is all public data).\n")
