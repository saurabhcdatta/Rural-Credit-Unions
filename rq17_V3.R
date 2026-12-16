###############################################################################
# rq17.R  --  RQ17: Does federal community-development support help credit unions
#             expand into, or start up in, underserved rural areas?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# THE QUESTION
#   Do CDFI certification, CDFI Fund awards (Financial Assistance, Technical Assistance,
#   Rapid Response, ECIP) and NCUA community-development grants (CDRLF) go with more
#   rural offices, entry into unserved counties, start-ups that last and recovery from
#   difficulty? And does the money reach the places the study found under-served?
#
# FOUR HYPOTHESES
#   H4 targeting  : does support reach rural credit unions and the gap counties?   (17.3)
#   H1 expansion  : after first support, do credit unions add rural offices and enter
#                   counties nobody served, compared with similar credit unions?     (17.4, 17.5)
#   H2 start-ups  : do new charters with early support last longer?                  (17.6)
#   H3 recovery   : do rural credit unions in difficulty recover more with support?  (17.7)
#   All associations. The strongest check is 17.5: CDRLF applicants that were funded vs
#   applicants that were not (needs CURE's applicant list).
#
# BLOCKS
#   17.0  set-up and the input files
#   17.0b download the public files (certified CDFIs, CDFI Fund awards, ECIP); CDRLF from CURE
#   17.1  read the support files
#   17.2  match recipients to charter numbers (name + state), with a hand-review file
#   17.3  H4: who gets support -- rural share, gap counties, dollars
#   17.4  H1: year-end office panel and the event study (heterogeneity-robust, Sun-Abraham)
#   17.5  H1: funded vs unfunded CDRLF applicants (if the applicant list is available)
#   17.6  H2: new charters with and without early support
#   17.7  H3: recovery from difficulty with and without support
#   17.8  slide numbers and files
#
# REQUIRES  M0_setup.R, 2_rural_counties.R (county), 3_callreport.R (cr), maps.R through its
#           base-geometry block (sites, dl, CACHE_DIR). For 17.6 / 17.7: rq14 and rq16 outputs
#           (rq14_B_new_charters.csv, rq16_difficulty_episodes.csv). Optional for 17.3:
#           output/rq11_12_support/focus_counties.csv.
#           Packages: data.table, fixest, haven, readxl.
#           No variable named `q` or `first_q`.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run M0_setup.R, 2_rural_counties.R, 3_callreport.R and maps.R (base geometry) first" =
            exists("cr") && exists("sites") && exists("county") && exists("CACHE_DIR"))
setDT(cr); setDT(sites); setDT(county)
OUT17 <- file.path(OUT_DIR, "rq17"); dir.create(OUT17, recursive = TRUE, showWarnings = FALSE)
IN17  <- file.path(CACHE_DIR, "rq17"); dir.create(IN17, recursive = TRUE, showWarnings = FALSE)
TERR  <- c("60", "66", "69", "72", "78")
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
YEARS <- 2012:2025                                   # office data complete from 2012Q2; year-end panel
cat("Rural counties:", length(rural_f), "| input folder:", IN17, "\n")                         ## LOOK -- 1,556

## THE INPUT FILES (17.0b downloads the first three; .xlsx or .csv both work if saved by hand)
##   cdfi_certified.*  CDFI Fund "List of Certified CDFIs" (cdfifund.gov > CDFI Certification).
##                     Needs organisation name, state and type (keep all rows; the script picks credit unions).
##   cdfi_awards.*     CDFI Fund searchable awards database, all programs, all years (export to Excel).
##                     Needs organisation name, state, program, award year, award amount.
##   ecip_awards.*     Treasury ECIP investment list (home.treasury.gov > ECIP). Name, state, amount.
##   cdrlf_awards.csv  NCUA CDRLF grants and loans, compiled from CURE's records (or the press releases):
##                     columns charter_number, year, program (grant / loan), category, amount, awarded (1 / 0).
##                     Rows with awarded = 0 are applicants that were NOT funded (needed for 17.5).
##                     If charter_number is blank, give cu_name and state instead.
## Missing files are skipped with a note; the script runs on whatever is there.
TEMPLATE <- file.path(IN17, "cdrlf_awards_TEMPLATE.csv")
if (!file.exists(TEMPLATE)) fwrite(data.table(charter_number = c(12345L, 23456L), cu_name = "", state = "",
                                              year = 2024L, program = c("grant", "grant"), category = "Underserved Outreach",
                                              amount = c(25000, 0), awarded = c(1L, 0L)), TEMPLATE)
print(data.table(file = list.files(IN17)))                                                       ## LOOK -- which inputs are present
if (!length(setdiff(list.files(IN17), basename(TEMPLATE))))
  cat("*** No support files yet. Save them in", IN17, "before running 17.1 (see the list above).\n")

## ---- 17.0b  download the public files (skips any already in the folder) ----------------------
## The CDFI Fund pages change their file names monthly, so the script reads each page and finds
## the current link. If the agency proxy blocks a download, it prints the page to open in Edge
## and the file name to save it under; then re-run this block.
grab <- function(url, dest) {
  ok <- tryCatch({ download.file(url, dest, mode = "wb", quiet = TRUE, method = "curl"); TRUE },
                 error = function(e) FALSE, warning = function(w) file.exists(dest))
  isTRUE(ok) && file.exists(dest) && file.size(dest) > 500
}
page_links <- function(url) {                          # every link on a web page, as full addresses
  tmp <- tempfile(fileext = ".html")
  if (!grab(url, tmp)) return(character())
  h <- paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  l <- gsub('^href="|"$', "", regmatches(h, gregexpr('href="[^"]+"', h))[[1]])
  l <- gsub("&amp;", "&", l, fixed = TRUE)
  ifelse(startsWith(l, "http"), l, paste0("https://www.cdfifund.gov", ifelse(startsWith(l, "/"), "", "/"), l))
}
is_xlsx <- function(f) file.exists(f) && identical(readBin(f, "raw", 2L), as.raw(c(0x50, 0x4b)))   # zip magic "PK"
have <- function(stem) length(list.files(IN17, paste0("^", gsub("_", "[-_ ]", stem), "\\.(xlsx|xls|csv)$"), ignore.case = TRUE)) > 0

## (1) list of certified CDFIs (monthly Excel file)
CERT_PAGE <- "https://www.cdfifund.gov/programs-training/certification/cdfi/"
if (!have("cdfi_certified")) {
  u <- grep("cert.*list.*\\.xlsx$|certified.*\\.xlsx$", page_links(CERT_PAGE), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(u)) u <- "https://www.cdfifund.gov/sites/default/files/100/CDFI-Cert-List-Manual-11-16-2026.xlsx"   # Nov 2026 file
  f <- file.path(IN17, "cdfi_certified.xlsx")
  if (grab(u, f) && is_xlsx(f)) cat("  downloaded certified CDFI list:", basename(u), "\n") else {
    if (file.exists(f)) file.remove(f)
    cat("  BLOCKED: open", CERT_PAGE, "in Edge, click 'List of Currently Certified CDFIs',\n    save it as", f, "\n") }
}
## (2) CDFI Fund awards database ("Download CSV" under the table: all programs, all years)
AWD_PAGE <- "https://www.cdfifund.gov/awards/state-awards"
if (!have("cdfi_awards")) {
  u <- grep("csv|export", page_links(AWD_PAGE), ignore.case = TRUE, value = TRUE)[1]
  f <- file.path(IN17, "cdfi_awards.csv")
  ok <- !is.na(u) && grab(u, f) && grepl("awardee|program", readLines(f, n = 1L, warn = FALSE), ignore.case = TRUE)
  if (ok) cat("  downloaded CDFI Fund awards:", length(readLines(f, warn = FALSE)) - 1L, "rows\n") else {
    if (file.exists(f)) file.remove(f)
    cat("  BLOCKED or no CSV link found: open", AWD_PAGE, "in Edge, leave the filters empty,\n",
        "   click 'Download CSV' under the table and save it as", f, "\n") }
}
## (3) ECIP: Treasury publishes the participant list only as a PDF, and it is a closed 2022 programme,
##     so its 82 credit unions are written out here (Treasury, ECIP Participant List 2025; amounts in $).
##     The full PDF is saved alongside for checking.
if (!have("ecip_awards")) {
  try(grab("https://home.treasury.gov/system/files/136/ECIP-Participant-List-2025.pdf", file.path(IN17, "ECIP-Participant-List-2025.pdf")), silent = TRUE)
  ecip_tab <- fread(text = "state|city|name|type|amount
AL|Dothan|Five Star Credit Union|CDFI|50000000
AK|Ketchikan|Tongass Federal Credit Union|CDFI|10000000
AZ|Yuma|Avenir Financial Federal Credit Union|CDFI & MDI|60000000
AZ|Casa Grande|First American Credit Union|CDFI|1383000
AZ|Tucson|Pyramid Federal Credit Union|CDFI|3000000
CA|Los Angeles|Episcopal Community Federal Credit Union|CDFI & MDI|38000
CA|Downey|Financial Partners Credit Union|CDFI|35000000
CA|Merced|MERCO Credit Union|CDFI|3500000
CA|San Francisco|Northeast Community Federal Credit Union|CDFI & MDI|1500000
CA|Santa Ana|Orange County's Credit Union|CDFI|35000000
CA|Los Angeles|USC Credit Union|CDFI & MDI|8000000
CT|Cos Cob|Members Credit Union, Inc.|CDFI|690000
DC|Washington|DC Federal Credit Union|CDFI & MDI|922000
FL|Tampa|GTE Federal Credit Union|CDFI|42000000
FL|Tampa|Suncoast Credit Union|CDFI|175000000
GU|Hagatna|Community First Guam Federal Credit Union|CDFI & MDI|10000000
HI|Lihue|Kauai Federal Credit Union|CDFI & MDI|4000000
ID|Meridian|Clarity Credit Union|CDFI|2305000
ID|Lewiston|Lewis Clark Credit Union|CDFI|4900000
IL|Rantoul|Community Plus Federal Credit Union|CDFI|461000
IL|Chicago|South Side Community Federal Credit Union|CDFI & MDI|200000
IN|Marion|Afena Federal Credit Union|CDFI|2800000
KY|Louisville|Park Community Credit Union|CDFI|122500000
LA|Shreveport|ANECA Federal Credit Union|CDFI|7375000
LA|Springhill|Carter Federal Credit Union|CDFI|12250000
LA|West Monroe|Centric Federal Credit Union|CDFI|4900000
LA|Baton Rouge|Essential Federal Credit Union|CDFI|2500000
LA|Baton Rouge|Neighbors Federal Credit Union|CDFI|35000000
LA|Lake Charles|Southwest Louisiana Credit Union|CDFI|3500000
LA|Metairie|The New Orleans Firemen's Federal Credit Union|CDFI|7000000
MD|Baltimore|Securityplus Federal Credit Union|MDI|4600000
MD|Germantown|SkyPoint Federal Credit Union|CDFI|7000000
MA|Pittsfield|Greylock Federal Credit Union|CDFI|23000000
MA|Littleton|Workers Federal Credit Union|CDFI|150000000
MI|Burton|ELGA Credit Union|CDFI|173000000
MI|Brighton|Lake Trust Credit Union|CDFI|23047000
MI|Detroit|One Detroit Credit Union|CDFI & MDI|922000
MI|Holly|Security Credit Union|CDFI|7000000
MI|Livonia|Zeal Credit Union|CDFI|5000000
MS|Jackson|Hope Federal Credit Union|CDFI & MDI|92569000
MO|Kansas City|Holy Rosary Credit Union|CDFI & MDI|1000000
MT|Missoula|Clearwater Federal Credit Union|CDFI|16800000
NJ|Hackensack|1st Bergen Federal Credit Union|CDFI & MDI|1330000
NY|Ithaca|Alternatives Federal Credit Union|CDFI|6000000
NY|Rochester|Genesee Co-op Federal Credit Union|CDFI|2000000
NY|Middletown|Heritage Financial Credit Union|CDFI|25000000
NY|New York|Lower East Side People's Federal Credit Union|CDFI & MDI|7000000
NY|Bronx|New Covenant Dominion Federal Credit Union|CDFI & MDI|148000
NY|Lakewood|Southern Chautauqua Federal Credit Union|CDFI|4900000
NY|Syracuse|Syracuse Cooperative Federal Credit Union|CDFI & MDI|700000
NC|Durham|Latino Community Credit Union|CDFI & MDI|99436000
NC|Raleigh|Local Government Federal Credit Union|CDFI|52500000
NC|Jacksonville|Marine Federal Credit Union|CDFI|9680000
NC|Durham|Self-Help Credit Union|CDFI & MDI|243000000
NC|Durham|Self-Help Federal Credit Union|CDFI & MDI|250000000
OH|Oak Harbor|Commodore Perry Federal Credit Union|CDFI|1260000
OH|Toledo|Toledo Urban Federal Credit Union|CDFI & MDI|1000000
OK|Ada|Arbuckle Federal Credit Union|CDFI|371000
OR|Albany|Central Willamette Credit Union|CDFI|24500000
OR|Portland|Consolidated Federal Credit Union|CDFI|24500000
OR|Portland|Ironworkers USA Federal Credit Union|CDFI|1250000
OR|Bend|Mid Oregon Federal Credit Union|CDFI|10000000
OR|John Day|Old West Federal Credit Union|CDFI|9000000
PA|Pittsburgh|Hill District Federal Credit Union|MDI|247000
SD|Agency Village|Sisseton-Wahpeton Federal Credit Union|CDFI & MDI|1000000
SC|Summerville|REV Federal Credit Union|CDFI|62593000
TN|Jackson|Leaders Credit Union|CDFI|7500000
TN|Memphis|Orion Federal Credit Union|CDFI|105000000
TN|Chattanooga|Trust Federal Credit Union|CDFI|3500000
TX|Amarillo|City Federal Credit Union|CDFI & MDI|8505000
TX|Kerrville|Kerr County Federal Credit Union|CDFI|4609000
TX|Houston|PrimeWay Federal Credit Union|MDI|28000000
TX|San Antonio|River City Federal Credit Union|CDFI & MDI|14000000
TX|McAllen|South Texas Federal Credit Union|MDI|500000
TX|Houston|Texas Bay Credit Union|CDFI|5000000
VA|Roanoke|Freedom First Federal Credit Union|CDFI|21000000
VA|Petersburg|Peoples Advantage Federal Credit Union|CDFI|10000000
WA|Bellingham|Industrial Credit Union of Whatcom County|CDFI|14000000
WA|Hoquiam|Newrizons Federal Credit Union|CDFI|100000
WA|Lacey|O Bee Credit Union|CDFI|10000000
WA|Shelton|Peninsula Community Federal Credit Union|CDFI|4900000
WA|Seattle|Seattle Metropolitan Credit Union|CDFI|46094000", sep = "|", quote = "")
  fwrite(ecip_tab, file.path(IN17, "ecip_awards.csv"))
  cat("  wrote ECIP credit unions:", nrow(ecip_tab), "| $bn:", round(sum(ecip_tab$amount) / 1e9, 2), "\n")   ## LOOK -- 82 credit unions
}
## (4) NCUA CDRLF: no public machine-readable file; CURE's records go in cdrlf_awards.csv (template above).
if (!have("cdrlf_awards")) cat("  cdrlf_awards.csv not there yet -- ask CURE (template in the folder); the rest runs without it\n")
print(data.table(file = list.files(IN17), kb = round(file.size(list.files(IN17, full.names = TRUE)) / 1024)))   ## LOOK -- what is now in the folder

## ---- 17.1  read the support files ----------------------------------------------------------
read_any <- function(stem) {
  f <- list.files(IN17, paste0("^", gsub("_", "[-_ ]", stem), "\\.(xlsx|xls|csv)$"), full.names = TRUE, ignore.case = TRUE)[1]   # cdfi_awards or cdfi-awards
  if (is.na(f)) { cat("  not found:", stem, "-- skipped\n"); return(NULL) }
  x <- if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
    ## some files (the certified CDFI list) have title rows above the header: find the header row,
    ## the first row in the top 30 that has both a 'name' cell and a 'state' cell
    raw <- as.data.table(readxl::read_excel(f, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
    hr <- which(apply(head(raw, 30), 1, function(r) any(grepl("name", r, ignore.case = TRUE)) && any(grepl("^\\s*state", r, ignore.case = TRUE))))[1]
    if (is.na(hr)) hr <- 1L
    hd <- as.character(unlist(raw[hr])); hd[is.na(hd) | hd == ""] <- paste0("col", which(is.na(hd) | hd == ""))
    y <- raw[(hr + 1L):.N]; setnames(y, make.unique(hd))
    if (hr > 1L) cat("  (header found on row", hr, "of", basename(f), ")\n")
    y[rowSums(!is.na(y)) > 0]
  } else fread(f, colClasses = "character", showProgress = FALSE)
  setnames(x, make.names(tolower(trimws(names(x))), unique = TRUE))
  cat("  read", basename(f), ":", nrow(x), "rows |", paste(head(names(x), 12), collapse = ", "), "\n")
  x
}
pick <- function(x, pattern, what) {                             # first column whose name matches
  h <- grep(pattern, names(x), value = TRUE, ignore.case = TRUE)[1]
  if (is.na(h)) stop("No ", what, " column (pattern '", pattern, "'). Columns: ", paste(names(x), collapse = ", "))
  h
}
money <- function(v) suppressWarnings(as.numeric(gsub("[$,]", "", as.character(v))))

cert <- read_any("cdfi_certified")
if (!is.null(cert)) {
  tcol <- grep("type|institution", names(cert), value = TRUE)[1]            # type column if the list has one
  cert <- cert[, .(name = get(pick(cert, "name|organi", "name")), state = get(pick(cert, "^state|st$", "state")),
                   type = if (is.na(tcol)) NA_character_ else get(tcol))]
  cert <- cert[grepl("credit union", fcoalesce(type, name), ignore.case = TRUE) |
               grepl("CREDIT UNION|\\bFCU\\b", toupper(name))][, source := "CDFI certified"]
  cat("Certified CDFI credit unions:", nrow(cert), "\n")                                       ## LOOK -- about 446 (Jan 2026)
}
awd <- read_any("cdfi_awards")
if (!is.null(awd)) {
  awd <- awd[, .(name = get(pick(awd, "name|organi|awardee|recipient", "name")), state = get(pick(awd, "^state|st$", "state")),
                 program = get(pick(awd, "program", "program")), year = as.integer(gsub("\\D", "", get(pick(awd, "year|fy|round", "year")))),
                 amount = money(get(pick(awd, "amount|award\\.?\\$|total", "amount"))),
                 type = if (any(grepl("type", names(awd)))) get(pick(awd, "type", "type")) else NA_character_)]
  awd[, source := "CDFI Fund award"]
  ## keep money a credit union can actually receive and spend. Dropped: NMTC (tax-credit allocation
  ## authority to CDEs, not cash), BEA (banks only), BOND (bond guarantees).
  DROP_PROG <- c("NMTC", "BEA", "BOND")
  cat("  dropped programs:", paste(DROP_PROG, collapse = ", "), "--", awd[program %in% DROP_PROG, .N], "awards\n")
  awd <- awd[!program %in% DROP_PROG]
  print(awd[, .(awards = .N, dollars_m = round(sum(amount, na.rm = TRUE) / 1e6, 1)), by = program][order(-awards)])   ## LOOK -- programs present
}
ecip <- read_any("ecip_awards")
if (!is.null(ecip)) {
  ecip <- ecip[, .(name = get(pick(ecip, "name|recipient|institution", "name")), state = get(pick(ecip, "^state|st$", "state")),
                   amount = money(get(pick(ecip, "amount|investment", "amount"))))][, `:=`(year = 2022L, program = "ECIP", source = "ECIP")]
  cat("ECIP recipients:", nrow(ecip), "| $bn:", round(sum(ecip$amount, na.rm = TRUE) / 1e9, 2), "\n")   ## LOOK
}
cdr <- read_any("cdrlf_awards")
if (!is.null(cdr)) {
  cdr[, `:=`(charter_number = suppressWarnings(as.integer(charter_number)), year = as.integer(year),
             amount = money(amount), awarded = as.integer(fcoalesce(as.integer(awarded), 1L)))]
  print(cdr[, .(rows = .N, funded = sum(awarded == 1L), not_funded = sum(awarded == 0L),
                dollars_m = round(sum(amount[awarded == 1L], na.rm = TRUE) / 1e6, 2)), by = year][order(year)])   ## LOOK -- by round
}

## ---- 17.2  match recipients to charter numbers -----------------------------------------------
## Names come from the Call Report panel (latest name per charter). Match on cleaned name + state;
## keep unique matches only; everything else goes to a review file. Put hand-checked answers in
## rq17_manual_matches.csv (source, name, state, cu_number) and re-run this block.
hdr <- names(haven::read_dta(PANEL_FILE, n_max = 0))
ncol <- grep("^(cu_name|cuname|name)$", hdr, value = TRUE, ignore.case = TRUE)[1]
stopifnot("no credit union name field in the panel" = !is.na(ncol))
nm <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(c("cu_number", "year", "quarter", "state_code", ncol)))))
setnames(nm, ncol, "cu_name")
nm <- nm[order(cu_number, -year, -quarter)][, .SD[1], by = cu_number]
ST <- c("01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC","12"="FL","13"="GA","15"="HI",
        "16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA","23"="ME","24"="MD","25"="MA","26"="MI","27"="MN",
        "28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH","34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH",
        "40"="OK","41"="OR","42"="PA","44"="RI","45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA",
        "54"="WV","55"="WI","56"="WY","60"="AS","66"="GU","69"="MP","72"="PR","78"="VI")
nm[, state := ST[sprintf("%02d", as.integer(state_code))]]
norm_cu <- function(x) {
  x <- toupper(as.character(x)); x <- gsub("&", " AND ", x, fixed = TRUE); x <- gsub("[^A-Z0-9 ]", " ", x)
  x <- gsub("\\bFEDERAL CREDIT UNION\\b|\\bFCU\\b", " FCU ", x); x <- gsub("\\bCREDIT UNION\\b|\\bCU\\b", " CU ", x)
  x <- gsub("\\b(THE|INC|INCORPORATED)\\b", " ", x); gsub("\\s+", " ", trimws(x))
}
st2 <- function(s) { s <- toupper(trimws(as.character(s))); ab <- setNames(c(state.abb, "DC", "PR", "GU", "VI"),
        toupper(c(state.name, "District of Columbia", "Puerto Rico", "Guam", "Virgin Islands"))); fifelse(nchar(s) == 2L, s, ab[s]) }
nm[, key := paste(norm_cu(cu_name), state)]
nm_u <- nm[, if (.N == 1L) .SD, by = key][, .(key, cu_number)]
nm[, key2 := paste(sub(" (FCU|CU)$", "", norm_cu(cu_name)), state)]                      # second pass: drop the FCU / CU suffix
nm_u2 <- nm[, if (.N == 1L) .SD, by = key2][, .(key2, cu_number)]

ext <- rbindlist(list(if (!is.null(cert)) cert[, .(source, name, state)],
                      if (!is.null(awd)) awd[, .(source, name, state)],
                      if (!is.null(ecip)) ecip[, .(source, name, state)],
                      if (!is.null(cdr)) cdr[is.na(charter_number) & nzchar(cu_name), .(source = "CDRLF", name = cu_name, state)]))
if (!nrow(ext)) stop("No support files found in ", IN17, ".\n  Save at least one of cdfi_certified, cdfi_awards, ecip_awards, cdrlf_awards there (see 17.0), then re-run from 17.1.")
ext <- unique(ext[, state := st2(state)])
ext[, `:=`(key = paste(norm_cu(name), state), key2 = paste(sub(" (FCU|CU)$", "", norm_cu(name)), state))]
ext <- merge(ext, nm_u, by = "key", all.x = TRUE)
ext <- merge(ext, nm_u2[, .(key2, cu2 = cu_number)], by = "key2", all.x = TRUE)
ext[is.na(cu_number), cu_number := cu2][, cu2 := NULL]
man_f <- file.path(IN17, "rq17_manual_matches.csv")
if (file.exists(man_f)) {
  man <- fread(man_f, colClasses = "character")[, .(source, name, state = st2(state), cu_m = as.integer(cu_number))]
  ext <- merge(ext, man, by = c("source", "name", "state"), all.x = TRUE)
  ext[!is.na(cu_m), cu_number := cu_m][, cu_m := NULL]
}
## the CDFI awards file also lists banks, loan funds etc.: keep likely credit unions for the review file
ext[, looks_cu := grepl("CREDIT UNION|\\bFCU\\b|\\bCU\\b", toupper(name))]
print(ext[, .(names = .N, likely_cu = sum(looks_cu), matched = sum(!is.na(cu_number)),
              likely_cu_unmatched = sum(looks_cu & is.na(cu_number))), by = source])           ## LOOK -- aim for 90%+ of likely CUs matched
fwrite(ext[looks_cu & is.na(cu_number), .(source, name, state)][order(source, state, name)],
       file.path(OUT17, "rq17_unmatched_for_review.csv"))
cat("Unmatched credit-union names written to rq17_unmatched_for_review.csv -- add answers to rq17_manual_matches.csv\n")

## ---- 17.2b  one support panel: credit union x year -----------------------------------------
mk <- function(d, prog) if (is.null(d) || !nrow(d)) NULL else d
sup <- rbindlist(list(
  mk(if (!is.null(awd)) merge(awd[, .(name, state = st2(state), year, program, amount)], ext[source == "CDFI Fund award", .(name, state, cu_number)],
                              by = c("name", "state"))[!is.na(cu_number), .(cu_number, year, family = "CDFI Fund", program, amount)]),
  mk(if (!is.null(ecip)) merge(ecip[, .(name, state = st2(state), year, amount)], ext[source == "ECIP", .(name, state, cu_number)],
                               by = c("name", "state"))[!is.na(cu_number), .(cu_number, year, family = "ECIP", program = "ECIP", amount)]),
  mk(if (!is.null(cdr)) {
       cc <- copy(cdr[awarded == 1L])
       if (any(is.na(cc$charter_number))) {
         cc <- merge(cc, ext[source == "CDRLF", .(cu_name = name, state, cu_x = cu_number)], by = c("cu_name", "state"), all.x = TRUE)
         cc[is.na(charter_number), charter_number := cu_x]
       }
       cc[!is.na(charter_number), .(cu_number = charter_number, year, family = "NCUA CDRLF", program = paste("CDRLF", program), amount)] })
), fill = TRUE)
sup <- sup[!is.na(year)]
cat("Support records matched:", nrow(sup), "| credit unions:", uniqueN(sup$cu_number), "\n")   ## LOOK
print(sup[, .(records = .N, credit_unions = uniqueN(cu_number), dollars_m = round(sum(amount, na.rm = TRUE) / 1e6, 1),
              first = min(year), last = max(year)), by = family])                                ## LOOK
cert_cu <- if (!is.null(cert)) unique(ext[source == "CDFI certified" & !is.na(cu_number), cu_number]) else integer()
first_sup <- sup[, .(first_year = min(year), first_family = family[which.min(year)],
                     dollars_first = sum(amount[year == min(year)], na.rm = TRUE),      # the first year's money (for the dose)
                     dollars_total = sum(amount, na.rm = TRUE)), by = cu_number]
print(merge(sup, cr[qidx == max(qidx), .(cu_number, rural)], by = "cu_number", all.x = TRUE)[,
      .(awards = .N, credit_unions = uniqueN(cu_number), rural_cus = uniqueN(cu_number[rural %in% 1L]),
        dollars_m = round(sum(amount, na.rm = TRUE) / 1e6, 1)), by = program][order(-awards)])    ## LOOK -- programs reaching credit unions

## ---- 17.3  H4: who gets support -----------------------------------------------------------
## Latest year-end picture of every credit union (cr, $1m+), with support flags.
QL <- max(cr$qidx)
now <- cr[qidx == QL, .(cu_number, fips, rural, assets_tot, lid)]
now[, `:=`(cdfi_cert = as.integer(cu_number %in% cert_cu), supported = as.integer(cu_number %in% first_sup$cu_number))]
tgt <- now[, .(credit_unions = .N, rural_pct = round(100 * mean(rural), 1), lid_pct = round(100 * mean(lid), 1),
               median_assets_m = round(median(assets_tot) / 1e6, 1)), by = .(group = fcase(supported == 1L, "Received an award (1996-2025)",
                                                                                         cdfi_cert == 1L, "CDFI-certified, no award matched",
                                                                                         default = "Neither"))]
print(tgt)                                                                                       ## LOOK -- is the rural share higher or lower than 'Neither'?
print(now[, .(credit_unions = .N, cdfi_cert_pct = round(100 * mean(cdfi_cert), 1), supported_pct = round(100 * mean(supported), 1)),
          by = .(rural)][order(rural)])                                                          ## LOOK -- H4: rural vs non-rural reach
dol <- merge(sup, cr[qidx == QL, .(cu_number, rural)], by = "cu_number", all.x = TRUE)
print(dol[, .(dollars_m = round(sum(amount, na.rm = TRUE) / 1e6, 1)), by = .(family, rural)][,
          rural_share_pct := round(100 * dollars_m / sum(dollars_m), 1), by = family][order(family, rural)])   ## LOOK -- rural share of dollars

## offices of supported credit unions in the study's gap counties
fc_f <- file.path(OUT_DIR, "rq11_12_support", "focus_counties.csv")
off_now <- unique(sites[qidx == QL & !is.na(fips), .(cu_number, fips)])
nprov_now <- off_now[fips %in% rural_f, .(providers = uniqueN(cu_number)), by = fips]
gap <- data.table(fips = rural_f)[, `:=`(single = as.integer(fips %in% nprov_now[providers == 1L, fips]))]
if (file.exists(fc_f)) {
  fc <- fread(fc_f, colClasses = c(county_fips = "character"))
  gap <- merge(gap, fc[, .(fips = county_fips, focus_area)], by = "fips", all.x = TRUE)
} else { cat("focus_counties.csv not found -- run RQ11_12_Support_Files.R for the focus-area split\n"); gap[, focus_area := NA_character_] }
print(gap[, .N, by = focus_area])                                                                ## LOOK -- focus areas present? (all NA = file missing)
og <- merge(off_now[fips %in% rural_f], gap, by = "fips")
og[, `:=`(supported = as.integer(cu_number %in% first_sup$cu_number), cdfi_cert = as.integer(cu_number %in% cert_cu))]
print(og[, .(rural_counties = uniqueN(fips),
             single_provider_counties = uniqueN(fips[single == 1L]),
             focus_region_counties = uniqueN(fips[focus_area %in% c("Appalachia", "Lower Mississippi", "Georgia", "East Texas", "Far and dense")])),
         by = .(group = fifelse(supported == 1L | cdfi_cert == 1L, "Supported or CDFI", "Other"))])   ## LOOK -- where their offices are

## ---- 17.4  H1: expansion -- year-end office panel and event study -----------------------------
## Outcomes per credit union and year (Q4):
##   rural_cty  = rural counties where it has an office
##   new_unserved = rural counties entered that year where NO credit union had an office the year before
##   g_members, g_loans = growth (from cr)
QQ <- data.table(year = YEARS, qidx = YEARS * 4L + 4L)
pres <- unique(merge(sites[qidx %in% QQ$qidx & !is.na(fips), .(cu_number, fips, qidx)], QQ, by = "qidx")[, .(cu_number, fips, year)])
pres_r <- pres[fips %in% rural_f]
nprov_y <- pres_r[, .(providers = uniqueN(cu_number)), by = .(fips, year)]
ent <- pres_r[, .(e_year = min(year)), by = .(cu_number, fips)][e_year > min(YEARS)]
ent <- merge(ent, nprov_y[, .(fips, e_year = year + 1L, prev_providers = providers)], by = c("fips", "e_year"), all.x = TRUE)
ent[is.na(prev_providers), prev_providers := 0L]
yr <- cr[qidx %in% QQ$qidx, .(cu_number, year = as.integer((qidx - 1L) %/% 4L), assets_tot, lid, rural, g_members, g_loans, roa_pct, networth_pct)]
yr <- merge(yr, pres_r[, .(rural_cty = uniqueN(fips)), by = .(cu_number, year)], by = c("cu_number", "year"), all.x = TRUE)
yr <- merge(yr, ent[, .(new_rural = .N, new_unserved = sum(prev_providers == 0L)), by = .(cu_number, year = e_year)],
            by = c("cu_number", "year"), all.x = TRUE)
for (v in c("rural_cty", "new_rural", "new_unserved")) set(yr, which(is.na(yr[[v]])), v, 0L)
yr <- merge(yr, first_sup[, .(cu_number, first_year)], by = "cu_number", all.x = TRUE)
## cohorts: first support 2014+ (two pre-years of office data); earlier recipients are dropped from the event study
yr[, cohort := fifelse(is.na(first_year), 10000L, as.integer(first_year))]
ES <- yr[cohort >= 2014L]
## keep 8 years either side of first support (the far tails rest on one or two cohorts)
ES <- ES[cohort == 10000L | (year - cohort) %between% c(-8L, 8L)]
for (v in c("g_members", "g_loans")) set(ES, which(!is.finite(ES[[v]])), v, NA_real_)
ES[, `:=`(g_members = pmin(pmax(g_members, -50), 50), g_loans = pmin(pmax(g_loans, -50), 50),
          any_rural = as.integer(rural_cty > 0L), any_new_unserved = as.integer(new_unserved > 0L))]
cat("Event-study panel:", nrow(ES), "credit-union years |", ES[cohort < 10000L, uniqueN(cu_number)], "supported,",
    ES[cohort == 10000L, uniqueN(cu_number)], "never supported\n")                               ## LOOK
print(ES[cohort < 10000L, .N, by = .(cohort)][order(cohort)])                                     ## LOOK -- cohort sizes

## Sun-Abraham event study: effects by year relative to first support, never-supported as comparison,
## credit union and year fixed effects, clustered by credit union. Two comparison pools:
##   (a) all credit unions   (b) low-income designated credit unions only (closer peers)
Y17 <- c(rural_cty = "Rural counties with an office", any_new_unserved = "Entered an unserved rural county (0/1)",
         new_rural = "Rural counties entered", g_members = "Member growth, %", g_loans = "Loan growth, %")
es_fit <- function(d) lapply(names(Y17), function(y) tryCatch(
  feols(as.formula(paste(y, "~ sunab(cohort, year, ref.p = -1) | cu_number + year")), data = d, cluster = ~cu_number),
  error = function(e) NULL))
lid_ever <- yr[, .(lid_any = as.integer(any(lid == 1L))), by = cu_number]
ES <- merge(ES, lid_ever, by = "cu_number")
es_all <- es_fit(ES); es_lid <- es_fit(ES[lid_any == 1L])
att <- rbindlist(lapply(seq_along(Y17), function(i) rbindlist(lapply(list(all = es_all[[i]], lid_only = es_lid[[i]]), function(m) {
  if (is.null(m)) return(NULL)
  a <- summary(m, agg = "ATT")$coeftable
  data.table(outcome = Y17[i], estimate = round(a[1, 1], 3), se = round(a[1, 2], 3), p = signif(a[1, 4], 2), obs = nobs(m)) }), idcol = "pool")))
print(att)                                                                                       ## LOOK -- H1 headline: average effect after first support
if (!is.null(es_lid[[1]])) iplot(es_lid[[1]], main = "Rural counties with an office, by years from first support (LID pool)")   ## LOOK -- flat before 0?
## pre-trend check: joint test that the pre-period effects are zero
## (Sun-Abraham keeps one coefficient per cohort x year; fixest's aggregate() averages the pre-period
##  ones -- years -2 to -8 before first support -- with the right standard error. A flat pre-trend = average near 0.)
pre <- rbindlist(lapply(seq_along(Y17), function(i) { m <- es_lid[[i]]; if (is.null(m)) return(NULL)
  a <- tryCatch(aggregate(m, c("pre" = "year::-([2-9]|1[0-9]):cohort")), error = function(e) NULL)
  if (is.null(a)) return(NULL)
  data.table(outcome = Y17[i], avg_pre_effect = round(a[1, 1], 3), se = round(a[1, 2], 3), p = signif(a[1, 4], 2)) }))
print(pre)                                                                                       ## LOOK -- p > 0.10 = no pre-trend (average pre-period effect ~0)

## dose: by size of the first award relative to assets (NCUA grants are small; ECIP is large)
yr_d <- merge(first_sup, cr[, .(cu_number, year = as.integer((qidx - 1L) %/% 4L), assets_tot, qidx)][qidx %% 4L == 0L],
              by.x = c("cu_number", "first_year"), by.y = c("cu_number", "year"))
yr_d[, dose := fcase(dollars_first / assets_tot >= 0.01, "1%+ of assets", dollars_first / assets_tot >= 0.001, "0.1-1%",
                     default = "under 0.1%")]
print(yr_d[, .N, by = .(first_family, dose)][order(first_family, dose)])                          ## LOOK -- how big is the money?
ES <- merge(ES, yr_d[, .(cu_number, dose)], by = "cu_number", all.x = TRUE)
dose_att <- rbindlist(lapply(c("under 0.1%", "0.1-1%", "1%+ of assets"), function(dz) {
  d <- ES[lid_any == 1L & (cohort == 10000L | dose %in% dz)]
  m <- tryCatch(feols(rural_cty ~ sunab(cohort, year, ref.p = -1) | cu_number + year, data = d, cluster = ~cu_number), error = function(e) NULL)
  if (is.null(m)) return(NULL); a <- summary(m, agg = "ATT")$coeftable
  data.table(dose = dz, supported = d[cohort < 10000L, uniqueN(cu_number)], estimate = round(a[1, 1], 3), se = round(a[1, 2], 3), p = signif(a[1, 4], 2)) }))
print(dose_att)                                                                                  ## LOOK -- does a bigger dose go with more rural reach?

## ---- 17.5  H1: funded vs unfunded CDRLF applicants -----------------------------------------
## The cleanest comparison: both groups applied, so both wanted to expand. Change from the year
## before the round to two years after, funded minus not funded, with round (year) effects.
if (!is.null(cdr) && any(cdr$awarded == 0L)) {
  ap <- cdr[!is.na(charter_number), .(awarded = max(awarded), category = category[1]), by = .(cu_number = charter_number, year)]
  ch <- function(v, k) { a <- yr[, .(cu_number, year, val = get(v))]
    merge(merge(ap, a[, .(cu_number, year = year + 1L, before = val)], by = c("cu_number", "year")),
          a[, .(cu_number, year = year - k, after = val)], by = c("cu_number", "year"))[, .(cu_number, year, awarded, category, d = after - before)] }
  app <- rbindlist(lapply(c(rural_cty = "rural_cty", g_members = "g_members"), function(v) {
    d <- ch(v, 2L); if (nrow(d) < 20L) return(NULL)
    m <- feols(d ~ awarded | year, data = d, cluster = ~cu_number)
    data.table(outcome = v, funded = d[awarded == 1L, .N], not_funded = d[awarded == 0L, .N],
               estimate = round(coef(m)["awarded"], 3), se = round(se(m)["awarded"], 3), p = signif(pvalue(m)["awarded"], 2)) }))
  print(app)                                                                                     ## LOOK -- funded minus unfunded applicants
  print(ch("rural_cty", 2L)[, .(applicants = .N, mean_change = round(mean(d, na.rm = TRUE), 2)), by = .(category, awarded)][order(category, -awarded)])   ## LOOK -- underserved outreach?
} else { cat("No unfunded applicants in cdrlf_awards.csv -- 17.5 skipped (ask CURE for the applicant list)\n"); app <- NULL }

## ---- 17.6  H2: new charters with and without early support ------------------------------------
nc_f <- file.path(OUT_DIR, "rq14", "rq14_B_new_charters.csv")
if (file.exists(nc_f)) {
  nc <- fread(nc_f)
  nc[, open_year := as.integer((first_rep - 1L) %/% 4L)]
  nc <- merge(nc, sup[, .(cu_number, year)], by = "cu_number", all.x = TRUE, allow.cartesian = TRUE)
  nc <- nc[, .(early_support = as.integer(any(!is.na(year) & year <= open_year[1] + 5L)),
               alive_5y = alive_5y[1], alive_10y = alive_10y[1], rural = as.integer(rural24[1] %in% 1L)), by = cu_number]
  nc[, cdfi_cert := as.integer(cu_number %in% cert_cu)]
  st17 <- nc[!is.na(alive_5y), .(start_ups = .N, still_open_5y_pct = round(100 * mean(alive_5y), 1)), by = .(early_support)]
  print(st17)                                                                                    ## LOOK -- H2 (descriptive; few cases)
  print(nc[rural == 1L, .(rural_start_ups = .N, with_early_support = sum(early_support), cdfi_now = sum(cdfi_cert))])   ## LOOK
} else { cat("rq14_B_new_charters.csv not found -- run rq14.R first\n"); st17 <- NULL }

## ---- 17.7  H3: recovery with and without support --------------------------------------------
ep_f <- file.path(OUT_DIR, "rq16", "rq16_difficulty_episodes.csv")
if (file.exists(ep_f)) {
  ep <- fread(ep_f)
  ep[, y0 := as.integer((t0 - 1L) %/% 4L)]
  s_win <- merge(ep[, .(cu_number, y0)], sup[, .(cu_number, year)], by = "cu_number", allow.cartesian = TRUE)[
             year >= y0 - 1L & year <= y0 + 2L, .(support_in_window = 1L), by = cu_number]
  ep <- merge(ep, s_win, by = "cu_number", all.x = TRUE)
  ep[, `:=`(support_in_window = fcoalesce(support_in_window, 0L), cdfi_cert = as.integer(cu_number %in% cert_cu),
            recovered = as.integer(status3 == "Recovered"))]
  rc17 <- ep[!is.na(status3), .(episodes = .N, recovered_pct = round(100 * mean(recovered), 1),
                                exited_pct = round(100 * mean(status3 == "Exited"), 1)), by = support_in_window]
  print(rc17)                                                                                    ## LOOK -- H3: recovery with / without support
  if (ep[!is.na(status3), sum(support_in_window)] >= 10L) {
    m17 <- feglm(recovered ~ support_in_window + c_memgrow + c_large + c_lid + c_undercap | year0, data = ep[!is.na(status3)],
                 family = binomial, cluster = ~cu_number)
    print(round(exp(coef(m17)), 2)); print(signif(pvalue(m17), 2))                                ## LOOK -- odds of recovery
  } else cat("Fewer than 10 supported episodes -- descriptive only\n")
} else { cat("rq16_difficulty_episodes.csv not found -- run rq16.R first\n"); rc17 <- NULL }

## ---- 17.8  slide numbers and files -------------------------------------------------------------
cat("\n==== RQ17 SLIDE NUMBERS ====\n")
print(tgt); print(att); print(dose_att)
if (!is.null(app)) print(app)
if (!is.null(st17)) print(st17)
if (!is.null(rc17)) print(rc17)
fwrite(ext, file.path(OUT17, "rq17_name_matches.csv"));      fwrite(sup, file.path(OUT17, "rq17_support_records.csv"))
fwrite(first_sup, file.path(OUT17, "rq17_first_support.csv")); fwrite(tgt, file.path(OUT17, "rq17_targeting.csv"))
fwrite(att, file.path(OUT17, "rq17_event_study_att.csv"));    fwrite(dose_att, file.path(OUT17, "rq17_dose.csv"))
if (exists("pre") && !is.null(pre)) fwrite(pre, file.path(OUT17, "rq17_pretrend.csv"))
if (!is.null(app))  fwrite(app,  file.path(OUT17, "rq17_applicants.csv"))
if (!is.null(st17)) fwrite(st17, file.path(OUT17, "rq17_startups.csv"))
if (!is.null(rc17)) fwrite(rc17, file.path(OUT17, "rq17_recovery.csv"))
cat("RQ17 files written to", OUT17, "\n")

## ---- 17.9  county file for the RQ17 maps (maps 30-31) ----------------------------------------
## One row per county: how many credit unions have an office there, how many of those are supported
## (CDFI Fund / ECIP award or CDFI-certified), the focus area, and award dollars to credit unions
## headquartered there. County counts from public sources only -- safe to share outside the network.
sup_cu  <- unique(c(first_sup$cu_number, cert_cu))
off_all <- unique(sites[qidx == QL & !is.na(fips), .(cu_number, fips)])
cty     <- off_all[, .(cu_any = uniqueN(cu_number), cu_supported = uniqueN(cu_number[cu_number %in% sup_cu])), by = fips]
hq      <- cr[qidx == QL, .(cu_number, fips)]
dol_cty <- merge(sup, hq, by = "cu_number")[, .(award_dollars_m = round(sum(amount, na.rm = TRUE) / 1e6, 2),
                                               cus_awarded = uniqueN(cu_number)), by = fips]
m17 <- merge(county[, .(fips, state, county_name, rural = rural24)], cty, by = "fips", all.x = TRUE)
m17 <- merge(m17, gap[, .(fips, focus_area)], by = "fips", all.x = TRUE)
m17 <- merge(m17, dol_cty, by = "fips", all.x = TRUE)
for (v in c("cu_any", "cu_supported", "cus_awarded", "award_dollars_m")) set(m17, which(is.na(m17[[v]])), v, 0)
print(m17[rural == 1L, .(counties = .N, any_office = sum(cu_any > 0), supported_office = sum(cu_supported > 0),
                         supported_only_cu = sum(cu_any == 1 & cu_supported == 1)), by = focus_area])   ## LOOK -- 97 and 0 as on the slides
fwrite(m17, file.path(OUT17, "rq17_map_counties.csv"))
cat("Map file written:", file.path(OUT17, "rq17_map_counties.csv"), "--", nrow(m17), "counties\n")       ## LOOK
