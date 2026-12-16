###############################################################################
# rq18.R  --  RQ18: Which policy tools would bring a credit union office to a
#             rural county that has none, at what cost, and would it last?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
# VERSION 3, 16 December 2026 (replaces rq18_2026-12-16.R and rq18_v2_2026-12-16.R)
#
# WHAT CHANGED SINCE THE FIRST RUN (the pass marks of THE CHECK did NOT change)
#   0. WHICH OFFICES COUNT. An office counts if its credit union is a federally insured
#      credit union (charter type 1 or 2) filing a Call Report that quarter, at EVERY
#      size. That list is now read straight from the panel file (block 18.0), the way
#      rq8.R reads it for new charters. The first run took it from cr, and cr is not
#      that list: it keeps only credit unions of $1 million or more, and only those
#      whose headquarters county could be classified. For counting offices both rules
#      do harm. A tiny credit union growing past $1 million looked like a first office,
#      and one slipping under it like a loss. And the cr used on 16 December was
#      missing about 100 credit unions for 2020Q2-2021Q1 (county code 0 in the panel),
#      so their offices vanished for a year and "opened" again: 29 counties losing
#      their only credit union in 2020 and 31 "first offices" in 2021, against 2 to 13
#      in every other year.
#   1. cr is still used for what is known about each credit union (assets, capital,
#      earnings). Block 18.0 compares cr with the list from the panel and STOPS if cr
#      is missing credit unions it should hold.
#   2. Block 18.3 now shows, year by year, how many first offices went to a county that
#      had an office less than two years before, and how many losses came back within
#      two years. Both should be few. They are counted and shown; nothing is removed.
#   3. Alaska: the two Chugach / Copper River areas are kept as the study's county list
#      has them, so the count of rural counties matches RQ9 (the first run lost both).
#   4. Population growth is no longer measured across the join between the two sets of
#      Census estimates (2019 to 2020). The two sets can differ a lot in very small
#      counties, which shows up as growth that never happened.
#   5. "Residents beyond 10 miles" now uses the same population as "residents".
#   6. Part 2: a one-time grant and yearly support are now costed on the same footing
#      (block 18.8). The first version counted ten years of yearly payments against a
#      grant paid in full, which made yearly support look about twice as cheap as it is.
#
# THE IDEA
#   Each year a few rural counties with no credit union office get their first
#   one, and a few counties with a single credit union lose it. Those real
#   decisions show (1) what makes a credit union open an office in an empty
#   county and (2) what makes an office stay. RQ18 fits those two rules to the
#   record, checks them on years they were NOT fitted on, and then asks "what
#   if": what if opening an office were cheaper, or running one were cheaper?
#
#   PART 1 (blocks 18.1 to 18.7) is evidence. It describes what happened.
#   PART 2 (blocks 18.8 and 18.9) is a what-if. It is scenario analysis for the
#   appendix, not a forecast. Every number in Part 2 rests on the conversion
#   settings in block 18.8, which are PLACEHOLDERS until you confirm them.
#
# THE FOUR PARTS OF THE QUESTION                                                  BLOCKS
#   (a) What makes a credit union open an office in a county that has none?       18.5, 18.6
#   (b) How far short does each unserved county fall, and what holds it back?     18.7
#   (c) Which tools reach the most residents for the money, and does it last?     18.8, 18.9
#   (d) Which counties can no tool reach?                                         18.9
#
# BLOCKS
#   18.0  set-up and settings (every choice you can change is here or in 18.8);
#         the list of credit unions that count, from the panel file; is cr complete?
#   18.1  counties: population, growth, distances between counties
#   18.2  offices: one snapshot a year; reconcile with RQ9
#   18.3  the county-by-year table: who gained a first office, who lost their last;
#         a check on counties that go out and come back
#   18.4  THE CHECK. Read this before anything after it. Fit on the early years,
#         predict where first offices opened in the later years.
#   18.5  the two rules on all years: what attracts an office, what keeps one,
#         and the gap between them
#   18.6  which credit union opens the first office (credit union and county pairs)
#   18.7  every unserved county today: its chances, its shortfall, its group
#   18.8  the what-if grid
#   18.9  best mix at each budget, how firm the answers are, counties no tool
#         reaches, slide numbers, files
#
# HOW THE WHAT-IF WORKS (blocks 18.8 and 18.9)
#   The record shows how much more likely a first office is in a larger county.
#   Money is turned into "extra residents": a grant, or a cheaper office, is worth
#   the same to a credit union as some number of extra residents in the county.
#   The two rules then say how the chance of an office opening, and of it staying,
#   changes. Each county is followed year by year for HORIZON years:
#       no office  --(opens, by the attract rule)-->  office
#       office     --(closes, by the keep rule)---->  no office
#   A one-time grant helps an office OPEN but not STAY. Lower running costs help both.
#   COST is counted over the life of each office opened in the first HORIZON years, in
#   today's dollars, for both tools. By the model's own conversion a grant and the yearly
#   support worth the same to the credit union then cost about the same, so Part 2 cannot
#   say one KIND of money is cheaper. What it can say is how big a push each county
#   needs, and where yearly support is needed because an office would not last.
#
# NOTES
#   - Office = headquarters or branch of a federally insured credit union (charter
#     type 1 or 2) of ANY size that files a Call Report that quarter. The office's
#     county comes from the branch file. ATMs are not offices. Banks are not counted
#     (version 2.0); if a table `banks_q` (fips, qidx, branches) is in the session it
#     is used as a control automatically.
#   - RQ9 counted offices of credit unions in cr ($1 million and over). Block 18.2
#     prints the counts both ways, so the difference the floor makes can be seen.
#   - One snapshot a year, in the same quarter as the latest data (today: 2013Q1,
#     2014Q1, ... 2026Q1), so the endpoints are RQ9's.
#   - An office missing for exactly one quarter and back the next is treated as a
#     reporting gap, not a closure.
#   - County population: Census estimates. 2010-2019 are built on the 2010 census and
#     2020-2024 on the 2020 census. The two sets do not join up exactly, so growth is
#     the average yearly change over the five-year window LEAVING OUT the step from
#     2019 to 2020.
#   - A "first office" counts only if the credit union was already in the data a
#     year earlier. A credit union that itself first appears (charter conversion,
#     new charter) is listed separately: its office is not an expansion decision.
#     New charters are too few to model (RQ8).
#   - Distance is straight-line, between county population centres (2020 census).
#     A credit union is "within reach" of a county if it has an office in a county
#     whose centre is within REACH_MILES.
#   - THE CHECK has two parts, with one pass mark: the later years must fall inside
#     the range that chance alone allows (95%).
#       NUMBER: the first offices that opened, against the number the rule expected.
#       PLACE:  the share of first offices that fell in the rule's top fifth of
#               counties, against the share the rule itself expected there.
#     Both ranges allow for year-to-year chance and for the rule having been fitted
#     on few first offices.
#     The 7 December plan proposed "within 25%" and "at least half in the top fifth".
#     Both are still printed, for information. They are not the pass marks because
#     they fail a correct rule too often when first offices are this few, and "half
#     in the top fifth" measures how predictable first offices are, not whether the
#     rule is right. In 30 test runs on made-up data with a known, stable rule and
#     about 45 first offices in the later years, "within 25%" failed the correct rule
#     5 times and "half in the top fifth" 15 times; the marks used here failed it once.
#     With so few first offices the check can only catch large misses. That is why
#     every count is quoted as a range. Change PASS_LEVEL in 18.0 BEFORE the first
#     run on real data, not after.
#   - Tables and fitted rules made here end in 18 (settings are in CAPITALS), so
#     running this does not disturb the RQ13, RQ14 or RQ17 objects in the session.
#     No variable is named `q` or `first_q`.
#
# LIMITS TO STATE WITH ANY RESULT
#   1. No tool tied to opening an office has been tried. The response to money is
#      inferred from the response to county size: a dollar from a grant is assumed
#      to count like a dollar from a larger market. RQ17 found awards NOT tied to
#      opening an office did not lead to entry.
#   2. County population is an imperfect measure of what a county is worth to a
#      credit union. To the extent it is a poor one, the rules UNDERSTATE how
#      strongly credit unions respond to money.
#   3. Counties that have an office differ from those that do not in ways the data
#      do not show. So the gap between "attract" and "keep" is an upper limit, and
#      a one-time push will do somewhat LESS than the tables say.
#   4. A credit union pushed into a county by a tool is a weaker fit than one that
#      chose the county, so "would it last" is on the optimistic side. Block 18.9
#      shows the answer with such offices closing two and three times as readily.
#   5. Credit unions only. Bank branches enter in version 2.0.
#
# METHOD (for the technical appendix)
#   Entry and exit thresholds: Bresnahan and Reiss (1991, J. Political Economy;
#   1994, Annales d'Economie et de Statistique). Comparing a subsidy to the cost of
#   entry with a subsidy to running costs in underserved markets: Dunne, Klimek,
#   Roberts and Xu (2013, RAND J. Economics).
#
# REQUIRES  M0_setup.R (PANEL_FILE), 2_rural_counties.R, 3_callreport.R (cr) and maps.R
#           through its base-geometry block (sites, county, dl, CACHE_DIR, OUT_DIR,
#           CODE_DIR): the same set-up as RQ13, RQ14 and RQ17.
#           In CACHE_DIR, already saved for RQ13 and RQ14: CenPop2020_Mean_CO.txt,
#           co-est2019-alldata.csv, co-est2024-alldata.csv.
#           Optional: output/rq9/rq9_county_distance.csv (residents beyond 10 miles),
#           output/rq11_12_support/focus_counties.csv (focus areas), banks_q.
#           Packages: data.table, fixest, haven (to read the panel file).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run maps.R through its base-geometry block first" =
            exists("cr") && exists("sites") && exists("county") && exists("dl") && exists("CACHE_DIR"))
stopifnot("PANEL_FILE (the Call Report panel file; M0_setup.R sets it) is not in this session, or the file is not there" =
            exists("PANEL_FILE") && file.exists(PANEL_FILE))
stopifnot("package haven is needed to read the panel file" = requireNamespace("haven", quietly = TRUE))
if (!exists("assert_universe")) source(file.path(CODE_DIR, "universe.R"))
setDT(cr); setDT(sites); setDT(county)
assert_universe(cr, "rq18.R")
OUT18 <- file.path(OUT_DIR, "rq18"); dir.create(OUT18, recursive = TRUE, showWarnings = FALSE)
lab  <- function(x) sprintf("%dQ%d", (x - 1L) %/% 4L, (x - 1L) %% 4L + 1L)
TERR <- c("60", "66", "69", "72", "78")

## ---- 18.0  settings ---------------------------------------------------------------------------
## Written down BEFORE looking at results. Change them here, not further down.
QSTART       <- 2012L * 4L + 2L   # office data complete from 2012Q2 (RQ10)
QEND         <- as.integer(max(cr$qidx))
SPLIT_YEAR   <- 2019L             # the check fits on snapshots before this year and predicts from this year on
REACH_MILES  <- 50                # "within reach": the credit union has an office in a county whose centre is this close
HORIZON      <- 10L               # years ahead, for chances and for the what-if
KEEP_YEARS   <- 5L                # "would it last" is judged this many years after opening
GAIN_LINE    <- 0.50              # "likely to get an office on its own": chance within HORIZON years at or above this
KEEP_LINE    <- 0.75              # "an office would last": chance of still being there after KEEP_YEARS at or above this
NO_TOOL_LINE <- 0.25              # "no tool reaches it": chance of an office at the end stays below this under every policy tried
PASS_LEVEL   <- 0.95              # the check passes if the later years fall inside the range chance alone allows, at this level
MAX_CR_GAP   <- 20L               # stop if, in any quarter, cr is short of this many more credit unions than in a typical quarter
RETURN_QTRS  <- 8L                # two years: used only to COUNT counties that go out and come back (block 18.3); nothing is removed
SNAPS <- as.integer(rev(seq(QEND, QSTART, by = -4L)))       # one snapshot a year, same quarter as the latest data
cat("Snapshots:", lab(SNAPS[1]), "to", lab(QEND), "|", length(SNAPS), "snapshots,", length(SNAPS) - 1L, "yearly steps\n")   ## LOOK -- 2013Q1 to 2026Q1, 14 and 13
cat("Fields in cr that a later version can use:",
    paste(grep("mbl|part723|^tom|networth_tot|opex|^exp_", names(cr), value = TRUE, ignore.case = TRUE), collapse = ", "), "\n")   ## LOOK -- send me this line

## WHICH CREDIT UNIONS COUNT, QUARTER BY QUARTER: the study universe at EVERY size, straight from the panel file.
## (universe.R: charter types 1 and 2, from 2010, no asset floor.) Allow a minute or two: the panel file is large.
UNI_TYPES18 <- if (exists("UNIVERSE") && !is.null(UNIVERSE$charter_types)) UNIVERSE$charter_types else c(1L, 2L)
UNI_YEAR18  <- if (exists("UNIVERSE") && !is.null(UNIVERSE$first_year))    UNIVERSE$first_year    else 2010L
need18 <- c("cu_number", "year", "quarter", "cu_type", "assets_tot")
hdr18  <- names(haven::read_dta(PANEL_FILE, n_max = 0))
stopifnot("the panel file lacks one of: cu_number, year, quarter, cu_type, assets_tot" = all(need18 %in% hdr18))
uni18 <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(need18))))
uni18[, `:=`(cu_number = as.numeric(cu_number), qidx = as.integer(year) * 4L + as.integer(quarter),
             cu_type = suppressWarnings(as.integer(as.character(cu_type))), assets_tot = as.numeric(assets_tot))]
uni18 <- unique(uni18[cu_type %in% UNI_TYPES18 & year >= UNI_YEAR18 & !is.na(assets_tot) & qidx <= QEND, .(cu_number, qidx, assets_tot)],
                by = c("cu_number", "qidx"))                          # one row per credit union and quarter
cat("Credit unions that count (charter types", paste(UNI_TYPES18, collapse = " and "), "| every size):", uni18[qidx == QEND, .N], "in", lab(QEND),
    "| at the end of 2019:", uni18[qidx == 2019L * 4L + 4L, .N], "\n")   ## LOOK -- NCUA's published count of federally insured credit unions for 2019Q4 is 5,236

## IS cr COMPLETE? cr should hold every credit union on that list that is at or over cr's own size floor.
## If it is short in some quarters, credit unions were dropped on the way (known cause: county code 0 in the panel
## for about 100 credit unions in 2020Q2-2021Q1, which 3_callreport.R fills; an older cr loaded afterwards brings
## the hole back). The office counts below no longer use cr, but the facts about each credit union (18.6) do,
## and so does every other script run in this session.
cr_min18   <- cr[, min(assets_tot, na.rm = TRUE)]
CR_FLOOR18 <- if (cr_min18 >= 1e6) 1e6 else 0                         # cr's size floor: $1 million, or none
cat("Smallest credit union in cr: $", format(round(cr_min18), big.mark = ","), "->",
    if (CR_FLOOR18 > 0) "cr holds only credit unions of $1 million or more" else "cr holds every size", "\n")   ## LOOK
cuq18  <- unique(cr[, .(cu_number = as.numeric(cu_number), qidx = as.integer(qidx))])
hole18 <- uni18[qidx >= QSTART & assets_tot >= CR_FLOOR18][!cuq18, on = .(cu_number, qidx)]       # should be in cr, and is not
hole_q18 <- merge(data.table(qidx = QSTART:QEND), hole18[, .(missing_from_cr = .N), by = qidx], by = "qidx", all.x = TRUE)
hole_q18[is.na(missing_from_cr), missing_from_cr := 0L]
hole_q18 <- merge(hole_q18, uni18[, .(every_size = .N, under_1m = sum(assets_tot < 1e6)), by = qidx], by = "qidx")
hole_q18 <- merge(hole_q18, cuq18[, .(in_cr = .N), by = qidx], by = "qidx", all.x = TRUE)[order(qidx)][, quarter := lab(qidx)]
typical18 <- as.numeric(median(hole_q18$missing_from_cr))
print(hole_q18[qidx %in% SNAPS | missing_from_cr > typical18 + MAX_CR_GAP, .(quarter, every_size, under_1m, in_cr, missing_from_cr)])
            ## LOOK -- the yearly snapshots, plus any quarter where cr is short. every_size = the list used here; in_cr = what RQ9 counted with.
            ##         missing_from_cr should be about the same small number in every row.
cat("cr is short of", typical18, "credit unions in a typical quarter and of", max(hole_q18$missing_from_cr), "in its worst quarter",
    if (max(hole_q18$missing_from_cr) > 0) paste0("(", hole_q18[which.max(missing_from_cr), quarter], ")") else "", "\n")   ## LOOK -- the two numbers should be close
if (max(hole_q18$missing_from_cr) > typical18 + MAX_CR_GAP)
  stop("cr has a hole: in ", hole_q18[which.max(missing_from_cr), quarter], " it is missing ", max(hole_q18$missing_from_cr),
       " credit unions that file a Call Report and are over its size floor (", typical18, " in a typical quarter). ",
       "Rebuild cr with the 3_callreport.R that fills county code 0, make sure nothing loads an older cr afterwards, ",
       "and start rq18 again from the top.", call. = FALSE)

## five small helpers
## usable18: from a list of variable names, keep those that exist and vary. A yes/no variable must also have
##           at least 5 cases with the outcome and 5 without on each side, or its effect cannot be measured.
usable18 <- function(vars, d, y, rule) {
  ok <- vapply(vars, function(v) {
    if (!v %in% names(d)) return(FALSE)
    x <- d[[v]]; has <- !is.na(x)
    if (uniqueN(x[has]) < 2L) return(FALSE)
    if (all(x[has] %in% c(0, 1))) return(all(table(factor(x[has], 0:1), factor(d[[y]][has], 0:1)) >= 5L))
    TRUE
  }, logical(1))
  if (any(!ok)) cat("  left out of the", rule, "(missing, constant, or too few cases on one side):", paste(vars[!ok], collapse = ", "), "\n")
  vars[ok]
}
## show18: a fitted rule as odds ratios with a 95% range (above 1 = more likely)
show18 <- function(m, what) {
  b <- coef(m); s <- se(m)
  data.table(rule = what, term = names(b), odds_ratio = round(exp(b), 3), low95 = round(exp(b - 1.96 * s), 3),
             high95 = round(exp(b + 1.96 * s), 3), p = signif(pvalue(m), 2))[term != "(Intercept)"]
}
## versions18: 2,000 plausible versions of a fitted rule. A rule fitted on few cases is not known exactly;
##             these are rules the same data could equally well have produced. (MASS ships with R.)
versions18 <- function(m) { set.seed(18); MASS::mvrnorm(2000, coef(m), vcov(m)) }
## chances18: the yearly chance for every row of d under every version (rows = versions, columns = rows of d)
chances18 <- function(ver, m, d) plogis(ver %*% t(cbind(1, as.matrix(d[, names(coef(m))[-1], with = FALSE]))))
LIMITS18 <- c((1 - PASS_LEVEL) / 2, 1 - (1 - PASS_LEVEL) / 2)         # the two ends of the range chance allows
## walk18: follow every county year by year for HORIZON years.
##   open_yr  = yearly chance a county without an office gets one
##   close_yr = yearly chance a county with an office loses it
##   returns the chance each county has an office at the end, and the openings and office-years expected on the way
##   (opened = expected openings county by county; openings = their total)
walk18 <- function(open_yr, close_yr) {
  has <- rep(0, length(open_yr)); opened <- rep(0, length(open_yr)); office_years <- 0
  for (yr in seq_len(HORIZON)) {
    opens_now <- (1 - has) * open_yr                                  # counties without an office that get one this year
    has <- has * (1 - close_yr) + opens_now
    opened <- opened + opens_now; office_years <- office_years + has
  }
  list(has = has, opened = opened, openings = sum(opened), office_years = sum(office_years))
}

###############################################################################
# PART 1: THE EVIDENCE
###############################################################################

## ---- 18.1  counties: population, growth, distances --------------------------------------------
## (a) 2020 census: each county's population and its population centre
co_file18 <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
                file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cen18 <- fread(co_file18, colClasses = "character", showProgress = FALSE)
cen18 <- cen18[, .(fips = paste0(STATEFP, COUNTYFP), pop20 = as.numeric(POPULATION),
                   lat = as.numeric(LATITUDE), lon = as.numeric(LONGITUDE))]
## ALASKA. Valdez-Cordova (02261) was split in 2019 into Chugach (02063) and Copper River (02066). The 2020 census has
## the two new areas. We follow the study's county list: if it has the two new areas they stay two (and anything still
## coded 02261 goes to Chugach, as in FIPS_FIX); if it has the single old area, the two are folded back into it.
AK_NEW18 <- c("02063", "02066"); AK_OLD18 <- "02261"
FOLD_AK18 <- AK_OLD18 %in% county$fips && !any(AK_NEW18 %in% county$fips)
cat("Alaska:", if (FOLD_AK18) "the county list has the old single area (02261): the two new areas are folded into it"
               else "the county list has the two new areas (02063, 02066): kept as two", "\n")       ## LOOK
ak_share18 <- cen18[fips %in% AK_NEW18, .(fips, share = pop20 / sum(pop20))]                          # each new area's share of the people, 2020
if (FOLD_AK18) cen18[fips %in% AK_NEW18, fips := AK_OLD18]
cen18 <- cen18[!substr(fips, 1, 2) %in% TERR,
               .(lat = sum(lat * pop20) / sum(pop20), lon = sum(lon * pop20) / sum(pop20), pop20 = sum(pop20)), by = fips]
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
rural18 <- rural_f[rural_f %in% cen18$fips]                           # rural counties we can place on the map
cat("Counties with a population centre:", nrow(cen18), "| rural counties:", length(rural_f),
    "| rural counties not in the census file:", paste(c(length(rural_f) - length(rural18), setdiff(rural_f, cen18$fips)), collapse = " "), "\n")   ## LOOK -- about 3,143 / 1,556 / 0

## (b) population by year (Census estimates), for population and five-year growth at each snapshot
rd_pop18 <- function(f) {
  x <- fread(f, colClasses = "character", encoding = "Latin-1", showProgress = FALSE)[as.integer(SUMLEV) == 50L]
  x[, fips := sprintf("%02d%03d", as.integer(STATE), as.integer(COUNTY))]
  pc <- grep("^POPESTIMATE[0-9]{4}$", names(x), value = TRUE)
  m <- melt(x[, c("fips", pc), with = FALSE], id.vars = "fips", variable.factor = FALSE)
  m[, .(fips, year = as.integer(sub("POPESTIMATE", "", variable)), pop = as.numeric(value))]
}
pf18 <- file.path(CACHE_DIR, c("co-est2019-alldata.csv", "co-est2024-alldata.csv"))
stopifnot("county population files missing from CACHE_DIR (rq14_growth.R downloads them)" = all(file.exists(pf18)))
JOIN_YEAR18 <- 2020L                                                  # first year of the estimates built on the 2020 census
pop18 <- rbind(rd_pop18(pf18[1])[year < JOIN_YEAR18 & year >= 2010L], rd_pop18(pf18[2])[year >= JOIN_YEAR18])
if (FOLD_AK18) pop18[fips %in% AK_NEW18, fips := AK_OLD18] else if (nrow(ak_share18) == 2L && pop18[fips == AK_OLD18, .N] > 0L) {
  ## before 2020 the two Alaska areas were one: share its population between them in the 2020 proportions
  ak_old18 <- pop18[fips == AK_OLD18]
  pop18 <- rbind(pop18[fips != AK_OLD18],
                 rbindlist(lapply(seq_len(nrow(ak_share18)), function(i) ak_old18[, .(fips = ak_share18$fips[i], year, pop = pop * ak_share18$share[i])])))
}
if (exists("FIPS_FIX")) pop18[as.data.table(FIPS_FIX)[!old %in% c(AK_OLD18, AK_NEW18)], on = .(fips = old), fips := i.new]   # other retired county codes
pop18 <- pop18[, .(pop = sum(pop)), by = .(fips, year)]
YEAR0_18 <- min(pop18$year); YEAR1_18 <- max(pop18$year)
cat("Population by year:", YEAR0_18, "to", YEAR1_18, "\n")                                                     ## LOOK -- 2010 to 2024

## each snapshot uses the latest population estimate before it, and growth over the five years to then
## (fewer years at the start of the series: the 2013 snapshot uses 2010 to 2012)
snap18 <- data.table(qidx = SNAPS, snap_year = (SNAPS - 1L) %/% 4L)
snap18[, pop_year := pmin(snap_year - 1L, YEAR1_18)]
snap18[, base_year := pmax(pop_year - 5L, YEAR0_18)]
print(snap18)                                                                                        ## LOOK -- which population years each snapshot uses
popsnap18 <- merge(CJ(fips = rural18, qidx = SNAPS), snap18, by = "qidx")
popsnap18 <- merge(popsnap18, pop18[, .(fips, pop_year = year, pop)], by = c("fips", "pop_year"), all.x = TRUE)
popsnap18 <- merge(popsnap18, pop18[, .(fips, base_year = year, pop_base = pop)], by = c("fips", "base_year"), all.x = TRUE)
## GROWTH, % a year. The estimates to 2019 and the estimates from 2020 are two separate sets that do not join up exactly.
## When the five-year window runs across the join, the step from 2019 to 2020 is left out:
##   growth = (change from the base year to 2019)  times  (change from 2020 to the latest year),  per year over the years counted.
popsnap18 <- merge(popsnap18, pop18[year == JOIN_YEAR18 - 1L, .(fips, pop_before_join = pop)], by = "fips", all.x = TRUE)
popsnap18 <- merge(popsnap18, pop18[year == JOIN_YEAR18,      .(fips, pop_after_join  = pop)], by = "fips", all.x = TRUE)
popsnap18[, across_join := base_year < JOIN_YEAR18 & pop_year >= JOIN_YEAR18]
popsnap18[, pop_growth := fifelse(across_join,
                                  100 * (((pop_before_join / pop_base) * (pop / pop_after_join))^(1 / (pop_year - base_year - 1L)) - 1),
                                  100 * ((pop / pop_base)^(1 / (pop_year - base_year)) - 1))]
cat("Rural counties with no population estimate:", popsnap18[is.na(pop) | is.na(pop_growth), uniqueN(fips)], "\n")   ## LOOK -- 0
print(popsnap18[, .(county_years = .N, median_growth = round(median(pop_growth, na.rm = TRUE), 2), lowest = round(min(pop_growth, na.rm = TRUE), 1),
                    highest = round(max(pop_growth, na.rm = TRUE), 1), beyond_5pct_a_year = sum(abs(pop_growth) > 5, na.rm = TRUE)),
                by = .(window = fifelse(across_join, "runs across the 2019-2020 join", "inside one set of estimates"))])   ## LOOK -- the two rows should look alike

## (c) straight-line miles from every rural county to every county (population centre to population centre)
hav18 <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 3958.8 * asin(pmin(1, sqrt(a)))
}
RC18 <- cen18[fips %in% rural18]
DIST18 <- outer(seq_len(nrow(RC18)), seq_len(nrow(cen18)),
                function(i, j) hav18(RC18$lat[i], RC18$lon[i], cen18$lat[j], cen18$lon[j]))
dimnames(DIST18) <- list(RC18$fips, cen18$fips)
idx18 <- which(DIST18 <= REACH_MILES, arr.ind = TRUE)
NEAR18 <- data.table(fips = rownames(DIST18)[idx18[, 1]], nfips = colnames(DIST18)[idx18[, 2]], miles = DIST18[idx18])
cat("Counties within", REACH_MILES, "miles of a rural county, its own included: median",
    NEAR18[, .N, by = fips][, as.numeric(median(N))], "\n")                                          ## LOOK

## ---- 18.2  offices: one snapshot a year; reconcile with RQ9 -------------------------------------
## an office counts if its credit union is on the list from the panel (uni18) that quarter: every size
in_q18 <- uni18[qidx >= QSTART, .(cu_number, qidx)]
off18  <- sites[in_q18, on = .(cu_number, qidx), nomatch = 0L]
if (FOLD_AK18) off18[fips %in% AK_NEW18, fips := AK_OLD18] else off18[fips == AK_OLD18, fips := AK_NEW18[1]]   # Alaska, as in the county list
cat("Office rows left out (no county, or a county outside the 50 states and DC):", off18[is.na(fips) | !fips %in% cen18$fips, .N],
    "of", nrow(off18), "\n")                                                                         ## LOOK -- a small share
off18  <- off18[!is.na(fips) & fips %in% cen18$fips]
if (!"main_office" %in% names(off18)) off18[, main_office := NA]
## one row per credit union, county and quarter; hq_here = its headquarters is in that county
pres18 <- off18[, .(hq_here = any(main_office %in% TRUE)), by = .(cu_number, fips, qidx)]
pres18[, qidx := as.integer(qidx)]

## RECONCILE WITH RQ9 (raw data, before any gap is filled), counted two ways:
##   row 1  as RQ9 counted: offices of credit unions in cr. This row must match RQ9.
##   row 2  every size: what this script uses. The gap between the rows is what cr's size floor does to the counts.
recon_row18 <- function(counted, then_fips, now_fips) {
  d <- data.table(office_then = rural18 %in% then_fips, office_now = rural18 %in% now_fips)
  d[, .(counted = counted, rural_counties = .N, office_then = sum(office_then), office_now = sum(office_now),
        gained_first = sum(!office_then & office_now), lost_last = sum(office_then & !office_now), no_office_now = sum(!office_now))]
}
off_cr18 <- sites[cuq18[qidx %in% c(SNAPS[1], QEND)], on = .(cu_number, qidx), nomatch = 0L]      # the two end dates, credit unions in cr only
if (FOLD_AK18) off_cr18[fips %in% AK_NEW18, fips := AK_OLD18] else off_cr18[fips == AK_OLD18, fips := AK_NEW18[1]]
recon18_tab <- rbind(
  recon_row18(if (CR_FLOOR18 > 0) "as RQ9 counted (cr: $1m and over)" else "as RQ9 counted (cr)",
              off_cr18[qidx == SNAPS[1], fips], off_cr18[qidx == QEND, fips]),
  recon_row18("every size (used here)", pres18[qidx == SNAPS[1], fips], pres18[qidx == QEND, fips]))
print(recon18_tab)                 ## LOOK -- row 1 must match RQ9: 1,556 counties / 763 then / 796 now / 76 gained / 43 lost / 760 with none

## an office missing for exactly one quarter and back the next = a reporting gap: fill it
setorder(pres18, cu_number, fips, qidx)
pres18[, next_q18 := shift(qidx, -1L), by = .(cu_number, fips)]
gaps18 <- pres18[!is.na(next_q18) & next_q18 - qidx == 2L, .(cu_number, fips, qidx = qidx + 1L, hq_here)]
cat("One-quarter reporting gaps filled:", nrow(gaps18), "of", nrow(pres18), "credit union, county and quarter rows\n")   ## LOOK -- a small share
pres18 <- rbind(pres18[, .(cu_number, fips, qidx, hq_here)], gaps18)
ps18 <- pres18[qidx %in% SNAPS]                                       # presence at the yearly snapshots

## offices of credit unions NOT on the list (privately insured, charter type 3): the county is "unserved" by our
## definition, but it is not empty
oth18 <- unique(sites[!in_q18, on = .(cu_number, qidx)][qidx %in% SNAPS & !is.na(fips), .(fips, qidx = as.integer(qidx))])
if (FOLD_AK18) oth18[fips %in% AK_NEW18, fips := AK_OLD18] else oth18[fips == AK_OLD18, fips := AK_NEW18[1]]
oth18 <- unique(oth18)[, other_office := 1L]

## ---- 18.3  the county-by-year table ---------------------------------------------------------------
cty18 <- CJ(fips = rural18, qidx = SNAPS)
cty18 <- merge(cty18, ps18[, .(providers = uniqueN(cu_number), local_hq = as.integer(any(hq_here))), by = .(fips, qidx)],
               by = c("fips", "qidx"), all.x = TRUE)
cty18[is.na(providers), `:=`(providers = 0L, local_hq = 0L)]
cty18 <- merge(cty18, oth18, by = c("fips", "qidx"), all.x = TRUE)
cty18[is.na(other_office), other_office := 0L]
cty18 <- merge(cty18, popsnap18[, .(fips, qidx, snap_year, pop, pop_growth)], by = c("fips", "qidx"))

## for each snapshot: (1) miles to the nearest county that has a credit union office,
##                    (2) the credit unions within reach of each rural county (these are the candidates)
near_l18 <- vector("list", length(SNAPS)); cand_l18 <- vector("list", length(SNAPS))
for (i in seq_along(SNAPS)) {
  snap_i18 <- SNAPS[i]
  here18 <- ps18[qidx == snap_i18, .(nfips = fips, cu_number)]                 # who has an office where, at this snapshot
  has_office18 <- colnames(DIST18) %in% here18$nfips
  near_l18[[i]] <- data.table(fips = rownames(DIST18), qidx = snap_i18,
                              miles_office = apply(DIST18[, has_office18, drop = FALSE], 1, min))
  reach_i18 <- merge(NEAR18, here18, by = "nfips", allow.cartesian = TRUE)
  cand_l18[[i]] <- reach_i18[, .(miles = min(miles)), by = .(fips, cu_number)][, qidx := snap_i18]
}
cand18 <- rbindlist(cand_l18)                                         # credit union x county x snapshot, within reach
cty18 <- merge(cty18, rbindlist(near_l18), by = c("fips", "qidx"))
cty18 <- merge(cty18, cand18[, .(in_reach = .N), by = .(fips, qidx)], by = c("fips", "qidx"), all.x = TRUE)
cty18[is.na(in_reach), in_reach := 0L]
cty18[, others_in_reach := in_reach - providers]                      # credit unions within reach, not counting its own

## bank branches, if the bank table is in the session (version 2.0); otherwise credit unions only
if (exists("banks_q") && all(c("fips", "qidx", "branches") %in% names(banks_q))) {
  bk18 <- as.data.table(banks_q)[, .(fips, qidx = as.integer(qidx), bank_branches = as.numeric(branches))]
  cty18[, bank_branches := bk18[cty18, on = .(fips, qidx), roll = TRUE, x.bank_branches]]   # latest bank count at or before the snapshot
  cty18[is.na(bank_branches), bank_branches := 0]
  cat("Bank branches attached from banks_q\n")                                                       ## LOOK
} else {
  cty18[, bank_branches := NA_real_]
  cat("No bank table (banks_q) in this session: the rules are credit unions only (version 1.0)\n")   ## LOOK
}

## what happened by the next snapshot
setorder(cty18, fips, qidx)
cty18[, providers_next := shift(providers, -1L), by = fips]
cty18[, served := providers > 0L]
cty18[, spell18 := rleid(served), by = fips]                          # a new number each time a county's status changes
cty18[, spell_start := min(qidx), by = .(fips, spell18)]
## new_office: the county has an office now, we SAW it begin, and that was within the last KEEP_YEARS
cty18[, new_office := as.integer(served & spell_start > SNAPS[1] & qidx - spell_start < 4L * KEEP_YEARS)]

## who opened each first office?
first_cu18 <- uni18[, .(cu_first = as.integer(min(qidx))), by = cu_number]      # first quarter on the list (every size)
gain18 <- cty18[providers == 0L & providers_next > 0L, .(fips, qidx, next_s = qidx + 4L)]
ent18 <- merge(gain18, ps18[, .(fips, next_s = qidx, cu_number, hq_here)], by = c("fips", "next_s"))
ent18 <- merge(ent18, first_cu18, by = "cu_number", all.x = TRUE)
ent18[, existing := cu_first <= qidx - 4L]                            # in the data at least a year before the starting snapshot
ent18 <- merge(ent18, cand18, by = c("fips", "cu_number", "qidx"), all.x = TRUE)   # miles is filled if it was within reach at the start
how18 <- ent18[, .(by_existing = any(existing), from_reach = any(existing & !is.na(miles))), by = .(fips, qidx)]
cty18 <- merge(cty18, how18, by = c("fips", "qidx"), all.x = TRUE)
cty18[, gain := as.integer(providers == 0L & providers_next > 0L)]

## the two outcomes the rules explain
##   y_gain: the county had no office; did an EXISTING credit union open one by the next snapshot?
##           (a first office opened only by a credit union new to the data is set aside: NA)
##   y_loss: the county had exactly one credit union; did it have none by the next snapshot?
cty18[, y_gain := NA_integer_]
cty18[providers == 0L & !is.na(providers_next), y_gain := as.integer(gain == 1L & by_existing %in% TRUE)]
cty18[gain == 1L & !(by_existing %in% TRUE), y_gain := NA_integer_]
cty18[, y_loss := NA_integer_]
cty18[providers == 1L & !is.na(providers_next), y_loss := as.integer(providers_next == 0L)]

## A CHECK ON THE EVENTS (nothing is removed; this only counts).
## A real first office goes to a county that has had none for a while, and a real loss does not come back.
##   had_office_recently: the county gets a "first office", but it had an office less than RETURN_QTRS quarters before
##   back_soon:           the county "loses" its only credit union, but has an office again within RETURN_QTRS quarters
## A few of each are normal (an office closes, another credit union opens). Many in ONE year means offices are dropping
## out of the data and coming back.
ctyq18 <- unique(pres18[fips %in% rural18, .(fips, office_qtr = as.integer(qidx))])        # rural county and quarter with an office
gb18 <- merge(cty18[y_gain %in% 1L, .(fips, qidx)], ctyq18, by = "fips", allow.cartesian = TRUE)[office_qtr < qidx][
  order(office_qtr), .(last_office_qtr = office_qtr[.N]), by = .(fips, qidx)]
lb18 <- merge(cty18[y_loss %in% 1L, .(fips, qidx)], ctyq18, by = "fips", allow.cartesian = TRUE)[office_qtr > qidx + 4L][
  order(office_qtr), .(next_office_qtr = office_qtr[1L]), by = .(fips, qidx)]
cty18 <- merge(cty18, gb18, by = c("fips", "qidx"), all.x = TRUE)
cty18 <- merge(cty18, lb18, by = c("fips", "qidx"), all.x = TRUE)
cty18[, had_office_recently := as.integer(y_gain %in% 1L & !is.na(last_office_qtr) & qidx - last_office_qtr <= RETURN_QTRS)]
cty18[, back_soon           := as.integer(y_loss %in% 1L & !is.na(next_office_qtr) & next_office_qtr - (qidx + 4L) <= RETURN_QTRS)]
setorder(cty18, fips, qidx)

events18 <- cty18[!is.na(providers_next),
                  .(first_offices = sum(gain), by_existing_cu = sum(gain == 1L & by_existing %in% TRUE),
                    of_which_from_within_reach = sum(gain == 1L & from_reach %in% TRUE),
                    by_cu_new_to_data = sum(gain == 1L & !(by_existing %in% TRUE)),
                    lost_only_cu = sum(y_loss, na.rm = TRUE),
                    lost_from_two_or_more = sum(providers >= 2L & providers_next == 0L))]
print(events18)                    ## LOOK -- yearly steps added up; first offices at least RQ9's 76 (a county can gain, lose and gain again)
print(cty18[!is.na(providers_next), .(no_office_at_start = sum(providers == 0L), first_offices = sum(y_gain, na.rm = TRUE),
                                      had_office_under_2yrs_before = sum(had_office_recently),
                                      one_cu_at_start = sum(providers == 1L), lost_it = sum(y_loss, na.rm = TRUE),
                                      office_back_within_2yrs = sum(back_soon)),
            by = .(year_from = snap_year)][order(year_from)])
            ## LOOK -- steady from year to year? No year should stand far above the others (the first run had 29 lost in 2020, 31 gained in 2021).
            ##         "had_office_under_2yrs_before" and "office_back_within_2yrs" should be a few a year at most.
cat("First offices:", cty18[, sum(y_gain, na.rm = TRUE)], "| of which the county had an office less than two years before:", cty18[, sum(had_office_recently)],
    "| Lost:", cty18[, sum(y_loss, na.rm = TRUE)], "| of which an office is back within two years:", cty18[, sum(back_soon)], "\n")   ## LOOK -- send me this line
if (cty18[, max(c(tapply(had_office_recently, snap_year, sum), tapply(back_soon, snap_year, sum)))] >= 10L)
  cat("*** In at least one year, 10 or more counties went out and came back. That is a data problem, not credit unions opening and\n",
      "   closing offices. STOP here, send me the table above, and run rq18_diagnose.R: it shows which file is losing them.\n")
print(cty18[providers == 0L & !is.na(y_gain), .(county_years = .N, first_office_pct_a_year = round(100 * mean(y_gain), 2)),
            by = .(office_of_cu_outside_universe = other_office)])                                   ## LOOK -- few rows with 1 expected

## the variables the rules use
cty18[, `:=`(log_pop     = log(pop),
             log_miles   = log1p(miles_office),                        # miles to the nearest county with an office
             log_reach   = log1p(others_in_reach),                     # other credit unions within reach
             log_banks   = log1p(bank_branches),
             branch_only = as.integer(providers > 0L & local_hq == 0L))]   # served only by branches of outside credit unions
A18 <- cty18[!is.na(y_gain) & !is.na(log_pop) & !is.na(pop_growth)]    # county-years with no office at the start
K18 <- cty18[!is.na(y_loss) & !is.na(log_pop) & !is.na(pop_growth)]    # county-years with exactly one credit union at the start
XA_ALL <- c("log_pop", "pop_growth", "log_miles", "log_reach", "other_office", "log_banks")
XK_ALL <- c("log_pop", "pop_growth", "log_reach", "new_office", "branch_only", "other_office", "log_banks")
cat("Attract sample:", nrow(A18), "county-years,", sum(A18$y_gain), "first offices |",
    "Keep sample:", nrow(K18), "county-years,", sum(K18$y_loss), "lost\n")                             ## LOOK

## ---- 18.4  THE CHECK: fit on the early years, predict the later years ---------------------------
## If this does not pass, use the rest to RANK tools only. Do not quote counts of counties, residents or dollars.
tr18 <- A18[snap_year <  SPLIT_YEAR]
te18 <- A18[snap_year >= SPLIT_YEAR]
XG18 <- usable18(XA_ALL, tr18, "y_gain", "attract rule fitted on the early years")
m18_gate <- feglm(as.formula(paste("y_gain ~", paste(XG18, collapse = " + "))), data = tr18,
                  family = binomial(), cluster = ~fips, notes = FALSE)
te18[, p_hat := predict(m18_gate, newdata = te18, type = "response")]
cat("Fitted on", lab(min(tr18$qidx)), "to", lab(max(tr18$qidx) + 4L), ":", nrow(tr18), "county-years,", sum(tr18$y_gain), "first offices\n")   ## LOOK
cat("Tested on", lab(min(te18$qidx)), "to", lab(max(te18$qidx) + 4L), ":", nrow(te18), "county-years,", sum(te18$y_gain), "first offices\n")   ## LOOK

## Both ranges below allow for two things: year-to-year chance, and the rule having been fitted on few first offices.
ver18 <- versions18(m18_gate)
## check 1, the NUMBER: the first offices that opened in the later years, against the range the rule could have produced
g18_pred  <- sum(te18$p_hat); g18_act <- sum(te18$y_gain)
g18_range <- quantile(rpois(2000, rowSums(chances18(ver18, m18_gate, te18))), LIMITS18)
## check 2, the PLACE: rank the unserved counties by their predicted chance on the first test snapshot (nothing later is used).
## The rule expects a certain share of the first offices to fall in its top fifth of counties. Did about that share fall there?
n_test18 <- uniqueN(te18$snap_year)
split18 <- te18[snap_year == min(snap_year)]
split18[, `:=`(chance    = 1 - (1 - p_hat)^n_test18,                   # predicted chance of a first office over the whole test period
               top_fifth = p_hat >= quantile(p_hat, 0.8),
               gained    = fips %in% te18[y_gain == 1L, fips])]
n_gained18    <- split18[gained == TRUE, .N]
g18_place_exp <- split18[, sum(chance[top_fifth]) / sum(chance)]       # share the rule expects in its top fifth
g18_place_act <- split18[gained == TRUE, mean(top_fifth)]              # share that fell there
whole18 <- 1 - (1 - chances18(ver18, m18_gate, split18))^n_test18      # the same chances under each plausible version of the rule
share18 <- rowSums(whole18[, split18$top_fifth, drop = FALSE]) / rowSums(whole18)
g18_place_range <- quantile(rbinom(2000, n_gained18, share18) / n_gained18, LIMITS18)
## for information: how well the ranking separates county-years with and without a first office (0.5 = coin flip, 1 = perfect)
rk18 <- rank(te18$p_hat); n1_18 <- sum(te18$y_gain); n0_18 <- nrow(te18) - n1_18
g18_auc <- (sum(rk18[te18$y_gain == 1L]) - n1_18 * (n1_18 + 1) / 2) / (n1_18 * n0_18)
## for information: the same number check for the keep rule (counties losing their only credit union)
trK18 <- K18[snap_year < SPLIT_YEAR]; teK18 <- K18[snap_year >= SPLIT_YEAR]
m18_gateK <- feglm(as.formula(paste("y_loss ~", paste(usable18(XK_ALL, trK18, "y_loss", "keep rule fitted on the early years"), collapse = " + "))), data = trK18,
                   family = binomial(), cluster = ~fips, notes = FALSE)
gK18_pred <- sum(predict(m18_gateK, newdata = teK18, type = "response")); gK18_act <- sum(teK18$y_loss)
gK18_range <- quantile(rpois(2000, rowSums(chances18(versions18(m18_gateK), m18_gateK, teK18))), LIMITS18)

te18[, fifth := cut(rank(p_hat, ties.method = "first"), 5, labels = c("Lowest fifth", "2nd", "3rd", "4th", "Highest fifth"))]
print(te18[, .(county_years = .N, predicted = round(sum(p_hat), 1), actual = sum(y_gain)), by = fifth][order(fifth)])   ## LOOK -- actual should rise with predicted

PASS1_18 <- g18_act >= g18_range[1] && g18_act <= g18_range[2]
PASS2_18 <- isTRUE(g18_place_act >= g18_place_range[1] && g18_place_act <= g18_place_range[2])
GATE18   <- PASS1_18 && PASS2_18
## the table: a check passes if "actual" is inside "rule_range"
gate18 <- data.table(
  check = c("NUMBER: first offices in the later years",
            "PLACE: share of them in the rule's top fifth of counties",
            "Info: 7 December mark, number (predicted within 25% of actual)",
            "Info: 7 December mark, place (at least half in the top fifth)",
            "Info: ranking score (0.5 = coin flip, 1 = perfect)",
            "Info: counties that lost their only credit union, later years"),
  actual = c(as.character(g18_act), sprintf("%.0f%% of %d", 100 * g18_place_act, n_gained18),
             sprintf("%+.1f%%", 100 * (g18_pred / g18_act - 1)), sprintf("%.0f%%", 100 * g18_place_act),
             sprintf("%.2f", g18_auc), as.character(gK18_act)),
  rule_range = c(sprintf("%.0f to %.0f", g18_range[1], g18_range[2]),
                 sprintf("%.0f%% to %.0f%%", 100 * g18_place_range[1], 100 * g18_place_range[2]),
                 "", "", "", sprintf("%.0f to %.0f", gK18_range[1], gK18_range[2])),
  rule_expected = c(sprintf("%.1f", g18_pred), sprintf("%.0f%%", 100 * g18_place_exp), "", "", "", sprintf("%.1f", gK18_pred)),
  passed = c(PASS1_18, PASS2_18, NA, NA, NA, NA))
print(gate18)                                                                                        ## LOOK -- THE CHECK
g18_precision <- max(abs(g18_range / g18_pred - 1))
cat("\n=== THE CHECK ===\n", if (GATE18)
  "PASSED: the later years fall inside what the rule allows, in number and in place. Counts from the later blocks can be used, as ranges.\n" else
  "NOT PASSED: use the later blocks to RANK tools only. Do not quote counts of counties, residents or dollars.\n")
cat(" With this few first offices the record cannot check a count more closely than about plus or minus", round(100 * g18_precision),
    "percent.\n Quote any count from the later blocks as a range at least that wide.\n")              ## LOOK

## ---- 18.5  the two rules on all years, and the gap between them ---------------------------------
XA18 <- usable18(XA_ALL, A18, "y_gain", "attract rule")
m18_attract <- feglm(as.formula(paste("y_gain ~", paste(XA18, collapse = " + "))), data = A18,
                     family = binomial(), cluster = ~fips, notes = FALSE)
XK18 <- usable18(XK_ALL, K18, "y_loss", "keep rule")
m18_keep <- feglm(as.formula(paste("y_loss ~", paste(XK18, collapse = " + "))), data = K18,
                  family = binomial(), cluster = ~fips, notes = FALSE)
rule_attract18 <- show18(m18_attract, "ATTRACT: a first office opens")
rule_keep18    <- show18(m18_keep,    "LOSE: the only credit union leaves")
print(rule_attract18)              ## LOOK -- (a) log_pop above 1 = larger counties more likely; log_miles below 1 = farther is less likely
print(rule_keep18)                 ## LOOK -- log_pop below 1 = larger counties less likely to lose it; new_office above 1 = new offices more fragile
bA18 <- unname(coef(m18_attract)["log_pop"]); bK18 <- unname(coef(m18_keep)["log_pop"])
cat("A county twice the size has", round(2^bA18, 2), "times the odds of a first office, and", round(2^bK18, 2),
    "times the odds of losing its only credit union\n")                                              ## LOOK -- for the slide

## the gap in plain numbers, by county size: the chance of GETTING a first office against the chance of KEEPING the only one
POP_CUT18 <- c(0, 5000, 10000, 20000, Inf)
POP_LAB18 <- c("Under 5,000", "5,000 to 10,000", "10,000 to 20,000", "20,000 and over")
A18[, size := cut(pop, POP_CUT18, POP_LAB18, right = FALSE)]
K18[, size := cut(pop, POP_CUT18, POP_LAB18, right = FALSE)]
band18 <- merge(
  A18[, .(no_office_county_years = .N, first_offices = sum(y_gain), gain_pct_a_year = round(100 * mean(y_gain), 2),
          gain_chance_10yr_pct = round(100 * (1 - (1 - mean(y_gain))^HORIZON), 1)), by = size],
  K18[, .(one_cu_county_years = .N, lost = sum(y_loss), loss_pct_a_year = round(100 * mean(y_loss), 2),
          keep_chance_10yr_pct = round(100 * (1 - mean(y_loss))^HORIZON, 1)), by = size],
  by = "size", all = TRUE)[order(size)]
print(band18)                      ## LOOK -- THE GAP: a low chance of getting an office beside a high chance of keeping one?

## the same as two curves, for a typical unserved county of each size (for a chart)
now18 <- cty18[qidx == QEND & providers == 0L & !is.na(log_pop) & !is.na(pop_growth)]          # counties with no office today
med18 <- function(v) as.numeric(median(v, na.rm = TRUE))
curve18 <- data.table(pop = round(exp(seq(log(500), log(100000), length.out = 60))))
curve18[, `:=`(log_pop = log(pop), pop_growth = med18(now18$pop_growth), log_miles = med18(now18$log_miles),
               log_reach = med18(now18$log_reach), other_office = 0L, log_banks = med18(now18$log_banks))]
curve18[, gain_chance := 1 - (1 - predict(m18_attract, newdata = curve18, type = "response"))^HORIZON]
## for "keep": the same county as if one credit union had just opened a branch there
curve18[, `:=`(new_office = 1L, branch_only = 1L, log_reach = log1p(pmax(expm1(log_reach) - 1, 0)))]
curve18[, keep_chance := (1 - predict(m18_keep, newdata = curve18, type = "response"))^KEEP_YEARS]
size_attract18 <- curve18[gain_chance >= GAIN_LINE, if (.N) min(pop) else NA_real_]
size_keep18    <- curve18[keep_chance >= KEEP_LINE, if (.N) min(pop) else NA_real_]
cat("County size at which a first office becomes likely (", 100 * GAIN_LINE, "% within", HORIZON, "years ):",
    if (is.na(size_attract18)) "none up to 100,000 residents" else format(size_attract18, big.mark = ","), "\n")   ## LOOK
cat("County size at which a new office is likely to last (", 100 * KEEP_LINE, "% after", KEEP_YEARS, "years ):",
    if (is.na(size_keep18)) "none up to 100,000 residents" else format(size_keep18, big.mark = ","), "\n")         ## LOOK
cat("Largest rural county with no office today:", format(round(max(now18$pop)), big.mark = ","), "residents\n")    ## LOOK -- sizes beyond this are outside the data

## ---- 18.6  which credit union opens the first office -----------------------------------------------
## One row per credit union within reach of a county that had no office, per yearly step.
## opened = that credit union had an office in the county by the next snapshot.
cu_cols18 <- intersect(c("cu_number", "qidx", "assets_tot", "networth_pct", "roa_pct", "g_members", "fips", "rural", "lid", "fed"), names(cr))
cu_x18 <- cr[qidx %in% SNAPS, ..cu_cols18]
for (v in setdiff(c("lid", "fed"), names(cu_x18))) cu_x18[, (v) := NA_integer_]
cu_x18 <- cu_x18[, .(cu_number, qidx = as.integer(qidx), hq_fips = fips,
                     ln_assets   = log(pmax(assets_tot, 1)),
                     capital_10  = as.integer(networth_pct >= 10),      # net worth 10% or more (as in RQ14)
                     profit_05   = as.integer(roa_pct >= 0.5),          # ROA 0.5% or more (as in RQ14)
                     growing     = as.integer(g_members > 0),           # membership growing
                     hq_rural    = as.integer(rural == 1L),
                     low_income  = as.integer(lid),
                     federal     = as.integer(fed))]

P18 <- merge(cand18, A18[, .(fips, qidx, snap_year, log_pop, pop_growth)], by = c("fips", "qidx"))
n_cand18 <- nrow(P18)
P18 <- merge(P18, cu_x18, by = c("cu_number", "qidx"))                                 # what is known about the credit union comes from cr
cat("Credit union and county pairs:", n_cand18, "| left out because the credit union has no row in cr at that snapshot",
    if (CR_FLOOR18 > 0) "(it is under $1 million):" else ":", n_cand18 - nrow(P18), "\n")                 ## LOOK -- a small share
P18 <- merge(P18, first_cu18, by = "cu_number")[cu_first <= qidx - 4L]                 # in the data for at least a year
P18 <- merge(P18, ps18[, .(fips, cu_number, qidx = qidx - 4L, opened = 1L)], by = c("fips", "cu_number", "qidx"), all.x = TRUE)
P18[is.na(opened), opened := 0L]
P18[, `:=`(log_miles_cu = log1p(miles),                                               # from its nearest office to the county
           same_state   = as.integer(substr(hq_fips, 1, 2) == substr(fips, 1, 2)))]
XP_ALL <- c("log_miles_cu", "ln_assets", "capital_10", "profit_05", "growing", "hq_rural", "same_state",
            "low_income", "federal", "log_pop", "pop_growth")
XP18 <- usable18(XP_ALL, P18, "opened", "credit union rule")
n_before18 <- nrow(P18)
P18 <- P18[complete.cases(P18[, ..XP18])]
cat("Pairs:", nrow(P18), "(dropped for a missing field:", n_before18 - nrow(P18), ") | offices opened:", sum(P18$opened),
    "| first offices these account for:", uniqueN(P18[opened == 1L, .(fips, qidx)]), "of", sum(A18$y_gain), "\n")   ## LOOK
m18_pair <- feglm(as.formula(paste("opened ~", paste(XP18, collapse = " + "))), data = P18,
                  family = binomial(), cluster = ~cu_number, notes = FALSE)
rule_pair18 <- show18(m18_pair, "WHICH CREDIT UNION opens the first office")
print(rule_pair18)                 ## LOOK -- (a) who does it: near or far, large or small, healthy or not, federal or state charter
print(P18[, .(pairs = .N, opened = sum(opened), per_10000 = round(1e4 * mean(opened), 1)),
          by = .(miles_to_county = cut(miles, c(0, 20, 30, 40, Inf), c("Under 20", "20 to 30", "30 to 40", "40 and over"), right = FALSE))][order(miles_to_county)])   ## LOOK -- the distance gradient

## credit-union-side what-ifs on today's candidates (the county stays as it is; the candidates change)
T18 <- merge(cand18[qidx == QEND], now18[, .(fips, qidx, log_pop, pop_growth)], by = c("fips", "qidx"))
T18 <- merge(T18, cu_x18, by = c("cu_number", "qidx"))
T18 <- merge(T18, first_cu18, by = "cu_number")[cu_first <= qidx - 4L]
T18[, `:=`(log_miles_cu = log1p(miles), same_state = as.integer(substr(hq_fips, 1, 2) == substr(fips, 1, 2)))]
T18 <- T18[complete.cases(T18[, ..XP18])]
T18[, p_base := predict(m18_pair, newdata = T18, type = "response")]
basis18 <- function(tm) rule_pair18[term == tm, sprintf("odds ratio %.2f (%.2f to %.2f)", odds_ratio, low95, high95)]
cu_side18 <- data.table(what_if = "As things are", first_offices_a_year = T18[, 1 - prod(1 - p_base), by = fips][, sum(V1)], basis = "")
if ("capital_10" %in% XP18) {
  T18[, p_cap := predict(m18_pair, newdata = copy(T18)[, capital_10 := 1L], type = "response")]
  cu_side18 <- rbind(cu_side18, data.table(what_if = "Capital help: every candidate at 10% net worth or more",
                                           first_offices_a_year = T18[, 1 - prod(1 - p_cap), by = fips][, sum(V1)], basis = basis18("capital_10")))
}
if ("federal" %in% XP18) {
  T18[, p_chart := predict(m18_pair, newdata = copy(T18)[, federal := 0L], type = "response")]
  cu_side18 <- rbind(cu_side18, data.table(what_if = "Charter: federal charters open offices at the state-charter rate",
                                           first_offices_a_year = T18[, 1 - prod(1 - p_chart), by = fips][, sum(V1)], basis = basis18("federal")))
}
cu_side18[, change_pct := round(100 * (first_offices_a_year / first_offices_a_year[1] - 1), 1)]
cu_side18[, first_offices_a_year := round(first_offices_a_year, 2)]
print(cu_side18)                   ## LOOK -- a change means little if its odds-ratio range includes 1. Expect capital help to do little (RQ4).
                                   ##         The charter row is a first look only. It is NOT the field-of-membership tool,
                                   ##         which needs the membership type from FOICU.

## ---- 18.7  (b) every unserved county today: chances, shortfall, group --------------------------
today18 <- copy(now18)
today18[, gain_a_year := predict(m18_attract, newdata = today18, type = "response")]
today18[, gain_chance := 1 - (1 - gain_a_year)^HORIZON]                       # a first office within HORIZON years, as things are
## "would it last": the same county as if one credit union within reach had just opened a branch
as_if18 <- copy(today18)[, `:=`(log_reach = log1p(pmax(in_reach - 1L, 0L)), new_office = 1L, branch_only = 1L)]
today18[, loss_a_year := predict(m18_keep, newdata = as_if18, type = "response")]
today18[, keep_chance := (1 - loss_a_year)^KEEP_YEARS]                        # still there KEEP_YEARS after opening
cat("First offices expected next year, as things are: county rule", round(sum(today18$gain_a_year), 1),
    "| credit union rule", cu_side18$first_offices_a_year[1], "| actual, a year:", round(sum(A18$y_gain) / (length(SNAPS) - 1L), 1), "\n")   ## LOOK -- same order of size

## the group: what holds the county back
GROUPS18 <- c("1. Likely to get an office anyway",
              "2. One-time push: unlikely to open, likely to last",
              "3. Needs a cheaper office or ongoing support: would not last",
              "4. No credit union within reach: needs a new charter or a distant entrant")
today18[, group := fcase(in_reach == 0L, GROUPS18[4], gain_chance >= GAIN_LINE, GROUPS18[1], keep_chance >= KEEP_LINE, GROUPS18[2],
                         default = GROUPS18[3])]

## the shortfall: how many MORE residents the county would need to cross each line
gain_need18 <- 1 - (1 - GAIN_LINE)^(1 / HORIZON)                              # the yearly chance that gives GAIN_LINE over HORIZON years
loss_need18 <- 1 - KEEP_LINE^(1 / KEEP_YEARS)                                 # the yearly loss rate that gives KEEP_LINE after KEEP_YEARS
MONEY_OK18 <- isTRUE(bA18 > 0)                                                # does county size raise the chance of a first office at all?
today18[, short_attract := if (MONEY_OK18) pmax(pop * (exp((qlogis(gain_need18) - qlogis(gain_a_year)) / bA18) - 1), 0) else NA_real_]
today18[, short_keep    := if (isTRUE(bK18 < 0)) pmax(pop * (exp((qlogis(loss_need18) - qlogis(loss_a_year)) / bK18) - 1), 0) else NA_real_]
if (!MONEY_OK18) cat("*** County size does not raise the chance of a first office in these data: tools that work through money cannot be assessed.\n")

## optional: residents now more than 10 miles from any credit union office (RQ9): an upper limit on residents brought within 10 miles
f9_18 <- file.path(OUT_DIR, "rq9", "rq9_county_distance.csv")
HAS_FAR18 <- file.exists(f9_18)
if (HAS_FAR18) {
  d9_18 <- fread(f9_18, colClasses = c(fips = "character"))[, fips := sprintf("%05d", as.integer(fips))]
  today18 <- merge(today18, d9_18[, .(fips, share10_now)], by = "fips", all.x = TRUE)
  today18[, far10 := pop * share10_now][, share10_now := NULL]        # RQ9's share, applied to the same population as "residents"
} else { today18[, far10 := NA_real_]; cat("rq9_county_distance.csv not found: residents beyond 10 miles left blank\n") }
## optional: the study's focus areas (from the RQ11/RQ12 support files)
ff18 <- file.path(OUT_DIR, "rq11_12_support", "focus_counties.csv")
if (file.exists(ff18)) {
  today18 <- merge(today18, fread(ff18, colClasses = c(county_fips = "character"))[, .(fips = county_fips, focus_area)], by = "fips", all.x = TRUE)
} else today18[, focus_area := NA_character_]

## shown capped: a shortfall beyond 250,000 residents is far outside the data and means only "no realistic amount"
short_txt18 <- function(v) { m <- med18(v); if (is.na(m)) NA_character_ else if (m > 250000) "over 250,000" else format(round(m), big.mark = ",") }
groups18 <- today18[, .(counties = .N, residents = round(sum(pop)),
                        residents_beyond_10mi = if (HAS_FAR18) round(sum(far10, na.rm = TRUE)) else NA_real_,
                        typical_gain_chance_pct = round(100 * med18(gain_chance), 1), typical_keep_chance_pct = round(100 * med18(keep_chance), 1),
                        typical_residents_short_to_attract = short_txt18(short_attract), typical_residents_short_to_keep = short_txt18(short_keep)),
                    by = group][order(group)]
print(groups18)                    ## LOOK -- (b) THE GROUPS. Counties should add to RQ9's 760. Group 2 is an upper limit (limit 3 in the header).
print(today18[, .(counties = .N), by = .(reach = fifelse(in_reach == 0L, "No credit union within reach", "At least one within reach"))])   ## LOOK -- compare RQ9: 65 with none next door
print(round(quantile(today18$gain_chance, c(0, .1, .25, .5, .75, .9, 1)), 3))                         ## LOOK -- spread of the chance of a first office
print(round(quantile(today18$keep_chance, c(0, .1, .25, .5, .75, .9, 1)), 3))                         ## LOOK -- spread of the chance it lasts
if (today18[!is.na(focus_area), .N] > 0)
  print(dcast(today18[!is.na(focus_area), .N, by = .(focus_area, group = substr(group, 1, 2))], focus_area ~ group, value.var = "N", fill = 0))   ## LOOK -- focus counties by group number

###############################################################################
# PART 2: THE WHAT-IF  (scenario analysis; not a forecast)
###############################################################################
if (!GATE18) cat("*** THE CHECK did not pass: read Part 2 for the RANKING of tools only.\n")

## ---- 18.8  (c) the what-if grid -----------------------------------------------------------------------
## THE TOOLS, in dollars
GRANTS  <- c(36000, 100000, 250000, 500000, 1000000, 2500000)
          # a ONE-TIME grant paid when a first office opens in an unserved county. Helps it OPEN, not STAY.
          # $36,000 = NCUA's average community-development grant, June 2026; $500,000 = today's ceiling on its loans.
RUNNING <- c(25000, 50000, 100000, 250000)
          # dollars A YEAR off the cost of running the office: yearly support, lower supervisory cost,
          # or a lighter office the rules allow (part-time, mobile, video teller). Helps it OPEN and STAY.
## CONVERSION SETTINGS. PLACEHOLDERS: they say how many "extra residents" a dollar is worth to a credit union.
## Every number in Part 2 depends on them. Confirm or replace them before any Part 2 figure is quoted.
MEMBERS_PER_RESIDENT <- c("money goes far" = 0.05, "middle" = 0.10, "money goes little" = 0.20)
          # share of a county's residents who join once an office is open. Fewer joiners = each resident is worth
          # less to the office = a dollar of help stands in for MORE residents. RQ14: about 5 points in years 2 to 5.
MARGIN_PER_MEMBER    <- NULL      # dollars a year a member brings in, net. NULL = the rural median net income per member (computed below)
HURDLE_RATE          <- 0.05      # the yearly return a board needs on money put into a new office. Also used to put
                                  # yearly support into today's dollars when costing it.
FRAGILE              <- c(1, 2, 3)   # limit 4: offices opened under a tool close 1, 2 or 3 times as readily as the keep rule says

if (is.null(MARGIN_PER_MEMBER))
  MARGIN_PER_MEMBER <- cr[qidx == QEND & rural == 1L & members > 0, as.numeric(median(roa_pct / 100 * assets_tot / members, na.rm = TRUE))]
VALUE18 <- MEMBERS_PER_RESIDENT * MARGIN_PER_MEMBER              # dollars a year one more resident is worth to the office
## A one-time grant is turned into a yearly amount: the hurdle rate PLUS the county's yearly chance of losing the office.
## (An office that may close has fewer years to earn its cost back, so money up front counts for more there.)
## At 5% + 3%, a $100 grant is worth the same as $8 a year.
yearly18 <- HURDLE_RATE + today18$loss_a_year
cat("Net income per member a year (rural median): $", round(MARGIN_PER_MEMBER),
    "| a one-time grant counts as", round(100 * med18(yearly18), 1), "% of itself a year in the typical county\n")   ## LOOK -- net income about $100 to $200 expected
print(data.table(case = names(VALUE18), value_of_a_resident_a_year = round(VALUE18, 1),
                 residents_a_100k_grant_stands_for = round(1e5 * med18(yearly18) / VALUE18),
                 residents_100k_a_year_stands_for = round(1e5 / VALUE18)))                               ## LOOK -- the conversion in plain numbers

## how strong is money in this model? the one-time grant that would DOUBLE a county's chance of a first office
bA_use18 <- if (MONEY_OK18) bA18 else 0                              # if size has no effect on opening, money has none
bK_use18 <- if (isTRUE(bK18 < 0)) bK18 else 0
if (MONEY_OK18) print(rbindlist(lapply(names(VALUE18), function(k) {
  need <- (2^(1 / bA18) - 1) * today18$pop * VALUE18[[k]] / yearly18
  data.table(case = k, grant_to_double_the_chance_typical_county = round(med18(need), -3), smallest_county_tenth = round(quantile(need, .1), -3),
             largest_county_tenth = round(quantile(need, .9), -3))
})))                                                                                                     ## LOOK -- (c) HOW FAR A DOLLAR GOES

## every combination of grant and running support, under each conversion case
xbA18 <- qlogis(today18$gain_a_year); xbK18 <- qlogis(today18$loss_a_year); pop_now18 <- today18$pop
grid18 <- CJ(case = factor(names(VALUE18), names(VALUE18)), grant = as.integer(c(0, GRANTS)), running = as.integer(c(0, RUNNING)))
END18 <- matrix(NA_real_, nrow(today18), nrow(grid18))               # chance each county has an office at the end, under each policy
res_l18 <- vector("list", nrow(grid18))
for (i in seq_len(nrow(grid18))) {
  val18 <- VALUE18[[as.character(grid18$case[i])]]
  open18 <- (grid18$grant[i] * yearly18 + grid18$running[i]) / val18          # extra residents the help is worth when deciding to OPEN
  stay18 <- grid18$running[i] / val18                                         # and when deciding to STAY (the grant is spent by then)
  close18 <- plogis(xbK18 + bK_use18 * log1p(stay18 / pop_now18))             # yearly chance an office closes, under this policy
  out18 <- walk18(plogis(xbA18 + bA_use18 * log1p(open18 / pop_now18)), close18)
  END18[, i] <- out18$has
  res_l18[[i]] <- data.table(counties_with_office = sum(out18$has), residents_covered = sum(pop_now18 * out18$has),
                             residents_beyond_10mi_covered = if (HAS_FAR18) sum(today18$far10 * out18$has, na.rm = TRUE) else NA_real_,
                             openings = out18$openings, office_years = out18$office_years,
                             ## COST OVER THE OFFICE'S LIFE, today's dollars: the grant, plus yearly support for as long as the office
                             ## stays open. Support of R a year is worth R / (hurdle rate + yearly chance of closing) up front --
                             ## the same conversion, run backwards, that turns a grant into a yearly amount above.
                             cost_life = sum(out18$opened * (grid18$grant[i] + grid18$running[i] / (HURDLE_RATE + close18))))
}
grid18 <- cbind(grid18, rbindlist(res_l18))
base18 <- grid18[grant == 0 & running == 0][1]                       # as things are (the same under every conversion case)
grid18[, `:=`(added_counties   = counties_with_office - base18$counties_with_office,
              added_residents  = residents_covered - base18$residents_covered,
              added_residents_beyond_10mi = residents_beyond_10mi_covered - base18$residents_beyond_10mi_covered,
              would_open_anyway_pct = round(100 * base18$openings / openings),                  # of the offices helped, the share that would have opened anyway
              cost_m = round(cost_life / 1e6, 1),                                               # cost over the life of the offices opened in HORIZON years, $ million
              cost_10yr_m = round((grant * openings + running * office_years) / 1e6, 1))]       # what is paid inside the first HORIZON years only, $ million
grid18[, cost_per_added_resident := round(1e6 * cost_m / pmax(added_residents, 1e-9))]
grid18[grant == 0 & running == 0, `:=`(would_open_anyway_pct = NA_real_, cost_per_added_resident = NA_real_)]
cat("As things are, over", HORIZON, "years:", round(base18$counties_with_office, 1), "of", nrow(today18), "unserved counties expected to have an office;",
    format(round(base18$residents_covered), big.mark = ","), "residents\n")                              ## LOOK -- compare RQ9: 76 first offices in 13 years
grid18[, `:=`(added_counties_r = round(added_counties, 1), added_residents_r = round(added_residents))]
mid18 <- grid18[case == "middle"]
cat("THE GRID, middle case. ROWS = one-time grant per office. COLUMNS = running support a year per office.\n")
print(dcast(mid18, grant ~ running, value.var = "added_counties_r"))          ## LOOK -- (c) counties with an office at the end, beyond those expected anyway
print(dcast(mid18, grant ~ running, value.var = "added_residents_r"))         ## LOOK -- residents of those counties
print(dcast(mid18, grant ~ running, value.var = "cost_m"))                    ## LOOK -- public cost over the life of the offices, $ million, today's dollars
print(dcast(mid18, grant ~ running, value.var = "cost_10yr_m"))               ## LOOK -- the part of it paid inside the first HORIZON years (a budget-window view).
                                                                              ##         It flatters yearly support: the payments after year HORIZON are left out.
print(dcast(mid18, grant ~ running, value.var = "cost_per_added_resident"))   ## LOOK -- dollars per added resident
print(dcast(mid18, grant ~ running, value.var = "would_open_anyway_pct"))     ## LOOK -- of the offices helped, the % that would have opened anyway
print(dcast(grid18[(grant == 0) != (running == 0)], grant + running ~ case, value.var = "added_counties_r"))   ## LOOK -- each tool alone: added counties under the three cases
## note: if the running tool comes from a RULE that allows a cheaper office, there is no public cost; cost_m is for paid support.
##       it also assumes the lighter office serves members as well as a full one.
## note: a grant and the yearly support worth the same to the credit union cost about the same in cost_m. That is how the
##       conversion is built, not a finding. Read the grid for HOW BIG a push is needed, not for which kind of money is cheaper.

## ---- 18.9  best mix at each budget; how firm the answers are; counties no tool reaches; files -------
## the best mix (middle case): sort the policies by cost; a policy is listed if it covers more residents than every cheaper one
front18 <- grid18[case == "middle" & !(grant == 0 & running == 0)][order(cost_m, -added_residents)]
front18[, best_so_far := cummax(added_residents)]
front18 <- front18[added_residents >= best_so_far & !duplicated(best_so_far)]
print(front18[, .(grant, running, cost_m, added_counties = round(added_counties, 1), added_residents = round(added_residents),
                  would_open_anyway_pct, cost_per_added_resident)])                                      ## LOOK -- (c) THE BEST MIX AT EACH BUDGET

## does a one-time grant last, and where? the largest grant alone, by group (middle case)
g_base18 <- which(grid18$case == "middle" & grid18$grant == 0 & grid18$running == 0)
g_big18  <- which(grid18$case == "middle" & grid18$grant == max(GRANTS) & grid18$running == 0)
today18[, `:=`(chance_base = END18[, g_base18], chance_big_grant = END18[, g_big18],
               chance_best = apply(END18[, grid18$case == "middle", drop = FALSE], 1, max))]
print(today18[, .(counties = .N, office_at_end_as_things_are = round(sum(chance_base), 1), with_largest_grant = round(sum(chance_big_grant), 1),
                  with_strongest_policy = round(sum(chance_best), 1)), by = group][order(group)])        ## LOOK -- where the grant works

## how firm is the grant result? (largest grant alone, middle case)
val_mid18 <- VALUE18[["middle"]]; extra_big18 <- max(GRANTS) * yearly18 / val_mid18
if (MONEY_OK18) {
  ## (1) the size effect anywhere in its 95% range
  sA18 <- unname(se(m18_attract)["log_pop"])
  firm_size18 <- rbindlist(lapply(c(low = bA18 - 1.96 * sA18, estimate = bA18, high = bA18 + 1.96 * sA18), function(b) {
    w <- walk18(plogis(xbA18 + max(b, 0) * log1p(extra_big18 / pop_now18)), plogis(xbK18))
    data.table(size_effect = round(max(b, 0), 3), added_counties = round(sum(w$has) - base18$counties_with_office, 1))
  }), idcol = "size_effect_case")
  print(firm_size18)               ## LOOK -- quote the grant result as this range, not as one number
  ## (2) limit 4: offices opened under the tool close 1, 2 or 3 times as readily as the keep rule says
  firm_fragile18 <- rbindlist(lapply(FRAGILE, function(f) {
    w <- walk18(plogis(xbA18 + bA18 * log1p(extra_big18 / pop_now18)), plogis(xbK18 + log(f)))
    data.table(closes_times_as_readily = f, added_counties = round(sum(w$has) - base18$counties_with_office, 1))
  }))
  print(firm_fragile18)            ## LOOK -- does the grant still add coverage if pushed-in offices are fragile?
} else { firm_size18 <- data.table(); firm_fragile18 <- data.table() }

## (d) counties no tool on the grid reaches: the chance of an office at the end stays under NO_TOOL_LINE under EVERY policy
notool18 <- rbindlist(lapply(levels(grid18$case), function(k) {
  best <- apply(END18[, grid18$case == k, drop = FALSE], 1, max)
  data.table(case = k, counties = nrow(today18), not_reached = sum(best < NO_TOOL_LINE), residents_not_reached = round(sum(today18$pop[best < NO_TOOL_LINE])))
}))
print(notool18)                    ## LOOK -- (d) under each conversion case
today18[, no_tool := chance_best < NO_TOOL_LINE]
print(today18[, .(counties = .N, not_reached = sum(no_tool), residents_not_reached = round(sum(pop[no_tool]))), by = group][order(group)])   ## LOOK -- (d) by group, middle case

cat("\n=== SLIDE NUMBERS, Q18 ===\n")
cat("THE CHECK:", if (GATE18) "passed" else "NOT passed (rank tools only; no counts)", "| first offices in the later years: actual", gate18$actual[1],
    "against the rule's range", gate18$rule_range[1], "| in the rule's top fifth of counties:", gate18$actual[2], "against", gate18$rule_range[2],
    "| counts good to about plus or minus", round(100 * g18_precision), "percent\n")
cat(sprintf("First offices by existing credit unions, %s to %s: %d in %d county-years with no office (%.2f%% a year).\n",
            lab(SNAPS[1]), lab(QEND), sum(A18$y_gain), nrow(A18), 100 * mean(A18$y_gain)))
cat(sprintf("Counties with one credit union that lost it: %d in %d county-years (%.2f%% a year).\n", sum(K18$y_loss), nrow(K18), 100 * mean(K18$y_loss)))
cat(sprintf("Unserved rural counties today: %d, with %s residents.\n", nrow(today18), format(round(sum(today18$pop)), big.mark = ",")))
for (i in seq_len(nrow(groups18))) cat(sprintf("  %s: %d counties, %s residents\n", groups18$group[i], groups18$counties[i], format(groups18$residents[i], big.mark = ",")))
cat("Part 2 figures use PLACEHOLDER conversion settings (block 18.8).\n")

fwrite(recon18_tab,    file.path(OUT18, "rq18_reconcile_rq9.csv"));      fwrite(events18,  file.path(OUT18, "rq18_events.csv"))
fwrite(gate18,         file.path(OUT18, "rq18_check.csv"))
fwrite(rbind(rule_attract18, rule_keep18, rule_pair18), file.path(OUT18, "rq18_rules.csv"))
fwrite(band18,         file.path(OUT18, "rq18_gap_by_county_size.csv")); fwrite(curve18[, .(pop, gain_chance, keep_chance)], file.path(OUT18, "rq18_curves.csv"))
fwrite(cu_side18,      file.path(OUT18, "rq18_credit_union_side.csv"));  fwrite(groups18,  file.path(OUT18, "rq18_groups.csv"))
fwrite(today18[, .(fips, pop = round(pop), pop_growth = round(pop_growth, 2), miles_office = round(miles_office, 1), in_reach, other_office,
                   gain_chance = round(gain_chance, 4), keep_chance = round(keep_chance, 4), short_attract = round(short_attract),
                   short_keep = round(short_keep), group, focus_area, far10 = round(far10), chance_base = round(chance_base, 4),
                   chance_big_grant = round(chance_big_grant, 4), chance_best = round(chance_best, 4), no_tool)],
       file.path(OUT18, "rq18_unserved_counties.csv"))
fwrite(grid18,         file.path(OUT18, "rq18_grid_PLACEHOLDER.csv"));   fwrite(front18,   file.path(OUT18, "rq18_best_mix_PLACEHOLDER.csv"))
fwrite(notool18,       file.path(OUT18, "rq18_no_tool_PLACEHOLDER.csv"))
if (MONEY_OK18) fwrite(rbind(firm_size18, firm_fragile18, fill = TRUE), file.path(OUT18, "rq18_how_firm_PLACEHOLDER.csv"))
cat("Files written to", OUT18, "\n")
