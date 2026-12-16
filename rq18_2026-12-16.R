###############################################################################
# rq18.R  --  RQ18: Which policy tools would bring a credit union office to a
#             rural county that has none, at what cost, and would it last?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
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
#   18.0  set-up and settings (every choice you can change is here or in 18.8)
#   18.1  counties: population, growth, distances between counties
#   18.2  offices: one snapshot a year; reconcile with RQ9
#   18.3  the county-by-year table: who gained a first office, who lost their last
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
#
# NOTES
#   - Office = headquarters or branch of a federally insured credit union in the
#     study universe (cr). ATMs are not offices. Banks are not counted (version
#     2.0); if a table `banks_q` (fips, qidx, branches) is in the session it is
#     used as a control automatically.
#   - One snapshot a year, in the same quarter as the latest data (today: 2013Q1,
#     2014Q1, ... 2026Q1), so the endpoints are RQ9's.
#   - An office missing for exactly one quarter and back the next is treated as a
#     reporting gap, not a closure.
#   - A "first office" counts only if the credit union was already in the data a
#     year earlier. A credit union that itself first appears (charter conversion,
#     crossing a size floor, new charter) is listed separately: its office is not
#     an expansion decision. New charters are too few to model (RQ8).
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
# REQUIRES  M0_setup.R, 2_rural_counties.R, 3_callreport.R (cr) and maps.R through its
#           base-geometry block (sites, county, dl, CACHE_DIR, OUT_DIR, CODE_DIR):
#           the same set-up as RQ13, RQ14 and RQ17.
#           In CACHE_DIR, already saved for RQ13 and RQ14: CenPop2020_Mean_CO.txt,
#           co-est2019-alldata.csv, co-est2024-alldata.csv.
#           Optional: output/rq9/rq9_county_distance.csv (residents beyond 10 miles),
#           output/rq11_12_support/focus_counties.csv (focus areas), banks_q.
#           Packages: data.table, fixest.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run maps.R through its base-geometry block first" =
            exists("cr") && exists("sites") && exists("county") && exists("dl") && exists("CACHE_DIR"))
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
SNAPS <- as.integer(rev(seq(QEND, QSTART, by = -4L)))       # one snapshot a year, same quarter as the latest data
cat("Snapshots:", lab(SNAPS[1]), "to", lab(QEND), "|", length(SNAPS), "snapshots,", length(SNAPS) - 1L, "yearly steps\n")   ## LOOK -- 2013Q1 to 2026Q1, 14 and 13
cat("Fields in cr that a later version can use:",
    paste(grep("mbl|part723|^tom|networth_tot|opex|^exp_", names(cr), value = TRUE, ignore.case = TRUE), collapse = ", "), "\n")   ## LOOK -- send me this line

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
walk18 <- function(open_yr, close_yr) {
  has <- rep(0, length(open_yr)); openings <- 0; office_years <- 0
  for (yr in seq_len(HORIZON)) {
    opens_now <- (1 - has) * open_yr                                  # counties without an office that get one this year
    has <- has * (1 - close_yr) + opens_now
    openings <- openings + opens_now; office_years <- office_years + has
  }
  list(has = has, openings = sum(openings), office_years = sum(office_years))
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
cen18[fips %in% c("02063", "02066"), fips := "02261"]                 # Alaska: two 2020 areas back to the old county
cen18 <- cen18[!substr(fips, 1, 2) %in% TERR,
               .(lat = sum(lat * pop20) / sum(pop20), lon = sum(lon * pop20) / sum(pop20), pop20 = sum(pop20)), by = fips]
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
rural18 <- rural_f[rural_f %in% cen18$fips]                           # rural counties we can place on the map
cat("Counties with a population centre:", nrow(cen18), "| rural counties:", length(rural_f),
    "| rural counties not in the census file:", length(rural_f) - length(rural18), "\n")            ## LOOK -- about 3,143 / 1,556 / 0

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
pop18 <- rbind(rd_pop18(pf18[1])[year %between% c(2010L, 2019L)], rd_pop18(pf18[2])[year >= 2020L])
pop18[fips %in% c("02063", "02066"), fips := "02261"]
if (exists("FIPS_FIX")) pop18[FIPS_FIX, on = .(fips = old), fips := i.new]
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
popsnap18[, pop_growth := 100 * ((pop / pop_base)^(1 / (pop_year - base_year)) - 1)]                 # % a year
cat("Rural counties with no population estimate:", popsnap18[is.na(pop) | is.na(pop_growth), uniqueN(fips)], "\n")   ## LOOK -- 0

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
## an office counts if its credit union is in the study universe (cr) that quarter -- the same rule as RQ9
in_q18 <- cr[qidx >= QSTART, .(cu_number, qidx)]
off18  <- sites[in_q18, on = .(cu_number, qidx), nomatch = 0L]
off18[fips %in% c("02063", "02066"), fips := "02261"]                 # Alaska, as in the county list
cat("Office rows left out (no county, or a county outside the 50 states and DC):", off18[is.na(fips) | !fips %in% cen18$fips, .N],
    "of", nrow(off18), "\n")                                                                         ## LOOK -- a small share
off18  <- off18[!is.na(fips) & fips %in% cen18$fips]
if (!"main_office" %in% names(off18)) off18[, main_office := NA]
## one row per credit union, county and quarter; hq_here = its headquarters is in that county
pres18 <- off18[, .(hq_here = any(main_office %in% TRUE)), by = .(cu_number, fips, qidx)]
pres18[, qidx := as.integer(qidx)]

## RECONCILE WITH RQ9 (raw data, before any gap is filled)
recon18 <- data.table(fips = rural18)
recon18[, `:=`(office_then = fips %in% pres18[qidx == SNAPS[1], fips], office_now = fips %in% pres18[qidx == QEND, fips])]
recon18_tab <- recon18[, .(rural_counties = .N, office_then = sum(office_then), office_now = sum(office_now),
                           gained_first = sum(!office_then & office_now), lost_last = sum(office_then & !office_now),
                           no_office_now = sum(!office_now))]
print(recon18_tab)                 ## LOOK -- must match RQ9: 1,556 counties / 763 then / 796 now / 76 gained / 43 lost / 760 with none

## an office missing for exactly one quarter and back the next = a reporting gap: fill it
setorder(pres18, cu_number, fips, qidx)
pres18[, next_q18 := shift(qidx, -1L), by = .(cu_number, fips)]
gaps18 <- pres18[!is.na(next_q18) & next_q18 - qidx == 2L, .(cu_number, fips, qidx = qidx + 1L, hq_here)]
cat("One-quarter reporting gaps filled:", nrow(gaps18), "of", nrow(pres18), "credit union, county and quarter rows\n")   ## LOOK -- a small share
pres18 <- rbind(pres18[, .(cu_number, fips, qidx, hq_here)], gaps18)
ps18 <- pres18[qidx %in% SNAPS]                                       # presence at the yearly snapshots

## offices of credit unions OUTSIDE the study universe (privately insured, or under a size floor if cr has one):
## the county is "unserved" by our definition, but it is not empty
oth18 <- unique(sites[!in_q18, on = .(cu_number, qidx)][qidx %in% SNAPS & !is.na(fips), .(fips, qidx = as.integer(qidx))])
oth18[fips %in% c("02063", "02066"), fips := "02261"]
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
first_cu18 <- cr[, .(cu_first = as.integer(min(qidx))), by = cu_number]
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

events18 <- cty18[!is.na(providers_next),
                  .(first_offices = sum(gain), by_existing_cu = sum(gain == 1L & by_existing %in% TRUE),
                    of_which_from_within_reach = sum(gain == 1L & from_reach %in% TRUE),
                    by_cu_new_to_data = sum(gain == 1L & !(by_existing %in% TRUE)),
                    lost_only_cu = sum(y_loss, na.rm = TRUE),
                    lost_from_two_or_more = sum(providers >= 2L & providers_next == 0L))]
print(events18)                    ## LOOK -- yearly steps added up; first offices at least RQ9's 76 (a county can gain, lose and gain again)
print(cty18[!is.na(providers_next), .(no_office_at_start = sum(providers == 0L), first_offices = sum(y_gain, na.rm = TRUE),
                                      one_cu_at_start = sum(providers == 1L), lost_it = sum(y_loss, na.rm = TRUE)),
            by = .(year_from = snap_year)][order(year_from)])                                        ## LOOK -- steady from year to year?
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
P18 <- merge(P18, cu_x18, by = c("cu_number", "qidx"))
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
  today18 <- merge(today18, d9_18[, .(fips, far10 = pop * share10_now)], by = "fips", all.x = TRUE)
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
HURDLE_RATE          <- 0.05      # the yearly return a board needs on money put into a new office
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
  out18 <- walk18(plogis(xbA18 + bA_use18 * log1p(open18 / pop_now18)), plogis(xbK18 + bK_use18 * log1p(stay18 / pop_now18)))
  END18[, i] <- out18$has
  res_l18[[i]] <- data.table(counties_with_office = sum(out18$has), residents_covered = sum(pop_now18 * out18$has),
                             residents_beyond_10mi_covered = if (HAS_FAR18) sum(today18$far10 * out18$has, na.rm = TRUE) else NA_real_,
                             openings = out18$openings, office_years = out18$office_years)
}
grid18 <- cbind(grid18, rbindlist(res_l18))
base18 <- grid18[grant == 0 & running == 0][1]                       # as things are (the same under every conversion case)
grid18[, `:=`(added_counties   = counties_with_office - base18$counties_with_office,
              added_residents  = residents_covered - base18$residents_covered,
              added_residents_beyond_10mi = residents_beyond_10mi_covered - base18$residents_beyond_10mi_covered,
              would_open_anyway_pct = round(100 * base18$openings / openings),                  # of the offices helped, the share that would have opened anyway
              cost_m = round((grant * openings + running * office_years) / 1e6, 1))]            # public cost over HORIZON years, $ million
grid18[, cost_per_added_resident := round(1e6 * cost_m / pmax(added_residents, 1e-9))]
grid18[grant == 0 & running == 0, `:=`(would_open_anyway_pct = NA_real_, cost_per_added_resident = NA_real_)]
cat("As things are, over", HORIZON, "years:", round(base18$counties_with_office, 1), "of", nrow(today18), "unserved counties expected to have an office;",
    format(round(base18$residents_covered), big.mark = ","), "residents\n")                              ## LOOK -- compare RQ9: 76 first offices in 13 years
grid18[, `:=`(added_counties_r = round(added_counties, 1), added_residents_r = round(added_residents))]
mid18 <- grid18[case == "middle"]
cat("THE GRID, middle case. ROWS = one-time grant per office. COLUMNS = running support a year per office.\n")
print(dcast(mid18, grant ~ running, value.var = "added_counties_r"))          ## LOOK -- (c) counties with an office at the end, beyond those expected anyway
print(dcast(mid18, grant ~ running, value.var = "added_residents_r"))         ## LOOK -- residents of those counties
print(dcast(mid18, grant ~ running, value.var = "cost_m"))                    ## LOOK -- public cost over HORIZON years, $ million
print(dcast(mid18, grant ~ running, value.var = "cost_per_added_resident"))   ## LOOK -- dollars per added resident
print(dcast(mid18, grant ~ running, value.var = "would_open_anyway_pct"))     ## LOOK -- of the offices helped, the % that would have opened anyway
print(dcast(grid18[(grant == 0) != (running == 0)], grant + running ~ case, value.var = "added_counties_r"))   ## LOOK -- each tool alone: added counties under the three cases
## note: if the running tool comes from a RULE that allows a cheaper office, there is no public cost; cost_m is for paid support.
##       it also assumes the lighter office serves members as well as a full one.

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
