###############################################################################
# rq14.R  --  RQ14: What makes a new credit union survive?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# TWO KINDS OF "NEW"
#   Part A  A credit union NEW TO A RURAL COUNTY: it opens its first office there
#           (a branch of an existing credit union, a merger, or a new charter).
#           2013Q2 on. Survives = still has an office in the county 2 and 5 years later.
#           Includes entry into counties with no credit union (condition "No other
#           credit union there").
#   Part B  A brand-NEW CHARTER (genuine start-up), anywhere in the country, 2000 on.
#           Survives = still filing its own call report 5 and 10 years later.
#           Rural is one of the conditions: rural start-ups alone are too few.
#
# THE METHOD (for each part)
#   1. survival rates with and without each condition (plain comparison)
#   2. "near-necessary" conditions: present in at least 90% of survivors
#   3. "near-sufficient" combinations ("recipes"): of 1 to 3 conditions, where at
#      least 90% of the cases survived AND the rate beats the overall survival rate;
#      only the simplest version of each recipe is kept. This is crisp-set
#      Qualitative Comparative Analysis (QCA), written in base R / data.table.
#      consistency = share of cases with the recipe that survived;
#      coverage    = share of ALL survivors that the recipe accounts for.
#   4. a regression to check the same conditions together (logit for Part A,
#      Cox survival model for Part B)
#   These are patterns, not proof of cause: "every survivor had X" is evidence, not a law.
#
# BLOCKS
#   14.0  set-up, county population, QCA helper functions
#   14.1  Part A: entries into rural counties and their conditions
#   14.2  Part A: survival with and without each condition
#   14.3  Part A: QCA (necessary conditions, recipes for survival and for failure)
#   14.4  Part A: logit check
#   14.5  Part B: genuine new charters since 2000 (reads the full panel: every size)
#   14.6  Part B: survival with and without each condition
#   14.7  Part B: QCA
#   14.8  Part B: Cox check
#   14.9  slide numbers and files
#
# REQUIRES  M0_setup.R, 2_rural_counties.R, 3_callreport.R (cr), maps.R through its
#           base-geometry block (sites, county, dl, CACHE_DIR). PANEL_FILE (M0_setup.R).
#           Packages: data.table, survival, fixest, haven.
#           Avoid naming anything `q` or `first_q` (columns with those names exist).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(survival); library(fixest) })
stopifnot("run maps.R through its base-geometry block first" = exists("sites") && exists("county") && exists("dl"))
if (!exists("assert_universe")) source(file.path(CODE_DIR, "universe.R"))
setDT(cr); setDT(sites); setDT(county)
assert_universe(cr, "rq14.R")
OUT14 <- file.path(OUT_DIR, "rq14"); dir.create(OUT14, recursive = TRUE, showWarnings = FALSE)
lab <- function(x) sprintf("%dQ%d", (x - 1L) %/% 4L, (x - 1L) %% 4L + 1L)
TERR <- c("60", "66", "69", "72", "78")
QSTART <- 2012L * 4L + 2L                     # office data complete
QEND   <- max(cr$qidx)
cat("Office window:", lab(QSTART), "to", lab(QEND), "\n")                                    ## LOOK

## ---- 14.0  county population and the QCA helpers ---------------------------------------
co_file <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
              file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cpop <- fread(co_file, colClasses = "character", showProgress = FALSE)[, .(fips = paste0(STATEFP, COUNTYFP), pop = as.numeric(POPULATION))]
cpop[fips %in% c("02063", "02066"), fips := "02261"]
cpop <- cpop[, .(pop = sum(pop)), by = fips]
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
POP_MED <- median(cpop[fips %in% rural_f, pop])
cat("Rural counties:", length(rural_f), "| median rural county population:", round(POP_MED), "\n")   ## LOOK

## QCA: necessity -- share of survivors that had each condition (or its absence)
qca_nec <- function(d, conds, labs, outcome = "survived") {
  y <- d[[outcome]] == 1L
  rbindlist(lapply(conds, function(cn) rbindlist(lapply(c(TRUE, FALSE), function(pos) {
    x <- if (pos) d[[cn]] == 1L else d[[cn]] == 0L
    data.table(condition = paste0(if (pos) "" else "NOT: ", labs[cn]),
               consistency = round(sum(x & y) / sum(y), 3), coverage = round(sum(x & y) / sum(x), 3))
  }))))[order(-consistency)]
}
## QCA: sufficiency -- every combination of 1-3 conditions (each present or absent);
## keep those where >= min_cons of the cases had the outcome and the rate is at least
## min_lift times the overall rate; then keep only the simplest version of each.
qca_suff <- function(d, conds, labs, outcome = "survived", max_k = 3L, min_n = 5L, min_cons = 0.9, min_lift = 1.0) {
  y <- d[[outcome]] == 1L; base <- mean(y)
  lits <- c(conds, paste0("NOT_", conds))
  root <- function(l) sub("^NOT_", "", l)
  val  <- function(l) if (startsWith(l, "NOT_")) d[[root(l)]] == 0L else d[[root(l)]] == 1L
  out <- list()
  for (k in seq_len(max_k)) for (z in combn(lits, k, simplify = FALSE)) {
    if (anyDuplicated(root(z))) next
    x <- Reduce(`&`, lapply(z, val)); n <- sum(x)
    if (n < min_n) next
    cons <- sum(x & y) / n
    if (cons < min_cons || cons < min_lift * base) next
    out[[length(out) + 1L]] <- data.table(lits = list(z), k = k, cases = n, with_outcome = sum(x & y),
                                          consistency = round(cons, 3), coverage = round(sum(x & y) / sum(y), 3))
  }
  if (!length(out)) return(data.table(recipe = "none found", conditions = 0L, cases = 0L, with_outcome = 0L,
                                      consistency = NA_real_, coverage = NA_real_))
  s <- rbindlist(out)
  s[, keep := vapply(seq_len(.N), function(i) !any(vapply(seq_len(.N), function(j)
          j != i && k[j] < k[i] && all(lits[[j]] %in% lits[[i]]), logical(1))), logical(1))]
  s <- s[keep == TRUE]
  s[, recipe := vapply(lits, function(z) paste(ifelse(startsWith(z, "NOT_"), paste0("NOT ", labs[root(z)]), labs[z]),
                                                collapse = "  AND  "), character(1))]
  s[order(-coverage, k), .(recipe, conditions = k, cases, with_outcome, consistency, coverage)]
}
## plain comparison: outcome rate with and without each condition
by_cond <- function(d, conds, labs, outcome = "survived") rbindlist(lapply(conds, function(cn)
  data.table(condition = labs[cn], cases_with = sum(d[[cn]] == 1L),
             rate_with = round(100 * mean(d[[outcome]][d[[cn]] == 1L]), 1),
             rate_without = round(100 * mean(d[[outcome]][d[[cn]] == 0L]), 1))))[, gap := rate_with - rate_without][order(-gap)]

## ---- 14.1  Part A: entries into rural counties --------------------------------------------
in_q <- cr[qidx >= QSTART, .(cu_number, qidx)]
pres <- unique(sites[in_q, on = .(cu_number, qidx), nomatch = 0L][!is.na(fips) & fips %in% rural_f, .(fips, cu_number, qidx)])
nprov <- pres[, .(providers = uniqueN(cu_number)), by = .(fips, qidx)]
## an entry = the first quarter a credit union has an office in a rural county, at least a year
## after office data begin (so we know it was not there before)
ent <- pres[, .(e_q = min(qidx)), by = .(cu_number, fips)][e_q >= QSTART + 4L]
## drop "entries" by a credit union that itself first appears in the data within the year before:
## a charter conversion (new number), a credit union crossing the $1m floor, or a new charter.
## Their offices are not new to the county; genuine new charters are studied in Part B.
first_cu <- cr[, .(cu_first = min(qidx)), by = cu_number]
ent <- merge(ent, first_cu, by = "cu_number", all.x = TRUE)
cat("Dropped: credit union itself new to the data within a year of the 'entry':", ent[cu_first >= e_q - 4L, .N], "\n")   ## LOOK -- ~93
ent <- ent[cu_first < e_q - 4L][, cu_first := NULL]
cat("Entries into rural counties,", lab(QSTART + 4L), "on:", nrow(ent), "| credit unions:", uniqueN(ent$cu_number), "\n")   ## LOOK

## outcomes: office still there 2 / 5 years on (allowing one quarter of slack for reporting gaps)
pk <- pres[, .(cu_number, fips, qidx)]
for (k in c(8L, 20L)) {
  v <- paste0("alive_", k / 4L, "y")
  ent[, (v) := NA_integer_]
  ok <- which(ent$e_q + k <= QEND)
  look <- ent[ok, .(cu_number, fips, t1 = e_q + k - 1L, t2 = e_q + k)]
  hit <- pk[look, on = .(cu_number, fips, qidx >= t1, qidx <= t2), .(n = sum(!is.na(x.qidx))), by = .EACHI]
  set(ent, ok, v, as.integer(hit$n > 0))
}
cat("Followed 2 years:", sum(!is.na(ent$alive_2y)), "| survived:", round(100 * mean(ent$alive_2y, na.rm = TRUE), 1), "%",
    "| followed 5 years:", sum(!is.na(ent$alive_5y)), "| survived:", round(100 * mean(ent$alive_5y, na.rm = TRUE), 1), "%\n")   ## LOOK

## conditions at entry (the parent credit union in the quarter it entered)
last_q   <- cr[, .(last_cu = max(qidx)), by = cu_number]
par <- cr[, .(cu_number, e_q = qidx, assets_tot, networth_pct, roa_pct, g_members, hq_fips = fips, hq_rural = rural)]
ent <- merge(ent, par, by = c("cu_number", "e_q"), all.x = TRUE)
## competitors the quarter before entry
ent <- merge(ent, nprov[, .(fips, e_q = qidx + 1L, before = providers)], by = c("fips", "e_q"), all.x = TRUE)
ent[is.na(before), before := 0L]
## entered by merger: a credit union with an office in the county stopped reporting 0-2 quarters before
gone <- unique(merge(pres, last_q, by = "cu_number")[qidx == last_cu & last_cu < QEND, .(fips, gone_q = last_cu)])
look <- ent[, .(fips, lo = e_q - 2L, hi = e_q)]
mg <- gone[look, on = .(fips, gone_q >= lo, gone_q <= hi), .(n = sum(!is.na(x.gone_q))), by = .EACHI]
ent[, by_merger := as.integer(mg$n > 0)]
ent <- merge(ent, cpop, by = "fips", all.x = TRUE)

ent[, `:=`(c_large     = as.integer(assets_tot >= 500e6),
           c_capital   = as.integer(networth_pct >= 10),
           c_profit    = as.integer(roa_pct >= 0.5),
           c_growing   = as.integer(g_members > 0),
           c_rural_cu  = as.integer(hq_rural == 1L),
           c_instate   = as.integer(substr(hq_fips, 1, 2) == substr(fips, 1, 2)),
           c_merger    = by_merger,
           c_empty     = as.integer(before == 0L),
           c_crowded   = as.integer(before >= 3L),
           c_bigcounty = as.integer(pop >= POP_MED))]
LAB_A <- c(c_large = "Large credit union ($500m+)", c_capital = "Net worth 10%+", c_profit = "ROA 0.5%+",
           c_growing = "Membership growing", c_rural_cu = "Rural-based credit union", c_instate = "Based in the same state",
           c_merger = "Entered by merger", c_empty = "No other credit union there", c_crowded = "3+ credit unions already there",
           c_bigcounty = "County above rural median population")
CA <- names(LAB_A)
print(ent[, lapply(.SD, function(v) round(100 * mean(v, na.rm = TRUE), 1)), .SDcols = CA])          ## LOOK -- % of entries with each condition
cat("Entries missing a condition (no matching call report or no population):", ent[!complete.cases(ent[, ..CA]), .N], "\n")   ## LOOK

## ---- 14.2  Part A: survival with and without each condition ---------------------------------
A5 <- ent[!is.na(alive_5y) & complete.cases(ent[, ..CA])][, survived := alive_5y]
A2 <- ent[!is.na(alive_2y) & complete.cases(ent[, ..CA])][, survived := alive_2y]
cat("Part A, 5-year sample:", nrow(A5), "entries | survived", round(100 * mean(A5$survived), 1), "%\n")   ## LOOK
print(by_cond(A5, CA, LAB_A))                                                                   ## LOOK -- 5-year survival, with vs without
print(by_cond(A2, CA, LAB_A))                                                                   ## LOOK -- same, 2 years

## ---- 14.3  Part A: QCA ---------------------------------------------------------------------------
necA <- qca_nec(A5, CA, LAB_A)
print(necA[consistency >= 0.8])                                                                 ## LOOK -- 0.9+ = near-necessary
sufA <- qca_suff(A5, CA, LAB_A, min_cons = 0.9)
print(head(sufA, 12))                                                                           ## LOOK -- recipes for survival
A5[, failed := 1L - survived]
failA <- qca_suff(A5, CA, LAB_A, outcome = "failed", min_cons = 0.5, min_lift = 1.5)
print(head(failA, 8))                                                                           ## LOOK -- recipes for failure

## ---- 14.4  Part A: logit check (each condition holding the others constant) ------------------------
fA <- as.formula(paste("survived ~", paste(CA, collapse = " + ")))
mA <- feglm(fA, data = A5, family = binomial(), cluster = ~cu_number, notes = FALSE)
logitA <- data.table(condition = LAB_A[names(coef(mA))[-1]], odds_ratio = round(exp(coef(mA)[-1]), 2), p = signif(pvalue(mA)[-1], 2))
print(logitA[order(p)])                                                                         ## LOOK -- above 1 = more likely to stay

## ---- 14.5  Part B: genuine new charters since 2000 ----------------------------------------------
## cr starts in 2010 and stops at $1m, so read the panel directly: charter types 1-2, every size, 2000 on
hdr <- names(haven::read_dta(PANEL_FILE, n_max = 0))
yo_col <- grep("^year_opened", hdr, ignore.case = TRUE, value = TRUE)[1]
stopifnot("no year_opened field in the panel" = !is.na(yo_col))
colsB <- intersect(c("cu_number", "year", "quarter", "cu_type", "assets_tot", "members", "networth",
                     "state_code", "county_code", "limited_inc", yo_col), hdr)
pb <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(colsB))))
setnames(pb, yo_col, "yr_open")
pb[, `:=`(cu_number = as.numeric(cu_number), year = as.integer(year), quarter = as.integer(quarter),
          cu_type = suppressWarnings(as.integer(as.character(cu_type))),
          yr_open = suppressWarnings(as.integer(as.character(yr_open))))]
pb <- unique(pb[cu_type %in% c(1L, 2L) & year >= 2000L & !is.na(assets_tot)], by = c("cu_number", "year", "quarter"))
pb[, qidx := year * 4L + quarter]
pb[, `:=`(county_code = as.numeric(county_code), state_code = as.numeric(state_code))]
pb[county_code == 0, county_code := NA][state_code == 0, state_code := NA]
setorder(pb, cu_number, qidx)
pb[, `:=`(county_code = nafill(nafill(county_code, "locf"), "nocb"),
          state_code  = nafill(nafill(state_code,  "locf"), "nocb")), by = cu_number]
pb[, fips := sprintf("%02d%03d", as.integer(state_code), as.integer(county_code))]
if (exists("FIPS_FIX")) pb[FIPS_FIX, on = .(fips = old), fips := i.new]
QZB <- max(pb$qidx)
cat("Full panel:", lab(min(pb$qidx)), "to", lab(QZB), "|", uniqueN(pb$cu_number), "credit unions\n")   ## LOOK

## one row per credit union: first report, its conditions then, and how long it lasted
if (!"members" %in% names(pb))     pb[, members := NA_real_]
if (!"networth" %in% names(pb))    pb[, networth := NA_real_]
if (!"limited_inc" %in% names(pb)) pb[, limited_inc := NA]
hq_n <- pb[, .(hq_count = uniqueN(cu_number)), by = .(fips, qidx)]               # credit unions headquartered in the county
nc <- pb[, .(first_rep = min(qidx), last_rep = max(qidx), cu_type = cu_type[1], fips = fips[1],
             assets0 = assets_tot[1], members0 = members[1], nw0 = networth[1],
             lid0 = as.integer(limited_inc[1] %in% c(1, "1", "Y", TRUE)),
             year_opened = as.numeric(suppressWarnings(max(yr_open, na.rm = TRUE)))), by = cu_number]
nc[!is.finite(year_opened), year_opened := NA_real_]
## genuine start-up: first reports after 2000Q2 (small credit unions filed only in Q2/Q4 before 2003)
## and opened no earlier than the year before it first reports (rules out conversions and late filers)
nc <- nc[first_rep > 2000L * 4L + 2L & !is.na(year_opened) & year_opened >= (first_rep - 1L) %/% 4L - 1L]
nc <- nc[!substr(fips, 1, 2) %in% TERR]
nc <- merge(nc, hq_n[, .(fips, first_rep = qidx, hq_count)], by = c("fips", "first_rep"), all.x = TRUE)
nc <- merge(nc, county[, .(fips, rural24)], by = "fips", all.x = TRUE)
nc <- merge(nc, cpop, by = "fips", all.x = TRUE)
cat("Genuine new charters since 2000:", nrow(nc), "| rural:", nc[rural24 == 1L, .N], "\n")              ## LOOK
print(nc[, .N, by = .(entry_year = (first_rep - 1L) %/% 4L)][order(entry_year)])                       ## LOOK -- by year
for (k in c(20L, 40L)) {
  v <- paste0("alive_", k / 4L, "y")
  nc[, (v) := fifelse(first_rep + k <= QZB, as.integer(last_rep >= first_rep + k), NA_integer_)]
}
cat("Followed 5 years:", sum(!is.na(nc$alive_5y)), "| survived", round(100 * mean(nc$alive_5y, na.rm = TRUE), 1),
    "% | followed 10 years:", sum(!is.na(nc$alive_10y)), "| survived", round(100 * mean(nc$alive_10y, na.rm = TRUE), 1), "%\n")   ## LOOK

ASSET_MED <- median(nc$assets0, na.rm = TRUE); MEM_MED <- median(nc$members0, na.rm = TRUE)
cat("Start-up medians at first report: assets $", round(ASSET_MED / 1e3), "k | members", MEM_MED,
    "| net worth", round(median(nc$nw0, na.rm = TRUE), 1), "\n")                                       ## LOOK -- net worth should look like a % (~5-15)
nc[, `:=`(c_assets   = as.integer(assets0 >= ASSET_MED),
          c_members  = as.integer(members0 >= MEM_MED),
          c_capital  = as.integer(nw0 >= 7),
          c_rural    = as.integer(rural24 %in% 1L),
          c_bigcounty = as.integer(pop >= 50000),
          c_crowded  = as.integer(hq_count - 1L >= 3L),
          c_lid      = lid0,
          c_federal  = as.integer(cu_type == 1L),
          c_post2008 = as.integer(first_rep > 2008L * 4L + 4L))]
LAB_B <- c(c_assets = "Larger start (assets above median)", c_members = "Larger founding membership",
           c_capital = "Net worth 7%+ at first report", c_rural = "Rural county", c_bigcounty = "County of 50,000+ people",
           c_crowded = "3+ other credit unions based in the county", c_lid = "Low-income designation",
           c_federal = "Federal charter", c_post2008 = "Opened after 2008")
CB <- names(LAB_B)
CB <- CB[vapply(CB, function(cn) uniqueN(na.omit(nc[[cn]])) == 2L, logical(1))]   # drop a condition with no variation / no data
cat("Conditions used in Part B:", paste(LAB_B[CB], collapse = "; "), "\n")                          ## LOOK
print(nc[, lapply(.SD, function(v) round(100 * mean(v, na.rm = TRUE), 1)), .SDcols = CB])          ## LOOK -- % with each condition

## ---- 14.6  Part B: survival with and without each condition ---------------------------------
B5 <- nc[!is.na(alive_5y) & complete.cases(nc[, ..CB])][, survived := alive_5y]
cat("Part B, 5-year sample:", nrow(B5), "start-ups | survived", round(100 * mean(B5$survived), 1), "%\n")   ## LOOK
print(by_cond(B5, CB, LAB_B))                                                                  ## LOOK
B10 <- nc[!is.na(alive_10y) & complete.cases(nc[, ..CB])][, survived := alive_10y]
print(by_cond(B10, CB, LAB_B))                                                                 ## LOOK -- 10 years

## ---- 14.7  Part B: QCA ---------------------------------------------------------------------------
necB <- qca_nec(B5, CB, LAB_B)
print(necB[consistency >= 0.8])                                                                ## LOOK
sufB <- qca_suff(B5, CB, LAB_B, min_n = 4L, min_cons = 0.9)
print(head(sufB, 12))                                                                          ## LOOK -- recipes for survival
B5[, failed := 1L - survived]
failB <- qca_suff(B5, CB, LAB_B, outcome = "failed", min_n = 4L, min_cons = 0.6, min_lift = 1.3)
print(head(failB, 8))                                                                          ## LOOK -- recipes for failure

## ---- 14.8  Part B: Cox check ----------------------------------------------------------------------
nc[, `:=`(years = (pmin(last_rep, QZB) - first_rep + 1L) / 4, gone = as.integer(last_rep < QZB))]
fB <- as.formula(paste("Surv(years, gone) ~", paste(CB, collapse = " + ")))
mB <- coxph(fB, data = nc[complete.cases(nc[, ..CB])])
sB <- summary(mB)$coefficients
coxB <- data.table(condition = LAB_B[rownames(sB)], hazard_ratio = round(exp(sB[, "coef"]), 2), p = signif(sB[, "Pr(>|z|)"], 2))
print(coxB[order(p)])                                                                          ## LOOK -- below 1 = less likely to close

## ---- 14.9  slide numbers and files --------------------------------------------------------------
cat("\n=== SLIDE NUMBERS, Q14 ===\n")
cat(sprintf("Part A: %d entries into rural counties followed 5 years; %.0f%% still there.\n", nrow(A5), 100 * mean(A5$survived)))
cat(sprintf("Part B: %d genuine new charters since 2000 followed 5 years; %.0f%% still independent.\n", nrow(B5), 100 * mean(B5$survived)))
cat("Top recipe A:", sufA$recipe[1], "\nTop recipe B:", sufB$recipe[1], "\n")
fwrite(ent, file.path(OUT14, "rq14_A_entries.csv"));   fwrite(nc, file.path(OUT14, "rq14_B_new_charters.csv"))
fwrite(by_cond(A5, CA, LAB_A), file.path(OUT14, "rq14_A_by_condition.csv"))
fwrite(by_cond(B5, CB, LAB_B), file.path(OUT14, "rq14_B_by_condition.csv"))
fwrite(necA, file.path(OUT14, "rq14_A_necessary.csv")); fwrite(necB, file.path(OUT14, "rq14_B_necessary.csv"))
fwrite(sufA, file.path(OUT14, "rq14_A_recipes.csv"));   fwrite(sufB, file.path(OUT14, "rq14_B_recipes.csv"))
fwrite(failA, file.path(OUT14, "rq14_A_fail_recipes.csv")); fwrite(failB, file.path(OUT14, "rq14_B_fail_recipes.csv"))
fwrite(logitA, file.path(OUT14, "rq14_A_logit.csv"));  fwrite(coxB, file.path(OUT14, "rq14_B_cox.csv"))
cat("Files written to", OUT14, "\n")
