###############################################################################
# rq19.R  --  RQ19: What brings credit union service to a rural county that has none,
#                   and which of those conditions can policy change?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# THE QUESTION, IN THREE PARTS
#   19A  Existing credit unions: when and where does an established credit union open its FIRST
#        office in a rural county with no credit union office, and which credit unions do it?
#        (94 of the 96 first-office events, 2013-2025)
#   19B  New charters: the 2 events where a brand-new credit union was the first -- listed, not modelled.
#   19C  From conditions to levers: one ranked table, each condition tagged by who can change it.
#
# FOUR METHODS (each block prints a ## LOOK line)
#   19.3  WHERE: county-year hazard model. Rows = rural counties with no office the year before;
#         event = first office arrives. Conditions measured the year before. Hazard ratio per 1 SD.
#   19.4  WHO: credit-union-year model. Event = the credit union opens in an unserved rural county.
#   19.5  HOW FAR: choice model. For each entry, the entrant's options = every unserved rural county
#         within 150 miles of its offices; which features made the chosen county the one?
#   19.6  THRESHOLDS: a decision tree on the county-years gives plain if-then rules, checked by
#         fitting on 2013-2020 and predicting 2021-2025.
#   19.7  RANKING: one table for the policy section.  19.8  Do entrants stay?  19.9  Files.
#
# REQUIRES  block 0.1 of rerun_rq1_6_V4.R in this session (cr, sites, county, OUT_DIR, CACHE_DIR, dl)
#           and RQ11_12_Support_Files.R run once (it writes focus_counties.csv and the ACS fields).
#           Optional: rq17_V3.R run (output/rq17/rq17_first_support.csv) adds CDFI/ECIP support.
# PACKAGES  data.table, fixest, survival, rpart (rpart ships with R)
# NOTE      Distances are straight-line miles between county population centres (Census 2020),
#           an approximation: good for ranking, not for exact travel distance.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest); library(survival); library(rpart) })
stopifnot("run block 0.1 of rerun_rq1_6_V4.R first" = exists("cr") && exists("sites") && exists("county") && exists("OUT_DIR"))
OUT19 <- file.path(OUT_DIR, "rq19"); dir.create(OUT19, recursive = TRUE, showWarnings = FALSE)
TERR  <- c("60", "66", "69", "72", "78")
YRS   <- 2013:2025                     # event years; conditions come from the year before (2012-2024)

## ---- 19.1  the events: first office in a rural county with none the year before ----------------
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
## year-end offices of every credit union, every county (Alaska's old Valdez-Cordova code folded into Chugach)
ye_all <- unique(sites[qidx %% 4L == 0L & !is.na(fips),
                       .(cu_number, fips = fifelse(fips == "02261", "02063", fips), year = (qidx - 1L) %/% 4L)])
occ  <- unique(ye_all[, .(fips, year)])                                   # county-years with any office
grid <- CJ(fips = rural_f, year = 2012:2025)
grid[, has := as.integer(paste(fips, year) %in% paste(occ$fips, occ$year))]
setorder(grid, fips, year)
grid[, prev := shift(has), by = fips]
grid[, had_before := as.integer(cumsum(shift(has, fill = 0L)) > 0L), by = fips]   # had an office at some earlier year (2012+)
risk <- grid[year %in% YRS & prev == 0L, .(fips, year, event = has, had_before)]
cat("County-years at risk:", nrow(risk), "| first-office events:", sum(risk$event), "in", risk[event == 1L, uniqueN(fips)], "counties\n")   ## LOOK -- 96 / 94

## who entered, and by which route
first_seen <- sites[, .(first_year = (min(qidx) - 1L) %/% 4L), by = cu_number]
ent <- merge(risk[event == 1L, .(fips, year)], ye_all, by = c("fips", "year"))
ent <- merge(ent, first_seen, by = "cu_number")
ent[, route := fifelse(first_year == year, "New charter", "Existing credit union")]
print(ent[, .(events = uniqueN(paste(fips, year)), credit_unions = uniqueN(cu_number)), by = route])   ## LOOK -- 94 / 2
print(risk[, .(at_risk = .N, events = sum(event), rate_pct = round(100 * mean(event), 2)), by = .(re_entry = had_before)])  ## LOOK -- re-entry vs never served
cat("\n19B -- the new-charter events (for case studies):\n"); print(ent[route == "New charter"])           ## LOOK

## ---- 19.2  conditions for every rural county-year ---------------------------------------------
## (a) county population centres and distances (miles) to every other county
cen_f <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
            file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cen <- fread(cen_f, colClasses = "character")[, .(fips = paste0(STATEFP, COUNTYFP), lat = as.numeric(LATITUDE), lon = as.numeric(LONGITUDE))]
hav <- function(la1, lo1, la2, lo2) { r <- pi / 180
  a <- sin((la2 - la1) * r / 2)^2 + cos(la1 * r) * cos(la2 * r) * sin((lo2 - lo1) * r / 2)^2
  3958.8 * 2 * asin(pmin(1, sqrt(a))) }
rc <- cen[fips %in% rural_f]
PAIR <- rbindlist(lapply(seq_len(nrow(rc)), function(i) {
  d <- hav(rc$lat[i], rc$lon[i], cen$lat, cen$lon)
  data.table(r = rc$fips[i], c = cen$fips[d <= 150], miles = d[d <= 150]) }))   # rural county r -> every county within 150 miles
cat("Rural counties with a centre:", uniqueN(PAIR$r), "of", length(rural_f), "| pairs within 150 miles:", nrow(PAIR), "\n")    ## LOOK

## (b) the nearest credit union office, and the credit unions around each county (year t)
near <- merge(PAIR[r != c], occ, by.x = "c", by.y = "fips", allow.cartesian = TRUE)
dist_y <- near[, .(miles_nearest = min(miles)), by = .(fips = r, year)]
cr_ye  <- cr[qidx %% 4L == 0L, .(cu_number, year = (qidx - 1L) %/% 4L, assets_tot, lid, g_members)]
around <- merge(PAIR[miles <= 50], ye_all, by.x = "c", by.y = "fips", allow.cartesian = TRUE)
around <- unique(around[, .(fips = r, year, cu_number)])
around <- merge(around, cr_ye, by = c("cu_number", "year"), all.x = TRUE)
nb_y <- around[, .(cu_50 = uniqueN(cu_number),                                   # credit unions with an office within 50 miles
                   big_50 = as.integer(any(assets_tot >= 1e8, na.rm = TRUE)),     # at least one with $100m+
                   grow_50 = sum(g_members > 0, na.rm = TRUE),                    # how many are growing members
                   lid_50 = as.integer(any(lid == 1L, na.rm = TRUE))), by = .(fips, year)]

## (c) population and growth (Census estimates; 2010-2020 and 2020-2024 vintages)
pe1 <- dl("https://www2.census.gov/programs-surveys/popest/datasets/2010-2020/counties/totals/co-est2020-alldata.csv",
          file.path(CACHE_DIR, "co-est2020-alldata.csv"))
pe2 <- dl("https://www2.census.gov/programs-surveys/popest/datasets/2020-2024/counties/totals/co-est2024-alldata.csv",
          file.path(CACHE_DIR, "co-est2024-alldata.csv"))
rd_pe <- function(f, yrs) { x <- fread(f, encoding = "Latin-1", colClasses = c(STATE = "character", COUNTY = "character"))
  x <- x[SUMLEV == 50]; x[, fips := paste0(STATE, COUNTY)]
  melt(x[, c("fips", paste0("POPESTIMATE", yrs)), with = FALSE], id.vars = "fips", variable.name = "year", value.name = "pop")[,
       year := as.integer(sub("POPESTIMATE", "", year))] }
pop <- rbind(rd_pe(pe1, 2010:2019), rd_pe(pe2, 2020:2024))
setorder(pop, fips, year); pop[, pop_gr3 := 100 * ((pop / shift(pop, 3L))^(1 / 3) - 1), by = fips]   # % a year over 3 years
cat("Population rows:", nrow(pop), "| years", min(pop$year), "-", max(pop$year), "\n")                ## LOOK

## (d) needs (ACS 2023, fixed): broadband, households without a car, poverty -- from the support files
fc <- fread(file.path(OUT_DIR, "rq11_12_support", "focus_counties.csv"), colClasses = c(county_fips = "character"))
fc <- fc[, .(fips = sprintf("%05d", as.integer(county_fips)), broadband = broadband_pct, no_car = no_car_pct, poverty = poverty_pct, focus_area)]

## (e) assemble: event in year t, conditions from year t-1
X <- merge(risk[, .(fips, year, xyear = year - 1L, event, had_before)], dist_y, by.x = c("fips", "xyear"), by.y = c("fips", "year"), all.x = TRUE)
X <- merge(X, nb_y, by.x = c("fips", "xyear"), by.y = c("fips", "year"), all.x = TRUE)
X <- merge(X, pop[, .(fips, xyear = year, pop, pop_gr3)], by = c("fips", "xyear"), all.x = TRUE)
X <- merge(X, fc, by = "fips", all.x = TRUE)
X[is.na(miles_nearest), miles_nearest := 150]                                    # nothing within 150 miles: cap
for (v in c("cu_50", "big_50", "grow_50", "lid_50")) set(X, which(is.na(X[[v]])), v, 0L)
X[, `:=`(log_pop = log(pop), state = substr(fips, 1, 2))]
print(X[, lapply(.SD, function(v) round(mean(is.na(v)) * 100, 1)), .SDcols = c("log_pop", "pop_gr3", "broadband", "poverty")])   ## LOOK -- % missing, should be ~0
print(X[, .(county_years = .N, events = sum(event), median_pop = median(as.numeric(pop), na.rm = TRUE),
            median_miles = round(median(miles_nearest), 1), median_cu_50 = median(as.numeric(cu_50))), by = event])   ## LOOK -- entered vs not

## ---- 19.3  WHERE: county-year hazard model ----------------------------------------------------
## Complementary log-log = discrete-time proportional hazards; year effects; clustered by state.
## Continuous conditions standardised, so exp(coef) = change in the yearly chance per 1 SD.
ZV <- c("log_pop", "pop_gr3", "miles_nearest", "cu_50", "grow_50", "broadband", "no_car", "poverty")
for (v in ZV) X[, (paste0("z_", v)) := (get(v) - mean(get(v), na.rm = TRUE)) / sd(get(v), na.rm = TRUE)]
f_cty <- event ~ z_log_pop + z_pop_gr3 + z_miles_nearest + z_cu_50 + z_grow_50 + big_50 + lid_50 + had_before + z_broadband + z_no_car + z_poverty | year
m_cty <- feglm(f_cty, data = X, family = binomial(link = "cloglog"), cluster = ~state)
print(etable(m_cty, digits = 3))
hr_cty <- data.table(term = names(coef(m_cty)), hr = round(exp(coef(m_cty)), 2),
                     lo = round(exp(confint(m_cty)[, 1]), 2), hi = round(exp(confint(m_cty)[, 2]), 2), p = signif(pvalue(m_cty), 2))
print(hr_cty[order(-abs(log(hr)))])                                                              ## LOOK -- hazard ratios: >1 raises the chance of a first office

## ---- 19.4  WHO: which credit unions open in an unserved rural county -----------------------------
## Credit-union-years 2013-2025 (credit unions with at least $1m), conditions the year before.
cu_off <- ye_all[, .(n_offices = .N), by = .(cu_number, year)]
## opportunity: unserved rural counties within 50 miles of the credit union's offices
unserved <- grid[has == 0L, .(r = fips, year)]
opp <- merge(ye_all, PAIR[miles <= 50, .(c, r)], by.x = "fips", by.y = "c", allow.cartesian = TRUE)
opp <- merge(unique(opp[, .(cu_number, year, r)]), unserved, by = c("r", "year"))
opp <- opp[, .(unserved_50 = uniqueN(r)), by = .(cu_number, year)]
did <- unique(ent[route == "Existing credit union", .(cu_number, year, entered = 1L)])
C <- cr[qidx %% 4L == 0L, .(cu_number, xyear = (qidx - 1L) %/% 4L, rural, lid, assets_tot, g_members, roa_pct, networth_pct)]
C <- C[xyear %in% (YRS - 1L)][, year := xyear + 1L]
C <- merge(C, cu_off[, .(cu_number, xyear = year, n_offices)], by = c("cu_number", "xyear"), all.x = TRUE)
C <- merge(C, opp[, .(cu_number, xyear = year, unserved_50)], by = c("cu_number", "xyear"), all.x = TRUE)
C <- merge(C, did, by = c("cu_number", "year"), all.x = TRUE)
for (v in c("unserved_50", "entered", "n_offices")) set(C, which(is.na(C[[v]])), v, 0L)
sf17 <- file.path(OUT_DIR, "rq17", "rq17_first_support.csv")
if (file.exists(sf17)) { fs <- fread(sf17)[, .(cu_number, first_year)]
  C <- merge(C, fs, by = "cu_number", all.x = TRUE); C[, supported := as.integer(!is.na(first_year) & first_year <= xyear)]; C[, first_year := NULL]
} else { cat("rq17_first_support.csv not found -- CDFI/ECIP support left out\n"); C[, supported := 0L] }
w <- function(x) { q <- quantile(x, c(.01, .99), na.rm = TRUE); pmin(pmax(x, q[1]), q[2]) }   # trim extreme growth/ROA
C[, `:=`(log_assets = log(assets_tot), g_mem_w = w(g_members), roa_w = w(roa_pct), nw_w = w(networth_pct),
         log_offices = log1p(n_offices), log_opp = log1p(unserved_50))]
for (v in c("log_assets", "g_mem_w", "roa_w", "nw_w", "log_offices", "log_opp")) C[, (paste0("z_", v)) := (get(v) - mean(get(v), na.rm = TRUE)) / sd(get(v), na.rm = TRUE)]
cat("Credit-union-years:", nrow(C), "| entries:", sum(C$entered), "\n")                                ## LOOK -- about 94
m_cu <- feglm(entered ~ z_log_assets + z_g_mem_w + z_roa_w + z_nw_w + z_log_offices + z_log_opp + lid + rural + supported | year,
              data = C, family = binomial(link = "cloglog"), cluster = ~cu_number)
print(etable(m_cu, digits = 3))
hr_cu <- data.table(term = names(coef(m_cu)), hr = round(exp(coef(m_cu)), 2),
                    lo = round(exp(confint(m_cu)[, 1]), 2), hi = round(exp(confint(m_cu)[, 2]), 2), p = signif(pvalue(m_cu), 2))
print(hr_cu[order(-abs(log(hr)))])                                                               ## LOOK -- which credit unions expand into empty counties

## ---- 19.5  HOW FAR: choice among the entrant's options ------------------------------------------
## For each entry by an existing credit union: options = unserved rural counties within 150 miles of
## its offices the year before. Conditional logit (one group per entry): what made the chosen one?
ch <- rbindlist(lapply(seq_len(nrow(ent[route == "Existing credit union"])), function(i) {
  e <- ent[route == "Existing credit union"][i]
  offs <- ye_all[cu_number == e$cu_number & year == e$year - 1L, fips]
  if (!length(offs)) return(NULL)
  o <- PAIR[c %in% offs, .(miles = min(miles)), by = r]
  o <- o[r %in% risk[year == e$year, fips]]                              # still unserved the year before
  if (!e$fips %in% o$r) return(data.table(r = e$fips, miles = NA_real_, id = i, year = e$year, chosen = 1L, out_of_range = 1L))
  o[, `:=`(id = i, year = e$year, chosen = as.integer(r == e$fips), out_of_range = 0L)]; o }))
cat("Entries with the chosen county beyond 150 miles of the entrant's offices:", ch[out_of_range == 1L, uniqueN(id)], "\n")   ## LOOK
ch <- ch[out_of_range == 0L]
ch <- merge(ch, X[, .(r = fips, year, xpop = log_pop, pop_gr3, cu_50, had_before, poverty, broadband)],
            by = c("r", "year"), all.x = TRUE)                                 # each option's conditions, the year before entry
ch[, miles10 := miles / 10]
cat("Choice groups:", uniqueN(ch$id), "| options per entry, median:", median(ch[, .N, by = id]$N), "\n")   ## LOOK
m_ch <- clogit(chosen ~ miles10 + xpop + pop_gr3 + cu_50 + had_before + poverty + broadband + strata(id), data = ch)
print(summary(m_ch)$conf.int[, c(1, 3, 4)])                                                      ## LOOK -- odds ratio per 10 miles is the distance gradient
or_ch <- data.table(term = rownames(summary(m_ch)$coefficients), or = round(exp(coef(m_ch)), 2), p = signif(summary(m_ch)$coefficients[, 5], 2))

## ---- 19.6  THRESHOLDS: plain if-then rules from a decision tree ---------------------------------
## Raw (unstandardised) conditions so the cut points read in people and miles. Balanced priors so the
## rare event (about 1% of county-years) can split the tree; leaf event rates printed from the data.
TV <- c("pop", "pop_gr3", "miles_nearest", "cu_50", "big_50", "had_before", "poverty", "broadband", "no_car")
tr <- rpart(factor(event) ~ ., data = X[, c("event", TV), with = FALSE], method = "class",
            parms = list(prior = c(0.5, 0.5)), control = rpart.control(cp = 0.01, minbucket = 150, maxdepth = 4))
print(tr)                                                                                        ## LOOK -- the splits
X[, leaf := tr$where]
rules <- X[, .(county_years = .N, events = sum(event), yearly_chance_pct = round(100 * mean(event), 2),
               median_pop = median(as.numeric(pop), na.rm = TRUE), median_miles = round(median(miles_nearest), 1)), by = leaf][order(-yearly_chance_pct)]
print(rules)                                                                                     ## LOOK -- leaves ranked by chance of a first office
## out-of-sample check: fit the hazard model on 2013-2020, predict 2021-2025
auc <- function(y, s) { r <- rank(s); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
m_tr <- feglm(event ~ z_log_pop + z_pop_gr3 + z_miles_nearest + z_cu_50 + z_grow_50 + big_50 + had_before + z_poverty,
              data = X[year <= 2020], family = binomial(link = "cloglog"))
te <- X[year >= 2021]
te <- te[complete.cases(te[, .(z_log_pop, z_pop_gr3, z_miles_nearest, z_cu_50, z_grow_50, big_50, had_before, z_poverty)])]
te[, score := predict(m_tr, newdata = te, type = "link")]
cat(sprintf("Out-of-sample AUC 2021-2025: %.2f (0.5 = coin flip; 0.7+ = useful targeting)\n", auc(te$event, te$score)))   ## LOOK

## ---- 19.7  RANKING: one table for the policy section ---------------------------------------------
## Effect = hazard ratio per 1 SD (or for switching a yes/no condition on). 'control' says who can move it.
lab <- c(z_log_pop = "County population (log)", z_pop_gr3 = "County population growth",
         z_miles_nearest = "Miles to nearest credit union office", z_cu_50 = "Credit unions within 50 miles",
         z_grow_50 = "Growing credit unions within 50 miles", big_50 = "A $100m+ credit union within 50 miles",
         lid_50 = "A low-income-designated credit union within 50 miles", had_before = "County had an office before (re-entry)",
         z_broadband = "Broadband subscription", z_no_car = "Households without a car", z_poverty = "Poverty rate",
         z_log_assets = "Credit union size (log assets)", z_g_mem_w = "Credit union member growth", z_roa_w = "Credit union ROA",
         z_nw_w = "Credit union net worth ratio", z_log_offices = "Credit union branch network (log offices)",
         z_log_opp = "Unserved rural counties within 50 miles of its offices", lid = "Low-income designation",
         rural = "Headquartered in a rural county", supported = "CDFI Fund or ECIP support")
ctl <- c(z_log_pop = "Targeting (fixed)", z_pop_gr3 = "Targeting (fixed)", z_miles_nearest = "Targeting (fixed)",
         z_cu_50 = "Partly NCUA (mergers, charters)", z_grow_50 = "Context", big_50 = "Partly NCUA (mergers)",
         lid_50 = "NCUA lever (LID)", had_before = "Targeting (fixed)", z_broadband = "Others (broadband policy)",
         z_no_car = "Context", z_poverty = "Context", z_log_assets = "Context", z_g_mem_w = "Context", z_roa_w = "Context",
         z_nw_w = "Context", z_log_offices = "Context", z_log_opp = "Partly NCUA (field of membership)", lid = "NCUA lever (LID)",
         rural = "Context", supported = "Treasury / NCUA grants")
rank19 <- rbind(hr_cty[, .(model = "Where (county)", term, effect = hr, lo, hi, p)],
                hr_cu[,  .(model = "Who (credit union)", term, effect = hr, lo, hi, p)])
rank19[, `:=`(condition = lab[term], control = ctl[term], strength = round(abs(log(effect)), 2),
              signal = fcase(p < 0.05, "strong", p < 0.10, "suggestive", default = "none"))]
rank19 <- rank19[order(factor(signal, levels = c("strong", "suggestive", "none")), -strength)]
print(rank19[, .(model, condition, effect, lo, hi, p, signal, control)])                          ## LOOK -- THE RANKED LIST
cat("Distance gradient (choice model): odds of choosing a county x", or_ch[term == "miles10", or], "per extra 10 miles\n")   ## LOOK

## ---- 19.8  Do entrants stay? ------------------------------------------------------------------
st <- ent[route == "Existing credit union" & year <= 2022]
st[, still_3y := as.integer(paste(cu_number, fips, year + 3L) %in% paste(ye_all$cu_number, ye_all$fips, ye_all$year))]
st[, county_served_3y := as.integer(paste(fips, year + 3L) %in% paste(occ$fips, occ$year))]
print(st[, .(entries = .N, entrant_still_there_pct = round(100 * mean(still_3y), 1),
             county_still_served_pct = round(100 * mean(county_served_3y), 1))])                 ## LOOK -- compare RQ14's 86% at five years

## ---- 19.9  slide numbers and files -----------------------------------------------------------
cat("\n==== RQ19 SLIDE NUMBERS ====\n")
print(risk[, .(at_risk = .N, events = sum(event))]); print(ent[, .(events = uniqueN(paste(fips, year))), by = route])
print(rank19[signal != "none", .(model, condition, effect, p, control)])
fwrite(risk, file.path(OUT19, "rq19_risk_set.csv")); fwrite(ent, file.path(OUT19, "rq19_entries.csv"))
fwrite(hr_cty, file.path(OUT19, "rq19_county_model.csv")); fwrite(hr_cu, file.path(OUT19, "rq19_cu_model.csv"))
fwrite(or_ch, file.path(OUT19, "rq19_choice_model.csv")); fwrite(rules, file.path(OUT19, "rq19_tree_leaves.csv"))
fwrite(rank19, file.path(OUT19, "rq19_ranked_conditions.csv"))
fwrite(X[, .(fips, year, event, had_before, pop, pop_gr3, miles_nearest, cu_50, big_50, poverty, broadband, focus_area)],
       file.path(OUT19, "rq19_county_years.csv"))                                     # county-level only: safe for maps
cat("RQ19 files written to", OUT19, "\n")

## ---- 19.10  robustness: county model without population growth (keeps event year 2013) --------
m_cty2 <- feglm(event ~ z_log_pop + z_miles_nearest + z_cu_50 + z_grow_50 + big_50 + lid_50 + had_before + z_broadband + z_no_car + z_poverty | year,
                data = X, family = binomial(link = "cloglog"), cluster = ~state)
print(data.table(term = names(coef(m_cty2)), hr = round(exp(coef(m_cty2)), 2), p = signif(pvalue(m_cty2), 2))[order(p)])   ## LOOK -- same two conditions lead?
cat("Observations:", nobs(m_cty2), "(vs", nobs(m_cty), "with growth)\n")

## ---- 19.11  files for maps 32-33 --------------------------------------------------------------
## (a) every rural county with no office at end-2024: predicted chance of a first office in 2025 + tier
now25 <- copy(X[year == 2025])
## Use the AVERAGE year effect, not 2025's alone: a single year with many (or few) first offices
## would shift every county's chance. Check: the mean prediction should sit near the observed rate.
fe <- fixef(m_cty)$year
print(round(exp(fe - mean(fe)), 2))                                                              ## LOOK -- year effects relative to average (2025 high?)
now25[, xb := predict(m_cty, newdata = now25, type = "link") - fe[["2025"]] + mean(fe)]
now25[, chance_pct := 100 * (1 - exp(-exp(xb)))]
cat(sprintf("Mean predicted chance %.2f%% vs observed 2013-2025 rate %.2f%%\n", mean(now25$chance_pct, na.rm = TRUE), 100 * mean(X$event)))   ## LOOK -- should be close
now25[, tier := fcase(pop >= 10815.5 & pop_gr3 >= -0.1065, "A: reachable (11,000+ people, not shrinking)",
                      (pop < 10815.5 & no_car < 7.15 & (miles_nearest >= 20.7 | pop < 7134.5)) |
                      (pop < 10815.5 & no_car >= 7.15 & poverty >= 25.55) |
                      (pop >= 10815.5 & pop_gr3 < -0.1065 & (poverty < 11.4 | pop >= 23682)), "C: out of the market's reach",
                      default = "B: in between")]
print(now25[, .(counties = .N, median_chance_pct = round(median(chance_pct, na.rm = TRUE), 2), people_m = round(sum(pop, na.rm = TRUE) / 1e6, 2),
                focus_counties = sum(focus_area %in% c("Appalachia", "Other high-need", "Lower Mississippi", "Far and dense", "Georgia", "East Texas"))), by = tier][order(tier)])   ## LOOK -- tiers today
fwrite(now25[, .(fips, chance_pct = round(chance_pct, 3), tier, pop, miles_nearest, had_before, focus_area)], file.path(OUT19, "rq19_county_chance_2025.csv"))

## (b) every first office by an existing credit union, linked to the entrant's nearest office the year before
ex <- ent[route == "Existing credit union"]
steps <- rbindlist(lapply(seq_len(nrow(ex)), function(i) { e <- ex[i]
  offs <- ye_all[cu_number == e$cu_number & year == e$year - 1L, fips]
  o <- PAIR[r == e$fips & c %in% offs]
  if (!nrow(o)) return(data.table(to = e$fips, from = NA_character_, miles = NA_real_, year = e$year))
  o <- o[which.min(miles)]; data.table(to = e$fips, from = o$c, miles = round(o$miles, 1), year = e$year) }))
steps <- merge(steps, risk[event == 1L, .(to = fips, year, re_entry = had_before)], by = c("to", "year"), all.x = TRUE)
print(steps[, .(entries = .N, median_miles = median(miles, na.rm = TRUE), within_30_pct = round(100 * mean(miles <= 30, na.rm = TRUE), 1),
                within_50_pct = round(100 * mean(miles <= 50, na.rm = TRUE), 1), no_origin = sum(is.na(miles)))])                        ## LOOK -- how far the steps are
fwrite(steps, file.path(OUT19, "rq19_entry_steps.csv"))

## ---- 19.12  candidate list (INTERNAL -- credit-union level, keep on the NCUA network) -----------
## For each unserved rural county: rural-headquartered credit unions with growing membership and an
## office within 30 miles at end-2024 -- the vehicles the prescription points to.
cand <- merge(PAIR[miles <= 30 & r %in% now25$fips & r != c], ye_all[year == 2024L], by.x = "c", by.y = "fips", allow.cartesian = TRUE)
cand <- cand[, .(miles = round(min(miles), 1)), by = .(fips = r, cu_number)]
cand <- merge(cand, cr[qidx == max(qidx), .(cu_number, rural, assets_m = round(assets_tot / 1e6, 1), g_members, lid)], by = "cu_number")
cand <- merge(cand[rural == 1L & g_members > 0], now25[, .(fips, chance_pct = round(chance_pct, 2), tier, pop)], by = "fips")
setorder(cand, tier, -chance_pct, miles)
print(cand[, .(unserved_counties_with_a_candidate = uniqueN(fips), candidate_credit_unions = uniqueN(cu_number)), by = tier][order(tier)])  ## LOOK
cat("Unserved counties at end-2024:", nrow(now25), "| with at least one candidate within 30 miles:", uniqueN(cand$fips), "\n")       ## LOOK
fwrite(cand, file.path(OUT19, "rq19_candidate_credit_unions_INTERNAL.csv"))
