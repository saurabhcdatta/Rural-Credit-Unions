###############################################################################
# rq13.R  --  RQ13: Does adding a credit union to a thinly served rural county
#             increase coverage, or just change who provides it?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# THE IDEA
#   In a rural county with a single credit union (the "incumbent"), a second one
#   arriving could (a) add coverage -- two providers -- or (b) just give the
#   incumbent a merger partner next door, so it disappears and the county is back
#   to one provider under a different name. The hypothesis (H13): the arrival
#   RAISES the incumbent's chance of exiting, more so in small counties.
#
# WHAT EACH BLOCK DOES
#   13.0  set-up; county population (2020 census)
#   13.1  credit-union providers per rural county, every quarter 2012Q2 -> latest
#   13.2  sole-provider spells: county + incumbent, followed quarter by quarter
#   13.3  what happened after a second credit union arrived (8 quarters on):
#         coverage up / back to one (incumbent stayed) / replaced / none left
#   13.4  THE TEST: does arrival raise the incumbent's exit hazard? (Cox model,
#         time-varying arrival, x county size). Plus: does the incumbent leave
#         the county while staying in business?
#   13.5  merger follow-up: when a rural credit union disappears, does its county
#         still have a credit union office 2 and 5 years later?
#   13.6  Gate 0 for the agent-based model, slide numbers, files
#
# NOTES
#   - Providers = credit unions with an OFFICE in the county (headquarters or
#     branch). Banks are not counted (version 2.0).
#   - Office data are complete from 2012Q2 (RQ10), so the window starts there.
#   - An office is identified by credit union + site_id (site_id alone is reused).
#   - Variables avoid the names `q` and `first_q`: tables have columns with those names.
#
# REQUIRES  M0_setup.R, 2_rural_counties.R, 3_callreport.R (cr), and maps.R
#           through its base-geometry block (sites, county, dl, CACHE_DIR).
#           Packages: data.table, survival (ships with R).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(survival) })
stopifnot("run maps.R through its base-geometry block first" = exists("sites") && exists("county") && exists("dl"))
if (!exists("assert_universe")) source(file.path(CODE_DIR, "universe.R"))
setDT(cr); setDT(sites); setDT(county)
assert_universe(cr, "rq13.R")
OUT13 <- file.path(OUT_DIR, "rq13"); dir.create(OUT13, recursive = TRUE, showWarnings = FALSE)
lab <- function(x) sprintf("%dQ%d", (x - 1L) %/% 4L, (x - 1L) %% 4L + 1L)
QSTART <- 2012L * 4L + 2L                       # 2012Q2: office data complete
QEND   <- max(cr$qidx)
FOLLOW <- 8L                                    # quarters to follow after an arrival (2 years)
cat("Window:", lab(QSTART), "to", lab(QEND), "\n")                                     ## LOOK

## ---- 13.0  county population (2020 census) -------------------------------------------
co_file <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
              file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cpop <- fread(co_file, colClasses = "character", showProgress = FALSE)
cpop <- cpop[, .(fips = paste0(STATEFP, COUNTYFP), pop = as.numeric(POPULATION))]
cpop[fips %in% c("02063", "02066"), fips := "02261"]          # Alaska: two 2020 areas back to the old county
cpop <- cpop[, .(pop = sum(pop)), by = fips]
rural_cty <- merge(county[rural24 == 1L, .(fips)], cpop, by = "fips", all.x = TRUE)
## states + DC only (drop Puerto Rico and the island areas: 60 AS, 66 GU, 69 MP, 72 PR, 78 VI)
cat("Dropping territory counties:", rural_cty[substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78"), .N], "\n")   ## LOOK -- 18
rural_cty <- rural_cty[!substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78")]
cat("Rural counties:", nrow(rural_cty), "| missing population:", sum(is.na(rural_cty$pop)), "\n")   ## LOOK -- 1,556 / 0

## ---- 13.1  providers per rural county, every quarter ---------------------------------------
in_q <- cr[qidx >= QSTART, .(cu_number, qidx)]
off  <- sites[in_q, on = .(cu_number, qidx), nomatch = 0L][!is.na(fips) & fips %in% rural_cty$fips]
pres <- unique(off[, .(fips, cu_number, qidx)])                       # credit union present in county that quarter
nprov <- pres[, .(providers = uniqueN(cu_number)), by = .(fips, qidx)]
print(nprov[, table(pmin(providers, 4L))])                                              ## LOOK -- county-quarters with 1/2/3/4+ providers
cat("Rural counties ever with exactly one provider:", nprov[providers == 1L, uniqueN(fips)], "\n")   ## LOOK

## last quarter each credit union reports (an exit = last quarter before the panel ends)
last_q <- cr[, .(last_cu = max(qidx)), by = cu_number]
cu_cov <- cr[, .(cu_number, qidx, ln_assets = log(pmax(assets_tot, 1)),
                 nw  = if ("networth_pct" %in% names(cr)) networth_pct else networth,
                 roa = if ("roa_pct" %in% names(cr)) roa_pct else roa)]

## ---- 13.2  sole-provider spells -----------------------------------------------------------
## a spell starts in the first quarter (from 2012Q2) a county has exactly one provider;
## the incumbent is that credit union; it is followed while it keeps an office there
sole <- merge(nprov[providers == 1L], pres, by = c("fips", "qidx"))
t0s  <- sole[, .(t0 = min(qidx)), by = .(fips, incumbent = cu_number)]
t0s  <- t0s[t0s[, .I[which.min(t0)], by = fips]$V1]                     # one spell per county: the first
cat("Sole-provider spells (one per county):", nrow(t0s), "\n")                         ## LOOK

## quarter-by-quarter rows for each spell
grid <- t0s[, .(qidx = seq(t0, QEND)), by = .(fips, incumbent, t0)]
grid <- merge(grid, nprov, by = c("fips", "qidx"), all.x = TRUE)
grid[is.na(providers), providers := 0L]
grid <- merge(grid, pres[, .(fips, incumbent = cu_number, qidx, inc_here = TRUE)],
              by = c("fips", "incumbent", "qidx"), all.x = TRUE)
grid[is.na(inc_here), inc_here := FALSE]
grid <- merge(grid, last_q, by.x = "incumbent", by.y = "cu_number", all.x = TRUE)
setorder(grid, fips, qidx)
## arrival: first quarter after t0 with another credit union in the county
grid[, other_here := providers - as.integer(inc_here) > 0L]
grid[, arrival_q := { a <- qidx[other_here & qidx > t0]; if (length(a)) min(a) else NA_integer_ }, by = fips]
## spell ends at the incumbent's first quarter absent from the county
grid[, gone_q := { g <- qidx[!inc_here & qidx > t0]; if (length(g)) min(g) else NA_integer_ }, by = fips]
rows <- grid[is.na(gone_q) | qidx < gone_q]
rows[, `:=`(second  = as.integer(!is.na(arrival_q) & qidx >= arrival_q),
            exit_cu = as.integer(qidx == last_cu & last_cu < QEND),           # incumbent stops reporting altogether
            tstart  = qidx - t0, tstop = qidx - t0 + 1L)]
## robustness: count an arrival only from 2 quarters on, so a newcomer that shows up right
## before a merger (paperwork timing) cannot drive the result
rows[, second_l2 := as.integer(!is.na(arrival_q) & qidx >= arrival_q + 2L)]
## leaves the county while still in business: last row of a spell that ends before the incumbent exits
rows[, left_county := as.integer(qidx == max(qidx) & !is.na(gone_q[1]) & last_cu[1] >= gone_q[1]), by = fips]
rows <- merge(rows, rural_cty, by = "fips", all.x = TRUE)
rows <- merge(rows, cu_cov, by.x = c("incumbent", "qidx"), by.y = c("cu_number", "qidx"), all.x = TRUE)
rows[, log_pop := log(pop)]
cat("Spell-quarters:", nrow(rows), "| spells with an arrival:", rows[second == 1L, uniqueN(fips)],
    "| incumbent exits:", sum(rows$exit_cu), "| incumbent left the county:", sum(rows$left_county), "\n")   ## LOOK

## ---- 13.3  what happened after a second credit union arrived ----------------------------
## an arrival counts only if the incumbent was STILL THERE when the newcomer came;
## if the incumbent left first and someone else came later, that is a back-fill, not an arrival
arr <- unique(grid[!is.na(arrival_q) & (is.na(gone_q) | arrival_q < gone_q), .(fips, incumbent, arrival_q)])
backfill <- unique(grid[!is.na(gone_q) & (is.na(arrival_q) | arrival_q >= gone_q), .(fips, incumbent, gone_q)])
backfill[, refilled := mapply(function(f, g) any(pres$fips == f & pres$qidx >= g), fips, gone_q)]
cat("Arrivals while the incumbent was there:", nrow(arr),
    "| incumbent left first:", nrow(backfill), "of which another credit union later came:", sum(backfill$refilled), "\n")   ## LOOK
arr[, check_q := arrival_q + FOLLOW]
arr <- arr[check_q <= QEND]
chk <- merge(arr, nprov, by.x = c("fips", "check_q"), by.y = c("fips", "qidx"), all.x = TRUE)
chk[is.na(providers), providers := 0L]
chk <- merge(chk, pres[, .(fips, incumbent = cu_number, check_q = qidx, inc_still = TRUE)],
             by = c("fips", "incumbent", "check_q"), all.x = TRUE)
chk[is.na(inc_still), inc_still := FALSE]
chk[, outcome := fcase(providers >= 2L, "Coverage up: two or more providers",
                       providers == 1L & inc_still, "Back to one: the incumbent stayed, the newcomer left",
                       providers == 1L & !inc_still, "Replaced: the newcomer stayed, the incumbent is gone",
                       default = "No provider left")]
chk <- merge(chk, rural_cty, by = "fips", all.x = TRUE)
brks <- quantile(rural_cty$pop, c(0, 1/3, 2/3, 1), na.rm = TRUE)
SIZES <- c("Smallest third", "Middle third", "Largest third")
chk[, size := cut(pop, brks, include.lowest = TRUE, labels = SIZES)]
out13 <- chk[, .N, by = outcome][, pct := round(100 * N / sum(N), 1)][order(-N)]
print(out13)                                                                              ## LOOK -- the headline: coverage or swap?
print(dcast(chk[, .N, by = .(size, outcome)], outcome ~ size, value.var = "N", fill = 0))   ## LOOK -- does it differ by county size?

## ---- 13.4  THE TEST: does arrival raise the incumbent's exit hazard? -------------------------
est <- rows[!is.na(log_pop) & !is.na(ln_assets) & !is.na(nw) & !is.na(roa)]
est[, c_log_pop := log_pop - mean(log_pop)]                      # centred, so "second" = effect at average county size
m1 <- coxph(Surv(tstart, tstop, exit_cu) ~ second + ln_assets + nw + roa, data = est, cluster = incumbent)
m2 <- coxph(Surv(tstart, tstop, exit_cu) ~ second * c_log_pop + ln_assets + nw + roa, data = est, cluster = incumbent)
m3 <- coxph(Surv(tstart, tstop, left_county) ~ second + ln_assets + nw + roa, data = est, cluster = incumbent)
m4 <- coxph(Surv(tstart, tstop, exit_cu) ~ second_l2 + ln_assets + nw + roa, data = est, cluster = incumbent)
hr <- function(m, term) { s <- summary(m)$coefficients
  data.frame(term = term, hazard_ratio = round(exp(s[term, "coef"]), 3), p = signif(s[term, "Pr(>|z|)"], 2)) }
res13 <- rbind(cbind(model = "Exit, all counties",                               hr(m1, "second")),
               cbind(model = "Exit, at average county size",                     hr(m2, "second")),
               cbind(model = "Exit: extra effect per log-point of population",   hr(m2, "second:c_log_pop")),
               cbind(model = "Leaves the county (still in business)",            hr(m3, "second")),
               cbind(model = "Exit, arrival counted from 2 quarters on",         hr(m4, "second_l2")))
print(res13)                                                                              ## LOOK -- H13: hazard ratio > 1?
## by county size: a separate model in each third
est[, size := cut(pop, brks, include.lowest = TRUE, labels = SIZES)]
by_size <- rbindlist(lapply(SIZES, function(s) {
  d <- est[size == s]
  if (sum(d$exit_cu) < 5 || sum(d$second) == 0)
    return(data.table(size = s, hazard_ratio = NA_real_, p = NA_real_, exits = sum(d$exit_cu)))
  m  <- coxph(Surv(tstart, tstop, exit_cu) ~ second + ln_assets + nw + roa, data = d, cluster = incumbent)
  s2 <- summary(m)$coefficients
  data.table(size = s, hazard_ratio = round(exp(s2["second", "coef"]), 3), p = signif(s2["second", "Pr(>|z|)"], 2),
             exits = sum(d$exit_cu))
}))
print(by_size)                                                                            ## LOOK -- stronger in small counties?
## timing check: of the incumbent exits, how many came right after an arrival (a merger) vs later?
timing13 <- rows[exit_cu == 1L, .N, by = .(timing = fcase(second == 0L, "No arrival before exit",
                                                         second_l2 == 0L, "Arrival 0-1 quarters before exit",
                                                         default = "Arrival 2+ quarters before exit"))]
print(timing13)                                                                           ## LOOK -- 83 / 11 / 11

## ---- 13.5  merger follow-up: does the county keep an office? --------------------------------
## rural-headquartered credit unions that stopped reporting; the rural counties where they had an
## office in their last quarter; is there still ANY credit union office there 8 and 20 quarters later?
cr_hq <- cr[order(qidx), .(rural_hq = rural[.N]), by = cu_number]
gone  <- merge(last_q[last_cu < QEND & last_cu >= QSTART], cr_hq[rural_hq == 1L], by = "cu_number")
gone_cty <- unique(merge(gone, pres, by.x = c("cu_number", "last_cu"), by.y = c("cu_number", "qidx"))[, .(cu_number, fips, last_cu)])
any_office <- unique(off[, .(fips, qidx)])[, has := TRUE]
for (k in c(8L, 20L)) {
  v <- paste0("office_after_", k, "q")
  gone_cty[, chk_q := last_cu + k]
  gone_cty <- merge(gone_cty, any_office[, .(fips, chk_q = qidx, has)], by = c("fips", "chk_q"), all.x = TRUE)
  gone_cty[is.na(has), has := FALSE]
  gone_cty[chk_q > QEND, has := NA]                                  # not yet observable
  setnames(gone_cty, "has", v); gone_cty[, chk_q := NULL]
}
print(gone_cty[, .(county_exits = .N,
                   followed_2y = sum(!is.na(office_after_8q)),  office_2y_pct = round(100 * mean(office_after_8q,  na.rm = TRUE), 1),
                   followed_5y = sum(!is.na(office_after_20q)), office_5y_pct = round(100 * mean(office_after_20q, na.rm = TRUE), 1))])   ## LOOK

## ---- 13.6  Gate 0, slide numbers, files ------------------------------------------------------
h <- res13[1, ]
gate <- if (!is.na(h$hazard_ratio) && h$hazard_ratio >= 1.25 && h$p < 0.05) "MATERIAL: build the full agent-based model" else
        "NOT MATERIAL: a county-level cohort simulation is enough"
cat("\n=== GATE 0 (H13) ===\nArrival hazard ratio", h$hazard_ratio, "(p =", h$p, ") ->", gate, "\n")
cat("\n=== SLIDE NUMBERS, Q13 ===\n")
cat("Rural sole-provider counties followed:", nrow(t0s), "| a second credit union arrived (followed 2 years):", nrow(arr), "\n")
cat("Incumbent left first:", nrow(backfill), "| another credit union later came:", sum(backfill$refilled), "\n")
for (i in seq_len(nrow(out13))) cat(sprintf("  %s: %d (%.0f%%)\n", out13$outcome[i], out13$N[i], out13$pct[i]))
fwrite(out13,   file.path(OUT13, "rq13_after_arrival.csv"));  fwrite(chk,     file.path(OUT13, "rq13_arrivals_by_county.csv"))
fwrite(res13,   file.path(OUT13, "rq13_hazard.csv"));         fwrite(by_size, file.path(OUT13, "rq13_hazard_by_size.csv"))
fwrite(gone_cty, file.path(OUT13, "rq13_merger_followup.csv")); fwrite(timing13, file.path(OUT13, "rq13_exit_timing.csv"))
fwrite(unique(rows[, .(fips, incumbent, t0, arrival_q, gone_q, pop)]), file.path(OUT13, "rq13_spells.csv"))
cat("Files written to", OUT13, "\n")
