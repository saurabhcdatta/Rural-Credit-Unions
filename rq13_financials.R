###############################################################################
# rq13_financials.R  --  RQ13 add-on: what happens to the key financial metrics
#                        of the INCUMBENT and the NEWCOMER when a second credit
#                        union arrives in a one-credit-union rural county?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH BLOCK DOES
#   13.7  who the newcomer is: a branch of an existing credit union or a new
#         charter; how big it is next to the incumbent
#   13.8  were the incumbents that were later replaced already weaker when the
#         newcomer arrived?
#   13.9  before and after: the year before arrival vs years 1 and 2 after, for
#         incumbents (stayed / replaced) and newcomers. Each metric is shown
#         RELATIVE TO A BENCHMARK in the same quarter, so economy-wide swings
#         (rates, COVID) drop out:
#           incumbents  vs  the median sole-provider rural credit union that
#                           never saw a second arrival
#           newcomers   vs  the median credit union of all sizes
#   13.10 the formal test for incumbents that stayed: difference-in-differences
#         against sole-provider credit unions that never saw an arrival
#         (credit-union and quarter fixed effects, clustered by credit union)
#   13.11 slide numbers and files
#
# METRICS  return on assets, net worth ratio, loans/assets, and year-on-year growth in
#          assets, loans and members. Growth is set to missing in the quarter of a merger
#          and the four after it (acq_window), so absorbing another credit union does
#          not show up as "growth".
#
# REQUIRES  rq13.R run in this session (chk, pres, grid, t0s, rows, QSTART, QEND, OUT13).
#           Packages: data.table, fixest.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run rq13.R first" = exists("chk") && exists("pres") && exists("grid") && exists("t0s"))
WIN <- 8L                                                    # quarters either side of the arrival
MET <- c(roa_pct = "Return on assets (%)", networth_pct = "Net worth ratio (%)", lta = "Loans / assets (%)",
         g_assets = "Asset growth, year on year (%)", g_loans = "Loan growth, year on year (%)",
         g_members = "Member growth, year on year (%)")
GROWTH <- c("g_assets", "g_loans", "g_members")

## the metrics, one row per credit union per quarter
fin <- cr[, .(cu_number, qidx, roa_pct, networth_pct, lta = 100 * lns_tot / pmax(assets_tot, 1),
              g_assets, g_loans, g_members, acq_window, assets_tot, hq_fips = fips)]
fin[acq_window == 1L, (GROWTH) := NA_real_]                 # merger quarters are not growth
fin[, lta := pmin(pmax(lta, 0), 100)]

## ---- 13.7  who is the newcomer? -----------------------------------------------------------
ev <- chk[, .(fips, incumbent, arrival_q, outcome, size)]
ev[, group := fcase(outcome %like% "^Coverage up", "Stayed (coverage up)",
                    outcome %like% "^Replaced",    "Replaced",
                    default = "Back to one / none")]
nc <- merge(ev[, .(fips, incumbent, arrival_q)], pres, by.x = c("fips", "arrival_q"), by.y = c("fips", "qidx"))[cu_number != incumbent]
nc <- merge(nc, fin[, .(cu_number, arrival_q = qidx, nc_assets = assets_tot, nc_hq = hq_fips)], by = c("cu_number", "arrival_q"), all.x = TRUE)
nc <- nc[order(fips, -nc_assets)][, .SD[1], by = fips]       # if two arrived at once, the larger one
ev <- merge(ev, nc[, .(fips, newcomer = cu_number, nc_assets, nc_hq)], by = "fips", all.x = TRUE)
ev <- merge(ev, fin[, .(incumbent = cu_number, arrival_q = qidx, inc_assets = assets_tot)], by = c("incumbent", "arrival_q"), all.x = TRUE)
first_cu <- cr[, .(cu_first = min(qidx)), by = cu_number]
ev <- merge(ev, first_cu, by.x = "newcomer", by.y = "cu_number", all.x = TRUE)
ev[, newcomer_type := fifelse(cu_first >= arrival_q - 4L, "New charter", "Branch of an existing credit union")]
ev[, nc_hq_here := nc_hq == fips]
cat("Arrivals followed:", nrow(ev), "| newcomer identified:", ev[!is.na(newcomer), .N], "\n")      ## LOOK -- 92 / 92
print(ev[, .N, by = newcomer_type])                                                                ## LOOK
print(ev[, .(arrivals = .N,
             newcomer_hq_in_county_pct = round(100 * mean(nc_hq_here, na.rm = TRUE)),
             median_incumbent_assets_m = round(median(inc_assets, na.rm = TRUE) / 1e6, 1),
             median_newcomer_assets_m  = round(median(nc_assets,  na.rm = TRUE) / 1e6, 1),
             median_size_ratio = round(median(nc_assets / inc_assets, na.rm = TRUE), 1)), by = group])   ## LOOK -- how much bigger is the newcomer?

## ---- 13.8  were the replaced incumbents weaker going in? -----------------------------------
pre <- merge(ev[, .(cu_number = incumbent, arrival_q, group)], fin, by = "cu_number", allow.cartesian = TRUE)[
  qidx >= arrival_q - 4L & qidx <= arrival_q - 1L]
pre_tab <- pre[, c(.(incumbents = uniqueN(cu_number), assets_m = round(median(assets_tot, na.rm = TRUE) / 1e6, 1)),
                   lapply(.SD, function(v) round(median(v, na.rm = TRUE), 2))), by = group, .SDcols = names(MET)]
print(pre_tab)                                                                               ## LOOK -- the year before arrival, medians

## ---- 13.9  before and after, relative to a benchmark ---------------------------------------
arrived_f <- unique(grid[!is.na(arrival_q) & (is.na(gone_q) | arrival_q < gone_q), fips])
ctl_ids   <- t0s[!fips %in% arrived_f, unique(incumbent)]   # sole providers that never saw an arrival
ctl_ids   <- setdiff(ctl_ids, ev$incumbent)                  # ...and are not an incumbent elsewhere that did
cat("Benchmark sole-provider credit unions (never saw an arrival):", length(ctl_ids), "\n")  ## LOOK
bench_inc <- fin[cu_number %in% ctl_ids & qidx >= QSTART - WIN, lapply(.SD, median, na.rm = TRUE), by = qidx, .SDcols = names(MET)]
bench_all <- fin[qidx >= QSTART - WIN, lapply(.SD, median, na.rm = TRUE), by = qidx, .SDcols = names(MET)]
relative <- function(x, bench) {                               # metric minus the benchmark median that quarter
  for (m in names(MET)) set(x, j = m, value = x[[m]] - bench[[m]][match(x$qidx, bench$qidx)])
  x
}
event <- function(ids, bench) {
  x <- merge(ids, fin, by = "cu_number", allow.cartesian = TRUE)
  x[, k := qidx - arrival_q]
  relative(x[k >= -WIN & k <= WIN], bench)
}
inc_p <- event(ev[, .(cu_number = incumbent, fips, arrival_q, group)], bench_inc)
nc_p  <- event(ev[!is.na(newcomer), .(cu_number = newcomer, fips, arrival_q, group = newcomer_type)], bench_all)
PER <- c("Year before", "After: year 1", "After: year 2")
before_after <- function(x, role) {
  x[, per := fcase(k %between% c(-4L, -1L), PER[1], k %between% c(1L, 4L), PER[2], k %between% c(5L, 8L), PER[3])]
  long <- melt(x[!is.na(per)], id.vars = c("cu_number", "group", "per"), measure.vars = names(MET), variable.name = "metric")
  long <- long[, .(value = mean(value, na.rm = TRUE)), by = .(group, metric, per, cu_number)]       # one value per credit union
  out <- long[, .(value = round(mean(value, na.rm = TRUE), 2)), by = .(group, metric, per)]
  out[, per := factor(per, levels = PER)]
  out <- dcast(out, group + metric ~ per, value.var = "value")
  out[, change_by_year_2 := round(get(PER[3]) - get(PER[1]), 2)]
  out[, metric := MET[as.character(metric)]]
  cbind(role = role, out)
}
ba_inc <- before_after(inc_p, "Incumbent")
ba_nc  <- before_after(nc_p,  "Newcomer")
print(ba_inc[group != "Back to one / none"], nrows = 100)                                     ## LOOK -- incumbents (replaced ones have little "after")
print(ba_nc, nrows = 100)                                                                     ## LOOK -- newcomers

## ---- 13.10  the formal test for incumbents that stayed -------------------------------------
## treated: incumbents that stayed, 8 quarters either side (arrival quarter dropped)
## control: sole-provider credit unions that never saw an arrival, every quarter from 2012Q2
tr <- merge(ev[group == "Stayed (coverage up)", .(cu_number = incumbent, arrival_q)], fin, by = "cu_number")[
  qidx >= arrival_q - WIN & qidx <= arrival_q + WIN & qidx != arrival_q]
tr[, after := as.integer(qidx > arrival_q)]
ct <- fin[cu_number %in% ctl_ids & qidx >= QSTART][, after := 0L]
did_dt <- rbind(tr[, c("cu_number", "qidx", "after", names(MET)), with = FALSE],
                ct[, c("cu_number", "qidx", "after", names(MET)), with = FALSE])
did <- rbindlist(lapply(names(MET), function(m) {
  f <- feols(as.formula(paste(m, "~ after | cu_number + qidx")), data = did_dt, cluster = ~cu_number, notes = FALSE)
  ct_ <- coeftable(f)
  data.table(metric = MET[m], effect = round(ct_["after", "Estimate"], 2), std_error = round(ct_["after", "Std. Error"], 2),
             p = signif(ct_["after", "Pr(>|t|)"], 2), obs = nobs(f))
}))
print(did)                                                                                    ## LOOK -- effect of the arrival on incumbents that stayed

## ---- 13.11  slide numbers and files ----------------------------------------------------------
cat("\n=== SLIDE NUMBERS, Q13 FINANCIALS ===\n")
cat("Newcomers:", ev[newcomer_type == "Branch of an existing credit union", .N], "branches of existing credit unions,",
    ev[newcomer_type == "New charter", .N], "new charters | median newcomer is",
    ev[, round(median(nc_assets / inc_assets, na.rm = TRUE), 1)], "times the incumbent's assets\n")
for (i in seq_len(nrow(did))) cat(sprintf("  Incumbents that stayed, %s: %+.2f points (p = %s)\n", did$metric[i], did$effect[i], did$p[i]))
fwrite(ev,      file.path(OUT13, "rq13_fin_arrivals.csv"))
fwrite(pre_tab, file.path(OUT13, "rq13_fin_before_arrival.csv"))
fwrite(rbind(ba_inc, ba_nc, fill = TRUE), file.path(OUT13, "rq13_fin_before_after.csv"))
fwrite(did,     file.path(OUT13, "rq13_fin_did.csv"))
cat("Files written to", OUT13, "\n")
