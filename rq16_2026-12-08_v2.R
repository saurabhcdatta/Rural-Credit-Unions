###############################################################################
# rq16.R  --  RQ16: Why do rural credit unions disappear, and what helps those
#             in difficulty recover?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# THREE PARTS
#   (a) How they ended (2000 on): healthy merger, distressed merger, closed while
#       distressed (likely liquidation), closed with no merger found.
#   (b) Warning signs: the five year-ends before exit, against rural credit unions that
#       carried on (same years); which measures turn first; a hazard model of exit.
#   (c) Recovery: rural credit unions that hit difficulty (net worth under 7%, or losses
#       two years running). Three years on: recovered, still struggling, or exited.
#       Which policy tools and local conditions go with recovery?
#       Policy tools from the panel: low-income designation (held / newly gained),
#       subordinated debt or secondary capital, field-of-membership expansion (potential
#       members up 25%+), minority depository institution (2012 on).
#   Associations, not proof that a policy caused recovery. NCUA grants, CDFI status,
#   local economy and banks come in version 2.0.
#
# BLOCKS
#   16.0  set-up, county population 2000-2024, helper functions
#   16.1  the panel: every size, charter types 1-2, 2000 on
#   16.2  (a) exits: conversions removed, mergers identified, health at exit, endings
#   16.3  (b) warning signs: event years before exit vs carrying-on rural credit unions
#   16.4  (b) hazard of exit (distressed exit vs healthy merger)
#   16.5  (c) difficulty episodes and what happened three and five years later
#   16.6  (c) what goes with recovery: with/without, necessary, recipes, logit
#   16.7  slide numbers and files
#
# REQUIRES  M0_setup.R (PANEL_FILE, FIPS_FIX), 2_rural_counties.R (county), maps.R through
#           its base-geometry block (dl, CACHE_DIR). co-est00int-tot.csv, co-est2019-alldata.csv
#           and co-est2024-alldata.csv in CACHE_DIR (saved for RQ14).
#           Packages: data.table, fixest, haven.
#           No variable named `q` or `first_q`.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run M0_setup.R, 2_rural_counties.R and maps.R (base geometry) first" =
            exists("PANEL_FILE") && exists("county") && exists("CACHE_DIR"))
setDT(county)
OUT16 <- file.path(OUT_DIR, "rq16"); dir.create(OUT16, recursive = TRUE, showWarnings = FALSE)
lab  <- function(x) sprintf("%dQ%d", (x - 1L) %/% 4L, (x - 1L) %% 4L + 1L)
TERR <- c("60", "66", "69", "72", "78")
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% TERR, fips]
cat("Rural counties:", length(rural_f), "\n")                                                  ## LOOK -- 1,556

## ---- 16.0  county population 2000-2024 and helpers ----------------------------------------
rd_pop <- function(f) {
  x <- fread(f, colClasses = "character", encoding = "Latin-1", showProgress = FALSE)[as.integer(SUMLEV) == 50L]
  x[, fips := sprintf("%02d%03d", as.integer(STATE), as.integer(COUNTY))]
  pc <- grep("^POPESTIMATE[0-9]{4}$", names(x), value = TRUE)
  m <- melt(x[, c("fips", pc), with = FALSE], id.vars = "fips", variable.factor = FALSE)
  m[, .(fips, year = as.integer(sub("POPESTIMATE", "", variable)), pop = as.numeric(value))]
}
pf <- file.path(CACHE_DIR, c("co-est00int-tot.csv", "co-est2019-alldata.csv", "co-est2024-alldata.csv"))
stopifnot("population files missing from CACHE_DIR (see rq14_growth.R)" = all(file.exists(pf)))
popy <- rbind(rd_pop(pf[1])[year <= 2009L], rd_pop(pf[2])[year %between% c(2010L, 2019L)], rd_pop(pf[3])[year >= 2020L])
popy[fips %in% c("02063", "02066"), fips := "02261"]
if (exists("FIPS_FIX")) popy[FIPS_FIX, on = .(fips = old), fips := i.new]
popy <- popy[, .(pop = sum(pop)), by = .(fips, year)]
cat("Population panel:", min(popy$year), "to", max(popy$year), "\n")                           ## LOOK -- 2000 to 2024
pop_at <- function(f, yr) popy[data.table(fips = f, year = pmin(pmax(yr, min(popy$year)), max(popy$year))), on = .(fips, year), x.pop]
pop_g5 <- function(f, yr) {                                                                     # annual % growth over the 5 years to yr
  y1 <- pmin(yr, max(popy$year)); y0 <- pmax(y1 - 5L, min(popy$year))
  g <- 100 * ((pop_at(f, y1) / pop_at(f, y0))^(1 / pmax(y1 - y0, 1)) - 1); g[y1 == y0] <- NA; g
}

## QCA and comparison helpers (as in rq14.R)
by_cond <- function(d, conds, labs, outcome = "ok") rbindlist(lapply(conds, function(cn)
  data.table(condition = labs[cn], cases_with = sum(d[[cn]] == 1L),
             rate_with = round(100 * mean(d[[outcome]][d[[cn]] == 1L]), 1),
             rate_without = round(100 * mean(d[[outcome]][d[[cn]] == 0L]), 1))))[, gap := rate_with - rate_without][order(-gap)]
qca_nec <- function(d, conds, labs, outcome = "ok") {
  y <- d[[outcome]] == 1L
  rbindlist(lapply(conds, function(cn) rbindlist(lapply(c(TRUE, FALSE), function(pos) {
    x <- if (pos) d[[cn]] == 1L else d[[cn]] == 0L
    data.table(condition = paste0(if (pos) "" else "NOT: ", labs[cn]),
               consistency = round(sum(x & y) / sum(y), 3), coverage = round(sum(x & y) / sum(x), 3)) }))))[order(-consistency)]
}
qca_suff <- function(d, conds, labs, outcome = "ok", max_k = 3L, min_n = 5L, min_cons = 0.8, min_lift = 1.2) {
  y <- d[[outcome]] == 1L; base <- mean(y)
  lits <- c(conds, paste0("NOT_", conds)); root <- function(l) sub("^NOT_", "", l)
  val <- function(l) if (startsWith(l, "NOT_")) d[[root(l)]] == 0L else d[[root(l)]] == 1L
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
  if (!length(out)) return(data.table(recipe = "none found"))
  s <- rbindlist(out)
  s[, keep := vapply(seq_len(.N), function(i) !any(vapply(seq_len(.N), function(j)
    j != i && k[j] < k[i] && all(lits[[j]] %in% lits[[i]]), logical(1))), logical(1))]
  s <- s[keep == TRUE]
  s[, recipe := vapply(lits, function(z) paste(ifelse(startsWith(z, "NOT_"), paste0("NOT ", labs[root(z)]), labs[z]),
                                                collapse = "  AND  "), character(1))]
  s[order(-coverage, k), .(recipe, conditions = k, cases, with_outcome, consistency, coverage)]
}
informative <- function(d, conds, outcome = "ok") conds[vapply(conds, function(cn) {
  a <- d[[outcome]][d[[cn]] == 1L]; b <- d[[outcome]][d[[cn]] == 0L]
  length(a) > 2 && length(b) > 2 && mean(a) > 0 && mean(a) < 1 && mean(b) > 0 && mean(b) < 1 }, logical(1))]

## ---- 16.1  the panel ------------------------------------------------------------------------
NUMV <- c("state_code", "county_code", "assets_tot", "members", "members_pot", "lns_tot", "dep_tot", "networth",
          "roa", "dq_rate", "subdebt", "acquiredcu", "acquiredcu_ct")
WANT <- c("cu_number", "year", "quarter", "cu_type", NUMV, "limited_inc", "ismdi", "outcome", "reason")
hdr <- names(haven::read_dta(PANEL_FILE, n_max = 0))
cat("Fields not in the panel (left blank):", paste(setdiff(WANT, hdr), collapse = ", "), "\n")       ## LOOK -- ideally none
p <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(intersect(WANT, hdr)))))
for (v in setdiff(WANT, names(p))) p[, (v) := NA]
p[, `:=`(cu_number = as.numeric(cu_number), year = as.integer(year), quarter = as.integer(quarter),
         cu_type = suppressWarnings(as.integer(as.character(cu_type))))]
for (v in NUMV) set(p, j = v, value = suppressWarnings(as.numeric(as.character(p[[v]]))))
p <- unique(p[cu_type %in% c(1L, 2L) & year >= 2000L & !is.na(assets_tot)], by = c("cu_number", "year", "quarter"))
p[, qidx := year * 4L + quarter]
p[county_code == 0, county_code := NA][state_code == 0, state_code := NA]
setorder(p, cu_number, qidx)
p[, `:=`(county_code = nafill(nafill(county_code, "locf"), "nocb"),
         state_code  = nafill(nafill(state_code,  "locf"), "nocb")), by = cu_number]
p[, fips := sprintf("%02d%03d", as.integer(state_code), as.integer(county_code))]
if (exists("FIPS_FIX")) p[FIPS_FIX, on = .(fips = old), fips := i.new]
p[, `:=`(rural = as.integer(fips %in% rural_f),
         lid = as.integer(limited_inc %in% c(1, "1", "Y", "y", TRUE)),
         mdi = as.integer(ismdi %in% c(1, "1", "Y", "y", TRUE)))]
lag4 <- function(x, qq) x[match(qq - 4L, qq)]
p[, `:=`(mem_l4 = lag4(members, qidx), ast_l4 = lag4(assets_tot, qidx)), by = cu_number]
p[, `:=`(g_mem = 100 * log(members / mem_l4), g_ast = 100 * log(assets_tot / ast_l4),
         lts = 100 * lns_tot / dep_tot, ln_assets = log(pmax(assets_tot, 1)))]
for (v in c("g_mem", "g_ast", "lts")) set(p, which(!is.finite(p[[v]])), v, NA_real_)
p[, `:=`(g_mem = pmin(pmax(g_mem, -100), 100), g_ast = pmin(pmax(g_ast, -100), 100), lts = pmin(pmax(lts, 0), 300))]
QZ <- max(p$qidx)
cat("Panel:", lab(min(p$qidx)), "to", lab(QZ), "|", uniqueN(p$cu_number), "credit unions\n")       ## LOOK
print(p[, .(networth = median(networth, na.rm = TRUE), roa = median(roa, na.rm = TRUE), dq_rate = median(dq_rate, na.rm = TRUE),
            lid_pct = round(100 * mean(lid), 1), subdebt_pct = round(100 * mean(subdebt > 0, na.rm = TRUE), 2))])   ## LOOK -- networth ~11, roa ~0.5 (percent)

cu_s <- p[, .(first_rep = min(qidx), last_rep = max(qidx), fips = fips[.N], state = state_code[.N], rural_last = rural[.N],
              assets_first = assets_tot[1], assets_last = assets_tot[.N], members_last = members[.N]), by = cu_number]

## ---- 16.2  (a) how they ended -------------------------------------------------------------------
ex <- cu_s[last_rep < QZ]
## charter conversions: a new number appears in the same county 0-3 quarters later with similar assets
newc <- cu_s[first_rep > min(p$qidx) + 2L, .(new_cu = cu_number, fips, first_rep, a1 = assets_first)]
ex[, `:=`(lo = last_rep, hi = last_rep + 3L)]
cv <- newc[ex, on = .(fips, first_rep >= lo, first_rep <= hi), .(cu_number = i.cu_number, new_cu = x.new_cu, a1 = x.a1, a0 = i.assets_last), nomatch = 0L]
conv_ids <- unique(cv[new_cu != cu_number & a1 / a0 > 0.75 & a1 / a0 < 1.33, cu_number])
cat("Exits since 2000:", nrow(ex), "| charter conversions removed:", length(conv_ids), "\n")      ## LOOK

## how each ended: NCUA's own codes on the last report
##   outcome (letter codes, no labels in the panel; reading used here -- CONFIRM with the codebook):
##     MC = merger completed (voluntary)       AC / EC / SC = assisted / emergency / supervisory merger
##     LC / L = liquidation                    P / PC = purchase and assumption (failure resolution)
##     CA / CC / other = conversion or charter cancellation
##   reason (labelled in the panel): 1 sponsor support, 2 loss/declining field of membership, 3 poor management,
##     4 poor financial condition, 5 lack of growth, 6 inability to obtain officials, 7 expanded services,
##     8-16 conversion / merger / P&A with another institution, corporate restructuring
rex <- ex[rural_last == 1L & !cu_number %in% conv_ids & !substr(fips, 1, 2) %in% TERR]
rex <- merge(rex, p[, .(cu_number, last_rep = qidx, outcome = toupper(trimws(as.character(outcome))), reason)],
             by = c("cu_number", "last_rep"), all.x = TRUE)
## health in the last year before exit (from the call report)
l4 <- p[rex[, .(cu_number, lr = last_rep)], on = "cu_number"][qidx > lr - 4L,
        .(nw4 = mean(networth, na.rm = TRUE), roa4 = mean(roa, na.rm = TRUE), gmem4 = mean(g_mem, na.rm = TRUE)), by = cu_number]
rex <- merge(rex, l4, by = "cu_number", all.x = TRUE)
rex[, distressed := fcoalesce(nw4 < 7, FALSE) | fcoalesce(roa4 < 0, FALSE)]
rex[, official := fcase(outcome == "MC", "Voluntary merger",
                        outcome %in% c("AC", "EC", "SC"), "Assisted / emergency merger",
                        outcome %in% c("LC", "L", "P", "PC"), "Liquidation or purchase and assumption",
                        default = "Other or not recorded")]
RSN <- c("1" = "Lack of sponsor support", "2" = "Loss / declining field of membership", "3" = "Poor management",
         "4" = "Poor financial condition", "5" = "Lack of growth", "6" = "Inability to obtain officials",
         "7" = "Expanded services")
rex[, reason_lab := fifelse(as.character(reason) %in% names(RSN), RSN[as.character(reason)],
                            fifelse(is.na(reason), "Not recorded", "Charter type / conversion / restructuring"))]
ENDS <- c("Healthy merger", "Distressed merger", "Closed (liquidation / P&A)", "Other or not recorded")
rex[, ending := factor(fcase(official == "Voluntary merger" & !distressed, ENDS[1],
                             official == "Voluntary merger" & distressed, ENDS[2],
                             official == "Assisted / emergency merger", ENDS[2],
                             official == "Liquidation or purchase and assumption", ENDS[3],
                             default = ENDS[4]), levels = ENDS)]
rex[, merged := official %in% c("Voluntary merger", "Assisted / emergency merger")]
print(rex[, .N, by = .(outcome, official)][order(official, -N)])                                  ## LOOK -- official endings
print(rex[, .N, by = reason_lab][, pct := round(100 * N / sum(N), 1)][order(-N)])                ## LOOK -- NCUA's stated reasons
print(dcast(rex[, .N, by = .(reason_lab, official)], reason_lab ~ official, value.var = "N", fill = 0))   ## LOOK
rex[, period := cut((last_rep - 1L) %/% 4L, c(1999, 2007, 2012, 2019, 2100), labels = c("2000-07", "2008-12", "2013-19", "2020-26"))]
cat("Rural credit unions that stopped operating since 2000:", nrow(rex), "| merged:", round(100 * mean(rex$merged)), "%\n")                       ## LOOK
endings <- rex[, .N, by = ending][, pct := round(100 * N / sum(N), 1)][order(ending)]
print(endings)                                                                                   ## LOOK -- headline (a)
print(dcast(rex[, .N, by = .(period, ending)], ending ~ period, value.var = "N", fill = 0))      ## LOOK -- by period
print(rex[, .(exits = .N, assets_m = round(median(assets_last) / 1e6, 1), members = median(members_last),
              net_worth = round(median(nw4, na.rm = TRUE), 1), roa = round(median(roa4, na.rm = TRUE), 2),
              member_growth = round(median(gmem4, na.rm = TRUE), 1)), by = ending][order(ending)])  ## LOOK -- who they were
print(dcast(rex[, .N, by = .(period, reason_lab)], reason_lab ~ period, value.var = "N", fill = 0))   ## LOOK -- reasons over time
print(rex[, .(exits = .N, net_worth = round(median(nw4, na.rm = TRUE), 1), roa = round(median(roa4, na.rm = TRUE), 2),
              assets_m = round(median(assets_last) / 1e6, 1)), by = reason_lab][order(-exits)])   ## LOOK -- health by stated reason

## ---- 16.3  (b) warning signs: the five year-ends before exit -------------------------------------
A <- p[quarter == 4L]
A <- merge(A, cu_s[, .(cu_number, last_rep)], by = "cu_number")
MET <- c(networth = "Net worth ratio (%)", roa = "Return on assets (%)", g_mem = "Member growth (%)",
         g_ast = "Asset growth (%)", lts = "Loans / shares (%)", dq_rate = "Delinquency rate", ln_assets = "Size (log assets)")
## benchmark: rural credit unions at that year-end that carried on at least five more years (or to the end)
bench <- A[rural == 1L & last_rep >= pmin(qidx + 20L, QZ), lapply(.SD, median, na.rm = TRUE), by = qidx, .SDcols = names(MET)]
ev <- merge(A[cu_number %in% rex$cu_number], rex[, .(cu_number, ending)], by = "cu_number")
ev[, yb := as.integer(ceiling((last_rep - qidx + 1) / 4))]
ev <- ev[yb %between% c(1L, 5L)]
for (m in names(MET)) set(ev, j = paste0("gap_", m), value = ev[[m]] - bench[[m]][match(ev$qidx, bench$qidx)])
ev[, grp := fifelse(ending %in% ENDS[2:3], "Distressed exits", fifelse(ending == ENDS[1], "Healthy mergers", "Other or not recorded"))]
warn <- rbindlist(lapply(c("Distressed exits", "Healthy mergers", "Other or not recorded"), function(g) rbindlist(lapply(names(MET), function(m) {
  ev[grp == g & !is.na(get(paste0("gap_", m))), .(group = g, measure = MET[m], m = mean(get(paste0("gap_", m))),
                                                   se = sd(get(paste0("gap_", m))) / sqrt(.N), n = .N), by = yb] }))))
warn[, cell := sprintf("%+.2f%s", m, fifelse(abs(m / se) > 2, "*", ""))]
for (g in unique(warn$group)) {
  cat("\n---", g, ": gap to carrying-on rural credit unions, by years before exit (* = clearly different) ---\n")
  print(dcast(warn[group == g], measure ~ paste0(yb, " yr before"), value.var = "cell"))          ## LOOK -- which turn first?
}
first_seen <- warn[abs(m / se) > 2, .(first_visible_years_before = max(yb)), by = .(group, measure)]
print(first_seen[order(group, -first_visible_years_before)])                                     ## LOOK -- earliest warning
## how common each sign is one year before the final year, vs carrying-on credit unions
sg <- function(d) d[, .(net_worth_under_7 = mean(networth < 7, na.rm = TRUE), loss = mean(roa < 0, na.rm = TRUE),
                        members_falling = mean(g_mem < 0, na.rm = TRUE), assets_falling = mean(g_ast < 0, na.rm = TRUE))]
signs <- rbind(cbind(group = "Distressed exits (2 yrs before)", sg(ev[grp == "Distressed exits" & yb == 2L])),
               cbind(group = "Healthy mergers (2 yrs before)", sg(ev[grp == "Healthy mergers" & yb == 2L])),
               cbind(group = "Carrying-on rural credit unions", sg(A[rural == 1L & last_rep >= pmin(qidx + 20L, QZ)])))
print(signs[, lapply(.SD, function(v) if (is.numeric(v)) round(100 * v, 1) else v)])           ## LOOK -- % showing each sign

## ---- 16.4  (b) hazard of exit, rural credit unions, year by year ------------------------------------
hq_n <- p[, .(n_hq = uniqueN(cu_number)), by = .(fips, qidx)]
H <- A[rural == 1L & !cu_number %in% conv_ids & qidx < QZ & year >= 2001L]
H <- merge(H, hq_n, by = c("fips", "qidx"), all.x = TRUE)
H <- merge(H, rex[, .(cu_number, ending)], by = "cu_number", all.x = TRUE)
H[, exit_next := last_rep > qidx & last_rep <= qidx + 4L & !is.na(ending)]
H[, `:=`(y_distress = as.integer(exit_next & ending %in% ENDS[2:3]), y_healthy = as.integer(exit_next & ending == ENDS[1]),
         pop_g = pop_g5(fips, year), ln_pop = log(pop_at(fips, year)), others3 = as.integer(n_hq - 1L >= 3L))]
cat("Rural credit-union years:", nrow(H), "| distressed exits next year:", sum(H$y_distress), "| healthy mergers:", sum(H$y_healthy), "\n")   ## LOOK
HX <- c("ln_assets", "networth", "roa", "I(g_mem / 10)", "lts", "dq_rate", "lid", "pop_g", "ln_pop", "others3")
HL <- c(ln_assets = "Size (per log point of assets)", networth = "Net worth ratio (per point)", roa = "ROA (per point)",
        "I(g_mem/10)" = "Member growth (per 10 points)", lts = "Loans / shares (per point)", dq_rate = "Delinquency rate (per point)",
        lid = "Low-income designation", pop_g = "County population growth (per point a year)",
        ln_pop = "County population (per log point)", others3 = "3+ other credit unions based in the county")
haz <- rbindlist(lapply(c("y_distress", "y_healthy"), function(y) {
  f <- feglm(as.formula(paste(y, "~", paste(HX, collapse = " + "), "| year")), data = H, family = binomial(),
             cluster = ~cu_number, notes = FALSE)
  data.table(outcome = fifelse(y == "y_distress", "Distressed exit", "Healthy merger"), term = names(coef(f)),
             condition = HL[names(coef(f))], odds_ratio = round(exp(coef(f)), 2), p = signif(pvalue(f), 2))
}))
print(haz, nrows = 50)                                                                           ## LOOK -- above 1 = more likely to exit

## ---- 16.5  (c) difficulty episodes -------------------------------------------------------------------
D <- A[rural == 1L & !cu_number %in% conv_ids]
setorder(D, cu_number, qidx)
D[, roa_l1 := roa[match(qidx - 4L, qidx)], by = cu_number]
D[, in_diff := fcoalesce(networth < 7, FALSE) | (fcoalesce(roa < 0, FALSE) & fcoalesce(roa_l1 < 0, FALSE))]
epi <- D[in_diff == TRUE & year >= 2001L, .SD[1], by = cu_number]                                  # first episode
epi <- epi[, .(cu_number, t0 = qidx, year0 = year, fips, nw0 = networth, roa0 = roa, ast0 = assets_tot, gmem0 = g_mem,
               lid0 = lid, mdi0 = mdi, pot0 = fifelse(members_pot >= 100, members_pot, NA_real_), e_last = last_rep)]
epi <- merge(epi, rex[, .(cu_number, ending)], by = "cu_number", all.x = TRUE)
status_at <- function(k) {
  s <- merge(epi[, .(cu_number, tk = t0 + k, e_last)], A[, .(cu_number, tk = qidx, nwk = networth, roak = roa)],
             by = c("cu_number", "tk"), all.x = TRUE)
  s[, st := fcase(tk > QZ, NA_character_, e_last < tk, "Exited", is.na(nwk), NA_character_,
                  nwk >= 7 & roak >= 0, "Recovered", default = "Still struggling")]
  s[match(epi$cu_number, s$cu_number), st]
}
epi[, `:=`(status3 = status_at(12L), status5 = status_at(20L))]
cat("Rural credit unions that hit difficulty (first episode, 2001 on):", nrow(epi), "\n")         ## LOOK
print(epi[!is.na(status3), .N, by = status3][, pct := round(100 * N / sum(N), 1)][])              ## LOOK -- three years on
print(epi[!is.na(status5), .N, by = status5][, pct := round(100 * N / sum(N), 1)][])              ## LOOK -- five years on
print(epi[status5 == "Exited", .N, by = ending])                                                  ## LOOK -- how the exits ended

## levers in the two years from the start of difficulty (before any exit)
W <- A[epi[, .(cu_number, e_t0 = t0, e_last)], on = "cu_number", nomatch = 0L][qidx >= e_t0 & qidx <= pmin(e_t0 + 8L, e_last)]
lev <- W[, .(l_lid = as.integer(any(lid == 1L)), l_sub = as.integer(any(subdebt > 0, na.rm = TRUE)),
             pot_max = suppressWarnings(max(fifelse(members_pot >= 100, members_pot, NA_real_), na.rm = TRUE))), by = cu_number]
epi <- merge(epi, lev, by = "cu_number", all.x = TRUE)
epi <- merge(epi, hq_n[, .(fips, t0 = qidx, n_hq)], by = c("fips", "t0"), all.x = TRUE)
epi[, pop_g := pop_g5(fips, year0)]
AST_MED <- median(epi$ast0, na.rm = TRUE)
epi[, `:=`(c_lid      = fcoalesce(l_lid, 0L),
           c_newlid   = as.integer(fcoalesce(l_lid, 0L) == 1L & lid0 == 0L),
           c_sub      = fcoalesce(l_sub, 0L),
           c_fom      = as.integer(is.finite(pot_max) & !is.na(pot0) & pot_max >= 1.25 * pot0),
           c_mdi      = as.integer(mdi0 == 1L),
           c_large    = as.integer(ast0 >= AST_MED),
           c_undercap = as.integer(fcoalesce(nw0 < 6, FALSE)),
           c_loss     = as.integer(fcoalesce(roa0 < 0, FALSE)),
           c_memgrow  = as.integer(fcoalesce(gmem0 > 0, FALSE)),
           c_popgrow  = as.integer(fcoalesce(pop_g > 0, FALSE)),
           c_comp     = as.integer(fcoalesce(n_hq - 1L >= 3L, FALSE)))]
LAB_C <- c(c_lid = "Low-income designation", c_newlid = "Gained low-income designation", c_sub = "Subordinated debt / secondary capital",
           c_fom = "Field of membership expanded (potential +25%)", c_mdi = "Minority depository institution",
           c_large = paste0("Larger (assets $", round(AST_MED / 1e6, 1), "m+)"), c_undercap = "Net worth under 6% at start",
           c_loss = "Losing money at start", c_memgrow = "Membership still growing at start",
           c_popgrow = "County population growing", c_comp = "3+ other credit unions based in the county")
CC <- names(LAB_C)
print(epi[, lapply(.SD, function(v) round(100 * mean(v), 1)), .SDcols = CC])                       ## LOOK -- % with each (0 = drop it)

## ---- 16.6  (c) what goes with recovery -----------------------------------------------------------------
R3 <- epi[!is.na(status3)][, ok := as.integer(status3 == "Recovered")]
RE <- epi[status3 %in% c("Recovered", "Exited")][, ok := as.integer(status3 == "Recovered")]     # recovered vs exited only
cat("Recovered within three years:", round(100 * mean(R3$ok), 1), "% of", nrow(R3), "\n")         ## LOOK
print(by_cond(R3, CC, LAB_C))                                                                      ## LOOK -- recovery with vs without
print(by_cond(RE, CC, LAB_C))                                                                      ## LOOK -- same, recovered vs exited
nec16 <- qca_nec(R3, CC, LAB_C); print(nec16[consistency >= 0.8])                                  ## LOOK -- near-necessary for recovery
suf16 <- qca_suff(R3, CC, LAB_C); print(head(suf16, 10))                                          ## LOOK -- recipes for recovery
R3[, period := cut(year0, c(2000, 2007, 2012, 2019, 2100), labels = c("2001-07", "2008-12", "2013-19", "2020-23"))]
CCr <- informative(R3, CC)
m16 <- feglm(as.formula(paste("ok ~", paste(CCr, collapse = " + "), "+ log(ast0) | period")), data = R3,
             family = binomial(), vcov = "hetero", notes = FALSE)
logit16 <- data.table(condition = c(LAB_C, "log(ast0)" = "Size (per log point)")[names(coef(m16))],
                      odds_ratio = round(exp(coef(m16)), 2), p = signif(pvalue(m16), 2))
print(logit16[order(p)])                                                                           ## LOOK -- above 1 = more likely to recover

## ---- 16.7  slide numbers and files ------------------------------------------------------------------
cat("\n=== SLIDE NUMBERS, Q16 ===\n")
cat(sprintf("%d rural credit unions stopped operating since 2000 (conversions removed).\n", nrow(rex)))
for (i in seq_len(nrow(endings))) cat(sprintf("  %s: %d (%.0f%%)\n", endings$ending[i], endings$N[i], endings$pct[i]))
cat(sprintf("%d hit difficulty; three years on: %.0f%% recovered, %.0f%% exited, %.0f%% still struggling.\n", nrow(epi),
            100 * R3[, mean(status3 == "Recovered")], 100 * R3[, mean(status3 == "Exited")], 100 * R3[, mean(status3 == "Still struggling")]))
fwrite(rex, file.path(OUT16, "rq16_exits.csv")); fwrite(endings, file.path(OUT16, "rq16_endings.csv"))
fwrite(rex[, .N, by = .(reason_lab, official)], file.path(OUT16, "rq16_reasons.csv"))
fwrite(warn, file.path(OUT16, "rq16_warning_signs.csv")); fwrite(haz, file.path(OUT16, "rq16_hazard.csv"))
fwrite(epi, file.path(OUT16, "rq16_difficulty_episodes.csv")); fwrite(by_cond(R3, CC, LAB_C), file.path(OUT16, "rq16_recovery_by_condition.csv"))
fwrite(suf16, file.path(OUT16, "rq16_recovery_recipes.csv")); fwrite(logit16, file.path(OUT16, "rq16_recovery_logit.csv"))
cat("Files written to", OUT16, "\n")
