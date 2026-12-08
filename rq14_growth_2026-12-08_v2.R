###############################################################################
# rq14_growth.R  --  RQ14 add-on: does survival depend on POPULATION GROWTH and
#                    POTENTIAL MEMBERSHIP?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# ADDS FOUR CONDITIONS to Parts A and B of rq14.R and re-runs the same checks
# (survival with/without, near-necessary conditions, recipes, regression):
#   Population growing   county population grew over the five years before entry
#                        (Census county estimates: 2000-2010 intercensal, 2010-2019,
#                        2020-2024 vintages; annual rate, so short windows compare)
#   Fast-growing county  county population grew 1%+ a year over those five years
#   Room to grow         members / potential members (5300 field members_pot) below the
#                        median: a large untapped field of membership
#   Field growing        (Part A) potential members up on a year earlier;
#                        (Part B) potential members above the start-up median
#
# AND OUR OWN PENETRATION MEASURE (block 14.10b), county by county:
#   penetration  = credit union members in the county / county population (%).
#                  Members are reported for the whole credit union, so each credit
#                  union's members are shared across the counties where it has offices,
#                  in proportion to its offices there (check: weighting offices by county
#                  population instead). Part B (2000 on, before branch data) uses members of
#                  credit unions HEADQUARTERED in the county, at the year-end before entry.
#   untapped potential = residents the county would add as members if it reached the
#                  penetration of a well-served county of its kind (75th percentile):
#                  max(0, p75 - penetration) x population. This is our constructed
#                  "potential members" measure.
#   Conditions: Low county penetration (below the median for its kind of county) and
#               Large untapped potential (above the median for the entries/start-ups).
#
# CAVEATS
#   members_pot is self-reported by each credit union for its WHOLE field of membership,
#   not for the county entered, and is sometimes missing or tiny (< 100 is treated as
#   missing). A county-level potential-members measure built from population and
#   existing members is planned for version 2.0.
#
# REQUIRES  rq14.R (v2) run in this session: ent, nc, cr, PANEL_FILE, qca_nec, qca_suff,
#           by_cond, LAB_A, LAB_B, CA, CB, dl, CACHE_DIR, OUT14. Packages: data.table,
#           survival, fixest, haven.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(survival); library(fixest) })
stopifnot("run rq14.R (v2) first" = exists("ent") && exists("nc") && exists("qca_suff") && exists("CA") && exists("CB"))
drop_cols <- function(dt, cols) { cols <- intersect(cols, names(dt)); if (length(cols)) dt[, (cols) := NULL]; invisible(dt) }

## ---- 14.10  county population every year, 2000-2024 ---------------------------------------
rd_pop <- function(f) {
  x <- fread(f, colClasses = "character", encoding = "Latin-1", showProgress = FALSE)[SUMLEV == "050"]
  x[, fips := sprintf("%02d%03d", as.integer(STATE), as.integer(COUNTY))]   # pad codes in every file the same way
  pc <- grep("^POPESTIMATE[0-9]{4}$", names(x), value = TRUE)
  m <- melt(x[, c("fips", pc), with = FALSE], id.vars = "fips", variable.factor = FALSE)
  m[, .(fips, year = as.integer(sub("POPESTIMATE", "", variable)), pop = as.numeric(value))]
}
CENSUS <- "https://www2.census.gov/programs-surveys/popest/datasets/"
## 2000-2009: if the download fails on the VM, open this link in a browser, save the file as
## co-est00int-tot.csv in CACHE_DIR, and re-run this block:
##   https://www2.census.gov/programs-surveys/popest/datasets/2000-2010/intercensal/county/co-est00int-tot.csv
f00 <- file.path(CACHE_DIR, "co-est00int-tot.csv")
if (!file.exists(f00) || file.size(f00) < 1e5) {
  f00 <- tryCatch(dl(paste0(CENSUS, "2000-2010/intercensal/county/co-est00int-tot.csv"), f00),
                  error = function(e) { cat("\n*** 2000-2009 county estimates NOT downloaded:", conditionMessage(e),
                                            "\n*** Save the file by hand (link above) into", CACHE_DIR, "and re-run.\n\n"); NA })
}
f19 <- dl(paste0(CENSUS, "2010-2019/counties/totals/co-est2019-alldata.csv"), file.path(CACHE_DIR, "co-est2019-alldata.csv"))
f24 <- dl(paste0(CENSUS, "2020-2024/counties/totals/co-est2024-alldata.csv"), file.path(CACHE_DIR, "co-est2024-alldata.csv"))
popy <- rbind(if (!is.na(f00)) rd_pop(f00)[year <= 2009L], rd_pop(f19)[year %between% c(2010L, 2019L)], rd_pop(f24)[year >= 2020L])
popy[fips %in% c("02063", "02066"), fips := "02261"]                      # Alaska 2022 split, back to the old county
if (exists("FIPS_FIX")) popy[FIPS_FIX, on = .(fips = old), fips := i.new]
popy <- popy[, .(pop = sum(pop)), by = .(fips, year)]
cat("County population panel:", min(popy$year), "to", max(popy$year), "|", uniqueN(popy$fips), "counties\n")   ## LOOK -- must start in 2000
if (min(popy$year) > 2000L) cat("*** WARNING: no 2000-2009 population -- Part B start-ups before 2010 will drop out. Fix the download first.\n")
## a condition is usable in a regression only if cases with it and without it both include survivors and failures
informative <- function(d, conds, outcome = "survived") conds[vapply(conds, function(cn) {
  a <- d[[outcome]][d[[cn]] == 1L]; b <- d[[outcome]][d[[cn]] == 0L]
  length(a) > 0 && length(b) > 0 && mean(a) > 0 && mean(a) < 1 && mean(b) > 0 && mean(b) < 1 }, logical(1))]

## annual growth over the five years before a given year (shorter if the data start later)
pop_growth <- function(f, yr) {
  d <- data.table(fips = f, yr = yr, y1 = pmin(yr, max(popy$year)))
  d[, y0 := pmax(y1 - 5L, min(popy$year))]
  d[y0 == y1, y1 := y0 + 1L]                                                # entries in the first data year: look one year ahead
  d <- merge(d[, i := .I], popy[, .(fips, y0 = year, p0 = pop)], by = c("fips", "y0"), all.x = TRUE)
  d <- merge(d, popy[, .(fips, y1 = year, p1 = pop)], by = c("fips", "y1"), all.x = TRUE)
  setorder(d, i)
  g <- 100 * ((d$p1 / d$p0)^(1 / (d$y1 - d$y0)) - 1)
  g[d$y0 > d$yr] <- NA                                                       # data start after the entry: no "before" window
  g
}

## ---- 14.10b  our own penetration measure, county by county, 2012Q2 on --------------------------
pop_q <- function(f, qq) popy[data.table(fips = f, year = pmin((qq - 1L) %/% 4L, max(popy$year))), on = .(fips, year), x.pop]
in_all <- cr[qidx >= QSTART, .(cu_number, qidx, members)]
offs <- unique(sites[in_all[, .(cu_number, qidx)], on = .(cu_number, qidx), nomatch = 0L][!is.na(fips), .(cu_number, qidx, fips, site_id)])
offs <- offs[, .(n_off = .N), by = .(cu_number, qidx, fips)]                 # offices of each credit union in each county
offs[, pop := pop_q(fips, qidx)]
offs <- merge(offs, in_all, by = c("cu_number", "qidx"))
offs[, `:=`(w_off = n_off / sum(n_off),
            w_pop = n_off * fcoalesce(pop, 0) / sum(n_off * fcoalesce(pop, 0))), by = .(cu_number, qidx)]
cpen <- offs[, .(mem_off = sum(members * w_off, na.rm = TRUE), mem_pop = sum(members * w_pop, na.rm = TRUE)), by = .(fips, qidx)]
cgrid <- CJ(fips = unique(popy[!substr(fips, 1, 2) %in% TERR, fips]), qidx = QSTART:QEND)   # every county, every quarter
cgrid <- merge(cgrid, cpen, by = c("fips", "qidx"), all.x = TRUE)
cgrid[is.na(mem_off), `:=`(mem_off = 0, mem_pop = 0)]                          # no office: no members allocated
cgrid[, pop := pop_q(fips, qidx)]
cgrid[, `:=`(pen = 100 * mem_off / pop, pen_alt = 100 * mem_pop / pop, rural = as.integer(fips %in% rural_f))]
cat("Penetration, office-weighted vs population-weighted: correlation", round(cgrid[, cor(pen, pen_alt, use = "complete.obs")], 3),
    "| rank correlation", round(cgrid[, cor(pen, pen_alt, use = "complete.obs", method = "spearman")], 3),
    "| rural counties, rank", round(cgrid[rural == 1L, cor(pen, pen_alt, use = "complete.obs", method = "spearman")], 3), "\n")                               ## LOOK -- close to 1 = the choice does not matter
print(cgrid[qidx == QEND & !is.na(pen), .(counties = .N, median_pct = round(median(pen), 1),
                                           p25 = round(quantile(pen, .25), 1), p75 = round(quantile(pen, .75), 1),
                                           no_office_pct = round(100 * mean(mem_off == 0), 1)), by = .(rural)])   ## LOOK -- rural vs other, latest quarter
## benchmarks for each quarter, separately for rural and other counties
## (median among counties WITH an office: in many quarters over half of rural counties have none, so the plain median is 0)
bm <- cgrid[!is.na(pen), .(pen_med = median(pen[pen > 0]), pen_p75 = quantile(pen, 0.75)), by = .(qidx, rural)]
cgrid <- merge(cgrid, bm, by = c("qidx", "rural"))
cgrid[, untapped := pmax(0, (pen_p75 - pen) / 100 * pop)]                    # residents to reach a well-served level
print(cgrid[qidx == QEND & rural == 1L, .(rural_counties = .N, untapped_residents_m = round(sum(untapped, na.rm = TRUE) / 1e6, 2),
                                          median_untapped = round(median(untapped, na.rm = TRUE)))])   ## LOOK -- the constructed potential
fwrite(cgrid[qidx == QEND], file.path(OUT14, "rq14_county_penetration_latest.csv"))

## ---- 14.11  Part A: add the conditions ------------------------------------------------------
ent[, e_year := (e_q - 1L) %/% 4L]
ent[, pop_g := pop_growth(fips, e_year)]
mp <- cr[, .(cu_number, e_q = qidx, members, members_pot = fifelse(members_pot >= 100, members_pot, NA_real_))]
mp[, pot_l4 := members_pot[match(e_q - 4L, e_q)], by = cu_number]
ent <- merge(ent[, setdiff(names(ent), c("members", "members_pot", "pot_l4")), with = FALSE], mp, by = c("cu_number", "e_q"), all.x = TRUE)
ent[, pen := fifelse(members_pot > 0, 100 * members / members_pot, NA_real_)]
drop_cols(ent, c("cpen", "pen_med", "untapped"))
ent <- merge(ent, cgrid[, .(fips, e_q = qidx + 1L, cpen = pen, pen_med, untapped)], by = c("fips", "e_q"), all.x = TRUE)   # the quarter before entry
UNT_A <- median(ent$untapped, na.rm = TRUE)
PEN_A <- median(ent$pen, na.rm = TRUE)
ent[, `:=`(c_popgrow  = as.integer(pop_g > 0),
           c_popfast  = as.integer(pop_g >= 1),
           c_room     = as.integer(pen < PEN_A),
           c_fieldgrow = as.integer(members_pot > pot_l4),
           c_lowpen   = as.integer(cpen < pen_med),
           c_potential = as.integer(untapped >= UNT_A))]
cat("Part A: county penetration before entry, median", round(median(ent$cpen, na.rm = TRUE), 1),
    "% | median untapped residents", round(UNT_A), "\n")                                         ## LOOK
cat("Part A: median members / potential members", round(PEN_A, 1), "% | growing counties",
    round(100 * mean(ent$c_popgrow, na.rm = TRUE)), "% | missing potential members",
    round(100 * mean(is.na(ent$members_pot))), "%\n")                                          ## LOOK
LAB_A2 <- c(LAB_A, c_popgrow = "County population growing", c_popfast = "County growing 1%+ a year",
            c_room = "Self-reported field: room to grow", c_fieldgrow = "Self-reported field growing",
            c_lowpen = "Low county penetration", c_potential = "Large untapped potential (constructed)")
CA2 <- names(LAB_A2)
A5g <- ent[!is.na(alive_5y) & complete.cases(ent[, ..CA2])][, survived := alive_5y]
cat("Part A, 5-year sample with all conditions:", nrow(A5g), "| survived", round(100 * mean(A5g$survived), 1), "%\n")   ## LOOK
print(by_cond(A5g, CA2, LAB_A2))                                                                   ## LOOK -- do the new conditions matter?
print(qca_nec(A5g, CA2, LAB_A2)[consistency >= 0.8])                                               ## LOOK
sufA2 <- qca_suff(A5g, CA2, LAB_A2, min_cons = 0.9); print(head(sufA2, 10))                         ## LOOK
CA2r <- informative(A5g, CA2)
cat("Left out of the logit (all survived or all failed in one group):", paste(LAB_A2[setdiff(CA2, CA2r)], collapse = "; "), "\n")   ## LOOK
mA2 <- feglm(as.formula(paste("survived ~", paste(CA2r, collapse = " + "))), data = A5g, family = binomial(),
             cluster = ~cu_number, notes = FALSE)
logitA2 <- data.table(condition = LAB_A2[names(coef(mA2))[-1]], odds_ratio = round(exp(coef(mA2)[-1]), 2), p = signif(pvalue(mA2)[-1], 2))
print(logitA2[order(p)])                                                                            ## LOOK
## our penetration as a number (per 10 points of residents who are members)
mA4 <- feglm(as.formula(paste("survived ~ I(cpen / 10) + pop_g +", paste(informative(A5g, CA), collapse = " + "))),
             data = A5g, family = binomial(), cluster = ~cu_number, notes = FALSE)
cat("Part A: odds ratio per 10 points of county penetration:", round(exp(coef(mA4)["I(cpen/10)"]), 2),
    "(p =", signif(pvalue(mA4)["I(cpen/10)"], 2), ")\n")                                         ## LOOK -- below 1 = untapped counties do better
## the same with population growth as a number (per 1 point of annual growth)
mA3 <- feglm(as.formula(paste("survived ~ pop_g +", paste(setdiff(CA, "c_bigcounty"), collapse = " + "), "+ c_bigcounty")),
             data = A5g, family = binomial(), cluster = ~cu_number, notes = FALSE)
cat("Part A: odds ratio per 1 point of annual county population growth:", round(exp(coef(mA3)["pop_g"]), 2),
    "(p =", signif(pvalue(mA3)["pop_g"], 2), ")\n")                                              ## LOOK

## ---- 14.12  Part B: add the conditions ------------------------------------------------------
hdr <- names(haven::read_dta(PANEL_FILE, n_max = 0))
if ("members_pot" %in% hdr) {
  pot <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(c("cu_number", "year", "quarter", "members_pot")))))
  pot[, `:=`(cu_number = as.numeric(cu_number), first_rep = as.integer(year) * 4L + as.integer(quarter))]
  pot <- unique(pot[, .(cu_number, first_rep, pot0 = as.numeric(members_pot))], by = c("cu_number", "first_rep"))
  nc <- merge(nc[, setdiff(names(nc), "pot0"), with = FALSE], pot, by = c("cu_number", "first_rep"), all.x = TRUE)
} else { cat("NOTE: members_pot not in the panel\n"); nc[, pot0 := NA_real_] }
nc[pot0 < 100, pot0 := NA_real_]
nc[, `:=`(e_year = (first_rep - 1L) %/% 4L, pen0 = fifelse(pot0 > 0, 100 * members0 / pot0, NA_real_))]
nc[, pop_g := pop_growth(fips, e_year)]
PEN_B <- median(nc$pen0, na.rm = TRUE); POT_B <- median(nc$pot0, na.rm = TRUE)
## our penetration for start-ups: members of credit unions HEADQUARTERED in the county, at the
## year-end before entry (every credit union files in Q4), the start-up itself excluded
hqm <- pb[quarter == 4L, .(mem = sum(members, na.rm = TRUE)), by = .(fips, year)]
hgrid <- merge(hqm, popy, by = c("fips", "year"), all.y = TRUE)[!substr(fips, 1, 2) %in% TERR]
hgrid[is.na(mem), mem := 0][, `:=`(hpen = 100 * mem / pop, rural_k = as.integer(fips %in% rural_f))]
hbm <- hgrid[!is.na(hpen), .(h_med = median(hpen[hpen > 0]), h_p75 = quantile(hpen, 0.75)), by = .(year, rural_k)]
drop_cols(nc, c("ry", "rural_k", "mem_hq", "own_m", "pop_ry", "hpen", "h_med", "h_p75", "h_untapped"))
nc[, `:=`(ry = pmax(e_year - 1L, min(popy$year)), rural_k = as.integer(fips %in% rural_f))]
nc <- merge(nc, hqm[, .(fips, ry = year, mem_hq = mem)], by = c("fips", "ry"), all.x = TRUE)
nc <- merge(nc, pb[quarter == 4L, .(cu_number, ry = year, own_m = members)], by = c("cu_number", "ry"), all.x = TRUE)
nc <- merge(nc, popy[, .(fips, ry = year, pop_ry = pop)], by = c("fips", "ry"), all.x = TRUE)
nc <- merge(nc, hbm[, .(ry = year, rural_k, h_med, h_p75)], by = c("ry", "rural_k"), all.x = TRUE)
nc[, hpen := 100 * pmax(0, fcoalesce(mem_hq, 0) - fcoalesce(own_m, 0)) / pop_ry]
nc[, h_untapped := pmax(0, (h_p75 - hpen) / 100 * pop_ry)]
UNT_B <- median(nc$h_untapped[nc$h_untapped > 0], na.rm = TRUE)
cat("Part B: county penetration (headquarters basis) before entry, median", round(median(nc$hpen, na.rm = TRUE), 1),
    "% | median untapped residents", round(UNT_B), "\n")                                         ## LOOK
nc[, `:=`(c_popgrow  = as.integer(pop_g > 0),
          c_popfast  = as.integer(pop_g >= 1),
          c_room     = as.integer(pen0 < PEN_B),
          c_fieldbig = as.integer(pot0 >= POT_B),
          c_lowpen   = as.integer(hpen < h_med),
          c_potential = as.integer(h_untapped > 0))]                 # county below the well-served level
cat("Part B: median potential members", POT_B, "| median members / potential", round(PEN_B, 1), "% | growing counties",
    round(100 * mean(nc$c_popgrow, na.rm = TRUE)), "% | missing potential members", round(100 * mean(is.na(nc$pot0))), "%\n")   ## LOOK
## the self-reported field is missing for 14% of start-ups, so it is reported on its own, not in the joint analysis
print(rbind(by_cond(nc[!is.na(alive_5y) & !is.na(c_room)][, survived := alive_5y], "c_room", c(c_room = "Self-reported field: room to grow")),
            by_cond(nc[!is.na(alive_5y) & !is.na(c_fieldbig)][, survived := alive_5y], "c_fieldbig", c(c_fieldbig = "Self-reported field large"))))   ## LOOK
LAB_B2 <- c(LAB_B[CB], c_popgrow = "County population growing", c_popfast = "County growing 1%+ a year",
            c_lowpen = "Low county penetration", c_potential = "County below the well-served level (constructed)")
CB2 <- names(LAB_B2)
CB2 <- CB2[vapply(CB2, function(cn) uniqueN(na.omit(nc[[cn]])) == 2L, logical(1))]
B5g <- nc[!is.na(alive_5y) & complete.cases(nc[, ..CB2])][, survived := alive_5y]
B10g <- nc[!is.na(alive_10y) & complete.cases(nc[, ..CB2])][, survived := alive_10y]
cat("Part B, 5-year sample with all conditions:", nrow(B5g), "| survived", round(100 * mean(B5g$survived), 1),
    "% | 10-year:", nrow(B10g), "| survived", round(100 * mean(B10g$survived), 1), "%\n")       ## LOOK
print(by_cond(B5g, CB2, LAB_B2))                                                                   ## LOOK -- 5 years
print(by_cond(B10g, CB2, LAB_B2))                                                                  ## LOOK -- 10 years
print(qca_nec(B5g, CB2, LAB_B2)[consistency >= 0.8])                                               ## LOOK
sufB2 <- qca_suff(B5g, CB2, LAB_B2, min_n = 4L, min_cons = 0.9); print(head(sufB2, 10))             ## LOOK
dB <- nc[complete.cases(nc[, ..CB2])]
mB2 <- coxph(as.formula(paste("Surv(years, gone) ~", paste(informative(dB[, survived := 1L - gone], CB2), collapse = " + "))), data = dB)
sB2 <- summary(mB2)$coefficients
coxB2 <- data.table(condition = LAB_B2[rownames(sB2)], hazard_ratio = round(exp(sB2[, "coef"]), 2), p = signif(sB2[, "Pr(>|z|)"], 2))
print(coxB2[order(p)])                                                                              ## LOOK -- below 1 = less likely to close
mB4 <- coxph(as.formula(paste("Surv(years, gone) ~ I(hpen / 10) +", paste(CB, collapse = " + "))), data = nc[!is.na(hpen) & complete.cases(nc[, ..CB])])
cat("Part B: closure hazard per 10 points of county penetration:", round(exp(coef(mB4)["I(hpen/10)"]), 2),
    "(p =", signif(summary(mB4)$coefficients["I(hpen/10)", "Pr(>|z|)"], 2), ")\n")              ## LOOK -- above 1 = untapped counties do better
mB3 <- coxph(as.formula(paste("Surv(years, gone) ~ pop_g +", paste(CB, collapse = " + "))), data = nc[!is.na(pop_g) & complete.cases(nc[, ..CB])])
cat("Part B: closure hazard per 1 point of annual county population growth:", round(exp(coef(mB3)["pop_g"]), 2),
    "(p =", signif(summary(mB3)$coefficients["pop_g", "Pr(>|z|)"], 2), ")\n")                   ## LOOK

## ---- 14.13  files ---------------------------------------------------------------------------
fwrite(by_cond(A5g, CA2, LAB_A2), file.path(OUT14, "rq14_A_by_condition_growth.csv"))
fwrite(by_cond(B5g, CB2, LAB_B2), file.path(OUT14, "rq14_B_by_condition_growth.csv"))
fwrite(logitA2, file.path(OUT14, "rq14_A_logit_growth.csv")); fwrite(coxB2, file.path(OUT14, "rq14_B_cox_growth.csv"))
fwrite(sufA2, file.path(OUT14, "rq14_A_recipes_growth.csv")); fwrite(sufB2, file.path(OUT14, "rq14_B_recipes_growth.csv"))
cat("Files written to", OUT14, "\n")
