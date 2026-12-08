###############################################################################
# rq14_coverage.R  --  RQ14 add-on: does a new credit union RAISE COVERAGE in a
#                      rural county, and where does entry add the most?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY
#   Survival (rq14.R) is a blunt outcome: 86% of rural entries survive, so there is
#   little to explain, and credit unions choose where to enter. The policy question
#   is what an entry DOES for the county. This block compares each rural county a
#   credit union entered with rural counties nobody entered over the SAME quarters
#   (difference-in-differences), 2 and 5 years on, and asks whether the gain is
#   larger in thinly served, fast-growing or small counties.
#
# OUTCOMES (change from the quarter before entry, minus the change in never-entered
# rural counties over the same quarters)
#   providers      credit unions with an office in the county                 (clean)
#   offices        credit union offices; also offices per 10,000 residents   (clean)
#   penetration    members / residents, our measure (members shared across offices).
#                  CAUTION: an office of a large credit union brings a share of its
#                  members the moment it opens, so the jump at entry is partly
#                  mechanical. The "after the first year" version (E+4 -> E+k) strips
#                  the jump and asks whether coverage keeps building.
#   incumbents     member growth of credit unions HEADQUARTERED in the county before
#                  the entry (business stealing? if negative, the newcomer takes members
#                  from local credit unions rather than adding new ones)       (clean)
#
# BLOCKS
#   14.14  set-up: county panel, entry events, never-entered comparison counties
#   14.15  the average effect of an entry (2 and 5 years)
#   14.16  where entry adds the most: by pre-entry penetration, growth, size, empty county
#   14.17  regression: which county conditions predict a bigger coverage gain
#   14.18  incumbents: do local credit unions lose members when a newcomer arrives?
#   14.19  slide numbers and files
#
# REQUIRES  rq14.R (v2) and rq14_growth.R (v2) run in this session: cr, sites, ent, pres,
#           nprov, cgrid, popy, pop_growth, rural_f, QSTART, QEND, OUT14.
#           Packages: data.table, fixest.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(fixest) })
stopifnot("run rq14.R and rq14_growth.R first" = exists("cgrid") && exists("ent") && exists("pres") && exists("pop_growth"))
KS <- c(8L, 20L)                                                # 2 and 5 years after entry

## ---- 14.14  county panel, entry events, comparison counties ---------------------------------
offc <- unique(sites[cr[qidx >= QSTART, .(cu_number, qidx)], on = .(cu_number, qidx), nomatch = 0L][
  !is.na(fips) & fips %in% rural_f, .(cu_number, site_id, qidx, fips)])
noff <- offc[, .(offices = .N), by = .(fips, qidx)]
cg <- cgrid[rural == 1L, .(fips, qidx, pen, mem_off, pop, pen_med, pen_p75)]
cg <- merge(cg, nprov, by = c("fips", "qidx"), all.x = TRUE)
cg <- merge(cg, noff,  by = c("fips", "qidx"), all.x = TRUE)
cg[is.na(providers), providers := 0L][is.na(offices), offices := 0L]
cg[, off10k := 1e4 * offices / pop]
look <- function(f, qq, v) {                                    # value of v for county f in quarter qq
  d <- data.table(fips = f, qidx = qq, i = seq_along(f))
  m <- merge(d, cg[, c("fips", "qidx", v), with = FALSE], by = c("fips", "qidx"), all.x = TRUE)
  setorder(m, i); m[[v]]
}

## events: the FIRST entry into each rural county (by a credit union already in business, as in Part A)
ev <- ent[fips %in% rural_f, .(E = min(e_q), entrants = uniqueN(cu_number[e_q == min(e_q)])), by = fips]
ev <- ev[E - 1L >= QSTART]
## comparison: rural counties where NO credit union opened a first office after 2013Q2
any_new <- pres[, .(f1 = min(qidx)), by = .(cu_number, fips)][f1 >= QSTART + 4L, unique(fips)]
ctl <- setdiff(rural_f, any_new)
cat("Rural counties with an entry:", nrow(ev), "| never entered (comparison):", length(ctl), "\n")   ## LOOK

## pre-entry conditions
ev[, `:=`(pen0 = look(fips, E - 1L, "pen"), med0 = look(fips, E - 1L, "pen_med"), p75_0 = look(fips, E - 1L, "pen_p75"),
          prov0 = look(fips, E - 1L, "providers"), pop0 = look(fips, E - 1L, "pop"))]
ev[, pop_g := pop_growth(fips, (E - 1L) %/% 4L)]
ev[, `:=`(pen_band = factor(fcase(prov0 == 0L, "No credit union before", pen0 < med0, "Below median penetration",
                                  default = "Above median penetration"),
                            levels = c("No credit union before", "Below median penetration", "Above median penetration")),
          growth_band = factor(fcase(is.na(pop_g), NA_character_, pop_g < 0, "Shrinking", pop_g < 1, "Growing under 1% a year",
                                     default = "Growing 1%+ a year"),
                               levels = c("Shrinking", "Growing under 1% a year", "Growing 1%+ a year")),
          size_band = factor(fifelse(pop0 >= median(cgrid[rural == 1L & qidx == QEND, pop], na.rm = TRUE),
                                     "Above rural median population", "Below rural median population")))]
print(ev[, .N, by = pen_band]); print(ev[, .N, by = growth_band])                             ## LOOK

## ---- 14.15  the average effect of an entry ------------------------------------------------------
## change in the entered county minus the average change in comparison counties over the same quarters
did_change <- function(v, k, from = -1L) {
  tr <- look(ev$fips, ev$E + k, v) - look(ev$fips, ev$E + from, v)
  tr[ev$E + k > QEND] <- NA
  uE <- unique(ev$E[ev$E + k <= QEND])
  cc <- CJ(fips = ctl, E = uE)
  cc[, d := look(fips, E + k, v) - look(fips, E + from, v)]
  cm <- cc[, .(ctl_change = mean(d, na.rm = TRUE)), by = E]
  tr - cm$ctl_change[match(ev$E, cm$E)]
}
OUTS <- c(providers = "Credit unions in the county", offices = "Credit union offices", off10k = "Offices per 10,000 residents",
          pen = "Penetration (% of residents), from the quarter before", pen_after = "Penetration, after the first year (E+4 on)",
          mem_off = "Members (allocated)")
for (k in KS) {
  ev[, paste0("d_providers_", k) := did_change("providers", k)]
  ev[, paste0("d_offices_", k)   := did_change("offices", k)]
  ev[, paste0("d_off10k_", k)    := did_change("off10k", k)]
  ev[, paste0("d_pen_", k)       := did_change("pen", k)]
  ev[, paste0("d_pen_after_", k) := did_change("pen", k, from = 4L)]
  ev[, paste0("d_mem_off_", k)   := did_change("mem_off", k)]
}
avg <- rbindlist(lapply(KS, function(k) rbindlist(lapply(names(OUTS), function(o) {
  x <- ev[[paste0("d_", o, "_", k)]]; x <- x[!is.na(x)]
  data.table(years = k / 4, outcome = OUTS[o], counties = length(x), effect = round(mean(x), 2),
             std_error = round(sd(x) / sqrt(length(x)), 2), median = round(median(x), 2))
}))))
print(avg, nrows = 50)                                                                         ## LOOK -- effect = gain over never-entered counties

## ---- 14.16  where does entry add the most? -------------------------------------------------------
by_band <- function(band, k = 20L) {
  rbindlist(lapply(c("providers", "pen", "pen_after", "mem_off"), function(o) {
    v <- paste0("d_", o, "_", k)
    ev[!is.na(get(v)) & !is.na(get(band)), .(outcome = OUTS[o], counties = .N, effect = round(mean(get(v)), 2),
                                                std_error = round(sd(get(v)) / sqrt(.N), 2)), by = c(band)]
  }))[order(outcome)]
}
for (b in c("pen_band", "growth_band", "size_band")) { cat("\n--- five years on, by", b, "---\n"); print(by_band(b), nrows = 50) }   ## LOOK
## share of the gap to a well-served county closed within five years (counties that started below it)
ev[, gap0 := pmax(0, p75_0 - pen0)]
cat("\nShare of the gap to a well-served county closed in five years (median):",
    ev[gap0 > 0 & !is.na(d_pen_20), round(100 * median(pmin(d_pen_20 / gap0, 1)), 1)], "%\n")   ## LOOK

## ---- 14.17  which county conditions predict a bigger gain? ---------------------------------------
ev[, `:=`(c_empty = as.integer(prov0 == 0L), c_lowpen = as.integer(prov0 > 0L & pen0 < med0),
          c_fast = as.integer(pop_g >= 1), c_shrink = as.integer(pop_g < 0),
          c_big = as.integer(size_band == "Above rural median population"), c_multi = as.integer(entrants > 1L))]
reg <- rbindlist(lapply(c("d_pen_20", "d_pen_after_20", "d_providers_20"), function(y) {
  f <- feols(as.formula(paste(y, "~ c_empty + c_lowpen + c_fast + c_shrink + c_big + c_multi")), data = ev, vcov = "hetero", notes = FALSE)
  ct <- coeftable(f)[-1, , drop = FALSE]
  data.table(outcome = y, condition = c(c_empty = "No credit union before", c_lowpen = "Below median penetration",
                                        c_fast = "County growing 1%+ a year", c_shrink = "County shrinking",
                                        c_big = "Above rural median population", c_multi = "Two or more entered at once")[rownames(ct)],
             effect = round(ct[, "Estimate"], 2), p = signif(ct[, "Pr(>|t|)"], 2), counties = nobs(f))
}))
print(reg, nrows = 50)                                                                         ## LOOK -- positive = bigger gain than the reference

## ---- 14.18  incumbents: business stealing? --------------------------------------------------------
## credit unions headquartered in the county the quarter before entry; member growth to E+k (log points x 100),
## against credit unions headquartered in never-entered rural counties over the same quarters
hq <- cr[, .(cu_number, qidx, hqf = fips, members)]
inc_growth <- function(fl, Ev, k) {
  base <- merge(data.table(hqf = fl, qidx = Ev - 1L, E = Ev), hq, by = c("hqf", "qidx"))
  base <- merge(base, hq[, .(cu_number, qk = qidx, m1 = members)][, qidx := qk - k - 1L][, qk := NULL],
                by = c("cu_number", "qidx"), all.x = TRUE)
  base[, `:=`(g = 100 * log(m1 / members), still_there = !is.na(m1))]
  base
}
inc <- rbindlist(lapply(KS, function(k) {
  t_ <- inc_growth(ev[E + k <= QEND, fips], ev[E + k <= QEND, E], k)
  uE <- unique(t_$E)
  c_ <- inc_growth(rep(ctl, length(uE)), rep(uE, each = length(ctl)), k)
  cm <- c_[, .(ctl_g = mean(g, na.rm = TRUE), ctl_still = mean(still_there)), by = E]
  t_ <- merge(t_, cm, by = "E")
  data.table(years = k / 4, local_incumbents = t_[, .N], still_reporting_pct = round(100 * mean(t_$still_there), 1),
             comparison_still_pct = round(100 * mean(t_$ctl_still), 1),
             member_growth_vs_comparison = round(mean(t_$g - t_$ctl_g, na.rm = TRUE), 2),
             std_error = round(sd(t_$g - t_$ctl_g, na.rm = TRUE) / sqrt(sum(!is.na(t_$g))), 2))
}))
print(inc)                                                                                     ## LOOK -- negative growth = newcomer takes local members

## ---- 14.19  slide numbers and files ---------------------------------------------------------------
a20 <- avg[years == 5]
cat("\n=== SLIDE NUMBERS, Q14 COVERAGE ===\n")
cat(sprintf("%d rural counties entered vs %d never entered. Five years on, relative to never-entered counties:\n", nrow(ev), length(ctl)))
for (i in seq_len(nrow(a20))) cat(sprintf("  %s: %+.2f (s.e. %.2f, %d counties)\n", a20$outcome[i], a20$effect[i], a20$std_error[i], a20$counties[i]))
fwrite(ev,  file.path(OUT14, "rq14_coverage_events.csv"))
fwrite(avg, file.path(OUT14, "rq14_coverage_effects.csv"))
fwrite(reg, file.path(OUT14, "rq14_coverage_regression.csv"))
fwrite(inc, file.path(OUT14, "rq14_coverage_incumbents.csv"))
cat("Files written to", OUT14, "\n")
