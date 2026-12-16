###############################################################################
# rq18_diagnose.R  --  Why did THE CHECK in rq18.R fail? Is 2020-2021 a data problem?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY THIS EXISTS
#   The first run of rq18.R counted 29 counties losing their only credit union between
#   the 2020 and 2021 snapshots, and 31 counties getting a "first office" between 2021
#   and 2022. Every other year has 2 to 13. A loss followed a year later by a gain looks
#   like offices dropping out of the DATA and coming back, not offices closing and
#   opening. This script shows which file is losing them, and why.
#
# WHEN TO RUN IT  only if rq18 version 3, block 18.3, still shows many counties going
#   out and coming back (its table has a line of stars when that happens).
#   Run it in the SAME R session as rq18.R (any version), after block 18.7 has run.
#   It changes nothing: it only reads rq18's tables and prints. Under a minute.
#
# WHAT TO SEND BACK  everything it prints (about 100 lines; three screenshots).
#
# BLOCKS
#   D.1  two one-line checks (Alaska; are site ids unique)
#   D.2  the branch file and the Call Report file, quarter by quarter; credit unions
#        missing from either file for a while although they are there before and after
#   D.3  by year: how many gains and losses are a county going out and coming back
#   D.4  WHY: what the record says about each office behind a gain or a loss
#   D.5  WHEN and WHO: the quarters and the credit unions behind the 2020-2021 jump
#   D.6  population growth measured across the 2020 census
#
# Tables made here end in 18d. No variable is named `q` or `first_q`.
###############################################################################

suppressPackageStartupMessages(library(data.table))
stopifnot("run all of rq18.R in this session first" =
            exists("A18") && exists("K18") && exists("ps18") && exists("pres18") && exists("off18") &&
            exists("cty18") && exists("today18") && exists("sites") && exists("cr") && exists("rural18"))
stopifnot("sites needs a site_id column" = "site_id" %in% names(sites))

## settings
LOSS_YEAR18d <- 2020L        # the yearly step with the jump in losses (2020 snapshot to 2021 snapshot)
GAIN_YEAR18d <- 2021L        # the yearly step with the jump in first offices (2021 snapshot to 2022 snapshot)
TWO_YEARS18d <- 8L           # quarters

## every row of the branch file from 2012Q2, marked by whether its credit union has a Call Report row that quarter.
## "Has a Call Report row" means: is on the list rq18 used to decide which offices count -- the every-size list read
## from the panel file (uni18) in version 3, or cr in the earlier versions.
inq18d <- if (exists("uni18")) unique(uni18[qidx >= QSTART, .(cu_number = as.numeric(cu_number), qidx = as.integer(qidx))]) else
                               unique(cr[qidx >= QSTART, .(cu_number = as.numeric(cu_number), qidx = as.integer(qidx))])
cat("List used to decide which offices count:", if (exists("uni18")) "the panel file, every size (rq18 version 3)" else "cr (rq18 versions 1 and 2)", "\n")
S18d <- sites[qidx >= QSTART & !is.na(site_id), .(cu_number = as.numeric(cu_number), qidx = as.integer(qidx), fips, site_id)]
## Alaska: the same step rq18.R took (version 1 folded the two new areas into 02261; version 2 follows the county list)
if (!exists("FOLD_AK18") || FOLD_AK18) S18d[fips %in% c("02063", "02066"), fips := "02261"] else S18d[fips == "02261", fips := "02063"]
S18d[, in_cr := FALSE]
S18d[inq18d, on = .(cu_number, qidx), in_cr := TRUE]
cuq18d <- unique(S18d[, .(cu_number, qidx)])                          # credit union and quarter pairs that are in the branch file at all
pair18d <- unique(pres18[, .(cu_number = as.numeric(cu_number), fips, qidx = as.integer(qidx))])   # credit union, county, quarter: has an office (rq18's table)
ctyq18d <- unique(pair18d[fips %in% rural18, .(fips, qidx)])          # rural county and quarter: has an office

## ---- D.1  two one-line checks -------------------------------------------------------------------
cat("Rural counties rq18.R left out (not in the census file under the same code):",
    paste(setdiff(rural_f, cen18$fips), collapse = ", "), "\n")                                       ## LOOK -- I expect 02063, 02066 (Alaska)
ids18d <- unique(sites[qidx == QEND & !is.na(site_id), .(cu_number, site_id)])
cat("Site ids used by more than one credit union in the latest quarter:", ids18d[, .N, by = site_id][N > 1L, .N],
    "of", uniqueN(ids18d$site_id), "\n")                                                              ## LOOK -- 0 = a site id names one office

## ---- D.2  the two files, quarter by quarter -------------------------------------------------------
## A bad quarter shows as a dip in one column. Which column dips says which file has the problem.
byq18d <- data.table(qidx = QSTART:QEND)
byq18d <- merge(byq18d, sites[qidx >= QSTART, .(branch_rows = .N, cus_in_branch_file = uniqueN(cu_number), rows_no_county = sum(is.na(fips))),
                              by = .(qidx = as.integer(qidx))], by = "qidx", all.x = TRUE)
byq18d <- merge(byq18d, inq18d[, .(cus_in_call_report = .N), by = qidx], by = "qidx", all.x = TRUE)
byq18d <- merge(byq18d, S18d[in_cr == TRUE, .(cus_in_both = uniqueN(cu_number)), by = qidx], by = "qidx", all.x = TRUE)
byq18d <- merge(byq18d, off18[fips %in% rural18, .(rural_counties_with_office = uniqueN(fips)), by = .(qidx = as.integer(qidx))],
                by = "qidx", all.x = TRUE)
setorder(byq18d, qidx)
byq18d[, change := rural_counties_with_office - shift(rural_counties_with_office)]
byq18d[, quarter := lab(qidx)]
WINDOW18d <- (LOSS_YEAR18d * 4L):(GAIN_YEAR18d * 4L + 6L)             # 2019Q4 to 2022Q2
print(byq18d[qidx %in% WINDOW18d | abs(change) >= 8,
             .(quarter, branch_rows, cus_in_branch_file, rows_no_county, cus_in_call_report, cus_in_both, rural_counties_with_office, change)])
                                   ## LOOK -- 2019Q4 to 2022Q2, plus any other quarter where rural counties with an office moved by 8 or more

## credit unions missing from a file in a quarter although they are in it BEFORE and AFTER that quarter
span18d <- inq18d[, .(from = min(qidx), to = max(qidx)), by = cu_number]
miss_cr18d <- span18d[, .(qidx = from:to), by = cu_number][!inq18d, on = .(cu_number, qidx)]
span18d <- cuq18d[, .(from = min(qidx), to = max(qidx)), by = cu_number]
miss_br18d <- span18d[, .(qidx = from:to), by = cu_number][!cuq18d, on = .(cu_number, qidx)]
gapq18d <- merge(miss_cr18d[, .(missing_from_call_report = .N), by = qidx], miss_br18d[, .(missing_from_branch_file = .N), by = qidx],
                 by = "qidx", all = TRUE)
for (v in c("missing_from_call_report", "missing_from_branch_file")) set(gapq18d, which(is.na(gapq18d[[v]])), v, 0L)
cat("Credit unions missing in the middle of their own record. Call Report file:", uniqueN(miss_cr18d$cu_number),
    "credit unions,", nrow(miss_cr18d), "quarters | branch file:", uniqueN(miss_br18d$cu_number), "credit unions,", nrow(miss_br18d), "quarters\n")   ## LOOK
if (nrow(gapq18d)) print(gapq18d[order(-(missing_from_call_report + missing_from_branch_file))][1:min(.N, 10L)][order(qidx),
                                 .(quarter = lab(qidx), missing_from_call_report, missing_from_branch_file)])
                                   ## LOOK -- the ten worst quarters. A few quarters far above the rest = a problem with that quarter's file

## ---- D.3  by year: counties going out and coming back -----------------------------------------------
## For each first office: did the county have an office less than two years earlier?
## For each loss: does the county have an office again within two years?
gain18d <- A18[y_gain == 1L, .(fips, start = qidx, nxt = qidx + 4L, year_from = snap_year, other_office)]
loss18d <- K18[y_loss == 1L, .(fips, start = qidx, nxt = qidx + 4L, year_from = snap_year)]
bef18d <- merge(gain18d[, .(fips, start)], ctyq18d, by = "fips", allow.cartesian = TRUE)[qidx < start][order(qidx), .(last_before = qidx[.N]), by = .(fips, start)]
gain18d <- merge(gain18d, bef18d, by = c("fips", "start"), all.x = TRUE)
gain18d[, had_office_recently := !is.na(last_before) & start - last_before <= TWO_YEARS18d]
aft18d <- merge(loss18d[, .(fips, nxt)], ctyq18d, by = "fips", allow.cartesian = TRUE)[qidx > nxt][order(qidx), .(back_at = qidx[1L]), by = .(fips, nxt)]
loss18d <- merge(loss18d, aft18d, by = c("fips", "nxt"), all.x = TRUE)
loss18d[, back_soon := !is.na(back_at) & back_at - nxt <= TWO_YEARS18d]
lastq18d <- merge(loss18d[, .(fips, nxt)], ctyq18d, by = "fips", allow.cartesian = TRUE)[qidx < nxt][order(qidx), .(last_seen = qidx[.N]), by = .(fips, nxt)]
loss18d <- merge(loss18d, lastq18d, by = c("fips", "nxt"), all.x = TRUE)

year18d <- merge(
  gain18d[, .(first_offices = .N, county_had_office_under_2yrs_before = sum(had_office_recently),
              outside_cu_office_there = sum(other_office == 1L)), by = year_from],
  loss18d[, .(lost = .N, office_back_within_2yrs = sum(back_soon)), by = year_from],
  by = "year_from", all = TRUE)[order(year_from)]
for (v in setdiff(names(year18d), "year_from")) set(year18d, which(is.na(year18d[[v]])), v, 0L)
print(year18d)                     ## LOOK -- a real first office has no office in the two years before; a real loss does not come back
cat("First offices:", nrow(gain18d), "| of which the county had an office less than two years before:", sum(gain18d$had_office_recently),
    "| Losses:", nrow(loss18d), "| of which an office is back within two years:", sum(loss18d$back_soon), "\n")   ## LOOK
cat("(Losses in the last two yearly steps cannot be followed for two years; they are counted as not back unless already back.)\n")

## ---- D.4  WHY: what the record says about each office -------------------------------------------------
## LOSSES. Take the sites the county's only credit union had there at the starting snapshot, and look for them
## in the branch file at the NEXT snapshot (the first one at which the county has no office).
ls18d <- merge(loss18d[, .(fips, start, nxt, year_from)], ps18[, .(fips, start = qidx, cu_number = as.numeric(cu_number))], by = c("fips", "start"))
ls18d <- merge(ls18d, S18d[in_cr == TRUE, .(fips, cu_number, site_id, qidx)], by = c("fips", "cu_number"), allow.cartesian = TRUE)
ls18d <- unique(ls18d[qidx == start | qidx == start - 1L, .(fips, start, nxt, year_from, cu_number, site_id)])
ls18d <- merge(ls18d, S18d[, .(site_id, nxt = qidx, cu_then = cu_number, fips_then = fips)], by = c("site_id", "nxt"),
               all.x = TRUE, allow.cartesian = TRUE)
ls18d[, `:=`(same_cu = !is.na(cu_then) & cu_then == cu_number, same_cty = !is.na(fips_then) & fips_then == fips)]
ls18d[, rank18d := fcase(same_cu & same_cty, 1L,                       # still listed, same credit union, same county
                         !same_cu & !is.na(cu_then) & same_cty, 2L,    # still listed in the county under another number
                         same_cu & !same_cty, 3L,                      # still in the file, another county code or none
                         default = 9L)]
ls18d <- ls18d[, .(rank18d = min(rank18d)), by = .(fips, start, nxt, year_from, cu_number, site_id)]
ls18d[, cu_in_cr     := inq18d[ls18d, on = .(cu_number, qidx = nxt), .N, by = .EACHI]$N > 0L]      # the credit union at the next snapshot
ls18d[, cu_in_branch := cuq18d[ls18d, on = .(cu_number, qidx = nxt), .N, by = .EACHI]$N > 0L]
later18d <- merge(unique(ls18d[, .(cu_number, fips, nxt)]), pair18d, by = c("cu_number", "fips"), allow.cartesian = TRUE)[qidx > nxt][order(qidx), .(cu_back_at = qidx[1L]), by = .(cu_number, fips, nxt)]
ls18d <- merge(ls18d, later18d, by = c("cu_number", "fips", "nxt"), all.x = TRUE)
## the same site in the same county LATER under another credit union number (offices changing hands with a delay)
hand18d <- merge(unique(ls18d[, .(site_id, fips, cu_number, nxt)]), S18d[, .(site_id, fips, cu_other = cu_number, qidx)],
                 by = c("site_id", "fips"), allow.cartesian = TRUE)[qidx > nxt & cu_other != cu_number][order(qidx), .(site_back_other_cu = qidx[1L]), by = .(site_id, fips, cu_number, nxt)]
ls18d <- merge(ls18d, hand18d, by = c("site_id", "fips", "cu_number", "nxt"), all.x = TRUE)
ls18d[rank18d == 9L, rank18d := fcase(!is.na(cu_back_at) & !cu_in_cr, 4L, !is.na(cu_back_at) & !cu_in_branch, 5L, !is.na(cu_back_at), 6L,
                                      !is.na(site_back_other_cu), 7L, default = 8L)]
WHY_LOSS18d <- c("1 office still listed; its credit union has no Call Report row that quarter",
                 "2 office still listed in the county, under another credit union number",
                 "3 office still in the branch file, under another county code or none",
                 "4 same credit union is back in the county later; no Call Report row at the snapshot",
                 "5 same credit union is back later; it is missing from the branch file at the snapshot",
                 "6 same credit union is back later; this office is not on its list at the snapshot",
                 "7 the same site is back in the county later, under another credit union number",
                 "8 GONE: neither the credit union nor the site comes back to the county")
loss_why18d <- ls18d[, .(rank18d = min(rank18d)), by = .(fips, start, year_from)]      # one line per county: its "most alive" office
loss_why18d[, `:=`(why = WHY_LOSS18d[rank18d], step = fifelse(year_from == LOSS_YEAR18d, "jump_year", "other_years"))]
print(dcast(loss_why18d, why ~ step, value.var = "fips", fun.aggregate = length))   ## LOOK -- LOSSES. Only line 8 is an office really gone
cat("Losses traced to a site:", nrow(loss_why18d), "of", nrow(loss18d), "\n")

## FIRST OFFICES. Take the sites the arriving credit union(s) had in the county at the next snapshot, and look
## for them in the branch file at the STARTING snapshot (when the county had no office).
gs18d <- merge(gain18d[, .(fips, start, nxt, year_from, other_office)], ps18[, .(fips, nxt = qidx, cu_number = as.numeric(cu_number))], by = c("fips", "nxt"))
gs18d <- merge(gs18d, S18d[in_cr == TRUE, .(fips, cu_number, site_id, qidx)], by = c("fips", "cu_number"), allow.cartesian = TRUE)
gs18d <- unique(gs18d[qidx >= nxt - 1L & qidx <= nxt + 1L, .(fips, start, nxt, year_from, other_office, cu_number, site_id)])
gs18d <- merge(gs18d, S18d[, .(site_id, start = qidx, cu_then = cu_number, fips_then = fips)], by = c("site_id", "start"),
               all.x = TRUE, allow.cartesian = TRUE)
gs18d[, `:=`(same_cu = !is.na(cu_then) & cu_then == cu_number, same_cty = !is.na(fips_then) & fips_then == fips)]
gs18d[, rank18d := fcase(same_cu & same_cty, 1L, !same_cu & !is.na(cu_then) & same_cty, 2L, same_cu & !same_cty, 3L, default = 9L)]
gs18d <- gs18d[, .(rank18d = min(rank18d)), by = .(fips, start, nxt, year_from, other_office, cu_number, site_id)]
gs18d[, cu_in_cr     := inq18d[gs18d, on = .(cu_number, qidx = start), .N, by = .EACHI]$N > 0L]    # the credit union at the starting snapshot
gs18d[, cu_in_branch := cuq18d[gs18d, on = .(cu_number, qidx = start), .N, by = .EACHI]$N > 0L]
earlier18d <- merge(unique(gs18d[, .(cu_number, fips, start)]), pair18d, by = c("cu_number", "fips"), allow.cartesian = TRUE)[qidx < start][order(qidx), .(cu_was_there = qidx[.N]), by = .(cu_number, fips, start)]
gs18d <- merge(gs18d, earlier18d, by = c("cu_number", "fips", "start"), all.x = TRUE)
## the same site in the same county EARLIER under another credit union number
hand18d <- merge(unique(gs18d[, .(site_id, fips, cu_number, start)]), S18d[, .(site_id, fips, cu_other = cu_number, qidx)],
                 by = c("site_id", "fips"), allow.cartesian = TRUE)[qidx < start & cu_other != cu_number][order(qidx), .(site_was_other_cu = qidx[.N]), by = .(site_id, fips, cu_number, start)]
gs18d <- merge(gs18d, hand18d, by = c("site_id", "fips", "cu_number", "start"), all.x = TRUE)
gs18d[rank18d == 9L, rank18d := fcase(!is.na(cu_was_there) & !cu_in_cr, 4L, !is.na(cu_was_there) & !cu_in_branch, 5L, !is.na(cu_was_there), 6L,
                                      !is.na(site_was_other_cu), 7L, default = 8L)]
WHY_GAIN18d <- c("1 office already listed; its credit union had no Call Report row that quarter",
                 "2 office already listed in the county, under another credit union number",
                 "3 office already in the branch file, under another county code or none",
                 "4 same credit union was in the county before; no Call Report row at the snapshot",
                 "5 same credit union was there before; it is missing from the branch file at the snapshot",
                 "6 same credit union was there before; this office is not on its list at the snapshot",
                 "7 the same site was in the county earlier, under another credit union number",
                 "8 NEW: neither the credit union nor the site was in the county before")
gain_why18d <- gs18d[, .(rank18d = min(rank18d)), by = .(fips, start, year_from, other_office)]
gain_why18d[, `:=`(why = WHY_GAIN18d[rank18d], step = fifelse(year_from == GAIN_YEAR18d, "jump_year", "other_years"))]
print(dcast(gain_why18d, why ~ step, value.var = "fips", fun.aggregate = length))   ## LOOK -- FIRST OFFICES. Only line 8 is a new office
cat("First offices traced to a site:", nrow(gain_why18d), "of", nrow(gain18d),
    "| NEW ones (line 8) in a county where a credit union outside the Call Report file already had an office:",
    gain_why18d[rank18d == 8L & other_office == 1L, .N], "of", gain_why18d[rank18d == 8L, .N], "\n")          ## LOOK

## lines 1 and 4 say "no Call Report row". Is the credit union in the Call Report file that quarter under ANOTHER charter number?
## (needs the join number in both tables; skipped if either lacks it)
if ("join_number" %in% names(cr) && "join_number" %in% names(sites)) {
  jn18d <- unique(sites[!is.na(join_number), .(cu_number, qidx = as.integer(qidx), join_number)])
  crj18d <- unique(cr[!is.na(join_number), .(join_number, qidx = as.integer(qidx), cu_in_cr_file = cu_number)])
  no_row18d <- rbind(unique(ls18d[rank18d %in% c(1L, 4L), .(cu_number, qidx = nxt)]), unique(gs18d[rank18d %in% c(1L, 4L), .(cu_number, qidx = start)]))
  no_row18d <- merge(unique(no_row18d), jn18d, by = c("cu_number", "qidx"), all.x = TRUE)
  no_row18d <- merge(no_row18d, crj18d, by = c("join_number", "qidx"), all.x = TRUE)
  cat("Credit union and quarter pairs with no Call Report row (lines 1 and 4):", uniqueN(no_row18d[, .(cu_number, qidx)]),
      "| of which the Call Report file has the same join number that quarter under another charter number:",
      uniqueN(no_row18d[!is.na(cu_in_cr_file) & cu_in_cr_file != cu_number, .(cu_number, qidx)]), "\n")                           ## LOOK
} else cat("(join number not in both tables: the charter-number check is skipped)\n")

## ---- D.5  WHEN and WHO: the 2020-2021 jump ------------------------------------------------------------
## the counties that lost their only credit union in the jump year: last quarter seen with an office, first quarter back
print(loss18d[year_from == LOSS_YEAR18d, .(counties = .N), by = .(last_seen = lab(last_seen), back = fifelse(is.na(back_at), "not back", lab(back_at)))][order(-counties)][1:min(.N, 8L)])
                                   ## LOOK -- one or two lines holding most of the counties = particular quarters are the problem
who18d <- unique(ls18d[year_from == LOSS_YEAR18d, .(cu_number, fips)])[, .(counties = .N), by = cu_number][order(-counties)]
cat("Credit unions behind the", nrow(loss18d[year_from == LOSS_YEAR18d]), "losses of the jump year:", nrow(who18d),
    "| counties from the largest five:", sum(head(who18d$counties, 5L)), "\n")                           ## LOOK -- one credit union, or many?
name_col18d <- intersect(c("cu_name", "CU_NAME", "name"), names(sites))[1]
if (!is.na(name_col18d)) who18d <- merge(who18d, unique(sites[qidx == LOSS_YEAR18d * 4L + 1L, c("cu_number", name_col18d), with = FALSE], by = "cu_number")[, cu_number := as.numeric(cu_number)],
                                         by = "cu_number", all.x = TRUE)[order(-counties)]
print(head(who18d, 5L))                                                                                  ## LOOK
st18d <- loss18d[year_from == LOSS_YEAR18d, .(counties = .N), by = .(state_fips = substr(fips, 1, 2))][order(-counties)]
cat("States of those counties (state code: counties):", paste0(st18d$state_fips, ": ", st18d$counties, collapse = " | "), "\n")   ## LOOK -- one state, or spread out?
cat("Counties in BOTH the jump-year losses and the next year's first offices:",
    length(intersect(loss18d[year_from == LOSS_YEAR18d, fips], gain18d[year_from == GAIN_YEAR18d, fips])), "\n")                  ## LOOK

## ---- D.6  population growth across the 2020 census ---------------------------------------------------
## From the 2021 snapshot on, "growth over five years" compares an estimate built on the 2020 census with one
## built on the 2010 census. In small counties the two can differ a lot, which shows up as wild growth.
print(today18[order(pop_growth)][c(1:3, (.N - 2L):.N), .(fips, residents = round(pop), growth_pct_a_year = round(pop_growth, 1),
                                                       gain_chance = round(gain_chance, 3), keep_chance = round(keep_chance, 3))])   ## LOOK -- the extremes today
print(cty18[, .(county_years = .N, beyond_5pct_a_year = sum(abs(pop_growth) > 5), lowest = round(min(pop_growth), 1), highest = round(max(pop_growth), 1)),
            by = .(snapshots = fifelse(snap_year <= 2020L, "2013 to 2020 (one set of estimates)", "2021 to 2026 (across the 2020 census)"))])   ## LOOK
cat("Done. Nothing was changed.\n")
