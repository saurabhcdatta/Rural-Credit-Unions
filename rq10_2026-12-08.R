###############################################################################
# rq10.R  --  RQ10: How far back does the record let us look?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY IT MATTERS
#   Tells us which long-run trends we can responsibly put in front of Congress:
#   for each series, the first year it exists, the first year it is CONSISTENT
#   (no definition break), and the breaks a reader must know about.
#
# WHAT EACH BLOCK DOES
#   10.0  set-up
#   10.1  the raw call-report panel: which years exist, how many credit unions
#   10.2  field coverage: for each key variable, the share of credit unions
#         reporting it, year by year -> first and last year of good coverage
#   10.3  definition breaks: quarters where a sector total jumps (form changes)
#   10.4  branch (office) data: first quarter, and when coverage became complete
#   10.5  the rural definition: how many credit unions change status between the
#         2013 and 2024 county codes (why a long series must hold one vintage)
#   10.6  the readiness table (what we can show, from when) + a timeline chart
#
# REQUIRES  M0_setup.R, 2_rural_counties.R, 3_callreport.R (cr). For 10.4,
#           maps.R through its base-geometry block (sites). Reads PANEL_FILE.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
stopifnot("PANEL_FILE not set -- run the setup script" = exists("PANEL_FILE"))
OUT10 <- file.path(OUT_DIR, "rq10"); dir.create(OUT10, recursive = TRUE, showWarnings = FALSE)
lab <- function(q) sprintf("%dQ%d", (q - 1L) %/% 4L, (q - 1L) %% 4L + 1L)

## ---- 10.1  the raw panel: which years, how many credit unions ---------------------------
hdr <- names(haven::read_dta(PANEL_FILE, n_max = 0))
VARS <- intersect(c("assets_tot", "members", "members_pot", "lns_tot", "dep_tot", "networth", "networth_tot",
                    "pcanetworth", "roa", "dq_rate", "lns_comm", "lns_mbl", "lns_mbl_part723", "dq_comm", "dq_mbl",
                    "lns_re_1_tot", "lns_re_1_tot_ncomm", "lns_auto", "lns_cc", "limited_inc", "ismdi",
                    "county_code", "zip", "outcome", "year_opened_CU030"), hdr)
cat("Fields checked:", length(VARS), "\n"); print(setdiff(c("assets_tot", "members", "networth", "roa", "county_code"), VARS))   ## LOOK -- should be empty
raw <- haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(c("cu_number", "year", "quarter", "cu_type", VARS)))
raw <- as.data.table(haven::zap_labels(raw))
raw[, `:=`(year = as.integer(year), quarter = as.integer(quarter))]
raw[, cu_type := suppressWarnings(as.integer(as.character(cu_type)))]
raw <- raw[cu_type %in% c(1L, 2L)]                                                     # federally insured, as in the study
yrs <- raw[quarter == 4L | (year == max(year) & quarter == max(quarter[year == max(year)])),
           .(credit_unions = uniqueN(cu_number)), by = year][order(year)]
print(yrs, nrows = 500)                                                                     ## LOOK -- how far back does the panel go?
cat("Panel runs", min(raw$year), "to", max(raw$year), "\n")

## ---- 10.2  field coverage, year by year -------------------------------------------------
## share of credit unions (Q4 of each year) with a non-missing value; a field is "good"
## in a year if at least 90% report it
q4 <- raw[quarter == 4L | year == max(year)]
cov <- rbindlist(lapply(VARS, function(v) {
  q4[, .(field = v, pct_reporting = round(100 * mean(!is.na(get(v))), 1),
         pct_nonzero = if (is.numeric(get(v))) round(100 * mean(get(v) != 0, na.rm = TRUE), 1) else NA_real_), by = year]
}))
cov_w <- dcast(cov, field ~ year, value.var = "pct_reporting")
print(cov_w)                                                                            ## LOOK -- the coverage grid (% reporting)
span <- cov[pct_reporting >= 90, .(good_from = min(year), good_to = max(year), years_good = .N), by = field]
span <- merge(data.table(field = VARS), span, by = "field", all.x = TRUE)
print(span[order(good_from)])                                                           ## LOOK -- first/last year with 90%+ coverage

## ---- 10.3  definition breaks: sector totals that jump ------------------------------------
## a quarter-on-quarter change of more than 25% in a sector total almost always means
## a form change, not the economy
## networth is a ratio (% of assets), so it is not summed; networth_tot is the dollar amount
num_vars <- intersect(c("assets_tot", "lns_tot", "lns_comm", "lns_mbl", "lns_mbl_part723", "lns_re_1_tot",
                        "lns_re_1_tot_ncomm", "networth_tot", "members"), VARS)
## before about 2002 small credit unions filed only in Q2 and Q4, so Q1/Q3 totals swing;
## breaks are checked on Q2/Q4 only before 2003 and on every quarter from 2003
filers <- raw[, .(filers = uniqueN(cu_number)), by = .(year, quarter)][order(year, quarter)]
print(filers[year <= 2004], nrows = 500)                                                 ## LOOK -- fewer filers in Q1/Q3 = semiannual filing
semi_to <- filers[, .(ratio = min(filers) / max(filers)), by = year][ratio < 0.9, max(year)]
cat("Semiannual filing visible through:", ifelse(length(semi_to) && is.finite(semi_to), semi_to, "none"), "\n")   ## LOOK
tot <- raw[year >= 2003L | quarter %in% c(2L, 4L),
           lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE)), by = .(year, quarter), .SDcols = num_vars]
setorder(tot, year, quarter)
brk <- rbindlist(lapply(num_vars, function(v) {
  x <- tot[[v]]; ch <- 100 * (x / shift(x) - 1)
  out <- tot[, .(field = v, quarter = sprintf("%dQ%d", year, quarter), total = x, prev = shift(x), pct_change = round(ch, 1))]
  out[(is.finite(pct_change) & abs(pct_change) > 25) | (total == 0 & prev > 0) | (total > 0 & prev == 0)][, prev := NULL][]
}))
print(brk)                                                                              ## LOOK -- each row is a likely form change
fwrite(tot, file.path(OUT10, "rq10_sector_totals.csv"))

## ---- 10.4  branch (office) data -------------------------------------------------------------
if (exists("sites")) {
  setDT(sites)
  sq <- sites[, .(offices = .N, credit_unions_with_offices = uniqueN(cu_number)), by = qidx][order(qidx)]
  cu_q <- raw[, .(credit_unions = uniqueN(cu_number)), by = .(qidx = year * 4L + quarter)]
  sq <- merge(sq, cu_q, by = "qidx", all.x = TRUE)
  sq[, pct_cus_with_offices := round(100 * credit_unions_with_offices / credit_unions, 1)]
  sq[, quarter := lab(qidx)]
  print(sq[, .(quarter, offices, credit_unions_with_offices, credit_unions, pct_cus_with_offices)], nrows = 500)   ## LOOK -- when does it reach ~100%?
  full_from <- sq[pct_cus_with_offices >= 97, lab(min(qidx))]
  cat("Branch data first quarter:", lab(min(sq$qidx)), "| complete (97%+ of credit unions) from:", full_from, "\n")   ## LOOK
} else { sq <- NULL; full_from <- NA; cat("10.4 skipped: run maps.R base block first (it builds `sites`)\n") }

## ---- 10.5  the rural definition: 2013 vs 2024 county codes ----------------------------------
if (all(c("rural_2013", "rural_2024") %in% names(cr))) {
  setDT(cr)
  cz <- cr[qidx == max(qidx)]
  sw <- cz[, .(credit_unions = .N,
               rural_2024 = sum(rural_2024 == 1L, na.rm = TRUE),
               rural_2013 = sum(rural_2013 == 1L, na.rm = TRUE),
               rural_under_both = sum(rural_2024 == 1L & rural_2013 == 1L, na.rm = TRUE),
               became_rural = sum(rural_2024 == 1L & rural_2013 == 0L, na.rm = TRUE),
               no_longer_rural = sum(rural_2024 == 0L & rural_2013 == 1L, na.rm = TRUE))]
  print(sw)                                                                             ## LOOK -- why one vintage must be held fixed
} else { sw <- NULL; cat("10.5: cr has no rural_2013/rural_2024 columns -- skipped\n") }

## ---- 10.6  the readiness table and a timeline chart ------------------------------------------
## Known breaks from the study (5300 schedule changes, data sources). Coverage years from 10.2
## are merged in where the field was checked; edit `ready` if 10.2/10.3 show otherwise.
ready <- data.table(
  series = c("Number of credit unions (charters)", "Assets, members, loans, shares", "Net worth, ROA, delinquency",
             "Business lending (cap measure, MBL part 723)", "Business lending, total and delinquency", "First mortgages",
             "Farm (agricultural) loans", "Farm-loan delinquency", "Risk-based / PCA net worth",
             "Offices (headquarters and branches)", "Year opened (new charters)", "Rural definition (county codes)"),
  field = c(NA, "assets_tot", "networth_tot", "lns_mbl_part723", "lns_comm", "lns_re_1_tot", NA, NA, "pcanetworth",
            NA, "year_opened_CU030", NA),
  consistent_from = c(2000L, 2000L, 2000L, 2004L, 2017L, 2000L, 2017L, 2022L, 2013L, 2012L, 2000L, NA),
  consistent_to   = c(NA, NA, NA, NA, NA, 2021L, NA, NA, 2020L, NA, NA, NA),
  break_note = c("Q2/Q4 only before 2003 (semiannual filing by small credit unions)",
                 "Q2/Q4 only before 2003",
                 "Q2/Q4 only before 2003; networth is a ratio, networth_tot the dollar amount",
                 "Continuous 2004-2026: the long-run business-lending series",
                 "lns_mbl/dq_mbl end 2016; lns_comm/dq_comm from 2017Q3",
                 "Field split in 2022Q1 (commercial / non-commercial); bridge with care",
                 "Farm accounts (042A5-A9) begin 2017Q3",
                 "Farm delinquency and charge-offs begin 2022Q1",
                 "Reported 2013-2020 only",
                 "Branch files from 2010Q3 (89% coverage); complete from 2012Q2",
                 "From FOICU, complete throughout",
                 "Hold one vintage fixed: 2013 and 2024 codes differ for 169 counties"))
ready <- merge(ready, span, by = "field", all.x = TRUE, sort = FALSE)
ready[, verdict := fcase(is.na(consistent_from), "Snapshot only (one vintage at a time)",
                         !is.na(consistent_to), sprintf("Usable %d-%d only", consistent_from, consistent_to),
                         consistent_from <= 2004L, sprintf("Long-run trend from %d", consistent_from),
                         default = sprintf("Short series from %d", consistent_from))]
print(ready[, .(series, consistent_from, consistent_to, good_from, good_to, verdict)])   ## LOOK -- the slide table
fwrite(ready, file.path(OUT10, "rq10_readiness.csv"))
fwrite(cov_w, file.path(OUT10, "rq10_field_coverage.csv"))
if (!is.null(sq)) fwrite(sq, file.path(OUT10, "rq10_branch_coverage.csv"))

## timeline: one bar per series, from the first consistent year to the latest year
zy <- max(raw$year)
tl <- ready[!is.na(consistent_from), .(series, from = consistent_from, to = fifelse(is.na(consistent_to), zy, consistent_to),
                                       kind = fcase(!is.na(consistent_to), "Ends (definition break)", consistent_from <= 2004L, "Long-run (from 2000-2004)", default = "From 2012 or later"))]
tl[, series := factor(series, levels = rev(series[order(from)]))]
p10 <- ggplot(tl) +
  geom_segment(aes(x = from, xend = to + 1, y = series, yend = series, colour = kind), linewidth = 6) +
  geom_text(aes(x = from - 0.2, y = series, label = from), hjust = 1, size = 3.2, colour = "#5B6B72") +
  scale_colour_manual(values = c("Long-run (from 2000-2004)" = "#0E4C55", "From 2012 or later" = "#6BAED6", "Ends (definition break)" = "#E6550D"), name = NULL) +
  scale_x_continuous(limits = c(1998, zy + 1), breaks = seq(2000, zy, 4)) +
  labs(title = "How far back each series is consistent", x = NULL, y = NULL,
       caption = "Federally insured credit unions, NCUA call reports and branch files. Bars start at the first year with a consistent definition. Preliminary.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"),
                                        panel.grid.major.y = element_blank())
ggsave(file.path(OUT10, "rq10_timeline.png"), p10, width = 10, height = 5.5, dpi = 300, bg = "white")

cat("\n=== SLIDE NUMBERS, Q10 ===\n")
cat("Raw panel:", min(raw$year), "-", zy, "| study universe from 2010.\n")
cat("Long-run (from 2000-2004):", paste(ready[consistent_from <= 2004L & is.na(consistent_to), series], collapse = "; "), "\n")
cat("Shorter or broken:", paste(ready[consistent_from > 2004L | !is.na(consistent_to), series], collapse = "; "), "\n")
cat("Files written to", OUT10, "\n")
