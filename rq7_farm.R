###############################################################################
# rq7_farm.R  --  RESEARCH QUESTION 7 (new numbering, Dec 2026)
# "How many credit unions lend to farms and ranches?"
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY IT MATTERS
#   It decides whether agriculture gets a CHAPTER or a PARAGRAPH in the report.
#   A chapter needs farm lending to be (a) common among rural credit unions,
#   (b) a real part of their books, (c) growing or important to their results.
#   A paragraph is enough if it is a niche of a few specialists.
#
# WHAT RQ6 ALREADY FOUND (rq6.R, block 6.5) -- this script goes deeper
#   90 of 463 rural CUs (19%) lend to farms vs 386 (11%) of others; +10.1 pts
#   like-for-like. Rural CUs hold 36% of CU farm loans ($4.29bn in all).
#   19 of 35 rural CUs in farming-dependent counties lend to farms.
#
# WHAT EACH BLOCK DOES
#   7.0  gates and set-up
#   7.1  load: loan columns from the panel + farm loans from the AgLending build
#   7.2  WHO lends to farms (latest quarter), rural vs other
#   7.3  HOW MUCH: farm share of the loan book; how many are farm-focused;
#        how concentrated CU farm lending is in a few credit unions
#   7.4  WHAT KIND: farmland vs production; own loans vs bought from others;
#        new lending this year
#   7.5  OVER TIME, 2017-latest: lenders, dollars, who started and who stopped
#   7.6  WHERE: by state, and in farming-dependent counties
#   7.7  RISK: farm delinquency and charge-offs vs the whole loan book
#   7.8  DOES IT MATTER for results? farm-focused rural CUs vs similar rural CUs
#   7.9  the chapter-or-paragraph scorecard, CSVs, slide numbers
#
# DEFINITIONS (same as RQ6 and the AgLending work)
#   Farm loans    = agricultural commercial loans, 5300 account 042A9
#                   (= farmland-secured 042A5/A7 + production 042A6/A8;
#                    A7/A8 = participations bought from other lenders)
#   Lends to farms = any farm balance OR any farm lending year-to-date in the
#                   past two years (9 quarters)
#   Farm-focused  = farm loans at least 10% of the loan book
#   Data begin 2017Q3 (balances) and 2022Q1 (delinquency, charge-offs)
#
# REQUIRES  M0_setup.R, 2_rural_counties.R, 3_callreport.R (cr); the AgLending
#           all_in.dta; for 7.6(b) maps.R through MAP 9 (builds `typ`).
#           Packages: data.table, dplyr, tidyr, fixest, ggplot2, haven.
#
# NOTE ON FILE NAMES  This is the NEW RQ7. The old RQ7 (new charters) is now
# RQ8 -- rename rq7.R -> rq8.R and maps_rq7.R -> maps_rq8.R on your side.
###############################################################################

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(tidyr); library(fixest); library(ggplot2)
})

## ---- 7.0  gates and set-up ---------------------------------------------------------
if (!exists("assert_universe")) source(file.path(CODE_DIR, "universe.R"))
setDT(cr); assert_universe(cr, "rq7_farm.R")
stopifnot("PANEL_FILE not set -- run the setup script" = exists("PANEL_FILE"))
OUT7 <- file.path(OUT_DIR, "rq7_farm"); dir.create(OUT7, recursive = TRUE, showWarnings = FALSE)
q_lab <- function(q) sprintf("%dQ%d", (q - 1L) %/% 4L, ((q - 1L) %% 4L) + 1L)
QZ       <- max(cr$qidx)
AG_START <- 2017L * 4L + 3L      # 2017Q3: farm balances begin
DQ_START <- 2022L * 4L + 1L      # 2022Q1: farm delinquency and charge-offs begin
FOCUS    <- 10                   # farm-focused = farm loans >= 10% of all loans
CTRL     <- "ln_assets + I(ln_assets^2) + age_q + lid + mdi + fed + cecl_flag"   # as RQ1
cat("Latest quarter:", q_lab(QZ), "| farm data from", q_lab(AG_START), "\n")       ## LOOK

## ---- 7.1  load the data --------------------------------------------------------------
## (a) commercial loans from the panel (farm loans are a slice of these)
hdr  <- names(haven::read_dta(PANEL_FILE, n_max = 0))
want <- intersect(c("lns_comm", "lns_comm_ag"), hdr)
extra <- haven::read_dta(PANEL_FILE, col_select = tidyselect::all_of(c("cu_number", "year", "quarter", want))) %>%
  haven::zap_labels() %>%
  mutate(cu_number = as.numeric(cu_number), qidx = as.integer(year) * 4L + as.integer(quarter)) %>%
  select(-year, -quarter) %>%
  distinct(cu_number, qidx, .keep_all = TRUE)
extra <- extra[, c("cu_number", "qidx", setdiff(names(extra), c(names(cr), "cu_number", "qidx")))]

## (b) farm loans from the AgLending build (join_number x Stata quarter)
AG_FILE <- "S:/Projects/AgLending/2026Q2/all_in.dta"     # point this at the latest AgLending output
AG_VARS <- c("acct_042a5", "acct_042a6", "acct_042a7", "acct_042a8", "acct_042a9",
             "acct_463a5", "acct_463a6", "acct_463a7", "acct_463a8",
             "acct_dl0090", "acct_dl0118", "acct_ch0025", "acct_ch0033")
stopifnot("AG_FILE not found -- ask for all_in.dta from the AgLending folder" = file.exists(AG_FILE))
ag <- haven::read_dta(AG_FILE, col_select = tidyselect::any_of(c("join_number", "q_period", AG_VARS))) %>%
  haven::zap_labels()
print(setdiff(AG_VARS, names(ag)))                                                   ## LOOK -- should be empty
ag <- ag %>%
  mutate(join_number = as.numeric(join_number),
         qidx = (1960L + as.integer(q_period) %/% 4L) * 4L + (as.integer(q_period) %% 4L + 1L)) %>%   # Stata %tq -> year*4+quarter
  transmute(join_number, qidx,
            ag_total      = acct_042a9,
            ag_farmland   = acct_042a5 + acct_042a7,
            ag_production = acct_042a6 + acct_042a8,
            ag_bought     = acct_042a7 + acct_042a8,          # participations bought from other lenders
            ag_ytd        = acct_463a5 + acct_463a6 + acct_463a7 + acct_463a8,
            ag_dq60       = acct_dl0090 + acct_dl0118,
            ag_chgoff_ytd = acct_ch0025 + acct_ch0033) %>%
  distinct(join_number, qidx, .keep_all = TRUE)

## (c) one table: every credit union-quarter from 2017Q3, with farm loans
stopifnot("cr has no join_number -- add it to KEEP in 3_callreport.R" = "join_number" %in% names(cr))
d <- cr %>% as_tibble() %>%
  filter(qidx >= AG_START, !is.na(rural)) %>%
  left_join(extra, by = c("cu_number", "qidx")) %>%
  mutate(join_number = as.numeric(join_number)) %>%
  left_join(ag, by = c("join_number", "qidx")) %>%
  mutate(across(c(ag_total, ag_farmland, ag_production, ag_bought, ag_ytd), ~ replace_na(.x, 0)),
         across(c(ag_dq60, ag_chgoff_ytd), ~ ifelse(qidx < DQ_START, NA_real_, replace_na(.x, 0))),
         yr = (qidx - 1L) %/% 4L,
         area = ifelse(rural == 1L, "Rural", "Other"),
         farm_share = ifelse(lns_tot > 0, 100 * ag_total / lns_tot, NA_real_))
cat("Rows:", format(nrow(d), big.mark = ","), "| credit unions:", n_distinct(d$cu_number), "\n")   ## LOOK
d %>% filter(qidx == QZ) %>%
  summarise(farm_loans_bn = round(sum(ag_total) / 1e9, 2),
            commercial_bn = if ("lns_comm" %in% names(d)) round(sum(as.numeric(lns_comm), na.rm = TRUE) / 1e9, 1) else NA_real_,
            panel_comm_ag_bn = if ("lns_comm_ag" %in% names(d)) round(sum(as.numeric(lns_comm_ag), na.rm = TRUE) / 1e9, 2) else NA_real_) %>%
  print()                                                                            ## LOOK -- about $4.3bn; panel field close

## the "lends to farms" flag: any balance or new farm lending in the past 9 quarters
lends_flag <- function(q) d %>% filter(qidx %in% (q - 8L):q) %>% group_by(cu_number) %>%
  summarise(lends = any(ag_total > 0 | ag_ytd > 0), .groups = "drop")

## ---- 7.2  WHO lends to farms ----------------------------------------------------------
now <- d %>% filter(qidx == QZ) %>%
  left_join(lends_flag(QZ), by = "cu_number") %>%
  mutate(lends = lends %in% TRUE)
who <- now %>% group_by(area) %>%
  summarise(credit_unions = n(), lend_to_farms = sum(lends), pct_lend = round(100 * mean(lends), 1),
            farm_loans_m = round(sum(ag_total) / 1e6, 1), .groups = "drop") %>%
  mutate(pct_of_cu_farm_lenders = round(100 * lend_to_farms / sum(lend_to_farms), 1),
         pct_of_cu_farm_dollars = round(100 * farm_loans_m / sum(farm_loans_m), 1))
print(who)                                                                           ## LOOK -- the headline: 1 in 5 rural?

## ---- 7.3  HOW MUCH: share of the loan book, focus, concentration ----------------------
lenders <- now %>% filter(lends, lns_tot > 0)
bands <- lenders %>%
  mutate(band = cut(farm_share, c(-Inf, 1, 5, 10, 25, Inf), right = FALSE,
                    labels = c("under 1%", "1-5%", "5-10%", "10-25%", "25% or more"))) %>%
  count(area, band) %>% group_by(area) %>% mutate(pct = round(100 * n / sum(n), 1)) %>% ungroup()
print(bands)                                                                         ## LOOK -- mostly a sideline, or a core business?
lenders %>% group_by(area) %>%
  summarise(lenders = n(),
            median_farm_share = round(median(farm_share), 2),
            farm_focused = sum(farm_share >= FOCUS),
            farm_focused_pct_of_all_cus = NA_real_, .groups = "drop") %>%
  left_join(who %>% select(area, credit_unions), by = "area") %>%
  mutate(farm_focused_pct_of_all_cus = round(100 * farm_focused / credit_unions, 1)) %>%
  print()                                                                            ## LOOK -- how many depend on farming?

## concentration: how much of credit-union farm lending sits with the biggest 10?
conc <- lenders %>% arrange(desc(ag_total)) %>%
  summarise(top10_pct = round(100 * sum(head(ag_total, 10)) / sum(ag_total), 1),
            top25_pct = round(100 * sum(head(ag_total, 25)) / sum(ag_total), 1))
conc_r <- lenders %>% filter(area == "Rural") %>% arrange(desc(ag_total)) %>%
  summarise(rural_top10_pct_of_rural = round(100 * sum(head(ag_total, 10)) / sum(ag_total), 1))
print(bind_cols(conc, conc_r))                                                       ## LOOK -- a few specialists or broad-based?
lenders %>% arrange(desc(ag_total)) %>% slice_head(n = 15) %>%
  transmute(cu_number, area, state_code, assets_m = round(assets_tot / 1e6), farm_loans_m = round(ag_total / 1e6, 1),
            farm_share = round(farm_share, 1)) %>% print()                           ## LOOK -- internal only, don't publish names

## ---- 7.4  WHAT KIND of farm lending ----------------------------------------------------
kind <- lenders %>% group_by(area) %>%
  summarise(farm_loans_m = round(sum(ag_total) / 1e6, 1),
            pct_farmland    = round(100 * sum(ag_farmland) / sum(ag_total), 1),
            pct_production  = round(100 * sum(ag_production) / sum(ag_total), 1),
            pct_bought_in   = round(100 * sum(ag_bought) / sum(ag_total), 1),
            lenders_buying_in = sum(ag_bought > 0),
            new_lending_ytd_m = round(sum(ag_ytd) / 1e6, 1), .groups = "drop")
print(kind)                                                                          ## LOOK -- own members' farms, or bought exposure?

## ---- 7.5  OVER TIME: lenders, dollars, starters and stoppers ---------------------------
## one point a year: each year's Q4 (and the latest quarter)
pts <- sort(unique(c(seq(2017L * 4L + 4L, QZ, by = 4L), QZ)))
over_time <- bind_rows(lapply(pts, function(q) {
  d %>% filter(qidx == q) %>% left_join(lends_flag(q), by = "cu_number") %>% mutate(lends = lends %in% TRUE) %>%
    group_by(area) %>%
    summarise(quarter = q_lab(q), credit_unions = n(), lend_to_farms = sum(lends),
              pct_lend = round(100 * mean(lends), 1), farm_loans_m = round(sum(ag_total) / 1e6, 1),
              .groups = "drop")
}))
print(over_time %>% arrange(area, quarter), n = Inf)                                 ## LOOK -- spreading, or shrinking to specialists?

## starters and stoppers among credit unions present at both ends
q_start <- min(pts[pts >= AG_START + 8L])           # first point with a full 9-quarter look-back
## (named q_start, not first_q: cr already has a COLUMN called first_q, and dplyr would use the column)
both <- inner_join(
  d %>% filter(qidx == q_start) %>% left_join(lends_flag(q_start), by = "cu_number") %>% transmute(cu_number, area, then = lends %in% TRUE),
  d %>% filter(qidx == QZ)      %>% left_join(lends_flag(QZ),      by = "cu_number") %>% transmute(cu_number, now = lends %in% TRUE),
  by = "cu_number")
both %>% group_by(area) %>%
  summarise(present_both = n(), lent_both = sum(then & now), started = sum(!then & now),
            stopped = sum(then & !now), .groups = "drop") %>%
  mutate(period = paste(q_lab(q_start), "to", q_lab(QZ))) %>% print()                ## LOOK
## credit unions that lent to farms and then LEFT altogether (merged or closed)
d %>% filter(qidx == q_start) %>% left_join(lends_flag(q_start), by = "cu_number") %>%
  filter(lends %in% TRUE, !cu_number %in% d$cu_number[d$qidx == QZ]) %>%
  count(area, name = "farm_lenders_gone_since") %>% print()                           ## LOOK

## ---- 7.6  WHERE --------------------------------------------------------------------------
## (a) by state: rural credit unions only
by_state <- now %>% filter(area == "Rural") %>% group_by(state_code) %>%
  summarise(rural_cus = n(), lend_to_farms = sum(lends), pct_lend = round(100 * mean(lends)),
            farm_loans_m = round(sum(ag_total) / 1e6, 1), .groups = "drop") %>%
  arrange(desc(lend_to_farms))
print(by_state, n = 25)                                                              ## LOOK -- the Plains and Upper Midwest?

## (b) farming-dependent counties (USDA typology, built by maps.R MAP 9)
if (exists("typ") && "farming" %in% names(typ)) {
  now <- now %>% left_join(as_tibble(typ) %>% select(fips, farming), by = "fips") %>% mutate(farming = farming %in% TRUE)
  now %>% group_by(area, farming_county = farming) %>%
    summarise(credit_unions = n(), lend_to_farms = sum(lends), do_not_lend = sum(!lends),
              pct_lend = round(100 * mean(lends), 1), farm_loans_m = round(sum(ag_total) / 1e6, 1), .groups = "drop") %>%
    print()                                                                          ## LOOK -- the "nearly half don't" figure
} else cat("7.6(b) skipped: run maps.R through MAP 9 first (it builds `typ`).\n")

## ---- 7.7  RISK: farm loans vs the whole loan book (2022 on) ---------------------------
## delinquency = 60+ days, share of balances; charge-offs = year-to-date at Q4 / Q4 balance
## cr has dq_rate (delinquency as a share of loans) but no dollar field, so the whole-book
## rate is dq_rate weighted by total loans, for the SAME farm-lending credit unions
cat("Median dq_rate:", median(d$dq_rate, na.rm = TRUE), "(about 0.5 = percent; about 0.005 = fraction)\n")   ## LOOK
DQ_SCALE <- if (median(d$dq_rate, na.rm = TRUE) < 0.1) 100 else 1
risk <- d %>% filter(qidx >= DQ_START, (qidx - 1L) %% 4L == 3L | qidx == QZ, ag_total > 0) %>%
  group_by(yr, area) %>%
  summarise(farm_dq_pct     = round(100 * sum(ag_dq60, na.rm = TRUE) / sum(ag_total), 2),
            farm_chgoff_pct = round(100 * sum(ag_chgoff_ytd, na.rm = TRUE) / sum(ag_total), 2),
            whole_book_dq_pct = round(DQ_SCALE * sum(dq_rate * lns_tot, na.rm = TRUE) / sum(lns_tot[!is.na(dq_rate)], na.rm = TRUE), 2),
            .groups = "drop")
print(risk, n = Inf)                                                                 ## LOOK -- riskier than the rest of the book?
## (the latest-quarter charge-off is year-to-date, so it covers part of the year only)

## ---- 7.8  DOES IT MATTER: farm-focused rural CUs vs similar rural CUs -----------------
## Rural credit unions only, regression sample (>= $1m), same model as RQ1:
## does a credit union with 10%+ of its book in farm loans grow faster, earn more,
## or hold more capital than a rural credit union of the same size, state and quarter?
est <- d %>% filter(rural == 1L, est_sample %in% TRUE, lns_tot > 0) %>%
  mutate(farm_focused = as.integer(farm_share >= FOCUS),
         any_farm = as.integer(ag_total > 0))
cat("Rural CU-quarters:", nrow(est), "| farm-focused:", sum(est$farm_focused), "\n")  ## LOOK
OUTS <- intersect(c("g_assets", "g_loans", "roa_pct", "networth_pct"), names(est))
eff <- bind_rows(lapply(OUTS, function(y) {
  m <- feols(as.formula(paste(y, "~ farm_focused + any_farm +", CTRL, "| st^qtr")), est, cluster = ~ cu_number)
  ct <- coeftable(m)
  data.frame(outcome = y,
             farm_focused = round(ct["farm_focused", "Estimate"], 2), p_focused = signif(ct["farm_focused", "Pr(>|t|)"], 2),
             any_farm = round(ct["any_farm", "Estimate"], 2), p_any = signif(ct["any_farm", "Pr(>|t|)"], 2),
             n = nobs(m))
}))
print(eff)                                                                           ## LOOK -- farm lenders better, worse, or the same?

## ---- 7.9  the chapter-or-paragraph scorecard, files, slide numbers ----------------------
r  <- who %>% filter(area == "Rural"); o <- who %>% filter(area == "Other")
rf <- lenders %>% filter(area == "Rural")
cat("\n=== CHAPTER OR PARAGRAPH? (", q_lab(QZ), ") ===\n")
cat(sprintf("1 Common?      %d of %d rural credit unions lend to farms (%.0f%%); other areas %.0f%%.\n",
            r$lend_to_farms, r$credit_unions, r$pct_lend, o$pct_lend))
cat(sprintf("2 Big in books? median farm share among rural lenders %.1f%%; %d rural CUs are farm-focused (10%%+ of loans).\n",
            median(rf$farm_share), sum(rf$farm_share >= FOCUS)))
cat(sprintf("3 Concentrated? top 10 credit unions hold %.0f%% of credit-union farm loans.\n", conc$top10_pct))
cat(sprintf("4 How much?    $%.2fbn in all; rural credit unions hold %.0f%%.\n",
            sum(who$farm_loans_m) / 1e3, r$pct_of_cu_farm_dollars))
cat("5 Trend, risk and results: see 7.5, 7.7 and 7.8 above.\n")
cat("Rule of thumb: a chapter if (1) is high, (2) shows a real farm-focused group, and 7.7/7.8 show farm lending\n",
    "changes risk or results; a paragraph if it is a handful of specialists with little effect on results.\n")

write.csv(who,       file.path(OUT7, "rq7_who.csv"),            row.names = FALSE)
write.csv(bands,     file.path(OUT7, "rq7_share_bands.csv"),    row.names = FALSE)
write.csv(kind,      file.path(OUT7, "rq7_kind.csv"),           row.names = FALSE)
write.csv(over_time, file.path(OUT7, "rq7_over_time.csv"),      row.names = FALSE)
write.csv(by_state,  file.path(OUT7, "rq7_by_state.csv"),       row.names = FALSE)
write.csv(risk,      file.path(OUT7, "rq7_risk.csv"),           row.names = FALSE)
write.csv(eff,       file.path(OUT7, "rq7_farm_focus_effect.csv"), row.names = FALSE)
write.csv(now %>% select(cu_number, area, fips, state_code, assets_tot, lns_tot, ag_total, ag_farmland, ag_bought, lends,
                         any_of("farming")),
          file.path(OUT7, "rq7_farm_lenders_latest.csv"), row.names = FALSE)          # for maps (map 17 reads the RQ6 copy)

## chart: share of credit unions lending to farms over time, rural vs other
p7 <- ggplot(over_time %>% mutate(year = as.integer(substr(quarter, 1, 4))),
             aes(year, pct_lend, colour = area)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2.5) +
  scale_colour_manual(values = c("Rural" = "#0E4C55", "Other" = "#E69F00"), name = NULL) +
  labs(title = "Share of credit unions that lend to farms",
       subtitle = "Any farm loan balance or new farm lending in the past two years",
       x = NULL, y = "% of credit unions",
       caption = sprintf("Federally insured credit unions of every size, %s-%s. 5300 account 042A9. Preliminary.", q_lab(AG_START), q_lab(QZ))) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(file.path(OUT7, "rq7_farm_lenders_trend.png"), p7, width = 9, height = 5, dpi = 300, bg = "white")
cat("Files written to", OUT7, "\n")
