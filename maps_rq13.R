###############################################################################
# maps_rq13.R  --  Maps 24-25 for RQ13: does a second credit union in a
#                  one-credit-union rural county add coverage?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 24  Rural counties that had a single credit union (2012Q2 on) where a
#           SECOND one arrived: two years later, did coverage go up, or was the
#           original replaced?
#   Map 25  Rural counties where the ONLY credit union left first: did another
#           credit union come in afterwards (the county "filled back in")?
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf,
#           st_sf, county), and rq13.R run (it writes output/rq13/*.csv).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf") && exists("county"))

## colours set here (colour-blind safe, no white categories), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"
C_UP <- "#08519C"; C_REPL <- "#E6550D"; C_BACK <- "#7A0177"; C_SOLE <- "#D9C9A3"; C_OTHER <- "#BFC6C9"
C_FILLED <- "#3182BD"; C_EMPTY <- "#E6550D"
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP13 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes); states and DC. ",
  "A county's credit unions = federally insured credit unions with an office (headquarters or branch) there, 2012Q2 to 2026Q1. ",
  "Credit unions only, not banks. ", extra, " Preliminary."), width = 170), collapse = "\n")

## ---- 24.0  the county results from rq13.R ------------------------------------------------
D13 <- file.path(OUT_DIR, "rq13")
need <- file.path(D13, c("rq13_spells.csv", "rq13_arrivals_by_county.csv"))
stopifnot("run rq13.R first -- it writes the rq13 CSV files" = all(file.exists(need)))
if (!file.exists(file.path(D13, "rq13_backfill.csv")) && exists("backfill")) fwrite(backfill, file.path(D13, "rq13_backfill.csv"))
stopifnot("run rq13.R (v3) first -- it writes rq13_backfill.csv" = file.exists(file.path(D13, "rq13_backfill.csv")))
rd <- function(f) { x <- fread(file.path(D13, f), colClasses = c(fips = "character")); x[, fips := sprintf("%05d", as.integer(fips))]; x }
sp <- rd("rq13_spells.csv"); ch <- rd("rq13_arrivals_by_county.csv"); bf <- rd("rq13_backfill.csv")
bf[, refilled := as.logical(refilled)]
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78"), fips]
cat("Single-credit-union rural counties:", nrow(sp), "| arrivals followed 2 years:", nrow(ch),
    "| original left first:", nrow(bf), "| filled back in:", sum(bf$refilled), "\n")      ## LOOK -- 613 / 92 / 158 / 114

## ---- 24.1  map 24: when a second credit union arrived -------------------------------------
LV24 <- c("Second credit union arrived: coverage went up", "Second credit union arrived: the original was replaced",
          "Second credit union arrived: back to one or none", "Single credit union, no second arrival to judge",
          "Other rural county", "Non-rural county")
K24 <- data.table(fips = rural_f)
K24 <- merge(K24, ch[, .(fips, outcome)], by = "fips", all.x = TRUE)
K24[, cat24 := fcase(outcome %like% "^Coverage up", LV24[1],
                     outcome %like% "^Replaced",    LV24[2],
                     !is.na(outcome),               LV24[3],
                     fips %in% sp$fips,             LV24[4],
                     default = LV24[5])]
print(K24[, .N, by = cat24][order(cat24)])                                                ## LOOK -- 73 / 13 / 6 / ...
M24 <- merge(cty_sf, K24[, .(fips, cat24)], by = "fips", all.x = TRUE)
M24$cat24 <- factor(ifelse(is.na(M24$cat24), LV24[6], M24$cat24), levels = LV24)
n_up <- K24[cat24 == LV24[1], .N]; n_arr <- K24[cat24 %in% LV24[1:3], .N]

p24 <- ggplot() +
  geom_sf(data = M24, aes(fill = cat24), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_UP, C_REPL, C_BACK, C_SOLE, C_OTHER, C_NONRURAL), LV24), name = NULL, drop = FALSE) +
  labs(title = sprintf("When a second credit union came to a one-credit-union rural county, coverage went up in %d of %d", n_up, n_arr),
       subtitle = sprintf("%d rural counties had a single credit union at some point since 2012. Outcome two years after a second one arrived.", nrow(sp)),
       caption = CAP13("Replaced = the newcomer stayed and the original credit union is gone, usually by merger.")) +
  TH + guides(fill = guide_legend(ncol = 2, override.aes = list(colour = "grey70"))) +
  theme(plot.title = element_text(face = "bold", size = 13.5))
sv(p24, "map24_second_credit_union_outcome")

## ---- 25.1  map 25: when the only credit union left first ----------------------------------
LV25 <- c("Only credit union left; another came in later", "Only credit union left; none since",
          "Single credit union, still there", "Other rural county", "Non-rural county")
K25 <- data.table(fips = rural_f)
K25 <- merge(K25, bf[, .(fips, refilled)], by = "fips", all.x = TRUE)
K25[, cat25 := fcase(refilled %in% TRUE,  LV25[1],
                     refilled %in% FALSE, LV25[2],
                     fips %in% sp$fips,   LV25[3],
                     default = LV25[4])]
print(K25[, .N, by = cat25][order(cat25)])                                                ## LOOK -- 114 / 44 / ...
M25 <- merge(cty_sf, K25[, .(fips, cat25)], by = "fips", all.x = TRUE)
M25$cat25 <- factor(ifelse(is.na(M25$cat25), LV25[5], M25$cat25), levels = LV25)
n_f <- K25[cat25 == LV25[1], .N]; n_l <- K25[cat25 %in% LV25[1:2], .N]

p25 <- ggplot() +
  geom_sf(data = M25, aes(fill = cat25), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_FILLED, C_EMPTY, C_SOLE, C_OTHER, C_NONRURAL), LV25), name = NULL, drop = FALSE) +
  labs(title = sprintf("Rural markets fill back in: where the only credit union left, another came in to %d of %d counties", n_f, n_l),
       subtitle = "Rural counties with a single credit union at some point since 2012, where that credit union left the county before any other arrived.",
       caption = CAP13("Another came in = any other credit union had an office in the county in a later quarter, through 2026Q1.")) +
  TH + guides(fill = guide_legend(ncol = 2, override.aes = list(colour = "grey70"))) +
  theme(plot.title = element_text(face = "bold", size = 13.5))
sv(p25, "map25_rural_counties_filled_back_in")

cat("Maps 24 and 25 written to", MAP_DIR, "\n")
