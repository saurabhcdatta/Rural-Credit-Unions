###############################################################################
# maps_rq14.R  --  Maps 26-27 for RQ14: what makes a new credit union survive?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 26  Credit union penetration in rural counties, latest quarter: credit union
#           members as a share of county residents (our own measure; members of each
#           credit union shared across its offices). Shows where the untapped rural
#           markets are.
#   Map 27  Rural counties a credit union entered (2013 on, followed five years):
#           did the newcomer's office survive?
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf, st_sf,
#           county), rq14.R and rq14_growth.R run (they write output/rq14/*.csv).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf") && exists("county"))

## colours (colour-blind safe, no white categories), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"
C_NOOFF <- "#E6550D"; BLUES4 <- c("#C6DBEF", "#6BAED6", "#3182BD", "#08519C")
C_ALL <- "#08519C"; C_SOME <- "#E6550D"; C_NOENT <- "#D9C9A3"
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP14 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Federally insured credit unions; offices = headquarters and branches. Credit unions only, not banks. ", extra, " Preliminary."),
  width = 170), collapse = "\n")
D14 <- file.path(OUT_DIR, "rq14")
rd <- function(f) { x <- fread(file.path(D14, f), colClasses = c(fips = "character")); x[, fips := sprintf("%05d", as.integer(fips))]; x }

## ---- 26.1  map 26: penetration in rural counties -------------------------------------------
stopifnot("run rq14_growth.R first" = file.exists(file.path(D14, "rq14_county_penetration_latest.csv")))
pen <- rd("rq14_county_penetration_latest.csv")
LV26 <- c("No credit union office", "Under 5% of residents", "5-15%", "15-35%", "35% or more", "Non-rural county")
pen[, cat26 := fcase(rural != 1L, LV26[6],
                     is.na(pen), LV26[6],
                     pen == 0, LV26[1], pen < 5, LV26[2], pen < 15, LV26[3], pen < 35, LV26[4], default = LV26[5])]
print(pen[rural == 1L, .N, by = cat26][order(factor(cat26, levels = LV26))])               ## LOOK
M26 <- merge(cty_sf, pen[, .(fips, cat26)], by = "fips", all.x = TRUE)
M26$cat26 <- factor(ifelse(is.na(M26$cat26), LV26[6], M26$cat26), levels = LV26)
r <- pen[rural == 1L]
p26 <- ggplot() +
  geom_sf(data = M26, aes(fill = cat26), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_NOOFF, BLUES4, C_NONRURAL), LV26), name = "Credit union members as a share of residents",
                    drop = FALSE) +
  labs(title = sprintf("Rural counties are lightly served: in the typical one, %.0f%% of residents belong to a local credit union",
                       median(r$pen, na.rm = TRUE)),
       subtitle = sprintf("Elsewhere the typical county reaches %.0f%%. Bringing every rural county up to a well-served level would add about %.1f million members.",
                          median(pen[rural == 0L, pen], na.rm = TRUE), sum(r$untapped, na.rm = TRUE) / 1e6),
       caption = CAP14("Penetration = members of credit unions with an office in the county (each credit union's members shared across its offices) / county population. Well-served = 75th percentile of rural counties.")) +
  TH + guides(fill = guide_legend(nrow = 2, title.position = "top", override.aes = list(colour = "grey70"))) +
  theme(plot.title = element_text(face = "bold", size = 13))
sv(p26, "map26_rural_penetration")

## ---- 27.1  map 27: did newcomers to rural counties survive? ----------------------------------
ent <- rd("rq14_A_entries.csv")[!is.na(alive_5y)]
by_c <- ent[, .(entries = .N, survived = sum(alive_5y)), by = fips]
LV27 <- c("Every newcomer still there after five years", "At least one newcomer gone", "No newcomer to follow",
          "Non-rural county")
K27 <- data.table(fips = county[rural24 == 1L, fips])
K27 <- merge(K27, by_c, by = "fips", all.x = TRUE)
K27[, cat27 := fcase(is.na(entries), LV27[3], survived == entries, LV27[1], default = LV27[2])]
print(K27[, .N, by = cat27])                                                                ## LOOK
M27 <- merge(cty_sf, K27[, .(fips, cat27)], by = "fips", all.x = TRUE)
M27$cat27 <- factor(ifelse(is.na(M27$cat27), LV27[4], M27$cat27), levels = LV27)
p27 <- ggplot() +
  geom_sf(data = M27, aes(fill = cat27), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_ALL, C_SOME, C_NOENT, C_NONRURAL), LV27), name = NULL, drop = FALSE) +
  labs(title = sprintf("Credit unions that open in a rural county usually stay: %.0f%% of offices were still there five years later",
                       100 * mean(ent$alive_5y)),
       subtitle = sprintf("%d entries into %d rural counties, 2013 onward, by credit unions already in business (branches and mergers).",
                          nrow(ent), uniqueN(ent$fips)),
       caption = CAP14("Newcomer = a credit union opening its first office in the county. Survived = still has an office there five years later.")) +
  TH + guides(fill = guide_legend(nrow = 2, override.aes = list(colour = "grey70"))) +
  theme(plot.title = element_text(face = "bold", size = 13))
sv(p27, "map27_rural_newcomer_survival")

cat("Maps 26 and 27 written to", MAP_DIR, "\n")
