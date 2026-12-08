###############################################################################
# maps_rq9.R  --  Maps 22-23 for RQ9: is it getting harder to find a credit
#                 union office in rural areas?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 22  Rural counties, 2013Q1 -> 2026Q1: did residents get CLOSER to or
#           FARTHER from a credit union office? (share living more than 10 miles
#           from an office changed by 10+ points). Counties with no office in or
#           next to them today are outlined.
#   Map 23  Rural counties that GAINED their first office or LOST their last
#           one, 2013Q1 -> 2026Q1.
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf,
#           st_sf), and rq9.R run (it writes output/rq9/rq9_county_distance.csv).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf"))

## colours set here (colour-blind safe, no white categories), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"
C_CLOSER <- "#08519C"; C_SAME <- "#D9C9A3"; C_FARTHER <- "#E6550D"; C_NODATA <- "#BFC6C9"
C_GAINED <- "#08519C"; C_LOST <- "#E6550D"; C_BOTH <- "#9ECAE1"; C_NEITHER <- "#D9C9A3"
C_ISOLATED <- "#7A0177"                                   # outline: no office in or next to the county
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP9 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Credit union offices (headquarters and branches) of federally insured credit unions, placed at their ZIP centroid; ",
  "distance is straight-line from 2020 census tract population centres. Credit unions only, not banks. ", extra, " Preliminary."),
  width = 170), collapse = "\n")

## ---- 22.0  the county results from rq9.R -------------------------------------------------
f9 <- file.path(OUT_DIR, "rq9", "rq9_county_distance.csv")
stopifnot("run rq9.R first -- it writes rq9_county_distance.csv" = file.exists(f9))
cd <- fread(f9, colClasses = c(fips = "character"))
cd[, fips := sprintf("%05d", as.integer(fips))]
for (v in c("office_then", "office_now", "office_next_door")) cd[, (v) := as.logical(get(v))]
print(cd[rural == 1L, .N, by = change])                                                  ## LOOK -- 131 closer / 1,352 same / 71 farther
cat("Rural counties with no office in or next to them:",
    cd[rural == 1L & office_now == FALSE & office_next_door == FALSE, .N], "\n")        ## LOOK -- 65

## ---- 22.1  map 22: closer, about the same, or farther -------------------------------------
LV22 <- c("Closer (10+ points fewer residents beyond 10 miles)", "About the same",
          "Farther (10+ points more residents beyond 10 miles)", "Non-rural county")
cd[, cat22 := fcase(rural != 1L, LV22[4],
                    change %like% "^Closer", LV22[1],
                    change %like% "^Farther", LV22[3],
                    default = LV22[2])]
M22 <- merge(cty_sf, cd[, .(fips, cat22, isolated = rural == 1L & office_now == FALSE & office_next_door == FALSE)],
             by = "fips", all.x = TRUE)
M22$cat22 <- factor(ifelse(is.na(M22$cat22), LV22[4], M22$cat22), levels = LV22)
ISO <- M22[M22$isolated %in% TRUE, ]

r <- cd[rural == 1L]
pct_then <- 100 * r[, sum(pop * share10_then) / sum(pop)]
pct_now  <- 100 * r[, sum(pop * share10_now)  / sum(pop)]
n_cl <- r[change %like% "^Closer", .N]; n_fa <- r[change %like% "^Farther", .N]

p22 <- ggplot() +
  geom_sf(data = M22, aes(fill = cat22), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = ISO, aes(colour = "No credit union office in or next to the county (2026)"), fill = NA, linewidth = 0.45) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_CLOSER, C_SAME, C_FARTHER, C_NONRURAL), LV22), name = NULL, drop = FALSE) +
  scale_colour_manual(values = c("No credit union office in or next to the county (2026)" = C_ISOLATED), name = NULL) +
  labs(title = sprintf("Rural residents got slightly closer to a credit union office: %.1f%% now live 10+ miles away (%.1f%% in 2013)",
                       pct_now, pct_then),
       subtitle = sprintf("Rural counties, 2013Q1 to 2026Q1: %d got closer, %d got farther. Outlined: rural counties with no credit union office in or next to them (%d on the map).",
                          n_cl, n_fa, nrow(ISO)),
       caption = CAP9("Closer / farther = share of the county's residents more than 10 miles from an office changed by 10 points or more.")) +
  TH + guides(fill = guide_legend(order = 1, ncol = 2, override.aes = list(colour = "grey70")),
              colour = guide_legend(order = 2, override.aes = list(fill = NA, linewidth = 0.8))) +
  theme(plot.title = element_text(face = "bold", size = 13.5))
sv(p22, "map22_rural_access_change")

## ---- 23.1  map 23: counties that gained their first office or lost their last ------------
LV23 <- c("Gained its first office", "Lost its last office", "Office in both years",
          "No office in either year", "Non-rural county")
cd[, cat23 := fcase(rural != 1L, LV23[5],
                    !office_then & office_now, LV23[1],
                    office_then & !office_now, LV23[2],
                    office_then & office_now, LV23[3],
                    default = LV23[4])]
print(cd[rural == 1L, .N, by = cat23][order(cat23)])                                     ## LOOK -- 76 gained / 43 lost
M23 <- merge(cty_sf, cd[, .(fips, cat23)], by = "fips", all.x = TRUE)
M23$cat23 <- factor(ifelse(is.na(M23$cat23), LV23[5], M23$cat23), levels = LV23)
n_g <- r[office_then == FALSE & office_now == TRUE, .N]; n_l <- r[office_then == TRUE & office_now == FALSE, .N]

p23 <- ggplot() +
  geom_sf(data = M23, aes(fill = cat23), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_GAINED, C_LOST, C_BOTH, C_NEITHER, C_NONRURAL), LV23), name = NULL, drop = FALSE) +
  labs(title = sprintf("%d rural counties gained their first credit union office; %d lost their last", n_g, n_l),
       subtitle = sprintf("Rural counties with at least one credit union office: %d in 2013Q1, %d in 2026Q1 (offices = headquarters and branches).",
                          r[office_then == TRUE, .N], r[office_now == TRUE, .N]),
       caption = CAP9()) +
  TH + guides(fill = guide_legend(nrow = 2, override.aes = list(colour = "grey70")))
sv(p23, "map23_rural_counties_gained_lost_office")

cat("Maps 22 and 23 written to", MAP_DIR, "\n")
