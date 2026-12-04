###############################################################################
# maps_rq7_farm.R  --  Maps for the NEW RQ7: who lends to farms and ranches
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 17  (already built by maps_rq6.R) every credit union that lends to farms,
#           sized by farm loans -- it now belongs with RQ7; no need to redraw it.
#   Map 20  Farming-dependent rural counties: is there a local credit union, and
#           does it lend to farms? Shows the "nearly half don't" finding on the map.
#   Map 21  Rural counties shaded by the share of their state's rural credit
#           unions that lend to farms; dots = farm-focused credit unions (farm
#           loans 10%+ of the loan book), sized by farm loans.
#
# REQUIRES  maps.R run through MAP 9 in this session (cty_sf, st_sf, cent_dt, K
#           with rural24 and farming), and rq7_farm.R run (it writes
#           rq7_farm_lenders_latest.csv).
#
# NOTE  Everything is by HEADQUARTERS county. The call report does not say where
#       the farms are, so captions say "credit unions based in", never
#       "farm loans made in".
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through MAP 9 first" = exists("cty_sf") && exists("st_sf") && exists("cent_dt") &&
            exists("K") && all(c("rural24", "farming") %in% names(K)))

## colours, set here so the script does not depend on the maps.R version (colour-blind safe, no white)
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"
C_TEAL <- "#0E4C55"; C_ORANGE <- "#E6550D"; C_GREY <- "#9AA5AA"; C_SAND <- "#D9C9A3"
BLUES5 <- c("#C6DBEF", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP_F <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Farming-dependent = USDA-ERS county typology. Credit unions of every size, by headquarters county. ",
  "Lends to farms = any farm loan balance or new farm lending in the past two years (5300 account 042A9). ", extra, " Preliminary."),
  width = 170), collapse = "\n")

## ---- 20.0  the credit unions (from rq7_farm.R) -------------------------------------------
f7 <- file.path(OUT_DIR, "rq7_farm", "rq7_farm_lenders_latest.csv")
stopifnot("run rq7_farm.R first -- it writes rq7_farm_lenders_latest.csv" = file.exists(f7))
cu <- fread(f7, colClasses = c(fips = "character"))
cu[, fips := sprintf("%05d", as.integer(fips))]
cu[, lends := as.logical(lends)]
cu[, farm_share := fifelse(lns_tot > 0, 100 * ag_total / lns_tot, NA_real_)]
cat("Credit unions:", nrow(cu), "| lend to farms:", sum(cu$lends), "| rural lenders:", cu[area == "Rural", sum(lends)], "\n")   ## LOOK

## ---- 20.1  map 20: farming-dependent rural counties and their local credit unions ---------
by_cty <- cu[, .(cus = .N, lenders = sum(lends)), by = fips]
K20 <- merge(as.data.table(K)[, .(fips, rural24, farming = farming %in% TRUE)], by_cty, by = "fips", all.x = TRUE)
K20[is.na(cus), `:=`(cus = 0L, lenders = 0L)]
LV20 <- c("Farming county: a local credit union lends to farms",
          "Farming county: local credit union(s), none lend to farms",
          "Farming county: no credit union based there",
          "Other rural county", "Non-rural county")
K20[, cat20 := fcase(rural24 != 1L, LV20[5],
                     !farming, LV20[4],
                     cus == 0L, LV20[3],
                     lenders == 0L, LV20[2],
                     default = LV20[1])]
K20[, cat20 := factor(cat20, levels = LV20)]
print(K20[, .N, by = cat20][order(cat20)])                                              ## LOOK
n_fc_cu  <- K20[farming & rural24 == 1L & cus > 0, .N]
n_fc_len <- K20[farming & rural24 == 1L & lenders > 0, .N]
n_fc     <- K20[farming & rural24 == 1L, .N]
cus_fc   <- K20[farming & rural24 == 1L, sum(cus)]; len_fc <- K20[farming & rural24 == 1L, sum(lenders)]
M20 <- merge(cty_sf, K20, by = "fips", all.x = TRUE)
M20$cat20[is.na(M20$cat20)] <- LV20[5]

p20 <- ggplot() +
  geom_sf(data = M20, aes(fill = cat20), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_TEAL, C_ORANGE, C_GREY, C_SAND, C_NONRURAL), LV20), name = NULL, drop = FALSE) +
  labs(title = sprintf("In farm country, %d of %d local credit unions lend to farms", len_fc, cus_fc),
       subtitle = sprintf(paste0("%d farming-dependent rural counties: %d have a credit union based there, and in %d of them at least one lends to farms.\n",
                                 "Orange: a credit union is there, but none of them lends to farms."),
                          n_fc, n_fc_cu, n_fc_len),
       caption = CAP_F()) +
  TH + guides(fill = guide_legend(ncol = 2, override.aes = list(colour = "grey70")))
sv(p20, "map20_farm_country_credit_unions")

## ---- 21.1  map 21: share of each state's rural CUs lending to farms + farm-focused CUs ---
st_rate <- cu[area == "Rural", .(rural_cus = .N, lenders = sum(lends)), by = .(st = substr(fips, 1, 2))]
st_rate[, pct := 100 * lenders / rural_cus]
print(st_rate[order(-pct)][1:12])                                                       ## LOOK -- top states
K21 <- as.data.table(K)[, .(fips, rural24, st = substr(fips, 1, 2))]
K21 <- merge(K21, st_rate[, .(st, pct)], by = "st", all.x = TRUE)
LV21 <- c("0%", "1-10%", "10-25%", "25-40%", "40% or more")
K21[, band := fcase(rural24 != 1L, "Non-rural county",
                    is.na(pct), "No rural credit unions in state",
                    pct == 0, LV21[1], pct < 10, LV21[2], pct < 25, LV21[3], pct < 40, LV21[4], default = LV21[5])]
K21[, band := factor(band, levels = c(LV21, "No rural credit unions in state", "Non-rural county"))]
M21 <- merge(cty_sf, K21, by = "fips", all.x = TRUE)

foc <- merge(cu[area == "Rural" & lends & farm_share >= 10, .(cu_number, fips, farm_m = ag_total / 1e6, farm_share)],
             as.data.table(cent_dt), by = "fips")
cat("Farm-focused rural credit unions on the map:", nrow(foc), "\n")                   ## LOOK

p21 <- ggplot() +
  geom_sf(data = M21, aes(fill = band), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  geom_point(data = foc[order(-farm_m)], aes(X, Y, size = farm_m), shape = 21, fill = C_ORANGE,
             colour = "white", stroke = 0.4, alpha = 0.9) +
  scale_fill_manual(values = c(setNames(BLUES5, LV21), "No rural credit unions in state" = C_GREY,
                               "Non-rural county" = C_NONRURAL), name = "Rural credit unions in the state that lend to farms",
                    drop = FALSE) +
  scale_size_area(max_size = 9, breaks = c(1, 10, 50, 100), labels = c("$1m", "$10m", "$50m", "$100m"),
                  name = "Farm-focused credit union (10%+ of loans), farm loans") +
  labs(title = sprintf("%.0f%% of rural credit unions lend to farms; %d are farm-focused",
                       100 * cu[area == "Rural", mean(lends)], nrow(foc)),
       subtitle = "Rural counties shaded by the share of their state's rural credit unions that lend to farms. Dots: credit unions with farm loans of 10% or more of their loan book.",
       caption = CAP_F("Shading is a state-level rate applied to the state's rural counties.")) +
  TH + guides(fill = guide_legend(order = 1, nrow = 2, title.position = "top", override.aes = list(colour = "grey70")),
              size = guide_legend(order = 2, nrow = 1, title.position = "top"))
sv(p21, "map21_farm_lending_by_state")

cat("Maps 20 and 21 written to", MAP_DIR, "(map 17 from maps_rq6.R also belongs to RQ7)\n")
