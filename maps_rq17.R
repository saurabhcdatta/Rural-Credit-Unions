###############################################################################
# maps_rq17.R  --  Maps 30-31 for RQ17: where federally supported credit unions are,
#                  and where the award money went
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 30  Rural counties by whether a supported credit union (CDFI Fund or ECIP award, or
#           CDFI-certified) has an office there: the only one, alongside others, or not at all.
#           The 284 high-need and far-and-dense counties are outlined in rust.
#   Map 31  Federal award dollars to credit unions, by headquarters county (bubbles),
#           rural counties shaded, so the small rural share is visible.
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf, st_sf, county),
#           and rq17_V3.R run through block 17.9 (it writes output/rq17/rq17_map_counties.csv).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf") && exists("county"))

## colours (colour-blind safe, no white categories), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"; C_NONE <- "#D9C9A3"
C_ONLY <- "#08519C"; C_WITH <- "#6BAED6"; C_OTHER <- "#C6CDD1"; C_FOCUS <- "#C8553D"
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP17 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Supported = credit union with a CDFI Fund award (1996-2025; excl. NMTC, BEA, Bond Guarantee) or ECIP investment (2022), or CDFI-certified; ",
  "matched by name and state. Offices = headquarters and branches, 2026Q1. ", extra, " Preliminary."), width = 170), collapse = "\n")

## ---- 30.0  the county file from rq17_V3.R block 17.9 ------------------------------------------
f17 <- file.path(OUT_DIR, "rq17", "rq17_map_counties.csv")
stopifnot("run block 17.9 of rq17_V3.R first -- it writes rq17_map_counties.csv" = file.exists(f17))
m17 <- fread(f17, colClasses = c(fips = "character"))
m17[, fips := sprintf("%05d", as.integer(fips))]                       # Excel/fread may drop the leading zero
m17[is.na(focus_area), focus_area := ""]
## Alaska: offices may be filed under the old Valdez-Cordova code (02261), now split into
## Chugach (02063) and Copper River (02066). Credit both parts so they don't show as empty.
if (exists("sites") && exists("sup_cu") && exists("QL")) {
  ak <- unique(sites[qidx == QL & fips == "02261", cu_number])
  if (length(ak)) m17[fips %in% c("02063", "02066"), `:=`(cu_any = cu_any + length(ak), cu_supported = cu_supported + sum(ak %in% sup_cu))]
}
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78"), fips]
R17 <- m17[fips %in% rural_f]
cat("Rural counties in the map file:", nrow(R17), "(expect 1,556)\n")                          ## LOOK
FOCUS <- c("Appalachia", "Other high-need", "Lower Mississippi", "Far and dense", "Georgia", "East Texas")
R17[, focus := as.integer(focus_area %in% FOCUS)]
cat("High-need and far-and-dense counties:", R17[focus == 1L, .N], "(expect 284)\n")           ## LOOK

## ---- 30.1  map 30: where supported credit unions have offices ---------------------------------
LV30 <- c("Supported credit union is the only one", "Supported credit union alongside others",
          "Other credit unions only", "No credit union office", "Non-rural county")
R17[, cat30 := fcase(cu_any == 0L, LV30[4],
                     cu_supported == 0L, LV30[3],
                     cu_any == 1L, LV30[1],
                     default = LV30[2])]
print(R17[, .N, by = cat30][order(factor(cat30, levels = LV30))])                                ## LOOK -- 97 'only one'
print(R17[focus == 1L, .(counties = .N, with_supported_office = sum(cu_supported > 0), with_any_office = sum(cu_any > 0))])   ## LOOK -- 284, 0, 1
M30 <- merge(cty_sf, R17[, .(fips, cat30)], by = "fips", all.x = TRUE)
M30$cat30 <- factor(ifelse(is.na(M30$cat30), LV30[5], M30$cat30), levels = LV30)
F30 <- cty_sf[cty_sf$fips %in% R17[focus == 1L, fips], ]
F30$lab <- "High-need or far-and-dense county"
n_only <- R17[cat30 == LV30[1], .N]; n_any <- R17[cu_supported > 0, .N]
p30 <- ggplot() +
  geom_sf(data = M30, aes(fill = cat30), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = F30, aes(colour = lab), fill = NA, linewidth = 0.35) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_ONLY, C_WITH, C_OTHER, C_NONE, C_NONRURAL), LV30), name = NULL, drop = FALSE) +
  scale_colour_manual(values = c("High-need or far-and-dense county" = C_FOCUS), name = NULL) +
  labs(title = sprintf("Supported credit unions have offices in %d rural counties and are the only credit union in %d",
                       n_any, n_only),
       subtitle = sprintf("None of the %d high-need or far-and-dense counties (outlined) has an office of a supported credit union.",
                          R17[focus == 1L, .N]),
       caption = CAP17("High-need = rural, no credit union office, worst third on 2 of 3 of broadband, households without a car and poverty (ACS 2023); far and dense = map 13.")) +
  TH + guides(fill = guide_legend(nrow = 2, override.aes = list(colour = "grey70")),
              colour = guide_legend(override.aes = list(fill = NA, linewidth = 0.8)))
sv(p30, "map30_supported_cu_offices")

## ---- 31.1  map 31: where the award money went ---------------------------------------------------
## Bubbles at each headquarters county, sized by award dollars (credit unions operating at 2026Q1);
## rust = rural county, navy = non-rural. Rural counties shaded tan underneath.
D31 <- m17[award_dollars_m > 0, .(fips, award_dollars_m, cus_awarded, rural = as.integer(fips %in% rural_f))]
tot <- D31[, sum(award_dollars_m)]; rsh <- 100 * D31[rural == 1L, sum(award_dollars_m)] / tot
print(D31[, .(counties = .N, credit_unions = sum(cus_awarded), dollars_m = round(sum(award_dollars_m), 1)), by = rural])   ## LOOK
cat(sprintf("Total $%.2fbn; rural share %.1f%%\n", tot / 1000, rsh))                                ## LOOK -- about 5%
B31 <- cty_sf; B31$rur <- factor(ifelse(B31$fips %in% rural_f, "Rural county", "Non-rural county"), levels = c("Rural county", "Non-rural county"))
P31 <- suppressWarnings(st_point_on_surface(cty_sf[cty_sf$fips %in% D31$fips, "fips"]))
P31 <- merge(P31, D31, by = "fips")
P31$where <- factor(ifelse(P31$rural == 1L, "Headquartered in a rural county", "Headquartered elsewhere"),
                    levels = c("Headquartered in a rural county", "Headquartered elsewhere"))
P31 <- P31[order(-P31$award_dollars_m), ]                                  # big bubbles drawn first, small on top
p31 <- ggplot() +
  geom_sf(data = B31, aes(fill = rur), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  geom_sf(data = P31, aes(size = award_dollars_m, colour = where), alpha = 0.75) +
  scale_fill_manual(values = c("Rural county" = C_NONE, "Non-rural county" = C_NONRURAL), name = NULL) +
  scale_colour_manual(values = c("Headquartered in a rural county" = C_FOCUS, "Headquartered elsewhere" = "#12202E"), name = NULL) +
  scale_size_area(max_size = 14, breaks = c(1, 10, 50, 150), labels = function(x) paste0("$", x, "m"), name = "Award dollars") +
  labs(title = sprintf("$%.1fbn in federal awards went to credit unions operating today; %.0f%% to those based in rural counties",
                       tot / 1000, rsh),
       subtitle = "Award dollars by credit union headquarters county: CDFI Fund awards 1996-2025 and ECIP 2022. Rural counties shaded tan.",
       caption = CAP17("Dollars at the headquarters county; branches elsewhere are not apportioned.")) +
  TH + guides(fill = guide_legend(order = 1, override.aes = list(colour = "grey70")),
              colour = guide_legend(order = 2, override.aes = list(size = 4)), size = guide_legend(order = 3))
sv(p31, "map31_federal_award_dollars")

cat("Maps 30 and 31 written to", MAP_DIR, "\n")
