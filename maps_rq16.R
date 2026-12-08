###############################################################################
# maps_rq16.R  --  Maps 28-29 for RQ16: where rural credit unions were lost, and why
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 28  Rural counties by the number of rural credit unions headquartered there
#           that stopped operating, 2000-2026 (charter conversions removed).
#   Map 29  The main reason NCUA recorded for each county's losses (grouped).
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf, st_sf,
#           county), and rq16.R run (it writes output/rq16/rq16_exits.csv).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf") && exists("county"))

## colours (colour-blind safe, no white categories), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"; C_NONE <- "#D9C9A3"
BLUES4 <- c("#C6DBEF", "#6BAED6", "#3182BD", "#08519C")
C_SERV <- "#08519C"; C_FIN <- "#E6550D"; C_FIELD <- "#7A0177"; C_CONV <- "#6BAED6"; C_MIX <- "#9AA5AA"
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP16 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Federally insured credit unions of every size, headquarters county at the last call report, 2000Q1-2026Q1; charter conversions removed. ",
  extra, " Preliminary."), width = 170), collapse = "\n")

## ---- 28.0  the exits from rq16.R ------------------------------------------------------------
f16 <- file.path(OUT_DIR, "rq16", "rq16_exits.csv")
stopifnot("run rq16.R first -- it writes rq16_exits.csv" = file.exists(f16))
ex <- fread(f16, colClasses = c(fips = "character"))
ex[, fips := sprintf("%05d", as.integer(fips))]
cat("Rural exits:", nrow(ex), "| counties:", uniqueN(ex$fips), "\n")                            ## LOOK -- 534
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78"), fips]

## ---- 28.1  map 28: number lost per rural county --------------------------------------------
LV28 <- c("None lost", "1", "2", "3-4", "5 or more", "Non-rural county")
K28 <- merge(data.table(fips = rural_f), ex[, .(n = .N), by = fips], by = "fips", all.x = TRUE)
K28[is.na(n), n := 0L]
K28[, cat28 := fcase(n == 0L, LV28[1], n == 1L, LV28[2], n == 2L, LV28[3], n <= 4L, LV28[4], default = LV28[5])]
print(K28[, .N, by = cat28][order(factor(cat28, levels = LV28))])                                ## LOOK
M28 <- merge(cty_sf, K28[, .(fips, cat28)], by = "fips", all.x = TRUE)
M28$cat28 <- factor(ifelse(is.na(M28$cat28), LV28[6], M28$cat28), levels = LV28)
p28 <- ggplot() +
  geom_sf(data = M28, aes(fill = cat28), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_NONE, BLUES4, C_NONRURAL), LV28), name = "Rural credit unions that stopped operating",
                    drop = FALSE) +
  labs(title = sprintf("%d rural credit unions stopped operating since 2000; %.0f%% merged into another credit union",
                       nrow(ex), 100 * mean(ex$merged %in% c(TRUE, "TRUE", 1))),
       subtitle = sprintf("Rural counties by the number of credit unions headquartered there that stopped operating (%d counties lost at least one).",
                          K28[n > 0, .N]),
       caption = CAP16()) +
  TH + guides(fill = guide_legend(nrow = 1, title.position = "top", override.aes = list(colour = "grey70")))
sv(p28, "map28_rural_exits")

## ---- 29.1  map 29: main stated reason per county -------------------------------------------
grp <- function(x) fcase(x == "Expanded services", "To expand services",
                         x %in% c("Poor financial condition", "Poor management"), "Financial condition or management",
                         x %in% c("Loss / declining field of membership", "Lack of sponsor support", "Lack of growth",
                                  "Inability to obtain officials"), "Shrinking field, sponsor, growth or officials",
                         default = "Merger or conversion with another institution")
ex[, rgrp := grp(reason_lab)]
print(ex[, .N, by = rgrp][order(-N)])                                                          ## LOOK
LV29 <- c("To expand services", "Financial condition or management", "Shrinking field, sponsor, growth or officials",
          "Merger or conversion with another institution", "Mixed reasons", "None lost", "Non-rural county")
top <- ex[, .N, by = .(fips, rgrp)][order(fips, -N)]
top <- top[, .(rgrp = if (.N > 1 && N[1] == N[2]) "Mixed reasons" else rgrp[1]), by = fips]
K29 <- merge(data.table(fips = rural_f), top, by = "fips", all.x = TRUE)
K29[is.na(rgrp), rgrp := "None lost"]
print(K29[, .N, by = rgrp][order(factor(rgrp, levels = LV29))])                                 ## LOOK
M29 <- merge(cty_sf, K29, by = "fips", all.x = TRUE)
M29$rgrp <- factor(ifelse(is.na(M29$rgrp), LV29[7], M29$rgrp), levels = LV29)
p29 <- ggplot() +
  geom_sf(data = M29, aes(fill = rgrp), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(C_SERV, C_FIN, C_FIELD, C_CONV, C_MIX, C_NONE, C_NONRURAL), LV29), name = NULL, drop = FALSE) +
  labs(title = sprintf("The most common reason recorded was to expand members' services (%.0f%% of rural exits)",
                       100 * mean(ex$rgrp == "To expand services")),
       subtitle = "Rural counties shaded by the main reason NCUA recorded for the credit unions they lost, 2000-2026 (ties shown as mixed).",
       caption = CAP16("Reasons from NCUA reason codes on the last report, grouped.")) +
  TH + guides(fill = guide_legend(ncol = 2, override.aes = list(colour = "grey70")))
sv(p29, "map29_rural_exit_reasons")

cat("Maps 28 and 29 written to", MAP_DIR, "\n")
