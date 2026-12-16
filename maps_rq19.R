###############################################################################
# maps_rq19.R  --  Maps 32-33 for RQ19: where the next first credit union office is likely,
#                  and how past first offices got there
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 32  Every rural county with no credit union office at end-2024, shaded by its predicted
#           yearly chance of gaining a first office (RQ19 county model). Counties that have an
#           office are grey; the 284 high-need and far-and-dense counties are outlined in rust.
#   Map 33  Every first office opened by an existing credit union in a previously unserved rural
#           county, 2013-2025, with a line from the entrant's nearest existing office: expansion
#           moves outward in short steps.
#
# REQUIRES  maps.R run through its base-geometry block in this session (cty_sf, st_sf, county),
#           and rq19.R run through block 19.11 (it writes the two map files to output/rq19/).
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf) })
stopifnot("run maps.R through its base-geometry block first" = exists("cty_sf") && exists("st_sf") && exists("county"))

## colours (colour-blind safe; sequential blues for the chance), theme and save helper if missing
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"; C_SERVED <- "#C6CDD1"; C_FOCUS <- "#C8553D"
C_NONE <- "#D9C9A3"; C_NAVY <- "#12202E"
SEQ5 <- c("#F1EEF6", "#BDC9E1", "#74A9CF", "#2B8CBE", "#045A8D")
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15), plot.subtitle = element_text(size = 10.5, colour = "#5B6B72"),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0), legend.position = "bottom",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")
CAP19 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, USDA-ERS 2024 Urban Influence Codes). ",
  "Offices = credit union headquarters and branches at year end (NCUA branch files). ", extra, " Preliminary."), width = 170), collapse = "\n")
FOCUS <- c("Appalachia", "Other high-need", "Lower Mississippi", "Far and dense", "Georgia", "East Texas")
rural_f <- county[rural24 == 1L & !substr(fips, 1, 2) %in% c("60", "66", "69", "72", "78"), fips]

## ---- 32.0  the county file from rq19.R block 19.11 ---------------------------------------------
f32 <- file.path(OUT_DIR, "rq19", "rq19_county_chance_2025.csv")
stopifnot("run rq19.R through block 19.11 first -- it writes rq19_county_chance_2025.csv" = file.exists(f32))
ch <- fread(f32, colClasses = c(fips = "character"))
ch[, fips := sprintf("%05d", as.integer(fips))]
cat("Unserved rural counties at end-2024:", nrow(ch), "| with a predicted chance:", ch[!is.na(chance_pct), .N], "\n")   ## LOOK
fc <- fread(file.path(OUT_DIR, "rq11_12_support", "focus_counties.csv"), colClasses = c(county_fips = "character"))
foc <- sprintf("%05d", as.integer(fc[focus_area %in% FOCUS, county_fips]))
cat("High-need and far-and-dense counties:", length(foc), "(expect 284)\n")                                              ## LOOK

## ---- 32.1  map 32: predicted yearly chance of a first office ------------------------------------
LV32 <- c("Under 0.25%", "0.25-0.5%", "0.5-1%", "1-2%", "2% or more", "No estimate", "Has a credit union office", "Non-rural county")
ch[, cat32 := fcase(is.na(chance_pct), LV32[6], chance_pct < 0.25, LV32[1], chance_pct < 0.5, LV32[2],
                    chance_pct < 1, LV32[3], chance_pct < 2, LV32[4], default = LV32[5])]
print(ch[, .(counties = .N, people_m = round(sum(pop, na.rm = TRUE) / 1e6, 2), focus = sum(fips %in% foc)), by = cat32][order(factor(cat32, levels = LV32))])  ## LOOK
print(ch[, .(counties = .N, median_chance = round(median(chance_pct, na.rm = TRUE), 2)), by = .(focus = fips %in% foc)])                                    ## LOOK -- focus vs other
K32 <- data.table(fips = rural_f)
K32 <- merge(K32, ch[, .(fips, cat32)], by = "fips", all.x = TRUE)
K32[is.na(cat32), cat32 := LV32[7]]                                     # rural and not in the unserved file = has an office
M32 <- merge(cty_sf, K32, by = "fips", all.x = TRUE)
M32$cat32 <- factor(ifelse(is.na(M32$cat32), LV32[8], M32$cat32), levels = LV32)
F32 <- cty_sf[cty_sf$fips %in% foc, ]; F32$lab <- "High-need or far-and-dense county"
n_hi <- ch[chance_pct >= 1, .N]; n_lo <- ch[chance_pct < 0.5, .N]
p32 <- ggplot() +
  geom_sf(data = M32, aes(fill = cat32), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = F32, aes(colour = lab), fill = NA, linewidth = 0.35) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = setNames(c(SEQ5, "#E8E3D3", C_SERVED, C_NONRURAL), LV32), name = "Yearly chance of a first credit union office",
                    drop = FALSE) +
  scale_colour_manual(values = c("High-need or far-and-dense county" = C_FOCUS), name = NULL) +
  labs(title = sprintf("%d of %d rural counties with no credit union have a 1%%+ yearly chance of gaining one;\n%d are under 0.5%%",
                       n_hi, nrow(ch), n_lo),
       subtitle = "Predicted from the RQ19 county model (population, past office, nearby credit unions, needs), in a typical year. Outlined: high-need or far-and-dense.",
       caption = CAP19("Discrete-time hazard model of first credit union offices in unserved rural counties, 2013-2025 (96 events); average year effect, conditions at end-2024.")) +
  TH + guides(fill = guide_legend(nrow = 2, title.position = "top", override.aes = list(colour = "grey70")),
              colour = guide_legend(override.aes = list(fill = NA, linewidth = 0.8)))
sv(p32, "map32_first_office_chance")

## ---- 33.1  map 33: how past first offices got there -------------------------------------------
f33 <- file.path(OUT_DIR, "rq19", "rq19_entry_steps.csv")
stopifnot("run rq19.R through block 19.11 first -- it writes rq19_entry_steps.csv" = file.exists(f33))
stp <- fread(f33, colClasses = c(to = "character", from = "character"))
stp[, `:=`(to = sprintf("%05d", as.integer(to)), from = ifelse(is.na(from) | from == "", NA, sprintf("%05d", as.integer(from))))]
stp[, kind := factor(ifelse(re_entry %in% 1L, "Re-entry (county had an office before)", "First ever (2012 on)"),
                     levels = c("First ever (2012 on)", "Re-entry (county had an office before)"))]
cat("Entries:", nrow(stp), "| median step:", median(stp$miles, na.rm = TRUE), "miles\n")                     ## LOOK
## points on each county (shifted geometry, so Alaska and Hawaii line up with the map)
pts <- suppressWarnings(st_point_on_surface(cty_sf[, "fips"]))
xy  <- data.table(fips = pts$fips, st_coordinates(pts))
seg <- merge(stp[!is.na(from)], xy[, .(from = fips, x0 = X, y0 = Y)], by = "from")
seg <- merge(seg, xy[, .(to = fips, x1 = X, y1 = Y)], by = "to")
B33 <- cty_sf[!cty_sf$fips %in% stp$to, ]
B33$base <- factor(ifelse(B33$fips %in% rural_f, "Rural county", "Non-rural county"), levels = c("Rural county", "Non-rural county"))
E33 <- merge(cty_sf, unique(stp[, .(fips = to, kind)]), by = "fips")
p33 <- ggplot() +
  geom_sf(data = B33, aes(fill = base), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = E33, aes(fill = kind), colour = C_CTY, linewidth = 0.1) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  geom_segment(data = seg, aes(x = x0, y = y0, xend = x1, yend = y1), colour = C_NAVY, linewidth = 0.45, alpha = 0.85) +
  geom_point(data = seg, aes(x = x0, y = y0), colour = C_NAVY, size = 0.9) +
  scale_fill_manual(values = c("First ever (2012 on)" = "#045A8D", "Re-entry (county had an office before)" = "#74A9CF",
                               "Rural county" = C_NONE, "Non-rural county" = C_NONRURAL), name = NULL, drop = FALSE) +
  labs(title = sprintf("Credit unions reach unserved counties in short steps:\nthe median first office was %.0f miles from the entrant's nearest office",
                       median(stp$miles, na.rm = TRUE)),
       subtitle = sprintf("%d first offices by existing credit unions in rural counties with no credit union, 2013-2025. Line = from the entrant's nearest office the year before.",
                          nrow(stp)),
       caption = CAP19("Straight lines between county population centres (Census 2020); dot = county of the entrant's nearest existing office.")) +
  TH + guides(fill = guide_legend(nrow = 1, override.aes = list(colour = "grey70")))
sv(p33, "map33_first_office_steps")

cat("Maps 32 and 33 written to", MAP_DIR, "\n")
