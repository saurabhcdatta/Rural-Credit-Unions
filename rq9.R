###############################################################################
# rq9.R  --  RQ9: Are credit union offices getting harder to reach?
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# THE QUESTION
#   Charters are falling (RQ8), but offices are not the same as charters. Are
#   rural residents farther from a credit union office than they were, and how
#   much of any gap do bank branches fill?
#
# WHAT EACH BLOCK DOES
#   9.0  gates and set-up
#   9.1  offices over time: rural vs non-rural, headquarters vs branches
#   9.2  distance from every census tract to the nearest credit union office,
#        at 2013Q1 and the latest quarter (same method as maps 11-12)
#   9.3  county change: residents more than 10 miles away, then and now
#   9.4  next door: counties with no office of their own, but one next door
#   9.5  OPTIONAL banks: nearest depository of ANY kind (FDIC Summary of
#        Deposits), if the SOD files are saved -- see the note in 9.5
#   9.6  footprint drift: do credit unions with rural AND urban offices shift
#        toward cities? (offices opened/closed by area, headquarters moves)
#   9.7  results for the slide, and a county file for the RQ9 maps
#
# METHOD NOTES
#   - Population is held at the 2020 census for both dates, so any change in
#     distance comes from offices opening or closing, not from people moving.
#   - Offices are placed at their ZIP centroid (county centroid if the ZIP has
#     none); distance is straight-line miles, as in the Federal Reserve's
#     banking-desert work. The 10-mile line is the Fed's rural threshold.
#   - 2013Q1 is the first quarter with full branch coverage (see 5_branch_panel.R).
#
# REQUIRES  in this session: M0_setup.R, 2_rural_counties.R, 3_callreport.R,
#           5_branch_panel.R (or its saved _branch_panel.rds), and maps.R through
#           its base-geometry block (sites, county, cty_sf, dl, CACHE_DIR, QZ).
###############################################################################

## ---- 9.0  gates and set-up --------------------------------------------------------
suppressPackageStartupMessages({ library(data.table); library(sf) })
stopifnot("run maps.R through its base-geometry block first" =
            exists("sites") && exists("county") && exists("dl") && exists("CACHE_DIR"))
source(file.path(CODE_DIR, "universe.R"))
setDT(cr); setDT(sites); setDT(county)
assert_universe(cr, "rq9.R")
sf_use_s2(TRUE)
MI  <- 1609.344                              # metres per mile
Q0  <- 2013L * 4L + 1L                       # 2013Q1
QZ  <- max(cr$qidx)                          # latest quarter
OUT9 <- file.path(OUT_DIR, "rq9"); dir.create(OUT9, recursive = TRUE, showWarnings = FALSE)
lab <- function(q) sprintf("%dQ%d", (q - 1L) %/% 4L, (q - 1L) %% 4L + 1L)
cat("Comparing", lab(Q0), "with", lab(QZ), "\n")                                     ## LOOK

## ---- 9.1  offices over time -------------------------------------------------------
## an office counts if its credit union is in the universe (cr) in that quarter
in_q <- cr[, .(cu_number, qidx)]
off_all <- sites[in_q, on = .(cu_number, qidx), nomatch = 0L][!foreign & !terr & !is.na(fips)]
off_all[county, on = "fips", rural := i.rural24]
off_all <- off_all[!is.na(rural)]
trend <- off_all[qidx %in% c(Q0, QZ),
                 .(offices = .N, headquarters = sum(main_office == TRUE), branches = sum(main_office != TRUE)),
                 by = .(quarter = lab(qidx), area = fifelse(rural == 1L, "Rural", "Non-rural"))][order(area, quarter)]
print(trend)                                                                          ## LOOK -- offices up, headquarters down?
trend_w <- dcast(trend, area ~ quarter, value.var = c("offices", "headquarters", "branches"))
print(trend_w)

## counties with at least one office, then and now
cov <- off_all[qidx %in% c(Q0, QZ), .(has_office = TRUE), by = .(fips, qidx)]
cty <- county[is_state_or_dc == TRUE & !ct, .(fips, rural = rural24)]
cty[, office_then := fips %in% cov[qidx == Q0, fips]]
cty[, office_now  := fips %in% cov[qidx == QZ, fips]]
cty[, .(counties = .N, with_office_then = sum(office_then), with_office_now = sum(office_now),
        gained_first = sum(!office_then & office_now), lost_last = sum(office_then & !office_now)),
    by = .(area = fifelse(rural == 1L, "Rural", "Non-rural"))] |> print()           ## LOOK

## ---- 9.2  distance to the nearest office, at both dates ---------------------------
## ZIP and county centroids, and tract population centroids (cached by maps_distance.R)
gz_txt <- file.path(CACHE_DIR, "2023_Gaz_zcta_national.txt")
if (!file.exists(gz_txt)) {
  gz_zip <- dl("https://www2.census.gov/geo/docs/maps-data/data/gazetteer/2023_Gazetteer/2023_Gaz_zcta_national.zip",
               file.path(CACHE_DIR, "2023_Gaz_zcta_national.zip"))
  unzip(gz_zip, exdir = CACHE_DIR)
}
gz <- fread(gz_txt, colClasses = "character", showProgress = FALSE)
names(gz) <- tolower(trimws(names(gz)))
zcta <- gz[, .(zip5 = geoid, lon = as.numeric(intptlong), lat = as.numeric(intptlat))]
co_file <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/county/CenPop2020_Mean_CO.txt",
              file.path(CACHE_DIR, "CenPop2020_Mean_CO.txt"))
cenco <- fread(co_file, colClasses = "character", showProgress = FALSE)
cenco <- cenco[, .(fips = paste0(STATEFP, COUNTYFP), lon = as.numeric(LONGITUDE), lat = as.numeric(LATITUDE))]
tr_file <- dl("https://www2.census.gov/geo/docs/reference/cenpop2020/tract/CenPop2020_Mean_TR.txt",
              file.path(CACHE_DIR, "CenPop2020_Mean_TR.txt"))
tr <- fread(tr_file, colClasses = "character", showProgress = FALSE)
tr <- tr[, .(tract = paste0(STATEFP, COUNTYFP, TRACTCE), fips = paste0(STATEFP, COUNTYFP),
             pop = as.numeric(POPULATION), lon = as.numeric(LONGITUDE), lat = as.numeric(LATITUDE))]
tr <- tr[pop > 0 & as.integer(substr(fips, 1, 2)) <= 56L]
tr[fips %in% c("02063", "02066"), fips := "02261"]                     # Alaska fold, as everywhere else
tr_sf <- st_as_sf(tr, coords = c("lon", "lat"), crs = 4326)
cat("Populated tracts:", nrow(tr), "\n")                                              ## LOOK -- about 83,000

## the same three steps for each date: locate offices, find the nearest, measure
## (rewritten with plain merges: the first version located no offices, so every distance was NA)
zip_col <- intersect(c("zip5", "zip", "zip_code", "physicaladdresspostalcode"), tolower(names(off_all)))[1]
zip_col <- names(off_all)[tolower(names(off_all)) == zip_col][1]
cat("ZIP column in the office data:", zip_col, "\n")                                      ## LOOK -- must not be NA
cenco_m <- cenco[, .(fips, c_lon = lon, c_lat = lat)]
off_all[qidx %in% c(Q0, QZ), .(rows = .N, site_ids = uniqueN(site_id), cu_site = uniqueN(paste(cu_number, site_id))), by = qidx] |> print()   ## LOOK -- cu_site should equal rows
for (this_q in c(Q0, QZ)) {   # not "q": the office table has a column called q, which data.table would use instead
  ## site_id is NOT unique on its own in recent quarters (17,054 ids for 22,233 offices in 2026Q1),
  ## so an office = credit union + site_id. De-duplicating on site_id alone dropped ~5,000 offices.
  off <- unique(off_all[qidx == this_q, .(cu_number, site_id, fips, zip_raw = as.character(get(zip_col)))], by = c("cu_number", "site_id"))
  off[, zip5 := substr(gsub("[^0-9]", "", zip_raw), 1, 5)]
  off[nchar(zip5) %in% 3:4, zip5 := formatC(as.integer(zip5), width = 5, flag = "0")]    # leading zeros lost as numbers
  off <- merge(off, zcta, by = "zip5", all.x = TRUE)                                        # ZIP centroid
  n_zip <- sum(!is.na(off$lon))
  off <- merge(off, cenco_m, by = "fips", all.x = TRUE)                                      # county centroid fallback
  off[is.na(lon), `:=`(lon = c_lon, lat = c_lat)]
  cat(lab(this_q), ": offices", nrow(off), "| located by ZIP", n_zip, "| by county", sum(!is.na(off$lon)) - n_zip,
      "| not located", sum(is.na(off$lon)), "\n")                                         ## LOOK -- 'not located' should be ~0
  off <- off[!is.na(lon)]
  stopifnot("no offices located -- send me head(off_all) and head(zcta)" = nrow(off) > 0)
  off_sf <- st_as_sf(off, coords = c("lon", "lat"), crs = 4326)
  near <- st_nearest_feature(tr_sf, off_sf)
  tr[, (paste0("miles_", if (this_q == Q0) "then" else "now")) := as.numeric(st_distance(tr_sf, off_sf[near, ], by_element = TRUE)) / MI]
}
tr[county, on = "fips", rural := i.rural24]
tr <- tr[!is.na(rural)]
tr_sf <- st_as_sf(tr, coords = c("lon", "lat"), crs = 4326)            # rebuilt so rows line up with tr
summary(tr[, .(miles_then, miles_now)])                                               ## LOOK

## ---- 9.3  residents more than 10 miles from an office, then and now ------------------
res <- tr[, .(residents_m        = round(sum(pop) / 1e6, 2),
              over10_then_m      = round(sum(pop[miles_then > 10]) / 1e6, 2),
              over10_now_m       = round(sum(pop[miles_now  > 10]) / 1e6, 2),
              pct_over10_then    = round(100 * sum(pop[miles_then > 10]) / sum(pop), 1),
              pct_over10_now     = round(100 * sum(pop[miles_now  > 10]) / sum(pop), 1),
              became_far_m       = round(sum(pop[miles_then <= 10 & miles_now > 10]) / 1e6, 2),
              came_within_m      = round(sum(pop[miles_then > 10 & miles_now <= 10]) / 1e6, 2),
              avg_miles_then     = round(sum(pop * miles_then) / sum(pop), 1),
              avg_miles_now      = round(sum(pop * miles_now)  / sum(pop), 1)),
          by = .(area = fifelse(rural == 1L, "Rural", "Non-rural"))]
print(res)                                                                            ## LOOK -- the headline table

## county by county
cd9 <- tr[, .(pop = sum(pop),
              share10_then = sum(pop[miles_then > 10]) / sum(pop),
              share10_now  = sum(pop[miles_now  > 10]) / sum(pop),
              miles_then = sum(pop * miles_then) / sum(pop),
              miles_now  = sum(pop * miles_now)  / sum(pop)), by = .(fips, rural)]
cd9[, change := fcase(share10_now - share10_then >  0.10, "Farther (10+ points more beyond 10 miles)",
                      share10_now - share10_then < -0.10, "Closer (10+ points fewer beyond 10 miles)",
                      default = "About the same")]
cd9[, .N, by = .(area = fifelse(rural == 1L, "Rural", "Non-rural"), change)][order(area, change)] |> print()   ## LOOK
cat("\nRural counties that got farthest from an office:\n")
cd9[rural == 1L][order(-(share10_now - share10_then))][1:15,
   .(fips, pop, pct_then = round(100 * share10_then), pct_now = round(100 * share10_now),
     miles_then = round(miles_then, 1), miles_now = round(miles_now, 1))] |> print()     ## LOOK

## ---- 9.4  next door: no office in the county, but one in a neighbouring county ------
adj_file <- dl("https://www2.census.gov/geo/docs/reference/county_adjacency/county_adjacency2023.txt",
               file.path(CACHE_DIR, "county_adjacency2023.txt"))
adj <- fread(adj_file, colClasses = "character", showProgress = FALSE)
gcols <- grep("geoid", names(adj), ignore.case = TRUE, value = TRUE)
stopifnot("adjacency file has no GEOID columns" = length(gcols) == 2L)
adj <- adj[, .(fips = get(gcols[1]), nbr = get(gcols[2]))][fips != nbr]
adj[fips %in% c("02063", "02066"), fips := "02261"][nbr %in% c("02063", "02066"), nbr := "02261"]
adj <- unique(adj)
nbr_now <- adj[, .(office_next_door = any(nbr %in% cty[office_now == TRUE, fips])), by = fips]
cty <- merge(cty, nbr_now, by = "fips", all.x = TRUE)
cty[is.na(office_next_door), office_next_door := FALSE]
cty[office_now == FALSE, .(counties_without_office = .N,
                           with_office_next_door = sum(office_next_door),
                           none_next_door_either = sum(!office_next_door)),
    by = .(area = fifelse(rural == 1L, "Rural", "Non-rural"))] |> print()           ## LOOK

## ---- 9.5  OPTIONAL: banks too -- nearest depository of any kind -----------------------
## Download from FDIC BankFind Suite > Summary of Deposits > "Download all" for a year;
## save the CSVs as  data/raw/fdic_sod/sod_2013.csv  and  data/raw/fdic_sod/sod_2025.csv
## (any year works; the script uses the earliest and latest it finds). SOD is as of
## 30 June each year and carries branch latitude/longitude.
SOD_DIR <- file.path(DATA_DIR, "raw", "fdic_sod")
sod_files <- sort(list.files(SOD_DIR, "^sod_[0-9]{4}\\.csv$", full.names = TRUE))
if (length(sod_files) == 0L) {
  cat("\n9.5 skipped: no FDIC SOD files in", SOD_DIR, "\n")
} else {
  for (f in sod_files[c(1, length(sod_files))]) {
    yr <- as.integer(gsub("\\D", "", basename(f)))
    s <- fread(f, showProgress = FALSE); names(s) <- tolower(names(s))
    s <- s[, .(lon = as.numeric(sims_longitude), lat = as.numeric(sims_latitude),
               zip5 = sprintf("%05d", as.integer(zipbr)))]
    s[is.na(lon) | lon == 0, c("lon", "lat") := zcta[.SD, on = "zip5", .(x.lon, x.lat)]]
    s <- s[!is.na(lon) & lon != 0]
    this_q <- if (yr <= 2013L) Q0 else QZ                                   # match to the nearer credit-union date
    cu <- unique(off_all[qidx == this_q, .(site_id, zip5, fips)], by = "site_id")
    cu[zcta, on = "zip5", `:=`(lon = i.lon, lat = i.lat)]
    cu[is.na(lon), c("lon", "lat") := cenco[.SD, on = "fips", .(x.lon, x.lat)]]
    any_sf <- st_as_sf(rbind(cu[!is.na(lon), .(lon, lat)], s[, .(lon, lat)]), coords = c("lon", "lat"), crs = 4326)
    bank_sf <- st_as_sf(s, coords = c("lon", "lat"), crs = 4326)
    tag <- if (yr <= 2013L) "then" else "now"
    near_b <- st_nearest_feature(tr_sf, bank_sf)
    near_a <- st_nearest_feature(tr_sf, any_sf)
    tr[, (paste0("bank_miles_", tag)) := as.numeric(st_distance(tr_sf, bank_sf[near_b, ], by_element = TRUE)) / MI]
    tr[, (paste0("any_miles_",  tag)) := as.numeric(st_distance(tr_sf, any_sf[near_a, ],  by_element = TRUE)) / MI]
    cat("SOD", yr, ": bank branches located", nrow(s), "\n")                         ## LOOK
  }
  tr[, .(pct_over10_cu_now   = round(100 * sum(pop[miles_now     > 10]) / sum(pop), 1),
         pct_over10_bank_now = round(100 * sum(pop[bank_miles_now > 10]) / sum(pop), 1),
         pct_over10_any_now  = round(100 * sum(pop[any_miles_now  > 10]) / sum(pop), 1),
         pct_over10_any_then = round(100 * sum(pop[any_miles_then > 10]) / sum(pop), 1),
         far_from_cu_but_bank_near_m = round(sum(pop[miles_now > 10 & bank_miles_now <= 10]) / 1e6, 2)),
     by = .(area = fifelse(rural == 1L, "Rural", "Non-rural"))] |> print()          ## LOOK -- how much banks fill
}

## ---- 9.6  footprint drift: are credit unions moving their offices toward cities? ----
## Credit unions with offices in BOTH rural and non-rural counties in 2013Q1 ("mixed")
## are the ones that could shift. Four checks:
##   a) the rural share of their offices, 2013Q1 vs now (same credit unions)
##   b) where they opened and closed offices (genuine openings/closings, not mergers)
##   c) same for rural-only and urban-only credit unions, as a benchmark
##   d) headquarters moves: rural to non-rural county, and the reverse
## A pattern, not a motive: members moving, or field-of-membership rules, can also
## move a footprint.

## each credit union's footprint in 2013Q1
fp0 <- off_all[qidx == Q0, .(rural_offices = sum(rural == 1L), urban_offices = sum(rural == 0L)), by = cu_number]
fp0[, footprint := fcase(rural_offices > 0 & urban_offices > 0, "Mixed (rural and non-rural offices)",
                         rural_offices > 0,                     "Rural offices only",
                         default =                              "Non-rural offices only")]
fp0[, .N, by = footprint] |> print()                                                   ## LOOK -- how many mixed?

## a) rural share of offices for the same credit unions, then and now
fpZ <- off_all[qidx == QZ, .(rural_now = sum(rural == 1L), urban_now = sum(rural == 0L)), by = cu_number]
drift <- merge(fp0, fpZ, by = "cu_number")                      # still reporting now
drift[, `:=`(share_then = rural_offices / (rural_offices + urban_offices),
             share_now  = rural_now / (rural_now + urban_now))]
drift[footprint %like% "Mixed",
      .(credit_unions = .N,
        rural_share_then_pct = round(100 * sum(rural_offices) / sum(rural_offices + urban_offices), 1),
        rural_share_now_pct  = round(100 * sum(rural_now) / sum(rural_now + urban_now), 1),
        rural_offices_then = sum(rural_offices), rural_offices_now = sum(rural_now),
        urban_offices_then = sum(urban_offices), urban_offices_now = sum(urban_now),
        share_fell = sum(share_now < share_then - 0.001),
        share_rose = sum(share_now > share_then + 0.001),
        share_same = sum(abs(share_now - share_then) <= 0.001))] |> print()          ## LOOK -- the headline

## the same, split by where the credit union is headquartered
drift[cr[qidx == Q0, .(cu_number, hq_rural = rural)], on = "cu_number", hq_rural := i.hq_rural]
drift[footprint %like% "Mixed",
      .(credit_unions = .N,
        rural_share_then_pct = round(100 * sum(rural_offices) / sum(rural_offices + urban_offices), 1),
        rural_share_now_pct  = round(100 * sum(rural_now) / sum(rural_now + urban_now), 1)),
      by = .(headquarters = fifelse(hq_rural == 1L, "Rural HQ", "Non-rural HQ"))] |> print()   ## LOOK

## b) genuine openings and closings 2013Q1 -> now, by the office's county type
## (a site that changes hands in a merger keeps its site_id, so it is neither)
site_life <- off_all[, .(first_q = min(qidx), last_q = max(qidx),
                         cu_first = cu_number[which.min(qidx)], cu_last = cu_number[which.max(qidx)],
                         rural = rural[which.max(qidx)]), by = site_id]
## CAUTION: site_id is reused across credit unions in recent files, so these opening/closing
## counts are NOT reliable (the consistency check below does not add up). Use (a) and the
## net office counts instead; do not put this table on a slide.
opened <- site_life[first_q > Q0, .(cu_number = cu_first, rural)]
closed <- site_life[last_q  < QZ & last_q >= Q0, .(cu_number = cu_last, rural)]
oc <- rbind(opened[, .(cu_number, rural, event = "opened")], closed[, .(cu_number, rural, event = "closed")])
oc[fp0, on = "cu_number", footprint := i.footprint]
oc[is.na(footprint), footprint := "Not reporting in 2013Q1"]
oc_tab <- dcast(oc[, .N, by = .(footprint, office_area = fifelse(rural == 1L, "Rural office", "Non-rural office"), event)],
                footprint + office_area ~ event, value.var = "N", fill = 0)
## consistency check: offices now should equal offices then - closed + opened
chk_sites <- off_all[qidx %in% c(Q0, QZ), .(rows = .N, sites = uniqueN(site_id)), by = qidx]
print(chk_sites)                                                                          ## LOOK -- rows should equal sites
cat("Sites then", uniqueN(off_all[qidx == Q0, site_id]), "- closed", nrow(closed), "+ opened", nrow(opened),
    "=", uniqueN(off_all[qidx == Q0, site_id]) - nrow(closed) + nrow(opened),
    "| sites now", uniqueN(off_all[qidx == QZ, site_id]), "\n")                         ## LOOK -- the two should match
oc_tab[, net := opened - closed][, opened_per_closed := round(opened / pmax(closed, 1), 2)]
print(oc_tab[order(footprint, office_area)])                                           ## LOOK -- mixed: rural closings > openings while urban openings > closings?

## d) headquarters moves between county types (call report headquarters county)
hq <- merge(cr[qidx == Q0, .(cu_number, rural_then = rural, fips_then = fips)],
            cr[qidx == QZ, .(cu_number, rural_now = rural, fips_now = fips)], by = "cu_number")
hq[, .(credit_unions = .N,
       moved_county = sum(fips_then != fips_now),
       rural_to_nonrural = sum(rural_then == 1L & rural_now == 0L),
       nonrural_to_rural = sum(rural_then == 0L & rural_now == 1L))] |> print()     ## LOOK
hq[rural_then == 1L & rural_now == 0L, .(cu_number, fips_then, fips_now)] |> print()  ## LOOK -- check a few by hand

fwrite(drift, file.path(OUT9, "rq9_footprint_drift_by_cu.csv"))
fwrite(oc_tab, file.path(OUT9, "rq9_openings_closings_by_footprint.csv"))

## ---- 9.7  results and files ------------------------------------------------------------
fwrite(trend, file.path(OUT9, "rq9_offices_then_now.csv"))
fwrite(res,   file.path(OUT9, "rq9_residents_over_10_miles.csv"))
fwrite(merge(cd9, cty[, .(fips, office_then, office_now, office_next_door)], by = "fips", all.x = TRUE),
       file.path(OUT9, "rq9_county_distance.csv"))
r9 <- res[area == "Rural"]; o9 <- res[area == "Non-rural"]
cat("\n=== SLIDE NUMBERS, Q9 ===\n")
cat(sprintf("Rural residents more than 10 miles from a credit union office: %.1f%% in %s, %.1f%% in %s (non-rural %.1f%% -> %.1f%%).\n",
            r9$pct_over10_then, lab(Q0), r9$pct_over10_now, lab(QZ), o9$pct_over10_then, o9$pct_over10_now))
cat(sprintf("That is %.2fm -> %.2fm rural residents; %.2fm became far, %.2fm came within 10 miles.\n",
            r9$over10_then_m, r9$over10_now_m, r9$became_far_m, r9$came_within_m))
cat(sprintf("Average rural distance to the nearest office: %.1f -> %.1f miles.\n", r9$avg_miles_then, r9$avg_miles_now))
m9 <- drift[footprint %like% "Mixed"]
cat(sprintf("Credit unions with rural and non-rural offices (%d): rural share of their offices %.1f%% in %s -> %.1f%% now.\n",
            nrow(m9), 100 * sum(m9$rural_offices) / sum(m9$rural_offices + m9$urban_offices), lab(Q0),
            100 * sum(m9$rural_now) / sum(m9$rural_now + m9$urban_now)))
cat("Files written to", OUT9, "\n")
