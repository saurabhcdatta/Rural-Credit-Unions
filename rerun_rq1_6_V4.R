###############################################################################
# rerun_rq1_6_V4.R  --  Re-run RQ1-RQ6 and their maps on the corrected panel
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHY
#   3_callreport.R now fills county_code = 0 (2020Q2-2021Q1) from each credit
#   union's neighbouring quarters, so about 100 credit unions no longer drop out
#   for a year. Every RQ1-RQ6 number and map is re-run on that panel, and every
#   institution count is reported as "474 (463 with at least $1m)".
#
# HOW TO USE
#   Start a FRESH R session (Session > Restart R), then run one block at a time.
#   After each RQ block, screenshot the ## LOOK lines and send them before going on.
#   Close any old rqN.R tabs first so RStudio does not run a stale copy.
###############################################################################

## every script is sourced by its full path, because some scripts change the working directory
CODE <- "C:/Users/SDatta/OneDrive - NCUA/Rural_CUs/code"
src <- function(f, ...) source(file.path(CODE, f), ...)

## ---- 0.1  build the panel and the geography -------------------------------------------------
src("M0_setup.R")
src("2_rural_counties.R")
src("3_callreport.R")                       # the corrected version (county_code fill)
## county / sites / offices_q / cu / cty_sf are already in the saved workspace (checked: all TRUE).
## Nothing to load here; cr is the corrected one just built.
stopifnot("county / sites / offices_q / cu missing" = all(sapply(c("county", "sites", "offices_q", "cu"), exists)))
if (exists("cr_fixed")) rm(cr_fixed)
cat("Rows with county_code 0 left in cr:", cr[county_code %in% 0, .N], "\n")                     ## LOOK -- must be 0
cat("cr:", nrow(cr), "rows |", uniqueN(cr$cu_number), "credit unions | quarters", min(cr$qidx), "-", max(cr$qidx), "\n")   ## LOOK

## ---- 0.2  the headline counts, both ways -----------------------------------------------------
## rural credit unions in the latest quarter: every size (full panel) and at least $1m (cr)
suppressPackageStartupMessages(library(data.table))
hdr0 <- names(haven::read_dta(PANEL_FILE, n_max = 0))
f0 <- as.data.table(haven::zap_labels(haven::read_dta(PANEL_FILE,
        col_select = tidyselect::all_of(intersect(c("cu_number", "year", "quarter", "cu_type", "assets_tot", "state_code", "county_code"), hdr0)))))
f0[, `:=`(qidx = as.integer(year) * 4L + as.integer(quarter), cu_type = suppressWarnings(as.integer(as.character(cu_type))))]
f0 <- f0[cu_type %in% c(1L, 2L) & qidx == max(cr$qidx) & !is.na(assets_tot)]
f0[, fips := sprintf("%02d%03d", as.integer(state_code), as.integer(county_code))]
if (exists("FIPS_FIX")) f0[FIPS_FIX, on = .(fips = old), fips := i.new]
f0[, rural := fips %in% county[rural24 == 1L, fips]]
TERR0 <- c("60", "66", "69", "72", "78")
COUNTS <- data.table(
  measure = c("Rural credit unions, every size", "  of which in states and DC", "  of which in territories",
              "Rural credit unions, at least $1m (cr)", "All credit unions, every size", "All credit unions, at least $1m (cr)"),
  n = c(f0[rural == TRUE, uniqueN(cu_number)], f0[rural == TRUE & !substr(fips, 1, 2) %in% TERR0, uniqueN(cu_number)],
        f0[rural == TRUE & substr(fips, 1, 2) %in% TERR0, uniqueN(cu_number)],
        cr[qidx == max(qidx) & rural == 1L, uniqueN(cu_number)], f0[, uniqueN(cu_number)], cr[qidx == max(qidx), uniqueN(cu_number)]))
print(COUNTS)                                                                                  ## LOOK -- expect 474 / 467 / 7 / 463
COUNT_LABEL <- sprintf("%d (%d with at least $1m)", COUNTS$n[1], COUNTS$n[4])
cat("Use in every deck and map title:", COUNT_LABEL, "rural credit unions\n")                  ## LOOK
dir.create(file.path(OUT_DIR, "rerun"), showWarnings = FALSE)
fwrite(COUNTS, file.path(OUT_DIR, "rerun", "headline_counts.csv"))

## ---- 1  RQ1: rural or just small? -----------------------------------------------------------
src("rq1.R", echo = TRUE, max.deparse.length = 300)        # SEND: every ## LOOK line, and the slide-number lines

## ---- 2  RQ2: are rural credit unions disappearing faster? -----------------------------------
src("rq2.R", echo = TRUE, max.deparse.length = 300)        # SEND: counts / index table, hazard results

## ---- 3  RQ3: does the business-lending cap bind? --------------------------------------------
src("rq3.R", echo = TRUE, max.deparse.length = 300)        # SEND: the cap tables

## ---- 4  RQ4: capital or customers? ------------------------------------------------------------
src("rq4.R", echo = TRUE, max.deparse.length = 300)        # SEND: the three constraint tables and the verdict

## ---- 5  RQ5: does the definition of rural change the answer? ---------------------------------
src("rq5.R", echo = TRUE, max.deparse.length = 300)   # SEND: the definitions table
src("rq5_spatial.R",    echo = TRUE, max.deparse.length = 300)   # SEND: by-UIC and spatial results

## ---- 6  RQ6: does the rural loan book differ? -------------------------------------------------
src("rq6.R", echo = TRUE, max.deparse.length = 300)        # SEND: loan-mix, farm and delinquency tables

## ---- 7  maps 1-17 ------------------------------------------------------------------------------
src("maps.R")              # maps 1-10 (base geometry, offices, single providers, ACS, farming, reclassification)
src("map_distance.R")      # maps 11-12
src("map_density.R")       # maps 13-14
src("rq5_maps.R")          # maps 15-16
src("rq6_maps.R")          # map 17
cat("Maps written to", file.path(OUT_DIR, "maps"), "\n")                                           ## LOOK -- send maps 1-17
