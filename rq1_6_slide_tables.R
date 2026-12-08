###############################################################################
# rq1_6_slide_tables.R  --  print every RQ1-RQ6 result table on one screen each,
#                           ready to screenshot for the slides and notes
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# Reads the CSV files RQ1-RQ6 (and the maps) already wrote to output/, so nothing
# is re-estimated. Run one block at a time; screenshot each block's output.
# Long tables print in full; very wide ones wrap.
###############################################################################

suppressPackageStartupMessages(library(data.table))
OUT <- if (exists("OUT_DIR")) OUT_DIR else "C:/Users/SDatta/OneDrive - NCUA/Rural_CUs/output"
options(width = 200, datatable.print.nrows = 200, datatable.print.class = FALSE, datatable.print.topn = 100)

## prints every CSV in a folder: name, size, then the table (rounded)
show_folder <- function(sub, skip = character(0), max_rows = 60) {
  d <- file.path(OUT, sub)
  fs <- list.files(d, pattern = "\\.csv$", full.names = TRUE)
  fs <- fs[!basename(fs) %in% skip]
  cat("\n", strrep("=", 100), "\n ", toupper(sub), " -- ", length(fs), " tables in ", d, "\n", strrep("=", 100), "\n", sep = "")
  for (f in fs) {
    x <- tryCatch(fread(f, showProgress = FALSE), error = function(e) NULL)
    if (is.null(x)) next
    num <- names(x)[vapply(x, is.numeric, logical(1))]
    if (length(num)) x[, (num) := lapply(.SD, function(v) signif(v, 4)), .SDcols = num]
    cat("\n--- ", basename(f), "  (", nrow(x), " rows x ", ncol(x), " cols)", if (nrow(x) > max_rows) paste0(", first ", max_rows, " shown"), " ---\n", sep = "")
    print(head(x, max_rows))
  }
  invisible(fs)
}

## ---- 0  headline counts (from the run sheet) ------------------------------------------------
f0 <- file.path(OUT, "rerun", "headline_counts.csv")
if (file.exists(f0)) print(fread(f0)) else cat("No headline_counts.csv -- run block 0.2 of the run sheet\n")

## ---- 1  RQ1: rural or just small? ---------------------------------------------------------------
show_folder("rq1")

## ---- 2  RQ2: disappearing faster? ---------------------------------------------------------------
## (the per-credit-union spell file is long; skip it if it is listed -- the summaries are what matter)
show_folder("rq2", max_rows = 40)

## ---- 3  RQ3: does the business-lending cap bind? -------------------------------------------------
show_folder("rq3", max_rows = 40)

## ---- 4  RQ4: capital or customers? ---------------------------------------------------------------
show_folder("rq4", max_rows = 40)

## ---- 5  RQ5: does the definition of rural matter? (incl. rq5_spatial) --------------------------
show_folder("rq5", skip = "rq5_office_rule_switchers.csv", max_rows = 40)

## ---- 6  RQ6: does the rural loan book differ? -----------------------------------------------------
show_folder("rq6", max_rows = 40)

## ---- 7  maps: which files were written, and the county tables behind them ------------------------
mp <- file.path(OUT, "maps")
m <- list.files(mp, pattern = "^map[0-9]+.*\\.png$")
m <- m[order(as.integer(sub("^map([0-9]+).*", "\\1", m)))]
cat("\nMaps in", mp, ":\n"); print(data.table(file = m, written = format(file.mtime(file.path(mp, m)), "%Y-%m-%d %H:%M")))
show_folder("maps", max_rows = 25)          # any CSVs the map scripts saved (far-and-dense list, TOM table, etc.)

## ---- 8  anything else the scripts printed but did not save ---------------------------------------
## If a slide-number block only printed to the console, it is easiest to re-run just that block:
##   RQ1  the "=== SLIDE NUMBERS" block at the end of rq1.R
##   RQ2  the end of rq2.R      RQ3  the end of rq3.R      RQ4  the verdict block of rq4.R
##   RQ6  the "=== SLIDE NUMBERS" block at the end of rq6.R
cat("\nDone. Screenshot blocks 0-7; if any folder printed 0 tables, tell me which.\n")
