###############################################################################
# usda_2024_counties.R  --  The list of rural counties, as a formatted Excel file
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT IT MAKES
#   output/usda_2024_rural_counties.xlsx  with four sheets:
#     1 Rural counties   the 1,556 rural counties (50 states + DC), one row each
#     2 By state         counties, rural counties and rural population by state
#     3 All counties     every county with its code and rural yes/no
#     4 About            the definition, sources and counts
#   plus the same lists as CSV files, next to the workbook.
#
# DEFINITION
#   Rural = a county that is neither in a metropolitan area nor in a micropolitan
#   area next to a metropolitan area -- 12 CFR 1026.35(b)(2)(iv)(A) -- read off
#   the USDA-ERS 2024 Urban Influence Codes: codes 3, 6, 7, 8 and 9 are rural.
#   This is the same definition used everywhere in the study (2_rural_counties.R).
#
# NO EXTRA PACKAGES
#   openxlsx and writexl are not available on the work machine, so the workbook
#   is written directly: an .xlsx file is a zip folder of small XML files. Block
#   U.4 writes those files; block U.5 zips them with Windows' built-in zip tool
#   (through PowerShell). Nothing to install.
#
# REQUIRES  M0_setup.R (or 1_setup.R) and 2_rural_counties.R run in this session
#           (they create u24 and u13).
###############################################################################

## ---- U.0  gates -------------------------------------------------------------------
suppressPackageStartupMessages(library(data.table))
stopifnot("run 2_rural_counties.R first (it makes u24 and u13)" = exists("u24") && exists("u13"))
setDT(u24); setDT(u13)
OUT_XLSX <- file.path(OUT_DIR, "usda_2024_rural_counties.xlsx")

## ---- U.1  the county table ------------------------------------------------------------
## the nine 2024 Urban Influence Codes, as USDA-ERS describes them
UIC_DESC <- c("1" = "Large metro area (1 million or more residents)",
              "2" = "Micropolitan area adjacent to a large metro area",
              "3" = "Noncore adjacent to a large metro area",
              "4" = "Small metro area (fewer than 1 million residents)",
              "5" = "Micropolitan area adjacent to a small metro area",
              "6" = "Noncore adjacent to a small metro area",
              "7" = "Micropolitan area not adjacent to a metro area",
              "8" = "Noncore adjacent to a micropolitan area",
              "9" = "Noncore not adjacent to a metro or micropolitan area")

ct <- u24[as.integer(substr(fips, 1, 2)) <= 56L]                   # 50 states + DC
ct <- merge(ct, u13[, .(fips, rural13 = rural)], by = "fips", all.x = TRUE)
ct[, uic_desc := UIC_DESC[as.character(uic)]]
ct[, rural_2013 := fcase(is.na(rural13), "Not in 2013 file", rural13 == 1L, "Yes", default = "No")]
ct[, note := fcase(rural == 1L & rural_2013 == "No",  "Newly rural under the 2024 codes",
                   rural == 0L & rural_2013 == "Yes", "Rural under 2013 codes, not under 2024",
                   default = "")]
setorder(ct, fips)

cat("Counties (50 states + DC):", nrow(ct), "| rural:", ct[rural == 1L, .N], "\n")    ## LOOK -- 3,144 or so | 1,556
stopifnot("rural count should be 1,556 -- check RURAL_2024 in the setup script" = ct[rural == 1L, .N] == 1556L)
ct[, .N, by = .(uic, rural)][order(uic)] |> print()                                    ## LOOK -- rural only on 3, 6, 7, 8, 9

## ---- U.2  the four sheets ----------------------------------------------------------------
s_rural <- ct[rural == 1L, .(`County FIPS` = fips, State = state, County = county_name,
                             `2024 UIC` = uic, `What the code means` = uic_desc,
                             `Population (2020)` = pop, `Also rural under 2013 codes` = rural_2013,
                             Note = note)]
s_state <- ct[, .(Counties = .N, `Rural counties` = sum(rural == 1L),
                  `Share rural (%)` = round(100 * mean(rural == 1L), 1),
                  `Population (2020)` = sum(pop, na.rm = TRUE),
                  `Rural population (2020)` = sum(pop[rural == 1L], na.rm = TRUE)), by = .(State = state)]
s_state[, `Rural population share (%)` := round(100 * `Rural population (2020)` / `Population (2020)`, 1)]
setorder(s_state, State)
s_state <- rbind(s_state, data.table(State = "Total", Counties = nrow(ct), `Rural counties` = ct[rural == 1L, .N],
                                     `Share rural (%)` = round(100 * ct[, mean(rural == 1L)], 1),
                                     `Population (2020)` = ct[, sum(pop, na.rm = TRUE)],
                                     `Rural population (2020)` = ct[rural == 1L, sum(pop, na.rm = TRUE)],
                                     `Rural population share (%)` = round(100 * ct[rural == 1L, sum(pop, na.rm = TRUE)] / ct[, sum(pop, na.rm = TRUE)], 1)))
s_all <- ct[, .(`County FIPS` = fips, State = state, County = county_name, `2024 UIC` = uic,
                `What the code means` = uic_desc, `Population (2020)` = pop,
                `Rural (2024 codes)` = fifelse(rural == 1L, "Yes", "No"),
                `Rural (2013 codes)` = rural_2013)]
s_about <- data.table(Item = c(
  "Rural counties for the NCUA Rural Credit Unions Study",
  "Definition", "", "Source", "Coverage", "Counts", "", "", "Changes since 2013", "Prepared by", "Date"),
  Detail = c("",
  "A county is rural if it is neither in a metropolitan statistical area nor in a micropolitan statistical area adjacent to a metropolitan statistical area (12 CFR 1026.35(b)(2)(iv)(A)).",
  "Read off the USDA Economic Research Service 2024 Urban Influence Codes: codes 3, 6, 7, 8 and 9 are rural; codes 1 and 4 are metropolitan; codes 2 and 5 are micropolitan areas adjacent to a metro area.",
  "USDA Economic Research Service, Urban Influence Codes 2024 (and 2013 for comparison). Population: 2020 Census, as carried in the ERS file.",
  "50 states and the District of Columbia. U.S. territories are not included.",
  sprintf("%s counties in all; %s rural.", format(nrow(ct), big.mark = ","), format(ct[rural == 1L, .N], big.mark = ",")),
  sprintf("Rural population (2020): %s of %s (%.1f%%).",
          format(ct[rural == 1L, sum(pop, na.rm = TRUE)], big.mark = ","), format(ct[, sum(pop, na.rm = TRUE)], big.mark = ","),
          100 * ct[rural == 1L, sum(pop, na.rm = TRUE)] / ct[, sum(pop, na.rm = TRUE)]),
  "Connecticut has no rural counties under either set of codes (its 2024 file uses planning regions).",
  sprintf("%d counties are newly rural under the 2024 codes and %d counties that were rural under the 2013 codes are not rural under the 2024 codes (see the Note column).",
          ct[note == "Newly rural under the 2024 codes", .N], ct[note == "Rural under 2013 codes, not under 2024", .N]),
  "NCUA Office of the Chief Economist", format(Sys.Date(), "%B %d, %Y")))

## ---- U.3  CSV copies (always written) -------------------------------------------------
fwrite(s_rural, sub("\\.xlsx$", "_rural.csv", OUT_XLSX))
fwrite(s_all,   sub("\\.xlsx$", "_all.csv",   OUT_XLSX))

## ---- U.4  write the workbook's XML files ------------------------------------------------
## One small function turns a table into one sheet's XML. Styles (set in styles.xml):
##   1 header  (bold white on teal)   2 text cell   3 whole number with commas
##   4 decimal number                 5 title       6 wrapped text   7 bold total row
xml_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
sheet_xml <- function(d, widths, filter = TRUE, about = FALSE) {
  d <- as.data.frame(d, check.names = FALSE); n <- nrow(d); k <- ncol(d)
  col <- LETTERS[seq_len(k)]
  hdr <- paste0('<row r="1">', paste0('<c r="', col, '1" t="inlineStr" s="1"><is><t>',
                                      xml_esc(names(d)), '</t></is></c>', collapse = ""), '</row>')
  body <- character(n)
  for (j in seq_len(k)) {
    v <- d[[j]]
    if (is.numeric(v)) {
      st <- if (all(v == round(v), na.rm = TRUE)) 3 else 4
      cell <- ifelse(is.na(v), "", paste0('<c r="', col[j], seq_len(n) + 1, '" s="', st, '"><v>', sprintf("%.15g", v), '</v></c>'))
    } else {
      st <- if (about && j == 2) 6 else 2
      cell <- paste0('<c r="', col[j], seq_len(n) + 1, '" t="inlineStr" s="', st, '"><is><t xml:space="preserve">',
                     xml_esc(ifelse(is.na(v), "", as.character(v))), '</t></is></c>')
    }
    body <- paste0(body, cell)
  }
  if (!about && identical(d[[1]][n], "Total")) body[n] <- gsub('s="[234]"', 's="7"', body[n])   # bold total row
  if (about) body[1] <- sub('s="2"', 's="5"', body[1])                                            # title line
  rows <- paste0('<row r="', seq_len(n) + 1, '">', body, '</row>', collapse = "")
  paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
         '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">',
         '<sheetViews><sheetView workbookViewId="0">',
         if (!about) '<pane ySplit="1" topLeftCell="A2" activePane="bottomLeft" state="frozen"/>' else '',
         '</sheetView></sheetViews>',
         '<cols>', paste0('<col min="', seq_len(k), '" max="', seq_len(k), '" width="', widths, '" customWidth="1"/>', collapse = ""), '</cols>',
         '<sheetData>', hdr, rows, '</sheetData>',
         if (filter) paste0('<autoFilter ref="A1:', col[k], n + 1, '"/>') else '',
         '</worksheet>')
}

sheets <- list(
  list(name = "Rural counties", xml = sheet_xml(s_rural, c(12, 7, 28, 9, 52, 17, 24, 38))),
  list(name = "By state",       xml = sheet_xml(s_state, c(8, 11, 15, 15, 18, 22, 24))),
  list(name = "All counties",   xml = sheet_xml(s_all,   c(12, 7, 28, 9, 52, 17, 18, 18))),
  list(name = "About",          xml = sheet_xml(s_about, c(24, 120), filter = FALSE, about = TRUE)))

STYLES <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
  '<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">',
  '<numFmts count="1"><numFmt numFmtId="164" formatCode="0.0"/></numFmts>',
  '<fonts count="4">',
  '<font><sz val="11"/><name val="Calibri"/></font>',
  '<font><b/><sz val="11"/><color rgb="FFFFFFFF"/><name val="Calibri"/></font>',
  '<font><b/><sz val="14"/><color rgb="FF0E4C55"/><name val="Calibri"/></font>',
  '<font><b/><sz val="11"/><name val="Calibri"/></font></fonts>',
  '<fills count="4"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill>',
  '<fill><patternFill patternType="solid"><fgColor rgb="FF0E4C55"/><bgColor indexed="64"/></patternFill></fill>',
  '<fill><patternFill patternType="solid"><fgColor rgb="FFDCE6E4"/><bgColor indexed="64"/></patternFill></fill></fills>',
  '<borders count="2"><border><left/><right/><top/><bottom/><diagonal/></border>',
  '<border><left style="thin"><color rgb="FFD0D7D9"/></left><right style="thin"><color rgb="FFD0D7D9"/></right>',
  '<top style="thin"><color rgb="FFD0D7D9"/></top><bottom style="thin"><color rgb="FFD0D7D9"/></bottom><diagonal/></border></borders>',
  '<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>',
  '<cellXfs count="8">',
  '<xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/>',
  '<xf numFmtId="0" fontId="1" fillId="2" borderId="1" xfId="0" applyFont="1" applyFill="1" applyBorder="1" applyAlignment="1"><alignment vertical="center" wrapText="1"/></xf>',
  '<xf numFmtId="49" fontId="0" fillId="0" borderId="1" xfId="0" applyNumberFormat="1" applyBorder="1"/>',
  '<xf numFmtId="3" fontId="0" fillId="0" borderId="1" xfId="0" applyNumberFormat="1" applyBorder="1"/>',
  '<xf numFmtId="164" fontId="0" fillId="0" borderId="1" xfId="0" applyNumberFormat="1" applyBorder="1"/>',
  '<xf numFmtId="0" fontId="2" fillId="0" borderId="0" xfId="0" applyFont="1"/>',
  '<xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="top" wrapText="1"/></xf>',
  '<xf numFmtId="3" fontId="3" fillId="3" borderId="1" xfId="0" applyNumberFormat="1" applyFont="1" applyFill="1" applyBorder="1"/>',
  '</cellXfs><cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles></styleSheet>')

k <- length(sheets)
CONTENT <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
  '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
  '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
  '<Default Extension="xml" ContentType="application/xml"/>',
  '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
  '<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>',
  paste0('<Override PartName="/xl/worksheets/sheet', seq_len(k), '.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>', collapse = ""),
  '</Types>')
RELS <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
  '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
  '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>',
  '</Relationships>')
n_rural <- nrow(s_rural); n_all <- nrow(s_all)
WORKBOOK <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
  '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
  '<sheets>', paste0('<sheet name="', vapply(sheets, `[[`, "", "name"), '" sheetId="', seq_len(k), '" r:id="rId', seq_len(k), '"/>', collapse = ""), '</sheets>',
  '<definedNames>',
  '<definedName name="_xlnm._FilterDatabase" localSheetId="0" hidden="1">\'Rural counties\'!$A$1:$H$', n_rural + 1, '</definedName>',
  '<definedName name="_xlnm._FilterDatabase" localSheetId="1" hidden="1">\'By state\'!$A$1:$G$', nrow(s_state) + 1, '</definedName>',
  '<definedName name="_xlnm._FilterDatabase" localSheetId="2" hidden="1">\'All counties\'!$A$1:$H$', n_all + 1, '</definedName>',
  '</definedNames></workbook>')
WB_RELS <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
  '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
  paste0('<Relationship Id="rId', seq_len(k), '" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet', seq_len(k), '.xml"/>', collapse = ""),
  '<Relationship Id="rId', k + 1, '" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>',
  '</Relationships>')

## write them into a fresh folder
SRC <- file.path(tempdir(), "xlsx_build"); unlink(SRC, recursive = TRUE)
dir.create(file.path(SRC, "_rels"), recursive = TRUE); dir.create(file.path(SRC, "xl", "_rels"), recursive = TRUE)
dir.create(file.path(SRC, "xl", "worksheets"), recursive = TRUE)
put <- function(txt, ...) writeLines(enc2utf8(txt), file.path(SRC, ...), useBytes = TRUE, sep = "")
put(CONTENT, "[Content_Types].xml"); put(RELS, "_rels", ".rels")
put(WORKBOOK, "xl", "workbook.xml"); put(WB_RELS, "xl", "_rels", "workbook.xml.rels"); put(STYLES, "xl", "styles.xml")
for (i in seq_len(k)) put(sheets[[i]]$xml, "xl", "worksheets", paste0("sheet", i, ".xml"))
list.files(SRC, recursive = TRUE, all.files = TRUE)                                       ## LOOK -- 9 files

## ---- U.5  zip the folder into the .xlsx --------------------------------------------------
if (file.exists(OUT_XLSX)) file.remove(OUT_XLSX)
if (nzchar(Sys.which("zip"))) {                         # a zip program is on the path (e.g. Rtools)
  old <- setwd(SRC); utils::zip(normalizePath(OUT_XLSX, mustWork = FALSE), files = list.files(".", recursive = TRUE, all.files = TRUE), flags = "-X9q"); setwd(old)
} else {                                                # Windows' own zip, through PowerShell
  ps <- sprintf("Add-Type -AssemblyName System.IO.Compression.FileSystem; [IO.Compression.ZipFile]::CreateFromDirectory('%s', '%s')",
                normalizePath(SRC), normalizePath(OUT_XLSX, mustWork = FALSE))
  system2("powershell", c("-NoProfile", "-Command", shQuote(ps, type = "cmd")))
}
stopifnot("the workbook was not written -- send the console output" = file.exists(OUT_XLSX))
cat("\nWorkbook written:", OUT_XLSX, "(", round(file.size(OUT_XLSX) / 1024), "KB )\n")      ## LOOK -- then open it in Excel
cat("Rural counties:", n_rural, "| all counties:", n_all, "| states:", nrow(s_state) - 1, "\n")
