## ---- why 474, not 463? -----------------------------------------------------------
QZ0 <- max(cr$qidx)
cr[qidx == QZ0 & rural == 1L, .N, by = cu_type]                                      ## LOOK -- any type 3?
cr[qidx == QZ0, .(rural = sum(rural == 1L), rural_2024 = sum(rural_2024 == 1L, na.rm = TRUE),
                  rural_2013 = sum(rural_2013 == 1L, na.rm = TRUE))]                  ## LOOK -- which flag gives 463?
cr[qidx == QZ0 & rural == 1L, .N, by = .(territory = substr(fips, 1, 2) %in% c("66", "78", "60", "69", "72"))]   ## LOOK
ref <- file.path(ROOT, "data", "reference", "legacy_rural_cus_2026Q1.csv")
if (file.exists(ref)) {
  old <- fread(ref)$cu_number
  extra <- setdiff(cr[qidx == QZ0 & rural == 1L, cu_number], old)
  cr[qidx == QZ0 & cu_number %in% extra, .(cu_number, state_code, fips, cu_type, rural_2024, rural_2013, assets_m = round(assets_tot / 1e6, 1))] |> print()   ## LOOK -- the extra 11
} else cat("No reference list at", ref, "-- the first three tables will do\n")

starts %>% select(cu_number, fips, entry_year, still_open, X, Y) %>% print()                        ## LOOK
spell %>% filter(new_charter, rural_first == 1L) %>% select(cu_number, state, fips_first, first_q, exited, last_q) %>% print()   ## LOOK