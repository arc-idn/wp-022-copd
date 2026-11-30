# Step 12. Companion tables: every table collected in the list XL by the exhibits is written to outputs/tables/<name>.csv, and all of them to one
# workbook, outputs/copd_jkn_companion_tables.xlsx, with one sheet for each table. Reads the list XL (filled by addXL() in the exhibits); writes both.
write_workbook <- function() {
  xlpath <- file.path(OUT_DIR, "copd_jkn_companion_tables.xlsx")
  XL2 <- lapply(XL, function(d) {
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    as.data.frame(d)
  })
  names(XL2) <- substr(names(XL2), 1, 31)
  writexl::write_xlsx(XL2, xlpath)
  dir.create(file.path(OUT_DIR, "tables"), showWarnings = FALSE)
  for (nm in names(XL2)) utils::write.csv(XL2[[nm]], file.path(OUT_DIR, "tables", paste0(nm, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
