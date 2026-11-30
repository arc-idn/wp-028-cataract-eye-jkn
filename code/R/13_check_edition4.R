# Step 13 (optional, not run by the render). Parity check: compares every sheet of the workbook written by the paper (outputs/cataract_eye_tables_EN.xlsx) with the
# workbook of the edition of 8 November 2026 (data/frozen/edition4/cataract_eye_tables_EN.xlsx). Run after a render, from the analysis folder:
#   Rscript R/13_check_edition4.R
# Prints one line for each sheet that differs and the count of identical sheets. Needs the package readxl.
if (!requireNamespace("readxl", quietly = TRUE)) stop("Install first: install.packages('readxl')")
old <- "data/frozen/edition4/cataract_eye_tables_EN.xlsx"; new <- file.path("outputs", "cataract_eye_tables_EN.xlsx")
so <- readxl::excel_sheets(old); sn <- readxl::excel_sheets(new)
same <- 0L
for (s in union(so, sn)) {
  if (!(s %in% so) || !(s %in% sn)) { cat("only in one workbook:", s, "\n"); next }
  a <- as.data.frame(readxl::read_excel(old, s)); b <- as.data.frame(readxl::read_excel(new, s))
  if (isTRUE(all.equal(a, b, check.attributes = FALSE))) same <- same + 1L else cat("differs:", s, "\n")
}
cat(same, "of", length(so), "sheets identical\n")
