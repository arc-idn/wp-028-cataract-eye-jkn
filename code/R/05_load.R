# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R). The cost block of R/02_tables.R is first run on the amount claimed
# by the hospital (FKL47) and must return the frozen cost tables of the first engine (R/cost_verified.R against data/frozen/engine_cost_tables_2026-10-10.rds); the
# paper stops otherwise. The cost figures of the paper use the amount verified by BPJS Kesehatan (FKL48). Reads data/*.rds; writes nothing. Result: A (list of tables),
# pt (one row per patient), CL (environment of the cleaning and table steps), the cost state and the checks of the qualitative statements about cost.
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
LANG <- "EN"                                          # the suffix of the companion workbook and of the map
CL <- new.env()
sys.source("R/01_clean.R", envir = CL)
sys.source("R/02_tables.R", envir = CL)
A <- fix64(CL$A)
pt <- A$pt
COST_STATE <- CL$COST_STATE; COST_LABEL <- CL$COST_LABEL; COST_BY_YEAR <- CL$COST_BY_YEAR
if (!identical(COST_STATE, "verified")) stop("The extract in data/ has no verified amount (FKL48): the paper needs it (see README.md, section 2)")
if (!all(CL$COST_PARITY)) stop("The cost code on FKL47 does not return the frozen tables of the engine")

# The statements of the paper about cost were written on the claimed amount. They are checked here on the verified amount: when one stops being true,
# the render stops and names it.
scy <- A$surg_cost_year; s17 <- scy[scy$yr >= 2017, ]
HOLDS <- c(
  "cataract surgery is more than half of the eye-care spending from 2017" = sum(s17$surg_bil) / sum(s17$all_eye_bil) > 0.5,
  "the costliest 10 per cent of patients carry over half of the spending" = A$pareto$spend_share[A$pareto$top_pct == 10] > 50,
  "day-case cataract surgery is the largest cost block" = A$cost_setting$kategori[which.max(A$cost_setting$total_bil_idr)] == "Operasi katarak (day-case/RJ)",
  "the cataract surgical rate of 2024 is below 3,000 per million members" = A$surg_vol_year$wt_episodes[A$surg_vol_year$yr == 2024] / 277.86e6 * 1e6 < 3000)
if (!all(HOLDS)) stop("A statement of the paper no longer holds on the verified amount: ", paste(names(HOLDS)[!HOLDS], collapse = "; "))
