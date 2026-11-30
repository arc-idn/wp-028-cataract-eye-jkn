## ============================================================================
## NCD-Q-01  STEP 0: EXTRACT (database -> analysis/data/)       the analysis server only
##
## Copies the raw rows this analysis needs out of the BPJS Kesehatan sample database (BPJS_DB_NAME)
## (schema `reguler`, the ~1% household sample of BPJS Kesehatan) into
## analysis/data/. Nothing here decides who is an eye-disease patient, how a patient
## is counted or what a cost is: those decisions live in 01_clean.R and
## 02_tables.R, which run from the files below without the database.
## Run this again only when the source database changes.
##
##   Rscript analysis/R/00_extract.R
##   Password: libpq reads ~/.pgpass or the PGPASSWORD variable (never written here).
##
## Files written (raw columns keep their BPJS names):
##   fkrtl_eye_claims.rds  EVERY FKRTL claim 2015-2024 of every person who has an H00-H59 / E10-E14 .3
##                         code in FKL15A, FKL16, FKL17A, FKL18 or SDX, or a cataract-surgery
##                         INA-CBG text in FKL19A (a wide net around the case definition, so the
##                         definition can be changed in 01_clean.R)
##   fktp_eye_claims.rds   FKTP claims (all 7 FKTP tables) whose FKP15 contains H00-H59
##   fkrtl_aux_claims.rds  narrow rows (person, year, FKL15A, FKL16, SDX) of FKRTL claims, any person,
##                         that carry E10-E14, H36, Z01.0, Z96.1, H44.0 or T85.7: the diabetes,
##                         retinopathy, screening-code and complication counts read these
##   member_eye.rds        every membership row of the people in the first two files
##   member_latest.rds     JKN members (latest record per person), counted and weighted by
##                         segment x province x sex x class x age in 2024
##   ref_counts.rds        two counts over the whole sample (members, people with any FKRTL claim)
## The person ID is a large integer stored as double; it is carried as text so no digit is lost.
##
## Edition 4 (8 Nov 2026): every cost figure of the report is on the VERIFIED amount FKL48 (R/cost_verified.R), so
## fkrtl_eye_claims.rds now carries FKL48 beside FKL47 (the extract of 10 Oct 2026 held FKL47 only). To add the column without
## re-reading the other five files, run step 1 only; it runs in a read-only transaction and writes nothing to the database:
##     Sys.setenv(ARC_EXTRACT_STEPS = "1"); source("R/00_extract.R")        # from analysis/, password from PGPASSWORD or ~/.pgpass
## Steps: 1 fkrtl_eye_claims.rds; 2 fktp_eye_claims.rds; 3 fkrtl_aux_claims.rds; 4 member_eye.rds; 5 member_latest.rds and
## ref_counts.rds (default: all five, as before). Expected from the extract of 10 Oct 2026 (data/EXTRACT_LOG.md): 3,250,896
## hospital claims of 164,471 people, all 3,250,896 with FKL47 above zero, FKL47 summing to 2,248,616,201,127 rupiah. Step 1
## stops if these differ (set ARC_ALLOW_DRIFT=1 after a data refresh and report the new counts to the PI) and when FKL48 is empty.
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)
save_data <- function(x, name) { saveRDS(x, file.path(DATA, name)); message(sprintf("%-22s %9d rows", name, nrow(x))); invisible(x) }

# Wide net: the five diagnosis fields glued together, upper-cased, tested without anchors.
NET <- "upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'H[0-5][0-9]|E1[0-4]3'
        OR upper(\"FKL19A\") ~ 'OPERASI KATARAK|LENSA DAN INTRA OKULER'"
STEPS <- strsplit(Sys.getenv("ARC_EXTRACT_STEPS", "1,2,3,4,5"), ",")[[1]]
if (setequal(STEPS, "1")) dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")   # a step-1 run only reads
fktp_tables <- q("SELECT table_name FROM information_schema.tables
                  WHERE table_schema = 'reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name

## ---- step 1: every hospital claim of the people with an eye code or a cataract-surgery package (FKL47 and FKL48) ----
if ("1" %in% STEPS) {
claims <- q(sprintf("
  WITH eye_people AS (
    SELECT DISTINCT (\"PSTV01\"::bigint)::text AS pid FROM reguler.fkrtl
    WHERE year BETWEEN 2015 AND 2024 AND (%s))
  SELECT (f.\"PSTV01\"::bigint)::text AS \"PSTV01\", f.\"PSTV15\", f.\"PSTV05\", f.\"PSTV03\", f.\"PSTV08\", f.\"PSTV07\",
         f.\"PSTV09\", f.\"PSTV10\", f.\"PSTV18\", f.year,
         f.\"FKL03\", f.\"FKL04\", f.\"FKL05\", f.\"FKL06\", f.\"FKL07\", f.\"FKL09\", f.\"FKL10\", f.\"FKL11\", f.\"FKL14\",
         f.\"FKL15A\", f.\"FKL16\", f.\"FKL17A\", f.\"FKL18\", f.\"SDX\", f.\"FKL19A\",
         f.\"FKL25\", f.\"FKL26\", f.\"FKL28\", f.\"FKL47\", f.\"FKL48\"::numeric AS \"FKL48\", f.\"FKP02\"
  FROM reguler.fkrtl f JOIN eye_people p ON (f.\"PSTV01\"::bigint)::text = p.pid
  WHERE f.year BETWEEN 2015 AND 2024", NET))
n_rows <- nrow(claims); n_pid <- length(unique(claims$PSTV01)); sum47 <- sum(claims$FKL47, na.rm = TRUE)
message(sprintf("   %s claims of %s people; FKL47 above zero on %s (sum %s); FKL48 above zero on %s (sum %s), missing on %s",
                format(n_rows, big.mark = ","), format(n_pid, big.mark = ","), format(sum(claims$FKL47 > 0, na.rm = TRUE), big.mark = ","),
                format(sum47, big.mark = ",", scientific = FALSE), format(sum(claims$FKL48 > 0, na.rm = TRUE), big.mark = ","),
                format(sum(claims$FKL48, na.rm = TRUE), big.mark = ",", scientific = FALSE), format(sum(is.na(claims$FKL48)), big.mark = ",")))
if ((n_rows != 3250896 || n_pid != 164471 || abs(sum47 - 2248616201127) > 1) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the extract of 10 Oct 2026 (", n_rows, " claims, ", n_pid, " people, FKL47 sum ", sum47, "). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
if (!any(claims$FKL48 > 0, na.rm = TRUE)) stop("FKL48 is empty in every claim; do not continue.")
save_data(claims, "fkrtl_eye_claims.rds"); rm(claims)
}

## ---- step 2: primary-care (FKTP) claims coded H00-H59 -----------------------------------------------------------------
if ("2" %in% STEPS) {
fktp <- do.call(rbind, lapply(fktp_tables, function(tb) q(sprintf("
  SELECT '%1$s' AS source_table, (\"PSTV01\"::bigint)::text AS \"PSTV01\", \"PSTV15\", \"PSTV05\", \"PSTV03\", \"PSTV08\",
         \"PSTV07\", \"PSTV09\", \"PSTV10\", date_kap, \"FKP15\"
  FROM reguler.%1$s WHERE upper(\"FKP15\") ~ 'H[0-5][0-9]'", tb))))
save_data(fktp, "fktp_eye_claims.rds")
}

## ---- step 3: narrow rows for the diabetes, retinopathy, screening-code and complication counts ---------------------------
if ("3" %in% STEPS) {
save_data(q("
  SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", year, \"FKL15A\", \"FKL16\", \"SDX\"
  FROM reguler.fkrtl
  WHERE upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"SDX\")) ~ 'E1[0-4]|H36|Z010|Z961|H440|T857'"),
  "fkrtl_aux_claims.rds")
}

## ---- step 4: every membership row of the people in the first two files ---------------------------------------------------
if ("4" %in% STEPS) {
if (!exists("fktp")) fktp <- readRDS(file.path(DATA, "fktp_eye_claims.rds"))
people <- unique(c(readRDS(file.path(DATA, "fkrtl_eye_claims.rds"))$PSTV01, fktp$PSTV01))
dbWriteTable(con, "eye_all", data.frame(pid = people), temporary = TRUE)
save_data(q("
  SELECT (m.\"PSTV01\"::bigint)::text AS \"PSTV01\", m.member_year, m.\"PSTV09\", m.\"PSTV10\", m.\"PSTV13\", m.\"PSTV14\"
  FROM reguler.member m JOIN eye_all p ON (m.\"PSTV01\"::bigint)::text = p.pid"),
  "member_eye.rds")
}

## ---- step 5: the general membership reference and the two reference counts ------------------------------------------------
if ("5" %in% STEPS) {
# Reference population: one record per person (the latest membership year), age in 2024.
save_data(q("
  SELECT seg, prov, sex, kelas, age, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          \"PSTV08\"::int seg, \"PSTV09\"::int prov, \"PSTV05\"::int sex, \"PSTV07\"::int kelas,
          (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age, \"PSTV15\"::numeric w
        FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1, 2, 3, 4, 5"),
  "member_latest.rds")

save_data(q("
  SELECT (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member)::float8 AS member_cohort,
         (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl)::float8 AS any_fkrtl_claim"),
  "ref_counts.rds")
}

dbDisconnect(con)
files <- list.files(DATA, "\\.rds$", full.names = TRUE)
writeLines(c(paste("# Extract log,", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(files), vapply(files, function(f) nrow(readRDS(f)), 1L),
                     file.size(files) / 1e6, tools::md5sum(files))),
           file.path(DATA, "EXTRACT_LOG.md"))
message("done")
