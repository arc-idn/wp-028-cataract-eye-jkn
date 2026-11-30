## ============================================================================
## NCD-Q-01  STEP 1: CLEANING (analysis/data/ -> eye-disease contacts and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   eye_claims  every FKRTL claim 2015-2024 of every person with an eye-disease or cataract-surgery claim
##   mh          one row per contact: FKRTL claims that meet the case definition or the cataract-surgery
##               definition, plus FKTP claims coded H00-H59, with the member's demographics attached
##   pt          one row per patient (all their contacts summarised)
##   genm        the general JKN membership (grouped, one record per person) used as comparison
##   aux         narrow claim rows (any person) for the diabetes, retinopathy and complication counts
##
## Sourced by the report (report_cataract_eye.qmd); can also be run on its own:
##   source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
##
## SQL semantics kept on purpose (the numbers were first made in PostgreSQL):
##   NULL is not FALSE: a test on a missing value is missing (NA), and a row is kept
##   only when the whole condition is TRUE; max/min/sum/bool_or ignore missing values.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A person is an eye-disease patient when ANY hospital (FKRTL) claim of 2015-2024
#   (a) carries an ICD-10 code H00-H59 at the start of FKL15A, FKL16, FKL17A or FKL18, or
#   (b) carries H00-H59 in the secondary diagnoses SDX (not glued to a letter before it), or
#   (c) carries a diabetic-retinopathy sub-code E10.3 to E14.3 (FKL16, FKL18 or SDX), counted as H36, or
#   (d) is a cataract-surgery package (see CATSURG_RX).
# A primary-care (FKTP) contact counts when FKP15 starts with H00-H59.
# Screening and history codes (Z01.0 eye examination, Z96.1 pseudophakia) are NOT part of the case
# definition; they are counted separately in 02_tables.R.
EYE_RX     <- "^H[0-5][0-9]"
SDX_EYE_RX <- "(^|[^A-Z])H[0-5][0-9]"
DR_RX      <- "^E1[0-4]3"        # diabetic retinopathy sub-code in FKL16 / FKL18
DR_SDX_RX  <- "E1[0-4]3"         # ... and anywhere in SDX

# Cataract surgery is read from the INA-CBG text (FKL19A), not from a diagnosis:
# 'PROSEDUR OPERASI KATARAK' (day-case) and 'PROSEDUR LENSA DAN INTRA OKULER' (inpatient lens tiers).
CATSURG_RX <- "OPERASI KATARAK|LENSA DAN INTRA OKULER"
# Day-case = surgery claim with FKL10 = 1; inpatient = FKL10 = 2.
# Surgery complexity tier from the CBG text (first match wins).
TIER_RX <- c(BERAT = "BERAT", SEDANG = "SEDANG", RINGAN = "OPERASI KATARAK|RINGAN")
TIER_LAB <- c(BERAT = "Berat (kompleks)", SEDANG = "Sedang", RINGAN = "Ringan/standar")

# Cost field (edition 4, 8 Nov 2026): the VERIFIED amount FKL48, the amount BPJS Kesehatan verified for the hospital claim
# (ARC JKN process standard; PI decision of 7 Nov 2026). A claim counts in cost only when its amount is above zero, as before
# for FKL47. The CLAIMED amount FKL47 is kept beside it (cost47) for the table of claimed and verified spending by year and
# for the parity check in 02_tables.R; `cost` is the amount every cost figure of the report uses. If the extract in data/ was
# made before 8 Nov 2026 it has no FKL48: `cost` is then the claimed amount and the report says so (COST_AMOUNT below).
# Unit IDR; weighted by PSTV15 and divided by 1e9 for billions.
# Diagnostic group, by clinical priority: cataract first, then glaucoma, diabetic retinopathy,
# refractive error, retinal detachment, other eye disease.
RANK_LAB <- c("Katarak Senilis (H25)", "Katarak Lain (H26/H28)", "Glaukoma (H40)",
              "Retinopati Diabetik (H36)", "Kelainan Refraksi (H52)", "Ablasio Retina (H33)",
              "Penyakit Mata Lain (H lain)")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 7, RANK_LAB[r], "Penyakit Mata Lain (H lain)")
grank_of <- function(code) ifelse(code %in% "H25", 1L, ifelse(code %in% c("H26", "H28"), 2L,
  ifelse(code %in% "H40", 3L, ifelse(code %in% "H36", 4L, ifelse(code %in% "H52", 5L,
  ifelse(code %in% "H33", 6L, ifelse(grepl(EYE_RX, code), 7L, 9L)))))))

# Age bands (patient level).
AGE_BREAKS <- c(-Inf, 17, 39, 59, Inf); AGE_LABELS <- c("<18", "18-39", "40-59", ">=60")

# Province lookup (Kemendagri code -> name, island).
prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
 11, "Aceh", "Sumatera", 12, "Sumatera Utara", "Sumatera", 13, "Sumatera Barat", "Sumatera", 14, "Riau", "Sumatera",
 15, "Jambi", "Sumatera", 16, "Sumatera Selatan", "Sumatera", 17, "Bengkulu", "Sumatera", 18, "Lampung", "Sumatera",
 19, "Kep. Bangka Belitung", "Sumatera", 21, "Kepulauan Riau", "Sumatera", 31, "DKI Jakarta", "Jawa",
 32, "Jawa Barat", "Jawa", 33, "Jawa Tengah", "Jawa", 34, "DI Yogyakarta", "Jawa", 35, "Jawa Timur", "Jawa", 36, "Banten", "Jawa",
 51, "Bali", "Bali-Nusra", 52, "Nusa Tenggara Barat", "Bali-Nusra", 53, "Nusa Tenggara Timur", "Bali-Nusra",
 61, "Kalimantan Barat", "Kalimantan", 62, "Kalimantan Tengah", "Kalimantan", 63, "Kalimantan Selatan", "Kalimantan",
 64, "Kalimantan Timur", "Kalimantan", 65, "Kalimantan Utara", "Kalimantan", 71, "Sulawesi Utara", "Sulawesi",
 72, "Sulawesi Tengah", "Sulawesi", 73, "Sulawesi Selatan", "Sulawesi", 74, "Sulawesi Tenggara", "Sulawesi",
 75, "Gorontalo", "Sulawesi", 76, "Sulawesi Barat", "Sulawesi", 81, "Maluku", "Maluku-Papua", 82, "Maluku Utara", "Maluku-Papua",
 91, "Papua Barat", "Maluku-Papua", 94, "Papua", "Maluku-Papua", 95, "Papua Barat Daya", "Maluku-Papua",
 96, "Papua Selatan", "Maluku-Papua", 97, "Papua Tengah", "Maluku-Papua", 98, "Papua Pegunungan", "Maluku-Papua")

## ---- 2. helpers with SQL semantics ---------------------------------------------
btrim <- function(x) sub(" +$", "", sub("^ +", "", x))                 # SQL trim(): spaces only
rx <- function(x, p) ifelse(is.na(x), NA, grepl(p, x))                 # NA stays NA, like SQL ~
or3 <- function(...) Reduce(function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE)), list(...))
and3 <- function(a, b) ifelse(a %in% FALSE | b %in% FALSE, FALSE, ifelse(is.na(a) | is.na(b), NA, TRUE))
left_n <- function(x, n) substr(x, 1, n)
code3 <- function(x) toupper(left_n(btrim(x), 3))                      # upper(left(trim(x), 3))
mxn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)   # SQL max()
mnn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)   # SQL min()
cnt <- function(x) sum(x %in% TRUE)                                    # count(*) FILTER (WHERE x): NA does not count

# 3-character eye code of one diagnosis field (NA when the field is not H00-H59).
nc <- function(x) ifelse(grepl(EYE_RX, code3(x)), code3(x), NA_character_)
# First H00-H59 code found inside the secondary diagnoses SDX.
sdx_code <- function(sdx) { u <- toupper(sdx); m <- regexpr("H[0-5][0-9]", u); ifelse(m > 0, substr(u, m, m + 2), NA_character_) }
# Diabetic-retinopathy sub-code in FKL16, FKL18 or SDX (upper-cased, untrimmed, as in the first engine).
dr_hit <- function(d) or3(rx(toupper(d$FKL16), DR_RX), rx(toupper(d$FKL18), DR_RX), rx(toupper(d$SDX), DR_SDX_RX))
# Is the claim an eye-disease claim? (any diagnosis field, SDX, or a diabetic-retinopathy sub-code)
eye_dx_bool <- function(d) or3(rx(toupper(d$FKL15A), EYE_RX), rx(toupper(d$FKL16), EYE_RX), rx(toupper(d$FKL17A), EYE_RX),
                               rx(toupper(d$FKL18), EYE_RX), rx(toupper(d$SDX), SDX_EYE_RX), dr_hit(d))
# The 3-character eye code of the claim: first non-empty of FKL15A, FKL17A, FKL16, FKL18, SDX, else H36 for retinopathy.
eye_dx_code <- function(d) dplyr::coalesce(nc(d$FKL15A), nc(d$FKL17A), nc(d$FKL16), nc(d$FKL18), sdx_code(d$SDX),
                                           ifelse(dr_hit(d) %in% TRUE, "H36", NA_character_))

## ---- 3. HOSPITAL CLAIMS: who is a patient, and which claims count ------------------
eye_claims <- readRDS(file.path(DATA, "fkrtl_eye_claims.rds"))
eye_claims <- eye_claims[eye_claims$year %in% YEARS, ]
eye_claims$eye_dx <- eye_dx_bool(eye_claims)
eye_claims$surg   <- rx(toupper(eye_claims$FKL19A), CATSURG_RX)
keep <- or3(eye_claims$eye_dx, eye_claims$surg) %in% TRUE      # the claim is an eye contact
eyepid <- unique(eye_claims$PSTV01[keep])                       # people with at least one eye contact
eye_claims <- eye_claims[eye_claims$PSTV01 %in% eyepid, ]      # all hospital claims of those people
sel <- eye_claims[or3(eye_claims$eye_dx, eye_claims$surg) %in% TRUE, ]
HAS_FKL48 <- "FKL48" %in% names(eye_claims) && any(eye_claims$FKL48 > 0, na.rm = TRUE)   # verified amount present in the extract
if (!"FKL48" %in% names(sel)) sel$FKL48 <- NA_real_
up19 <- toupper(sel$FKL19A)
tier <- ifelse(rx(up19, TIER_RX["BERAT"]) %in% TRUE, TIER_LAB["BERAT"],
        ifelse(rx(up19, TIER_RX["SEDANG"]) %in% TRUE, TIER_LAB["SEDANG"],
        ifelse(rx(up19, TIER_RX["RINGAN"]) %in% TRUE, TIER_LAB["RINGAN"], NA_character_)))
fkrtl_mh <- transmute(sel, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = as.integer(PSTV18), yr = as.integer(year), src = "FKRTL",
    lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"), d = as.Date(FKL03), dis = as.Date(FKL04),
    cost47 = ifelse(FKL47 > 0, FKL47, NA_real_), cost48 = ifelse(FKL48 > 0, FKL48, NA_real_), fkl14 = as.integer(FKL14), own = as.integer(FKL07),
    htype = as.integer(FKL09), poli = as.integer(FKL11), cbg = toupper(btrim(FKL19A)),
    code = eye_dx_code(sel), eye_strict = TRUE, surg = surg,
    daycase = and3(surg, ifelse(is.na(FKL10), NA, FKL10 == 1)), surgtier = unname(tier))

## ---- 4. PRIMARY-CARE CLAIMS ----------------------------------------------------
fktp_all <- readRDS(file.path(DATA, "fktp_eye_claims.rds"))
fktp_raw <- fktp_all
fktp_raw$yr <- as.integer(format(fktp_raw$date_kap, "%Y"))
fktp_raw <- fktp_raw[fktp_raw$yr %in% YEARS & grepl(EYE_RX, code3(fktp_raw$FKP15)) %in% TRUE, ]
fktp_mh <- transmute(fktp_raw, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = NA_integer_, yr = yr, src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap),
    cost47 = NA_real_, cost48 = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_,
    cbg = NA_character_, code = code3(FKP15), eye_strict = TRUE, surg = FALSE, daycase = FALSE,
    surgtier = NA_character_)
FKTP_TABLES <- sort(unique(fktp_all$source_table))

mh <- bind_rows(fkrtl_mh, fktp_mh)
COST_AMOUNT <- if (HAS_FKL48) "cost48" else "cost47"      # the amount of every cost figure: verified (FKL48) when the extract has it
mh$cost <- mh[[COST_AMOUNT]]
mh$grank <- grank_of(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS: one row per person ---------------------------------------------
pt <- mh |> group_by(pid) |>
  summarise(w = mxn(w), sex = mxn(sex), birth = mnn(birth), seg = mxn(seg), kelas = mxn(kelas), prov = mxn(prov),
    kab = mxn(kab), dyear = mxn(dyear), first_yr = min(yr), last_yr = max(yr),
    n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
    n_surg_claims = cnt(surg),
    any_surg = any(surg %in% TRUE), any_daycase = any(and3(surg, daycase) %in% TRUE),
    any_inp_surg = any(and3(surg, lvl == "fkrtl_inp") %in% TRUE),
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    surg_cost = if (!any(surg %in% TRUE) || all(is.na(cost[surg %in% TRUE]))) NA_real_ else sum(cost[surg %in% TRUE], na.rm = TRUE),
    primary_rank = min(grank), .groups = "drop")
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, AGE_BREAKS, labels = AGE_LABELS),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  # surgery care pathway: operated or not, and in which setting
  surg_path = case_when(any_daycase & any_inp_surg ~ "Operasi (rawat jalan + inap)",
                        any_daycase ~ "Operasi rawat jalan (day-case)",
                        any_inp_surg ~ "Operasi rawat inap", TRUE ~ "Tanpa operasi katarak"),
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
pt <- as.data.frame(pt)

## ---- 6. COMPARISON: the general JKN membership and the narrow claim rows --------------
# One record per person (latest membership year), counted and weighted by segment x province x sex x class x age.
genm <- readRDS(file.path(DATA, "member_latest.rds"))
members <- readRDS(file.path(DATA, "member_eye.rds"))
members <- members[members$PSTV01 %in% mhpid, ]
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
aux <- readRDS(file.path(DATA, "fkrtl_aux_claims.rds"))
message(sprintf("01_clean: %d patients, %d contacts", nrow(pt), nrow(mh)))
