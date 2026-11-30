## ============================================================================
## NCD-Q-01  STEP 2: TABLES (mh + pt + eye_claims -> list A)
##
## Needs the objects made by 01_clean.R (and R/cost_verified.R for the cost block of pillar H). Builds every number the report shows
## into one list, A, organised by the report's pillars (A prevalence ... I equity).
## The report reads A$<name>. "wt" columns are weighted by PSTV15 (national
## projection); "raw" columns are sample counts.
##
## Rounding: pg_round() rounds halves away from zero, as the original PostgreSQL
## engine did for numeric values; round() (R) rounds halves to even and is kept
## where the original engine rounded a double (percentile_cont) or rounded in R.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
q_type7 <- function(x, p) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else unname(quantile(x, p, type = 7)) }  # = percentile_cont
pgmean <- function(x, digits = 1) pg_round(mean(x), digits)           # round(avg(x)::numeric, digits)
pcost <- function(cost, w) sum(cost * w, na.rm = TRUE)                # sum(cost * w): missing rows are skipped
fkrtl <- mh[mh$src == "FKRTL", ]
N_EYE <- nrow(pt)

A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def = "Pasien penyakit mata = >=1 klaim ICD-10 H00-H59 (FKL15A/16/17A/18/SDX) ATAU subkode retinopati diabetik E1x.3, 2015-2024. Fokus: katarak (H25/H26/H28). FKTP: FKP15 H00-H59.",
  surg_def = "Operasi katarak terdeteksi via INA-CBG (FKL19A ~ 'PROSEDUR OPERASI KATARAK' / 'LENSA DAN INTRA OKULER'), BUKAN diagnosis. Teknik phaco vs ECCE tidak terpisah di INA-CBG (proxy: episode bedah katarak).",
  excl_def = "Skrining/riwayat (Z01.0 pemeriksaan mata, Z96.1 pseudofakia) DIKELUARKAN dari denominator aktif; dilaporkan terpisah.",
  years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(eyepid), fktp_tabs = FKTP_TABLES)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  eye_dx_pts = n_distinct(mh$pid[(mh$eye_strict %in% TRUE) & mh$src == "FKRTL" & !is.na(mh$code)]),
  surg_pts = n_distinct(mh$pid[mh$surg %in% TRUE]),
  fktp_eye_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  analytic_cohort = length(mhpid))
# Screening / history codes excluded from the active denominator (people, any hospital claim 2015-2024).
ax <- aux[aux$year %in% YEARS, ]
up <- function(x) toupper(x)
A$excluded_codes <- data.frame(
  z010_eye_exam_pts = n_distinct(ax$PSTV01[or3(rx(up(ax$FKL15A), "^Z010"), rx(up(ax$FKL16), "^Z010")) %in% TRUE]),
  z961_pseudophakia_pts = n_distinct(ax$PSTV01[or3(rx(up(ax$FKL15A), "^Z961"), rx(up(ax$FKL16), "^Z961"), rx(up(ax$SDX), "Z961")) %in% TRUE]))

A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
vr <- mh |> group_by(pid, yr) |> summarise(w = mxn(w), grank = min(grank), .groups = "drop")
A$prev_year <- vr |> group_by(yr, grank) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |>
  arrange(yr, grank) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
# Cataract prevalence (core focus): patients with a cataract diagnosis (rank 1 or 2) per year.
A$cat_prev_year <- mh[mh$grank %in% c(1, 2), ] |> group_by(pid, yr) |> summarise(w = mxn(w), .groups = "drop") |>
  group_by(yr) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> as.data.frame()
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))
# Stable cohort (people seen in 2016 or earlier and again in 2023 or later), to remove accrual bias.
fl <- mh |> group_by(pid) |> summarise(fy = min(yr), ly = max(yr), .groups = "drop")
st <- fl$pid[fl$fy <= 2016 & fl$ly >= 2023]
A$stable_prev <- mh[mh$pid %in% st, ] |> group_by(pid, yr) |> summarise(w = mxn(w), .groups = "drop") |>
  group_by(yr) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> as.data.frame()
A$stable_n <- as.numeric(length(st))

## ===========================================================================
## THEME-SPECIFIC: cataract surgery (volume/CSR, second-eye, day-case, waiting)
## ===========================================================================
# A cataract-surgery EPISODE = one distinct surgery date per patient (a second same-day claim is the same episode).
sg <- mh[mh$surg %in% TRUE, ]
ep <- sg[!is.na(sg$d), ] |> group_by(pid, d) |> summarise(w = mxn(w), .groups = "drop")
# Edition 5 (20 Nov 2026): wt_pts is the weighted number of DISTINCT patients operated in the year (the weight of each patient counted
# once); editions 1 to 4 summed the weight over the episodes, so a patient with two episodes in a year was counted twice and wt_pts
# equalled wt_episodes. wt_episodes, the cataract surgical rate and every figure of the text are unchanged.
A$surg_vol_year <- ep |> mutate(yr = as.integer(format(d, "%Y"))) |> group_by(yr) |>
  summarise(raw_episodes = n(), wt_episodes = wsum(w), raw_pts = n_distinct(pid), wt_pts = wsum(w[!duplicated(pid)]), .groups = "drop") |>
  as.data.frame()
# First cataract surgery per patient, by year.
A$surg_incidence <- sg |> group_by(pid) |> summarise(w = mxn(w), fy = min(yr), .groups = "drop") |> filter(fy >= 2016) |>
  group_by(yr = fy) |> summarise(raw_new = n(), wt_new = wsum(w), .groups = "drop") |> as.data.frame()
# Second-eye (bilateral) surgery: number of surgery episodes per patient.
nep <- ep |> group_by(pid) |> summarise(n_ep = n(), .groups = "drop")
A$second_eye <- nep |> mutate(n_surgeries = case_when(n_ep == 1 ~ "1 (satu mata)", n_ep == 2 ~ "2 (mata kedua)",
                                                      n_ep == 3 ~ "3 episode", TRUE ~ "4+ episode"),
                              ord = pmin(n_ep, 4L)) |>
  group_by(n_surgeries, ord) |> summarise(n_patients = n(), raw = n(), .groups = "drop") |> arrange(ord) |>
  mutate(pct = round(100 * n_patients / sum(n_patients), 1)) |> as.data.frame()
sp <- sg |> group_by(pid) |> summarise(w = mxn(w), n_ep = n_distinct(d, na.rm = TRUE), .groups = "drop")
A$second_eye_summary <- data.frame(n_surg_pts = nrow(sp), wt_surg_pts = wsum(sp$w),
  n_bilateral = cnt(sp$n_ep >= 2), wt_bilateral = wsum(sp$w[sp$n_ep >= 2]),
  pct_bilateral = pg_round(100 * cnt(sp$n_ep >= 2) / nrow(sp), 1))
# Day-case versus inpatient share of cataract-surgery claims, by year (FKL10).
A$daycase_year <- fkrtl |> group_by(yr) |>
  summarise(raw_daycase = cnt(daycase), raw_inpat = cnt(and3(surg, !daycase)), raw_surg_claims = cnt(surg), .groups = "drop") |>
  mutate(pct_daycase = ifelse(raw_surg_claims == 0, NA_real_, pg_round(100 * raw_daycase / raw_surg_claims, 1))) |>
  arrange(yr) |> as.data.frame()
# Surgery complexity tier mix.
A$surg_tier <- sg[!is.na(sg$surgtier), ] |> group_by(surgtier) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |>
  arrange(desc(wt)) |> mutate(pct = round(100 * raw / sum(raw), 1)) |> as.data.frame()
# Length of stay of INPATIENT cataract surgery (0 to 60 days).
los_s <- sg[sg$lvl == "fkrtl_inp" & !is.na(sg$dis) & !is.na(sg$d), ]
los_s$los <- as.numeric(los_s$dis - los_s$d); los_s <- los_s[los_s$los >= 0 & los_s$los <= 60, ]
A$surg_los <- data.frame(n_inp = nrow(los_s), mean_los = pgmean(los_s$los, 1),
  median_los = q_type7(los_s$los, .5), p90_los = q_type7(los_s$los, .9))
# Cataract diagnosis -> first surgery (late-presentation / waiting proxy).
cat_f <- mh[mh$grank %in% c(1, 2) & !is.na(mh$d), ] |> group_by(pid) |> summarise(cat_first = min(d), .groups = "drop")
surg_f <- sg[!is.na(sg$d), ] |> group_by(pid) |> summarise(surg_first = min(d), .groups = "drop")
cx <- left_join(cat_f, surg_f, by = "pid")
gap_dx <- as.numeric(cx$surg_first - cx$cat_first)
A$dx_to_surgery <- data.frame(n_cataract = nrow(cx), n_operated = sum(!is.na(cx$surg_first)),
  pct_operated = pg_round(100 * sum(!is.na(cx$surg_first)) / nrow(cx), 1),
  median_days_dx_to_surg = round(q_type7(gap_dx[!is.na(cx$surg_first) & gap_dx >= 0], .5)))
# Diabetic-retinopathy detection proxy: among people with a diabetes code on any hospital claim,
# the share with a retinopathy code (H36 or E10.3-E14.3).
dm_hit <- or3(rx(up(aux$FKL15A), "^E1[0-4]"), rx(up(aux$FKL16), "^E1[0-4]"), rx(up(aux$SDX), "(^|[^A-Z])E1[0-4]")) %in% TRUE
dr_hit2 <- or3(rx(up(aux$FKL15A), "^H36"), rx(up(aux$FKL16), "^H36"), rx(up(aux$FKL16), "^E1[0-4]3"),
               rx(up(aux$SDX), "(^|[^A-Z])H36"), rx(up(aux$SDX), "E1[0-4]3")) %in% TRUE
dm_pid <- unique(aux$PSTV01[dm_hit]); dr_pid <- unique(aux$PSTV01[dr_hit2])
A$dr_screening <- data.frame(n_diabetics = length(dm_pid), n_with_dr = sum(dm_pid %in% dr_pid),
  pct_dr = ifelse(length(dm_pid) == 0, NA_real_, pg_round(100 * sum(dm_pid %in% dr_pid) / length(dm_pid), 1)))
# Endophthalmitis (H44.0) and infection of an ocular prosthesis (T85.7), overall and among surgery patients.
h440 <- or3(rx(up(ax$FKL15A), "^H440"), rx(up(ax$FKL16), "^H440")) %in% TRUE
t857 <- or3(rx(up(ax$FKL15A), "^T857"), rx(up(ax$FKL16), "^T857"), rx(up(ax$SDX), "T857")) %in% TRUE
surgpid <- unique(mh$pid[mh$surg %in% TRUE])
ec <- eye_claims[eye_claims$PSTV01 %in% surgpid, ]
compl <- or3(rx(up(ec$FKL15A), "^H440"), rx(up(ec$FKL16), "^H440"), rx(up(ec$FKL15A), "^T857"), rx(up(ec$SDX), "T857")) %in% TRUE
A$endophthalmitis <- data.frame(n_h440_claims = sum(h440), n_h440_pts = n_distinct(ax$PSTV01[h440]),
  n_t857_claims = sum(t857), n_complic_surg_pts = n_distinct(ec$PSTV01[compl]))

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- mh[mh$src == "FKTP", ] |> group_by(grank) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |>
  arrange(desc(wt)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB)) |> as.data.frame()
A$fktp_year <- mh[mh$src == "FKTP", ] |> group_by(yr) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> as.data.frame()
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = wsum(w), .groups = "drop") |>
  arrange(yr, lvl) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap")) |>
  as.data.frame()
inp <- mh[mh$lvl == "fkrtl_inp" & (mh$eye_strict %in% TRUE) & !is.na(mh$dis) & !is.na(mh$d), ]
inp$los <- as.numeric(inp$dis - inp$d); inp <- inp[inp$los >= 0 & inp$los <= 365, ]
A$los <- inp |> group_by(grank) |>
  summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5),
            q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |>
  arrange(grank) |> mutate(grp = factor(glab(grank), levels = RANK_LAB)) |> as.data.frame()
A$los_class <- inp |>
  mutate(kelas_rs = case_when(htype %in% c(1, 5, 9) ~ "RS Kelas A", htype %in% c(2, 6, 10) ~ "RS Kelas B",
                              htype %in% c(3, 7, 11) ~ "RS Kelas C", htype %in% c(4, 8, 12) ~ "RS Kelas D",
                              htype %in% 25 ~ "Klinik", TRUE ~ "RS Khusus/Lain")) |>
  group_by(kelas_rs) |> summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5), .groups = "drop") |>
  arrange(desc(n_inp)) |> as.data.frame()
A$setting_split <- fkrtl |> mutate(setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |>
  group_by(setting) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame()
A$ownership <- fkrtl |> mutate(owner = case_when(own %in% 9 ~ "Swasta", own %in% 1:8 ~ "Publik", TRUE ~ "Lainnya")) |>
  group_by(owner) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame()
A$emergency_year <- fkrtl |> group_by(yr) |>
  summarise(raw_igd = cnt(poli %in% c(7, 14)), tot_fkrtl = n(), wt_igd = wsum(w[poli %in% c(7, 14)]), .groups = "drop") |>
  mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1)) |> arrange(yr) |> as.data.frame()

## ---- PILLAR D: referral & connectivity -------------------------------------
# All hospital claims of every eye-disease patient (eye_claims), 2015-2024.
A$referral_rate_year <- eye_claims |> group_by(yr = as.integer(year)) |>
  summarise(pct_via_fktp = pg_round(100 * cnt(!is.na(FKP02) & btrim(FKP02) != "") / n(), 1), .groups = "drop") |>
  arrange(yr) |> as.data.frame()
ref28 <- eye_claims[!is.na(eye_claims$FKL28) & eye_claims$FKL28 != 98, ]
A$referrer_type <- ref28 |> group_by(code = as.integer(FKL28)) |> summarise(raw = n(), .groups = "drop") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1)) |> as.data.frame()
rg <- eye_claims[!is.na(eye_claims$FKL25) & eye_claims$FKL25 != 98, ]
A$referral_geo <- data.frame(
  same_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26),
  cross_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26),
  cross_prov = cnt(rg$FKL05 != rg$FKL25), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mg <- members[!is.na(members$PSTV09) & !is.na(members$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mg), same_prov = pg_round(100 * cnt(mg$PSTV09 == mg$PSTV13) / nrow(mg), 1),
                       same_kab = pg_round(100 * cnt(mg$PSTV10 == mg$PSTV14) / nrow(mg), 1))
A$mf_geo_prov <- mg |> mutate(prov = as.integer(PSTV09)) |> group_by(prov) |>
  summarise(members = n(), pct_same_kab = pg_round(100 * cnt(PSTV10 == PSTV14) / n(), 1), .groups = "drop") |>
  filter(members >= 50) |> as.data.frame()

## ---- PILLAR F: process / outcome / mortality -------------------------------
# In-hospital deaths (FKL14 = 3) by year: expected near zero for elective eye care.
A$mort_inhosp <- fkrtl[fkrtl$fkl14 %in% 3, ] |> group_by(yr) |> summarise(raw_deaths = n(), wt_deaths = wsum(w), .groups = "drop") |>
  arrange(yr) |> as.data.frame()
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
# In-hospital case-fatality of inpatient eye care (a procedural-safety signal).
ip <- mh[mh$lvl == "fkrtl_inp" & (mh$eye_strict %in% TRUE), ]
A$cfr_inp <- data.frame(n_inp = nrow(ip), n_death = cnt(ip$fkl14 == 3), cfr_pct = pg_round(100 * cnt(ip$fkl14 == 3) / nrow(ip), 3))
# Continuity: interval between successive eye FKRTL visits of a patient (follow-up proxy).
vg <- fkrtl[!is.na(fkrtl$d), c("pid", "d")]
vg <- vg[order(vg$pid, vg$d), ]
vg$gap <- as.numeric(ave(as.numeric(vg$d), vg$pid, FUN = function(x) c(NA, diff(x))))
vg <- vg[!is.na(vg$gap) & vg$gap > 0, ]
A$visit_gap <- data.frame(n_gaps = nrow(vg), median_gap = round(q_type7(vg$gap, .5)),
                          pct_gap_gt365 = pg_round(100 * sum(vg$gap > 365) / nrow(vg), 1))

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
A$n_eye_pts <- N_EYE
cm <- eye_claims[eye_claims$PSTV01 %in% mhpid, ]
cmx <- function(p) { hit <- or3(rx(toupper(cm$FKL15A), paste0("^", p)), rx(toupper(cm$SDX), paste0("(^|[^A-Z])", p))) %in% TRUE
                     n_distinct(cm$PSTV01[hit]) }
A$comorbid <- data.frame(dm = cmx("E1[0-4]"), ht = cmx("I1[0-5]"), ihd = cmx("I2[0-5]"), stroke = cmx("I6"),
                         hf = cmx("I50"), hyperlip = cmx("E78"), ckd = cmx("N1[789]"), tb = cmx("A1[5-9]")) |>
  tidyr::pivot_longer(everything(), names_to = "key", values_to = "n_pts") |>
  mutate(komorbid = recode(key, dm = "Diabetes (E10-14)", ht = "Hipertensi (I10-15)",
    ihd = "Penyakit Jantung Iskemik (I20-25)", stroke = "Stroke (I60-69)", hf = "Gagal Jantung (I50)",
    hyperlip = "Dislipidemia (E78)", ckd = "Penyakit Ginjal Kronik (N17-19)", tb = "Tuberkulosis (A15-19)"),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_EYE, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Number of cardiometabolic conditions per patient (DM, HT, IHD, HF, dyslipidaemia), tested on the raw
# (not upper-cased) fields as in the first engine. SQL: a patient whose claims are ALL empty on a condition
# has a missing total (NULL + n = NULL), and a missing total falls into the "3+" row.
cc_flag <- function(p) or3(rx(cm$FKL15A, paste0("^", p)), rx(cm$SDX, paste0("(^|[^A-Z])", p)))
cc <- data.frame(pid = cm$PSTV01)
for (p in c("E1[0-4]", "I1[0-5]", "I2[0-5]", "I50", "E78")) cc[[p]] <- cc_flag(p)
cc_max <- function(v, pid) { nn <- tapply(!is.na(v), pid, sum); an <- tapply(v %in% TRUE, pid, sum)
                             ifelse(nn == 0, NA, an > 0) }
mx <- sapply(c("E1[0-4]", "I1[0-5]", "I2[0-5]", "I50", "E78"), function(p) cc_max(cc[[p]], cc$pid))
ncc <- rowSums(mx)                                  # NA when any condition is missing for every claim of the patient
A$comorbid_count <- data.frame(n_komorbid = ifelse(!is.na(ncc) & ncc == 0, "0", ifelse(!is.na(ncc) & ncc == 1, "1",
                               ifelse(!is.na(ncc) & ncc == 2, "2", "3+")))) |> count(n_komorbid, name = "n_pts") |>
  arrange(n_komorbid) |> mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1)) |> as.data.frame()

## ---- PILLAR H: economics ----------------------------------------------------
## Edition 4 (8 Nov 2026): every cost figure is on the VERIFIED amount (FKL48). The cost block is the function cost_tables() in
## R/cost_verified.R, unchanged in its rules. It is first run on the CLAIMED amount (FKL47) and must give back the frozen
## engine tables of edition 3 exactly (the stop below); only then is the verified amount used. If the extract in data/ has no
## FKL48 (made before 8 Nov 2026) the claimed amount is used and COST_STATE says so, so that the report still renders.
source("R/cost_verified.R", local = TRUE)
COST_NAMES <- c("cost_year", "surg_cost_year", "cost_setting", "cbg_top", "surg_cost_per_ep", "pareto", "cost_total_bil", "surg_cost_total_bil")
frozen_cost <- readRDS(file.path(DATA, "frozen", "engine_cost_tables_2026-10-10.rds"))
cost47 <- cost_tables(fkrtl, mh, pt, "cost47")
COST_PARITY <- cost_parity(cost47, frozen_cost)
if (!all(COST_PARITY)) stop("The cost tables rebuilt on FKL47 do not equal the frozen engine tables: ",
                            paste(names(COST_PARITY)[!COST_PARITY], collapse = ", "))
A$ed3_cost <- frozen_cost                                  # edition 3, claimed amount: the 'old' side of the revision row
if (COST_AMOUNT == "cost48") {
  costv <- cost_tables(fkrtl, mh, pt, "cost48"); COST_STATE <- "verified"; COST_LABEL <- "verified amount (FKL48)"
} else {
  costv <- cost47;                                COST_STATE <- "claimed_raw"; COST_LABEL <- "claimed amount (FKL47)"
}
for (nm in COST_NAMES) A[[nm]] <- costv[[nm]]
COST_BY_YEAR <- cost_claimed_verified(fkrtl)               # Table H.0: claimed against verified spending by year (NULL without FKL48)
A$cost_meta <- list(state = COST_STATE, label = COST_LABEL, by_year = COST_BY_YEAR, parity = COST_PARITY)   # read by the report
rm(cost47, costv)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop)
## ===========================================================================
# general membership, from the grouped latest-record table (n = people, w = sum of weights)
g <- genm
isl <- function(p) case_when(p >= 11 & p <= 21 ~ "Sumatera", p >= 31 & p <= 36 ~ "Jawa", p >= 51 & p <= 53 ~ "Bali-Nusra",
  p >= 61 & p <= 65 ~ "Kalimantan", p >= 71 & p <= 76 ~ "Sulawesi", p >= 81 ~ "Maluku-Papua", TRUE ~ NA_character_)
gl <- bind_rows(
  g |> filter(sex %in% c(1, 2)) |> transmute(chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan"), w, n),
  g |> filter(age >= 0, age <= 110) |> transmute(chr = "Kelompok Usia",
    level = case_when(age < 18 ~ "<18", age < 40 ~ "18-39", age < 60 ~ "40-59", TRUE ~ ">=60"), w, n),
  g |> filter(seg %in% 1:5) |> transmute(chr = "Segmentasi (Membership)",
    level = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU"), w, n),
  g |> filter(kelas %in% 1:3) |> transmute(chr = "Kelas Rawat", level = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III"), w, n),
  g |> filter(!is.na(prov)) |> transmute(chr = "Pulau", level = isl(prov), w, n)) |>
  filter(!is.na(level))
gen <- gl |> group_by(chr, level) |> summarise(w = sum(w), n = sum(n), .groups = "drop") |>
  group_by(chr) |> mutate(pct = pg_round(100 * w / sum(w), 1)) |> ungroup() |> select(chr, level, pct, n)
A$genpop_dist <- gen |> rename(char = chr) |> as.data.frame()
gp_n <- data.frame(raw = sum(g$n), wt = pg_round(sum(g$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE)    |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE)  |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop
## ===========================================================================
A$genpop_prov <- g |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$genpop_seg  <- g |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, eye_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(eye_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
eye_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "eye_wt")
A$ses_gradient <- eye_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(eye_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
# Cataract-surgery served rate by segment (the high-cost, equity-sensitive service).
surg_seg <- pt |> filter(seg %in% 1:5, any_surg) |> count(seg, wt = w, name = "surg_wt")
A$ses_gradient_surg <- surg_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(surg_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
# Cataract-surgery served rate per province (surgery-access map).
surg_prov <- pt |> filter(any_surg) |> count(prov, wt = w, name = "surg_wt")
A$surg_rate_prov <- surg_prov |> left_join(prov_lu, by = "prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(surg_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(eye_wt = sum(eye_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(eye_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))

## ---- patient-level table last (after the island column and all derived columns) ------
A$pt <- pt
