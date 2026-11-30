# Step 6. House look of the exhibits: the chart colours of the paper (the colours of the earlier editions, kept), the English labels of the data categories
# (EN_LAB: the labels of the earlier editions and of the companion workbook, applied to the tables A and pt), the display labels of the page (DISP: the same
# categories in the wording of the paper, used by dl() in the chunks that draw an exhibit), the chart theme with black x and y axes and no title (the title, unit,
# limit and source of each exhibit are written in its caption), number formats and the helper that keeps the numbers behind every exhibit. Reads R/arc_style.R
# (through R/04_setup.R) and the list A of R/05_load.R; writes nothing by itself.

# ---- colours: the colours of the earlier editions; text that names a colour matches these values -------------------------------
NAVY<-"#1E3A5F"; BLUE<-"#7FA8C9"; RED<-"#8f3b17"; AMBER<-"#C9A04F"
TEAL<-"#3d7f86"; GREY<-"#6b7280"; GREEN<-"#5b8a5a"; PURPLE<-"#6b5b95"; ORANGE<-"#c06a3d"
COLS7 <- c(NAVY,BLUE,TEAL,AMBER,RED,PURPLE,GREY)

# ---- labels of the earlier editions and of the companion workbook (the data keep these category names) ---------------------------
EN_LAB <- c(
  "Katarak Senilis (H25)"="Senile Cataract (H25)",
  "Katarak Lain (H26/H28)"="Other Cataract (H26/H28)",
  "Glaukoma (H40)"="Glaucoma (H40)",
  "Retinopati Diabetik (H36)"="Diabetic Retinopathy (H36)",
  "Kelainan Refraksi (H52)"="Refractive Error (H52)",
  "Ablasio Retina (H33)"="Retinal Detachment (H33)",
  "Penyakit Mata Lain (H lain)"="Other Eye Disease (other H)",
  "Ringan/standar"="Standard","Sedang"="Moderate","Berat (kompleks)"="Complex",
  "1 (satu mata)"="1 (one eye)","2 (mata kedua)"="2 (second eye)","3 episode"="3 episodes","4+ episode"="4+ episodes",
  "Operasi katarak (day-case/RJ)"="Cataract surgery (day-case/OP)",
  "Operasi katarak (rawat inap)"="Cataract surgery (inpatient)",
  "Rawat inap mata (non-operasi)"="Eye inpatient (non-surgical)",
  "Rawat jalan mata (non-operasi)"="Eye outpatient (non-surgical)",
  "Hipertensi (I10-15)"="Hypertension (I10-15)", "Hipertensi (I10-15)"="Hypertension (I10-15)",
  "Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Stroke (I60-69)"="Stroke (I60-69)","Gagal Jantung (I50)"="Heart Failure (I50)",
  "Dislipidemia (E78)"="Dyslipidaemia (E78)","Penyakit Ginjal Kronik (N17-19)"="Chronic Kidney Disease (N17-19)",
  "Tuberkulosis (A15-19)"="Tuberculosis (A15-19)",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic","Dokter Umum"="General Practitioner",
  "Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government","Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab","komorbid","perujuk","island","sex_lab","kelas_lab","char",
                 "surgtier","n_surgeries","kelas_rs")
.relab <- function(x){
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x
  } else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x
  } else x }
.relab_df <- function(d){ if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A_RAW_ED3 <- A$ed3_cost                              # the edition 3 cost tables keep their Indonesian category names for the comparison of Appendix A.1
A <- lapply(A, .relab_df); A$pt <- .relab_df(A$pt)
pt <- A$pt

# ---- display labels of the page (the wording of the paper; the workbook keeps the labels above) --------------------------------
DISP <- c(
  "Senile Cataract (H25)"="Senile cataract (H25)", "Other Cataract (H26/H28)"="Other cataract (H26/H28)", "Glaucoma (H40)"="Glaucoma (H40)",
  "Diabetic Retinopathy (H36)"="Diabetic retinopathy (H36)", "Refractive Error (H52)"="Refractive error (H52)",
  "Retinal Detachment (H33)"="Retinal detachment (H33)", "Other Eye Disease (other H)"="Other eye disease (other H codes)",
  "Standard"="Standard tier", "Moderate"="Moderate tier", "Complex"="Complex tier",
  "1 (one eye)"="One operation", "2 (second eye)"="Two operations", "3 episodes"="Three operations", "4+ episodes"="Four or more operations",
  "Cataract surgery (day-case/OP)"="Cataract surgery, day case", "Cataract surgery (inpatient)"="Cataract surgery, inpatient",
  "Eye inpatient (non-surgical)"="Eye inpatient care, no surgery", "Eye outpatient (non-surgical)"="Eye outpatient care, no surgery",
  "Hypertension (I10-15)"="Hypertension (I10-15)", "Ischaemic Heart Disease (I20-25)"="Ischaemic heart disease (I20-25)",
  "Heart Failure (I50)"="Heart failure (I50)", "Dyslipidaemia (E78)"="Dyslipidaemia (E78)",
  "Chronic Kidney Disease (N17-19)"="Chronic kidney disease (N17-19)", "Tuberculosis (A15-19)"="Tuberculosis (A15-19)",
  "FKTP only"="Primary care only", "FKRTL only"="Hospital only", "FKTP + FKRTL"="Primary care and hospital",
  "FKTP (Primary)"="Primary care", "FKRTL Outpatient"="Hospital outpatient", "FKRTL Inpatient"="Hospital inpatient",
  "Outpatient (RJTL)"="Hospital outpatient", "Inpatient (RITL)"="Hospital inpatient",
  "PBI (subsidised)"="Subsidised (PBI)", "PBPU (Self-paying)"="Informal self-paying (PBPU)", "PPU"="Formal-sector employee (PPU)",
  "Non-worker"="Non-worker", "PBI APBN"="PBI central-subsidised", "PBI APBD"="PBI regional-subsidised", "Non-PBI"="Not subsidised",
  "Class I"="Ward class I", "Class II"="Ward class II", "Class III"="Ward class III",
  "Hospital Class A"="Hospital class A", "Hospital Class B"="Hospital class B", "Hospital Class C"="Hospital class C",
  "Hospital Class D"="Hospital class D", "Special/Other Hospital"="Special or other hospital",
  "Primary Clinic"="Primary clinic", "General Practitioner"="General practitioner", "Main Clinic"="Main clinic",
  "Bali-Nusra"="Bali and Nusa Tenggara", "Maluku-Papua"="Maluku and Papua",
  "<18"="Under 18 years", "18-39"="18 to 39 years", "40-59"="40 to 59 years", ">=60"="60 years and over",
  "Sex"="Sex", "Age Group"="Age group", "Membership Segment"="Membership segment", "Ward Class"="Ward class", "Island"="Island",
  "Diagnostic Group"="Diagnostic group")
# dl(): display label; keeps a label that has no entry in DISP and replaces any en or em dash by a hyphen
dl <- function(x, map = DISP) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(map); lv[hit] <- unname(map[lv[hit]]); lv <- gsub("[\u2013\u2014]", "-", lv); levels(x) <- lv; return(x) }
  x <- as.character(x); hit <- !is.na(x) & x %in% names(map); x[hit] <- unname(map[x[hit]]); gsub("[\u2013\u2014]", "-", x)
}

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all -----------------------------
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
fmt <- function(x) formatC(round(x), format="d", big.mark=",")
yrx <- function() scale_x_continuous(breaks=2015:2024, labels=function(x) paste0("'",substr(x,3,4)))

# gtab(): a table of the paper as a gt table in the house style; numeric columns are written with a thousands separator and `dec` decimals
gtab <- function(df, dec = 0, ...) {
  df <- as.data.frame(df, check.names = FALSE)
  g <- gt::gt(df, ...)
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(num), decimals = dec, use_seps = TRUE)
  g |> gt::sub_missing(columns = tidyselect::everything(), missing_text = "-") |> gfmt()
}

# ---- companion tables: addXL keeps the numbers behind an exhibit for the workbook (the sheet names of the earlier editions) -------
XL <- list()
addXL <- function(name, df){ XL[[name]] <<- as.data.frame(df); invisible(df) }

# Members of the national scheme in each year, the totals used by the earlier editions to turn weighted patients into a rate per 100,000 members and the cataract
# surgical rate per million members; the source file of these totals (national social security council, DJSN) is not in the folder.
denom <- tibble::tibble(yr=2015:2024,
  jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6)
jkn24 <- denom$jkn[denom$yr==2024]
per100k <- function(wt, yr){ d <- denom$jkn[match(yr, denom$yr)]; round(wt/d*1e5,0) }
