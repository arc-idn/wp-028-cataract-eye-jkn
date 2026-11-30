# Step 10. Checks and sensitivity of the choices of the analysis: what is empty in the claims by year, the effect of the order of the diagnosis fields on the
# diagnostic group, the number of other diseases per patient when a patient without a usable value is not placed in the group of three or more, the denominator
# of the shares of other diseases, the claims on which the claimed and the verified amounts differ, the weighted patients operated in a year, the share of cataract
# patients operated when only the years with a surgery package are read, the age of the patients by diagnostic group, and the typed membership totals. The tables of
# the paper keep the choices of the earlier editions; the figures below size the effect of the other choices. Reads A, pt and CL (R/05_load.R, R/06_house.R);
# writes outputs/tables/check_*.csv.
CK <- list()
blank <- function(x) is.na(x) | trimws(x) == ""
ec <- CL$eye_claims                                     # all hospital claims of the patients, 2015 to 2024

# 1. Share of the hospital claims of the patients with an empty field, by year of the claim
CK$empty <- ec |> dplyr::group_by(Year = as.integer(year)) |>
  dplyr::summarise(`Claims in the sample` = dplyr::n(),
                   `Main diagnosis empty (%)` = round(100 * mean(blank(FKL15A)), 1),
                   `Package text a number (%)` = round(100 * mean(grepl("^[0-9]+$", trimws(FKL19A))), 1),
                   `Referral number empty (%)` = round(100 * mean(blank(FKP02)), 1), .groups = "drop") |> as.data.frame()

# 2. Order of the diagnosis fields: the diagnostic group of a hospital contact is read from the first non-empty of FKL15A, FKL17A, FKL16, FKL18 and SDX (the order of
#    the earlier editions); the order of the national standard is FKL15A, FKL16, FKL17A, FKL18 and SDX. The table gives the weighted patients of each group under both.
sel <- CL$sel; mh <- CL$mh
alt_code <- dplyr::coalesce(CL$nc(sel$FKL15A), CL$nc(sel$FKL16), CL$nc(sel$FKL17A), CL$nc(sel$FKL18), CL$sdx_code(sel$SDX),
                            ifelse(CL$dr_hit(sel) %in% TRUE, "H36", NA_character_))
alt_rank <- CL$grank_of(alt_code)
mh_alt <- mh; mh_alt$grank[mh_alt$src == "FKRTL"] <- alt_rank
pa <- mh_alt |> dplyr::group_by(pid) |> dplyr::summarise(w = CL$mxn(w), r = min(grank), .groups = "drop")
pa$grp <- factor(CL$glab(pa$r), levels = CL$RANK_LAB)
alt_tab <- pa |> dplyr::group_by(grp) |> dplyr::summarise(alt_wt = sum(w), .groups = "drop")
alt_tab$grp <- as.character(.relab(as.character(alt_tab$grp)))
CK$dxorder <- data.frame(`Diagnostic group` = as.character(A$strata_patient$grp), `Weighted patients, order of the earlier editions` = A$strata_patient$weighted,
                         `Weighted patients, order of the national standard` = alt_tab$alt_wt[match(as.character(A$strata_patient$grp), alt_tab$grp)], check.names = FALSE)
CK$dxorder_nchg <- sum(CL$grank_of(CL$eye_dx_code(sel)) != alt_rank, na.rm = TRUE)          # hospital contacts whose group changes
CK$dxorder_pchg <- sum(CK$dxorder[[3]] - CK$dxorder[[2]] != 0, na.rm = TRUE)
CK$dxorder_maxrel <- 100 * max(abs(CK$dxorder[[3]] - CK$dxorder[[2]]) / CK$dxorder[[2]])

# 3. Number of other cardiometabolic conditions per patient: a patient whose claims are all empty on a field has a missing total in the table as printed, and a
#    missing total falls in the row "3+". The corrected count reads a missing value as "not recorded".
cm <- CL$cm; cc <- CL$cc
conds <- c("E1[0-4]", "I1[0-5]", "I2[0-5]", "I50", "E78")
anyc <- sapply(conds, function(p) tapply(cc[[p]] %in% TRUE, cc$pid, any))
ncc2 <- rowSums(anyc)
fixed <- data.frame(n_komorbid = ifelse(ncc2 == 0, "0", ifelse(ncc2 == 1, "1", ifelse(ncc2 == 2, "2", "3+")))) |>
  dplyr::count(n_komorbid, name = "n_pts") |> dplyr::arrange(n_komorbid) |> dplyr::mutate(pct = round(100 * n_pts / sum(n_pts), 1))
CK$comorb_count <- data.frame(`Conditions per patient` = fixed$n_komorbid,
  `Patients, as counted in the results` = A$comorbid_count$n_pts[match(fixed$n_komorbid, A$comorbid_count$n_komorbid)],
  `Share, as counted in the results (%)` = A$comorbid_count$pct[match(fixed$n_komorbid, A$comorbid_count$n_komorbid)],
  `Patients, missing read as not recorded` = fixed$n_pts, `Share, missing read as not recorded (%)` = fixed$pct, check.names = FALSE)

# 4. Shares of other diseases: all patients (as printed, including the patients seen only in primary care, who have no hospital claim) and the hospital patients only
hp <- sum(pt$any_fkrtl); ap <- nrow(pt)
CK$comorb <- A$comorbid |> dplyr::transmute(`Other disease` = komorbid, Patients = n_pts,
  `% of all patients` = round(100 * n_pts / ap, 1), `% of hospital patients` = round(100 * n_pts / hp, 1))

# 5. Hospital contacts on which the claimed and the verified amounts differ
d47 <- !is.na(sel$FKL47) & !is.na(sel$FKL48) & sel$FKL47 != sel$FKL48
CK$fkl <- list(n_diff = sum(d47), n_claims = nrow(sel), diff_idr = sum(sel$FKL47[d47] - sel$FKL48[d47]))

# 6. Weighted patients operated in a year: the table of the earlier editions summed the weight over the episodes, the corrected figure counts each patient once
CK$wtpts <- data.frame(Year = A$surg_vol_year$yr, `Operations (sample)` = A$surg_vol_year$raw_episodes, `Patients (sample)` = A$surg_vol_year$raw_pts,
                       `Weighted operations` = A$surg_vol_year$wt_episodes, `Weighted patients, summed over operations` = A$surg_vol_year$wt_episodes,
                       `Weighted patients, each patient counted once` = A$surg_vol_year$wt_pts, check.names = FALSE)

# 7. Share of cataract patients operated, reading only patients whose first cataract contact falls in 2017 or later, when the surgery package can be identified
cat_f <- mh[mh$grank %in% c(1, 2) & !is.na(mh$d), ] |> dplyr::group_by(pid) |> dplyr::summarise(cat_first = min(d), .groups = "drop")
surg_f <- mh[mh$surg %in% TRUE & !is.na(mh$d), ] |> dplyr::group_by(pid) |> dplyr::summarise(surg_first = min(d), .groups = "drop")
cx <- dplyr::left_join(cat_f, surg_f, by = "pid"); cx$yr0 <- as.integer(format(cx$cat_first, "%Y"))
cx17 <- cx[cx$yr0 >= 2017, ]
CK$operated <- data.frame(Scope = c("All patients with a cataract code", "Patients whose first cataract code falls in 2017 or later"),
                          `Patients in the sample` = c(nrow(cx), nrow(cx17)), `Operated (sample)` = c(sum(!is.na(cx$surg_first)), sum(!is.na(cx17$surg_first))),
                          `Operated (%)` = round(100 * c(mean(!is.na(cx$surg_first)), mean(!is.na(cx17$surg_first))), 1), check.names = FALSE)

# 8. Age of the patients by diagnostic group (weighted): the share aged 60 years or more, in the cataract groups and in the other groups
pg <- pt[!is.na(pt$age_kat), ]
pg$grp2 <- ifelse(pg$grp %in% c("Senile Cataract (H25)", "Other Cataract (H26/H28)"), "Cataract (H25, H26, H28)", "Other eye diseases")
CK$age <- pg |> dplyr::group_by(`Diagnostic group` = grp2) |>
  dplyr::summarise(`Patients with an age (sample)` = dplyr::n(), `Under 18 years (%)` = round(100 * sum(w[age_kat == "<18"]) / sum(w), 1),
                   `18 to 59 years (%)` = round(100 * sum(w[age_kat %in% c("18-39", "40-59")]) / sum(w), 1),
                   `60 years and over (%)` = round(100 * sum(w[age_kat == ">=60"]) / sum(w), 1), .groups = "drop") |> as.data.frame()

# 9. The typed membership totals against the weighted membership file of the sample, and the patients without a province
wmem <- sum(CL$genm$w)
CK$denom <- data.frame(Measure = c("Members of the sample (count)", "Weighted membership file (millions)", "Total typed for 2024 (millions)"),
                       Value = c(sum(CL$genm$n), wmem / 1e6, jkn24 / 1e6))
CK$prov <- list(n_na = sum(is.na(pt$prov)), n_unknown = sum(pt$prov %in% c(99, 98)))

# 10. Spending by diagnostic group of the contact is not split here; the claimed and the verified amounts by year are in the Results (Table of the cost chapter)
for (n in c("empty", "dxorder", "comorb_count", "comorb", "wtpts", "operated", "age", "denom"))
  utils::write.csv(CK[[n]], file.path(OUT_DIR, "tables", paste0("check_", n, ".csv")), row.names = FALSE)
