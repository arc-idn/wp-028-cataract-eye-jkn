# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/cataract_eye_tables_EN.xlsx, one sheet for each exhibit, in the order of
# the workbook of the earlier editions) and one csv for each sheet in outputs/tables/. Reads the list XL filled by addXL() in the chunks of the paper; writes the
# workbook and the csv files. The slide deck of the analysis folder reads the workbook by sheet name, so the names and the order stay as they were.
SHEET_ORDER <- c("F1_cohort_flow", "Table1_characteristics", "A1_served_prev_per100k", "A2_stable_cohort", "A2_diagnostic_subgroups", "A3_age_sex", "A4_geo_island",
  "A4_geo_prov", "A5_cataract_surgical_rate", "A5_surgery_volume", "A6_second_eye", "A7_daycase_share", "A8_dx_to_surgery", "B2_coverage", "B1_fktp_dx", "C1_setting",
  "C2_surg_los", "C2_los_class", "C3_ownership", "D1_referral_rate", "D2_referrer", "D3_referral_geo", "E1_member_facility", "E2_out_of_district", "F1_dr_screening",
  "F2_complications", "F3_mortality", "F4_continuity", "G1_comorbidity", "G2_comorbid_count", "H1_cost_year", "H5_cost_per_episode", "H0_claimed_verified",
  "H2_cost_setting", "H3_pareto", "H4_cbg_top", "I1_representation_index", "I2_served_rate_prov", "I3_ses_gradient_eye", "I3_ses_gradient_surgery",
  "I5_formal_equity", "I4_surgery_deserts")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, paste0("cataract_eye_tables_", LANG, ".xlsx")))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
