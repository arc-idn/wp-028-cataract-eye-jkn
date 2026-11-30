# Step 11. Register of every number quoted in the text of the paper: each number is computed from the objects of the analysis (A, pt, CL, CK and the objects of
# R/08_equity.R) and registered once with num(key, value, text); the text of the paper prints N$key$text. A key that is read before it is registered stops the
# render. Figures from the literature are registered with the source in the comment. Reads the objects above; writes nothing (R/07_text_helpers.R writes the register).
rn <- function(key, v, d = 0) num(key, v, f(v, d))                 # a count or a number with d decimals
rp <- function(key, v, d = 1) num(key, v, pct(v, d))               # a per cent (v already in per cent)
and_list <- function(x) if (length(x) < 2) x else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
at_yr <- function(d, col, y) d[[col]][d$yr == y]

# ---- figures from the literature (the figure is the figure of the source named in the comment) -------------------------------------
num("st_cat", 15.2, "15.2 million")                          # Steinmetz 2021: cataract the leading cause of blindness in adults 50 years and older in 2020, 15.2 million cases
num("st_glc", 3.6, "3.6 million")                            # Steinmetz 2021: glaucoma 3.6 million cases
num("rif_prev", 3.0, "3.0%")                                 # Rif'ati 2021: national prevalence of blindness 3.0% (people aged 50 years and older, 15 provinces, 2013 to 2017)
num("rif_lo", 71.7, "71.7%"); num("rif_hi", 95.5, "95.5%")   # Rif'ati 2021: untreated cataract the commonest cause of blindness in all provinces, range 71.7% to 95.5%
num("csr_ref", 3000, "3,000")                                # Hashemi 2015: minimum cataract surgical rate of 3,000 per million in the VISION 2020 context
num("yau_dr", 34.6, "34.6%")                                 # Yau 2012: any diabetic retinopathy in 34.6% of people with diabetes (35 population-based studies)
num("teo_dr", 22.27, "22.27%")                               # Teo 2021: global prevalence of diabetic retinopathy among people with diabetes 22.27% (59 studies)
num("chen_diab", 0.261, "0.261%"); num("chen_nodiab", 0.242, "0.242%")   # Chen 2025: endophthalmitis after cataract surgery, 0.261% with and 0.242% without diabetes

# ---- cohort and data ---------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_members", A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], f(A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], 0))
wmem <- sum(CL$genm$w)
rn("w_members", wmem / 1e6, 1)
num("djsn15", denom$jkn[1] / 1e6, f(denom$jkn[1] / 1e6, 2)); num("djsn24", jkn24 / 1e6, f(jkn24 / 1e6, 2))
rp("w_excess", 100 * (wmem / jkn24 - 1), 1)
rn("n_pat", nrow(pt)); rn("wt_pat", sum(pt$w))
rn("n_hosp_pts", sum(pt$any_fkrtl)); rn("n_fktp_pts", sum(pt$any_fktp))
rn("n_both_pts", sum(pt$any_fktp & pt$any_fkrtl)); rn("n_fktp_only", sum(pt$any_fktp & !pt$any_fkrtl))
rn("n_anyfkrtl", cf$any_fkrtl_claim); rn("n_eye_dx_pts", cf$eye_dx_pts); rn("n_surg_pts", cf$surg_pts)
rp("surg_pt_pct", 100 * cf$surg_pts / cf$analytic_cohort, 1)
rn("n_eyeclaims", nrow(CL$eye_claims)); rn("n_fkrtl_contacts", sum(CL$mh$src == "FKRTL")); rn("n_fktp_contacts", sum(CL$mh$src == "FKTP"))
rn("z010", A$excluded_codes$z010_eye_exam_pts); rn("z961", A$excluded_codes$z961_pseudophakia_pts)
cvg <- A$coverage; cv_pct <- function(lab) cvg$pct[cvg$grpc == lab]
rp("cov_hosp", cv_pct("FKRTL only")); rp("cov_fktp", cv_pct("FKTP only")); rp("cov_both", cv_pct("FKTP + FKRTL")); rp("cov_hosp_any", 100 - cv_pct("FKTP only"))
ce <- CK$empty; cek <- function(col, yr) ce[[col]][ce$Year == yr]
rp("empty17", cek("Main diagnosis empty (%)", 2017)); rp("empty18", cek("Main diagnosis empty (%)", 2018))
rp("ref_empty17", cek("Referral number empty (%)", 2017)); rp("ref_empty18", cek("Referral number empty (%)", 2018)); rp("ref_empty24", cek("Referral number empty (%)", 2024))
rn("fkl_ndiff", CK$fkl$n_diff)
cbyr <- COST_BY_YEAR
rel47 <- 100 * abs(sum(cbyr[[4]]) - sum(cbyr[[5]])) / sum(cbyr[[4]])
up2 <- function(x) ceiling(x * 100) / 100                                         # upper bound at two decimals
num("fkl_pct", rel47, pct(up2(rel47), 2))                                          # difference of the weighted totals over the ten years, as an upper bound
old <- A_RAW_ED3; nc <- A$cost_year; os <- old$surg_cost_year; ns <- A$surg_cost_year; oc <- old$cost_year; oe <- old$surg_cost_per_ep; ne <- A$surg_cost_per_ep
relf <- function(o, n) max(abs(n - o) / pmax(abs(o), 1), na.rm = TRUE)
mrel <- 100 * max(relf(oc$total_bil_idr, nc$total_bil_idr), relf(oc$mean_cost, nc$mean_cost), relf(oc$median_cost, nc$median_cost), relf(os$all_eye_bil, ns$all_eye_bil),
                  relf(os$surg_bil[!is.na(os$surg_bil)], ns$surg_bil[!is.na(ns$surg_bil)]), relf(oe$mean_cost_per_ep, ne$mean_cost_per_ep),
                  relf(old$cost_setting$total_bil_idr, A$cost_setting$total_bil_idr[match(.relab(old$cost_setting$kategori), A$cost_setting$kategori)]))
num("cost_maxchg", mrel, if (mrel < 0.01) "0.01%" else pct(mrel, 2))
rn("n_prov_na", sum(is.na(pt$prov))); rn("n_age_na", sum(is.na(pt$age_kat)))
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))   # entries of the reference list

# ---- groups and trend (RQ1) ---------------------------------------------------------------------------------------------------
sp1 <- A$strata_patient; g1 <- function(lab) sp1$pct_w[sp1$grp == lab]
rp("grp_other", g1("Other Eye Disease (other H)")); rp("grp_refr", g1("Refractive Error (H52)"))
rp("grp_other_refr", g1("Other Eye Disease (other H)") + g1("Refractive Error (H52)"))
rp("grp_h25", g1("Senile Cataract (H25)")); rp("grp_h26", g1("Other Cataract (H26/H28)")); rp("grp_cat", g1("Senile Cataract (H25)") + g1("Other Cataract (H26/H28)"))
rp("grp_glc", g1("Glaucoma (H40)")); rp("grp_dr", g1("Diabetic Retinopathy (H36)")); rp("grp_rd", g1("Retinal Detachment (H33)"))
py <- A$prev_year_total
for (yy in c(15, 16, 17, 19, 20, 21, 22, 24)) rn(paste0("y", yy), at_yr(py, "wt_pts", 2000 + yy))
rn("ymax", max(py$wt_pts)); rn("raw15", at_yr(py, "raw_pts", 2015)); rn("raw24", at_yr(py, "raw_pts", 2024))
rn("rate15", per100k(at_yr(py, "wt_pts", 2015), 2015)); rn("rate24", per100k(at_yr(py, "wt_pts", 2024), 2024))
rp("mem_rise", 100 * (jkn24 / denom$jkn[1] - 1), 1); rp("pat_rise", 100 * (at_yr(py, "wt_pts", 2024) / at_yr(py, "wt_pts", 2015) - 1), 1)
stb <- A$stable_prev
rn("stable_n", A$stable_n); rn("st17", at_yr(stb, "wt_pts", 2017)); rn("st22", at_yr(stb, "wt_pts", 2022))
sh <- 100 * stb$raw_pts[stb$yr %in% 2017:2022] / A$stable_n
rp("st_lo", min(sh), 1); rp("st_hi", max(sh), 1)

# ---- profile (RQ2) ------------------------------------------------------------------------------------------------------------
t1 <- A$table1
t1v <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
rp("t1_fem", t1v("Sex", "Female", "Overall")); rp("t1_fem_gp", t1v("Sex", "Female", "GeneralPop"))
rp("t1_a4059", t1v("Age Group", "40-59", "Overall")); rp("t1_a4059_gp", t1v("Age Group", "40-59", "GeneralPop"))
rp("t1_a1839", t1v("Age Group", "18-39", "Overall")); rp("t1_a1839_gp", t1v("Age Group", "18-39", "GeneralPop"))
rp("t1_a60", t1v("Age Group", ">=60", "Overall")); rp("t1_a60_gp", t1v("Age Group", ">=60", "GeneralPop"))
rp("t1_a60_fkrtl", t1v("Age Group", ">=60", "FKRTL")); rp("t1_a60_fktp", t1v("Age Group", ">=60", "FKTP"))
rp("t1_ppu", t1v("Membership Segment", "PPU", "Overall")); rp("t1_ppu_gp", t1v("Membership Segment", "PPU", "GeneralPop"))
rp("t1_k3", t1v("Ward Class", "Class III", "Overall")); rp("t1_k3_gp", t1v("Ward Class", "Class III", "GeneralPop"))
rv <- A$repr_index; riv <- function(ch, lv) rv$repr[rv$char == ch & rv$level == lv]
rn("ri_fem", riv("Sex", "Female"), 2); rn("ri_ppu", riv("Membership Segment", "PPU"), 2); rn("ri_pbpu", riv("Membership Segment", "PBPU (Self-paying)"), 2)
rn("ri_apbn", riv("Membership Segment", "PBI APBN"), 2); rn("ri_apbd", riv("Membership Segment", "PBI APBD"), 2)
rn("ri_k1", riv("Ward Class", "Class I"), 2); rn("ri_k2", riv("Ward Class", "Class II"), 2)
rn("ri_mp", riv("Island", "Maluku-Papua"), 2); rn("ri_bn", riv("Island", "Bali-Nusra"), 2)
ak <- CK$age; akv <- function(g, col) ak[[col]][ak[[1]] == g]
rp("age_cat60", akv("Cataract (H25, H26, H28)", "60 years and over (%)")); rp("age_cat_u18", akv("Cataract (H25, H26, H28)", "Under 18 years (%)"))
rp("age_oth60", akv("Other eye diseases", "60 years and over (%)")); rp("age_oth_u18", akv("Other eye diseases", "Under 18 years (%)"))
pa <- pt[!is.na(pt$age_kat) & pt$sex_lab %in% c("Male", "Female") & pt$age_kat == "18-39", ]
rp("pyr_f1839", 100 * sum(pa$w[pa$sex_lab == "Female"]) / sum(pa$w), 1)

# ---- geography (RQ3) ----------------------------------------------------------------------------------------------------------
gi <- A$geo_island; gii <- function(lab) gi$pct[gi$island == lab]
rp("isl_java", gii("Java")); rp("isl_sum", gii("Sumatra")); rp("isl_mp", gii("Maluku-Papua")); rp("isl_top3", gii("Java") + gii("Sumatra") + gii("Sulawesi"))
rp("isl_mp_gp", t1v("Island", "Maluku-Papua", "GeneralPop"))
gp <- A$geo_prov; gpp <- function(nm) gp$pct[gp$prov_name == nm]
rp("prov_top3", gpp("Jawa Barat") + gpp("Jawa Tengah") + gpp("Jawa Timur")); rp("prov_jkt", gpp("DKI Jakarta")); rp("prov_unk", sum(gp$pct[gp$prov_name == "Tidak diketahui"]))
rp("gen_unk_pct", 100 * sum(A$served_rate_prov$genpop_wt[A$served_rate_prov$prov_name == "Tidak diketahui"]) / sum(A$served_rate_prov$genpop_wt), 1)
rn("mf_tot", A$mf_geo$tot); rp("mf_prov", A$mf_geo$same_prov); rp("mf_kab", A$mf_geo$same_kab)
rp("mf_jkt", A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31])

# ---- cataract surgery (RQ4) ---------------------------------------------------------------------------------------------------
sv <- A$surg_vol_year
csr_of <- function(y) round(at_yr(sv, "wt_episodes", y) / denom$jkn[match(y, denom$yr)] * 1e6)
rn("sv17", at_yr(sv, "wt_episodes", 2017)); rn("sv20", at_yr(sv, "wt_episodes", 2020)); rn("sv24", at_yr(sv, "wt_episodes", 2024)); rn("sv_raw24", at_yr(sv, "raw_episodes", 2024))
rn("csr17", csr_of(2017)); rn("csr24", csr_of(2024)); rn("csr24_gap", 3000 - csr_of(2024))
rp("bilat_pct", A$second_eye_summary$pct_bilateral)
se <- A$second_eye
rn("n_one", se$n_patients[se$ord == 1]); rn("n_two", se$n_patients[se$ord == 2]); rn("n_more", sum(se$n_patients[se$ord >= 3]))
dcy <- A$daycase_year
rp("dc17", at_yr(dcy, "pct_daycase", 2017)); rp("dc24", at_yr(dcy, "pct_daycase", 2024))
rp("tier_std", A$surg_tier$pct[A$surg_tier$surgtier == "Standard"])
ds <- A$dx_to_surgery
rn("dx_n_cat", ds$n_cataract); rp("dx_pct", ds$pct_operated); rn("dx_med", ds$median_days_dx_to_surg)
rp("op_all_pct", CK$operated[[4]][1]); rp("op17_pct", CK$operated[[4]][2])
rn("los_n", A$surg_los$n_inp); rn("los_med", A$surg_los$median_los); rn("los_mean", A$surg_los$mean_los, 1); rn("los_p90", A$surg_los$p90_los)

# ---- delivery of care (RQ5) ---------------------------------------------------------------------------------------------------
fk <- A$fktp_dx; fkw <- function(lab) 100 * fk$wt[fk$grp == lab] / sum(fk$wt)
rp("fk_other", fkw("Other Eye Disease (other H)")); rp("fk_refr", fkw("Refractive Error (H52)")); rp("fk_h25", fkw("Senile Cataract (H25)"))
st <- A$setting_split
rp("set_out", 100 * st$wt[st$setting == "Outpatient (RJTL)"] / sum(st$wt))
rn("set_out_raw", st$raw[st$setting == "Outpatient (RJTL)"]); rn("set_in_raw", st$raw[st$setting == "Inpatient (RITL)"])
ow <- A$ownership
rp("own_priv", 100 * ow$wt[ow$owner == "Private"] / sum(ow$wt)); rn("own_priv_raw", ow$raw[ow$owner == "Private"]); rn("own_pub_raw", ow$raw[ow$owner == "Public"])
lcl <- A$los_class
rn("los_a", lcl$mean_los[lcl$kelas_rs == "Hospital Class A"], 1); rn("los_d", lcl$mean_los[lcl$kelas_rs == "Hospital Class D"], 1)
rr <- A$referral_rate_year; rr2 <- rr[rr$yr >= 2018 & rr$yr <= 2023, ]; rr3 <- rr[rr$yr >= 2021 & rr$yr <= 2023, ]
rp("ref18", at_yr(rr, "pct_via_fktp", 2018)); rp("ref20", at_yr(rr, "pct_via_fktp", 2020))
rp("ref_lo", min(rr2$pct_via_fktp)); rp("ref_hi", max(rr2$pct_via_fktp)); rp("ref_lo2", min(rr3$pct_via_fktp)); rp("ref_hi2", max(rr3$pct_via_fktp))
rt <- A$referrer_type; rtp <- function(lab) rt$pct[rt$perujuk == lab][1]
rp("rf_pc", rtp("Primary Clinic")); rp("rf_pus", rtp("Puskesmas")); rp("rf_hosp", rtp("Hospital")); rp("rf_gp", rtp("General Practitioner"))
rg <- A$referral_geo
rp("rg_same", 100 * rg$same_kab / rg$tot); rp("rg_cross", 100 * rg$cross_kab / rg$tot); rp("rg_prov", 100 * rg$cross_prov / rg$tot)

# ---- quality markers and other diseases (RQ6) ---------------------------------------------------------------------------------
dr <- A$dr_screening
rn("dr_n", dr$n_diabetics); rn("dr_with", dr$n_with_dr); rp("dr_pct", dr$pct_dr)
ed <- A$endophthalmitis
rn("h440_pts", ed$n_h440_pts); rn("t857_claims", ed$n_t857_claims); rn("compl_surg", ed$n_complic_surg_pts); rp("compl_pct", 100 * ed$n_complic_surg_pts / cf$surg_pts, 2)
mo <- A$mort_overall
rn("deaths", mo$deaths_pstv18); rp("death_pct", mo$crude_pct, 2); rn("cfr_n", A$cfr_inp$n_death); rn("cfr_inp", A$cfr_inp$n_inp); rp("cfr", A$cfr_inp$cfr_pct, 2)
rn("gap_med", A$visit_gap$median_gap); rp("gap_365", A$visit_gap$pct_gap_gt365); rn("gap_n", A$visit_gap$n_gaps)
cmb <- A$comorbid; cmp <- function(lab) cmb$pct[cmb$komorbid == lab]
rp("cm_ht", cmp("Hypertension (I10-15)")); rp("cm_dm", cmp("Diabetes (E10-14)")); rp("cm_ihd", cmp("Ischaemic Heart Disease (I20-25)")); rp("cm_lip", cmp("Dyslipidaemia (E78)"))
rp("cm_hf", cmp("Heart Failure (I50)")); rp("cm_str", cmp("Stroke (I60-69)")); rp("cm_ckd", cmp("Chronic Kidney Disease (N17-19)")); rp("cm_tb", cmp("Tuberculosis (A15-19)"))
cmh <- CK$comorb; cmhp <- function(lab) cmh[[4]][cmh[[1]] == lab]
rp("cm_ht_h", cmhp("Hypertension (I10-15)")); rp("cm_dm_h", cmhp("Diabetes (E10-14)"))
ccp <- A$comorbid_count; ccf <- CK$comorb_count
rp("cc_0", ccp$pct[ccp$n_komorbid == "0"]); rp("cc_3", ccp$pct[ccp$n_komorbid == "3+"])
rp("cc_0_fix", ccf[[5]][ccf[[1]] == "0"]); rp("cc_3_fix", ccf[[5]][ccf[[1]] == "3+"])
rn("cc_moved", ccp$n_pts[ccp$n_komorbid == "3+"] - ccf[[4]][ccf[[1]] == "3+"])
rp("deck_any", 100 - ccp$pct[ccp$n_komorbid == "0"]); rp("deck_any_fix", 100 - ccf[[5]][ccf[[1]] == "0"])
rn("dxorder_nchg", CK$dxorder_nchg)

# ---- cost (RQ7) ---------------------------------------------------------------------------------------------------------------
scy <- A$surg_cost_year
all24 <- at_yr(scy, "all_eye_bil", 2024); sg24 <- at_yr(scy, "surg_bil", 2024)
rn("cost24", at_yr(A$cost_year, "total_bil_idr", 2024), 1); rn("surg24", sg24, 1); rp("surg24_pct", 100 * sg24 / all24, 1)
s17 <- scy[scy$yr >= 2017, ]; rp("surg_sh17", 100 * sum(s17$surg_bil) / sum(s17$all_eye_bil), 1)
rn("surg_total", A$surg_cost_total_bil, 1); rn("cost_total", A$cost_total_bil, 1)
spe <- A$surg_cost_per_ep
rn("ep17", at_yr(spe, "mean_cost_per_ep", 2017)); rn("ep24", at_yr(spe, "mean_cost_per_ep", 2024)); rn("ep24med", at_yr(spe, "median_cost_per_ep", 2024))
vpc <- cbyr$verified_pct_of_claimed
vd <- max(100 * abs(cbyr[[4]] - cbyr[[5]]) / cbyr[[4]])                         # largest yearly difference of the claimed and the verified weighted spending, per cent
num("vdiff", vd, pct(up2(vd), 2))
cst <- A$cost_setting; cs <- function(lab, col) cst[[col]][cst$kategori == lab]
rn("cs_dc", cs("Cataract surgery (day-case/OP)", "total_bil_idr"), 1); rp("cs_dc_pct", 100 * cs("Cataract surgery (day-case/OP)", "total_bil_idr") / sum(cst$total_bil_idr), 1)
rn("cs_out", cs("Eye outpatient (non-surgical)", "total_bil_idr"), 1); rn("cs_ips", cs("Cataract surgery (inpatient)", "total_bil_idr"), 1); rn("cs_ip", cs("Eye inpatient (non-surgical)", "total_bil_idr"), 1)
rn("cs_dc_mean", cs("Cataract surgery (day-case/OP)", "mean_cost")); rn("cs_out_mean", cs("Eye outpatient (non-surgical)", "mean_cost"))
rn("cs_ratio", cs("Cataract surgery (day-case/OP)", "mean_cost") / cs("Eye outpatient (non-surgical)", "mean_cost"), 0)
rn("cbg1", A$cbg_top$total_bil_idr[1], 1); rn("cbg2", A$cbg_top$total_bil_idr[2], 1)
pr <- A$pareto; prs <- function(t) pr$spend_share[pr$top_pct == t]
rp("par1", prs(1)); rp("par5", prs(5)); rp("par10", prs(10)); rp("par20", prs(20))

# ---- equity (RQ8) -------------------------------------------------------------------------------------------------------------
sgs <- A$ses_gradient_surg; sgr <- function(lab) sgs$rate_per100k[sgs$segmen == lab]
rn("sg_bp", sgr("Non-worker")); rn("sg_pbpu", sgr("PBPU (Self-paying)")); rn("sg_apbd", sgr("PBI APBD")); rn("sg_apbn", sgr("PBI APBN")); rn("sg_ppu", sgr("PPU"))
rn("icl_nonpbi", icl$r_nonpbi); rn("icl_pbi", icl$r_pbi); rn("icl_agg", icl$icl_aggregate, 2); rn("icl_pbpu_ratio", icl$icl_pbpu, 2)
num("ci_val", ci$CI, sprintf("%+.3f", ci$CI))
sge <- A$ses_gradient; sgv <- function(lab) sge$rate_per1000[sge$segmen == lab]
rn("se_ppu", sgv("PPU"), 1); rn("se_pbpu", sgv("PBPU (Self-paying)"), 1); rn("se_bp", sgv("Non-worker"), 1); rn("se_apbn", sgv("PBI APBN"), 1); rn("se_apbd", sgv("PBI APBD"), 1)
srp <- A$served_rate_prov |> dplyr::filter(!prov_name %in% c("Tidak diketahui", "Unknown")) |> dplyr::arrange(dplyr::desc(rate_per100k))
num("pr_top", srp$prov_name[1], srp$prov_name[1]); num("pr_bot", srp$prov_name[nrow(srp)], srp$prov_name[nrow(srp)])
rn("pr_top_rate", srp$rate_per100k[1]); rn("pr_bot_rate", srp$rate_per100k[nrow(srp)])
sdp <- A$surg_rate_prov |> dplyr::filter(!prov_name %in% c("Tidak diketahui", "Unknown"))
num("sd_top", sdp$prov_name[1], sdp$prov_name[1]); num("sd_bot", sdp$prov_name[nrow(sdp)], sdp$prov_name[nrow(sdp)])
rn("sd_top_rate", sdp$rate_per100k[1]); rn("sd_bot_rate", sdp$rate_per100k[nrow(sdp)]); rn("sd_ratio", sdp$rate_per100k[1] / sdp$rate_per100k[nrow(sdp)], 1)
num("sd_low5", paste(rev(tail(sdp$prov_name, 5)), collapse = ";"), and_list(rev(tail(sdp$prov_name, 5))))
