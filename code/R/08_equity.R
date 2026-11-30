# Step 8. Equity measures and the arithmetic checks of the tables: the concentration index and the inverse care law ratios of the cataract-surgery rate by
# membership segment (the calculations are those of the earlier editions, moved here from the text of the paper) and the consistency checks of the sums and
# denominators. Reads A and pt (R/05_load.R and R/06_house.R) and the equity method of R/arc_equity.R; writes nothing. Result: the objects ci, icl, sgs2 and
# the table qa.
source("R/arc_equity.R")
# The equity method needs language-invariant canonical segment labels, made from the numeric segment code and never from the display label: the English
# label "Non-worker" is not recognised by the method, which would silently drop that segment (the segment with the highest rate).
seg_map_id <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
sgs2 <- A$ses_gradient_surg |> dplyr::mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = surg_wt/genpop_wt)
ci  <- arc_ci(sgs2$seg_canon, sgs2$genpop_wt, sgs2$rate_prop, index="kakwani")
icl <- arc_icl(sgs2$seg_canon, sgs2$genpop_wt, sgs2$rate_per100k)

# consistency checks: the strata sum to the cohort, the weighted count is at least the sample count, the rate per 100,000 members is plausible, and
# every cataract-surgery year has a positive volume
qa <- tibble::tibble(
  check = c("Sum of the diagnostic groups (sample) equals the cohort", "Weighted patients are at least the patients in the sample in every year",
            "Largest annual rate per 100,000 members is below 30,000", "Every year of the cataract surgery series has a positive volume"),
  observed = c(round(sum(A$strata_patient$raw)), as.integer(all(A$prev_year_total$wt_pts >= A$prev_year_total$raw_pts)),
               max(per100k(A$prev_year_total$wt_pts, A$prev_year_total$yr)), min(A$surg_vol_year$wt_episodes)),
  expected = c(round(as.numeric(A$cohort_flow$analytic_cohort)), 1, 30000, 1),
  status = c(ifelse(abs(sum(A$strata_patient$raw) - A$cohort_flow$analytic_cohort) <= 5, "OK", "FLAG"),
             ifelse(all(A$prev_year_total$wt_pts >= A$prev_year_total$raw_pts), "OK", "FLAG"),
             ifelse(max(per100k(A$prev_year_total$wt_pts, A$prev_year_total$yr)) < 30000, "OK", "FLAG"),
             ifelse(nrow(A$surg_vol_year) > 0 && all(A$surg_vol_year$wt_episodes > 0), "OK", "FLAG")))
qa_npass <- sum(qa$status == "OK")
if (qa_npass != nrow(qa)) stop("arithmetic check failed: see qa")
