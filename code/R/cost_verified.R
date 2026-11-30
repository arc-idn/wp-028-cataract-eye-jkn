## ============================================================================
## NCD-Q-01  COST TABLES on the claimed (FKL47) or the verified (FKL48) amount
##
## Why this file exists. The first three editions summed FKL47, the amount CLAIMED by the hospital. The ARC JKN standard is the
## amount VERIFIED by BPJS Kesehatan (FKL48; PI decision of 7 November 2026), so every cost figure of edition 4 is computed on
## FKL48. 01_clean.R carries both amounts on every hospital contact (mh$cost47, mh$cost48); this file holds the cost block of
## 02_tables.R (the six cost tables, the two totals and the patient cost columns) as a function of the amount, unchanged in its
## rules: a claim whose amount is missing or <= 0 is left out of cost; the claim weight is PSTV15; halves are rounded away from
## zero (pg_round, as the original PostgreSQL engine).
##
## Parity rule: cost_tables(..., "cost47") must give back the frozen tables of the engine run of 10 Oct 2026
## (data/frozen/engine_cost_tables_2026-10-10.rds, the cost objects of the archived aggregates bundle); cost_parity() checks it
## and 02_tables.R stops if it fails. Only then is the amount switched to FKL48.
##
## Needs (from 02_tables.R): pg_round, pcost, q_type7, cnt, and3; (from 01_clean.R): mh, pt.
## Output: list(cost_year, surg_cost_year, cost_setting, cbg_top, surg_cost_per_ep, pareto, cost_total_bil,
##              surg_cost_total_bil, pt_cost) and cost_claimed_verified(): the claimed-and-verified table by year.
## ============================================================================

cost_tables <- function(fkrtl, mh, pt, amount) {
  fkrtl$cost <- fkrtl[[amount]]
  mh$cost    <- mh[[amount]]
  # patient totals over the patient backbone (one row per patient of the analytic cohort): the sum of the amounts of all the
  # patient's contacts, missing when the patient has no amount; surgery cost likewise over the surgery claims
  per_pid <- mh |> group_by(pid) |> summarise(
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    surg_cost  = if (!any(surg %in% TRUE) || all(is.na(cost[surg %in% TRUE]))) NA_real_ else sum(cost[surg %in% TRUE], na.rm = TRUE),
    .groups = "drop")
  pt <- pt[, c("pid", "w")]
  pt$total_cost <- per_pid$total_cost[match(pt$pid, per_pid$pid)]
  pt$surg_cost  <- per_pid$surg_cost[match(pt$pid, per_pid$pid)]

  fc <- fkrtl[!is.na(fkrtl$cost), ]
  out <- list()
  out$cost_year <- fc |> group_by(yr) |>
    summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 1), mean_cost = pg_round(mean(cost)),
              median_cost = q_type7(cost, .5), .groups = "drop") |> arrange(yr) |> as.data.frame()
  # Cataract-surgery spend versus all eye-care spend.
  out$surg_cost_year <- fc |> group_by(yr) |>
    summarise(surg_bil = if (any(surg %in% TRUE)) pg_round(pcost(cost[surg %in% TRUE], w[surg %in% TRUE]) / 1e9, 1) else NA_real_,
              all_eye_bil = pg_round(pcost(cost, w) / 1e9, 1), n_surg_claims = cnt(surg), .groups = "drop") |>
    arrange(yr) |> as.data.frame()
  out$cost_setting <- fc |>
    mutate(kategori = case_when(and3(surg, daycase) %in% TRUE ~ "Operasi katarak (day-case/RJ)",
                                surg %in% TRUE ~ "Operasi katarak (rawat inap)",
                                lvl == "fkrtl_inp" ~ "Rawat inap mata (non-operasi)", TRUE ~ "Rawat jalan mata (non-operasi)")) |>
    group_by(kategori) |> summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2),
                                    mean_cost = pg_round(mean(cost)), .groups = "drop") |>
    arrange(desc(total_bil_idr)) |> as.data.frame()
  # Top INA-CBG groups by spend (all FKRTL claims with a CBG text, with or without an amount).
  out$cbg_top <- fkrtl[!is.na(fkrtl$cbg) & fkrtl$cbg != "", ] |> group_by(cbg) |>
    summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2),
              mean_cost = if (all(is.na(cost))) NA_real_ else pg_round(mean(cost, na.rm = TRUE)), .groups = "drop") |>
    arrange(desc(total_bil_idr)) |> head(15) |> as.data.frame()
  # Cost per cataract-surgery episode (one surgery date per patient), by year.
  out$surg_cost_per_ep <- fc[fc$surg %in% TRUE & !is.na(fc$d), ] |> group_by(pid, d) |> summarise(c = sum(cost), .groups = "drop") |>
    mutate(yr = as.integer(format(d, "%Y"))) |> group_by(yr) |>
    summarise(n_episodes = n(), mean_cost_per_ep = pg_round(mean(c)), median_cost_per_ep = q_type7(c, .5), .groups = "drop") |>
    arrange(yr) |> as.data.frame()
  # Pareto: share of spend carried by the costliest 1, 5, 10, 20 per cent of patients (weighted).
  pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
    mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
  out$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  out$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
  out$surg_cost_total_bil <- round(sum(pt$surg_cost * pt$w, na.rm = TRUE) / 1e9, 1)
  out$pt_cost <- pt[, c("pid", "total_cost", "surg_cost")]
  out
}

## Parity check: the FKL47 run against the frozen engine tables. Returns a named logical vector, one entry per object.
cost_parity <- function(res, frozen) {
  same <- function(new, old) {
    new <- as.data.frame(new); old <- as.data.frame(old)
    if (!all(names(old) %in% names(new)) || nrow(new) != nrow(old)) return(FALSE)
    new <- new[, names(old), drop = FALSE]
    for (k in names(old)) if (is.numeric(old[[k]])) { new[[k]] <- as.numeric(new[[k]]) }
    isTRUE(all.equal(new, old, check.attributes = FALSE, tolerance = 1e-9))
  }
  nm <- c("cost_year", "surg_cost_year", "cost_setting", "cbg_top", "surg_cost_per_ep", "pareto")
  r <- vapply(nm, function(k) same(res[[k]], frozen[[k]]), logical(1))
  c(r, cost_total_bil = isTRUE(all.equal(res$cost_total_bil, as.numeric(frozen$cost_total_bil))),
       surg_cost_total_bil = isTRUE(all.equal(res$surg_cost_total_bil, as.numeric(frozen$surg_cost_total_bil))))
}

## Claimed and verified spending by year (Table H.0): the same hospital contacts, both amounts, the same weight and the same
## rule (an amount counts when it is above zero), so the two columns are comparable. Returns NULL without FKL48 in the extract.
cost_claimed_verified <- function(fkrtl) {
  if (!any(fkrtl$cost48 > 0, na.rm = TRUE)) return(NULL)
  yrs <- sort(unique(fkrtl$yr))
  by <- function(v, f) vapply(yrs, function(y) f(v[fkrtl$yr == y], fkrtl$w[fkrtl$yr == y]), numeric(1))
  bil <- function(v, w) pg_round(sum(v * w, na.rm = TRUE) / 1e9, 1)
  out <- data.frame(yr = yrs,
    claims_claimed  = by(fkrtl$cost47, function(v, w) sum(!is.na(v))),
    claims_verified = by(fkrtl$cost48, function(v, w) sum(!is.na(v))),
    claimed_bil     = by(fkrtl$cost47, bil),
    verified_bil    = by(fkrtl$cost48, bil))
  out$verified_pct_of_claimed <- ifelse(out$claimed_bil > 0, round(100 * out$verified_bil / out$claimed_bil, 1), NA_real_)
  out
}
