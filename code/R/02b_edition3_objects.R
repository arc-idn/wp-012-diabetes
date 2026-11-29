# 02b_edition3_objects.R  Objects of the editions of 3 July and 29 August 2026 whose code is not in the folder, rebuilt from their definition
# Reads:  list A so far (R/02_tables.R), the visit universe dv and member tables of clean_all() (R/01_clean.R)
# Makes:  make_tables_ed3(cl, A) returns A with 23 more objects (names as in the published editions): stable_sub, b_coverage and b_gatekeeping and
#         b_dxmix (built in R/02_tables.R, where the regular-sample claims are at hand), ref_gate, ref_type, ref_geo, geo_resfac,
#         geo_outdistrict, service_deserts, cascade_ski, cooccur, cost_year_reg and cost_latest_* (02_tables.R), served_rate_seg, icl_text,
#         ci_visits, ci_inp, ci_comp, ses_gradient_inp, validator, and age_std_seg (carried as printed, see below).
# Why:    the bundle of the earlier engine that fed the published editions held 57 objects; the bundle kept in the folder holds 40. The code of
#         the other 24 is lost. Each object is rebuilt here from the definition printed with its exhibit (the source line of the table and the
#         text around it) and from the reference definitions of the JKN thematic reports (referral link FKP02, referrer type FKL28, referring
#         facility FKL25/26 against serving facility FKL05/06, concentration index of R/arc_equity.R). R/03_check_printed.R compares every
#         object with the values printed in the edition of 29 August 2026 (data/frozen/edition_2026-08-29_printed/).
#         The Indonesian labels of the code are kept here and turned into English once, in R/05_objects.R.
#         `age_std_seg` (Table I.7: direct standardisation to the 2020 census age structure) cannot be rebuilt: the standard population is not
#         in the folder and the printed definition leaves the ratio undefined. The printed table is read back from the frozen printed values.

make_tables_ed3 <- function(cl, A) {
  dv <- cl$dv; pt <- A$pt; genm <- cl$genm
  N <- nrow(pt)
  wpct <- function(d, v) round_half_up(100 * sum(d$w * d[[v]], na.rm = TRUE) / sum(d$w), 1)

  # --- stable subcohort (Table A.3): patients with claims from 2019 or earlier to 2022 or later; weighted shares --------------------------
  # (accrual de-bias: the cohort is enriched in its seed year, so a patient first seen late has had less time to collect codes)
  stb <- pt[pt$first_yr <= 2019 & pt$last_yr >= 2022, ]
  row_of <- function(d, lab) data.frame(cohort = lab, n = as.numeric(nrow(d)), any_inp = wpct(d, "any_inp"), c_nephro = wpct(d, "c_nephro"),
                                        c_retino = wpct(d, "c_retino"), c_neuro = wpct(d, "c_neuro"), k_ht = wpct(d, "k_ht"))
  A$stable_sub <- list(compare = rbind(row_of(pt, "Semua pasien"), row_of(stb, "Subkohort stabil (2019-2022)")), n_stable = nrow(stb))

  # --- referral gate (Table D.3): hospital claims with a referral number FKP02 (a visit number at primary care), by year and setting -------
  # FKP02 is filled only from 2018 to 2023; the gate is shown for those years.
  rg <- dv[yr >= 2018 & yr <= 2023, .(n = as.numeric(.N), n_gate = as.numeric(sum(!is.na(fkp02) & trim_sql(fkp02) != ""))), by = .(yr, lvl)][order(yr, lvl)]
  A$ref_gate <- as.data.frame(rg[, pct_gate := round_half_up(100 * n_gate / n, 1)])

  # --- referrer type (Table D.4): FKL28, hospital claims with a recorded referrer type -----------------------------------------------------
  RT_LAB <- c(`1` = "Puskesmas (FKTP)", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum/Praktik", `5` = "Klinik Utama", `98` = "Tidak tercatat")
  rt <- dv[!is.na(ref_type), .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = ref_type][order(-raw)]
  A$ref_type <- as.data.frame(rt[, .(referrer = ifelse(is.na(RT_LAB[as.character(ref_type)]), paste("Kode", ref_type), RT_LAB[as.character(ref_type)]),
                                     raw, wt, pct = round_half_up(100 * raw / sum(raw), 1))])

  # --- referral geography (Table D.5): referring facility FKL25/26 against serving facility FKL05/06, claims with a recorded referrer -----
  rr <- dv[!is.na(ref_prov) & ref_prov != 98 & !is.na(fac_prov)]
  same_k <- sum(rr$fac_prov == rr$ref_prov & rr$fac_kab == rr$ref_kab, na.rm = TRUE); cross_k <- sum(rr$fac_prov == rr$ref_prov & rr$fac_kab != rr$ref_kab, na.rm = TRUE)
  cross_p <- sum(rr$fac_prov != rr$ref_prov, na.rm = TRUE)
  A$ref_geo <- data.frame(n = as.numeric(nrow(rr)), pct_same_kab = round_half_up(100 * same_k / nrow(rr), 1),
                          pct_cross_kab = round_half_up(100 * cross_k / nrow(rr), 1), pct_cross_prov = round_half_up(100 * cross_p / nrow(rr), 1))

  # --- residence against serving facility (Table E.1) and out-of-province care by island of residence (Table E.2) -----------------------
  rf <- dv[!is.na(prov) & !is.na(fac_prov)]
  A$geo_resfac <- data.frame(n = as.numeric(nrow(rf)),
    pct_same_kab = round_half_up(100 * sum(rf$prov == rf$fac_prov & rf$kab == rf$fac_kab, na.rm = TRUE) / nrow(rf), 1),
    pct_cross_kab = round_half_up(100 * sum(rf$prov == rf$fac_prov & rf$kab != rf$fac_kab, na.rm = TRUE) / nrow(rf), 1),
    pct_cross_prov = round_half_up(100 * sum(rf$prov != rf$fac_prov, na.rm = TRUE) / nrow(rf), 1))
  rf[, island := PROV_LU$island[match(prov, PROV_LU$prov)]]
  # C2: the earlier SQL put every province code from 81 up in Maluku-Papua, which includes 99 (unknown); parity mode keeps that
  if (parity_mode()) rf[is.na(island) & prov >= 81, island := "Maluku-Papua"]
  A$geo_outdistrict <- as.data.frame(rf[, .(n = as.numeric(.N), cross_prov = as.numeric(sum(prov != fac_prov, na.rm = TRUE))), by = island][
    , pct_cross_prov := round_half_up(100 * cross_prov / n, 1)][order(-pct_cross_prov)])

  # --- service deserts (Table E.3): served patients per 1,000 provincial JKN members (members of the regular sample) ----------------------
  gp <- genm[!is.na(prov), .(member_wt = round_half_up(sum(w))), by = prov]
  sd <- merge(as.data.frame(A$geo_prov)[, c("prov", "prov_name", "island", "wt")], as.data.frame(gp), by = "prov")
  names(sd)[names(sd) == "wt"] <- "served_wt"
  sd$per_1000_raw <- round(sd$served_wt / sd$member_wt * 1000, 2)               # kept at two decimals, shown with one (as printed)
  sd$ratio_vs_best <- round(max(sd$per_1000_raw[is.finite(sd$per_1000_raw)]) / sd$per_1000_raw, 2); sd$per_1000 <- sd$per_1000_raw
  A$service_deserts <- sd[order(sd$per_1000_raw), c("prov", "prov_name", "island", "served_wt", "member_wt", "per_1000", "ratio_vs_best")]
  # (ratio of the highest province to each province, from the two-decimal rates; the printed table shows one decimal)

  # --- cascade against the national survey (Table F.9): measured and diagnosed prevalence are external, served is the regular sample 2024 ----
  # SKI 2023 (Survei Kesehatan Indonesia): measured diabetes (blood glucose or HbA1c) 11.7% and physician-diagnosed 2.2% of people aged 15 years and older.
  SKI_MEASURED <- 11.7; SKI_DIAGNOSED <- 2.2
  served24 <- round(A$reg_rate$per100k[A$reg_rate$yr == 2024] / 1000, 1)
  STEP <- c("Prevalensi terukur (SKI 2023, dewasa)", "Terdiagnosis dokter (SKI 2023)", "Terlayani JKN (reguler 2024, proksi)")
  A$cascade_ski <- data.frame(step = factor(STEP, levels = STEP), pct = c(SKI_MEASURED, SKI_DIAGNOSED, served24),
    gap_from_measured = round(SKI_MEASURED - c(SKI_MEASURED, SKI_DIAGNOSED, served24), 1),
    source = c("SKI 2023 (glukosa darah/HbA1c terukur, dewasa >=15)", "SKI 2023 (pernah didiagnosis dokter)", "JKN reguler 2024 (per 100rb / 1000, proksi terlayani)"))

  # --- co-occurrence of complications and comorbidity (Table G.4): weighted share of patients with both ---------------------------------
  CO <- c("Hipertensi" = "k_ht", "Jantung iskemik" = "k_ihd", "Gagal jantung" = "k_hf", "Stroke" = "k_stroke", "PGK (N18)" = "k_ckd_n18",
          "Nefropati" = "c_nephro", "Retinopati" = "c_retino", "Neuropati" = "c_neuro")
  tw <- sum(pt$w)
  A$cooccur <- do.call(rbind, lapply(names(CO), function(a) do.call(rbind, lapply(names(CO), function(b) {
    nb <- sum(pt$w[pt[[CO[[a]]]] > 0 & pt[[CO[[b]]]] > 0], na.rm = TRUE)
    data.frame(row = a, col = b, both_pct = round(100 * nb / tw, 1), n_both = round(nb)) }))))

  # --- served rate by membership segment (Table I.4) and the inverse care law ----------------------------------------------------------
  seg_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  srs <- as.data.frame(A$equity_seg)[, c("seg", "segmen", "wt")] |> dplyr::left_join(as.data.frame(A$genpop_seg) |> dplyr::rename(member_wt = wt), by = "seg") |>
    dplyr::mutate(served_wt = wt, per_1000 = round(served_wt / member_wt * 1000, 2)) |> dplyr::select(seg, segmen, served_wt, member_wt, per_1000) |>
    dplyr::arrange(dplyr::desc(per_1000))
  A$served_rate_seg <- list(rate_tbl = srs)
  pbpu <- srs$per_1000[srs$seg == 4]; pbi <- mean(srs$per_1000[srs$seg %in% 2:3])
  A$icl_text <- sprintf("PBPU (self-paying) served rate %.2f against the mean of the two PBI segments %.2f per 1,000 = %.2f times", pbpu, pbi, pbpu / pbi)

  # --- concentration index and gradient of utilisation by segment (Tables I.5 and I.6) -------------------------------------------------
  # SES rank = membership segment, locked order PBI-APBN < PBI-APBD < PBPU < PPU < Non-worker (R/arc_equity.R). Patient-level index with the
  # patient weight: CI = 2 cov_w(h, r) / mean_w(h), r the fractional rank of the patient's segment.
  rk <- c(`2` = 1, `3` = 2, `4` = 3, `5` = 4, `1` = 5)
  ps <- pt[pt$seg %in% 1:5, ]
  ci_of <- function(h) {
    d <- data.frame(h = h, w = ps$w, g = rk[as.character(ps$seg)])
    sh <- tapply(d$w, d$g, sum); cum <- cumsum(sh) / sum(sh); mid <- cum - sh / sum(sh) / 2        # fractional rank of each segment
    r <- mid[as.character(d$g)]; mu <- sum(d$w * d$h) / sum(d$w)
    round(2 * sum(d$w * (d$h - mu) * (r - sum(d$w * r) / sum(d$w))) / sum(d$w) / mu, 3)
  }
  A$ci_visits <- list(CI = ci_of(ps$n_rjtl + ps$n_ritl)); A$ci_inp <- list(CI = ci_of(as.numeric(ps$any_inp))); A$ci_comp <- list(CI = ci_of(ps$ncomp))
  tb <- table(ps$seg, ps$any_inp); ct <- suppressWarnings(stats::chisq.test(tb))
  sg <- ps |> dplyr::group_by(seg) |> dplyr::summarise(n = dplyr::n(), pct_pos = round(100 * stats::weighted.mean(as.numeric(any_inp), w), 1), .groups = "drop") |>
    dplyr::mutate(seg = seg_map[as.character(seg)]) |> dplyr::arrange(seg)                  # in the order of the segment names, as printed
  A$ses_gradient_inp <- list(table = sg, chisq = unname(ct$statistic), df = unname(ct$parameter), p_value = ct$p.value,
                             cramers_v = unname(sqrt(ct$statistic / (sum(tb) * (min(dim(tb)) - 1)))))

  # --- age-standardised ratio by segment (Table I.7): carried as printed (the standard population is not in the folder) ---------------------
  f7 <- "data/frozen/edition_2026-08-29_printed/I.7.csv"
  if (file.exists(f7)) { r7 <- utils::read.csv(f7, header = FALSE, stringsAsFactors = FALSE, colClasses = "character")      # title row, column names, data rows, source line
    p7 <- r7[3:(nrow(r7) - 1), , drop = FALSE]
    A$age_std_seg <- data.frame(group = c("Bukan Pekerja", "PBI APBD", "PBI APBN", "PBPU (Mandiri)", "PPU")[match(p7[[1]], c("Non-Worker", "PBI-APBD", "PBI-APBN", "PBPU", "PPU"))],
                                crude_n = as.numeric(gsub(",", "", p7[[2]])), std_ratio = as.numeric(p7[[3]])) }

  # --- arithmetic checks over the objects (Table Q.1) -----------------------------------------------------------------------------------
  t1 <- A$table1; sum_by_char <- tapply(t1$Overall, t1$char, sum, na.rm = TRUE)
  A$validator <- data.frame(
    check = c("Sum(strata raw) == cohort N", "Weighted >= raw (strata)", "Table1 Overall % sums ~100 (per char)", "Cohort patients >= inpatient patients",
              "Pareto shares in [0,100] & monotone", "Complication % in [0,100]"),
    observed = c(sum(A$strata$raw), as.numeric(all(A$strata$weighted >= A$strata$raw)), min(sum_by_char), A$cohort_flow$dm_patients,
                 as.numeric(all(A$pareto$share >= 0 & A$pareto$share <= 100) && !is.unsorted(A$pareto$share)), as.numeric(all(A$complications$pct >= 0 & A$complications$pct <= 100))),
    expected = c(A$n_pt, 1, 100, A$cohort_flow$inpatient_pts, 1, 1), stringsAsFactors = FALSE)
  A$validator$status <- ifelse(c(A$validator$observed[1] == A$validator$expected[1], A$validator$observed[2] == 1, abs(A$validator$observed[3] - 100) <= 1,
                                 A$validator$observed[4] >= A$validator$expected[4], A$validator$observed[5] == 1, A$validator$observed[6] == 1), "OK", "FLAG")
  A
}
