# 02_tables.R  Every number the report shows, as one list `A`
# Reads:  the list from clean_all() (R/01_clean.R): dv, pt, genm, the regular-sample hospital and primary-care claims
# Makes:  make_tables(cl) returns A, a list with the same names the old engine bundle had (the 39 objects of the bundle of
#         29 Aug 2026 plus `meta`); the report draws from it. Weights are PSTV15 ("wt" = national projection of JKN members);
#         "raw" = sample counts. Each section is the SQL statement (or the dplyr step) of the old engine rewritten in R.
# Rounding follows the old engine: where PostgreSQL rounded a numeric value (round_half_up) the same here, where the
# engine rounded in R (round) the same here. Results of a SQL GROUP BY without ORDER BY have no order of their own; they
# are sorted by their key here.

.t0 <- Sys.time()
tick <- function(label) message(sprintf("[%5.1f min] %s", as.numeric(difftime(Sys.time(), .t0, units = "mins")), label))

make_tables <- function(cl) {
  .t0 <<- Sys.time()
  dv <- cl$dv; pt <- cl$pt; genm <- cl$genm
  N <- nrow(pt)
  q50 <- function(x) stats::quantile(x, 0.5, type = 7, names = FALSE)                  # percentile_cont(0.5)
  A <- list()

  # --- meta and cohort flow ------------------------------------------------------------------------------------------
  tick("meta, cohort flow")
  A$meta <- list(built = as.character(Sys.time()),
    source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) dm cohort (Nesting/Diabetes RDS) + reguler crosscheck; E10-E14; PSTV15",
    case_def = "Diabetes = E10-E14 di FKL15A atau SDX; subkelompok dari FKL15A (terberat); demografi dari dm.member; komplikasi dari SDX/FKL16 4-digit",
    years = "2015-2024 (kohort dm = enriched, seed-year; tren dari reguler)", cohort_n = data.table::uniqueN(dv$pid),
    visit_n = nrow(dv), cost_field = cl$cost_field,
    engine = "R from the Dataverse files (R/00_extract.R, 01_clean.R, 02_tables.R); no database")
  A$n_pt <- N
  A$cohort_flow <- data.frame(member_cohort = as.numeric(cl$n_member_cohort), dm_patients = as.numeric(data.table::uniqueN(dv$pid)),
                              inpatient_pts = as.numeric(data.table::uniqueN(dv[lvl == "inp"]$pid)))
  A$strata <- pt |> dplyr::count(subgroup, wt = w, name = "weighted") |>
    dplyr::left_join(dplyr::count(pt, subgroup, name = "raw"), by = "subgroup") |>
    dplyr::mutate(pct = round(100 * weighted / sum(weighted), 1)) |> dplyr::arrange(dplyr::desc(weighted))

  # --- A burden: age-sex pyramid, geography -------------------------------------------------------------------------
  tick("pillar A: pyramid, geography")
  A$pyramid <- pt |> dplyr::filter(!is.na(age), sex %in% 1:2) |>
    dplyr::mutate(ab = cut(age, c(-Inf, seq(20, 80, 10), Inf), labels = c("<20", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+"))) |>
    dplyr::count(ab, sex_lab, wt = w, name = "wt") |> dplyr::filter(!is.na(ab))
  A$geo_prov <- pt |> dplyr::filter(!is.na(prov)) |> dplyr::count(prov, wt = w, name = "wt") |>
    dplyr::left_join(dplyr::count(pt, prov, name = "raw"), by = "prov") |> dplyr::left_join(PROV_LU, by = "prov") |>
    dplyr::mutate(pct = round(100 * wt / sum(wt), 1)) |> dplyr::arrange(dplyr::desc(wt))
  A$geo_island <- A$geo_prov |> dplyr::group_by(island) |> dplyr::summarise(wt = sum(wt), raw = sum(raw), .groups = "drop") |>
    dplyr::mutate(pct = round(100 * wt / sum(wt), 1)) |> dplyr::arrange(dplyr::desc(wt))

  # --- C hospital (FKRTL) -------------------------------------------------------------------------------------------
  tick("pillar C: hospital utilisation, length of stay, severity, inpatient diagnoses")
  A$util_year <- as.data.frame(dv[, .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = .(yr, lvl)][order(yr, lvl)])
  los <- dv[lvl == "inp" & !is.na(dis) & !is.na(d)][, los := as.numeric(dis - d)][los >= 0 & los <= 365]
  A$los_sub <- as.data.frame(los[, .(n = as.numeric(.N), mean_los = round_half_up(mean(los), 1), med = q50(los)), by = subgroup][order(-n)])
  # FKL23 (BPJS severity level): 2 = Mild, 3 = Moderate, 4 = Severe; the value 1 is an outpatient label and is left out.
  sv <- dv[lvl == "inp" & sev %in% c(2L, 3L, 4L), .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = sev][order(sev)]
  sv[, sev := c(`2` = "2 Ringan (Mild)", `3` = "3 Sedang (Moderate)", `4` = "4 Berat (Severe)")[as.character(sev)]]
  A$severity <- as.data.frame(sv)
  idx <- dv[lvl == "inp" & !(rx(code, "^Z") %in% TRUE), .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = .(icd3 = code)]
  A$inp_dx <- as.data.frame(idx[order(-raw, icd3)][1:15])

  # --- F complications, ACSC, mortality ----------------------------------------------------------------------------
  tick("pillar F: complications, ACSC, amputation, readmission, mortality")
  A$complications <- tibble::tibble(
    Komplikasi = c("Nefropati (E1x.2)", "Retinopati (E1x.3)", "Neuropati (E1x.4)", "Sirkulasi/PVD (E1x.5)", "Ketoasidosis (E1x.1)", "DM dengan koma (E1x.0)", "Penyakit ginjal kronik (N18)"),
    key = c("c_nephro", "c_retino", "c_neuro", "c_pvd", "c_dka", "c_hhs", "k_ckd_n18")) |>
    dplyr::rowwise() |> dplyr::mutate(n_pts = sum(pt[[key]], na.rm = TRUE), wt_pts = round(sum(pt$w[pt[[key]] > 0], na.rm = TRUE)), pct = round(100 * n_pts / N, 1)) |>
    dplyr::ungroup() |> dplyr::select(-key) |> dplyr::arrange(dplyr::desc(n_pts))
  A$comp_count <- pt |> dplyr::mutate(cc = cut(ncomp, c(-Inf, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+"))) |>
    dplyr::count(cc, wt = w, name = "wt") |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1))
  inp <- dv[lvl == "inp"]
  isE <- rx(inp$code, "^E1[0-4]") %in% TRUE
  A$acsc <- data.frame(n_adm = as.numeric(nrow(inp)), n_acsc = as.numeric(sum(isE)), pct = round_half_up(100 * sum(isE) / nrow(inp), 1))
  A$acsc_year <- as.data.frame(inp[isE, .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = yr][order(yr)])
  a_cbg <- rx(toupper(inp$cbg), "AMPUTAT|AMPUTASI") %in% TRUE; a_e15 <- rx(toupper(inp$dx4), "^E1[0-4]5") %in% TRUE
  A$amput <- data.frame(n_inacbg = as.numeric(sum(a_cbg)), n_e1x5 = as.numeric(sum(a_e15)), n_combined = as.numeric(sum(a_cbg | a_e15)))
  # 30-day readmission: an inpatient claim (with admission and discharge dates) is followed by another inpatient claim of the
  # same patient that starts after the discharge date and no later than 30 days after it (the claim may find itself).
  ia <- inp[!is.na(d) & !is.na(dis), .(pid, dis, dis30 = dis + 30L)]
  ib <- inp[!is.na(d), .(pid, d)]
  nx <- ib[ia, on = .(pid, d > dis, d <= dis30), .N, by = .EACHI]$N
  A$readmit <- data.frame(n = as.numeric(nrow(ia)), readmit30 = round_half_up(100 * sum(nx > 0) / nrow(ia), 1))
  A$mort <- list(n = N, deaths_pstv18 = sum(!is.na(pt$dyear)), deaths_wt = round(sum(pt$w[!is.na(pt$dyear)])), crude = round(100 * sum(!is.na(pt$dyear)) / N, 2))
  A$mort_inhosp <- as.data.frame(dv[lvl == "inp" & fkl14 %in% 3L, .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = yr][order(yr)])

  # --- G comorbidity -------------------------------------------------------------------------------------------------
  tick("pillar G: comorbidity")
  A$comorbid <- tibble::tibble(Komorbiditas = c("Hipertensi (I10-15)", "Penyakit jantung iskemik (I20-25)", "Gagal jantung (I50)", "Stroke (I60-69)", "Penyakit ginjal (N17-19, termasuk GGA)"),
    key = c("k_ht", "k_ihd", "k_hf", "k_stroke", "k_ckd")) |> dplyr::rowwise() |>
    dplyr::mutate(n_pts = sum(pt[[key]], na.rm = TRUE), pct = round(100 * n_pts / N, 1)) |> dplyr::ungroup() |>
    dplyr::select(-key) |> dplyr::arrange(dplyr::desc(n_pts))

  # --- H economics (verified amount FKL48 unless cost_field says otherwise) -----------------------------------------
  tick("pillar H: economics")
  cs <- dv[!is.na(cost)]
  A$cost_year <- as.data.frame(cs[, .(n = as.numeric(.N), bil = round_half_up(sum(cost * w) / 1e9, 1), mean = round_half_up(mean(cost)), med = q50(cost)), by = yr][order(yr)])
  cs[, setting := ifelse(lvl == "inp", "Rawat Inap", "Rawat Jalan")]
  cst <- cs[, .(n = as.numeric(.N), bil = round_half_up(sum(cost * w) / 1e9, 2), mean = round_half_up(mean(cost))), by = .(subgroup, setting)]
  A$cost_sub <- as.data.frame(cst[order(subgroup, setting, na.last = TRUE, method = "radix")])
  cb <- cs[cbg != "", .(n = as.numeric(.N), bil = round_half_up(sum(cost * w) / 1e9, 2), mean = round_half_up(mean(cost))), by = cbg]
  A$cbg_top <- as.data.frame(cb[order(-n, cbg)][1:12])
  pc <- pt |> dplyr::filter(!is.na(total_cost), total_cost > 0) |> dplyr::arrange(dplyr::desc(total_cost)) |>
    dplyr::mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
  A$pareto <- data.frame(top_pct = c(1, 5, 10, 20), share = sapply(c(.01, .05, .1, .2), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
  A$cost_by_comp <- pt |> dplyr::mutate(cc = cut(ncomp, c(-Inf, 0, 1, Inf), labels = c("Tanpa komplikasi", "1 komplikasi", "2+ komplikasi"))) |>
    dplyr::group_by(cc) |> dplyr::summarise(n = dplyr::n(), mean_cost = round(stats::weighted.mean(total_cost, w, na.rm = TRUE)), pct_inp = round(100 * mean(any_inp), 1), .groups = "drop")

  # --- I equity against the general population (regular sample members) --------------------------------------------
  tick("pillar I: equity, Table 1")
  A$genpop_seg <- as.data.frame(genm[seg %in% 1:5, .(wt = round_half_up(sum(w))), by = seg][order(seg)])
  seg_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  A$equity_seg <- pt |> dplyr::filter(seg %in% 1:5) |> dplyr::group_by(seg) |>
    dplyr::summarise(n = dplyr::n(), wt = round(sum(w)), mean_visits = round(mean(n_rjtl + n_ritl), 1), pct_inp = round(100 * mean(any_inp), 1), mean_cost = round(stats::weighted.mean(total_cost, w, na.rm = TRUE)), .groups = "drop") |>
    dplyr::mutate(segmen = seg_map[as.character(seg)], pbi = ifelse(seg %in% c(2, 3), "PBI", "Non-PBI"))
  A$equity_island <- pt |> dplyr::group_by(island) |>
    dplyr::summarise(n = dplyr::n(), wt = round(sum(w)), mean_visits = round(mean(n_rjtl + n_ritl), 1), pct_inp = round(100 * mean(any_inp), 1), mean_cost = round(stats::weighted.mean(total_cost, w, na.rm = TRUE)), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(wt))
  wdist <- function(df, v, lab) df |> dplyr::filter(!is.na(.data[[v]]) & !.data[[v]] %in% c("Missing", "Tidak diketahui")) |>
    dplyr::count(level = as.character(.data[[v]]), wt = w, name = "n") |> dplyr::mutate(pct = round(100 * n / sum(n), 1), char = lab) |> dplyr::select(char, level, pct)
  col_long <- function(df) dplyr::bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"), wdist(df, "seg_lab", "Segmentasi"), wdist(df, "kelas_lab", "Kelas Rawat"), wdist(df, "island", "Pulau"))
  # The general population columns (SQL UNION ALL over the regular-sample members; a value outside the listed codes has no level).
  g <- genm
  part <- function(chr, keep, level) data.table(chr = chr, level = level[keep], w = g$w[keep])
  k_age <- !is.na(g$age) & g$age >= 0 & g$age <= 110
  # C2: the old SQL took every code from 81 up as Maluku-Papua, which includes 99 (unknown); parity mode keeps that.
  mp_hi <- if (parity_mode()) Inf else 98
  lv_isl <- data.table::fcase(g$prov >= 11 & g$prov <= 21, "Sumatera", g$prov >= 31 & g$prov <= 36, "Jawa", g$prov >= 51 & g$prov <= 53, "Bali-Nusra",
                              g$prov >= 61 & g$prov <= 65, "Kalimantan", g$prov >= 71 & g$prov <= 76, "Sulawesi", g$prov >= 81 & g$prov <= mp_hi, "Maluku-Papua")
  L <- rbind(part("Jenis Kelamin", g$sex %in% 1:2, c("Laki-laki", "Perempuan")[g$sex]),
             part("Kelompok Usia", k_age, data.table::fcase(g$age < 18, "<18", g$age < 40, "18-39", g$age < 60, "40-59", default = ">=60")),
             part("Segmentasi", g$seg %in% 1:5, unname(seg_map[as.character(g$seg)])),
             part("Kelas Rawat", g$kelas %in% 1:3, c("Kelas I", "Kelas II", "Kelas III")[g$kelas]),
             part("Pulau", !is.na(g$prov), lv_isl))
  L <- L[!is.na(level)]
  gen <- L[, .(w = sum(w)), by = .(chr, level)][, pct := round_half_up(100 * w / sum(w), 1), by = chr]
  o <- col_long(pt) |> dplyr::rename(Overall = pct)
  rj <- col_long(dplyr::filter(pt, n_rjtl > 0)) |> dplyr::rename(RJTL = pct)
  ri <- col_long(dplyr::filter(pt, any_inp)) |> dplyr::rename(RITL = pct)
  gp <- as.data.frame(gen) |> dplyr::transmute(char = chr, level, GeneralPop = pct)
  A$table1 <- rj |> dplyr::full_join(ri, by = c("char", "level")) |> dplyr::full_join(o, by = c("char", "level")) |>
    dplyr::full_join(gp, by = c("char", "level")) |> dplyr::arrange(char, dplyr::desc(Overall))
  A$table1_n <- data.frame(kolom = c("RJTL", "RITL", "Overall", "GenPop"), raw = c(sum(pt$n_rjtl > 0), sum(pt$any_inp), N, as.numeric(nrow(genm))))
  A$repr_index <- A$table1 |> dplyr::filter(!is.na(GeneralPop) & GeneralPop > 0) |> dplyr::mutate(repr = round(Overall / GeneralPop, 2))

  # --- regular sample: population trend (hospital) and primary care --------------------------------------------------
  tick("regular sample: hospital trend")
  r <- cl$r_fkrtl[year >= YR_LO & year <= YR_HI]
  # Principal diagnosis of a claim. C4 (decision 2 of the orchestrator): the first filled of FKL15A, FKL16, FKL17A, FKL18, because FKL15A
  # is empty in 2015 and 2016 (and in part of 2017 and 2018) in the regular sample. Parity mode keeps FKL15A alone (bundle of 29 Aug 2026).
  filled <- function(x) !is.na(x) & trim_sql(x) != ""
  pd <- if (parity_mode()) toupper(r$FKL15A) else
    data.table::fcase(filled(r$FKL15A), toupper(r$FKL15A), filled(r$FKL16), toupper(r$FKL16),
                      filled(r$FKL17A), toupper(r$FKL17A), filled(r$FKL18), toupper(r$FKL18), default = NA_character_)
  prim <- rx(substr(pd, 1, 3), "^E1[0-4]")                                             # diabetes as the principal diagnosis
  case <- (prim | rx(toupper(r$SDX), "E1[0-4]")) %in% TRUE                              # D1 on the regular sample (principal or secondary)
  v <- data.table(pid = r$PSTV01[case], yr = as.integer(r$year[case]), w = r$PSTV15[case], prim = prim[case] %in% TRUE)
  # Case of the objects that count claims and patients over all years (coverage by primary care and hospital, Table B.6; hospital spending, Table H.1).
  # The editions of 3 July and 29 August counted a claim when diabetes appears in ANY of FKL15A, FKL16, FKL17A, FKL18 or SDX (themecase_fkrtl of the
  # thematic reports), and for the spending left out the Z09 follow-up claims. That scope is a method choice and is kept for these two exhibits
  # (README, notes for the PI); the same two objects under the case of the trend (C4) are kept as `*_c4`, the sensitivity of the paper.
  fam3 <- function(x) substr(toupper(trim_sql(x)), 1, 3)
  # A claim whose admission diagnosis is a Z09 follow-up and whose diabetes appears only in FKL17A or FKL18 is left out (z09_exclude_safe of the thematic reports).
  z09_only <- (fam3(r$FKL15A) == "Z09") %in% TRUE & !((rx(fam3(r$FKL16), "^E1[0-4]") | rx(toupper(r$SDX), "(^|[^A-Z])E1[0-4]")) %in% TRUE)
  any_all <- ((rx(fam3(r$FKL15A), "^E1[0-4]") | rx(fam3(r$FKL16), "^E1[0-4]") | rx(fam3(r$FKL17A), "^E1[0-4]") | rx(fam3(r$FKL18), "^E1[0-4]") | rx(toupper(r$SDX), "(^|[^A-Z])E1[0-4]")) %in% TRUE)
  # Hospital spending of the regular sample (the series of Table H.1): claims of the case with an amount above zero
  cst_r <- r[[cl$cost_field]]
  cost_of <- function(case_x) { kc <- case_x & !is.na(cst_r) & cst_r > 0
    as.data.frame(data.table(yr = as.integer(r$year[kc]), cst = cst_r[kc], w = r$PSTV15[kc])[
      , .(n_claims_raw = as.numeric(.N), cost_bil_insample = round(sum(cst) / 1e9, 1), cost_bil_proj = round(sum(cst * w) / 1e9, 1),
          mean_cost = round(mean(cst), 0)), by = yr][order(yr)]) }
  A$cost_year_reg <- cost_of(any_all & !z09_only); A$cost_year_reg_c4 <- cost_of(case)
  A$cost_latest_year <- max(A$cost_year_reg$yr)
  A$cost_latest_bil_proj <- A$cost_year_reg$cost_bil_proj[A$cost_year_reg$yr == A$cost_latest_year]
  A$cost_latest_bil_insm <- A$cost_year_reg$cost_bil_insample[A$cost_year_reg$yr == A$cost_latest_year]
  vr <- v[, .(w = max(w), prim = any(prim)), by = .(pid, yr)]                           # one row per patient and year
  A$reg_trend <- as.data.frame(vr[, .(raw = as.numeric(.N), wt = round_half_up(sum(w)), raw_prim = as.numeric(sum(prim)),
                                      wt_prim = if (any(prim)) round_half_up(sum(w[prim])) else NA_real_), by = yr][order(yr)])
  tick("regular sample: primary care")
  pieces <- lapply(cl$r_fktp, function(x) {
    dxcol <- if ("FKP14A" %in% names(x)) x$FKP14A else x$FKP15                          # per partition, as the engine chose by column
    sel <- (rx(toupper(substr(trim_sql(dxcol), 1, 3)), "^E1[0-4]") %in% TRUE)
    y <- yr_of(x$date_kap[sel]); ok <- !is.na(y) & y >= YR_LO & y <= YR_HI
    data.table(yr = y[ok], pid = x$PSTV01[sel][ok], w = x$PSTV15[sel][ok], dx3 = toupper(substr(trim_sql(dxcol), 1, 3))[sel][ok])
  })
  u <- data.table::rbindlist(pieces)
  # C1: one weight per patient and year (the old engine summed the weight of every claim row = weighted visits); parity mode keeps that.
  up <- if (parity_mode()) u else u[, .(w = max(w)), by = .(yr, pid)]
  A$fktp_year <- as.data.frame(up[, .(raw = as.numeric(data.table::uniqueN(pid)), wt = round_half_up(sum(w))), by = yr][order(yr)])
  A$prolanis <- data.frame(dm_fktp_pts = as.numeric(data.table::uniqueN(u$pid)))
  # Pillar B of the earlier editions: diagnosis mix at primary care and coverage of the patients by primary care and hospital (regular sample)
  A$b_dxmix <- as.data.frame(u[, .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = dx3][order(-raw)])
  # coverage of the patients by primary care and hospital: a patient is "hospital" with a claim of the case in any year, "primary care" with a visit coded E10-E14
  pk <- u[, .(w_tp = max(w)), by = pid]
  cov_of <- function(case_x) {
    pf <- data.table(pid = r$PSTV01[case_x], w = r$PSTV15[case_x])[, .(w_fk = max(w)), by = pid]
    pa <- merge(pf, pk, by = "pid", all = TRUE)
    pa[, `:=`(cls = data.table::fcase(!is.na(w_fk) & !is.na(w_tp), "FKTP + FKRTL (keduanya)", is.na(w_fk), "FKTP saja", default = "FKRTL saja"), w = pmax(w_fk, w_tp, na.rm = TRUE))]
    bc <- pa[, .(raw = as.numeric(.N), wt = round_half_up(sum(w))), by = cls][order(-raw)]
    bc[, pct := round_half_up(100 * raw / sum(raw), 1)]                                  # shares of unique patients (sample)
    bc }
  bc <- cov_of(any_all); bc4 <- cov_of(case)
  A$b_coverage <- as.data.frame(bc[, .(kelas = cls, raw, wt, pct)]); A$b_coverage_c4 <- as.data.frame(bc4[, .(kelas = cls, raw, wt, pct)])
  A$b_gatekeeping <- data.frame(pct_touched_fktp = round_half_up(sum(bc$pct[bc$cls != "FKRTL saja"]), 1), pct_fkrtl_only = bc$pct[bc$cls == "FKRTL saja"])
  # DJSN: JKN members per year (denominator of the per-100,000 rates).
  djsn <- data.frame(yr = 2015:2024, jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
  A$reg_rate <- A$reg_trend |> dplyr::left_join(djsn, by = "yr") |> dplyr::mutate(per100k = round(wt / jkn * 1e5, 1), per100k_prim = round(wt_prim / jkn * 1e5, 1))
  A$acsc_rate <- A$acsc_year |> dplyr::left_join(djsn, by = "yr") |> dplyr::mutate(per100k = round(wt / jkn * 1e5, 1))

  # --- continuity of care: distinct calendar years with at least one diabetes claim ----------------------------------
  tick("continuity of care")
  nyp <- dv[, .(ny = as.numeric(data.table::uniqueN(yr))), by = pid]
  nyp[, band := data.table::fcase(ny == 1, "1 tahun", ny == 2, "2 tahun", ny >= 3 & ny <= 4, "3-4 tahun", ny >= 5 & ny <= 6, "5-6 tahun", default = "7+ tahun")]
  LV <- c("1 tahun", "2 tahun", "3-4 tahun", "5-6 tahun", "7+ tahun")
  A$continuity <- as.data.frame(nyp[, .(raw = as.numeric(.N)), by = band]) |> dplyr::mutate(band = factor(band, levels = LV)) |>
    dplyr::arrange(band) |> dplyr::mutate(pct = round(100 * raw / sum(raw), 1))
  ny_pp <- data.frame(pid = format(nyp$pid, scientific = FALSE, trim = TRUE), ny = nyp$ny)
  pt <- pt |> dplyr::left_join(ny_pp, by = "pid") |>
    dplyr::mutate(cont_band = factor(dplyr::case_when(ny == 1 ~ "1 tahun", ny == 2 ~ "2 tahun", ny <= 4 ~ "3-4 tahun", ny <= 6 ~ "5-6 tahun", TRUE ~ "7+ tahun"), levels = LV))
  A$continuity_comp <- pt |> dplyr::filter(!is.na(cont_band)) |> dplyr::group_by(cont_band) |>
    dplyr::summarise(n = dplyr::n(), mean_comp = round(stats::weighted.mean(ncomp, w, na.rm = TRUE), 2), pct_inp = round(100 * stats::weighted.mean(as.numeric(any_inp), w, na.rm = TRUE), 1),
                     mean_cost = round(stats::weighted.mean(total_cost, w, na.rm = TRUE)), .groups = "drop")
  A$pt <- pt
  tick("objects of the 3 July and 29 August editions (source code lost)")
  A <- make_tables_ed3(cl, A)
  tick("tables done")
  A
}
