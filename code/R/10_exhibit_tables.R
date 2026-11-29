# Step 10. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook)
# through ex_tab() of R/06_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption
# in the text. Reads the objects of R/05_objects.R and R/08_numbers.R.

# ---- Foundation: cohort and characteristics --------------------------------------------------------------------------------------
# flow from the sampled members of the thematic cohort to the analysis cohort (raw sample numbers); reads A$cohort_flow; writes outputs/tables/cohort.csv.
t_cohort <- function() { cf <- A$cohort_flow
  ex_tab(data.frame(Stage = c("Members of the thematic cohort (sampled)", "Patients with at least one hospital claim coded E10-E14", "Of whom with at least one inpatient admission"),
                    `Patients (sample)` = c(cf$member_cohort, cf$dm_patients, cf$inpatient_pts), check.names = FALSE), "cohort", digits = list(`Patients (sample)` = 0)) }
# characteristics of patients (outpatient, inpatient, all) against the general JKN population, column per cent; reads A$table1; writes outputs/tables/characteristics.csv.
t_characteristics <- function() {
  d <- A$table1 |> dplyr::select(char, level, RJTL, RITL, Overall, GeneralPop)
  ex_tab(d, "characteristics", labels = list(char = "Characteristic", level = "Category", RJTL = "Outpatient (%)", RITL = "Inpatient (%)", Overall = "All patients (%)", GeneralPop = "General JKN population (%)"),
         digits = list(RJTL = 1, RITL = 1, Overall = 1, GeneralPop = 1)) }
t_sub_age <- function() { d <- pt |> dplyr::filter(!is.na(subgroup), !is.na(age_kat)) |> dplyr::count(Subgroup = subgroup, age_kat, wt = w, name = "wt") |> tidyr::pivot_wider(names_from = age_kat, values_from = wt, values_fill = 0)
  ex_tab(d, "sub-age", digits = setNames(rep(list(0), ncol(d) - 1), names(d)[-1])) }
t_pyramid <- function() { d <- A$pyramid |> tidyr::pivot_wider(names_from = sex_lab, values_from = wt, values_fill = 0) |> dplyr::rename(`Age group` = ab)
  ex_tab(d, "pyramid", digits = list(Male = 0, Female = 0)) }
t_geo_island <- function() ex_tab(A$geo_island |> dplyr::filter(!is.na(island)) |> dplyr::arrange(dplyr::desc(wt)), "geo-island",
  labels = list(island = "Island", wt = "Patients (weighted)", raw = "Patients (sample)", pct = "%"), digits = list(wt = 0, raw = 0, pct = 1))
t_geo_prov <- function() ex_tab(A$geo_prov |> dplyr::filter(!is.na(island), !is.na(prov_name)) |> dplyr::arrange(dplyr::desc(wt)) |> head(15) |> dplyr::select(prov_name, island, wt, raw, pct), "geo-prov",
  labels = list(prov_name = "Province", island = "Island", wt = "Patients (weighted)", raw = "Patients (sample)", pct = "%"), digits = list(wt = 0, raw = 0, pct = 1))
t_stable <- function() ex_tab(A$stable_sub$compare, "stable", labels = list(cohort = "Group", n = "Patients (sample)", any_inp = "Ever inpatient (%)", c_nephro = "Nephropathy (%)", c_retino = "Retinopathy (%)",
  c_neuro = "Neuropathy (%)", k_ht = "Hypertension (%)"), digits = list(n = 0, any_inp = 1, c_nephro = 1, c_retino = 1, c_neuro = 1, k_ht = 1))

# ---- Trend, primary care, continuity (Pillar B) ---------------------------------------------------------------------------------
# served rate per 100,000 members, both definitions; reads A$reg_rate; writes outputs/tables/served-rate.csv.
t_served_rate <- function() ex_tab(A$reg_rate |> dplyr::select(yr, raw, wt, raw_prim, wt_prim, jkn, per100k, per100k_prim), "served-rate",
  labels = list(yr = "Year", raw = "Patients (sample)", wt = "Patients (weighted)", raw_prim = "Principal diagnosis (sample)", wt_prim = "Principal diagnosis (weighted)", jkn = "JKN members", per100k = "Rate per 100,000",
                per100k_prim = "Rate per 100,000, principal diagnosis only"), digits = list(raw = 0, wt = 0, raw_prim = 0, wt_prim = 0, jkn = 0, per100k = 1, per100k_prim = 1))
t_reg_trend <- function() ex_tab(A$reg_trend, "reg-trend", labels = list(yr = "Year", raw = "Patients (sample)", wt = "Patients (weighted)", raw_prim = "Principal diagnosis (sample)", wt_prim = "Principal diagnosis (weighted)"),
  digits = list(raw = 0, wt = 0, raw_prim = 0, wt_prim = 0))
t_fktp_year <- function() ex_tab(A$fktp_year, "fktp-year", labels = list(yr = "Year", raw = "Patients (sample)", wt = "Patients (weighted)"), digits = list(raw = 0, wt = 0))
t_continuity <- function() ex_tab(A$continuity |> dplyr::mutate(band = as.character(band)), "continuity", labels = list(band = "Calendar years with a claim", raw = "Patients (sample)", pct = "%"), digits = list(raw = 0, pct = 1))
t_cont_comp <- function() ex_tab(A$continuity_comp |> dplyr::mutate(cont_band = as.character(cont_band)), "cont-comp", labels = list(cont_band = "Calendar years with a claim", n = "Patients (sample)",
  mean_comp = "Mean microvascular complications", pct_inp = "Ever admitted (%)", mean_cost = "Mean cost (rupiah)"), digits = list(n = 0, mean_comp = 2, pct_inp = 1, mean_cost = 0))
t_coverage <- function() ex_tab(A$b_coverage, "coverage", labels = list(kelas = "Level of care", raw = "Patients (sample)", wt = "Patients (weighted)", pct = "%"), digits = list(raw = 0, wt = 0, pct = 1))
t_dxmix <- function() ex_tab(A$b_dxmix, "dxmix", labels = list(dx3 = "ICD-10 code", raw = "Visits (sample)", wt = "Visits (weighted)"), digits = list(raw = 0, wt = 0))

# ---- Hospital care (Pillar C) ---------------------------------------------------------------------------------------------------
t_util_year <- function() ex_tab(A$util_year |> dplyr::arrange(yr, lvl) |> dplyr::select(yr, lvl, raw, wt), "util-year", labels = list(yr = "Year", lvl = "Setting", raw = "Claims (sample)", wt = "Claims (weighted)"), digits = list(raw = 0, wt = 0))
t_los <- function() ex_tab(A$los_sub |> dplyr::mutate(subgroup = ifelse(is.na(subgroup), SEC_ONLY, as.character(subgroup))), "los", labels = list(subgroup = "Subgroup", n = "Inpatient claims", mean_los = "Mean stay (days)", med = "Median stay (days)"),
  digits = list(n = 0, mean_los = 1, med = 0))
t_severity <- function() ex_tab(A$severity |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1)), "severity", labels = list(sev = "Severity", raw = "Claims (sample)", wt = "Claims (weighted)", pct = "%"), digits = list(raw = 0, wt = 0, pct = 1))
t_inp_dx <- function() { il <- utils::read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE) |> dplyr::rename(disease = name)
  d <- A$inp_dx |> dplyr::filter(icd3 != "", nchar(icd3) == 3) |> head(12) |> dplyr::left_join(il, by = "icd3") |> dplyr::select(icd3, disease, raw, wt)
  ex_tab(d, "inp-dx", labels = list(icd3 = "ICD-10", disease = "Disease", raw = "Claims (sample)", wt = "Claims (weighted)"), digits = list(raw = 0, wt = 0)) }

# ---- Spending, referral, geography (Pillars D and E) ----------------------------------------------------------------------------
t_cost_sub <- function() ex_tab(A$cost_sub |> dplyr::mutate(subgroup = ifelse(is.na(subgroup), SEC_ONLY, as.character(subgroup))), "cost-sub", labels = list(subgroup = "Subgroup", setting = "Setting", n = "Claims (sample)",
  bil = "Spending (billion rupiah)", mean = "Mean per claim (rupiah)"), digits = list(n = 0, bil = 1, mean = 0))
t_mean_cost <- function() ex_tab(A$cost_sub |> dplyr::filter(!is.na(subgroup)) |> dplyr::select(subgroup, setting, mean, n), "mean-cost", labels = list(subgroup = "Subgroup", setting = "Setting", mean = "Mean per claim (rupiah)", n = "Claims (sample)"), digits = list(mean = 0, n = 0))
t_ref_gate <- function() ex_tab(A$ref_gate, "ref-gate", labels = list(yr = "Year", lvl = "Setting", n = "Hospital claims", n_gate = "With a referral number", pct_gate = "%"), digits = list(n = 0, n_gate = 0, pct_gate = 1))
t_ref_type <- function() ex_tab(A$ref_type |> dplyr::filter(pct >= 0.2), "ref-type", labels = list(referrer = "Referrer type", raw = "Claims (sample)", wt = "Claims (weighted)", pct = "%"), digits = list(raw = 0, wt = 0, pct = 1))
t_ref_geo <- function() ex_tab(data.frame(Flow = c("Within the same district", "Other district, same province", "Other province"), `Share of claims (%)` = c(A$ref_geo$pct_same_kab, A$ref_geo$pct_cross_kab, A$ref_geo$pct_cross_prov), check.names = FALSE), "ref-geo", digits = list(`Share of claims (%)` = 1))
t_resfac <- function() ex_tab(data.frame(Flow = c("Treated in the district of residence", "Other district, same province", "Other province"), `Share of claims (%)` = c(A$geo_resfac$pct_same_kab, A$geo_resfac$pct_cross_kab, A$geo_resfac$pct_cross_prov), check.names = FALSE), "resfac", digits = list(`Share of claims (%)` = 1))
t_outdistrict <- function() ex_tab(A$geo_outdistrict |> dplyr::filter(!is.na(island)), "outdistrict", labels = list(island = "Island of residence", n = "Hospital claims", cross_prov = "Served in another province", pct_cross_prov = "%"), digits = list(n = 0, cross_prov = 0, pct_cross_prov = 1))
t_deserts <- function() ex_tab(A$service_deserts |> dplyr::filter(!is.na(prov_name), per_1000 > 0) |> head(12) |> dplyr::select(prov_name, island, served_wt, member_wt, per_1000, ratio_vs_best), "deserts",
  labels = list(prov_name = "Province", island = "Island", served_wt = "Patients served (weighted)", member_wt = "JKN members (weighted)", per_1000 = "Per 1,000 members", ratio_vs_best = "Times lower than the highest province"),
  digits = list(served_wt = 0, member_wt = 0, per_1000 = 1, ratio_vs_best = 1))

# ---- Complications and outcomes (Pillar F) --------------------------------------------------------------------------------------
t_complications <- function() ex_tab(A$complications, "complications", labels = list(Komplikasi = "Complication", n_pts = "Patients (sample)", wt_pts = "Patients (weighted)", pct = "% of patients"), digits = list(n_pts = 0, wt_pts = 0, pct = 1))
t_comp_count <- function() ex_tab(A$comp_count |> dplyr::mutate(cc = as.character(cc)), "comp-count", labels = list(cc = "Number of complications", wt = "Patients (weighted)", pct = "%"), digits = list(wt = 0, pct = 1))
.wide_pct <- function(d, name) { w <- d |> dplyr::mutate(g = as.character(g)) |> dplyr::select(condition, g, pct) |> tidyr::pivot_wider(names_from = g, values_from = pct); ex_tab(w |> dplyr::rename(Condition = condition), name, digits = setNames(rep(list(1), ncol(w) - 1), names(w)[-1])) }
t_comp_age <- function() .wide_pct(.flag_pct("age_kat", COMP_FLAGS), "comp-age")
t_comp_sub <- function() .wide_pct(.flag_pct("subgroup", COMP_FLAGS), "comp-sub")
t_outcomes <- function() {
  d <- data.frame(Indicator = c("Avoidable admissions, share of all admissions of cohort members", "Avoidable admissions per 100,000 JKN members, 2024", "Readmission within 30 days of an inpatient claim",
      "Claims in an amputation group of INA-CBG", "Claims with a peripheral circulatory complication (E1x.5)", "Patients with ketoacidosis", "Patients with coma (E1x.0)", "Crude mortality, year of death recorded in the member file"),
    Value = c(pct(A$acsc$pct), f(A$acsc_rate$per100k[A$acsc_rate$yr == 2024], 0), pct(A$readmit$readmit30), fmt(A$amput$n_inacbg), fmt(A$amput$n_e1x5),
              pct(A$complications$pct[grepl("Ketoacidosis", A$complications$Komplikasi)]), pct(A$complications$pct[grepl("Coma", A$complications$Komplikasi)]), pct(A$mort$crude)))
  ex_tab(d, "outcomes", right = "Value") }
t_mort_inhosp <- function() ex_tab(A$mort_inhosp, "mort-inhosp", labels = list(yr = "Year", raw = "Claims (sample)", wt = "Claims (weighted)"), digits = list(raw = 0, wt = 0))
t_acsc_rate <- function() ex_tab(A$acsc_rate |> dplyr::select(yr, raw, wt, jkn, per100k), "acsc-rate", labels = list(yr = "Year", raw = "Claims (sample)", wt = "Claims (weighted)", jkn = "JKN members", per100k = "Per 100,000 members"), digits = list(raw = 0, wt = 0, jkn = 0, per100k = 1))
t_amput <- function() ex_tab(data.frame(Component = c("Claims in an amputation group of INA-CBG", "Claims with a peripheral circulatory complication (E1x.5)"), Claims = c(A$amput$n_inacbg, A$amput$n_e1x5)), "amput", digits = list(Claims = 0))
t_cascade_ski <- function() ex_tab(A$cascade_ski |> dplyr::mutate(step = as.character(step)), "cascade-ski", labels = list(step = "Step", pct = "% of adults", gap_from_measured = "Gap from measured (points)", source = "Source"), digits = list(pct = 1, gap_from_measured = 1))

# ---- Comorbidity (Pillar G) -----------------------------------------------------------------------------------------------------
t_comorbid <- function() ex_tab(A$comorbid, "comorbid", labels = list(Komorbiditas = "Comorbidity", n_pts = "Patients (sample)", pct = "% of patients"), digits = list(n_pts = 0, pct = 1))
t_com_age <- function() .wide_pct(.flag_pct("age_kat", COM_FLAGS), "com-age")
t_com_sub <- function() .wide_pct(.flag_pct("subgroup", COM_FLAGS), "com-sub")
t_cooccur <- function() { d <- A$cooccur |> dplyr::filter(!is.na(both_pct), row != col) |> dplyr::arrange(dplyr::desc(both_pct), row) |> head(15) |> dplyr::select(row, col, both_pct, n_both)
  ex_tab(d, "cooccur", labels = list(row = "Condition A", col = "Condition B", both_pct = "% with both", n_both = "Patients (weighted)"), digits = list(both_pct = 1, n_both = 0)) }

# ---- Economics (Pillar H) -------------------------------------------------------------------------------------------------------
t_cost_year <- function() ex_tab(A$cost_year_reg |> dplyr::select(yr, n_claims_raw, cost_bil_insample, cost_bil_proj, mean_cost), "cost-year",
  labels = list(yr = "Year", n_claims_raw = "Claims (sample)", cost_bil_insample = "Spending in the sample (billion rupiah)", cost_bil_proj = "National projection (billion rupiah)", mean_cost = "Mean per claim (rupiah)"),
  digits = list(n_claims_raw = 0, cost_bil_insample = 1, cost_bil_proj = 1, mean_cost = 0))
t_cbg <- function() ex_tab(A$cbg_top, "cbg", labels = list(cbg = "INA-CBG group", n = "Claims (sample)", bil = "Spending (billion rupiah)", mean = "Mean per claim (rupiah)"), digits = list(n = 0, bil = 0, mean = 0))
t_pareto <- function() ex_tab(A$pareto, "pareto", labels = list(top_pct = "Highest-cost patients (%)", share = "Share of total spending (%)"), digits = list(share = 1))
t_cost_by_comp <- function() ex_tab(A$cost_by_comp, "cost-by-comp", labels = list(cc = "Complication status", n = "Patients (sample)", mean_cost = "Mean cost per patient (rupiah)", pct_inp = "Ever admitted (%)"), digits = list(n = 0, mean_cost = 0, pct_inp = 1))
t_cost_percapita <- function() {
  a <- pt |> dplyr::filter(!is.na(age_kat)) |> dplyr::group_by(Category = as.character(age_kat)) |> dplyr::summarise(`Mean cost (rupiah)` = sum(w * total_cost, na.rm = TRUE) / sum(w[!is.na(total_cost)]), `Patients (sample)` = dplyr::n(), .groups = "drop") |> dplyr::mutate(Dimension = "Age group", .before = 1)
  s <- pt |> dplyr::filter(!is.na(seg_lab), seg_lab != "Missing") |> dplyr::group_by(Category = as.character(seg_lab)) |> dplyr::summarise(`Mean cost (rupiah)` = sum(w * total_cost, na.rm = TRUE) / sum(w[!is.na(total_cost)]), `Patients (sample)` = dplyr::n(), .groups = "drop") |> dplyr::mutate(Dimension = "Membership segment", .before = 1)
  ex_tab(dplyr::bind_rows(a, s), "cost-percapita", digits = list(`Mean cost (rupiah)` = 0, `Patients (sample)` = 0)) }

# ---- Equity (Pillar I), treatment gap (J) and arithmetic checks (Q) -----------------------------------------------------------
t_equity_seg <- function() ex_tab(A$equity_seg |> dplyr::select(segmen, pbi, n, mean_visits, pct_inp, mean_cost), "equity-seg", labels = list(segmen = "Segment", pbi = "Group", n = "Patients (sample)", mean_visits = "Mean visits",
  pct_inp = "Ever admitted (%)", mean_cost = "Mean cost (rupiah)"), digits = list(n = 0, mean_visits = 1, pct_inp = 1, mean_cost = 0))
t_equity_island <- function() ex_tab(A$equity_island |> dplyr::filter(!is.na(island)), "equity-island", labels = list(island = "Island", n = "Patients (sample)", wt = "Patients (weighted)", mean_visits = "Mean visits",
  pct_inp = "Ever admitted (%)", mean_cost = "Mean cost (rupiah)"), digits = list(n = 0, wt = 0, mean_visits = 1, pct_inp = 1, mean_cost = 0))
t_repr <- function() ex_tab(A$repr_index |> dplyr::filter(!is.na(repr)) |> dplyr::arrange(dplyr::desc(abs(repr - 1))) |> head(12) |> dplyr::select(char, level, Overall, GeneralPop, repr), "repr",
  labels = list(char = "Characteristic", level = "Category", Overall = "Patients (%)", GeneralPop = "General JKN population (%)", repr = "Index"), digits = list(Overall = 1, GeneralPop = 1, repr = 2))
t_served_rate_seg <- function() ex_tab(A$served_rate_seg$rate_tbl |> dplyr::select(segmen, served_wt, member_wt, per_1000), "served-rate-seg",
  labels = list(segmen = "Segment", served_wt = "Patients served (weighted)", member_wt = "JKN members (weighted)", per_1000 = "Per 1,000 members"), digits = list(served_wt = 0, member_wt = 0, per_1000 = 2))
t_ci <- function() ex_tab(data.frame(Measure = c("Visits per patient", "Ever admitted", "Number of complications"), `Concentration index` = c(A$ci_visits$CI, A$ci_inp$CI, A$ci_comp$CI), check.names = FALSE), "ci", digits = list(`Concentration index` = 3))
t_ses_gradient <- function() ex_tab(A$ses_gradient_inp$table, "ses-gradient", labels = list(seg = "Segment", n = "Patients (sample)", pct_pos = "Ever admitted (%, weighted)"), digits = list(n = 0, pct_pos = 1))
t_age_std <- function() ex_tab(A$age_std_seg, "age-std", labels = list(group = "Segment", crude_n = "Patients (weighted)", std_ratio = "Age-standardised ratio"), digits = list(crude_n = 0, std_ratio = 3))
t_gap <- function() ex_tab(data.frame(Step = c("Measured prevalence, adults", "Diagnosed by a physician", "Served by JKN, 2024"), `% of adults` = A$cascade_ski$pct, check.names = FALSE), "gap", digits = list(`% of adults` = 1))
t_validator <- function() { d <- A$validator
  # plain-word labels of the six checks, in the order of the checks (the values are unchanged)
  d$check <- c("Subgroups add up to the cohort total", "Weighted counts are at least the sample counts (subgroups)", "Column percentages of the characteristics table add up to about 100 (lowest sum of any characteristic)",
               "Patients of the cohort are at least as many as the patients with an admission", "Cumulative shares of spending lie between 0 and 100 and rise with the share of patients", "Percentages of patients with a complication lie between 0 and 100")
  nf <- function(x) ifelse(x %% 1 == 0, formatC(x, format = "d", big.mark = ","), formatC(x, format = "f", digits = 1))
  ex_tab(transform(d, observed = nf(observed), expected = nf(expected)), "validator", labels = list(check = "Check", observed = "Observed", expected = "Expected", status = "Status"), right = c("observed", "expected")) }

# ---- Appendix tables: sensitivity, billed against verified, objects rebuilt, exhibit map, corrections, revision history ------------
# coverage by level of care and hospital spending in 2024 under the wider scope of the earlier editions and under the scope of the trend; writes outputs/tables/sensitivity.csv
t_sensitivity <- function() {
  cv <- function(b) { b <- relab(b); setNames(b$pct, b$kelas) }
  a <- cv(A$b_coverage); b <- cv(A$b_coverage_c4)
  d <- data.frame(Measure = c("Patients with primary care and hospital records (%)", "Patients with primary care records only (%)", "Patients with hospital claims only (%)",
                              "Hospital claims 2024 (sample)", "Hospital spending 2024, national projection (billion rupiah)", "Mean verified amount per claim 2024 (rupiah)"),
    `Wider scope` = c(a[["Primary care and hospital"]], a[["Primary care only"]], a[["Hospital only"]], A$cost_year_reg$n_claims_raw[10], A$cost_year_reg$cost_bil_proj[10], A$cost_year_reg$mean_cost[10]),
    `Scope of the trend` = c(b[["Primary care and hospital"]], b[["Primary care only"]], b[["Hospital only"]], A$cost_year_reg_c4$n_claims_raw[10], A$cost_year_reg_c4$cost_bil_proj[10], A$cost_year_reg_c4$mean_cost[10]), check.names = FALSE)
  rowfmt <- function(x) ifelse(seq_along(x) <= 3, f(x, 1), f(x, 0))                       # shares with one decimal, counts and amounts as whole numbers
  d$`Wider scope` <- rowfmt(d$`Wider scope`); d$`Scope of the trend` <- rowfmt(d$`Scope of the trend`)
  ex_tab(d, "sensitivity", right = c("Wider scope", "Scope of the trend")) }
# spending per year on the billed and on the verified amount; reads data/frozen/cost_billed_vs_verified_2026-11-08.csv (parity run of 8 November 2026); writes outputs/tables/billed-verified.csv
t_billed_verified <- function() {
  b <- utils::read.csv("data/frozen/cost_billed_vs_verified_2026-11-08.csv")
  d <- data.frame(Year = b$yr, `Claims (sample)` = b$n_FKL48, `Billed (billion rupiah)` = b$bil_FKL47, `Verified (billion rupiah)` = b$bil_FKL48, `Difference (%)` = round(100 * (b$bil_FKL48 - b$bil_FKL47) / b$bil_FKL47, 2), check.names = FALSE)
  ex_tab(d, "billed-verified", digits = list(`Claims (sample)` = 0, `Billed (billion rupiah)` = 1, `Verified (billion rupiah)` = 1, `Difference (%)` = 2)) }
# the 24 objects of the earlier editions whose code was lost, how each was rebuilt and whether the rebuilt values equal the printed values; reads data/frozen/.../_check_rebuilt_objects.csv
t_objects_rebuilt <- function() {
  ck <- utils::read.csv("data/frozen/edition_2026-08-29_printed/_check_rebuilt_objects.csv", stringsAsFactors = FALSE)
  s <- stats::aggregate(cbind(equal, compared) ~ table + object, data = ck, FUN = sum)
  s$tab <- sub("^Table ([A-Z0-9.]+):.*$", "\\1", s$table)
  d <- data.frame(`Exhibit of the earlier edition` = paste("Table", s$tab), `Object` = s$object, `Values compared` = s$compared, `Equal to the printed value` = s$equal,
                  Result = ifelse(s$equal == s$compared, "Equal", "Different"), check.names = FALSE)
  ex_tab(d, "objects-rebuilt", digits = list(`Values compared` = 0, `Equal to the printed value` = 0)) }
t_exhibit_map <- function() { m <- utils::read.csv("data/exhibit_map.csv", stringsAsFactors = FALSE)
  ex_tab(setNames(m, c("Exhibit of the earlier edition", "Label in this paper", "Where")), "exhibit-map") }
# corrections and changes of numbers, earlier edition (printed) against this paper; reads the printed tables and list A; writes outputs/tables/corrections.csv
t_corrections <- function() {
  b1 <- printed("B.1"); rr <- A$reg_rate
  b3 <- printed("B.3"); fy <- A$fktp_year
  l2 <- printed("L0.2"); t1 <- A$table1
  gp <- function(ch, lv) t1$GeneralPop[t1$char == ch & t1$level == lv]; gpo <- function(ch, lv) pnum(l2[[6]][l2[[1]] == ch & l2[[2]] == lv])
  i3 <- printed("I.3"); ri <- A$repr_index
  rep_old <- function(ch, lv) pnum(i3[[5]][i3[[1]] == ch & i3[[2]] == lv]); rep_new <- function(ch, lv) ri$repr[ri$char == ch & ri$level == lv]
  e2 <- printed("E.2"); od <- A$geo_outdistrict
  row <- function(change, what, old, new) data.frame(Change = change, Quantity = what, `Earlier edition` = old, `This paper` = new, check.names = FALSE)
  d <- rbind(
    row("Principal diagnosis of the trend", "Served rate per 100,000 members, 2015", f(pnum(b1[[7]][1]), 1), f(rr$per100k[1], 1)),
    row("Principal diagnosis of the trend", "Served rate per 100,000 members, 2016", f(pnum(b1[[7]][2]), 1), f(rr$per100k[2], 1)),
    row("Principal diagnosis of the trend", "Served rate per 100,000 members, 2017", f(pnum(b1[[7]][3]), 1), f(rr$per100k[3], 1)),
    row("Principal diagnosis of the trend", "Served rate per 100,000 members, 2018", f(pnum(b1[[7]][4]), 1), f(rr$per100k[4], 1)),
    row("Principal diagnosis of the trend", "Weighted patients served, 2015", fmt(pnum(b1[[3]][1])), fmt(rr$wt[1])),
    row("Principal diagnosis of the trend", "Weighted patients served, 2016", fmt(pnum(b1[[3]][2])), fmt(rr$wt[2])),
    row("Patients and not visits in primary care", "Weighted patients seen in primary care, 2015", fmt(pnum(b3[[3]][1])), fmt(fy$wt[1])),
    row("Patients and not visits in primary care", "Weighted patients seen in primary care, 2024", fmt(pnum(b3[[3]][10])), fmt(fy$wt[10])),
    row("Unknown province left out of Maluku-Papua", "Share of Maluku-Papua among all JKN members (%)", f(gpo("Island", "Maluku-Papua"), 1), f(gp("Island", "Maluku-Papua"), 1)),
    row("Unknown province left out of Maluku-Papua", "Share of Java among all JKN members (%)", f(gpo("Island", "Java"), 1), f(gp("Island", "Java"), 1)),
    row("Unknown province left out of Maluku-Papua", "Representation index, Maluku-Papua", f(rep_old("Island", "Maluku-Papua"), 2), f(rep_new("Island", "Maluku-Papua"), 2)),
    row("Unknown province left out of Maluku-Papua", "Hospital claims of Maluku-Papua served in another province (%)", f(pnum(e2[[4]][e2[[1]] == "Maluku-Papua"]), 1), f(od$pct_cross_prov[!is.na(od$island) & od$island == "Maluku-Papua"], 1)),
    row("Claim-weighted mean amounts", "Mean verified amount per inpatient claim (rupiah)", fmt(5827018), fmt(N$mean_inp$value)),
    row("Claim-weighted mean amounts", "Mean verified amount per outpatient claim (rupiah)", fmt(204665), fmt(N$mean_out$value)))
  ex_tab(d, "corrections", right = c("Earlier edition", "This paper")) }
t_editions <- function() ex_tab(data.frame(
  Edition = c("1", "2", "3", "4", "5", "6"), Date = c("20 June 2026", "3 July 2026", "19 November 2026", "24 November 2026", "26 November 2026", "28 November 2026"),
  Change = c("First release of the analysis of the diabetes cohort and the regular sample, in Indonesian and English.",
             "Second release: English edition with the code of the exhibits; engine update of 29 August 2026 with the verified amount, the corrected severity levels and the continuity of care, without change of the text.",
             "Rewritten as a paper with an abstract, six research questions and hypotheses; every exhibit kept and placed; cleaning and all tables computed in R from the raw sample files; corrections of the table above; the 24 objects of the earlier edition whose code was lost rebuilt from their definition. English wording revised for the reader in a language pass with Codex Luna; 12 passages were corrected by hand after the pass.",
             "Reader language: builder terms and references to builder appendices removed from the reader's text; no number changed.",
             "English wording revised throughout under the ARC Editorial Standard (substantive prose edit). Numbers, exhibits and pages unchanged.",
             "JKN labels corrected from the BPJS dictionary: names of the three-character diagnoses in the table and figure of admission diagnoses and in the sentence that lists them; numbers unchanged."),
  check.names = FALSE), "editions")
t_strata <- function() ex_tab(A$strata, "strata", labels = list(subgroup = "Subgroup", weighted = "Patients (weighted)", raw = "Patients (sample)", pct = "%"), digits = list(weighted = 0, raw = 0, pct = 1))
