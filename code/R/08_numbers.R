# Step 8. The derived objects of the paper and the register of every number quoted in the text. Each number is computed once here from
# list A (or is an external figure, with its source on the same line) and registered with num(); the text reads it as N$key$text, so no
# number is typed by hand. Reads list A (R/05_objects.R) and the helpers of R/07_text_helpers.R; writes nothing (outputs/_numbers.csv is
# written at the end of the render).

n0 <- function(key, v) num(key, v, f(v, 0))                 # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))        # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))          # a number with decimals

## ---- Share of patients with a condition by group (the corrected computation of the tables of complications and comorbidity) --------------
# weighted share of the patients of each group with the condition (the earlier edition summed the sample count of patients by mistake, see the revision history)
prev_by <- function(group, flag) {
  pt |> dplyr::filter(!is.na(.data[[group]])) |> dplyr::group_by(g = .data[[group]]) |>
    dplyr::summarise(n = dplyr::n(), wsum = sum(w), posw = sum(w * .data[[flag]], na.rm = TRUE), .groups = "drop") |> dplyr::mutate(pct = round(100 * posw / wsum, 1)) }

## ---- External figures (source on the line) --------------------------------------------------------------------------------
JKN_M <- c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86)   # JKN members at year end, millions (agency and national social security council, as used by the earlier editions; no source file in the folder)
num("idf_pct", 10.5, "10.5%"); num("idf_n", 536.6, "536.6"); num("idf_2045", 783.2, "783.2")        # IDF Diabetes Atlas 10th edition (Sun et al. 2022): adults 20-79 years, 2021 and 2045
num("nrcd_n", 828, "828")                                                                               # NCD-RisC (Lancet 2024): adults aged 18 years and older with diabetes in 2022, millions
SKI_MEAS <- 11.7; SKI_DIAG <- 2.2
num("ski_meas", SKI_MEAS, pct(SKI_MEAS, 1))                                                           # Indonesia Health Survey 2023: diabetes by blood glucose measurement (Ministry of Health fact sheet)
num("ski_diag", SKI_DIAG, pct(SKI_DIAG, 1))                                                           # Indonesia Health Survey 2023: diabetes diagnosed by a physician, age 15 years and older (reported from the survey; not re-read in the official table)
num("pratama_claims", 8.23, "8.23")                                                                     # IDR trillion of JKN claims for diabetes in 2022 (Pratama and Dartanto 2026, abstract)
num("jkn15", JKN_M[1], f(JKN_M[1], 0)); num("jkn24", JKN_M[10], f(JKN_M[10], 0))

## ---- Cohort ---------------------------------------------------------------------------------------------------------------------
n0("n_members", A$cohort_flow$member_cohort); n0("n_cohort", A$cohort_flow$dm_patients); n0("n_inp_pts", A$cohort_flow$inpatient_pts)
cy <- A$util_year |> dplyr::group_by(yr) |> dplyr::summarise(n = sum(raw), .groups = "drop")
n0("n_claims2022", cy$n[cy$yr == 2022]); n0("n_claims2023", cy$n[cy$yr == 2023]); n0("n_claims2024", cy$n[cy$yr == 2024])
d1("w_total", sum(A$strata$weighted) / 1e6, 2)
sg <- function(s) A$strata$pct[as.character(A$strata$subgroup) == s]
p1("t2_share", sg(SUBGROUPS[1])); p1("t1_share", sg(SUBGROUPS[2])); p1("oth_share", sg(SUBGROUPS[3])); p1("e12_share", sg(SUBGROUPS[4]))
n0("n_stable", A$stable_sub$n_stable)
stc <- A$stable_sub$compare; ALL <- 1; STB <- 2
p1("all_nephro", stc$c_nephro[ALL]); p1("stab_nephro", stc$c_nephro[STB]); p1("all_neuro", stc$c_neuro[ALL]); p1("stab_neuro", stc$c_neuro[STB]); p1("all_ht", stc$k_ht[ALL]); p1("stab_ht", stc$k_ht[STB])

## ---- RQ1: trend, served rate, cascade ---------------------------------------------------------------------------------------------
rr <- A$reg_rate
n0("reg15", rr$wt[1]); n0("reg24", rr$wt[10]); d1("reg_fold", rr$wt[10] / rr$wt[1], 1)
d1("rate15", rr$per100k[1]); d1("rate19", rr$per100k[5]); d1("rate20", rr$per100k[6]); d1("rate21", rr$per100k[7]); d1("rate24", rr$per100k[10]); d1("rate_fold", rr$per100k[10] / rr$per100k[1], 1)
d1("prim15", rr$per100k_prim[1]); d1("prim24", rr$per100k_prim[10]); p1("prim_share24", 100 * rr$per100k_prim[10] / rr$per100k[10], 0)
OLD_B1 <- printed("B.1"); d1("old_rate15", pnum(OLD_B1[[7]][1]))                                       # rate of 2015 printed in the earlier edition (admission diagnosis alone)
cs <- A$cascade_ski; p1("served_mem", cs$pct[3]); d1("gap_pts", cs$gap_from_measured[3])
U18 <- A$table1$GeneralPop[A$table1$char == "Age group" & A$table1$level == "Under 18"]
SERVED_ADULT <- rr$per100k[10] / (1 - U18 / 100) / 1000                                                  # per cent of members aged 18 years or more
p1("served_adult", SERVED_ADULT); p1("served_vs_diag", 100 * SERVED_ADULT / SKI_DIAG, 0)

## ---- RQ2: profile --------------------------------------------------------------------------------------------------------------------
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
for (k in list(c("age60", "Age group", "60 or more"), c("age1839", "Age group", "18-39"), c("fem", "Sex", "Female"), c("java", "Island", "Java"), c("mp", "Island", "Maluku-Papua"),
               c("pbpu", "Membership segment", "PBPU (self-paying)"), c("bp", "Membership segment", "Non-workers (BP)"), c("apbn", "Membership segment", "PBI central government (APBN)"),
               c("k1", "Ward class", "Class I"), c("k3", "Ward class", "Class III"))) {
  p1(paste0(k[1], "_pat"), t1v(k[2], k[3], "Overall")); p1(paste0(k[1], "_gen"), t1v(k[2], k[3], "GeneralPop")) }
rv <- function(ch, lv) A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv]
d1("ri_bp", rv("Membership segment", "Non-workers (BP)"), 2); d1("ri_60", rv("Age group", "60 or more"), 2); d1("ri_pbpu", rv("Membership segment", "PBPU (self-paying)"), 2)
d1("ri_1839", rv("Age group", "18-39"), 2); d1("ri_apbn", rv("Membership segment", "PBI central government (APBN)"), 2)
pyr <- function(ab, s) n0_val <- A$pyramid$wt[A$pyramid$ab == ab & A$pyramid$sex_lab == s]
n0("pyr_f50", pyr("50-59", "Female")); n0("pyr_m50", pyr("50-59", "Male")); n0("pyr_f60", pyr("60-69", "Female")); n0("pyr_m60", pyr("60-69", "Male"))
gpv <- A$geo_prov |> dplyr::arrange(dplyr::desc(wt))
p1("top3_java", sum(gpv$pct[1:3])); p1("prov1", gpv$pct[1]); p1("prov2", gpv$pct[2]); p1("prov3", gpv$pct[3])

## ---- RQ3: pathway --------------------------------------------------------------------------------------------------------------------
fy <- A$fktp_year; n0("fktp15", fy$wt[1]); n0("fktp24", fy$wt[10]); d1("fktp_fold", fy$wt[10] / fy$wt[1], 1)
dm <- A$b_dxmix; n0("dx_total", sum(dm$raw)); p1("dx_e11", 100 * dm$raw[dm$dx3 == "E11"] / sum(dm$raw)); p1("dx_e10", 100 * dm$raw[dm$dx3 == "E10"] / sum(dm$raw)); p1("dx_e14", 100 * dm$raw[dm$dx3 == "E14"] / sum(dm$raw))
cv <- A$b_coverage; cvp <- function(s) cv$pct[cv$kelas == s]
p1("cov_both", cvp("Primary care and hospital")); p1("cov_fktp", cvp("Primary care only")); p1("cov_fkrtl", cvp("Hospital only")); p1("cov_touch", A$b_gatekeeping$pct_touched_fktp)
uy <- A$util_year; uyv <- function(y, l) uy$wt[uy$yr == y & uy$lvl == l]
p1("out_share24", 100 * uyv(2024, "Outpatient") / (uyv(2024, "Outpatient") + uyv(2024, "Inpatient"))); n0("out24", uyv(2024, "Outpatient")); n0("inp24", uyv(2024, "Inpatient"))
ls_ <- A$los_sub; d1("los_mean", sum(ls_$n * ls_$mean_los) / sum(ls_$n), 1); n0("los_med", stats::median(ls_$med))
sv <- A$severity; svp <- function(s) 100 * sv$wt[sv$sev == s] / sum(sv$wt); p1("sev_mild", svp("Mild")); p1("sev_mod", svp("Moderate")); p1("sev_sev", svp("Severe"))
idx <- A$inp_dx; n0("inp_e11", idx$wt[idx$icd3 == "E11"]); n0("inp_e14", idx$wt[idx$icd3 == "E14"]); n0("inp_e10", idx$wt[idx$icd3 == "E10"]); n0("inp_i50", idx$wt[idx$icd3 == "I50"])
rg <- A$ref_gate; rgv <- function(y, l) rg$pct_gate[rg$yr == y & rg$lvl == l]
p1("gate_out18", rgv(2018, "Outpatient")); p1("gate_out19", rgv(2019, "Outpatient")); p1("gate_out20", rgv(2020, "Outpatient")); p1("gate_out23", rgv(2023, "Outpatient")); p1("gate_inp19", rgv(2019, "Inpatient"))
rt <- A$ref_type; rtp <- function(s) rt$pct[rt$referrer == s]
p1("ref_pusk", rtp("Puskesmas (primary care)")); p1("ref_clinic", rtp("Primary clinic")); p1("ref_hosp", rtp("Hospital")); p1("ref_gp", rtp("General practitioner or private practice"))
p1("ref_same", A$ref_geo$pct_same_kab); p1("ref_prov", A$ref_geo$pct_cross_prov)
p1("res_same", A$geo_resfac$pct_same_kab); p1("res_cross", A$geo_resfac$pct_cross_kab); p1("res_prov", A$geo_resfac$pct_cross_prov)
od <- A$geo_outdistrict |> dplyr::filter(!is.na(island)); p1("out_mp", od$pct_cross_prov[od$island == "Maluku-Papua"]); p1("out_java", od$pct_cross_prov[od$island == "Java"])
sd <- A$service_deserts |> dplyr::filter(!is.na(prov_name), per_1000 > 0)
d1("des_low", min(sd$per_1000), 2); d1("des_high", max(sd$per_1000), 1); num("des_best", sd$prov_name[which.max(sd$per_1000)], sd$prov_name[which.max(sd$per_1000)])

## ---- RQ4: continuity, complications, outcomes -----------------------------------------------------------------------------------------
ct <- A$continuity; cc <- A$continuity_comp
p1("cont1", ct$pct[1]); p1("cont7", ct$pct[5]); d1("cc1", cc$mean_comp[1], 2); d1("cc7", cc$mean_comp[5], 2); p1("inp1", cc$pct_inp[1]); p1("inp7", cc$pct_inp[5]); n0("mc1", cc$mean_cost[1]); n0("mc7", cc$mean_cost[5])
ccn <- A$comp_count; p1("no_comp", ccn$pct[as.character(ccn$cc) == "0"]); p1("comp3", ccn$pct[as.character(ccn$cc) == "3+"])
cp <- A$complications; cpp <- function(s) cp$pct[cp$Komplikasi == s]
p1("comp_neuro", cpp("Neuropathy (E1x.4)")); p1("comp_pvd", cpp("Peripheral circulatory (E1x.5)")); p1("comp_nephro", cpp("Nephropathy (E1x.2)")); p1("comp_coma", cpp("Coma (E1x.0)"))
p1("comp_ckd", cpp("Chronic kidney disease (N18)")); p1("comp_retino", cpp("Retinopathy (E1x.3)")); p1("comp_dka", cpp("Ketoacidosis (E1x.1)"))
pa <- function(flag, g) { d <- prev_by("age_kat", flag); d$pct[as.character(d$g) == g] }
ps <- function(flag, g) { d <- prev_by("subgroup", flag); d$pct[as.character(d$g) == g] }
p1("neuro_1839", pa("c_neuro", "18-39")); p1("neuro_60", pa("c_neuro", "60 or more")); p1("nephro_1839", pa("c_nephro", "18-39")); p1("nephro_60", pa("c_nephro", "60 or more"))
p1("dka_u18", pa("c_dka", "Under 18")); p1("dka_4059", pa("c_dka", "40-59"))
p1("neuro_t1", ps("c_neuro", SUBGROUPS[2])); p1("neuro_t2", ps("c_neuro", SUBGROUPS[1])); p1("neuro_oth", ps("c_neuro", SUBGROUPS[3]))
p1("acsc_pct", A$acsc$pct); n0("acsc_n", A$acsc$n_adm); n0("acsc24", A$acsc_rate$per100k[A$acsc_rate$yr == 2024]); n0("acsc19", A$acsc_rate$per100k[A$acsc_rate$yr == 2019])
p1("readmit", A$readmit$readmit30); n0("amp_inacbg", A$amput$n_inacbg); n0("amp_e1x5", A$amput$n_e1x5); p1("mort_crude", A$mort$crude); n0("mort24", A$mort_inhosp$wt[A$mort_inhosp$yr == 2024])
cm <- A$comorbid; cmp <- function(s) cm$pct[cm$Komorbiditas == s]
p1("com_ht", cmp("Hypertension (I10-15)")); p1("com_ihd", cmp("Ischaemic heart disease (I20-25)")); p1("com_hf", cmp("Heart failure (I50)")); p1("com_ckd", cmp("Kidney disease (N17-19)")); p1("com_stroke", cmp("Stroke (I60-69)"))
p1("ht_1839", pa("k_ht", "18-39")); p1("ht_60", pa("k_ht", "60 or more")); p1("ihd_1839", pa("k_ihd", "18-39")); p1("ihd_60", pa("k_ihd", "60 or more"))
co <- A$cooccur[!is.na(A$cooccur$both_pct) & A$cooccur$row != A$cooccur$col, ]; p1("co_top", max(co$both_pct))

## ---- RQ5: cost -----------------------------------------------------------------------------------------------------------------------
cyr <- A$cost_year_reg
d1("cost15_tril", cyr$cost_bil_proj[1] / 1000, 1); d1("cost22_tril", cyr$cost_bil_proj[8] / 1000, 1); d1("cost24_tril", cyr$cost_bil_proj[10] / 1000, 1)
d1("cost24_insm", cyr$cost_bil_insample[10], 1); n0("cost24_mean", cyr$mean_cost[10]); d1("claims_fold", cyr$n_claims_raw[10] / cyr$n_claims_raw[1], 1); p1("mean_fall", 100 * (1 - cyr$mean_cost[10] / cyr$mean_cost[1]), 0)
csb <- A$cost_sub; wm <- function(s) sum(csb$n[csb$setting == s] * csb$mean[csb$setting == s]) / sum(csb$n[csb$setting == s])   # all claims, including those with diabetes only in the secondary diagnosis
MEAN_INP <- wm("Inpatient"); MEAN_OUT <- wm("Outpatient"); n0("mean_inp", MEAN_INP); n0("mean_out", MEAN_OUT); n0("inp_mult", MEAN_INP / MEAN_OUT)
cs_all <- A$cost_sub; p1("inp_claim_share", 100 * sum(cs_all$n[cs_all$setting == "Inpatient"]) / sum(cs_all$n)); p1("inp_cost_share", 100 * sum(cs_all$bil[cs_all$setting == "Inpatient"]) / sum(cs_all$bil))
d1("sec_cost", cs_all$bil[is.na(cs_all$subgroup) & cs_all$setting == "Inpatient"], 1)
n0("cbg_top_bil", max(A$cbg_top$bil)); cg <- A$cbg_top[A$cbg_top$cbg == "Diabetes and mild nutritional or metabolic disorder", ]; n0("cbg_diab_mean", cg$mean); n0("cbg_diab_bil", cg$bil)
pp <- A$pareto; ppv <- function(k) pp$share[pp$top_pct == k]
num("par_10", 10, "10%"); p1("par_10_share", ppv(10)); p1("par_1_share", ppv(1)); p1("par_5_share", ppv(5)); p1("par_20_share", ppv(20))
cbc <- A$cost_by_comp; n0("cbc0", cbc$mean_cost[1]); n0("cbc2", cbc$mean_cost[3]); d1("cbc_mult", cbc$mean_cost[3] / cbc$mean_cost[1], 1); p1("cbc_inp0", cbc$pct_inp[1]); p1("cbc_inp2", cbc$pct_inp[3])
BV <- utils::read.csv("data/frozen/cost_billed_vs_verified_2026-11-08.csv")                          # parity run of 8 November 2026: billed (FKL47) against verified (FKL48) amount, cohort, by year
p1("cost_diff_pct", 100 * abs(sum(BV$bil_FKL48) - sum(BV$bil_FKL47)) / sum(BV$bil_FKL47), 2)

## ---- RQ6: inequality -----------------------------------------------------------------------------------------------------------------
sr <- A$served_rate_seg$rate_tbl; srv <- function(s) sr$per_1000[sr$segmen == s]
d1("sr_bp", srv("Non-workers (BP)"), 2); d1("sr_pbpu", srv("PBPU (self-paying)"), 2); d1("sr_ppu", srv("PPU (wage earners)"), 2); d1("sr_apbd", srv("PBI regional government (APBD)"), 2); d1("sr_apbn", srv("PBI central government (APBN)"), 2)
d1("icl_ratio", srv("PBPU (self-paying)") / mean(c(srv("PBI regional government (APBD)"), srv("PBI central government (APBN)"))), 1)
eq <- A$equity_seg; eqv <- function(s, col) eq[[col]][eq$segmen == s]
d1("mv_bp", eqv("Non-workers (BP)", "mean_visits"), 1); d1("mv_apbn", eqv("PBI central government (APBN)", "mean_visits"), 1); n0("mcost_bp", eqv("Non-workers (BP)", "mean_cost")); n0("mcost_apbn", eqv("PBI central government (APBN)", "mean_cost"))
gr <- A$ses_gradient_inp$table; p1("gr_min", min(gr$pct_pos)); p1("gr_max", max(gr$pct_pos))
d1("ci_visits", A$ci_visits$CI, 3); d1("ci_inp", A$ci_inp$CI, 3); d1("ci_comp", A$ci_comp$CI, 3)
d1("chisq", A$ses_gradient_inp$chisq, 1); n0("chisq_df", A$ses_gradient_inp$df); d1("cramers", A$ses_gradient_inp$cramers_v, 3)
ei <- A$equity_island; eiv <- function(s, col) ei[[col]][ei$island == s]
d1("mv_java", eiv("Java", "mean_visits"), 1); d1("mv_mp", eiv("Maluku-Papua", "mean_visits"), 1); p1("inp_java", eiv("Java", "pct_inp")); p1("inp_mp", eiv("Maluku-Papua", "pct_inp"))
ag <- A$age_std_seg; d1("ageratio_bp", ag$std_ratio[ag$group == "Non-workers (BP)"], 2); d1("ageratio_ppu", ag$std_ratio[ag$group == "PPU (wage earners)"], 2)
