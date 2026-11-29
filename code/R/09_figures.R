# Step 9. Figures of the paper, one function per figure. Each returns the ggplot (or patchwork) that its chunk in the text prints; the
# title, the note and the source of each figure are written in its caption in the text. Reads the objects of R/05_objects.R and
# R/08_numbers.R and the chart theme and helpers (hbar, vbar) of R/06_house.R; every figure also writes the numbers it shows to
# outputs/tables/<figure>_fig<n>.csv. Axes are black lines on every chart (theme_arc).

SEC_ONLY <- "Diabetes in a secondary diagnosis only"           # label of the claims that carry the diabetes code only in the secondary list (README, note 3)
gap23 <- function() list(annotate("rect", xmin = 2022.5, xmax = 2023.5, ymin = 0, ymax = Inf, fill = AMBER, alpha = 0.18),
                         annotate("text", x = 2023, y = 0, label = "2023\nincomplete", vjust = -0.3, size = 3, colour = "black"))

# conceptual framework: the pathway of a person with diabetes in JKN and what claims record at each step; no data.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Diabetes in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital outpatient and inpatient care", "Outcomes over time")
  seen <- c("Not recorded: only the member who reaches a covered service appears", "Primary-care visits coded E10-E14 (capitation, no fee per visit)",
            "Referral number and the referring facility", "Diagnoses, clinic, stay, INA-CBG group and verified amount", "Years with a claim, complications, readmission, death in hospital")
  hyp  <- c("H1", "H2", "H2, H3", "H3, H4", "H4, H5")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people with diabetes who are undiagnosed or not seeking care, care paid out of pocket or outside JKN, laboratory values (HbA1c, blood glucose), medicines dispensed, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# ---- Burden and profile (Pillar A) -----------------------------------------------------------------------------------------------
# weighted patients by diabetes subgroup; reads A$strata
f_strata <- function() { d <- A$strata |> dplyr::mutate(lab = paste0(fmt(weighted), " (", f(pct, 1), "%)"))
  hbar(d, "weighted", "subgroup", lab = "lab", cols = SG_COLS, xlab = "Patients (weighted)", pad = 0.3) }
# subgroup by age band; reads pt
f_sub_age <- function() {
  d <- pt |> dplyr::filter(!is.na(subgroup), !is.na(age_kat)) |> dplyr::count(subgroup, age_kat, wt = w, name = "wt") |> dplyr::mutate(subgroup = factor(subgroup, levels = SUBGROUPS))
  ggplot(d, aes(age_kat, wt, fill = subgroup)) + geom_col(position = "dodge", width = 0.78) + scale_fill_manual(values = SG_COLS, name = NULL) +
    scale_y_continuous(labels = short, expand = expansion(mult = c(0, 0.1))) + guides(fill = guide_legend(nrow = 2)) + labs(x = "Age group", y = "Patients (weighted)") + th() }
# age-sex pyramid; reads A$pyramid
f_pyramid <- function() {
  d <- A$pyramid |> dplyr::mutate(ws = ifelse(sex_lab == "Male", -wt, wt)); mx <- max(d$wt)
  ggplot(d, aes(ws, ab, fill = sex_lab)) + geom_col(width = 0.85) + scale_fill_manual(values = SEX_COLS, name = NULL) +
    scale_x_continuous(labels = function(x) short(abs(x)), limits = c(-mx, mx)) + labs(x = "Patients (weighted)", y = "Age group") + th() }
# weighted patients by island of residence; reads A$geo_island
f_geo_island <- function() { d <- A$geo_island |> dplyr::filter(!is.na(island)) |> dplyr::mutate(lab = paste0(fmt(wt), " (", f(pct, 1), "%)"))
  hbar(d, "wt", "island", lab = "lab", cols = ISLAND_COLS, xlab = "Patients (weighted)", pad = 0.3) }
# the 15 provinces with the most patients; reads A$geo_prov
f_geo_prov <- function() {
  d <- A$geo_prov |> dplyr::filter(!is.na(island), !is.na(prov_name)) |> dplyr::arrange(dplyr::desc(wt)) |> head(15) |> dplyr::mutate(prov_name = forcats::fct_reorder(prov_name, wt))
  ggplot(d, aes(wt, prov_name, fill = island)) + geom_col(width = 0.74) + geom_text(aes(label = paste0(f(pct, 1), "%")), hjust = -0.1, size = 3.1, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, name = NULL) + scale_x_continuous(labels = short, expand = expansion(mult = c(0, 0.16))) + labs(x = "Patients (weighted)", y = NULL) + th() }
# all patients against the stable subcohort; reads A$stable_sub
f_stable <- function() {
  d <- A$stable_sub$compare |> tidyr::pivot_longer(-c(cohort, n), names_to = "indicator", values_to = "pct") |>
    dplyr::mutate(indicator = dplyr::recode(indicator, any_inp = "Ever inpatient", c_nephro = "Nephropathy", c_retino = "Retinopathy", c_neuro = "Neuropathy", k_ht = "Hypertension"))
  ggplot(d, aes(indicator, pct, fill = cohort)) + geom_col(position = "dodge", width = 0.72) +
    geom_text(aes(label = paste0(f(pct, 1), "%")), position = position_dodge(width = 0.72), vjust = -0.4, size = 3, colour = "black") +
    scale_fill_manual(values = setNames(c(TINT, LEAD), unique(d$cohort)), name = NULL) + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.14)), labels = function(x) paste0(x, "%")) +
    labs(x = NULL, y = "Weighted share of patients") + th() }

# ---- Trend, primary care and continuity (Pillar B) ------------------------------------------------------------------------------
# served rate per 100,000 members: bars = principal or secondary diagnosis, line = principal diagnosis only; reads A$reg_rate
f_served_rate <- function() {
  d <- A$reg_rate
  ggplot(d, aes(yr, per100k)) + geom_col(width = 0.7, fill = LEAD) + geom_line(aes(y = per100k_prim), colour = AMBER, linewidth = 1) + geom_point(aes(y = per100k_prim), colour = AMBER, size = 2) +
    geom_text(aes(label = f(per100k, 0)), vjust = -0.5, size = 3.1, colour = "black") + yrx() + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.14))) +
    labs(x = NULL, y = "Patients served per 100,000 JKN members") + th() }
f_reg_trend <- function() vbar(A$reg_trend, "yr", "wt", ylab = "Patients served in hospital (weighted)") + yrx()
f_fktp_year <- function() vbar(A$fktp_year, "yr", "wt", fill = TEAL, ylab = "Patients seen in primary care (weighted)") + yrx()
f_continuity <- function() { d <- A$continuity |> dplyr::mutate(band = factor(as.character(band), levels = unique(as.character(band))))
  vbar(d, "band", "pct", pct = TRUE, ylab = "Share of patients", xlab = "Calendar years with a diabetes claim") }
f_cont_comp <- function() { d <- A$continuity_comp |> dplyr::mutate(cont_band = factor(as.character(cont_band), levels = unique(as.character(cont_band))), lab = f(mean_comp, 2))
  vbar(d, "cont_band", "mean_comp", lab = "lab", fill = TEAL, ylab = "Mean number of microvascular complications", xlab = "Calendar years with a diabetes claim") }
f_coverage <- function() { d <- A$b_coverage |> dplyr::mutate(lab = paste0(f(pct, 1), "% (", fmt(raw), ")"))
  hbar(d, "pct", "kelas", lab = "lab", cols = setNames(c(LEAD, TEAL, AMBER)[seq_len(nrow(d))], d$kelas), xlab = "Share of patients (regular sample)", pad = 0.3) }
f_dxmix <- function() { d <- A$b_dxmix |> dplyr::mutate(dx3 = paste0(dx3, " ", c(E10 = "type 1", E11 = "type 2", E12 = "malnutrition-related", E13 = "other specified", E14 = "unspecified")[dx3]))
  hbar(d, "raw", "dx3", xlab = "Primary-care visits (sample)", pad = 0.22) }

# ---- Hospital care (Pillar C) ---------------------------------------------------------------------------------------------------
f_util_year <- function() {
  ggplot(A$util_year, aes(yr, wt, colour = lvl)) + gap23() + geom_line(linewidth = 1) + geom_point(size = 2) + scale_colour_manual(values = LVL_COLS, name = NULL) + yrx() +
    scale_y_continuous(labels = short, limits = c(0, NA)) + labs(x = NULL, y = "Hospital claims (weighted)") + th() }
f_los <- function() { d <- A$los_sub |> dplyr::mutate(subgroup = ifelse(is.na(subgroup), SEC_ONLY, subgroup), lab = f(mean_los, 1))
  hbar(d, "mean_los", "subgroup", lab = "lab", cols = c(SG_COLS, setNames(GREY, SEC_ONLY)), xlab = "Mean length of stay (days)", pad = 0.14) }
f_severity <- function() { d <- A$severity |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1), lab = paste0(fmt(wt), " (", f(pct, 1), "%)"))
  hbar(d, "wt", "sev", lab = "lab", cols = SEV_COLS, xlab = "Inpatient claims (weighted)", pad = 0.3, sort = FALSE) }
f_inp_dx <- function() {
  il <- utils::read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE) |> dplyr::rename(disease = name)   # dictionary names of the three-character codes
  d <- A$inp_dx |> dplyr::filter(icd3 != "", nchar(icd3) == 3) |> head(12) |> dplyr::left_join(il, by = "icd3") |>
    dplyr::mutate(disease = ifelse(is.na(disease) | disease == "", "(name unavailable)", disease), lbl = paste0(icd3, " ", ifelse(nchar(disease) > 40, paste0(substr(disease, 1, 40), "..."), disease)))
  hbar(d, "wt", "lbl", xlab = "Inpatient claims (weighted)", pad = 0.22) }

# ---- Spending by subgroup, referral and geography (Pillars D and E) ---------------------------------------------------------------
f_cost_sub <- function() { d <- A$cost_sub |> dplyr::filter(!is.na(subgroup)) |> dplyr::mutate(subgroup = forcats::fct_reorder(subgroup, bil, .fun = sum))
  ggplot(d, aes(bil, subgroup, fill = setting)) + geom_col(width = 0.7) + scale_fill_manual(values = LVL_COLS, name = NULL) +
    scale_x_continuous(labels = short, expand = expansion(mult = c(0, 0.1))) + labs(x = "Spending (billion rupiah, weighted)", y = NULL) + th() }
f_mean_cost <- function() { d <- A$cost_sub |> dplyr::filter(!is.na(subgroup)) |> dplyr::mutate(subgroup = forcats::fct_reorder(subgroup, mean))
  ggplot(d, aes(mean, subgroup, fill = setting)) + geom_col(width = 0.7, position = "dodge") + scale_fill_manual(values = LVL_COLS, name = NULL) +
    scale_x_continuous(labels = short, expand = expansion(mult = c(0, 0.1))) + labs(x = "Mean verified amount per claim (rupiah)", y = NULL) + th() }
f_ref_gate <- function() {
  ggplot(A$ref_gate, aes(yr, pct_gate, colour = lvl, group = lvl)) + geom_line(linewidth = 1) + geom_point(size = 2) + geom_text(aes(label = f(pct_gate, 0)), vjust = -0.8, size = 3, colour = "black") +
    scale_colour_manual(values = LVL_COLS, name = NULL) + scale_x_continuous(breaks = 2018:2023) + scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(x = NULL, y = "Claims with a referral number") + th() }
f_ref_type <- function() { d <- A$ref_type |> dplyr::filter(pct >= 0.2) |> dplyr::mutate(lab = paste0(fmt(raw), " (", f(pct, 1), "%)"))
  hbar(d, "raw", "referrer", lab = "lab", xlab = "Hospital claims (sample)", pad = 0.3) }
.flow3 <- function(vals, labs) { d <- data.frame(Flow = factor(labs, levels = rev(labs)), pct = vals)
  hbar(d, "pct", "Flow", cols = setNames(c(LEAD, AMBER, RED), levels(d$Flow)[3:1]), xlab = "Share of hospital claims", pct = TRUE, sort = FALSE, pad = 0.15) + ggplot2::coord_cartesian(xlim = c(0, 100)) }
f_ref_geo <- function() .flow3(c(A$ref_geo$pct_same_kab, A$ref_geo$pct_cross_kab, A$ref_geo$pct_cross_prov), c("Within the same district", "Other district, same province", "Other province"))
f_resfac <- function() .flow3(c(A$geo_resfac$pct_same_kab, A$geo_resfac$pct_cross_kab, A$geo_resfac$pct_cross_prov), c("Treated in the district of residence", "Other district, same province", "Other province"))
f_outdistrict <- function() { d <- A$geo_outdistrict |> dplyr::filter(!is.na(island)); hbar(d, "pct_cross_prov", "island", cols = ISLAND_COLS, xlab = "Hospital claims served in another province", pct = TRUE, pad = 0.15) }
f_deserts <- function() { d <- A$service_deserts |> dplyr::filter(!is.na(prov_name), per_1000 > 0) |> head(12) |> dplyr::mutate(lab = paste0(f(per_1000, 1), " (", f(ratio_vs_best, 1), " times lower)"))
  hbar(d, "per_1000", "prov_name", lab = "lab", xlab = "Patients served per 1,000 provincial JKN members", pad = 0.5) }

# ---- Complications, avoidable admission, outcomes (Pillar F) ----------------------------------------------------------------------
f_complications <- function() { d <- A$complications |> dplyr::mutate(lab = paste0(f(pct, 1), "% (", fmt(wt_pts), ")")); hbar(d, "pct", "Komplikasi", lab = "lab", xlab = "Share of patients", pad = 0.3) }
f_comp_count <- function() { d <- A$comp_count |> dplyr::filter(!is.na(cc)) |> dplyr::mutate(cc = as.character(cc)); vbar(d, "cc", "pct", pct = TRUE, ylab = "Share of patients", xlab = "Number of complications") }
.flag_pct <- function(group, flags) do.call(rbind, lapply(names(flags), function(k) { d <- prev_by(group, k); d$condition <- flags[[k]]; d }))
COMP_FLAGS <- c(c_neuro = "Neuropathy", c_pvd = "Peripheral circulatory", c_nephro = "Nephropathy", c_retino = "Retinopathy", c_dka = "Ketoacidosis", c_hhs = "Coma")
COM_FLAGS  <- c(k_ht = "Hypertension", k_ihd = "Ischaemic heart disease", k_hf = "Heart failure", k_ckd = "Chronic kidney disease", k_stroke = "Stroke")
FLAG_COLS <- setNames(c(LEAD, TEAL, AMBER, GREEN, PURPLE, RED), COMP_FLAGS)
CFLAG_COLS <- setNames(c(RED, LEAD, TEAL, GREEN, PURPLE), COM_FLAGS)
.lines_by <- function(d, cols, xlab) ggplot(d, aes(g, pct, colour = condition, group = condition)) + geom_line(linewidth = 1) + geom_point(size = 2) + scale_colour_manual(values = cols, name = NULL) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1)), labels = function(x) paste0(x, "%")) + guides(colour = guide_legend(nrow = 2)) + labs(x = xlab, y = "Weighted share of patients") + th()
.bars_by <- function(d, cols) ggplot(d, aes(g, pct, fill = condition)) + geom_col(position = "dodge", width = 0.8) + scale_fill_manual(values = cols, name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)), labels = function(x) paste0(x, "%")) + guides(fill = guide_legend(nrow = 2)) + labs(x = NULL, y = "Weighted share of patients") + th() + theme(axis.text.x = element_text(angle = 12, hjust = 1))
f_comp_age <- function() .lines_by(.flag_pct("age_kat", COMP_FLAGS), FLAG_COLS, "Age group")
f_comp_sub <- function() .bars_by(.flag_pct("subgroup", COMP_FLAGS), FLAG_COLS)
f_mort_inhosp <- function() ggplot(A$mort_inhosp, aes(yr, wt)) + gap23() + geom_col(width = 0.7, fill = PURPLE) + geom_text(aes(label = fmt(wt)), vjust = -0.5, size = 3, colour = "black") + yrx() +
  scale_y_continuous(labels = short, expand = expansion(mult = c(0, 0.14))) + labs(x = NULL, y = "Inpatient claims with death as discharge status (weighted)") + th()
f_acsc_rate <- function() ggplot(A$acsc_rate, aes(yr, per100k)) + gap23() + geom_col(width = 0.7, fill = RED) + geom_text(aes(label = f(per100k, 0)), vjust = -0.5, size = 3.1, colour = "black") + yrx() +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.14))) + labs(x = NULL, y = "Avoidable admissions per 100,000 JKN members") + th()
f_amput <- function() { d <- data.frame(Component = c("Peripheral circulatory complication (E1x.5)", "Confirmed amputation group (INA-CBG)"), Episodes = c(A$amput$n_e1x5, A$amput$n_inacbg))
  hbar(d, "Episodes", "Component", cols = setNames(c(AMBER, RED), d$Component), xlab = "Inpatient claims (sample)", pad = 0.18) }
f_cascade_ski <- function() { d <- A$cascade_ski |> dplyr::mutate(step = as.character(step))
  hbar(d, "pct", "step", cols = setNames(c(RED, AMBER, LEAD), d$step), xlab = "Share of adults", pct = TRUE, sort = FALSE, pad = 0.2) }

# ---- Comorbidity (Pillar G) -----------------------------------------------------------------------------------------------------
f_comorbid <- function() { d <- A$comorbid |> dplyr::mutate(lab = paste0(f(pct, 1), "% (", fmt(n_pts), ")")); hbar(d, "pct", "Komorbiditas", lab = "lab", xlab = "Share of patients", pad = 0.3) }
f_com_age <- function() .lines_by(.flag_pct("age_kat", COM_FLAGS), CFLAG_COLS, "Age group")
f_com_sub <- function() .bars_by(.flag_pct("subgroup", COM_FLAGS), CFLAG_COLS)
f_cooccur <- function() {
  lev <- c("Hypertension", "Ischaemic heart disease", "Heart failure", "Stroke", "Chronic kidney disease (N18)", "Nephropathy", "Retinopathy", "Neuropathy")
  d <- A$cooccur |> dplyr::filter(!is.na(both_pct)) |> dplyr::mutate(row = factor(row, levels = lev), col = factor(col, levels = rev(lev)))
  ggplot(d, aes(row, col, fill = both_pct)) + geom_tile(colour = "white", linewidth = 0.6) + geom_text(aes(label = f(both_pct, 1)), size = 3.2, colour = ifelse(d$both_pct > 35, "white", "black")) +
    scale_fill_gradient(low = ARC_HEAT[1], high = LEAD, name = "% of patients\nwith both") + labs(x = NULL, y = NULL) + th() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid = element_blank()) }

# ---- Economics (Pillar H) -------------------------------------------------------------------------------------------------------
f_cost_year <- function() { d <- A$cost_year_reg |> dplyr::mutate(tril = cost_bil_proj / 1000, lab = f(tril, 1)); vbar(d, "yr", "tril", lab = "lab", ylab = "Spending (trillion rupiah, national projection)") + yrx() }
f_cbg <- function() { d <- A$cbg_top |> dplyr::mutate(cbg = ifelse(nchar(cbg) > 46, paste0(substr(cbg, 1, 46), "..."), cbg), lab = f(bil, 0)); hbar(d, "bil", "cbg", lab = "lab", xlab = "Spending (billion rupiah, weighted)", pad = 0.18) }
f_pareto <- function() { d <- A$pareto |> dplyr::mutate(lab = paste0("Top ", top_pct, "%"), lab = factor(lab, levels = lab)); vbar(d, "lab", "share", pct = TRUE, ylab = "Share of total spending", xlab = "Highest-cost patients") }
f_cost_by_comp <- function() { d <- A$cost_by_comp |> dplyr::mutate(lab = rp(mean_cost)); hbar(d, "mean_cost", "cc", lab = "lab", cols = setNames(c(TINT, AMBER, RED), d$cc), xlab = "Mean cost per patient (rupiah)", pad = 0.3, sort = FALSE) }
f_cost_percapita <- function() {
  a <- pt |> dplyr::filter(!is.na(age_kat)) |> dplyr::group_by(grp = as.character(age_kat)) |> dplyr::summarise(mean_cost = sum(w * total_cost, na.rm = TRUE) / sum(w[!is.na(total_cost)]), n = dplyr::n(), .groups = "drop") |> dplyr::mutate(dim = "Age group")
  s <- pt |> dplyr::filter(!is.na(seg_lab), seg_lab != "Missing") |> dplyr::group_by(grp = as.character(seg_lab)) |> dplyr::summarise(mean_cost = sum(w * total_cost, na.rm = TRUE) / sum(w[!is.na(total_cost)]), n = dplyr::n(), .groups = "drop") |> dplyr::mutate(dim = "Membership segment")
  d <- dplyr::bind_rows(a, s)
  ggplot(d, aes(reorder(grp, mean_cost), mean_cost, fill = dim)) + geom_col(width = 0.7) + geom_text(aes(label = paste0("Rp ", short(mean_cost))), hjust = -0.08, size = 3, colour = "black") + coord_flip() +
    facet_wrap(~dim, scales = "free_y") + scale_fill_manual(values = c("Age group" = LEAD, "Membership segment" = TEAL), guide = "none") + scale_y_continuous(labels = short, expand = expansion(mult = c(0, 0.4))) +
    labs(x = NULL, y = "Mean cost per patient (rupiah)") + th() }

# ---- Equity (Pillar I) and treatment gap (Pillar J) ------------------------------------------------------------------------------
f_equity_seg <- function() { d <- A$equity_seg |> dplyr::mutate(segmen = forcats::fct_reorder(segmen, mean_visits))
  p1 <- ggplot(d, aes(mean_visits, segmen, fill = pbi)) + geom_col(width = 0.66) + geom_text(aes(label = f(mean_visits, 1)), hjust = -0.1, size = 3.2, colour = "black") + scale_fill_manual(values = c(PBI = AMBER, "Non-PBI" = LEAD), name = NULL) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) + labs(title = "Mean visits per patient", x = "Visits", y = NULL) + th()
  p2 <- ggplot(d, aes(mean_cost, segmen, fill = pbi)) + geom_col(width = 0.66) + geom_text(aes(label = paste0("Rp ", short(mean_cost))), hjust = -0.08, size = 3.2, colour = "black") + scale_fill_manual(values = c(PBI = AMBER, "Non-PBI" = LEAD), guide = "none") +
    scale_x_continuous(labels = short, expand = expansion(mult = c(0, 0.28))) + labs(title = "Mean cost per patient", x = "Rupiah", y = NULL) + th()
  p1 / p2 }
f_equity_island <- function() { d <- A$equity_island |> dplyr::filter(!is.na(island), island != "Unknown")
  p1 <- ggplot(d, aes(mean_visits, forcats::fct_reorder(island, mean_visits), fill = island)) + geom_col(width = 0.66) + geom_text(aes(label = f(mean_visits, 1)), hjust = -0.12, size = 3.2, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, guide = "none") + scale_x_continuous(expand = expansion(mult = c(0, 0.16))) + labs(title = "Mean visits per patient", x = "Visits", y = NULL) + th()
  p2 <- ggplot(d, aes(mean_cost, forcats::fct_reorder(island, mean_cost), fill = island)) + geom_col(width = 0.66) + geom_text(aes(label = paste0("Rp ", short(mean_cost))), hjust = -0.08, size = 3.2, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, guide = "none") + scale_x_continuous(labels = short, expand = expansion(mult = c(0, 0.28))) + labs(title = "Mean cost per patient", x = "Rupiah", y = NULL) + th()
  p1 / p2 }
f_repr <- function() { d <- A$repr_index |> dplyr::filter(!is.na(repr)) |> dplyr::arrange(dplyr::desc(abs(repr - 1))) |> head(12) |> dplyr::mutate(lbl = paste0(char, ": ", level), lbl = forcats::fct_reorder(lbl, repr))
  ggplot(d, aes(repr, lbl, fill = repr > 1)) + geom_col(width = 0.7) + geom_vline(xintercept = 1, linetype = "dashed", colour = GREY) +
    geom_text(aes(label = f(repr, 2)), hjust = ifelse(d$repr > 1, -0.2, 1.2), size = 3.2, colour = "black") +
    scale_fill_manual(values = c("TRUE" = LEAD, "FALSE" = AMBER), name = NULL, labels = c("TRUE" = "Over-represented", "FALSE" = "Under-represented")) +
    scale_x_continuous(expand = expansion(mult = c(0.12, 0.16))) + labs(x = "Representation index (patients over JKN members)", y = NULL) + th() }
f_served_rate_seg <- function() { d <- A$served_rate_seg$rate_tbl |> dplyr::filter(!is.na(per_1000)) |> dplyr::mutate(grp = ifelse(grepl("^PBI", segmen), "PBI (subsidised)", "Non-PBI"))
  d$segmen <- forcats::fct_reorder(d$segmen, d$per_1000)
  ggplot(d, aes(per_1000, segmen, fill = grp)) + geom_col(width = 0.66) + geom_text(aes(label = f(per_1000, 1)), hjust = -0.08, size = 3.3, colour = "black") +
    scale_fill_manual(values = c("PBI (subsidised)" = AMBER, "Non-PBI" = LEAD), name = NULL) + scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.16))) +
    labs(x = "Patients served per 1,000 JKN members of the segment", y = NULL) + th() }
f_ci <- function() { d <- data.frame(Measure = c("Visits per patient", "Ever admitted", "Number of complications"), CI = c(A$ci_visits$CI, A$ci_inp$CI, A$ci_comp$CI)) |> dplyr::filter(!is.na(CI))
  d$Measure <- forcats::fct_reorder(d$Measure, d$CI)
  ggplot(d, aes(CI, Measure, fill = CI > 0)) + geom_col(width = 0.6) + geom_vline(xintercept = 0, linetype = "dashed", colour = GREY) + geom_text(aes(label = f(CI, 3)), hjust = ifelse(d$CI > 0, -0.2, 1.2), size = 3.3, colour = "black") +
    scale_fill_manual(values = c("TRUE" = LEAD, "FALSE" = AMBER), name = NULL, labels = c("TRUE" = "Higher in the better-off segments", "FALSE" = "Higher in the poorer segments")) + scale_x_continuous(expand = expansion(mult = c(0.18, 0.18))) +
    labs(x = "Concentration index", y = NULL) + th() }
f_ses_gradient <- function() { d <- A$ses_gradient_inp$table |> dplyr::mutate(lab = paste0(f(pct_pos, 1), "%")); hbar(d, "pct_pos", "seg", lab = "lab", cols = setNames(unname(SEG_COLS), names(SEG_COLS)), xlab = "Patients ever admitted to hospital (weighted share)", pad = 0.12) }
f_age_std <- function() { d <- A$age_std_seg |> dplyr::filter(!is.na(std_ratio))
  ggplot(d, aes(std_ratio, forcats::fct_reorder(group, std_ratio), fill = std_ratio > 1)) + geom_col(width = 0.66) + geom_vline(xintercept = 1, linetype = "dashed", colour = GREY) +
    geom_text(aes(label = f(std_ratio, 2)), hjust = ifelse(d$std_ratio > 1, -0.2, 1.2), size = 3.3, colour = "black") +
    scale_fill_manual(values = c("TRUE" = LEAD, "FALSE" = AMBER), name = NULL, labels = c("TRUE" = "Above the cohort", "FALSE" = "Below the cohort")) + scale_x_continuous(expand = expansion(mult = c(0.14, 0.16))) +
    labs(x = "Age-standardised ratio (cohort = 1)", y = NULL) + th() }
f_gap <- function() { d <- data.frame(stage = c("Measured prevalence (adults)", "Diagnosed by a physician", "Served by JKN, 2024"), pct = c(A$cascade_ski$pct[1], A$cascade_ski$pct[2], A$cascade_ski$pct[3]))
  hbar(d, "pct", "stage", cols = setNames(c(RED, AMBER, LEAD), d$stage), xlab = "Share of adults", pct = TRUE, sort = FALSE, pad = 0.2) }
