# 01_clean.R  Cleaning: from the raw extract to the visit universe `dv`, the patient table `pt` and the member tables
# Reads:  the list from extract_raw() (R/00_extract.R)
# Makes:  clean_all(raw) returns a list with
#           demo   one row per cohort member (latest member row with a birth date)
#           dv     the diabetes visit universe: hospital claims of the cohort with an E10-E14 code, one row per claim
#           pt     one row per cohort patient, the backbone of most tables
#           genm   one row per regular-sample member (the comparison population)
#           n_member_cohort  number of distinct patient numbers in the cohort member file
#
# This file is the old database engine (analysis/engine_diabetes.R, to be archived when the report layout is converted) rewritten in R, statement by
# statement. PostgreSQL rules that matter for the numbers are kept on purpose (see "Porting traps" in the reproducibility
# standard): NULL is not FALSE (the flags below carry NA through `|`), text is trimmed and upper-cased the way the SQL did
# it, text sorts in the C order, and the visit table has no order of its own.
#
# DECISIONS THAT SHAPE THE NUMBERS (change them here and every table follows)
#   D1  Case definition: a hospital claim is a diabetes visit when the first three characters (upper case) of the
#       admission diagnosis FKL15A are E10 to E14, or the secondary-diagnosis list SDX holds E10 to E14 anywhere.
#       Only hospital claims (FKRTL) of the dm cohort file are in the visit universe; the primary-care claims of the
#       cohort are not used (the primary-care series comes from the regular sample, see 02_tables.R).
#   D2  Period: claims with service year 2015 to 2024 (`year`). The claims of 2025 in the file are left out.
#   D3  Subgroup of a visit from FKL15A (E10 type 1, E11 type 2, E12 malnutrition-related, E13-E14 other); a visit with the
#       code only in SDX has no subgroup (NA). A patient's subgroup is the lowest rank among the visits
#       (1 = E10, 2 = E11, 3 = E12, otherwise 4), so a patient with only SDX visits is "other / unspecified".
#   D4  Weights: PSTV15 of the claim row; the patient weight is the largest PSTV15 on the patient's visits.
#   D5  Member characteristics of the patient (sex, segment, class, province, district, year of death) are read from
#       the patient's LATEST member row that has a birth date (largest member_year, "2024" before "2015-2020"); birth date
#       and these fields are then summarised over the visits (largest value, birth date smallest), as the engine did.
#   D6  Cost: the VERIFIED amount FKL48 of the visits with an amount above zero (PI decision, 7 Nov 2026). The old engine
#       already summed FKL48; the billed amount FKL47 is kept only for the parity switch `cost_field = "FKL47"`.
#   D7  Comorbidity and complication flags (pillars F and G) are looked up in FKL15A (3 characters), in each ';'-separated
#       code of SDX and in the first six characters of FKL16, over the diabetes visits only; a patient is flagged when
#       any visit holds the code. All cohort patients have at least one such visit, so the share is over the cohort.
#   D8  Regular-sample trend (pillar B): the same case definition as D1 on the regular-sample hospital claims, one row per
#       patient and year with the largest weight. FKL15A is empty in 2015 and 2016 in the regular sample, so those two years
#       are found through SDX only (a definition kept; README, notes for the PI, gives the size of the gap).
#
# CORRECTIONS OF THE OLD ENGINE (old -> new, listed in README.md; each can be switched off for the parity run with
# options(arc_parity = TRUE), which reproduces the bundle of 29 Aug 2026 object by object)
#   C1  Primary-care patients per year (`fktp_year`, 02_tables.R): the old engine added the weight of every CLAIM row, so
#       "weighted patients" were weighted visits. Now one weight per patient and year (the largest PSTV15), as the hospital series.
#   C2  General-population island shares (`table1`, `repr_index`, 02_tables.R): the SQL put every province code from 81 up in
#       Maluku-Papua, which includes code 99 (unknown, 2.5% of the weighted members); the cohort side leaves 99 out. Now 99 is
#       left out on both sides.
#   C3  Province lookup names for the new BPS codes 92, 95, 96, 97 (above); no code is present in the data, so no table changes.

#   C4  Principal diagnosis of the regular-sample trend (`reg_trend`, `reg_rate`, 02_tables.R; orchestrator decision 2, 8 Nov 2026): the
#       admission diagnosis FKL15A is empty in 2015 and 2016 (and in part of 2017 and 2018) in the regular sample, so the principal
#       diagnosis is the first filled of FKL15A, FKL16, FKL17A, FKL18 (the canonical standard of the JKN thematic reports); a case is
#       a claim whose principal diagnosis or secondary list SDX holds E10 to E14. The cohort case definition (D1) is not changed.
#       Parity mode keeps FKL15A alone, which reproduces the bundle of 29 Aug 2026.

# TRUE when the parity run is on: the corrections C1, C2 and C4 are then not applied.
parity_mode <- function() isTRUE(getOption("arc_parity", FALSE))

if (!"package:data.table" %in% search()) suppressPackageStartupMessages(library(data.table))

# ---- helpers -------------------------------------------------------------------------------------------------------
# Regular expression that returns NA for a missing text, as SQL `~` returns NULL (R's grepl returns FALSE).
rx <- function(x, p) { r <- grepl(p, x, perl = TRUE); r[is.na(x)] <- NA; r }
# SQL trim(): spaces only.
trim_sql <- function(x) gsub("^ +| +$", "", x)
# max / min that return NA (of the same type) when every value is missing, like SQL max()/min().
smax <- function(x) if (all(is.na(x))) x[NA_integer_] else max(x, na.rm = TRUE)
smin <- function(x) if (all(is.na(x))) x[NA_integer_] else min(x, na.rm = TRUE)
# SQL sum(): NA when every value is missing.
ssum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
# SQL bool_or(): TRUE when any value is TRUE, FALSE when none is TRUE but one is FALSE, NA when all are missing.
bool_or <- function(x) if (any(x %in% TRUE)) TRUE else if (any(x %in% FALSE)) FALSE else NA
# Round half away from zero (PostgreSQL round(numeric)); R's round() rounds halves to even.
round_half_up <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5) / 10^d
# The year of a Date as an integer (SQL EXTRACT(YEAR FROM date)).
yr_of <- function(d) as.integer(format(d, "%Y"))

# Province lookup, BPS codes. The codes present in this sample are 11-82, 91, 94 and 99 (= unknown). The old engine named
# 92 "Papua Barat", 95 "Papua Barat Daya", 96 "Papua Selatan", 97 "Papua Tengah" and 98 "Papua Pegunungan"; the BPS codes are
# 92 Papua Barat Daya, 95 Papua Selatan, 96 Papua Tengah, 97 Papua Pegunungan (corrected here, old -> new; none of these
# codes is in the data, so no table changes; see README.md).
PROV_LU <- tibble::tribble(~prov, ~prov_name, ~island,
  11, "Aceh", "Sumatera", 12, "Sumatera Utara", "Sumatera", 13, "Sumatera Barat", "Sumatera", 14, "Riau", "Sumatera",
  15, "Jambi", "Sumatera", 16, "Sumatera Selatan", "Sumatera", 17, "Bengkulu", "Sumatera", 18, "Lampung", "Sumatera",
  19, "Kep. Bangka Belitung", "Sumatera", 21, "Kepulauan Riau", "Sumatera",
  31, "DKI Jakarta", "Jawa", 32, "Jawa Barat", "Jawa", 33, "Jawa Tengah", "Jawa", 34, "DI Yogyakarta", "Jawa",
  35, "Jawa Timur", "Jawa", 36, "Banten", "Jawa",
  51, "Bali", "Bali-Nusra", 52, "Nusa Tenggara Barat", "Bali-Nusra", 53, "Nusa Tenggara Timur", "Bali-Nusra",
  61, "Kalimantan Barat", "Kalimantan", 62, "Kalimantan Tengah", "Kalimantan", 63, "Kalimantan Selatan", "Kalimantan",
  64, "Kalimantan Timur", "Kalimantan", 65, "Kalimantan Utara", "Kalimantan",
  71, "Sulawesi Utara", "Sulawesi", 72, "Sulawesi Tengah", "Sulawesi", 73, "Sulawesi Selatan", "Sulawesi",
  74, "Sulawesi Tenggara", "Sulawesi", 75, "Gorontalo", "Sulawesi", 76, "Sulawesi Barat", "Sulawesi",
  81, "Maluku", "Maluku-Papua", 82, "Maluku Utara", "Maluku-Papua", 91, "Papua Barat", "Maluku-Papua",
  94, "Papua", "Maluku-Papua", 92, "Papua Barat Daya", "Maluku-Papua", 95, "Papua Selatan", "Maluku-Papua",
  96, "Papua Tengah", "Maluku-Papua", 97, "Papua Pegunungan", "Maluku-Papua")

SG <- c("DM Tipe 1 (E10)", "DM Tipe 2 (E11)", "DM malnutrisi (E12)", "DM lain/tak spesifik (E13-14)")
YR_LO <- 2015L; YR_HI <- 2024L

# ---- member snapshot: one row per member, latest member_year, birth date required (D5) --------------------------------
# SQL: DISTINCT ON (pid) ... WHERE PSTV03 IS NOT NULL ORDER BY pid, member_year DESC NULLS LAST. Ties keep the first row of the file.
latest_member_row <- function(m) {
  m <- m[!is.na(PSTV03)]
  ord <- order(m$PSTV01, m$member_year, decreasing = c(FALSE, TRUE), na.last = TRUE, method = "radix")
  m[ord[!duplicated(m$PSTV01[ord])]]
}

# ---- diabetes visit universe `dv` (D1, D2, D3, D4, D6) ----------------------------------------------------------------
make_dv <- function(fkrtl, demo, cost_field = "FKL48") {
  fk <- fkrtl[year >= YR_LO & year <= YR_HI]
  u15 <- toupper(fk$FKL15A); usdx <- toupper(fk$SDX)
  keep <- (rx(substr(u15, 1, 3), "^E1[0-4]") | rx(usdx, "E1[0-4]")) %in% TRUE        # D1 (NA counts as not a case)
  fk <- fk[keep]; u15 <- u15[keep]; usdx <- usdx[keep]
  cst <- fk[[cost_field]]
  dv <- data.table(pid = fk$PSTV01, w = fk$PSTV15, yr = as.integer(fk$year),
    lvl = ifelse(fk$FKL10 %in% 2, "inp", "out"), d = fk$FKL03, dis = fk$FKL04,
    cost = ifelse(!is.na(cst) & cst > 0, cst, NA_real_), fkl14 = as.integer(fk$FKL14), htype = as.integer(fk$FKL09),
    poli = as.integer(fk$FKL11), sev = as.integer(fk$FKL23), cbg = toupper(trim_sql(fk$FKL19A)),
    code = substr(toupper(trim_sql(fk$FKL15A)), 1, 3), sdx = usdx, dx4 = toupper(substr(fk$FKL16, 1, 6)),
    c3 = substr(u15, 1, 3),
    # referral and geography (paper exhibits): referral number FKP02, referrer type FKL28, referring facility FKL25/26,
    # serving facility FKL05/06 (province and district codes of the hospital)
    fkp02 = fk$FKP02, ref_type = as.integer(fk$FKL28), ref_prov = as.integer(fk$FKL25), ref_kab = as.integer(fk$FKL26),
    fac_prov = as.integer(fk$FKL05), fac_kab = as.integer(fk$FKL06))
  dv[, subgroup := fcase(c3 == "E10", SG[1], c3 == "E11", SG[2], c3 == "E12", SG[3], c3 %in% c("E13", "E14"), SG[4])]
  dv[, c3 := NULL]
  dv <- demo[dv, on = "pid", nomatch = NULL]                                            # inner join to the member snapshot
  dv[, age := yr - yr_of(birth)]
  data.table::setcolorder(dv, c("pid", "w", "sex", "birth", "age", "seg", "kelas", "prov", "kab", "dyear", "yr", "lvl", "d",
                                "dis", "cost", "fkl14", "htype", "poli", "sev", "cbg", "code", "sdx", "dx4", "subgroup",
                                "fkp02", "ref_type", "ref_prov", "ref_kab", "fac_prov", "fac_kab"))
  dv
}

# Flag of a diagnosis family (D7): code (3 characters), a ';'-separated SDX token, or FKL16 (6 characters) starts with the pattern.
flag_of <- function(dv, p) as.integer((rx(dv$code, paste0("^", p)) | rx(dv$sdx, paste0("(^|;)", p)) | rx(dv$dx4, paste0("^", p))) %in% TRUE)

# ---- one row per patient (D3, D4, D5, D7) ------------------------------------------------------------------------
make_pt <- function(dv) {
  FLAGS <- list(c_nephro = "E1[0-4]2", c_retino = "E1[0-4]3", c_neuro = "E1[0-4]4", c_pvd = "E1[0-4]5", c_dka = "E1[0-4]1",
                c_hhs = "E1[0-4]0", k_ht = "I1[0-5]", k_ihd = "I2[0-5]", k_stroke = "I6[0-9]", k_ckd = "N1[7-9]",
                k_ckd_n18 = "N18", k_hf = "I50")
  for (k in names(FLAGS)) data.table::set(dv, j = paste0("f_", k), value = flag_of(dv, FLAGS[[k]]))
  dv[, sgrank := fcase(subgroup == SG[1], 1L, subgroup == SG[2], 2L, subgroup == SG[3], 3L, default = 4L)]
  fcols <- paste0("f_", names(FLAGS))
  p <- dv[, c(list(w = smax(w), sex = smax(sex), birth = smin(birth), age = smax(age), seg = smax(seg), kelas = smax(kelas),
                   prov = smax(prov), kab = smax(kab), dyear = smax(dyear), first_yr = min(yr), last_yr = max(yr),
                   n_rjtl = as.numeric(sum(lvl == "out")), n_ritl = as.numeric(sum(lvl == "inp")), total_cost = ssum(cost),
                   sgrank = min(sgrank)),
              lapply(.SD, max)), by = pid, .SDcols = fcols]
  setnames(p, fcols, names(FLAGS))
  dv[, c(fcols, "sgrank") := NULL]
  pt <- as.data.frame(p)
  pt$pid <- format(pt$pid, scientific = FALSE, trim = TRUE)                              # text key, as the engine had it
  pt <- dplyr::mutate(pt, subgroup = factor(SG[sgrank], levels = SG),
    sex_lab = dplyr::recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
    age_kat = cut(age, c(-Inf, 17, 39, 59, Inf), labels = c("<18", "18-39", "40-59", ">=60")),
    seg_lab = dplyr::recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
    pbi = dplyr::case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
    kelas_lab = dplyr::recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
    any_inp = n_ritl > 0, ncomp = c_nephro + c_retino + c_neuro + c_pvd,
    island = dplyr::coalesce(PROV_LU$island[match(prov, PROV_LU$prov)], "Tidak diketahui"))
  pt
}

# ---- all cleaning in one call ----------------------------------------------------------------------------------------
clean_all <- function(raw, cost_field = "FKL48") {
  tk <- function(x) message(sprintf("[clean %s] %s", format(Sys.time(), "%H:%M:%S"), x))
  tk("member snapshot of the dm cohort")
  demo <- latest_member_row(raw$dm$member)
  demo <- demo[, .(pid = PSTV01, birth = PSTV03, sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07),
                   prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18))]
  tk("diabetes visit universe (E10-E14)")
  dv <- make_dv(raw$dm$fkrtl, demo, cost_field)
  tk("patient table")
  pt <- make_pt(dv)
  tk("regular-sample member snapshot")
  gm <- latest_member_row(raw$reguler$member)
  genm <- gm[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07),
                 prov = as.integer(PSTV09), age = 2024L - yr_of(PSTV03))]
  tk("done")
  list(demo = demo, dv = dv, pt = pt, genm = genm, n_member_cohort = data.table::uniqueN(raw$dm$member$PSTV01),
       r_fkrtl = raw$reguler$fkrtl, r_fktp = raw$reguler$fktp, cost_field = cost_field)
}
