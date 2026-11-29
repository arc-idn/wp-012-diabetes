# Step 5. The objects of the paper: list A (every table of the analysis) built from the raw sample files, then English labels.
# Reads the Dataverse files through R/00_extract.R, R/01_clean.R, R/02_tables.R and R/02b_edition3_objects.R (the cost is the verified amount FKL48);
# writes outputs/diabetes_jkn_objects.rds (the objects of this render, read by the parity checks R/03_check_bundle.R and R/03_check_printed.R).
# The labels the code carries in Indonesian are turned into English here, once, in `relab()`; no number changes.

for (f in c("R/00_extract.R", "R/01_clean.R", "R/02_tables.R", "R/02b_edition3_objects.R")) source(f)

# Developer switch: DM_DEV_A names an rds of list A from an earlier run, so that the text can be edited without a 15-minute rebuild.
# The released paper never sets it; the render of the folder always builds A from the raw files.
.dev <- Sys.getenv("DM_DEV_A", "")
if (nzchar(.dev) && file.exists(.dev)) {
  A <- readRDS(.dev)
} else {
  raw <- extract_raw()                          # raw sample files, only the columns used
  cl  <- clean_all(raw, cost_field = "FKL48")   # cost = the verified amount FKL48 (PI decision, 7 Nov 2026)
  rm(raw); invisible(gc())
  A   <- make_tables(cl)                        # list A: the objects of the engine bundle of 29 Aug 2026 and the rebuilt objects of the 3 July edition
  rm(cl); invisible(gc())
  ## coerce integer64 -> numeric (safe for ggplot and for the tables)
  fix64 <- function(x) {
    if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
    else if (is.list(x)) lapply(x, fix64)
    else if (inherits(x, "integer64")) as.numeric(x) else x }
  A <- fix64(A)
  saveRDS(A, file.path(OUT_DIR, "diabetes_jkn_objects.rds"))   # the objects of this render, for the parity checks
}
A_code <- A       # the copy that keeps the labels of the code

# ---- English labels ---------------------------------------------------------------------------------------------------------
# One lookup for every category the code writes in Indonesian. En and em dashes of the code's labels become hyphens.
LAB <- c(
  # diabetes subgroups
  "DM Tipe 1 (E10)" = "Type 1 diabetes (E10)", "DM Tipe 2 (E11)" = "Type 2 diabetes (E11)", "DM malnutrisi (E12)" = "Malnutrition-related diabetes (E12)",
  "DM lain/tak spesifik (E13-14)" = "Other or unspecified diabetes (E13-14)",
  # sex, age, segment, class, island
  "Laki-laki" = "Male", "Perempuan" = "Female", "<18" = "Under 18", ">=60" = "60 or more", "Tidak diketahui" = "Unknown",
  "Bukan Pekerja" = "Non-workers (BP)", "PBI APBN" = "PBI central government (APBN)", "PBI APBD" = "PBI regional government (APBD)",
  "PBPU (Mandiri)" = "PBPU (self-paying)", "PPU" = "PPU (wage earners)", "PBI (Disubsidi)" = "PBI (subsidised)",
  "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
  "Jawa" = "Java", "Sumatera" = "Sumatra",
  "Jenis Kelamin" = "Sex", "Kelas Rawat" = "Ward class", "Kelompok Usia" = "Age group", "Pulau" = "Island", "Segmentasi" = "Membership segment",
  # settings of care and severity
  "Rawat Inap" = "Inpatient", "Rawat Jalan" = "Outpatient", "inp" = "Inpatient", "out" = "Outpatient",
  "2 Ringan (Mild)" = "Mild", "3 Sedang (Moderate)" = "Moderate", "4 Berat (Severe)" = "Severe",
  # continuity of care
  "1 tahun" = "1 year", "2 tahun" = "2 years", "3-4 tahun" = "3-4 years", "5-6 tahun" = "5-6 years", "7+ tahun" = "7 or more years",
  # coverage by primary care and hospital, referrer type
  "FKTP + FKRTL (keduanya)" = "Primary care and hospital", "FKTP saja" = "Primary care only", "FKRTL saja" = "Hospital only",
  "Puskesmas (FKTP)" = "Puskesmas (primary care)", "Rumah Sakit" = "Hospital", "Klinik Pratama" = "Primary clinic",
  "Dokter Umum/Praktik" = "General practitioner or private practice", "Klinik Utama" = "Main clinic", "Tidak tercatat" = "Not recorded",
  # complications and comorbidity
  "Nefropati (E1x.2)" = "Nephropathy (E1x.2)", "Retinopati (E1x.3)" = "Retinopathy (E1x.3)", "Neuropati (E1x.4)" = "Neuropathy (E1x.4)",
  "Sirkulasi/PVD (E1x.5)" = "Peripheral circulatory (E1x.5)", "Ketoasidosis (E1x.1)" = "Ketoacidosis (E1x.1)", "DM dengan koma (E1x.0)" = "Coma (E1x.0)",
  "Penyakit ginjal kronik (N18)" = "Chronic kidney disease (N18)", "Tanpa komplikasi" = "No complication", "1 komplikasi" = "1 complication",
  "2+ komplikasi" = "2 or more complications", "Hipertensi (I10-15)" = "Hypertension (I10-15)", "Penyakit jantung iskemik (I20-25)" = "Ischaemic heart disease (I20-25)",
  "Gagal jantung (I50)" = "Heart failure (I50)", "Stroke (I60-69)" = "Stroke (I60-69)", "Penyakit ginjal (N17-19, termasuk GGA)" = "Kidney disease (N17-19)",
  "Hipertensi" = "Hypertension", "Jantung iskemik" = "Ischaemic heart disease", "Gagal jantung" = "Heart failure", "PGK (N18)" = "Chronic kidney disease (N18)",
  "Nefropati" = "Nephropathy", "Retinopati" = "Retinopathy", "Neuropati" = "Neuropathy",
  # cascade
  "Prevalensi terukur (SKI 2023, dewasa)" = "Measured prevalence (national health survey 2023, adults)", "Terdiagnosis dokter (SKI 2023)" = "Diagnosed by a physician (national health survey 2023)",
  "Terlayani JKN (reguler 2024, proksi)" = "Served by JKN (regular sample 2024)",
  "SKI 2023 (glukosa darah/HbA1c terukur, dewasa >=15)" = "National health survey 2023, measured blood glucose or HbA1c, aged 15 or more",
  "SKI 2023 (pernah didiagnosis dokter)" = "National health survey 2023, ever diagnosed by a physician",
  "JKN reguler 2024 (per 100rb / 1000, proksi terlayani)" = "Regular sample 2024, rate per 100,000 divided by 1,000",
  "Semua pasien" = "All patients", "Subkohort stabil (2019-2022)" = "Stable subcohort (2019-2022)",
  # INA-CBG groups
  "PENYAKIT KRONIS KECIL LAIN-LAIN" = "Other minor chronic disease", "PENYAKIT KRONIS KECIL LAINLAIN" = "Other minor chronic disease (second code)",
  "PERAWATAN LUKA" = "Wound care", "PROSEDUR THERAPI FISIK DAN PROSEDUR KECIL MUSKULOSKLETAL" = "Physical therapy and minor musculoskeletal procedure",
  "KONSULTASI ATAU PEMERIKSAAN LAIN-LAIN" = "Other consultation or examination", "PROSEDUR LAIN-LAIN PADA MATA" = "Other eye procedure",
  "PROSEDUR DIALISIS" = "Dialysis procedure", "PROSEDUR ULTRASOUND LAIN-LAIN" = "Other ultrasound procedure",
  "PENYAKIT KENCING MANIS & GANGGUAN NUTRISI/ METABOLIK RINGAN" = "Diabetes and mild nutritional or metabolic disorder",
  "KONTAK PELAYANAN KESEHATAN LAIN-LAIN" = "Other health-care contact", "PROSEDUR REHABILITASI" = "Rehabilitation procedure",
  "PROSEDUR BESAR PADA KULIT" = "Major skin procedure")
.dash <- function(x) gsub("[–—]", "-", x)
relab <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, relab); return(x) }
  if (is.list(x)) return(lapply(x, relab))
  if (is.factor(x)) { lv <- relab(levels(x)); return(factor(relab(as.character(x)), levels = unique(lv))) }
  if (is.character(x)) { m <- match(x, names(LAB)); x[!is.na(m)] <- unname(LAB[m[!is.na(m)]]); return(.dash(x)) }
  x
}
A  <- relab(A)
pt <- A$pt
SUBGROUPS <- unname(LAB[c("DM Tipe 2 (E11)", "DM Tipe 1 (E10)", "DM lain/tak spesifik (E13-14)", "DM malnutrisi (E12)")])
ISLANDS <- c("Java", "Sumatra", "Sulawesi", "Kalimantan", "Bali-Nusra", "Maluku-Papua")
SEGMENTS <- unname(LAB[c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")])
