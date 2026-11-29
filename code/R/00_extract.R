# 00_extract.R  Read the raw BPJS Kesehatan files (ARC Dataverse, read-only)
# Reads:  <DATAVERSE>/3. Facility Based/Data Sampel BPJS/Nesting/Diabetes/   (the thematic cohort "dm", 2015-2024)
#           MAIN BPJS MEMBER DATASET DM 2015-2024.rds    one row per member and member-year (767 thousand rows)
#           MAIN BPJS FKRTL DATASET DM 2015-2024.rds     hospital (FKRTL) claims of the cohort, 8.05 million rows
#         <DATAVERSE>/3. Facility Based/Data Sampel BPJS/Nesting/Reguler/   (the regular 1% sample: trend and primary care)
#           MAIN BPJS MEMBER DATASET 2015-2024.rds       one row per member and member-year
#           MAIN BPJS FKRTL DATASET 2015-2024.rds        hospital claims, 9.5 million rows (only 5 columns are kept)
#           fktp_2015_2016.rds ... fktp_2024.rds         primary care (FKTP) claims, 7 partitions, read one at a time
# Makes:  the list returned by extract_raw(): dm (member, fkrtl) and reguler (member, fkrtl, fktp = list of 7 partitions),
#         each with only the columns the analysis uses.
# No analytic decision is taken here (no cohort, no case definition, no age): that is R/01_clean.R.
# The files are the same rows the old engine loaded into the PostgreSQL schemas "dm" and "reguler", so no database and no
# password are needed. Dataverse is read in place through ONE variable, ARC_DATAVERSE; nothing is written there.
# The primary-care claims of the dm cohort (MAIN BPJS FKTP DATASET DM) are NOT read: the old engine never used them (its
# primary-care series comes from the regular sample, as here).
# Memory: an .rds file cannot be read column by column, so the largest file (dm FKRTL, 5.4 GB in memory, peak about 8 GB) is
# read once and cut to the needed columns at once; the primary-care partitions are read one at a time.

DATAVERSE   <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
BPJS_ROOT   <- file.path(DATAVERSE, "3. Facility Based", "Data Sampel BPJS", "Nesting")
DM_DIR      <- file.path(BPJS_ROOT, "Diabetes")
REGULER_DIR <- file.path(BPJS_ROOT, "Reguler")

# Columns kept from each file (the others are never read by the analysis). The referral and geography columns of the cohort
# hospital file (FKL05/06 serving facility, FKL25/26 referring facility, FKL28 referrer type, FKP02 referral number) and the
# diagnosis fields FKL16, FKL17A, FKL18 and the amounts of the regular sample are read for the exhibits of the paper (referral
# gate, referral and residence geography, hospital spending in the regular sample, the principal diagnosis of the trend).
COLS_D_MEMBER <- c("PSTV01", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV18", "member_year")
COLS_D_FKRTL  <- c("PSTV01", "PSTV15", "year", "FKL03", "FKL04", "FKL05", "FKL06", "FKL09", "FKL10", "FKL11", "FKL14", "FKL15A", "FKL16",
                   "FKL19A", "FKL23", "FKL25", "FKL26", "FKL28", "FKL47", "FKL48", "FKP02", "SDX")
COLS_R_MEMBER <- c("PSTV01", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV15", "member_year")
COLS_R_FKRTL  <- c("PSTV01", "PSTV15", "year", "FKL15A", "FKL16", "FKL17A", "FKL18", "FKL47", "FKL48", "SDX")
COLS_R_FKTP   <- c("PSTV01", "PSTV15", "date_kap", "FKP14A", "FKP15")
FKTP_PARTS    <- c("fktp_2015_2016", "fktp_2017_2018", "fktp_2019_2020", "fktp_2021", "fktp_2022", "fktp_2023", "fktp_2024")

# Read one rds, keep the listed columns that exist, drop the haven labels (plain numbers). The patient number is a number
# in every file (the old engine cast it to bigint), so it is the join key as it is.
read_cols <- function(file, cols) {
  if (!file.exists(file)) stop("File not found: ", file, ". Set ARC_DATAVERSE (see README.md).")
  x <- data.table::as.data.table(readRDS(file))
  x <- x[, intersect(cols, names(x)), with = FALSE]
  for (cc in names(x)) if (inherits(x[[cc]], "haven_labelled")) data.table::set(x, j = cc, value = as.numeric(unclass(x[[cc]])))
  data.table::set(x, j = "PSTV01", value = as.numeric(x$PSTV01))
  gc(verbose = FALSE)
  x
}

extract_raw <- function(dm_dir = DM_DIR, reguler_dir = REGULER_DIR) {
  for (d in c(dm_dir, reguler_dir))
    if (!dir.exists(d)) stop("BPJS sample not found at ", d, ": set ARC_DATAVERSE (see README.md).")
  tk <- function(x) message(sprintf("[extract %s] %s", format(Sys.time(), "%H:%M:%S"), x))
  tk("dm member")
  d_member <- read_cols(file.path(dm_dir, "MAIN BPJS MEMBER DATASET DM 2015-2024.rds"), COLS_D_MEMBER)
  tk("dm FKRTL (the largest file, about 8 GB at its peak)")
  d_fkrtl <- read_cols(file.path(dm_dir, "MAIN BPJS FKRTL DATASET DM 2015-2024.rds"), COLS_D_FKRTL)
  tk("reguler member")
  r_member <- read_cols(file.path(reguler_dir, "MAIN BPJS MEMBER DATASET 2015-2024.rds"), COLS_R_MEMBER)
  tk("reguler FKRTL")
  r_fkrtl <- read_cols(file.path(reguler_dir, "MAIN BPJS FKRTL DATASET 2015-2024.rds"), COLS_R_FKRTL)
  tk("reguler FKTP partitions, one at a time")
  r_fktp <- lapply(setNames(FKTP_PARTS, FKTP_PARTS), function(p) {
    tk(p); read_cols(file.path(reguler_dir, paste0(p, ".rds")), COLS_R_FKTP)
  })
  tk("done")
  list(dm = list(member = d_member, fkrtl = d_fkrtl),
       reguler = list(member = r_member, fkrtl = r_fkrtl, fktp = r_fktp))
}
