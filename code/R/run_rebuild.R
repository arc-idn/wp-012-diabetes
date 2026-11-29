# run_rebuild.R  Rebuild every object of the diabetes report from the Dataverse files and check it against the old engine bundle
# Run:     open NCD-A-11.Rproj, then in the console   source("analysis/R/run_rebuild.R")      (about 45 minutes, peak memory about 16 GB)
#          or from a terminal in the report folder:   Rscript analysis/R/run_rebuild.R
# Reads:   the Dataverse files through R/00_extract.R (variable ARC_DATAVERSE), and the frozen old bundle
#          data/frozen/engine_bundle_2026-08-29/diabetes_jkn_aggregates.rds for the parity check
# Makes:   outputs/rebuild/diabetes_jkn_objects_FKL48.rds           the objects of the report (verified amount FKL48, corrections on)
#          outputs/rebuild/check_parity_FKL48.csv                   parity run (verified amount, corrections off): every object against the bundle
#          outputs/rebuild/check_FKL48_corrected_vs_bundle.csv      the same check with the corrections on: only the corrected objects differ
#          outputs/rebuild/check_printed_parity.csv                 the rebuilt objects of the 3 July and 29 August editions against their printed values (parity run)
#          outputs/rebuild/check_FKL47_vs_bundle.csv                billed amount FKL47 against the bundle: only the cost objects differ
#          outputs/rebuild/cost_billed_vs_verified.csv              yearly spending on FKL47 and FKL48
# The old engine already summed the verified amount FKL48, so the bundle is reproduced by the FKL48 parity run; the FKL47 run
# shows how far billed and verified spending are apart.

pk <- c("data.table", "dplyr", "tibble")
miss <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Missing R packages: ", paste(miss, collapse = ", "), ". Run: install.packages(c(", paste0("\"", miss, "\"", collapse = ", "), "))")
suppressPackageStartupMessages(library(data.table))
if (!dir.exists("R") && dir.exists("analysis/R")) setwd("analysis")            # work from the analysis folder
if (!dir.exists("R")) stop("Run this from the report folder or its analysis folder.")
for (f in c("R/00_extract.R", "R/01_clean.R", "R/02_tables.R", "R/02b_edition3_objects.R", "R/03_check_bundle.R", "R/03_check_printed.R")) source(f)
dir.create("outputs/rebuild", recursive = TRUE, showWarnings = FALSE)
REF <- "data/frozen/engine_bundle_2026-08-29/diabetes_jkn_aggregates.rds"
t0 <- Sys.time()

raw <- extract_raw()
cl48 <- clean_all(raw, cost_field = "FKL48")
cl47 <- clean_all(raw, cost_field = "FKL47")
raw$dm <- NULL; invisible(gc())                                                 # the cohort claims are not needed any more

options(arc_parity = TRUE)                                                       # corrections off: must equal the old bundle
A_par <- make_tables(cl48)
chk <- check_against_bundle(A_par, REF); write.csv(chk, "outputs/rebuild/check_parity_FKL48.csv", row.names = FALSE)
chp <- check_against_printed(A_par); write.csv(chp, "outputs/rebuild/check_printed_parity.csv", row.names = FALSE)   # the 24 rebuilt objects against the values printed in the edition of 29 Aug 2026
options(arc_parity = FALSE)                                                      # the report: corrections on
A <- make_tables(cl48)
saveRDS(A, "outputs/rebuild/diabetes_jkn_objects_FKL48.rds")
chk <- check_against_bundle(A, REF); write.csv(chk, "outputs/rebuild/check_FKL48_corrected_vs_bundle.csv", row.names = FALSE)
options(arc_parity = TRUE)                                                       # billed amount, same code otherwise
A47 <- make_tables(cl47)
chk <- check_against_bundle(A47, REF); write.csv(chk, "outputs/rebuild/check_FKL47_vs_bundle.csv", row.names = FALSE)
cmp <- merge(A47$cost_year[, c("yr", "n", "bil", "mean")], A_par$cost_year[, c("yr", "n", "bil", "mean")], by = "yr", suffixes = c("_FKL47", "_FKL48"))
write.csv(cmp, "outputs/rebuild/cost_billed_vs_verified.csv", row.names = FALSE)
options(arc_parity = FALSE)
message(sprintf("Total cost, billion rupiah: FKL47 %.1f, FKL48 %.1f", A47$cost_total_bil, A_par$cost_total_bil))
message(sprintf("Done in %.1f minutes", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
