# 03_check_bundle.R  Parity check: the objects rebuilt in R against the bundle of the old database engine
# Reads:  list A from make_tables() (R/02_tables.R) and a reference bundle (default
#         data/frozen/engine_bundle_2026-08-29/diabetes_jkn_aggregates.rds, built by the old engine on 29 Aug 2026)
# Makes:  a table with one row per bundle object: SAME (values and row order), ORDER (same values, other row order: a SQL
#         GROUP BY has no order of its own) or DIFF (with the largest absolute difference), and a note.
# Run on its own:  source("R/00_extract.R"); source("R/01_clean.R"); source("R/02_tables.R"); source("R/03_check_bundle.R")
#                  check_against_bundle(make_tables(clean_all(extract_raw(), cost_field = "FKL48")))
# The old engine summed the verified amount FKL48, so the parity run uses cost_field = "FKL48"; the run on the billed amount
# FKL47 is the comparison that shows how far billed and verified spending are apart.

# (set options(arc_parity = TRUE) BEFORE make_tables() to switch the corrections off)
check_against_bundle <- function(A, ref_file = "data/frozen/engine_bundle_2026-08-29/diabetes_jkn_aggregates.rds") {
  ref <- readRDS(ref_file)
  num <- function(c) if (inherits(c, "integer64")) as.numeric(bit64::as.double.integer64(c)) else c
  norm <- function(x) {
    if (is.data.frame(x)) {
      x <- as.data.frame(x); rownames(x) <- NULL
      x[] <- lapply(x, function(c) { c <- num(c); if (is.factor(c)) as.character(c) else if (is.integer(c)) as.numeric(c) else c })
    } else if (inherits(x, "integer64")) x <- as.numeric(bit64::as.double.integer64(x))
    else if (is.list(x)) x <- lapply(x, norm)
    x
  }
  sorted <- function(x) { if (!is.data.frame(x) || !nrow(x)) return(x); x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]; rownames(x) <- NULL; x }
  maxdiff <- function(a, b) {
    if (!is.data.frame(a) || !is.data.frame(b) || !identical(dim(a), dim(b))) return(NA_real_)
    d <- vapply(names(b), function(k) if (is.numeric(a[[k]]) && is.numeric(b[[k]])) max(abs(a[[k]] - b[[k]]), na.rm = TRUE) else NA_real_, 0)
    if (all(is.na(d))) NA_real_ else max(d, na.rm = TRUE)
  }
  one <- function(k) {
    a <- norm(A[[k]]); b <- norm(ref[[k]])
    if (is.null(a)) return(c("MISSING", ""))
    if (isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 1e-9))) return(c("SAME", ""))
    if (isTRUE(all.equal(sorted(a), sorted(b), check.attributes = FALSE, tolerance = 1e-9))) return(c("ORDER", ""))
    d <- maxdiff(sorted(a), sorted(b))
    c("DIFF", if (is.na(d)) "" else paste("max abs difference", format(d)))
  }
  keys <- setdiff(names(ref), "meta")
  r <- t(vapply(keys, one, character(2)))
  out <- data.frame(object = keys, status = r[, 1], note = r[, 2], stringsAsFactors = FALSE)
  rownames(out) <- NULL
  print(table(out$status)); if (any(out$status != "SAME")) print(out[out$status != "SAME", ])
  invisible(out)
}
