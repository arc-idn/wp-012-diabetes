# 03_check_printed.R  Check of the rebuilt objects against the values printed in the edition of 29 August 2026
# Reads:  list A from make_tables() run in parity mode (options(arc_parity = TRUE), R/01_clean.R, C1 to C4 off) and the tables printed in the
#         edition, saved as data/frozen/edition_2026-08-29_printed/<table>.csv (one file per table, the numbers as they were printed)
# Makes:  check_against_printed(A) returns one row per compared column of the 24 objects whose code was lost (R/02b_edition3_objects.R and the
#         regular-sample blocks of R/02_tables.R): the table, the object, the column, the rows compared, the rows equal within the printing
#         precision, and the largest absolute difference. A column equal in every row is a rebuilt object that reproduces the printed values.
# Run:    options(arc_parity = TRUE); A <- make_tables(clean_all(extract_raw(), cost_field = "FKL48")); check_against_printed(A)
# The age-standardised ratio (Table I.7) is carried as printed, so it is not compared.

check_against_printed <- function(A, dir = "data/frozen/edition_2026-08-29_printed") {
  num <- function(x) suppressWarnings(as.numeric(gsub("[,−–]", function(m) if (m == ",") "" else "-", as.character(x))))
  num <- function(x) { x <- as.character(x); x <- gsub(",", "", x, fixed = TRUE); x <- gsub("[−–]", "-", x); suppressWarnings(as.numeric(x)) }
  # a printed table file holds the title row, the column names, the data rows and the source line (as the html table was read)
  prt <- function(id) { r <- utils::read.csv(file.path(dir, paste0(id, ".csv")), header = FALSE, stringsAsFactors = FALSE, colClasses = "character")
    d <- r[3:(nrow(r) - 1), , drop = FALSE]; names(d) <- unlist(r[2, ]); rownames(d) <- NULL; d }
  rows <- list()
  cmp <- function(id, obj, new, map) {                       # map: named vector, names = column of the printed table (position), values = column of `new`
    old <- prt(id); new <- as.data.frame(new)
    n <- min(nrow(old), nrow(new))
    for (j in seq_along(map)) {
      o <- num(old[[as.integer(names(map)[j])]]); nw <- if (is.numeric(new[[map[[j]]]])) new[[map[[j]]]] else num(new[[map[[j]]]])
      prec <- 10^-max(0, max(nchar(sub("^[^.]*\\.?", "", gsub(",", "", old[[as.integer(names(map)[j])]]))), 0))   # printing precision of the column
      d <- abs(o[seq_len(n)] - nw[seq_len(n)])
      rows[[length(rows) + 1]] <<- data.frame(table = id, object = obj, column = paste(names(old)[as.integer(names(map)[j])], "->", map[[j]]),
        printed_rows = nrow(old), rebuilt_rows = nrow(new), equal = sum(d <= prec * 0.5001 + 1e-9, na.rm = TRUE), compared = sum(!is.na(d)), max_abs_diff = if (all(is.na(d))) NA else max(d, na.rm = TRUE))
    }
  }
  cmp("A.3", "stable_sub", A$stable_sub$compare, c(`2` = "n", `3` = "any_inp", `4` = "c_nephro", `5` = "c_retino", `6` = "c_neuro", `7` = "k_ht"))
  cmp("B.6", "b_coverage", A$b_coverage, c(`2` = "raw", `3` = "wt", `4` = "pct"))
  cmp("B.7", "b_dxmix", A$b_dxmix, c(`2` = "raw", `3` = "wt"))
  cmp("D.3", "ref_gate", A$ref_gate, c(`3` = "n", `4` = "n_gate", `5` = "pct_gate"))
  cmp("D.4", "ref_type", A$ref_type[A$ref_type$pct >= 0.2, ], c(`2` = "raw", `3` = "wt", `4` = "pct"))
  cmp("D.5", "ref_geo", data.frame(p = c(A$ref_geo$pct_same_kab, A$ref_geo$pct_cross_kab, A$ref_geo$pct_cross_prov)), c(`2` = "p"))
  cmp("E.1", "geo_resfac", data.frame(p = c(A$geo_resfac$pct_same_kab, A$geo_resfac$pct_cross_kab, A$geo_resfac$pct_cross_prov)), c(`2` = "p"))
  cmp("E.2", "geo_outdistrict", A$geo_outdistrict[!is.na(A$geo_outdistrict$island), ], c(`2` = "n", `3` = "cross_prov", `4` = "pct_cross_prov"))
  sd <- A$service_deserts[!is.na(A$service_deserts$prov_name) & A$service_deserts$per_1000 > 0, ][1:12, ]
  cmp("E.3", "service_deserts", sd, c(`3` = "served_wt", `4` = "member_wt", `5` = "per_1000", `6` = "ratio_vs_best"))
  cmp("F.9", "cascade_ski", A$cascade_ski, c(`2` = "pct", `3` = "gap_from_measured"))
  co <- A$cooccur[!is.na(A$cooccur$both_pct) & A$cooccur$row != A$cooccur$col, ]; co <- co[order(-co$both_pct, -co$n_both), ][1:15, ]
  cmp("G.4", "cooccur", co, c(`3` = "both_pct", `4` = "n_both"))
  cmp("H.1", "cost_year_reg", A$cost_year_reg, c(`2` = "n_claims_raw", `3` = "cost_bil_insample", `4` = "cost_bil_proj", `5` = "mean_cost"))
  cmp("I.4", "served_rate_seg", A$served_rate_seg$rate_tbl, c(`2` = "served_wt", `3` = "member_wt", `4` = "per_1000"))
  cmp("I.5", "ci_*", data.frame(ci = c(A$ci_visits$CI, A$ci_inp$CI, A$ci_comp$CI)), c(`2` = "ci"))
  cmp("I.6", "ses_gradient_inp", A$ses_gradient_inp$table, c(`2` = "n", `3` = "pct_pos"))
  cmp("Q.1", "validator", A$validator, c(`2` = "observed", `3` = "expected"))
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out$status <- ifelse(out$compared > 0 & out$equal == out$compared & out$printed_rows == out$rebuilt_rows, "SAME", ifelse(out$equal == out$compared, "SAME (rows differ)", "DIFF"))
  print(out[, c("table", "object", "column", "equal", "compared", "max_abs_diff", "status")], right = FALSE)
  invisible(out)
}
