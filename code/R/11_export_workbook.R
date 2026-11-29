# Step 11. Companion workbooks: the aggregate tables of the analysis as one sheet each (tables_diabetes_jkn.xlsx) and every exhibit of the paper as
# one sheet (diabetes_jkn_report_tables.xlsx). Reads list A (R/05_objects.R) and the record of exhibits XL (R/06_house.R); writes both files to outputs/.
write_workbook <- function() {
  invisible({
    ac <- function(d) { if (is.data.frame(d)) d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c); d }
    keep <- setdiff(names(A), c("meta", "pt", "n_pt", "mort", "prolanis", "stable_sub", "served_rate_seg", "ci_visits", "ci_inp", "ci_comp", "ses_gradient_inp", "amput", "icl_text",
                                "cost_latest_year", "cost_latest_bil_proj", "cost_latest_bil_insm"))
    tabs <- lapply(A[keep], ac); tabs <- tabs[vapply(tabs, is.data.frame, logical(1))]
    tabs$stable_sub <- ac(A$stable_sub$compare); tabs$served_rate_seg <- ac(A$served_rate_seg$rate_tbl); tabs$ses_gradient_inp <- ac(A$ses_gradient_inp$table)
    tabs$concentration_index <- data.frame(measure = c("visits", "ever admitted", "complications"), CI = c(A$ci_visits$CI, A$ci_inp$CI, A$ci_comp$CI))
    names(tabs) <- substr(names(tabs), 1, 31)
    writexl::write_xlsx(tabs, file.path(OUT_DIR, "tables_diabetes_jkn.xlsx"))
    ## every exhibit of the paper in one workbook (sheet = exhibit name, 31 characters at most)
    sheets <- setNames(XL, substr(make.unique(substr(names(XL), 1, 28), sep = "_"), 1, 31))
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "diabetes_jkn_report_tables.xlsx"))
  })
}
