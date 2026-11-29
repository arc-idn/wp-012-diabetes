# Step 6. House look of the exhibits: centre palette (NCD, navy) by name, chart theme, number format, and the helpers that write the
# numbers behind every exhibit to outputs/tables/ (the ggplot wrapper, addXL and ex_tab). Reads R/arc_style.R (through
# R/04_setup.R) and the objects of R/05_objects.R; writes nothing by itself.

## ---- House chart theme and table style from R/arc_style.R, centre palette (NCD: navy) by name -----------------------
th   <- function(b = 12) theme_arc(b)
LEAD <- arc_palette("NCD", "lead"); TINT <- arc_palette("NCD", "tint")
NAVY <- ARC_FIX[["navy"]]; TEAL <- ARC_FIX[["teal"]]; AMBER <- ARC_FIX[["gold"]]; RED <- ARC_FIX[["rust"]]
PURPLE <- ARC_FIX[["purple"]]; GREEN <- ARC_FIX[["green"]]; ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
SG_COLS <- setNames(c(LEAD, TEAL, AMBER, PURPLE), SUBGROUPS)
ISLAND_COLS <- setNames(c(LEAD, TEAL, AMBER, GREEN, PURPLE, RED, GREY), c(ISLANDS, "Unknown"))
SEG_COLS <- setNames(c(GREY, AMBER, ORANGE, LEAD, TEAL), SEGMENTS)
SEX_COLS <- c(Male = LEAD, Female = AMBER)
AGE_COLS <- setNames(c(TINT, TEAL, LEAD, RED), c("Under 18", "18-39", "40-59", "60 or more"))
LVL_COLS <- c(Outpatient = TEAL, Inpatient = LEAD)
SEV_COLS <- c(Mild = TINT, Moderate = AMBER, Severe = RED)

fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
short <- function(x) scales::label_number(scale_cut = scales::cut_short_scale())(x)   # 1.2M, 340K

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<chunk>.csv --------------------------
`%||%` <- function(a, b) if (is.null(a) || !length(a) || (length(a) == 1 && is.na(a))) b else a
XL <- list(); .fign <- list()
addXL <- function(name, df) {
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df) }
.fig_csv <- function(data) {                       # writes the data of the figure of the current chunk to outputs/tables/<label>_fig<n>.csv
  lab <- sub("^fig-", "", knitr::opts_current$get("label")); if (is.null(lab) || !length(lab)) lab <- "fig"
  .fign[[lab]] <<- (.fign[[lab]] %||% 0L) + 1L
  addXL(paste0(lab, "_fig", .fign[[lab]]), data) }
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ..., environment = parent.frame()) {
  if (is.data.frame(data)) .fig_csv(data)
  ggplot2::ggplot(data, mapping, ..., environment = environment) }

## ---- A table of the paper: the data it shows go to outputs/tables/<name>.csv and the workbook; the table is a pipe table -----------
## `data` is written as it stands (before any formatting); `digits` names the columns shown with a fixed number of decimals and a
## thousands separator; `labels` renames columns for the reader; numeric columns are right-aligned, text columns left-aligned.
ex_tab <- function(data, name, labels = NULL, digits = NULL, show = NULL, right = NULL) {
  addXL(name, data)
  d <- as.data.frame(data, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (!is.null(show)) d <- d[, show, drop = FALSE]
  align <- ifelse(vapply(d, is.numeric, logical(1)) | names(d) %in% right, "r", "l")
  for (cn in names(d)) if (is.numeric(d[[cn]]))                   # fixed decimals where named, otherwise as stored (years, counts)
    d[[cn]] <- if (cn %in% names(digits)) ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = digits[[cn]], big.mark = ","))
               else ifelse(is.na(d[[cn]]), "-", as.character(d[[cn]]))
  if (!is.null(labels)) names(d)[match(names(labels), names(d))] <- unlist(labels)
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}

## ---- Chart helpers shared by the figures (one place for the look of a bar chart) -----------------------------------------------
# horizontal bars sorted by value: d has the category `cat`, the value `val` and an optional label text `lab`; fill = one colour or a named vector by category
hbar <- function(d, val, cat, lab = NULL, fill = LEAD, cols = NULL, xlab = NULL, sort = TRUE, pad = 0.18, pct = FALSE) {
  .fig_csv(d); d <- as.data.frame(d); d$.v <- d[[val]]; d$.c <- as.character(d[[cat]])
  d$.c <- if (sort) forcats::fct_reorder(d$.c, d$.v) else factor(d$.c, levels = rev(unique(d$.c)))
  d$.l <- if (!is.null(lab)) d[[lab]] else if (pct) paste0(f(d$.v, 1), "%") else short(d$.v)
  p <- ggplot2::ggplot(d, aes(.v, .c)) + (if (is.null(cols)) geom_col(width = 0.68, fill = fill) else geom_col(aes(fill = .c), width = 0.68, show.legend = FALSE)) +
    geom_text(aes(label = .l), hjust = -0.08, size = 3.3, colour = "black") +
    scale_x_continuous(expand = expansion(mult = c(0, pad)), labels = if (pct) function(x) paste0(x, "%") else short) + labs(x = xlab, y = NULL) + th()
  if (!is.null(cols)) p <- p + scale_fill_manual(values = cols)
  p }
# vertical bars in a given order (years, bands): value labels above the bars
vbar <- function(d, cat, val, lab = NULL, fill = LEAD, cols = NULL, ylab = NULL, xlab = NULL, pct = FALSE, size = 3.2) {
  .fig_csv(d); d <- as.data.frame(d); d$.c <- d[[cat]]; d$.v <- d[[val]]
  d$.l <- if (!is.null(lab)) d[[lab]] else if (pct) paste0(f(d$.v, 1), "%") else short(d$.v)
  ggplot2::ggplot(d, aes(.c, .v)) + (if (is.null(cols)) geom_col(width = 0.7, fill = fill) else geom_col(aes(fill = as.character(.c)), width = 0.7, show.legend = FALSE)) +
    geom_text(aes(label = .l), vjust = -0.5, size = size, colour = "black") +
    (if (!is.null(cols)) scale_fill_manual(values = cols)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.14)), labels = if (pct) function(x) paste0(x, "%") else short) + labs(x = xlab, y = ylab) + th()
}
