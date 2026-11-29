# Step 6. House look of the exhibits: centre palette (MNT, ochre) by name, chart theme, number format, and the helpers that write the
# numbers behind every exhibit to outputs/tables/ (the ggplot wrapper, addXL and ex_tab). Reads R/arc_style.R (through
# R/04_setup.R) and the objects of R/05_objects.R; writes nothing by itself.

## ---- House chart theme and table style from R/arc_style.R, centre palette (MNT: ochre) by name -----------------------
th   <- function(b = 12) theme_arc(b)
OCHRE <- arc_palette("MNT", "lead"); TINT <- arc_palette("MNT", "tint")
NAVY <- ARC_FIX[["navy"]]; TEAL <- ARC_FIX[["teal"]]; AMBER <- ARC_FIX[["gold"]]; RED <- ARC_FIX[["rust"]]
PURPLE <- ARC_FIX[["purple"]]; GREEN <- ARC_FIX[["green"]]; ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
SEQ_LO <- arc_palette("MNT", "seq")[1]; SEQ_HI <- arc_palette("MNT", "seq")[6]
ISLAND_COLS <- setNames(c(OCHRE, NAVY, TEAL, PURPLE, GREEN, RED, GREY), c(ISLANDS, "Unknown"))
GRP_COLS <- setNames(c(OCHRE, NAVY, RED, TEAL, PURPLE, GREEN, ORANGE, AMBER, GREY), GRP_LEVELS)
LVL_COLS <- c("Primary care (FKTP)" = TEAL, "Hospital outpatient (FKRTL)" = TINT, "Hospital inpatient (FKRTL)" = OCHRE)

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
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ..., environment = parent.frame()) {
  if (is.data.frame(data)) {
    lab <- sub("^fig-", "", knitr::opts_current$get("label")); if (is.null(lab) || !length(lab)) lab <- "fig"
    .fign[[lab]] <<- (.fign[[lab]] %||% 0L) + 1L
    addXL(paste0(lab, "_fig", .fign[[lab]]), data) }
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
