# Step 4. House look of the exhibits: the chart colours of the report (a few deliberate colours, as in the editions before), the chart theme with black x and y
# axes, number formats, and the helpers that write the numbers behind every exhibit to outputs/tables/ (addXL and gx). Reads R/arc_style.R (through R/02_setup.R)
# and the objects of R/03_load.R; writes nothing by itself.

## ---- House chart theme (black x and y axes, no grid) from R/arc_style.R; the report keeps its own restrained colours -----------------
th <- function(b = 12) theme_arc(b) + theme(legend.title = element_blank())   # no raw column name as a legend title
NAVY <- "#1e3a5f"; BLUE <- "#2d5a9e"; TEAL <- "#0f766e"; AMBER <- "#b45309"
RED <- "#b91c1c"; SLATE <- "#64748b"; GREEN <- "#15803d"; PLUM <- "#6d28d9"
PAL <- c(NAVY, BLUE, TEAL, AMBER, RED, PLUM, SLATE)
fmt <- function(x, d = 0) formatC(as.numeric(x), format = "f", digits = d, big.mark = ",")

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<name>.csv and to the workbook ---------------------
XL <- list()
addXL <- function(name, df) {
  XL[[name]] <<- as.data.frame(df)
  utils::write.csv(as.data.frame(df), file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df) }

## ---- A table of the paper: the data it shows go to outputs/tables/<name>.csv before any formatting; the table is a pipe table -----------
## Whole-number columns show as integers with a thousands separator, fractional columns with `dec` decimals (two when `dec` is 0 or not given),
## a year is never given a separator and a missing value shows as "not measured" (the rules of the house table of the earlier editions).
gx <- function(df, name, dec = NULL) {
  addXL(name, df)
  d <- as.data.frame(df, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  num  <- names(d)[vapply(d, is.numeric, logical(1))]
  yrc  <- intersect(num, c("Year", "yr", "year", "Tahun"))
  num  <- setdiff(num, yrc)
  whole <- num[vapply(d[num], function(v) all(is.na(v) | abs(v - round(v)) < 1e-9), logical(1))]
  frac  <- setdiff(num, whole)
  align <- ifelse(vapply(d, is.numeric, logical(1)), "r", "l")
  nd <- if (is.null(dec) || dec == 0) 2 else dec
  for (cn in names(d)) if (is.numeric(d[[cn]])) {
    d[[cn]] <- if (cn %in% yrc) ifelse(is.na(d[[cn]]), "not measured", formatC(d[[cn]], format = "f", digits = 0))
               else if (cn %in% whole) ifelse(is.na(d[[cn]]), "not measured", formatC(d[[cn]], format = "f", digits = 0, big.mark = ","))
               else ifelse(is.na(d[[cn]]), "not measured", formatC(d[[cn]], format = "f", digits = nd, big.mark = ","))
  } else d[[cn]] <- ifelse(is.na(d[[cn]]), "not measured", d[[cn]])
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}
capw <- function(x, n = 100) paste(strwrap(x, n), collapse = "\n")   # wraps a long label by hand where patchwork bypasses the kit's label wrapping
