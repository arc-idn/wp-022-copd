# Step 6. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style. Sourced first by the paper
# (report_copd_EN.qmd). All paths are relative to the analysis folder (Quarto and RStudio run the chunks of a document in the folder of the
# document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("bit64", "svglite", "dplyr", "tidyr", "haven", "jsonlite", "stringr", "forcats", "ggplot2", "scales", "patchwork", "ggrepel", "gt",
           "writexl", "sf", "rmapshaper", "ragg", "tibble", "knitr")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
invisible(lapply(setdiff(.pkgs, c("knitr", "jsonlite", "tibble")), function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
dir.create("outputs", showWarnings = FALSE)           # the companion workbook and the register of numbers are written here
dir.create(file.path("outputs", "tables"), showWarnings = FALSE)   # numbers behind every exhibit (csv)
if (!dir.exists("data")) stop("Missing the folder data/ next to this file (see README.md).")

# ---- ARC house style: theme_arc() for charts, gt_arc() for tables, figures drawn at the width they are shown ----------------
source("R/arc_style.R")
arc_fig_width(8)
