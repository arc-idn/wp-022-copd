# NCD-I-02: check the community smoking tables built by R/03_community.R against the frozen edition-1 table
# (data/frozen/copd_riskesdas.rds). National prevalence, smokers, provinces and urban/rural must match exactly;
# the sex table was empty in edition 1 and is the only difference. Run from analysis/: Rscript R/cmp_frozen.R
suppressPackageStartupMessages({library(dplyr); library(haven)})
source("R/03_community.R")
old <- readRDS("data/frozen/copd_riskesdas.rds")
ok <- TRUE
for (y in c("r2018", "r2023")) {
  n <- RK[[y]]; o <- old[[y]]
  same <- isTRUE(all.equal(n$prev_all, o$prev_all)) && isTRUE(all.equal(n$n_smokers, o$n_smokers)) && identical(n$n_raw, o$n_raw) &&
    isTRUE(all.equal(as.data.frame(n$prov), as.data.frame(o$prov))) && isTRUE(all.equal(n$urb$prev, o$urb$prev))
  cat(y, if (same) "identical to the frozen table" else "DIFFERS", "\n"); ok <- ok && same
}
quit(status = !ok)
