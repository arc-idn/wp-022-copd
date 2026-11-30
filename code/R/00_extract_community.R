# NCD-I-02: copy the uncleaned Riskesdas 2018 / SKI 2023 source columns that the smoking context needs.
# Optional refresh; normal rendering reads these local files, never Dataverse.
# Dataverse is read-only. Set ONE variable, ARC_DATAVERSE, to the Dataverse root before running:
#   Rscript analysis/R/00_extract_community.R
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
source_names <- c(`2018` = "Data Integrasi Stabil Riskesdas 2018.rds", `2023` = "Data Integrasi Stabil SKI 2023.rds")
for (yr in names(source_names)) {
  source_path <- file.path(DATAVERSE, "1. Population Based", "Riskesdas", "2. Data Hasil", source_names[[yr]])
  if (!file.exists(source_path)) stop("Missing Dataverse source: ", source_path, "; set ARC_DATAVERSE.")
  d <- readRDS(source_path)
  keep <- intersect(c("weight_total", "weight_final", "gender", "age", "province_gis_name", "district_type", "hbv_current_smoking_binary"), names(d))
  saveRDS(d[keep], file.path(DATA, paste0("community_", yr, "_raw.rds")))
  message(yr, ": ", nrow(d), " uncleaned source rows, columns kept: ", paste(keep, collapse = ", "))
  rm(d)
  gc()
}
