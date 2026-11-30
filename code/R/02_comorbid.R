# NCD-I-02: corrections to the comorbidity tables and the lung-function coverage (edition 2).
# Fault in edition 1: these measures are read from HOSPITAL (FKRTL) claims, but their percentages were divided by the
# whole analytic cohort (77,508 patients), which also holds 22,036 patients seen only in primary care (FKTP) and
# therefore without any hospital diagnosis field. The denominator is now the 55,472 patients with a hospital claim
# that carries COPD (J40-J44). Table E2 (number of comorbidities) also sent patients with a missing diagnosis
# field to "3+" in edition 1 (a NULL term made the SQL sum NULL, which fell into the else branch).
# Needs: A and pt (frozen bundle). Optional: data/comorbid_fkrtl_claims.rds from R/00_extract_comorbid.R.
FKRTL_PTS <- A$cohort_flow$copd_dx_pts
stopifnot(
  FKRTL_PTS == sum(A$comorbid_count$n_pts), # the published E2 covers the same patients
  FKRTL_PTS == sum(pt$any_fkrtl, na.rm = TRUE), # patients with a hospital claim carrying COPD
  nrow(pt) == A$cohort_flow$analytic_cohort
)
A$n_fkrtl_pts <- FKRTL_PTS
A$n_fktp_only_pts <- nrow(pt) - FKRTL_PTS

# Table E1 shares: patients with the condition in a hospital diagnosis field / hospital patients.
A$comorbid_edition1 <- A$comorbid
A$comorbid$pct <- round(100 * A$comorbid$n_pts / FKRTL_PTS, 1)

# Lung-function and respiratory-therapy coverage: INA-CBG procedure codes exist on hospital claims only.
A$spiro_coverage <- list(
  n_pts = FKRTL_PTS, n_spiro = sum(pt$any_spiro & pt$any_fkrtl, na.rm = TRUE),
  pct = round(100 * sum(pt$any_spiro & pt$any_fkrtl, na.rm = TRUE) / FKRTL_PTS, 1)
)
A$resp_ther_coverage <- list(
  n_pts = FKRTL_PTS, n = sum(pt$any_resp_ther & pt$any_fkrtl, na.rm = TRUE),
  pct = round(100 * sum(pt$any_resp_ther & pt$any_fkrtl, na.rm = TRUE) / FKRTL_PTS, 1)
)

# Comorbidity flags per patient from the raw hospital claims (same rule as the engine: FKL15A or SDX).
COM_RX <- c(
  ht = "I1[0-5]", ihd = "I2[0-5]", hf = "I50", stroke = "I6", dm = "E1[0-4]",
  pneumonia = "J1[2-8]", tb = "A1[5-9]", lungca = "C34", anemia = "D6[0-4]"
)
COM_FIVE <- c("ht", "ihd", "hf", "dm", "pneumonia") # the five conditions counted in Table E2
comorbid_from_claims <- function(cl) {
  up <- function(x) toupper(as.character(x))
  dx <- up(cl$FKL15A)
  sdx <- up(cl$SDX)
  # a missing field is "no diagnosis here", never a missing answer: every flag is TRUE or FALSE
  has <- function(rx) {
    (!is.na(dx) & grepl(paste0("^", rx), dx, perl = TRUE)) | (!is.na(sdx) & grepl(paste0("(^|[^A-Z])", rx), sdx, perl = TRUE))
  }
  copd <- function(col) !is.na(col) & grepl("^J4[0-4]", up(col), perl = TRUE)
  is_case <- copd(cl$FKL15A) | copd(cl$FKL16) | copd(cl$FKL17A) | copd(cl$FKL18) |
    (!is.na(sdx) & grepl("(^|[^A-Z])J4[0-4]", sdx, perl = TRUE))
  pid <- cl$PSTV01
  flags <- sapply(COM_RX, function(rx) as.integer(has(rx)))
  per_pid <- rowsum(flags, pid, reorder = TRUE) > 0
  case_pid <- rowsum(as.integer(is_case), pid, reorder = TRUE)[, 1] > 0
  list(flags = per_pid[case_pid, , drop = FALSE], n_pts = sum(case_pid), n_all = nrow(per_pid))
}
comorbid_tables <- function(flags) {
  n_pts <- colSums(flags)
  e1 <- data.frame(key = names(n_pts), n_pts = as.numeric(n_pts), row.names = NULL)
  ncc <- rowSums(flags[, COM_FIVE, drop = FALSE])
  lab <- ifelse(ncc >= 3, "3+", as.character(ncc))
  e2 <- data.frame(n_komorbid = c("0", "1", "2", "3+"))
  e2$n_pts <- as.numeric(vapply(e2$n_komorbid, function(k) sum(lab == k), numeric(1)))
  e2$pct <- round(100 * e2$n_pts / sum(e2$n_pts), 1)
  list(e1 = e1, e2 = e2)
}
claims_file <- "data/comorbid_fkrtl_claims.rds"
A$comorbid_count_edition1 <- A$comorbid_count
A$comorbid_count <- NULL # no corrected Table E2 until the raw hospital claims are in data/
A$comorbid_recomputed <- FALSE
if (file.exists(claims_file)) {
  cc <- comorbid_from_claims(readRDS(claims_file))
  stopifnot(cc$n_pts == FKRTL_PTS) # same 55,472 patients as the published cohort
  tb <- comorbid_tables(cc$flags)
  # the shares in Table E1 must come back exactly from the raw rows
  e1_old <- setNames(A$comorbid_edition1$n_pts, c(
    "Hipertensi (I10-15)" = "ht", "Pneumonia (J12-18)" = "pneumonia", "Tuberkulosis (A15-19)" = "tb",
    "Gagal Jantung (I50)" = "hf", "Penyakit Jantung Iskemik (I20-25)" = "ihd", "Diabetes (E10-14)" = "dm",
    "Anemia (D60-64)" = "anemia", "Stroke (I60-69)" = "stroke", "Kanker Paru (C34)" = "lungca"
  )[A$comorbid_edition1$komorbid])
  stopifnot(all(tb$e1$n_pts[match(names(e1_old), tb$e1$key)] == e1_old))
  A$comorbid_count <- tb$e2
  A$comorbid_recomputed <- TRUE
}
