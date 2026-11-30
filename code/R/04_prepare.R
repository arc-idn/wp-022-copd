# Step 4. Loads the frozen aggregate bundle (R/01_bundle.R), applies the corrections of the denominators (R/02_comorbid.R), builds the community
# smoking context (R/03_community.R), and defines the English display labels, the chart palette and the helpers of the exhibits. The bundle
# holds the Indonesian category strings of the engine; only the display strings change here, never a count.
# Reads: copd_jkn_aggregates.rds, data/comorbid_fkrtl_claims.rds, data/community_*_raw.rds, data/display_translation_en.json. Writes: nothing.

# ---- the bundle, the corrected denominators and the smoking context (list A, patient table pt, smoking list RK) -----------------------
analysis <- local({
  source("R/01_bundle.R", local = TRUE)
  source("R/02_comorbid.R", local = TRUE)
  source("R/03_community.R", local = TRUE)
  list(A = A, RK = RK, pt = pt)
})
A <- analysis$A
RK <- analysis$RK
pt <- analysis$pt
OUT_DIR <- "outputs"
XL <- list()                                              # every table written to outputs/tables/ is collected here

# ---- palette: the centre colours of the house kit (navy for the non-communicable diseases), kept from the earlier edition -------------
NAVY <- ARC_THEMES$navy[["theme"]]
BLUE <- "#5f8fbf"
RED <- ARC_DEEP
AMBER <- ARC_GOLD
TEAL <- "#1F5E6B"
GREY <- ARC_MUTED
GREEN <- "#7FB6BF"
PURPLE <- "#6E1A34"
ORANGE <- ARC_RUST
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
GRP_COLS <- c("COPD (J44)" = NAVY, "Emphysema (J43)" = PURPLE, "Chronic bronchitis (J41-J42)" = TEAL, "Bronchitis NOS (J40)" = AMBER, "Other" = GREY)
LVL_COLS <- c("FKTP (Primary)" = TEAL, "FKRTL Outpatient" = BLUE, "FKRTL Inpatient" = NAVY)
SEV_COLS <- c("Mild (INA-CBG)" = TEAL, "Moderate (INA-CBG)" = AMBER, "Severe (INA-CBG)" = RED)

th <- function(b = 12) theme_arc(b)                        # ARC chart theme: black x and y axes, no grid
gfmt <- function(g) gt_arc(g)                              # ARC table style

# ---- helpers of the exhibits ------------------------------------------------------------------------------------------------------
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 | ICD-10 J44 (core) + J40-J43, excluding asthma | FKTP + FKRTL | PSTV15-weighted (national projection)"
wrapcap <- function(x, n = 105) paste(strwrap(x, n), collapse = "\n")
fmt <- function(x) ifelse(is.na(x), "0", formatC(round(x), format = "d", big.mark = ","))
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
denom <- tibble::tibble(
  yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6
)
jkn24 <- denom$jkn[denom$yr == 2024]
addXL <- function(name, df) {
  XL[[name]] <<- as.data.frame(df)
  invisible(df)
}

# ---- English display labels (the engine carries Indonesian strings; counts, variable names and structure are unchanged) -----------------
rc <- function(x, map) {
  x <- as.character(x)
  ifelse(x %in% names(map), unname(map[x]), x)
}
relab <- function(df, col, map) {
  if (!is.null(df) && col %in% names(df)) {
    x <- df[[col]]
    if (is.factor(x)) {
      levels(x) <- rc(levels(x), map) # keep the factor order of the engine
      df[[col]] <- x
    } else {
      df[[col]] <- rc(x, map)
    }
  }
  df
}

GRP_MAP <- c(
  "PPOK (J44)" = "COPD (J44)", "Emfisema (J43)" = "Emphysema (J43)", "Bronkitis Kronik (J41-J42)" = "Chronic bronchitis (J41-J42)",
  "Bronkitis NOS (J40)" = "Bronchitis NOS (J40)", "Lainnya" = "Other",
  "Eksaserbasi (J44.0/.1 / RI PPOK)" = "COPD admission (the exacerbation proxy)"
)
SEX_MAP <- c("Laki-laki" = "Male", "Perempuan" = "Female")
ISL_MAP <- c(
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Sulawesi" = "Sulawesi", "Bali-Nusra" = "Bali-Nusra",
  "Kalimantan" = "Kalimantan", "Maluku-Papua" = "Maluku-Papua", "Tidak diketahui" = "Unknown"
)
PROV_MAP <- c("Kepulauan Riau" = "Riau Islands", "Tidak diketahui" = "Unknown")
SET_MAP <- c("Rawat Jalan (RJTL)" = "Outpatient (RJTL)", "Rawat Inap (RITL)" = "Inpatient (RITL)")
LVL_MAP <- c("FKTP (Primer)" = "FKTP (Primary)", "FKRTL Rawat Jalan" = "FKRTL Outpatient", "FKRTL Rawat Inap" = "FKRTL Inpatient")
OWN_MAP <- c("Publik" = "Public", "Swasta" = "Private", "Lainnya" = "Other")
REF_MAP <- c(
  "Rumah Sakit" = "Hospital", "Puskesmas" = "Community Health Centre (Puskesmas)", "Klinik Pratama" = "Primary Clinic",
  "Dokter Umum" = "General Practitioner", "Klinik Utama" = "Main Clinic", "Apotik" = "Pharmacy",
  "Lainnya" = "Other", "Pemerintah" = "Government", "Dokter Gigi" = "Dentist", "Laboratorium" = "Laboratory"
)
KAT_MAP <- c("Rawat inap eksaserbasi (ACSC)" = "COPD admission (the exacerbation proxy)", "Rawat jalan PPOK" = "COPD outpatient")
COM_MAP <- c(
  "Hipertensi (I10-15)" = "Hypertension (I10-15)", "Pneumonia (J12-18)" = "Pneumonia (J12-18)",
  "Tuberkulosis (A15-19)" = "Tuberculosis (A15-19)", "Gagal Jantung (I50)" = "Heart failure (I50)",
  "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-25)", "Diabetes (E10-14)" = "Diabetes (E10-14)",
  "Anemia (D60-64)" = "Anaemia (D60-64)", "Stroke (I60-69)" = "Stroke (I60-69)", "Kanker Paru (C34)" = "Lung cancer (C34)"
)
SEG_MAP <- c("PBPU (Mandiri)" = "PBPU (self-paying)", "Bukan Pekerja" = "Non-worker")
PBI_MAP <- c("Non-PBI" = "Non-PBI", "PBI (disubsidi)" = "PBI (subsidised)")
CHAR_MAP <- c(
  "Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment",
  "Kelas Rawat" = "Care class", "Pulau" = "Island", "Kelompok Diagnostik" = "Diagnostic group"
)
CLASS_MAP <- c("Kelas III" = "Class III", "Kelas II" = "Class II", "Kelas I" = "Class I")
HOSP_MAP <- c(
  "RS Kelas A" = "Class A hospital", "RS Kelas B" = "Class B hospital", "RS Kelas C" = "Class C hospital",
  "RS Kelas D" = "Class D hospital", "RS Khusus/Lain" = "Specialty or other hospital"
)
SEV_MAP <- c("Ringan (INA-CBG)" = "Mild (INA-CBG)", "Sedang (INA-CBG)" = "Moderate (INA-CBG)", "Berat (INA-CBG)" = "Severe (INA-CBG)")
COV_MAP <- c("FKRTL saja" = "Hospital (FKRTL) only", "FKTP saja" = "Primary care (FKTP) only", "FKTP + FKRTL" = "Both levels (FKTP + FKRTL)")
# the level column mixes sex, age, segment, class, island and diagnostic-group values
LEVEL_MAP <- c(SEX_MAP, SEG_MAP, ISL_MAP, CLASS_MAP, HOSP_MAP, GRP_MAP)

A$strata_patient <- relab(A$strata_patient, "grp", GRP_MAP)
A$prev_year <- relab(A$prev_year, "grp", GRP_MAP)
A$fktp_dx <- relab(A$fktp_dx, "grp", GRP_MAP)
A$los <- relab(A$los, "grp", GRP_MAP)
A$cfr_exac <- relab(A$cfr_exac, "grp", GRP_MAP)
A$sex_dist <- relab(A$sex_dist, "sex_lab", SEX_MAP)
A$age_sex <- relab(A$age_sex, "sex_lab", SEX_MAP)
A$geo_island <- relab(A$geo_island, "island", ISL_MAP)
A$geo_prov <- relab(A$geo_prov, "island", ISL_MAP)
A$geo_prov <- relab(A$geo_prov, "prov_name", PROV_MAP)
A$served_rate_island <- relab(A$served_rate_island, "island", ISL_MAP)
A$served_rate_prov <- relab(A$served_rate_prov, "island", ISL_MAP)
A$served_rate_prov <- relab(A$served_rate_prov, "prov_name", PROV_MAP)
A$cbg_sev_dist <- relab(A$cbg_sev_dist, "severity", SEV_MAP)
A$coverage <- relab(A$coverage, "grpc", COV_MAP)
A$setting_split <- relab(A$setting_split, "setting", SET_MAP)
A$util_year <- relab(A$util_year, "level", LVL_MAP)
A$ownership <- relab(A$ownership, "owner", OWN_MAP)
A$referrer_type <- relab(A$referrer_type, "perujuk", REF_MAP)
A$cost_setting <- relab(A$cost_setting, "kategori", KAT_MAP)
A$comorbid <- relab(A$comorbid, "komorbid", COM_MAP)
A$ses_gradient <- relab(A$ses_gradient, "segmen", SEG_MAP)
A$ses_gradient <- relab(A$ses_gradient, "pbi", PBI_MAP)
for (nm in c("repr_index", "table1", "genpop_dist")) {
  A[[nm]] <- relab(A[[nm]], "char", CHAR_MAP)
  A[[nm]] <- relab(A[[nm]], "level", LEVEL_MAP)
}
A$los_class <- relab(A$los_class, "kelas_rs", HOSP_MAP)
display_map <- unlist(jsonlite::fromJSON("data/display_translation_en.json"))

# English meta strings (override the Indonesian text carried by the engine; no number changes)
A$meta$source <- "the BPJS Kesehatan sample database (BPJS_DB_NAME), reguler schema (1% household sample, an unbiased frame for population trends and rates)"
A$meta$case_def <- "COPD patient = >=1 claim with J44 (COPD) or J40-J43 (chronic bronchitis and emphysema) in FKL15A/16/17A/18/SDX. Asthma (J45-J46) is excluded. FKTP: FKP15 J40-J44."
A$meta$exac_def <- "Every hospital admission with a COPD diagnosis (J40-J44) in any diagnosis field (proxy for an avoidable admission, OECD ACSC)."
A$meta$cost_def <- "Cost = FKL48 (verified cost, verified-paid), PSTV15-weighted, /1e9 = billion Rupiah. Disease cost scope = FKRTL claims with a COPD ICD code (FKL15A/SDX)."
A$meta$proxy_def <- "Spirometry = INA-CBG 'PULMONARY FUNCTION TEST' (diagnostic proxy); oxygen/nebulisation = 'RESPIRATORY TRACT THERAPY'/rehabilitation (proxy, deliberately honest); smoking = a major risk factor but NOT recorded in claims."
A$meta$years <- "2015-2024"
A$meta$weight <- "PSTV15 (national projection)"
