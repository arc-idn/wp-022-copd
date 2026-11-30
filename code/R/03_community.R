# NCD-I-02: community smoking context (Riskesdas 2018, SKI 2023) from the local source columns in data/.
# Builds the list RK used by the Triangulation section. COPD itself is not asked in either survey, so the
# context is the dominant risk factor, current tobacco smoking, in adults 15 years and older, weighted.
# Decisions (change here, then render again): adult = age >= 15; smoker = hbv_current_smoking_binary == "Yes";
# weight = weight_total (weight_final if weight_total is absent); provinces with fewer than 200 respondents dropped;
# urban/rural = district_type CITY/DISTRICT. Sex comes from the source column `gender`.
wprev <- function(flag, w) {
  ok <- !is.na(flag) & !is.na(w) & w > 0
  100 * sum(w[ok & flag], na.rm = TRUE) / sum(w[ok], na.rm = TRUE)
}
wn <- function(flag, w) {
  ok <- !is.na(flag) & !is.na(w) & w > 0
  sum(w[ok & flag], na.rm = TRUE)
}
community_year <- function(path, year) {
  if (!file.exists(path)) stop("Missing ", path, ": run R/00_extract_community.R once (needs ARC_DATAVERSE).")
  d <- readRDS(path)
  wv <- intersect(c("weight_total", "weight_final"), names(d))[1]
  d <- d |>
    dplyr::transmute(
      w = as.numeric(.data[[wv]]),
      age = suppressWarnings(as.numeric(haven::zap_labels(age))),
      sex = as.character(haven::as_factor(gender)),
      prov = as.character(province_gis_name),
      urb = as.character(haven::as_factor(district_type)),
      smk = as.character(haven::as_factor(hbv_current_smoking_binary))
    ) |>
    dplyr::mutate(smoker = ifelse(smk == "Yes", TRUE, ifelse(smk == "No", FALSE, NA)))
  ad <- d |> dplyr::filter(!is.na(age) & age >= 15)
  r <- list(
    year = year, wv = wv, n_raw = sum(!is.na(ad$smoker)),
    prev_all = wprev(ad$smoker, ad$w), n_smokers = wn(ad$smoker, ad$w)
  )
  r$sex <- ad |>
    dplyr::filter(!is.na(smoker), sex %in% c("Male", "Female")) |>
    dplyr::group_by(sex) |>
    dplyr::summarise(prev = wprev(smoker, w), n_raw = dplyr::n(), .groups = "drop")
  r$prov <- ad |>
    dplyr::filter(!is.na(smoker), !is.na(prov)) |>
    dplyr::group_by(prov) |>
    dplyr::summarise(prev = wprev(smoker, w), n_raw = dplyr::n(), smokers = wn(smoker, w), .groups = "drop") |>
    dplyr::filter(n_raw >= 200) |>
    dplyr::arrange(dplyr::desc(prev))
  r$urb <- ad |>
    dplyr::filter(!is.na(smoker), urb %in% c("CITY", "DISTRICT")) |>
    dplyr::group_by(urb) |>
    dplyr::summarise(prev = wprev(smoker, w), n_raw = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(urb = dplyr::recode(urb, CITY = "Urban", DISTRICT = "Rural"))
  r
}
RK <- list(
  r2018 = community_year("data/community_2018_raw.rds", 2018),
  r2023 = community_year("data/community_2023_raw.rds", 2023),
  meta = list(
    source = "ARC harmonised Riskesdas 2018 and SKI 2023 (stable integrated files, Dataverse)",
    var = "hbv_current_smoking_binary (current smoker); weight_total / weight_final; adults 15 years and older"
  )
)
