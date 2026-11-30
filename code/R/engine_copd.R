## ==========================================================================
## NCD-I-02 - Penyakit Paru Obstruktif Kronik (PPOK / COPD) dalam JKN Indonesia
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = J44 core (PPOK) + J40-J43 (bronkitis kronik,
## emfisema) di field diagnosis manapun (FKL15A/16/17A/18 + SDX). EXCLUDE J45-J46
## (asma) -- unit terpisah. Eksaserbasi = J44.0/J44.1 ATAU rawat inap dgn dx PPOK.
## Weighted by PSTV15. Codebook-correct PSTV/FKL. COST = FKL48 (biaya verifikasi /
## verified-paid). Comorbidity = FKL15A+SDX. integer64 via bit64. dev/render in RMD.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Run from the analysis/ folder of the project (the bundle and engine.log are written here).
OUT <- normalizePath(".")
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- COPD case definition (SWAP POINTS) ------------------------------------
## J44 = PPOK (core); J40 bronkitis NOS, J41 bronkitis kronik simpleks/mukopurulen,
## J42 bronkitis kronik NOS, J43 emfisema. EXCLUDE J45/J46 (asma) = unit lain.
## 3-char primary; 4-char prefix on SDX.
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^J4[0-4]' THEN upper(left(trim(%s),3)) END", col, col)
COPD_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'J4[0-4]'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
COPD_DX_BOOL  <- "(upper(\"FKL15A\") ~ '^J4[0-4]' OR upper(\"FKL16\") ~ '^J4[0-4]' OR upper(\"FKL17A\") ~ '^J4[0-4]' OR upper(\"FKL18\") ~ '^J4[0-4]' OR upper(\"SDX\") ~ '(^|[^A-Z])J4[0-4]')"
## J44 core only (PPOK murni) for the strict headline
J44_BOOL <- "(upper(\"FKL15A\") ~ '^J44' OR upper(\"FKL16\") ~ '^J44' OR upper(\"FKL17A\") ~ '^J44' OR upper(\"FKL18\") ~ '^J44' OR upper(\"SDX\") ~ '(^|[^A-Z])J44')"
## Eksaserbasi akut = J44.0 (dgn infeksi sal napas bawah akut) / J44.1 (dgn eksaserbasi NOS),
## ATAU sebuah rawat inap PPOK (proxy ACSC avoidable admission, OECD).
EXAC_DX  <- "(upper(\"FKL15A\") ~ '^J44[01]' OR upper(\"FKL16\") ~ '^J44[01]' OR upper(\"SDX\") ~ '(^|[^A-Z])J44[01]')"
## INA-CBG proxies (honest, marked as proxy):
##  spirometri / uji fungsi paru -> diagnostik PPOK; terapi sal napas / oksigen-nebulisasi
SPIRO_CBG <- "(upper(\"FKL19A\") ~ 'UJI FUNGSI PARU|FUNGSI PARU|SPIROMETRI')"
RESP_THER_CBG <- "(upper(\"FKL19A\") ~ 'TERAPI SALURAN PERNAF|TERAPI SALURAN PERNAP|REHABILITASI')"
## INA-CBG severity tag (PENYAKIT PARU OBSTRUKTIF KRONIS RINGAN/SEDANG/BERAT)
CBG_SEV <- "CASE
   WHEN upper(\"FKL19A\") ~ 'OBSTRUKTIF KRONIS BERAT'  THEN 'Berat (INA-CBG)'
   WHEN upper(\"FKL19A\") ~ 'OBSTRUKTIF KRONIS SEDANG' THEN 'Sedang (INA-CBG)'
   WHEN upper(\"FKL19A\") ~ 'OBSTRUKTIF KRONIS RINGAN' THEN 'Ringan (INA-CBG)'
   ELSE NULL END"
## diagnostic subgroup (rank: J44 PPOK > J43 emfisema > J41/J42 bronkitis kronik > J40)
grank <- function(code) sprintf("CASE WHEN %1$s='J44' THEN 1 WHEN %1$s='J43' THEN 2 WHEN %1$s IN ('J41','J42') THEN 3 WHEN %1$s='J40' THEN 4 ELSE 9 END", code)
RANK_LAB <- c("PPOK (J44)","Emfisema (J43)","Bronkitis Kronik (J41-J42)","Bronkitis NOS (J40)","Lainnya")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=4, RANK_LAB[r], "Lainnya")

## visit typology
VTYPE <- sprintf("CASE
   WHEN \"FKL10\"=2 AND %s THEN 'Rawat inap PPOK (eksaserbasi/ACSC)'
   WHEN \"FKL10\"=2 THEN 'Rawat inap dgn dx PPOK'
   WHEN %s THEN 'Uji fungsi paru (spirometri)'
   WHEN %s THEN 'Terapi/rehabilitasi pernapasan'
   ELSE 'Rawat jalan PPOK' END", COPD_DX_BOOL, SPIRO_CBG, RESP_THER_CBG)
## "strict" COPD encounter (seen FOR COPD) for LOS/CFR
COPD_STRICT <- COPD_DX_BOOL

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize COPD visit universe.
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS copdpid")
ex(sprintf("CREATE TEMP TABLE copdpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", COPD_DX_BOOL))
ex("CREATE INDEX ON copdpid(pid)"); ex("ANALYZE copdpid")
ncase <- as.numeric(q("SELECT count(*) n FROM copdpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids
lg("materialize copdrtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS copdrtl")
ex("CREATE TEMP TABLE copdrtl AS SELECT f.* FROM reguler.fkrtl f JOIN copdpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON copdrtl((\"PSTV01\"::bigint))"); ex("ANALYZE copdrtl")

## discover FKTP partitions for reguler
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP COPD case rows (FKP15 dx J40-J44) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true copd_strict, false exac,
    false spiro, false resp_ther, NULL::text cbg_sev, false j44
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^J4[0-4]'", fktp_tabs), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s copd_strict,
    (%s AND \"FKL10\"=2) exac, %s spiro, %s resp_ther, %s cbg_sev, %s j44
  FROM copdrtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  COPD_DX_FKRTL, VTYPE, COPD_STRICT,
  COPD_DX_BOOL, SPIRO_CBG, RESP_THER_CBG, CBG_SEV, J44_BOOL,
  COPD_DX_BOOL, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", nmh$n, " distinct pid:", nmh$p)
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien PPOK = >=1 klaim J44 (PPOK) atau J40-J43 (bronkitis kronik/emfisema) di FKL15A/16/17A/18/SDX. EXCLUDE J45-J46 (asma). FKTP: FKP15 J40-J44.",
  exac_def="Eksaserbasi/ACSC: J44.0/J44.1 atau rawat inap dengan diagnosis PPOK (proxy admisi yang dapat dicegah, OECD ACSC).",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15, /1e9 = miliar Rupiah. Scope biaya penyakit = klaim FKRTL ber-ICD PPOK (FKL15A/SDX).",
  proxy_def="Spirometri = INA-CBG 'UJI FUNGSI PARU' (proxy diagnostik); oksigen/nebulisasi = 'TERAPI SALURAN PERNAFASAN'/rehabilitasi (proxy, honest); merokok = faktor risiko utama namun TIDAK terekam di klaim.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) copd_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE j44 AND src='FKRTL') j44_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE exac) exac_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_copd_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "copd_strict AND src='FKRTL' AND code IS NOT NULL"))

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE exac) n_exac,
  count(*) FILTER (WHERE spiro) n_spiro,
  bool_or(j44) any_j44, bool_or(exac) any_exac, bool_or(spiro) any_spiro,
  bool_or(resp_ther) any_resp_ther, bool_or(lvl='fkrtl_inp') any_inp_flag,
  sum(cost) total_cost, sum(cost) FILTER (WHERE lvl='fkrtl_inp') inp_cost, min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(across(c(any_j44,any_exac,any_spiro,any_resp_ther,any_inp_flag), ~coalesce(.x, FALSE)),
  n_exac=coalesce(n_exac,0L), n_spiro=coalesce(n_spiro,0L))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,39,54,64,74,Inf),labels=c("<40","40-54","55-64","65-74",">=75")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## exacerbation (inpatient PPOK) prevalent & incident per year
A$exac_prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE exac GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$exac_admit_year <- q("SELECT yr, count(*) FILTER (WHERE exac) raw_adm, round(sum(w) FILTER (WHERE exac)) wt_adm,
  count(DISTINCT pid) FILTER (WHERE exac) raw_pts FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(adm_per_pt = round(raw_adm/pmax(raw_pts,1),2))
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ---- AGE / SEX structure (COPD is male/older-skewed) -----------------------
lg("age/sex structure")
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat,wt=w,name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat)),age_kat,name="raw_pts"),by="age_kat") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
A$sex_dist <- pt |> filter(sex %in% c(1,2)) |> count(sex_lab,wt=w,name="wt_pts") |>
  left_join(count(filter(pt,sex %in% c(1,2)),sex_lab,name="raw_pts"),by="sex_lab") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1,2)) |> count(age_kat,sex_lab,wt=w,name="wt_pts") |>
  group_by(age_kat) |> mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> ungroup()

## ---- INA-CBG severity proxy + spirometry/oxygen proxies --------------------
lg("severity proxy + diagnostics")
A$cbg_sev_dist <- q("WITH s AS (SELECT pid, max(w) w,
   max(CASE cbg_sev WHEN 'Berat (INA-CBG)' THEN 3 WHEN 'Sedang (INA-CBG)' THEN 2 WHEN 'Ringan (INA-CBG)' THEN 1 ELSE 0 END) sev
   FROM mh WHERE src='FKRTL' GROUP BY pid HAVING max(CASE cbg_sev WHEN 'Berat (INA-CBG)' THEN 3 WHEN 'Sedang (INA-CBG)' THEN 2 WHEN 'Ringan (INA-CBG)' THEN 1 ELSE 0 END)>0)
   SELECT CASE sev WHEN 3 THEN 'Berat (INA-CBG)' WHEN 2 THEN 'Sedang (INA-CBG)' WHEN 1 THEN 'Ringan (INA-CBG)' END severity,
     sev, count(*) raw_pts, round(sum(w)) wt_pts FROM s GROUP BY sev ORDER BY sev DESC") |>
  select(-sev) |>
  mutate(pct=round(100*raw_pts/sum(raw_pts),1))
## spirometry / lung-function coverage among COPD patients
A$spiro_year <- q("SELECT yr, count(*) FILTER (WHERE spiro) raw_spiro, round(sum(w) FILTER (WHERE spiro)) wt_spiro,
   count(DISTINCT pid) FILTER (WHERE spiro) raw_pts FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr")
## FIX 2026-11-08 (NCD-I-02 edition 2): INA-CBG procedure codes exist on hospital (FKRTL) claims only, so coverage is over
## the patients with a hospital claim (55,472), not over the whole analytic cohort (77,508, which includes FKTP-only patients).
ph <- pt[pt$any_fkrtl, ]
A$spiro_coverage <- list(n_pts=nrow(ph), n_spiro=sum(ph$any_spiro),
  pct=round(100*mean(ph$any_spiro),1))
## respiratory therapy / rehab proxy
A$resp_ther_coverage <- list(n_pts=nrow(ph), n=sum(ph$any_resp_ther), pct=round(100*mean(ph$any_resp_ther),1))

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND copd_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND copd_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- READMISSION (30/90-day) after a COPD exacerbation admission -----------
lg("readmission")
A$readmit <- q("WITH adm AS (
   SELECT pid, d adm_d, dis dis_d, w FROM mh WHERE lvl='fkrtl_inp' AND copd_strict AND d IS NOT NULL),
  nx AS (SELECT a.pid, a.adm_d, a.dis_d,
     min(b.d) FILTER (WHERE b.d > COALESCE(a.dis_d,a.adm_d)) next_d
     FROM adm a JOIN mh b ON b.pid=a.pid AND b.lvl='fkrtl_inp' AND b.copd_strict AND b.d IS NOT NULL
     GROUP BY a.pid, a.adm_d, a.dis_d)
  SELECT count(*) n_index,
    round(100.0*count(*) FILTER (WHERE next_d IS NOT NULL AND (next_d - COALESCE(dis_d,adm_d)) BETWEEN 0 AND 30)/count(*),1) pct_30d,
    round(100.0*count(*) FILTER (WHERE next_d IS NOT NULL AND (next_d - COALESCE(dis_d,adm_d)) BETWEEN 0 AND 90)/count(*),1) pct_90d
  FROM nx")
A$readmit_year <- q("WITH adm AS (
   SELECT pid, yr, d adm_d, dis dis_d FROM mh WHERE lvl='fkrtl_inp' AND copd_strict AND d IS NOT NULL),
  nx AS (SELECT a.pid, a.yr, a.adm_d, a.dis_d,
     min(b.d) FILTER (WHERE b.d > COALESCE(a.dis_d,a.adm_d)) next_d
     FROM adm a JOIN mh b ON b.pid=a.pid AND b.lvl='fkrtl_inp' AND b.copd_strict AND b.d IS NOT NULL
     GROUP BY a.pid, a.yr, a.adm_d, a.dis_d)
  SELECT yr, count(*) n_index,
    round(100.0*count(*) FILTER (WHERE next_d IS NOT NULL AND (next_d - COALESCE(dis_d,adm_d)) BETWEEN 0 AND 30)/count(*),1) pct_30d
  FROM nx GROUP BY yr ORDER BY yr")

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM copdrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM copdrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM copdrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
## in-hospital mortality (FKL14=3) by year
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
## death-year (PSTV18) - all-cause
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
## in-hospital CFR (inpatient COPD)
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND copd_strict")
## in-hospital CFR by AGE band (spec asks for CFR by age)
A$cfr_age <- q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
     WHEN age<75 THEN '65-74' ELSE '>=75' END age_band,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
   FROM (SELECT m.fkl14, (m.yr - EXTRACT(YEAR FROM m.birth))::int age FROM mh m
         WHERE m.lvl='fkrtl_inp' AND m.copd_strict AND m.birth IS NOT NULL) z
   WHERE age BETWEEN 0 AND 110 GROUP BY 1 ORDER BY 1")
## CFR by exacerbation flag (J44.0/.1 admission) vs other COPD admission
A$cfr_exac <- q("SELECT CASE WHEN exac THEN 'Eksaserbasi (J44.0/.1 / RI PPOK)' ELSE 'RI PPOK lain' END grp,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
   FROM mh WHERE lvl='fkrtl_inp' AND copd_strict GROUP BY 1 ORDER BY cfr_pct DESC")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
## FIX 2026-11-08 (NCD-I-02 edition 2): the comorbidity scan reads hospital (FKRTL) diagnosis fields (FKL15A + SDX), so the shares
## are over the patients with a hospital claim (copdrtl), not over all analytic-cohort patients (which include FKTP-only patients).
N_COPD <- sum(pt$any_fkrtl); A$n_copd_pts <- nrow(pt); A$n_fkrtl_pts <- N_COPD
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s ht, %s ihd, %s hf, %s stroke, %s dm, %s pneumonia, %s tb, %s lungca, %s anemia
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM copdrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('I1[0-5]'),cmd('I2[0-5]'),cmd('I50'),cmd('I6'),cmd('E1[0-4]'),cmd('J1[2-8]'),cmd('A1[5-9]'),cmd('C3[4]'),cmd('D6[0-4]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, ht="Hipertensi (I10-15)", ihd="Penyakit Jantung Iskemik (I20-25)",
    hf="Gagal Jantung (I50)", stroke="Stroke (I60-69)", dm="Diabetes (E10-14)",
    pneumonia="Pneumonia (J12-18)", tb="Tuberkulosis (A15-19)", lungca="Kanker Paru (C34)",
    anemia="Anemia (D60-64)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_COPD,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## FIX 2026-11-08 (NCD-I-02 edition 2): COALESCE(...,false) so a NULL diagnosis term is "no diagnosis"; before, one NULL term made
## the sum NULL and the patient fell into the 3+ branch of the CASE below.
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   max(COALESCE((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]'),false)::int)+
   max(COALESCE((f.\"FKL15A\" ~ '^I2[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I2[0-5]'),false)::int)+
   max(COALESCE((f.\"FKL15A\" ~ '^I50' OR f.\"SDX\" ~ '(^|[^A-Z])I50'),false)::int)+
   max(COALESCE((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]'),false)::int)+
   max(COALESCE((f.\"FKL15A\" ~ '^J1[2-8]' OR f.\"SDX\" ~ '(^|[^A-Z])J1[2-8]'),false)::int) ncc
  FROM copdrtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))
## top secondary dx among COPD claims (ICD code + name) - uses icd10 table for names
A$top_sdx <- q("SELECT code, name, n_claims FROM (
   SELECT upper(substring(\"SDX\" from '[A-Z][0-9]+')) raw_code, count(*) n_claims
   FROM copdrtl WHERE year BETWEEN 2015 AND 2024 AND \"SDX\" IS NOT NULL AND trim(\"SDX\")<>''
     AND upper(substring(\"SDX\" from '[A-Z][0-9]+')) !~ '^J4[0-4]'
   GROUP BY 1) z
   LEFT JOIN LATERAL (SELECT i.icd10_code code, i.icd10_description name FROM icd10 i
       WHERE upper(replace(i.icd10_code,'.','')) = z.raw_code LIMIT 1) ic ON true
   WHERE z.raw_code IS NOT NULL
   ORDER BY n_claims DESC LIMIT 15")
## fallback if icd10 join sparse: keep raw codes
if(all(is.na(A$top_sdx$code))) {
  A$top_sdx <- q("SELECT upper(substring(\"SDX\" from '[A-Z][0-9]+')) code, count(*) n_claims
   FROM copdrtl WHERE year BETWEEN 2015 AND 2024 AND \"SDX\" IS NOT NULL AND trim(\"SDX\")<>''
     AND upper(substring(\"SDX\" from '[A-Z][0-9]+')) !~ '^J4[0-4]'
   GROUP BY 1 ORDER BY n_claims DESC LIMIT 15") |> mutate(name=NA_character_)
}

## ---- PILLAR H: economics (FKL48 verified-paid) -----------------------------
lg("H economics (FKL48)")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN exac THEN 'Rawat inap eksaserbasi (ACSC)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap PPOK lain' ELSE 'Rawat jalan PPOK' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' AND cost IS NOT NULL GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## per inpatient episode cost
A$cost_inp_year <- q("SELECT yr, count(*) n_inp, round(avg(cost)) mean_cost,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
   FROM mh WHERE src='FKRTL' AND lvl='fkrtl_inp' AND copd_strict AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$inp_cost_total_bil <- round(sum(pt$inp_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics + General Pop ============================
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64' WHEN age<75 THEN '65-74' ELSE '>=75' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, copd_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(copd_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
copd_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="copd_wt")
A$ses_gradient <- copd_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(copd_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(copd_wt=sum(copd_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(copd_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ===========================================================================
## LATEST-YEAR (2024) snapshot ===============================================
## ===========================================================================
lg("2024 snapshot")
A$y2024 <- list(
  prev = A$prev_year_total |> filter(yr==2024),
  exac_adm = A$exac_admit_year |> filter(yr==2024),
  cost = A$cost_year |> filter(yr==2024),
  spiro = A$spiro_year |> filter(yr==2024),
  cfr = q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
    round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE yr=2024 AND lvl='fkrtl_inp' AND copd_strict"),
  readmit = A$readmit_year |> filter(yr==2024),
  util = A$util_year |> filter(yr==2024))
## 2024 served rate per 100k (national)
A$served_rate_year <- A$prev_year_total |>
  left_join(tibble::tibble(yr=2015:2024,
    jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6), by="yr") |>
  mutate(rate_per100k=round(wt_pts/jkn*1e5,1))

## ---- save A$pt LAST --------------------------------------------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"copd_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("prevalent 2024:\n"); print(A$prev_year_total[A$prev_year_total$yr==2024,])
cat("exac admissions/yr:\n"); print(A$exac_admit_year)
cat("CFR inpatient overall:\n"); print(A$cfr_inp)
cat("CFR by age:\n"); print(A$cfr_age)
cat("readmit 30/90d:\n"); print(A$readmit)
cat("spiro coverage:\n"); print(A$spiro_coverage)
cat("cost total (miliar):", A$cost_total_bil, " inpatient (miliar):", A$inp_cost_total_bil, "\n")
print(A$comorbid)
cat("DONE\n")
