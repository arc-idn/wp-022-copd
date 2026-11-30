# Step 11. Register of every number quoted in the text of the paper: each number is computed here from the aggregate tables (list A), the patient table
# pt, the smoking lists RK and the corrections of R/02_comorbid.R, and registered once with num(key, value, text). The text reads the numbers as
# N$key$text, so no number in the text is typed by hand. External figures (global burden of disease and others) are registered with their source.
# The last block checks the statements of the text that rest on a comparison, and the render stops if one does not hold. Reads R/04_prepare.R and
# R/08_text_helpers.R; writes nothing here (R/08_text_helpers.R writes outputs/_numbers.csv at the end of the render).

mil <- function(x, d = 2) paste0(f(x / 1e6, d), " million")
p1 <- function(x) pct(x, 1)
cnt <- function(x) f(x, 0)
cf <- A$cohort_flow                                       # the cohort flow, read by the table of the cohort flow in the chapter on the data

local({
# ---- external figures, with their sources ------------------------------------------------------------------------------------------
num("gbd_cases", 212.3e6, "212.3 million")                # Safiri et al. 2022, abstract: 212.3 million prevalent cases of COPD in 2019
num("gbd_deaths", 3.3e6, "3.3 million")                   # Safiri et al. 2022, abstract: 3.3 million deaths from COPD in 2019
num("gbd_smoking", 46.0, "46.0%")                         # Safiri et al. 2022, abstract: smoking 46.0% of the DALYs of COPD
num("safiri_pm", 20.7, "20.7%")                           # Safiri et al. 2022, abstract: ambient particulate matter 20.7%
num("safiri_occ", 15.6, "15.6%")                          # Safiri et al. 2022, abstract: occupational exposure 15.6%
num("adeloye_prev", 10.3, "10.3%")                        # Adeloye et al. 2022, abstract: prevalence of COPD, ages 30 to 79 years, 2019 (GOLD definition)
num("adeloye_lmic", 80.5, "80.5%")                        # Adeloye et al. 2022, abstract: share of the cases in low-income and middle-income countries
num("salvi_never", NA_real_, "25% to 45%")                # Salvi and Barnes 2009, abstract: 25% to 45% of the patients have never smoked
num("diab_under", 70, "70%")                              # Diab et al. 2018, abstract: about 70% of COPD underdiagnosed
num("diab_over", NA_real_, "30% to 60%")                  # Diab et al. 2018, abstract: 30% to 60% of the patients with a diagnosis are overdiagnosed
num("divo_n", 1664, "1,664"); num("divo_all", 79, "79"); num("divo_pred", 12, "12")   # Divo et al. 2012, abstract
num("shah_readm", 20.2, "20.2%")                          # Shah et al. 2015, abstract: 30-day readmission after an index admission for COPD, Medicare

# ---- the cohort and the data ------------------------------------------------------------------------------------------------------
num("n_cohort", nrow(pt), cnt(nrow(pt))); num("wt_cohort", sum(pt$w), mil(sum(pt$w), 1))
num("n_members_sample", cf$member_cohort, cnt(cf$member_cohort)); num("wt_members", A$table1_n$wt[4], mil(A$table1_n$wt[4], 1))
num("n_fktp_pts", cf$fktp_copd_pts, cnt(cf$fktp_copd_pts)); num("n_fkrtl_pts", A$n_fkrtl_pts, cnt(A$n_fkrtl_pts)); num("n_inp_pts", cf$exac_pts, cnt(cf$exac_pts))
num("n_fktp_only", A$n_fktp_only_pts, cnt(A$n_fktp_only_pts))
sp <- A$strata_patient; spp <- function(g) sp$pct_w[as.character(sp$grp) == g]
num("j40_share", spp("Bronchitis NOS (J40)"), p1(spp("Bronchitis NOS (J40)"))); num("j44_share", spp("COPD (J44)"), p1(spp("COPD (J44)")))
mm <- function(y) denom$jkn[denom$yr == y]
for (y in c(15, 20, 24)) num(paste0("mem", y), mm(2000 + y), mil(mm(2000 + y), 1))
num("memfold", mm(2024) / mm(2015), f(mm(2024) / mm(2015), 1))
num("ref17", A$referral_rate_year$pct_via_fktp[A$referral_rate_year$yr == 2017], p1(A$referral_rate_year$pct_via_fktp[A$referral_rate_year$yr == 2017]))
sv <- A$cbg_sev_dist; num("n_sev", sum(sv$raw_pts), cnt(sum(sv$raw_pts)))

# ---- RQ1: patients served ---------------------------------------------------------------------------------------------------------
pyt <- A$prev_year_total; yv <- function(y, col = "wt_pts") pyt[[col]][pyt$yr == y]
for (y in c(15, 19, 20, 21, 22, 23, 24)) num(paste0("y", y), yv(2000 + y), cnt(yv(2000 + y)))
num("fold", yv(2024) / yv(2015), f(yv(2024) / yv(2015), 1)); num("drop20", 100 * (1 - yv(2020) / yv(2019)), p1(100 * (1 - yv(2020) / yv(2019))))
num("raw15", yv(2015, "raw_pts"), cnt(yv(2015, "raw_pts"))); num("raw24", yv(2024, "raw_pts"), cnt(yv(2024, "raw_pts")))
sy <- A$served_rate_year; rt_ <- function(y) sy$rate_per100k[sy$yr == y]
for (y in c(15, 19, 21, 24)) num(paste0("rate", y), rt_(2000 + y), f(rt_(2000 + y), 0))
num("ratefold", rt_(2024) / rt_(2015), f(rt_(2024) / rt_(2015), 1))
inc <- A$incidence; nw <- function(y) inc$wt_new[inc$yr == y]
for (y in c(19, 21, 24)) num(paste0("new", y), nw(2000 + y), cnt(nw(2000 + y)))
pg <- A$prev_year; pgv <- function(g, y) pg$wt_pts[as.character(pg$grp) == g & pg$yr == y]
num("j44_15", pgv("COPD (J44)", 2015), cnt(pgv("COPD (J44)", 2015))); num("j44_24", pgv("COPD (J44)", 2024), cnt(pgv("COPD (J44)", 2024)))
num("j44s_15", 100 * pgv("COPD (J44)", 2015) / yv(2015), p1(100 * pgv("COPD (J44)", 2015) / yv(2015)))
num("j44s_24", 100 * pgv("COPD (J44)", 2024) / yv(2024), p1(100 * pgv("COPD (J44)", 2024) / yv(2024)))
num("j40s_24", 100 * pgv("Bronchitis NOS (J40)", 2024) / yv(2024), p1(100 * pgv("Bronchitis NOS (J40)", 2024) / yv(2024)))
t1 <- A$table1; t1v <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
num("male", A$sex_dist$pct[A$sex_dist$sex_lab == "Male"], p1(A$sex_dist$pct[A$sex_dist$sex_lab == "Male"]))
num("mem_male", t1v("Sex", "Male", "GeneralPop"), p1(t1v("Sex", "Male", "GeneralPop")))
a55 <- c("55-64", "65-74", ">=75")
num("age55", sum(sapply(a55, function(l) t1v("Age group", l, "Overall"))), p1(sum(sapply(a55, function(l) t1v("Age group", l, "Overall")))))
num("mem55", sum(sapply(a55, function(l) t1v("Age group", l, "GeneralPop"))), p1(sum(sapply(a55, function(l) t1v("Age group", l, "GeneralPop")))))
num("age_u40", t1v("Age group", "<40", "Overall"), p1(t1v("Age group", "<40", "Overall"))); num("mem_u40", t1v("Age group", "<40", "GeneralPop"), p1(t1v("Age group", "<40", "GeneralPop")))
a65 <- c("65-74", ">=75")
num("hosp65", sum(sapply(a65, function(l) t1v("Age group", l, "FKRTL"))), p1(sum(sapply(a65, function(l) t1v("Age group", l, "FKRTL")))))
num("fktp65", sum(sapply(a65, function(l) t1v("Age group", l, "FKTP"))), p1(sum(sapply(a65, function(l) t1v("Age group", l, "FKTP")))))
u40 <- pt$age_kat == "<40" & !is.na(pt$age_kat)
num("u40_j40", 100 * sum(pt$w[u40 & as.character(pt$grp) == "Bronkitis NOS (J40)"]) / sum(pt$w[u40]), p1(100 * sum(pt$w[u40 & as.character(pt$grp) == "Bronkitis NOS (J40)"]) / sum(pt$w[u40])))
isl <- function(i, col) t1v("Island", i, col)
num("java_pts", isl("Java", "Overall"), p1(isl("Java", "Overall"))); num("java_mem", isl("Java", "GeneralPop"), p1(isl("Java", "GeneralPop")))
num("sum_pts", isl("Sumatra", "Overall"), p1(isl("Sumatra", "Overall"))); num("sum_mem", isl("Sumatra", "GeneralPop"), p1(isl("Sumatra", "GeneralPop")))
num("mal_pts", isl("Maluku-Papua", "Overall"), p1(isl("Maluku-Papua", "Overall"))); num("mal_mem", isl("Maluku-Papua", "GeneralPop"), p1(isl("Maluku-Papua", "GeneralPop")))
num("sul_pts", isl("Sulawesi", "Overall"), p1(isl("Sulawesi", "Overall"))); num("kal_pts", isl("Kalimantan", "Overall"), p1(isl("Kalimantan", "Overall")))
num("bali_pts", isl("Bali-Nusra", "Overall"), p1(isl("Bali-Nusra", "Overall")))
gpv <- A$geo_prov; num("top3_prov", sum(head(gpv$pct, 3)), p1(sum(head(gpv$pct, 3))))
stopifnot(identical(head(gpv$prov_name, 3), c("Jawa Barat", "Jawa Tengah", "Jawa Timur")))   # the text names West, Central and East Java

# ---- RQ2: levels of care, visits, lung function tests and severity --------------------------------------------------------------
cv <- A$coverage; cvp <- function(g) cv$pct[as.character(cv$grpc) == g]
num("cov_fkrtl_only", cvp("Hospital (FKRTL) only"), p1(cvp("Hospital (FKRTL) only"))); num("cov_fktp_only", cvp("Primary care (FKTP) only"), p1(cvp("Primary care (FKTP) only")))
num("cov_both", cvp("Both levels (FKTP + FKRTL)"), p1(cvp("Both levels (FKTP + FKRTL)")))
u <- A$util_year; uv <- function(l, y) u$wt_visits[u$lvl == l & u$yr == y]; t24 <- sum(u$wt_visits[u$yr == 2024]); t15 <- sum(u$wt_visits[u$yr == 2015])
num("visit_fktp24", 100 * uv("fktp", 2024) / t24, p1(100 * uv("fktp", 2024) / t24)); num("visit_out24", 100 * uv("fkrtl_out", 2024) / t24, p1(100 * uv("fkrtl_out", 2024) / t24))
num("visit_inp24", 100 * uv("fkrtl_inp", 2024) / t24, p1(100 * uv("fkrtl_inp", 2024) / t24))
num("visit_fold_fktp", uv("fktp", 2024) / uv("fktp", 2015), f(uv("fktp", 2024) / uv("fktp", 2015), 1))
num("visit_fold_out", uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), f(uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), 1))
num("visit_fold_inp", uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), f(uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), 1))
num("vpp15", t15 / yv(2015), f(t15 / yv(2015), 1)); num("vpp24", t24 / yv(2024), f(t24 / yv(2024), 1))
num("spiro_pct", A$spiro_coverage$pct, p1(A$spiro_coverage$pct))
spy <- A$spiro_year; num("spiro17", spy$raw_spiro[spy$yr == 2017], cnt(spy$raw_spiro[spy$yr == 2017])); num("spiro24", spy$raw_spiro[spy$yr == 2024], cnt(spy$raw_spiro[spy$yr == 2024]))
num("spiro_pts24", spy$raw_pts[spy$yr == 2024], cnt(spy$raw_pts[spy$yr == 2024]))
stopifnot(all(spy$raw_spiro[spy$yr %in% 2015:2016] == 0))   # the text says that the sample holds no test claim in 2015 and 2016
num("sev_cover", 100 * sum(sv$raw_pts) / A$n_fkrtl_pts, p1(100 * sum(sv$raw_pts) / A$n_fkrtl_pts))
svp <- function(k) sv$pct[as.character(sv$severity) == k]
num("sev_mild", svp("Mild (INA-CBG)"), p1(svp("Mild (INA-CBG)"))); num("sev_mod", svp("Moderate (INA-CBG)"), p1(svp("Moderate (INA-CBG)"))); num("sev_sev", svp("Severe (INA-CBG)"), p1(svp("Severe (INA-CBG)")))

# ---- RQ3: admissions, length of stay, readmission and deaths -----------------------------------------------------------------------
ea <- A$exac_admit_year; ev <- function(y) ea$wt_adm[ea$yr == y]
for (y in c(15, 19, 21, 24)) num(paste0("adm", y), ev(2000 + y), cnt(ev(2000 + y)))
num("n_adm", A$cfr_exac$n_inp, cnt(A$cfr_exac$n_inp))
num("adm_pts", 100 * cf$exac_pts / nrow(pt), p1(100 * cf$exac_pts / nrow(pt))); num("adm_hosp", 100 * cf$exac_pts / A$n_fkrtl_pts, p1(100 * cf$exac_pts / A$n_fkrtl_pts))
ss <- A$setting_split; num("inp_visit_share", 100 * ss$wt[grepl("Inpatient", ss$setting)] / sum(ss$wt), p1(100 * ss$wt[grepl("Inpatient", ss$setting)] / sum(ss$wt)))
lo <- A$los; lg <- function(g) lo$mean_los[as.character(lo$grp) == g]
num("los_j43", lg("Emphysema (J43)"), f(lg("Emphysema (J43)"), 1)); num("los_j44", lg("COPD (J44)"), f(lg("COPD (J44)"), 1)); num("los_j40", lg("Bronchitis NOS (J40)"), f(lg("Bronchitis NOS (J40)"), 1))
num("los_med", NA_real_, paste(range(lo$median_los), collapse = " to "))
lc <- A$los_class; lcg <- function(k) lc$mean_los[as.character(lc$kelas_rs) == k]
num("los_A", lcg("Class A hospital"), f(lcg("Class A hospital"), 1)); num("los_D", lcg("Class D hospital"), f(lcg("Class D hospital"), 1))
ow <- A$ownership; owt <- sum(ow$wt)
num("own_priv", 100 * ow$wt[ow$owner == "Private"] / owt, p1(100 * ow$wt[ow$owner == "Private"] / owt)); num("own_pub", 100 * ow$wt[ow$owner == "Public"] / owt, p1(100 * ow$wt[ow$owner == "Public"] / owt))
ig <- A$emergency_year; num("igd15", ig$pct_igd[ig$yr == 2015], p1(ig$pct_igd[ig$yr == 2015])); num("igd24", ig$pct_igd[ig$yr == 2024], p1(ig$pct_igd[ig$yr == 2024]))
num("readm30", A$readmit$pct_30d, p1(A$readmit$pct_30d)); num("readm90", A$readmit$pct_90d, p1(A$readmit$pct_90d))
ry <- A$readmit_year; num("readm18", ry$pct_30d[ry$yr == 2018], p1(ry$pct_30d[ry$yr == 2018])); num("readm24", ry$pct_30d[ry$yr == 2024], p1(ry$pct_30d[ry$yr == 2024]))
num("cfr_all", A$cfr_inp$cfr_pct, p1(A$cfr_inp$cfr_pct))
ca <- A$cfr_age; cg <- function(k) ca$cfr_pct[ca$age_band == k]
num("cfr_u40", cg("<40"), p1(cg("<40"))); num("cfr4054", cg("40-54"), p1(cg("40-54"))); num("cfr5564", cg("55-64"), p1(cg("55-64"))); num("cfr6574", cg("65-74"), p1(cg("65-74"))); num("cfr75", cg(">=75"), p1(cg(">=75")))
mi <- A$mort_inhosp; cfy <- function(y) 100 * mi$wt_deaths[mi$yr == y] / u$wt_visits[u$lvl == "fkrtl_inp" & u$yr == y]
num("cfr_y15", cfy(2015), p1(cfy(2015))); num("cfr_y24", cfy(2024), p1(cfy(2024)))
num("cfr_s24", A$y2024$cfr$cfr_pct, p1(A$y2024$cfr$cfr_pct))

# ---- RQ4: conditions --------------------------------------------------------------------------------------------------------------
cm <- A$comorbid; cmp <- function(k) cm$pct[as.character(cm$komorbid) == k]
num("ht", cmp("Hypertension (I10-15)"), p1(cmp("Hypertension (I10-15)"))); num("pneu", cmp("Pneumonia (J12-18)"), p1(cmp("Pneumonia (J12-18)")))
num("tb", cmp("Tuberculosis (A15-19)"), p1(cmp("Tuberculosis (A15-19)"))); num("hf", cmp("Heart failure (I50)"), p1(cmp("Heart failure (I50)")))
num("ihd", cmp("Ischaemic heart disease (I20-25)"), p1(cmp("Ischaemic heart disease (I20-25)"))); num("dm", cmp("Diabetes (E10-14)"), p1(cmp("Diabetes (E10-14)")))
cc <- A$comorbid_count; ccp <- function(k) cc$pct[cc$n_komorbid == k]
for (k in c("0", "1", "2")) num(paste0("mc", k), ccp(k), p1(ccp(k))); num("mc3", ccp("3+"), p1(ccp("3+")))
sd <- A$top_sdx; sdn <- function(cd) sd$n_claims[sd$code == cd]
num("sdx1", sdn("N185"), cnt(sdn("N185"))); num("sdx2", sdn("I10"), cnt(sdn("I10"))); num("sdx3", sdn("E119"), cnt(sdn("E119"))); num("sdx_asthma", sdn("J459"), cnt(sdn("J459")))
stopifnot(identical(head(sd$code, 3), c("N185", "I10", "E119")), which(sd$code == "J459") == 5)   # the text names the first three codes and the fifth, asthma

# ---- RQ5: referral ----------------------------------------------------------------------------------------------------------------
rr <- A$referral_rate_year; rrv <- function(y) rr$pct_via_fktp[rr$yr == y]
for (y in c(18, 20, 24)) num(paste0("ref", y), rrv(2000 + y), p1(rrv(2000 + y)))
rt <- A$referrer_type; rtp <- function(k) rt$pct[as.character(rt$perujuk) == k]
num("ref_hosp", rtp("Hospital"), p1(rtp("Hospital"))); num("ref_pusk", rtp("Community Health Centre (Puskesmas)"), p1(rtp("Community Health Centre (Puskesmas)")))
num("ref_clin", rtp("Primary Clinic"), p1(rtp("Primary Clinic"))); num("ref_gp", rtp("General Practitioner"), p1(rtp("General Practitioner")))
rg <- A$referral_geo
num("ref_same", 100 * rg$same_kab / rg$tot, p1(100 * rg$same_kab / rg$tot)); num("ref_cross", 100 * rg$cross_kab / rg$tot, p1(100 * rg$cross_kab / rg$tot)); num("ref_prov", 100 * rg$cross_prov / rg$tot, p1(100 * rg$cross_prov / rg$tot))
num("mf_prov", A$mf_geo$same_prov, p1(A$mf_geo$same_prov)); num("mf_kab", A$mf_geo$same_kab, p1(A$mf_geo$same_kab))

# ---- RQ6: spending ----------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cst <- function(y) cy$total_bil_idr[cy$yr == y]; ncl <- function(y) cy$n_claims[cy$yr == y]
for (y in c(19, 20, 21, 22, 23, 24)) num(paste0("cost", y), cst(2000 + y), f(cst(2000 + y), 1))
num("cost_all", A$cost_total_bil, f(A$cost_total_bil, 1))
num("cost_g23", 100 * (cst(2023) / cst(2022) - 1), p1(100 * (cst(2023) / cst(2022) - 1))); num("cost_g24", 100 * (cst(2024) / cst(2023) - 1), p1(100 * (cst(2024) / cst(2023) - 1)))
num("cost_g24_19", 100 * (cst(2024) / cst(2019) - 1), p1(100 * (cst(2024) / cst(2019) - 1)))
num("ncl21", ncl(2021), cnt(ncl(2021))); num("ncl24", ncl(2024), cnt(ncl(2024))); num("ptfold", yv(2024) / yv(2021), f(yv(2024) / yv(2021), 1))
cs <- A$cost_setting; cso <- function(k, col) cs[[col]][as.character(cs$kategori) == k]; cst_all <- sum(cs$total_bil_idr)
num("adm_amt_share", 100 * cso("COPD admission (the exacerbation proxy)", "total_bil_idr") / cst_all, p1(100 * cso("COPD admission (the exacerbation proxy)", "total_bil_idr") / cst_all))
num("out_amt_share", 100 * cso("COPD outpatient", "total_bil_idr") / cst_all, p1(100 * cso("COPD outpatient", "total_bil_idr") / cst_all))
num("mean_adm", cso("COPD admission (the exacerbation proxy)", "mean_cost"), cnt(cso("COPD admission (the exacerbation proxy)", "mean_cost")))
num("mean_out", cso("COPD outpatient", "mean_cost"), cnt(cso("COPD outpatient", "mean_cost")))
cb <- A$cbg_top; num("cbg1", cb$total_bil_idr[1], f(cb$total_bil_idr[1], 2)); num("cbg1_n", cb$n_claims[1], cnt(cb$n_claims[1]))
stopifnot(cb$cbg[1] == "PENYAKIT KRONIS KECIL LAIN-LAIN")   # the text names the package of other minor chronic diseases
vi <- grep("VENTILASI MEKANIKAL LONG TERM TANPA TRAKEOSTOMI BERAT", cb$cbg); num("vent", cb$mean_cost[vi], cnt(cb$mean_cost[vi]))
pa <- A$pareto; pap <- function(k) pa$spend_share[pa$top_pct == k]
num("par1", pap(1), p1(pap(1))); num("par5", pap(5), p1(pap(5))); num("par10", pap(10), p1(pap(10))); num("par20", pap(20), p1(pap(20)))

# ---- RQ7: equity ------------------------------------------------------------------------------------------------------------------
sg <- A$ses_gradient; sgr <- function(k) sg$rate_per1000[as.character(sg$segmen) == k]
num("seg_nonw", sgr("Non-worker"), f(sgr("Non-worker"), 1)); num("seg_ppbu", sgr("PBPU (self-paying)"), f(sgr("PBPU (self-paying)"), 1)); num("seg_ppu", sgr("PPU"), f(sgr("PPU"), 1))
num("seg_apbn", sgr("PBI APBN"), f(sgr("PBI APBN"), 1)); num("seg_apbd", sgr("PBI APBD"), f(sgr("PBI APBD"), 1)); num("seg_ratio", sgr("Non-worker") / sgr("PBI APBD"), f(sgr("Non-worker") / sgr("PBI APBD"), 1))
ri <- A$repr_index; rim <- function(k) ri$repr[ri$char == "Membership segment" & ri$level == k]
num("ri_apbn", rim("PBI APBN"), f(rim("PBI APBN"), 2)); num("ri_apbd", rim("PBI APBD"), f(rim("PBI APBD"), 2)); num("ri_nonw", rim("Non-worker"), f(rim("Non-worker"), 2))
si <- A$served_rate_island; sii <- function(k) si$rate_per100k[as.character(si$island) == k]
num("isl_sum", sii("Sumatra"), cnt(sii("Sumatra"))); num("isl_mal", sii("Maluku-Papua"), cnt(sii("Maluku-Papua"))); num("isl_java", sii("Java"), cnt(sii("Java")))
num("isl_sul", sii("Sulawesi"), cnt(sii("Sulawesi"))); num("isl_bali", sii("Bali-Nusra"), cnt(sii("Bali-Nusra"))); num("isl_kal", sii("Kalimantan"), cnt(sii("Kalimantan")))
spv <- A$served_rate_prov[A$served_rate_prov$prov_name != "Unknown", ]
num("prov_min", min(spv$rate_per100k), cnt(min(spv$rate_per100k))); num("prov_max", max(spv$rate_per100k), cnt(max(spv$rate_per100k)))
num("prov_fold", max(spv$rate_per100k) / min(spv$rate_per100k), f(max(spv$rate_per100k) / min(spv$rate_per100k), 1))
stopifnot(spv$prov_name[which.min(spv$rate_per100k)] == "Papua", spv$prov_name[which.max(spv$rate_per100k)] == "Aceh")   # the text names Papua and Aceh
num("cum_rate", 100000 * sum(pt$w) / A$table1_n$wt[4], cnt(100000 * sum(pt$w) / A$table1_n$wt[4]))

# ---- RQ8: smoking -----------------------------------------------------------------------------------------------------------------
r18 <- RK$r2018; r23 <- RK$r2023
num("smk23", r23$prev_all, p1(r23$prev_all)); num("smk18", r18$prev_all, p1(r18$prev_all)); num("smk23_n", r23$n_smokers / 1e6, f(r23$n_smokers / 1e6, 1))
sx <- function(r, k) r$sex$prev[r$sex$sex == k]
num("smk23_m", sx(r23, "Male"), p1(sx(r23, "Male"))); num("smk23_f", sx(r23, "Female"), p1(sx(r23, "Female")))
num("smk18_m", sx(r18, "Male"), p1(sx(r18, "Male"))); num("smk18_f", sx(r18, "Female"), p1(sx(r18, "Female")))
ur <- function(r, k) r$urb$prev[r$urb$urb == k]
num("smk23_rural", ur(r23, "Rural"), p1(ur(r23, "Rural"))); num("smk23_urban", ur(r23, "Urban"), p1(ur(r23, "Urban")))
top <- head(r23$prov, 3); num("smk_p1", top$prev[1], p1(top$prev[1])); num("smk_p2", top$prev[2], p1(top$prev[2])); num("smk_p3", top$prev[3], p1(top$prev[3]))
stopifnot(identical(top$prov, c("Jawa Barat", "Nusa Tenggara Barat", "Papua Selatan")))   # the text names West Java, West Nusa Tenggara and South Papua
alias <- c("DI Yogyakarta" = "Daerah Istimewa Yogyakarta", "Kep. Bangka Belitung" = "Kepulauan Bangka Belitung", "Riau Islands" = "Kepulauan Riau")
sr <- A$served_rate_prov |> dplyr::filter(!prov_name %in% c("Unknown", "Papua", "Papua Barat")) |> dplyr::mutate(prov_key = rc(prov_name, alias))
gs <- sr |> dplyr::inner_join(r23$prov |> dplyr::select(prov, smoking_2023 = prev), by = c("prov_key" = "prov")) |>
  dplyr::inner_join(r18$prov |> dplyr::select(prov, smoking_2018 = prev), by = c("prov_key" = "prov"))
ct23 <- cor.test(gs$rate_per100k, gs$smoking_2023, method = "spearman", exact = FALSE); ct18 <- cor.test(gs$rate_per100k, gs$smoking_2018, method = "spearman", exact = FALSE)
num("n_provs", nrow(gs), cnt(nrow(gs))); num("rho23", unname(ct23$estimate), f(unname(ct23$estimate), 2)); num("rho18", unname(ct18$estimate), f(unname(ct18$estimate), 2))
num("p23", ct23$p.value, f(ct23$p.value, 2))
num("smk_min", min(gs$smoking_2023), paste0(f(min(gs$smoking_2023), 0), "%")); num("smk_max", max(gs$smoking_2023), paste0(f(max(gs$smoking_2023), 0), "%"))

# ---- checks of the statements in the text that rest on a comparison; the render stops if one does not hold ---------------------------------
stopifnot(
  yv(2020) < yv(2019), yv(2021) < yv(2020), yv(2024) > yv(2019),                       # a fall in 2020 and 2021, the highest number in 2024
  rt_(2024) > rt_(2019), rt_(2021) < rt_(2019),                                         # the rate passed the level of 2019 in 2024
  cst(2020) < cst(2019), cst(2021) < cst(2020), cst(2022) > cst(2021), cst(2024) > cst(2023),   # spending fell to 2021 and rose from 2022
  ev(2021) == min(ea$wt_adm), ev(2019) > ev(2015),
  A$sex_dist$pct[A$sex_dist$sex_lab == "Male"] > t1v("Sex", "Male", "GeneralPop"),
  sum(sapply(a55, function(l) t1v("Age group", l, "Overall"))) > sum(sapply(a55, function(l) t1v("Age group", l, "GeneralPop"))),
  lg("Emphysema (J43)") > lg("COPD (J44)"), lg("COPD (J44)") > lg("Bronchitis NOS (J40)"),   # the order of the mean stays in the text
  lcg("Class A hospital") == max(lc$mean_los), lcg("Class D hospital") == min(lc$mean_los[lc$n_inp >= 30 & !grepl("Specialty", lc$kelas_rs)]),
  all(diff(ca$cfr_pct[match(c("<40", "40-54", "55-64", "65-74", ">=75"), ca$age_band)]) > 0),   # the share of deaths rises with age
  sgr("Non-worker") == max(sg$rate_per1000), sgr("PBI APBD") == min(sg$rate_per1000), sii("Sumatra") == max(si$rate_per100k), sii("Maluku-Papua") == min(si$rate_per100k[si$island != "Unknown"]),
  sx(r23, "Male") > 10 * sx(r23, "Female"), abs(unname(ct23$estimate)) < 0.2,
  uv("fkrtl_out", 2024) == max(sapply(c("fktp", "fkrtl_out", "fkrtl_inp"), function(l) uv(l, 2024))),
  pgv("COPD (J44)", 2024) > pgv("Bronchitis NOS (J40)", 2024), A$cost_setting$total_bil_idr[1] > A$cost_setting$total_bil_idr[2]
)
})
