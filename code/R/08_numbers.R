# Step 8. The derived objects of the paper and the register of every number quoted in the text. Each number is computed once here from
# list A (or is an external figure, with its source on the same line) and registered with num(); the text reads it as N$key$text, so no
# number is typed by hand. Reads list A (R/05_objects.R) and the helpers of R/07_text_helpers.R; writes nothing (outputs/_numbers.csv is
# written at the end of the render).

n0 <- function(key, v) num(key, v, f(v, 0))                 # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))        # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))          # a number with decimals

## ---- Co-occurrence of mental-disorder groups (used by the text, the heat map and the table of pairs) ---------------------------------
SHORT_GRP <- c("Schizophrenia and psychosis (F20-29)" = "Schizophrenia (F20-29)", "Bipolar disorder (F31)" = "Bipolar (F31)", "Substance use (F10-19)" = "Substance (F10-19)",
               "Mood and depression (F30, F32-39)" = "Depression (F30+)", "Anxiety and stress (F40-48)" = "Anxiety (F40-48)", "Organic and dementia (F00-09)" = "Organic (F00-09)",
               "Behavioural and personality (F50-69)" = "Behaviour (F50-69)", "Developmental and child (F70-98)" = "Child (F70-98)", "Other" = "Other F codes")
mix_data <- function() {
  mm <- A$mental_mix |> dplyr::filter(!is.na(g1lab), !is.na(g2lab))
  base <- mm |> dplyr::filter(g1lab == g2lab) |> dplyr::transmute(g1lab, base = wt)
  mm |> dplyr::left_join(base, by = "g1lab") |> dplyr::mutate(pct = round(100 * wt / base, 1),
    row_group = factor(SHORT_GRP[as.character(g1lab)], levels = rev(SHORT_GRP)), col_group = factor(SHORT_GRP[as.character(g2lab)], levels = SHORT_GRP),
    diag = g1lab == g2lab, lab = ifelse(g1lab == g2lab, "-", paste0(pct, "%")))
}

## ---- External figures (source on the line) --------------------------------------------------------------------------------
# JKN members at year end, millions (BPJS Kesehatan / DJSN as used by edition 1; no source file in the folder) and population (millions)
DENOM <- tibble::tibble(yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6,
  pop = c(255.6, 258.7, 261.9, 265.0, 268.1, 270.2, 272.7, 275.8, 278.7, 281.6) * 1e6)
POP_ADULT <- 190e6                          # people aged 15 years and older, about 2024 (edition 1)
RS_DEP <- 6.1; RS_PSY_HH <- 6.7; RS_PSY_PERSON <- 0.0018   # Riskesdas 2018: depression % (>=15 y); psychosis per 1,000 households; person rate used by edition 1
num("gbd_pct", 4.9, "4.9%")                 # Global Burden of Disease 2019, share of DALYs (Lancet Psychiatry 2022)
num("rs_dep", RS_DEP, pct(RS_DEP, 1))       # Riskesdas 2018 report, Table 8.2.1
num("rs_psy", RS_PSY_HH, f(RS_PSY_HH, 1))   # Riskesdas 2018 report, Table 8.1.1 (per 1,000 households)
num("jkn24", DENOM$jkn[10], paste0(f(DENOM$jkn[10] / 1e6, 0), " million"))
num("n_claims2025", 494, "494")             # hospital claims of 2025 left out by decision D4 of R/01_clean.R
num("n_obj", 70, "70")                      # objects of the bundle of 3 June 2026 compared (all but meta)
# parity run on the billed amount FKL47 (R/03_check_bundle.R, 19 November 2026) and on the verified amount FKL48 (this paper)
num("par47_same", 62, "62"); num("par47_sorted", 7, "7"); num("par47_diff", 1, "1")
num("par_same", 56, "56"); num("par_sorted", 6, "6"); num("par_diff", 8, "8")
cost47_total <- 11814.6                     # edition 1: weighted total cost 2015-2024 on the billed amount, IDR billion

## ---- Design ---------------------------------------------------------------------------------------------------------------------
xd <- A$xcheck$design
n0("n_cohort", A$cohort_flow$analytic_cohort); n0("n_members", A$cohort_flow$member_cohort)
n0("reg_indiv", xd$reguler_indiv); n0("reg_hh", xd$reguler_hh); d1("reg_per_hh", xd$reguler_per_hh, 2)
num("seed_year", xd$seed_year, as.character(xd$seed_year)); p1("overlap", xd$overlap_pct)
.tc <- A$xcheck$trend_cohort; .tr <- A$xcheck$trend_reguler
n0("cohort15", .tc$wt[.tc$yr == 2015]); n0("cohort24", .tc$wt[.tc$yr == 2024]); n0("reg15", .tr$wt[.tr$yr == 2015]); n0("reg24", .tr$wt[.tr$yr == 2024])
d1("ratio15", .tc$wt[.tc$yr == 2015] / .tr$wt[.tr$yr == 2015], 2); d1("ratio24", .tc$wt[.tc$yr == 2024] / .tr$wt[.tr$yr == 2024], 2)
d1("reg_fold", .tr$wt[.tr$yr == 2024] / .tr$wt[.tr$yr == 2015], 1)
n0("reg20", .tr$wt[.tr$yr == 2020]); p1("reg20_chg", 100 * (.tr$wt[.tr$yr == 2020] / .tr$wt[.tr$yr == 2019] - 1))
n0("selfharm", A$selfharm)
.ty <- A$visit_typology; .tt <- sum(.ty$wt); n0("typ_total", .tt)
p1("typ_ctl", 100 * .ty$wt[grepl("^Control", .ty$vtype)] / .tt); p1("typ_sec", 100 * .ty$wt[grepl("^Secondary", .ty$vtype)] / .tt)
p1("typ_act", 100 * .ty$wt[grepl("^Active", .ty$vtype)] / .tt); p1("typ_poli", 100 * .ty$wt[grepl("^Psychiatric", .ty$vtype)] / .tt)
n0("fuh_n_strict", A$fuh_overall$n_disc)

## ---- RQ1 ------------------------------------------------------------------------------------------------------------------------
inc <- pt |> dplyr::count(yr = first_yr, wt = w, name = "incident_wt") |> dplyr::filter(yr >= 2015, yr <= 2024)
EPI <- inc |> dplyr::left_join(A$prev_year_total |> dplyr::select(yr, prevalent_wt = wt_pts), by = "yr") |>
  dplyr::left_join(A$mort_inhosp |> dplyr::transmute(yr, deaths_wt = wt_deaths), by = "yr") |> dplyr::left_join(DENOM, by = "yr") |> dplyr::arrange(yr) |>
  dplyr::mutate(deaths_wt = dplyr::coalesce(deaths_wt, 0), cum_ident = cumsum(incident_wt), cum_deaths = cumsum(deaths_wt), active = cum_ident - cum_deaths,
    inc_100k = round(incident_wt / jkn * 1e5, 1), prev_100k = round(prevalent_wt / jkn * 1e5, 1),
    yoy = round((prev_100k - dplyr::lag(prev_100k)) / dplyr::lag(prev_100k) * 100, 1))
.e <- function(y, col) EPI[[col]][EPI$yr == y]
n0("prev15", .e(2015, "prevalent_wt")); n0("prev17", .e(2017, "prevalent_wt")); n0("prev22", .e(2022, "prevalent_wt")); n0("prev23", .e(2023, "prevalent_wt")); n0("prev24", .e(2024, "prevalent_wt"))
d1("prev_rate15", .e(2015, "prev_100k")); d1("prev_rate24", .e(2024, "prev_100k"))
.ir <- EPI$inc_100k[EPI$yr >= 2016 & EPI$yr <= 2020]; d1("inc_lo", min(.ir)); d1("inc_hi", max(.ir)); d1("inc_rate21", .e(2021, "inc_100k")); d1("inc_rate24", .e(2024, "inc_100k"))
p1("new_share24", 100 * .e(2024, "incident_wt") / .e(2024, "prevalent_wt"), 0)
n0("cum24", .e(2024, "cum_ident")); n0("stable_n", A$stable_n)
n0("stable17", A$stable_prev$wt_pts[A$stable_prev$yr == 2017]); n0("stable23", A$stable_prev$wt_pts[A$stable_prev$yr == 2023])
.g24 <- A$prev_year |> dplyr::filter(yr == 2024, !is.na(grp)) |> dplyr::mutate(rate = wt_pts / DENOM$jkn[10] * 1e5)
.gv <- function(g, col) .g24[[col]][.g24$grp == g]
n0("g24_scz", .gv("Schizophrenia and psychosis (F20-29)", "wt_pts")); d1("g24_scz_rate", .gv("Schizophrenia and psychosis (F20-29)", "rate"), 1)
n0("g24_anx", .gv("Anxiety and stress (F40-48)", "wt_pts")); d1("g24_anx_rate", .gv("Anxiety and stress (F40-48)", "rate"), 1)
n0("g24_dev", .gv("Developmental and child (F70-98)", "wt_pts"))
n0("g24_mood", .gv("Mood and depression (F30, F32-39)", "wt_pts")); d1("g24_mood_rate", .gv("Mood and depression (F30, F32-39)", "rate"), 1)
n0("g24_sud", .gv("Substance use (F10-19)", "wt_pts"))
# treatment gap 2024 (the computation of edition 1, Table L0.3)
GAP <- list(dep_served = .gv("Mood and depression (F30, F32-39)", "wt_pts"), psy_served = .gv("Schizophrenia and psychosis (F20-29)", "wt_pts"),
            dep_cases = RS_DEP / 100 * POP_ADULT, psy_cases = RS_PSY_PERSON * POP_ADULT)
n0("gap_dep_served", GAP$dep_served); n0("gap_dep_cases", GAP$dep_cases); p1("gap_dep_cover", 100 * GAP$dep_served / GAP$dep_cases); p1("gap_dep_gap", 100 * (1 - GAP$dep_served / GAP$dep_cases))
n0("gap_psy_served", GAP$psy_served); n0("gap_psy_cases", GAP$psy_cases); p1("gap_psy_cover", 100 * GAP$psy_served / GAP$psy_cases)

## ---- RQ2 ------------------------------------------------------------------------------------------------------------------------
t1 <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
p1("fem_pat", t1("Sex", "Female", "Overall")); p1("fem_gen", t1("Sex", "Female", "GeneralPop"))
p1("u18_pat", t1("Age group", "<18", "Overall")); p1("u18_gen", t1("Age group", "<18", "GeneralPop")); p1("o60_pat", t1("Age group", "≥60", "Overall")); p1("o60_gen", t1("Age group", "≥60", "GeneralPop"))
p1("apbn_pat", t1("Membership segment", "PBI APBN", "Overall")); p1("apbn_gen", t1("Membership segment", "PBI APBN", "GeneralPop"))
p1("pbpu_pat", t1("Membership segment", "PBPU (self-paying)", "Overall")); p1("pbpu_gen", t1("Membership segment", "PBPU (self-paying)", "GeneralPop"))
p1("java_pat", t1("Island", "Java", "Overall")); p1("java_gen", t1("Island", "Java", "GeneralPop")); p1("mp_pat", t1("Island", "Maluku-Papua", "Overall")); p1("mp_gen", t1("Island", "Maluku-Papua", "GeneralPop"))
n0("mp_raw", A$geo_island$raw_pts[A$geo_island$island == "Maluku-Papua"])
.nk <- function(k, col) A$table1_n[[col]][A$table1_n$kolom == k]
n0("n1_fktp", .nk("FKTP", "raw")); n0("n1_fkrtl", .nk("FKRTL", "raw")); n0("n1_all", .nk("Overall", "raw")); n0("n1_gen", .nk("GeneralPop", "raw"))
.sp <- function(g) A$strata_patient$pct_w[A$strata_patient$grp == g]
p1("scz_share", .sp("Schizophrenia and psychosis (F20-29)")); p1("anx_share", .sp("Anxiety and stress (F40-48)")); p1("dev_share", .sp("Developmental and child (F70-98)"))
.pa <- pt[!is.na(pt$age), ]
p1("u10_share", 100 * sum(.pa$w[.pa$age < 10]) / sum(.pa$w)); d1("age_median", median(.pa$age), 0)
.ma <- tapply(.pa$age, as.character(.pa$grp), median); .ma <- .ma[names(.ma) != "Other"]
d1("dev_age", .ma[["Developmental and child (F70-98)"]], 0); num("age_min_grp", min(.ma), f(min(.ma), 0)); num("age_max_grp", max(.ma), f(max(.ma), 0))
.ng <- A$mental_ngroups; .ngp <- 100 * .ng$wt / sum(.ng$wt)
p1("ng1", .ngp[1]); p1("ng2", .ngp[2]); p1("ng3", .ngp[3]); p1("ng4", .ngp[4]); p1("poly_share", sum(.ngp[2:4]))
MIX <- mix_data()
.mp <- function(a, b) MIX$pct[as.character(MIX$g1lab) == a & as.character(MIX$g2lab) == b]
p1("pair_bip_scz", .mp("Bipolar disorder (F31)", "Schizophrenia and psychosis (F20-29)")); p1("pair_sud_scz", .mp("Substance use (F10-19)", "Schizophrenia and psychosis (F20-29)"))
p1("pair_dep_scz", .mp("Mood and depression (F30, F32-39)", "Schizophrenia and psychosis (F20-29)"))
p1("pair_dep_anx", .mp("Mood and depression (F30, F32-39)", "Anxiety and stress (F40-48)"))

## ---- RQ3 ------------------------------------------------------------------------------------------------------------------------
.u <- A$util_year[A$util_year$yr == 2024, ]; .uv <- function(l) .u$wt_visits[.u$level == l]
n0("vis24", sum(.u$wt_visits)); n0("out24", .uv("Hospital outpatient (FKRTL)")); n0("fktp24", .uv("Primary care (FKTP)")); n0("inp24", .uv("Hospital inpatient (FKRTL)"))
p1("out_share24", 100 * .uv("Hospital outpatient (FKRTL)") / sum(.u$wt_visits))
.fd <- A$fktp_dx; p1("fktp_scz_share", 100 * .fd$wt[.fd$grp == "Schizophrenia and psychosis (F20-29)"] / sum(.fd$wt)); p1("fktp_anx_share", 100 * .fd$wt[.fd$grp == "Anxiety and stress (F40-48)"] / sum(.fd$wt))
.cv <- function(g) A$coverage$pct[A$coverage$grpc == g]
p1("cov_both", .cv("Primary care and hospital")); p1("cov_hosp", .cv("Hospital only")); p1("cov_fktp", .cv("Primary care only"))
p1("cov_fktp_any", .cv("Primary care and hospital") + .cv("Primary care only")); p1("cov_hosp_any", .cv("Primary care and hospital") + .cv("Hospital only"))
.vr <- function(g, col) A$visit_rate[[col]][A$visit_rate$grp == g]
p1("scz_inp", .vr("Schizophrenia and psychosis (F20-29)", "pct_ever_inp"))
.ex <- pt |> dplyr::group_by(grp = as.character(grp)) |> dplyr::summarise(m = mean(visits_total), .groups = "drop")      # exact means
.exv <- function(g) .ex$m[.ex$grp == g]
d1("visits_scz", .exv("Schizophrenia and psychosis (F20-29)"), 1); d1("visits_dev", .exv("Developmental and child (F70-98)"), 1); d1("visits_anx", .exv("Anxiety and stress (F40-48)"), 1)
.lo <- function(g, col) A$los[[col]][A$los$grp == g]
d1("los_scz", .lo("Schizophrenia and psychosis (F20-29)", "mean_los")); d1("los_scz_med", .lo("Schizophrenia and psychosis (F20-29)", "median_los"), 0); d1("los_anx", .lo("Anxiety and stress (F40-48)", "mean_los"))
.lc <- function(k, col) A$los_class[[col]][A$los_class$kelas_rs == k]
d1("los_rsj", .lc("Psychiatric hospital (RSJ)", "mean_los")); d1("los_rsj_med", .lc("Psychiatric hospital (RSJ)", "median_los"), 0); d1("los_b", .lc("Class B hospital", "mean_los"))
.lk <- A$los_class[A$los_class$kelas_rs != "Other or missing", ]; p1("rsj_inp_share", 100 * .lk$n_inp[.lk$kelas_rs == "Psychiatric hospital (RSJ)"] / sum(.lk$n_inp))
.cs <- A$care_setting_total; p1("gen_share", .cs$pct[.cs$setting == "General hospital"]); p1("rsj_share", .cs$pct[.cs$setting == "Psychiatric hospital (RSJ)"])
.ow <- A$ownership; p1("own_public", 100 * .ow$wt[.ow$owner == "Public"] / sum(.ow$wt)); p1("own_private", 100 * .ow$wt[.ow$owner == "Private"] / sum(.ow$wt)); p1("public_share", 100 * .ow$wt[.ow$owner == "Public"] / sum(.ow$wt))
p1("igd_lo", min(A$emergency_year$pct_igd)); p1("igd_hi", max(A$emergency_year$pct_igd)); p1("psy_poli_share", 100 * A$psych_poli$psy / A$psych_poli$tot)
.rr <- A$referral_rate_year; p1("ref19", .rr$pct_via_fktp[.rr$yr == 2019]); p1("ref23", .rr$pct_via_fktp[.rr$yr == 2023])
p1("ref_lo", min(.rr$pct_via_fktp[.rr$yr >= 2019 & .rr$yr <= 2023])); p1("ref_hi", max(.rr$pct_via_fktp[.rr$yr >= 2019 & .rr$yr <= 2023]))
.rt <- A$referrer_type; p1("ref_hosp", .rt$pct[.rt$perujuk == "Hospital"]); p1("ref_pusk", .rt$pct[.rt$perujuk == "Puskesmas"])
.rg <- A$referral_geo; p1("ref_same", 100 * .rg$same_kab / .rg$tot); p1("ref_prov", 100 * .rg$cross_prov / .rg$tot)
p1("mf_kab", A$mf_geo$same_kab); p1("mf_prov", A$mf_geo$same_prov, 0); n0("mf_n", A$mf_geo$tot)

## ---- RQ4 ------------------------------------------------------------------------------------------------------------------------
p1("fuh7", A$fuh_overall$fuh7); p1("fuh30", A$fuh_overall$fuh30); n0("fuh_n", A$fuh_overall$n_disc)
.fu <- function(g) A$fuh$fuh30_pct[A$fuh$grp == g]
p1("fuh30_bip", .fu("Bipolar disorder (F31)")); p1("fuh30_mood", .fu("Mood and depression (F30, F32-39)")); p1("fuh30_org", .fu("Organic and dementia (F00-09)")); p1("fuh30_anx", .fu("Anxiety and stress (F40-48)"))
.fy <- A$fuh_year; p1("fuh_y15", .fy$fuh30[.fy$yr == 2015]); p1("fuh_y23", .fy$fuh30[.fy$yr == 2023]); p1("fuh_y24", .fy$fuh30[.fy$yr == 2024])
p1("fuh_pbi", A$fuh_segment$fuh30[A$fuh_segment$segmen == "PBI (subsidised)"]); p1("fuh_non", A$fuh_segment$fuh30[A$fuh_segment$segmen == "Non-PBI"])
d1("gap_median", A$gaps$median_gap, 0); p1("gap_180", A$gaps$pct_gap_gt180); n0("gap_n", A$gaps$n_gaps)
p1("readmit30", A$readmit$readmit30_pct); p1("readmit90", A$readmit$readmit90_pct); n0("readmit_n", A$readmit$n_disc)
.fr <- A$fuh_readmit; p1("readm_fu", .fr$readmit90_pct[.fr$grp == "Follow-up within 30 days"]); p1("readm_nofu", .fr$readmit90_pct[.fr$grp == "No follow-up"])

## ---- RQ5 ------------------------------------------------------------------------------------------------------------------------
n0("scanned", A$comorbid_n_scanned)
.co <- function(k) A$comorbid$pct[A$comorbid$komorbid == k]
p1("co_resp", .co("Respiratory disease (J)")); p1("co_ht", .co("Hypertension (I10-15)")); p1("co_stroke", .co("Stroke (I60-69)")); p1("co_dm", .co("Diabetes (E10-14)"))
p1("co_ihd", .co("Ischaemic heart disease (I20-25)")); p1("co_tb", .co("Tuberculosis (A15-19)")); p1("co_kid", .co("Kidney disease (N17-19)"))
.cc <- A$comorbid_count; p1("co_1", .cc$pct[.cc$n_komorbid == "1"]); p1("co_2", .cc$pct[.cc$n_komorbid == "2"]); p1("co_3", .cc$pct[.cc$n_komorbid == "3+"]); p1("comorbid_any", 100 - .cc$pct[.cc$n_komorbid == "0"])
.mv <- A$mental_vs_physical_year[A$mental_vs_physical_year$yr == 2024, ]; p1("phys_vis_ratio", 100 * .mv$wt_physical / .mv$wt_mental, 0)
p1("phys_pts", 100 * A$burden_patient$n_with_physical / A$burden_patient$n_mental_pts); n0("phys_pts_n", A$burden_patient$n_with_physical); n0("phys_pts_base", A$burden_patient$n_mental_pts)
.ch <- function(k) A$phys_chapter$pct[A$phys_chapter$chap == k]
p1("ch_z", .ch("Health service contact (Z)")); p1("ch_g", .ch("Nervous system and senses (G/H)")); p1("ch_i", .ch("Cardiovascular (I)")); p1("ch_m", .ch("Musculoskeletal and injury (M/S/T)"))
d1("cost_phys", A$cost_split$physical_cost_bil, 1); d1("cost_ment", A$cost_split$mental_cost_bil, 1); d1("phys_ratio", A$cost_split$physical_cost_bil / A$cost_split$mental_cost_bil, 2)
n0("mort_n", A$mort_overall$deaths_pstv18); n0("mort_sample", A$mort_overall$deaths_pstv18); n0("mort_wt", A$mort_overall$deaths_pstv18_wt); p1("mort_crude", A$mort_overall$crude_pct, 2)
MORT <- A$mort_group |> dplyr::left_join(pt |> dplyr::filter(!is.na(age)) |> dplyr::group_by(grp = as.character(grp)) |> dplyr::summarise(median_age = round(median(age)), .groups = "drop"), by = "grp")
d1("mg_org", MORT$mort_per1k[MORT$grp == "Organic and dementia (F00-09)"]); d1("mg_org_age", MORT$median_age[MORT$grp == "Organic and dementia (F00-09)"], 0)
.mo <- MORT$mort_per1k[MORT$grp != "Organic and dementia (F00-09)"]; d1("mg_lo", min(.mo)); d1("mg_hi", max(.mo))
.ih <- A$mort_inhosp; n0("inhosp_2023", .ih$wt_deaths[.ih$yr == 2023]); n0("inhosp_2024", .ih$wt_deaths[.ih$yr == 2024])

## ---- RQ6 ------------------------------------------------------------------------------------------------------------------------
d1("cost15", A$cost_year$total_bil_idr[A$cost_year$yr == 2015], 1); d1("cost24", A$cost_year$total_bil_idr[A$cost_year$yr == 2024], 1)
COST_TOTAL <- sum(A$cost_year$total_bil_idr); d1("cost_total", COST_TOTAL, 1); d1("cost_total_pt", A$cost_total_bil, 1)
n0("mean_cost24", A$cost_year$mean_cost[A$cost_year$yr == 2024])
.cg <- A$cost_group; .cgt <- sum(.cg$total_bil_idr)
d1("cost_scz", sum(.cg$total_bil_idr[.cg$grp == "Schizophrenia and psychosis (F20-29)"]), 1); d1("cost_scz_inp", .cg$total_bil_idr[.cg$grp == "Schizophrenia and psychosis (F20-29)" & .cg$setting == "Inpatient"], 1)
p1("cost_scz_share", 100 * sum(.cg$total_bil_idr[.cg$grp == "Schizophrenia and psychosis (F20-29)"]) / .cgt); p1("cost_inp_share", 100 * sum(.cg$total_bil_idr[.cg$setting == "Inpatient"]) / .cgt)
d1("cost_dev", sum(.cg$total_bil_idr[.cg$grp == "Developmental and child (F70-98)"]), 1)
.pa2 <- A$pareto; p1("pareto_1", .pa2$spend_share[.pa2$top_pct == 1]); p1("pareto_5", .pa2$spend_share[.pa2$top_pct == 5]); p1("pareto_10", .pa2$spend_share[.pa2$top_pct == 10]); p1("pareto_20", .pa2$spend_share[.pa2$top_pct == 20])
.cb <- A$cbg_top
n0("cbg_chronic", .cb$n_claims[.cb$cbg == "Other minor chronic disease"]); d1("cbg_chronic_cost", .cb$total_bil_idr[.cb$cbg == "Other minor chronic disease"], 1); d1("cbg_rehab_cost", .cb$total_bil_idr[.cb$cbg == "Rehabilitation procedure"], 1)
n0("cbg_scz_mean", .cb$mean_cost[.cb$cbg == "Schizophrenia, mild"]); n0("cbg_bip_mean", .cb$mean_cost[.cb$cbg == "Bipolar disorder, mild"])

## ---- RQ7 ------------------------------------------------------------------------------------------------------------------------
.sg <- A$ses_gradient; .sr <- function(s) .sg$rate_per1000[.sg$segmen == s]
d1("ses_pbpu", .sr("PBPU (self-paying)")); d1("ses_apbn", .sr("PBI APBN")); d1("ses_apbd", .sr("PBI APBD")); d1("ses_ppu", .sr("PPU (wage earners)")); d1("ses_bp", .sr("BP (non-workers)"))
d1("ses_ratio", .sr("PBPU (self-paying)") / .sr("PBI APBN"), 1)
.ri <- function(l) A$repr_index$repr[A$repr_index$level == l]
d1("ri_apbn", .ri("PBI APBN"), 2); d1("ri_pbpu", .ri("PBPU (self-paying)"), 2)
.rs <- A$xcheck$served_rate_seg_reg; d1("reg_ses_pbpu", .rs$rate_per1000[.rs$segmen == "PBPU (self-paying)"]); d1("reg_ses_apbn", .rs$rate_per1000[.rs$segmen == "PBI APBN"])
# concentration index of the served rate (Kakwani), segments ordered by the locked ARC rank; the segment labels of the code are kept in A_code
.sgc <- A_code$ses_gradient |> dplyr::mutate(prop = mental_wt / genpop_wt)
CI <- arc_ci(.sgc$segmen, .sgc$genpop_wt, .sgc$prop, index = "kakwani")
d1("ci_served", CI$CI, 3)
.es <- A$equity_segment
d1("eq_pbi_visits", .es$mean_visits[.es$pbi == "PBI (subsidised)"], 0); d1("eq_non_visits", .es$mean_visits[.es$pbi == "Non-PBI"], 0)
p1("eq_pbi_inp", .es$pct_inp[.es$pbi == "PBI (subsidised)"]); p1("eq_non_inp", .es$pct_inp[.es$pbi == "Non-PBI"])
.si <- A$served_rate_island; .ir2 <- function(i) .si$rate_per100k[.si$island == i]
n0("isl_kal", .ir2("Kalimantan")); n0("isl_java", .ir2("Java")); n0("isl_mp", .ir2("Maluku-Papua")); d1("island_fold", .ir2("Java") / .ir2("Maluku-Papua"), 1)
.sp2 <- A$served_rate_prov[A$served_rate_prov$prov_name != "Unknown" & A$served_rate_prov$rate_per100k > 0, ]
n0("prov_yogya", .sp2$rate_per100k[.sp2$prov_name == "DI Yogyakarta"]); n0("prov_dki", .sp2$rate_per100k[.sp2$prov_name == "DKI Jakarta"]); n0("prov_bali", .sp2$rate_per100k[.sp2$prov_name == "Bali"])
d1("prov_fold", max(.sp2$rate_per100k) / min(.sp2$rate_per100k), 0)
.ei <- A$equity_island; d1("eq_java", .ei$mean_visits[.ei$island == "Java"], 0); d1("eq_mp", .ei$mean_visits[.ei$island == "Maluku-Papua"], 0)
