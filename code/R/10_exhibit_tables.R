# Step 10. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook)
# through ex_tab() of R/06_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption
# in the text. Reads the objects of R/05_objects.R and R/08_numbers.R.

# flow from the sampled members of the thematic cohort to the analysis cohort (raw sample numbers); reads A$cohort_flow; writes outputs/tables/cohort.csv.
t_cohort <- function() {
  cf <- A$cohort_flow
  flow <- data.frame(Stage = c("Members of the thematic cohort (sampled)", "Patients with >=1 hospital claim (any cause)", "Patients with >=1 F-coded hospital claim",
                               "Patients with >=1 F-coded primary-care claim", "Analysis cohort: >=1 F-coded claim (primary care or hospital)"),
                     `Patients (raw sample)` = c(cf$member_cohort, cf$any_fkrtl_claim, cf$fkrtl_fcode_pts, cf$fktp_fcode_pts, cf$analytic_cohort), check.names = FALSE)
  ex_tab(flow, "cohort", digits = list(`Patients (raw sample)` = 0))
}

# sample-design diagnostics, cohort against regular sample; reads A$xcheck$design; writes outputs/tables/design.csv.
t_design <- function() {
  xd <- A$xcheck$design
  d <- tibble::tibble(Indicator = c("Individuals (sample)", "Households", "Individuals per household", "Overlap with the regular sample", "Seed year of the sample"),
    `Thematic cohort` = c(scales::comma(xd$cohort_indiv), scales::comma(xd$cohort_hh), sprintf("%.2f", xd$cohort_per_hh), paste0(xd$overlap_pct, "%"), as.character(xd$seed_year)),
    `Regular sample (household)` = c(scales::comma(xd$reguler_indiv), scales::comma(xd$reguler_hh), sprintf("%.2f", xd$reguler_per_hh), "-", "continuous"))
  ex_tab(d, "design", right = c("Thematic cohort", "Regular sample (household)"))
}

# types of mental-health hospital visit; reads A$visit_typology; writes outputs/tables/typology.csv.
t_typology <- function() {
  vt <- A$visit_typology |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1))
  ex_tab(vt, "typology", labels = list(vtype = "Type of mental-health visit (hospital)", raw = "Visits (sample)", wt = "Visits (weighted)", pct = "%"), digits = list(raw = 0, wt = 0, pct = 1))
}

# patients served, new patients, cumulative and rates per 100,000 members; reads EPI (R/08_numbers.R); writes outputs/tables/epi.csv.
t_epi <- function() {
  ep <- EPI |> dplyr::transmute(Year = ifelse(yr == 2015, "2015*", as.character(yr)), `New patients (weighted)` = incident_wt, `Patients served (weighted)` = prevalent_wt,
    `Cumulative identified` = cum_ident, `New per 100,000` = inc_100k, `Served per 100,000` = prev_100k,
    `Change in served rate` = ifelse(is.na(yoy), "-", paste0(ifelse(yoy > 0, "+", ""), yoy, "%")))
  ex_tab(ep, "epi", digits = list(`New patients (weighted)` = 0, `Patients served (weighted)` = 0, `Cumulative identified` = 0, `New per 100,000` = 1, `Served per 100,000` = 1),
         right = "Change in served rate")
}

# patients served in 2024 by diagnostic group and rate per 100,000 members; reads A$prev_year, DENOM; writes outputs/tables/epi-group.csv.
t_epi_group <- function() {
  g <- A$prev_year |> dplyr::filter(yr == 2024, !is.na(grp)) |> dplyr::mutate(grp = as.character(grp), prev_100k = round(wt_pts / DENOM$jkn[10] * 1e5, 1)) |>
    dplyr::arrange(dplyr::desc(prev_100k)) |> dplyr::select(grp, wt_pts, prev_100k)
  ex_tab(g, "epi-group", labels = list(grp = "Diagnostic group", wt_pts = "Patients 2024 (weighted)", prev_100k = "Per 100,000 JKN members"), digits = list(wt_pts = 0, prev_100k = 1))
}

# treatment gap 2024: patients served against the survey prevalence; reads GAP (R/08_numbers.R); writes outputs/tables/gap.csv.
t_gap <- function() {
  P <- POP_ADULT
  d <- tibble::tibble(Indicator = c("Depression (people aged 15 years and older)", "Psychosis (schizophrenia and other psychoses)"),
    `Community prevalence (Riskesdas 2018)` = c("6.1%", "6.7 per 1,000 households (about 1.8 per 1,000 people)"),
    `Estimated national cases` = c(fmt(GAP$dep_cases), fmt(GAP$psy_cases)),
    `Served in JKN 2024 (weighted)` = c(fmt(GAP$dep_served), fmt(GAP$psy_served)),
    `Coverage` = c(paste0(round(100 * GAP$dep_served / GAP$dep_cases, 1), "%"), paste0(round(100 * GAP$psy_served / GAP$psy_cases, 1), "%")),
    `Treatment gap` = c(paste0(round(100 * (1 - GAP$dep_served / GAP$dep_cases), 1), "%"), paste0(round(100 * (1 - GAP$psy_served / GAP$psy_cases), 1), "%")))
  ex_tab(d, "gap", right = c("Estimated national cases", "Served in JKN 2024 (weighted)", "Coverage", "Treatment gap"))
}

# characteristics of patients and of the general population; reads A$table1; writes outputs/tables/characteristics.csv.
t_characteristics <- function() {
  ex_tab(A$table1, "characteristics", labels = list(char = "Characteristic", level = "Level", FKTP = "Primary care %", FKRTL = "Hospital %", Overall = "All patients %", GeneralPop = "General population %"),
         digits = list(FKTP = 1, FKRTL = 1, Overall = 1, GeneralPop = 1))
}

# patients by diagnostic group; reads A$strata_patient; writes outputs/tables/strata.csv.
t_strata <- function() {
  ex_tab(A$strata_patient, "strata", labels = list(grp = "Diagnostic group", weighted = "Patients (weighted)", raw = "Patients (sample)", pct_w = "% (weighted)"), digits = list(weighted = 0, raw = 0, pct_w = 1))
}

# the 20 most frequent pairs of groups; reads mix_data() (R/09_figures.R); writes outputs/tables/pairs.csv.
t_pairs <- function() {
  tw <- mix_data() |> dplyr::filter(!diag) |> dplyr::transmute(`Group (row)` = as.character(row_group), `Also has (column)` = as.character(col_group), `Patients (sample)` = raw, `Patients (weighted)` = wt, `% of row group` = pct) |>
    dplyr::arrange(dplyr::desc(`% of row group`)) |> head(20)
  ex_tab(tw, "pairs", digits = list(`Patients (sample)` = 0, `Patients (weighted)` = 0, `% of row group` = 1))
}

# patients by the levels of care used; reads A$coverage; writes outputs/tables/coverage.csv.
t_coverage <- function() {
  ex_tab(A$coverage |> dplyr::filter(grpc != "Other"), "coverage", labels = list(grpc = "Levels of care used", wt = "Patients (weighted)", raw = "Patients (sample)", pct = "%"), digits = list(wt = 0, raw = 0, pct = 1))
}

# visits per patient by group, as printed by the earlier engine (truncated means); reads A$visit_rate; writes outputs/tables/visit-rate.csv.
t_visit_rate <- function() {
  ex_tab(A$visit_rate |> dplyr::mutate(grp = as.character(grp)), "visit-rate", labels = list(grp = "Diagnostic group", n_pts = "Patients (sample)", mean_fktp = "Mean primary-care visits", mean_rjtl = "Mean hospital outpatient visits",
         mean_ritl = "Mean inpatient episodes", mean_total = "Mean total visits", pct_ever_inp = "% ever admitted"), digits = list(n_pts = 0, pct_ever_inp = 1))
}

# length of stay by diagnostic group; reads A$los; writes outputs/tables/los.csv.
t_los <- function() {
  l <- A$los |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = as.character(grp), iqr = paste0(median_los, " (", q1, "-", q3, ")")) |> dplyr::select(grp, n_inp, mean_los, iqr)
  ex_tab(l, "los", labels = list(grp = "Diagnostic group", n_inp = "Inpatient episodes (sample)", mean_los = "Mean stay (days)", iqr = "Median stay (IQR)"), digits = list(n_inp = 0, mean_los = 1), right = "iqr")
}

# length of stay by class of hospital; reads A$los_class; writes outputs/tables/los-class.csv.
t_los_class <- function() {
  l <- A$los_class |> dplyr::mutate(iqr = paste0(median_los, " (", q1, "-", q3, ")")) |> dplyr::select(kelas_rs, n_inp, mean_los, iqr)
  ex_tab(l, "los-class", labels = list(kelas_rs = "Class or type of hospital", n_inp = "Inpatient episodes (sample)", mean_los = "Mean stay (days)", iqr = "Median stay (IQR)"), digits = list(n_inp = 0, mean_los = 1), right = "iqr")
}

# emergency-department visits per year; reads A$emergency_year; writes outputs/tables/emergency.csv.
t_emergency <- function() {
  ex_tab(A$emergency_year |> dplyr::select(yr, raw_igd, pct_igd), "emergency", labels = list(yr = "Year", raw_igd = "Emergency visits (sample)", pct_igd = "% of hospital visits"), digits = list(raw_igd = 0, pct_igd = 1))
}

# type of facility that referred inpatient episodes; reads A$referrer_type; writes outputs/tables/referrer.csv.
t_referrer <- function() {
  ex_tab(A$referrer_type |> head(6) |> dplyr::select(perujuk, raw, pct), "referrer", labels = list(perujuk = "Referring facility (inpatient episodes)", raw = "Episodes (sample)", pct = "%"), digits = list(raw = 0, pct = 1))
}

# residence against registered facility; reads A$mf_geo; writes outputs/tables/mfgeo.csv.
t_mfgeo <- function() {
  mf <- A$mf_geo
  ex_tab(tibble::tibble(Indicator = c("Registered facility in the same PROVINCE", "Registered facility in the same DISTRICT"), `%` = c(mf$same_prov, mf$same_kab)), "mfgeo", digits = list(`%` = 1))
}

# follow-up within 30 days by membership segment; reads A$fuh_segment; writes outputs/tables/fuh-seg.csv.
t_fuh_seg <- function() {
  ex_tab(A$fuh_segment |> dplyr::filter(segmen != "Missing"), "fuh-seg", labels = list(segmen = "Membership segment", n_disc = "Discharges (sample)", fuh30 = "% with contact within 30 days"), digits = list(n_disc = 0, fuh30 = 1))
}

# continuity between outpatient visits; reads A$gaps; writes outputs/tables/gaps.csv.
t_gaps <- function() {
  g <- A$gaps
  ex_tab(tibble::tibble(Indicator = c("Median gap between outpatient visits (days)", "% of intervals over 180 days (disengagement)"), Value = c(paste0(g$median_gap, " days"), paste0(g$pct_gap_gt180, "%"))), "gaps", right = "Value")
}

# readmission after discharge; reads A$readmit; writes outputs/tables/readmit.csv.
t_readmit <- function() {
  rd <- A$readmit
  ex_tab(tibble::tibble(Indicator = c("Psychiatric readmission within 30 days", "Psychiatric readmission within 90 days"), `% of discharges` = c(paste0(rd$readmit30_pct, "%"), paste0(rd$readmit90_pct, "%"))), "readmit", right = "% of discharges")
}

# verified cost of mental-health and physical-health claims of the same patients; reads A$cost_split; writes outputs/tables/cost-split.csv.
t_cost_split <- function() {
  cs <- A$cost_split
  ex_tab(tibble::tibble(Category = c("Mental-health care", "Physical-health care (comorbidity)"), `Verified cost (IDR billion, weighted)` = c(cs$mental_cost_bil, cs$physical_cost_bil)), "cost-split", digits = list(`Verified cost (IDR billion, weighted)` = 1))
}

# commonest physical diagnoses in the physical-health visits; reads A$phys_dx_top; writes outputs/tables/phys-dx.csv.
t_phys_dx <- function() {
  ex_tab(A$phys_dx_top |> head(8) |> dplyr::mutate(label = stringr::str_to_title(label)) |> dplyr::select(icd3, label, raw, wt), "phys-dx",
         labels = list(icd3 = "ICD-10 (3 characters)", label = "Primary physical diagnosis", raw = "Visits (sample)", wt = "Visits (weighted)"), digits = list(raw = 0, wt = 0))
}

# two-year mortality by diagnostic group with the median age; reads MORT (R/08_numbers.R); writes outputs/tables/mort-group.csv.
t_mort_group <- function() {
  ex_tab(MORT, "mort-group", labels = list(grp = "Diagnostic group", wt_deaths = "Deaths in 2 years (weighted)", wt_total = "Patients (weighted)", mort_per1k = "Deaths per 1,000 (2 years)", median_age = "Median age (years)"),
         digits = list(wt_deaths = 0, wt_total = 0, mort_per1k = 1, median_age = 0))
}

# verified cost by diagnostic group and setting; reads A$cost_group; writes outputs/tables/cost-group.csv.
t_cost_group <- function() {
  cg <- A$cost_group |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = as.character(grp)) |> dplyr::select(grp, setting, n_claims, total_bil_idr, mean_cost, median_cost)
  ex_tab(cg, "cost-group", labels = list(grp = "Diagnostic group", setting = "Setting", n_claims = "Claims (sample)", total_bil_idr = "Total (IDR billion)", mean_cost = "Mean per claim (IDR)", median_cost = "Median per claim (IDR)"),
         digits = list(n_claims = 0, total_bil_idr = 2, mean_cost = 0, median_cost = 0))
}

# concentration of cost; reads A$pareto; writes outputs/tables/pareto.csv.
t_pareto <- function() {
  ex_tab(A$pareto, "pareto", labels = list(top_pct = "Patients with the highest cost (top %)", spend_share = "% of total hospital cost"), digits = list(spend_share = 1))
}

# INA-CBG groups; reads A$cbg_top; writes outputs/tables/cbg.csv.
t_cbg <- function() {
  ex_tab(A$cbg_top |> dplyr::select(cbg, n_claims, total_bil_idr, mean_cost), "cbg", labels = list(cbg = "INA-CBG group", n_claims = "Claims (sample)", total_bil_idr = "Total (IDR billion, weighted)", mean_cost = "Mean per claim (IDR)"),
         digits = list(n_claims = 0, total_bil_idr = 1, mean_cost = 0))
}

# use of services by subsidised and non-subsidised patients; reads A$equity_segment; writes outputs/tables/eq-seg.csv.
t_eq_seg <- function() {
  ex_tab(A$equity_segment |> dplyr::filter(pbi != "Missing"), "eq-seg", labels = list(pbi = "Segment", n_pts = "Patients (sample)", wt_pts = "Patients (weighted)", mean_visits = "Mean visits per patient", pct_inp = "% ever admitted", median_cost = "Median cost per patient (IDR)"),
         digits = list(n_pts = 0, wt_pts = 0, pct_inp = 1, median_cost = 0))
}

# chi-square test and Cramer's V of the difference between patients and the general population; reads pt, A$genpop_dist; writes outputs/tables/chisq.csv.
t_chisq <- function() {
  ovmap <- c("Sex" = "sex_lab", "Age group" = "age_kat", "Membership segment" = "seg_lab", "Island" = "island")
  chi <- lapply(names(ovmap), function(ch) {
    v <- ovmap[[ch]]
    ov <- pt |> dplyr::filter(!is.na(.data[[v]]) & !as.character(.data[[v]]) %in% c("Missing", "Unknown")) |> dplyr::count(level = as.character(.data[[v]]), name = "ov")
    gp <- A$genpop_dist |> dplyr::filter(char == ch) |> dplyr::select(level, gp = n)
    d <- dplyr::inner_join(ov, gp, by = "level"); M <- as.matrix(d[, c("ov", "gp")])
    ct <- suppressWarnings(chisq.test(M)); cv <- sqrt(as.numeric(ct$statistic) / (sum(M) * (min(dim(M)) - 1)))
    data.frame(Characteristic = ch, `Cramer's V` = round(cv, 3), p = ifelse(ct$p.value < 0.001, "<0.001", sprintf("%.3f", ct$p.value)), check.names = FALSE)
  }) |> dplyr::bind_rows()
  ex_tab(chi, "chisq", digits = list(`Cramer's V` = 3), right = "p")
}

# patients and served rate by island; reads A$served_rate_island, A$geo_island; writes outputs/tables/island.csv.
t_island <- function() {
  it <- A$served_rate_island |> dplyr::filter(island != "Unknown") |> dplyr::left_join(A$geo_island |> dplyr::select(island, raw_pts), by = "island") |>
    dplyr::transmute(Island = island, `Patients (sample)` = raw_pts, `Patients (weighted)` = mental_wt, `Members (weighted)` = genpop_wt, `Per 100,000 members` = rate_per100k) |> dplyr::arrange(dplyr::desc(`Per 100,000 members`))
  ex_tab(it, "island", digits = list(`Patients (sample)` = 0, `Patients (weighted)` = 0, `Members (weighted)` = 0, `Per 100,000 members` = 0))
}

# the 12 provinces with the highest served rate; reads A$served_rate_prov, A$geo_prov; writes outputs/tables/prov-top.csv.
t_prov_top <- function() {
  g <- A$served_rate_prov |> dplyr::filter(prov_name != "Unknown") |> dplyr::left_join(A$geo_prov |> dplyr::select(prov, wt_pts), by = "prov") |> dplyr::arrange(dplyr::desc(rate_per100k)) |> head(12) |>
    dplyr::mutate(Rank = dplyr::row_number()) |> dplyr::select(Rank, prov_name, island, wt_pts, rate_per100k)
  ex_tab(g, "prov-top", labels = list(prov_name = "Province", island = "Island", wt_pts = "Patients (weighted)", rate_per100k = "Per 100,000 members"), digits = list(wt_pts = 0, rate_per100k = 0))
}

# the 20 districts with the highest served rate, named from the BPS code; reads A$district_rate, A$geo_prov, data/xwalk_bps_kemendagri.csv; writes outputs/tables/district.csv.
t_district <- function() {
  XW <- read.csv("data/xwalk_bps_kemendagri.csv", stringsAsFactors = FALSE)
  kab <- A$district_rate |> dplyr::filter(genpop_raw >= 50) |> dplyr::mutate(prov = kab %/% 100) |>
    dplyr::left_join(XW[, c("bps_code", "kab_name_canonical", "kota")], by = c("kab" = "bps_code")) |> dplyr::filter(!is.na(kab_name_canonical)) |>
    dplyr::left_join(A$geo_prov |> dplyr::select(prov, province = prov_name), by = "prov") |>
    dplyr::mutate(district = paste0(ifelse(kota %in% c(TRUE, "True", "TRUE"), "Kota ", "Kab. "), stringr::str_to_title(sub("^KOTA ", "", kab_name_canonical)))) |>
    dplyr::arrange(dplyr::desc(rate_per100k)) |> head(20) |> dplyr::mutate(Rank = dplyr::row_number()) |> dplyr::select(Rank, district, province, wt_pts, rate_per100k)
  ex_tab(kab, "district", labels = list(district = "District (kabupaten or kota)", province = "Province", wt_pts = "Patients (weighted)", rate_per100k = "Per 100,000 members"), digits = list(wt_pts = 0, rate_per100k = 0))
}

# companion table of a figure: the numbers the figure draws (the data frame written by the ggplot wrapper); writes outputs/tables/companion_<key>.csv.
t_comp <- function(key, labels, digits = NULL, fig = 1) {
  d <- XL[[paste0(key, "_fig", fig)]]
  if (is.null(d)) stop("no recorded data for figure ", key, " panel ", fig)
  d <- d[, names(labels), drop = FALSE]
  ex_tab(d, paste0("companion_", key, if (fig > 1) paste0("_", fig) else ""), labels = as.list(labels), digits = as.list(digits))
}

# patients served per year, sample and weighted, with the change on the year before; reads A$prev_year_total; writes outputs/tables/prev.csv.
t_prev <- function() {
  pp <- A$prev_year_total |> dplyr::mutate(change = round((wt_pts - dplyr::lag(wt_pts)) / dplyr::lag(wt_pts) * 100, 1), change = ifelse(is.na(change), "-", paste0(ifelse(change > 0, "+", ""), change, "%")))
  ex_tab(pp, "prev", labels = list(yr = "Year", raw_pts = "Patients (sample)", wt_pts = "Patients (weighted)", change = "Change on the year before"), digits = list(raw_pts = 0, wt_pts = 0), right = "change")
}

# primary-care visits by group and year; reads A$fktp_dx_year; writes outputs/tables/fktp-year.csv.
t_fktp_year <- function() {
  d <- A$fktp_dx_year |> dplyr::filter(!is.na(grp)) |> dplyr::transmute(yr, grp = as.character(grp), raw, wt) |> dplyr::arrange(yr, dplyr::desc(wt))
  ex_tab(d, "fktp-year", labels = list(yr = "Year", grp = "Diagnostic group", raw = "Visits (sample)", wt = "Visits (weighted)"), digits = list(raw = 0, wt = 0))
}

# mean visits per patient: as printed by the earlier engine (truncated) and exact; reads A$visit_rate, pt; writes outputs/tables/visit-exact.csv.
t_visit_exact <- function() {
  ex <- pt |> dplyr::group_by(grp = as.character(grp)) |> dplyr::summarise(exact_fktp = mean(n_fktp), exact_rjtl = mean(n_rjtl), exact_ritl = mean(n_ritl), exact_total = mean(visits_total), .groups = "drop")
  d <- A$visit_rate |> dplyr::mutate(grp = as.character(grp)) |> dplyr::select(grp, printed_total = mean_total) |> dplyr::left_join(ex, by = "grp") |> dplyr::select(grp, printed_total, exact_total, exact_fktp, exact_rjtl, exact_ritl)
  ex_tab(d, "visit-exact", labels = list(grp = "Diagnostic group", printed_total = "Total, earlier calculation", exact_total = "Total, exact", exact_fktp = "Primary care", exact_rjtl = "Hospital outpatient", exact_ritl = "Inpatient"),
         digits = list(printed_total = 0, exact_total = 1, exact_fktp = 1, exact_rjtl = 1, exact_ritl = 2))
}

# numbers that changed between edition 1 and this edition (cost on the verified amount, comorbidity base); reads A; writes outputs/tables/changes.csv.
t_changes <- function() {
  cy <- A$cost_year; cg <- A$cost_group; co <- A$comorbid
  y <- function(yr) cy$total_bil_idr[cy$yr == yr]
  gi <- function(g) cg$total_bil_idr[cg$grp == g & cg$setting == "Inpatient"]
  cb <- function(k) A$cbg_top$total_bil_idr[A$cbg_top$cbg == k]
  cm <- function(k) co$pct[co$komorbid == k]
  old <- c(11814.6, 11700.6, 16911.0, 475.2, 591.5, 683.9, 666.4, 810.2, 1240.4, 2455.8, 4150.9, 345132, 2011700,
           3187.23, 84.51, 205.30, 259.30, 609.04, 30.56, 174.10, 2352.88, 279.69, 8.7, 6.1, 4.7, 4.3, 3.7, 2.2, 1.0)
  new <- c(A$cost_total_bil, A$cost_split$mental_cost_bil, A$cost_split$physical_cost_bil, y(2017), y(2018), y(2019), y(2020), y(2021), y(2022), y(2023), y(2024),
           cy$mean_cost[cy$yr == 2024], A$equity_segment$median_cost[A$equity_segment$pbi == "PBI (subsidised)"],
           gi("Schizophrenia and psychosis (F20-29)"), gi("Bipolar disorder (F31)"), gi("Mood and depression (F30, F32-39)"), gi("Anxiety and stress (F40-48)"), gi("Organic and dementia (F00-09)"),
           gi("Behavioural and personality (F50-69)"), gi("Developmental and child (F70-98)"), cb("Schizophrenia, mild"), cb("Bipolar disorder, mild"),
           cm("Respiratory disease (J)"), cm("Hypertension (I10-15)"), cm("Stroke (I60-69)"), cm("Diabetes (E10-14)"), cm("Ischaemic heart disease (I20-25)"), cm("Tuberculosis (A15-19)"), cm("Kidney disease (N17-19)"))
  d <- tibble::tibble(Measure = c("Total weighted cost 2015-2024, patient weights (IDR billion)", "Hospital cost of mental-health claims (IDR billion)", "Hospital cost of physical-health claims (IDR billion)",
      paste("Hospital cost of mental-health claims", 2017:2024, "(IDR billion)"), "Mean cost per claim 2024 (IDR)", "Median cost per patient, subsidised (IDR)",
      paste("Inpatient cost,", c("schizophrenia and psychosis", "bipolar disorder", "mood and depression", "anxiety and stress", "organic and dementia", "behavioural and personality", "developmental and child"), "(IDR billion)"),
      "INA-CBG mild schizophrenia, total (IDR billion)", "INA-CBG mild bipolar disorder, total (IDR billion)",
      paste("% of patients scanned with", c("respiratory disease", "hypertension", "stroke", "diabetes", "ischaemic heart disease", "tuberculosis", "kidney disease"))),
    `Edition 1` = old, `This edition` = new)
  dec <- c(rep(1, 11), 0, 0, rep(2, 7), 2, 2, rep(1, 7))                 # decimals shown per row
  d[["Edition 1"]] <- vapply(seq_along(dec), function(i) formatC(old[i], format = "f", digits = dec[i], big.mark = ","), "")
  d[["This edition"]] <- vapply(seq_along(dec), function(i) formatC(new[i], format = "f", digits = dec[i], big.mark = ","), "")
  ex_tab(d, "changes", right = c("Edition 1", "This edition"))
}
