# Step 11. Companion workbooks: the aggregate tables of the analysis as one sheet each (tables_mental_jkn.xlsx) and every exhibit of the paper as
# one sheet (MNT-B-02_report_tables.xlsx). Reads list A (R/05_objects.R) and the record of exhibits XL (R/06_house.R); writes both files to outputs/.
write_workbook <- function() {
  invisible({
    ac <- function(d) { if (is.data.frame(d)) d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c); d }
    writexl::write_xlsx(list(
      cohort_flow = ac(A$cohort_flow), strata = ac(A$strata_patient), epidemiology = ac(as.data.frame(EPI)), prevalence_2024_group = ac(A$prev_year |> dplyr::filter(yr == 2024)),
      prevalence_year = ac(A$prev_year_total), prevalence_group = ac(A$prev_year), incidence = ac(A$incidence), characteristics = ac(A$table1), characteristics_n = ac(A$table1_n),
      geo_province = ac(A$geo_prov), geo_island = ac(A$geo_island), utilisation_year = ac(A$util_year), visit_rate = ac(A$visit_rate), los = ac(A$los), fuh = ac(A$fuh), gaps = ac(A$gaps),
      readmit = ac(A$readmit), comorbidity = ac(A$comorbid), mortality_inhosp = ac(A$mort_inhosp), mortality_pstv18 = ac(A$mort_pstv18), cost_year = ac(A$cost_year), cost_group = ac(A$cost_group),
      pareto = ac(A$pareto), equity_segment = ac(A$equity_segment), equity_island = ac(A$equity_island), stable_cohort = ac(A$stable_prev), district = ac(A$district_prev),
      care_setting = ac(A$care_setting_year), los_class = ac(A$los_class), emergency = ac(A$emergency_year), ownership = ac(A$ownership), cbg_top = ac(A$cbg_top), fuh_year = ac(A$fuh_year),
      fuh_segment = ac(A$fuh_segment), fuh_readmit = ac(A$fuh_readmit), comorbid_count = ac(A$comorbid_count), mortality_group = ac(MORT), visit_typology = ac(A$visit_typology),
      mental_vs_physical = ac(A$mental_vs_physical_year), physical_chapter = ac(A$phys_chapter), physical_dx_top = ac(A$phys_dx_top), cost_split = ac(A$cost_split), fktp_diagnosis = ac(A$fktp_dx),
      coverage = ac(A$coverage), referral_rate_year = ac(A$referral_rate_year), referrer_type = ac(A$referrer_type), referral_geo = ac(A$referral_geo), referral_geo_province = ac(A$referral_geo_prov),
      member_facility_geo = ac(A$mf_geo), member_facility_province = ac(A$mf_geo_prov), representation_index = ac(A$repr_index), served_rate_province = ac(A$served_rate_prov),
      ses_gradient = ac(A$ses_gradient), genpop_distribution = ac(A$genpop_dist)),
      file.path(OUT_DIR, "tables_mental_jkn.xlsx"))
    ## every exhibit of the paper in one workbook (sheet = exhibit name, 31 characters at most)
    sheets <- setNames(XL, substr(make.unique(substr(names(XL), 1, 28), sep = "_"), 1, 31))
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "MNT-B-02_report_tables.xlsx"))
  })
}
