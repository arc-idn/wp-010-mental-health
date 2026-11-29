# Step 9. Figures of the paper, one function per figure. Each returns the ggplot (or patchwork) that its chunk in the text prints; the
# title, the note and the source of each figure are written in its caption in the text. Reads the objects of R/05_objects.R and
# R/08_numbers.R and the chart theme of R/06_house.R; every figure also writes the numbers it shows to
# outputs/tables/<figure>_fig<n>.csv (the ggplot wrapper of R/06_house.R). Axes are black lines on every chart (theme_arc).

lab_s <- function(x) short(x)

# conceptual framework: the care pathway of a person with a mental disorder in JKN and what claims record at each step; no data.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Need in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital outpatient and inpatient care",
            "After discharge and over time")
  seen <- c("Not recorded: only the member who reaches a covered service appears", "Primary-care visits coded F00-F99 (capitation, no fee)",
            "Referring facility and the reach of the referral", "Diagnoses, clinic, stay, INA-CBG group and verified amount",
            "Outpatient contact after discharge, readmission, death in hospital")
  hyp  <- c("H1", "H2", "H2, H7", "H3, H6", "H4, H5")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: community and family care, traditional and faith healers, restraint at home (pasung), medicines bought without a claim, private care outside JKN, deaths outside hospital, symptoms and functioning")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen),
                                data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# trend of weighted patients served in hospitals per year: thematic cohort against the regular sample; reads A$xcheck; writes outputs/tables/design_fig1.csv.
f_design <- function() {
  cmp <- A$xcheck$compare |> dplyr::filter(yr >= 2015, yr <= 2024) |> dplyr::transmute(yr, patients = as.numeric(wt), sample = sampel)
  ggplot(cmp, aes(yr, patients, colour = sample)) +
    annotate("rect", xmin = A$xcheck$design$seed_year - 0.5, xmax = 2024.5, ymin = 0, ymax = Inf, fill = AMBER, alpha = .12) +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    scale_colour_manual(values = setNames(c(NAVY, OCHRE), c("Regular sample (household)", "Thematic cohort (enriched, seed year)")), name = NULL) +
    yrx() + scale_y_continuous(labels = lab_s, limits = c(0, NA), expand = expansion(mult = c(0, .1))) +
    guides(colour = guide_legend(nrow = 2)) + labs(x = NULL, y = "Patients served in hospital (weighted)") + th()
}

# composition of mental-health hospital visits by the code that qualifies them, per year; reads A$visit_typology_year; writes outputs/tables/typology_fig1.csv.
f_typology <- function() {
  lv <- c("Active therapy (F primary)", "Control or maintenance (F on admission)", "Secondary comorbidity (F in secondary list)", "Psychiatric clinic without F code")
  vty <- A$visit_typology_year |> dplyr::filter(vtype %in% lv) |> dplyr::mutate(vtype = factor(vtype, levels = lv), visits = wt)
  ggplot(vty, aes(yr, visits, fill = vtype)) + geom_area(position = "fill", colour = "white", linewidth = .2) +
    annotate("rect", xmin = 2016.5, xmax = 2019.5, ymin = 0, ymax = 1, fill = NA, colour = RED, linetype = "dashed", linewidth = .5) +
    annotate("text", x = 2018, y = 1.04, label = "coding break 2017-2019", colour = RED, size = 3, fontface = "italic") +
    scale_fill_manual(values = setNames(c(GREEN, TINT, AMBER, GREY), lv), name = NULL) +
    yrx() + scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .06))) +
    guides(fill = guide_legend(nrow = 2)) + labs(x = NULL, y = "Share of hospital visits (weighted)") + th()
}

# served rate per 100,000 JKN members: new and prevalent patients per year; reads EPI (R/08_numbers.R); writes outputs/tables/epi-rate_fig1.csv.
f_epi_rate <- function() {
  er <- EPI |> dplyr::select(yr, `New patients` = inc_100k, `Patients served in the year` = prev_100k) |>
    tidyr::pivot_longer(-yr, names_to = "measure", values_to = "rate")
  ggplot(er, aes(yr, rate, colour = measure)) +
    annotate("rect", xmin = 2021.5, xmax = 2024.5, ymin = 0, ymax = Inf, fill = AMBER, alpha = .12) +
    annotate("text", x = 2023, y = max(er$rate) * 0.55, label = "sample accrual zone\n(new patients overstated)", colour = ARC_MUTED, size = 3, fontface = "italic", lineheight = .9) +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    geom_text(data = dplyr::filter(er, yr %in% c(2016, 2021, 2024)), aes(label = rate), vjust = -0.8, size = 3, fontface = "bold", show.legend = FALSE) +
    scale_colour_manual(values = c("New patients" = TEAL, "Patients served in the year" = OCHRE), name = NULL) +
    yrx() + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .14))) + labs(x = NULL, y = "Per 100,000 JKN members") + th()
}

# cumulative identified patients and the approximate active population; reads EPI; writes outputs/tables/cumulative_fig1.csv.
f_cumulative <- function() {
  cm <- EPI |> dplyr::select(yr, `Cumulative identified` = cum_ident, `Active population (upper bound)` = active) |>
    tidyr::pivot_longer(-yr, names_to = "status", values_to = "patients")
  ggplot(cm, aes(yr, patients, colour = status)) +
    geom_col(data = dplyr::filter(cm, status == "Cumulative identified"), fill = TINT, colour = NA, alpha = .35, width = .7) +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    geom_text(data = dplyr::filter(cm, yr == 2024), aes(label = lab_s(patients)), hjust = -0.1, size = 3, fontface = "bold", show.legend = FALSE) +
    scale_colour_manual(values = c("Cumulative identified" = OCHRE, "Active population (upper bound)" = GREEN), name = NULL) +
    yrx() + scale_y_continuous(labels = lab_s, limits = c(0, NA), expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = "Patients (weighted)") + th()
}

# whole cohort against the stable cohort observed from 2016 to 2023; reads A$prev_year_total, A$stable_prev; writes outputs/tables/stable_fig1.csv.
f_stable <- function() {
  ov <- A$prev_year_total |> dplyr::transmute(yr, patients = wt_pts, series = "Whole cohort (affected by accrual)")
  st <- A$stable_prev |> dplyr::filter(yr <= 2023) |> dplyr::transmute(yr, patients = as.numeric(wt_pts), series = "Stable cohort (observed 2016-2023)")
  ggplot(dplyr::bind_rows(ov, st), aes(yr, patients, colour = series)) + geom_line(linewidth = 1.1) + geom_point(size = 2) +
    scale_colour_manual(values = c("Whole cohort (affected by accrual)" = AMBER, "Stable cohort (observed 2016-2023)" = OCHRE), name = NULL) +
    yrx() + scale_y_continuous(labels = lab_s, limits = c(0, NA), expand = expansion(mult = c(0, .12))) +
    guides(colour = guide_legend(nrow = 2)) + labs(x = NULL, y = "Patients served in the year (weighted)") + th()
}

# patients served per year: total (panel A) and by diagnostic group (panel B); reads A$prev_year_total, A$prev_year; writes outputs/tables/prev_fig1.csv, prev_fig2.csv.
f_prev <- function() {
  p1 <- ggplot(A$prev_year_total, aes(yr, wt_pts)) + geom_area(fill = TINT, alpha = .3) + geom_line(colour = OCHRE, linewidth = 1.1) + geom_point(colour = OCHRE, size = 2) +
    geom_text(aes(label = lab_s(wt_pts)), vjust = -0.9, size = 2.9, colour = OCHRE, fontface = "bold") +
    yrx() + scale_y_continuous(labels = lab_s, limits = c(0, NA), expand = expansion(mult = c(0, .14))) +
    labs(title = "All patients", x = NULL, y = "Patients (weighted)") + th(11)
  pg <- A$prev_year |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = GRP_LEVELS))
  p2 <- ggplot(pg, aes(yr, wt_pts, colour = grp)) + geom_line(linewidth = .9) + geom_point(size = 1.3) +
    scale_colour_manual(values = GRP_COLS, name = NULL) + yrx() + scale_y_continuous(labels = lab_s) +
    guides(colour = guide_legend(nrow = 5)) + labs(title = "By diagnostic group", x = NULL, y = "Patients (weighted)") + th(11)
  (p1 / p2) + patchwork::plot_layout(heights = c(1, 1.15)) + patchwork::plot_annotation(tag_levels = "A")
}

# new patients per year (first F-coded contact); reads A$incidence; writes outputs/tables/incidence_fig1.csv.
f_incidence <- function() {
  ggplot(A$incidence, aes(yr, wt_new)) + geom_col(fill = TEAL, width = .7) +
    geom_text(aes(label = lab_s(wt_new)), vjust = -0.5, size = 3, colour = ARC_INK, fontface = "bold") +
    yrx() + scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .12))) + labs(x = NULL, y = "New patients (weighted)") + th()
}

# diagnostic groups: patients (weighted) by most severe group, as a bar chart; reads A$strata_patient; writes outputs/tables/strata_fig1.csv.
f_strata <- function() {
  sp <- A$strata_patient |> dplyr::mutate(grp = forcats::fct_reorder(grp, weighted))
  ggplot(sp, aes(weighted, grp, fill = grp)) + geom_col(width = .72) +
    geom_text(aes(label = paste0(fmt(weighted), " (", pct_w, "%)")), hjust = -0.05, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_x_continuous(labels = lab_s, expand = expansion(mult = c(0, .2)), limits = c(0, NA)) + labs(x = "Patients (weighted)", y = NULL) + th()
}

# patients served per year by diagnostic group, stacked area; reads A$prev_year; writes outputs/tables/strata-year_fig1.csv.
f_strata_year <- function() {
  py <- A$prev_year |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = GRP_LEVELS))
  ggplot(py, aes(yr, wt_pts, fill = grp)) + geom_area(alpha = .9, colour = "white", linewidth = .2) +
    scale_fill_manual(values = GRP_COLS, name = NULL) + yrx() +
    scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .05))) + guides(fill = guide_legend(nrow = 5)) +
    labs(x = NULL, y = "Patients served in the year (weighted)") + th()
}

# number of different mental-disorder groups per patient; reads A$mental_ngroups; writes outputs/tables/ngroups_fig1.csv.
f_ngroups <- function() {
  ng <- A$mental_ngroups |> dplyr::mutate(groups = factor(ifelse(ng >= 4, "4+", as.character(ng)), levels = c("1", "2", "3", "4+")), pct = round(100 * wt / sum(wt), 1))
  ggplot(ng, aes(groups, pct, fill = groups)) + geom_col(width = .68) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -0.4, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = c("1" = GREY, "2" = TEAL, "3" = AMBER, "4+" = RED), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + labs(x = "Number of different mental-disorder groups recorded", y = "% of patients") + th()
}

# co-occurrence of mental-disorder groups: share of patients with the row group who also have the column group; reads A$mental_mix; writes outputs/tables/heatmap_fig1.csv.
f_heatmap <- function() {
  mmh <- mix_data()
  ggplot(mmh, aes(col_group, row_group, fill = ifelse(diag, NA, pct))) + geom_tile(colour = "white", linewidth = .6) +
    geom_text(aes(label = lab), size = 3, colour = ifelse(mmh$pct > 25 & !mmh$diag, "white", ARC_INK), fontface = "bold") +
    scale_fill_gradientn(colours = arc_palette("MNT", "seq")[1:7], na.value = "#f1f5f9", name = "% of row\nwith column") +
    labs(x = "Also recorded (column)", y = "Patients with (row)") + th(10) + theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
}

# age-sex pyramid of patients (weighted); reads pt; writes outputs/tables/pyramid_fig1.csv.
f_pyramid <- function() {
  ageband <- pt |> dplyr::filter(!is.na(age), sex_lab %in% c("Male", "Female")) |>
    dplyr::mutate(band = cut(age, c(-Inf, 4, 9, 14, 19, 24, 29, 34, 39, 44, 49, 54, 59, 64, 69, 74, 79, Inf),
      labels = c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+"))) |>
    dplyr::count(band, sex_lab, wt = w, name = "patients") |> dplyr::mutate(signed = ifelse(sex_lab == "Male", -patients, patients))
  ggplot(ageband, aes(signed, band, fill = sex_lab)) + geom_col(width = .82) +
    scale_x_continuous(labels = function(x) lab_s(abs(x))) + scale_fill_manual(values = c("Male" = NAVY, "Female" = OCHRE), name = NULL) +
    labs(x = "Patients (weighted; males left, females right)", y = "Age group (years)") + th()
}

# served rate per 100,000 JKN members by island; reads A$served_rate_island; writes outputs/tables/geo-island_fig1.csv.
f_geo_island <- function() {
  isl <- A$served_rate_island |> dplyr::filter(island != "Unknown") |> dplyr::mutate(island = forcats::fct_reorder(island, rate_per100k))
  ggplot(isl, aes(rate_per100k, island)) + geom_col(fill = OCHRE, width = .7) +
    geom_text(aes(label = scales::comma(rate_per100k)), hjust = -0.1, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(labels = scales::comma, expand = expansion(mult = c(0, .15))) + labs(x = "Patients ever served per 100,000 JKN members", y = NULL) + th()
}

# visits per year by level of care; reads A$util_year; writes outputs/tables/util_fig1.csv.
f_util <- function() {
  uy <- A$util_year |> dplyr::mutate(level = factor(level, levels = names(LVL_COLS)), visits = wt_visits)
  ggplot(uy, aes(yr, visits, fill = level)) + geom_area(alpha = .9, colour = "white", linewidth = .2) +
    scale_fill_manual(values = LVL_COLS, name = NULL) + yrx() + scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .05))) +
    guides(fill = guide_legend(nrow = 2)) + labs(x = NULL, y = "Visits (weighted)") + th()
}

# primary-care visits by diagnostic group, total (panel A) and per year (panel B); reads A$fktp_dx, A$fktp_dx_year; writes outputs/tables/fktp_fig1.csv, fktp_fig2.csv.
f_fktp <- function() {
  fd <- A$fktp_dx |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = forcats::fct_reorder(grp, wt))
  p1 <- ggplot(fd, aes(wt, grp, fill = grp)) + geom_col(width = .72) +
    geom_text(aes(label = lab_s(wt)), hjust = -0.05, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = GRP_COLS, guide = "none") + scale_x_continuous(labels = lab_s, expand = expansion(mult = c(0, .16))) +
    labs(title = "All years", x = "Primary-care visits (weighted)", y = NULL) + th(11)
  fdy <- A$fktp_dx_year |> dplyr::filter(!is.na(grp)) |> dplyr::mutate(grp = factor(grp, levels = GRP_LEVELS))
  p2 <- ggplot(fdy, aes(yr, wt, fill = grp)) + geom_area(alpha = .9, colour = "white", linewidth = .2) +
    scale_fill_manual(values = GRP_COLS, name = NULL) + yrx() + scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .05))) +
    guides(fill = guide_legend(nrow = 5)) + labs(title = "By year", x = NULL, y = "Primary-care visits (weighted)") + th(11)
  (patchwork::free(p1) / p2) + patchwork::plot_layout(heights = c(1, 1.15)) + patchwork::plot_annotation(tag_levels = "A")
}

# hospital visits by type of hospital, per year; reads A$care_setting_year; writes outputs/tables/setting_fig1.csv.
f_setting <- function() {
  lv <- c("General hospital", "Psychiatric hospital (RSJ)", "Other specialist hospital", "Clinic", "Other")
  cs <- A$care_setting_year |> dplyr::mutate(setting = factor(setting, levels = lv), visits = wt)
  ggplot(cs, aes(yr, visits, fill = setting)) + geom_area(alpha = .9, colour = "white", linewidth = .2) +
    scale_fill_manual(values = c("General hospital" = TINT, "Psychiatric hospital (RSJ)" = OCHRE, "Other specialist hospital" = TEAL, "Clinic" = AMBER, "Other" = GREY), name = NULL) +
    yrx() + scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .05))) + guides(fill = guide_legend(nrow = 2)) +
    labs(x = NULL, y = "Hospital visits (weighted)") + th()
}

# share of hospital visits that came with a primary-care referral, 2018 to 2023; reads A$referral_rate_year; writes outputs/tables/refrate_fig1.csv.
f_refrate <- function() {
  rr <- A$referral_rate_year |> dplyr::filter(yr >= 2018, yr <= 2023)
  ggplot(rr, aes(yr, pct_via_fktp)) + geom_col(fill = TEAL, width = .6) +
    geom_text(aes(label = paste0(pct_via_fktp, "%")), vjust = -0.4, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(breaks = 2018:2023, labels = function(x) paste0("'", substr(x, 3, 4))) + scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, .1))) +
    labs(x = NULL, y = "% of hospital visits referred from primary care") + th()
}

# reach of the referral of inpatient episodes; reads A$referral_geo; writes outputs/tables/refgeo_fig1.csv.
f_refgeo <- function() {
  rg <- A$referral_geo
  rgd <- tibble::tibble(reach = c("Same district", "Other district, same province", "Other province"), episodes = c(rg$same_kab, rg$cross_kab, rg$cross_prov)) |>
    dplyr::mutate(pct = round(100 * episodes / sum(episodes), 1))
  ggplot(rgd, aes(reorder(reach, episodes), pct, fill = reach)) + geom_col(width = .6) + coord_flip() +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.1, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = c("Same district" = OCHRE, "Other district, same province" = AMBER, "Other province" = RED), guide = "none") +
    scale_y_continuous(limits = c(0, 110), expand = c(0, 0)) + labs(x = NULL, y = "% of referred inpatient episodes") + th()
}

# provinces where the fewest members are registered with a facility in their own district; reads A$geo_prov, A$mf_geo_prov; writes outputs/tables/mfprov_fig1.csv.
f_mfprov <- function() {
  provref <- A$geo_prov |> dplyr::select(prov, prov_name, island) |> dplyr::distinct()
  mfp <- A$mf_geo_prov |> dplyr::left_join(provref, by = "prov") |> dplyr::filter(!is.na(prov_name)) |> dplyr::arrange(pct_same_kab) |> head(12) |>
    dplyr::mutate(prov_name = forcats::fct_reorder(prov_name, -pct_same_kab))
  ggplot(mfp, aes(pct_same_kab, prov_name)) + geom_col(fill = TEAL, width = .7) +
    geom_text(aes(label = paste0(pct_same_kab, "%")), hjust = -0.1, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(limits = c(0, 108), expand = c(0, 0)) + labs(x = "% of members registered with a facility in their own district", y = NULL) + th()
}

# follow-up after hospital discharge within 7 and 30 days by diagnostic group; reads A$fuh, A$fuh_overall; writes outputs/tables/fuh_fig1.csv.
f_fuh <- function() {
  fuh <- A$fuh |> dplyr::filter(!is.na(grp), n_disc >= 30) |> dplyr::mutate(grp = as.character(grp)) |>
    tidyr::pivot_longer(c(fuh7_pct, fuh30_pct), names_to = "window", values_to = "pct") |>
    dplyr::mutate(window = dplyr::recode(window, fuh7_pct = "Within 7 days", fuh30_pct = "Within 30 days"), grp = forcats::fct_reorder(grp, pct))
  ggplot(fuh, aes(pct, grp, fill = window)) + geom_col(position = "dodge", width = .7) +
    geom_text(aes(label = paste0(pct, "%")), position = position_dodge(width = .7), hjust = -0.1, size = 2.9, colour = ARC_INK) +
    scale_fill_manual(values = c("Within 7 days" = AMBER, "Within 30 days" = OCHRE), name = NULL) +
    scale_x_continuous(limits = c(0, 100), expand = expansion(mult = c(0, .1))) + labs(x = "% of discharges with an outpatient contact", y = NULL) + th()
}

# follow-up within 30 days per year; reads A$fuh_year; writes outputs/tables/fuh-year_fig1.csv.
f_fuh_year <- function() {
  fy <- A$fuh_year |> dplyr::filter(n_disc >= 20)
  ggplot(fy, aes(yr, fuh30)) + geom_line(colour = OCHRE, linewidth = 1.1) + geom_point(colour = OCHRE, size = 2) +
    geom_text(aes(label = paste0(fuh30, "%")), vjust = -0.8, size = 3, colour = ARC_INK, fontface = "bold") +
    yrx() + scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, .1))) + labs(x = NULL, y = "% of discharges with contact within 30 days") + th()
}

# readmission within 90 days by follow-up status; reads A$fuh_readmit; writes outputs/tables/fuh-readmit_fig1.csv.
f_fuh_readmit <- function() {
  fr <- A$fuh_readmit
  ggplot(fr, aes(reorder(grp, readmit90_pct), readmit90_pct, fill = grp)) + geom_col(width = .6) + coord_flip() +
    geom_text(aes(label = paste0(readmit90_pct, "%  (n=", scales::comma(n_disc), ")")), hjust = -0.05, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = c("Follow-up within 30 days" = GREEN, "No follow-up" = RED), guide = "none") +
    scale_y_continuous(limits = c(0, max(fr$readmit90_pct) * 1.35), expand = expansion(mult = c(0, .02))) + labs(x = NULL, y = "Psychiatric readmission within 90 days (%)") + th()
}

# physical conditions recorded in the hospital claims of the patients: share of patients (panel A) and number of conditions (panel B); reads A$comorbid, A$comorbid_count; writes outputs/tables/comorbid_fig1.csv, comorbid_fig2.csv.
f_comorbid <- function() {
  co <- A$comorbid |> dplyr::mutate(komorbid = forcats::fct_reorder(komorbid, pct))
  p1 <- ggplot(co, aes(pct, komorbid)) + geom_col(fill = RED, width = .68) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.15, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(limits = c(0, max(co$pct) * 1.18), expand = expansion(mult = c(0, .02))) +
    labs(title = "Condition recorded", x = "% of patients with a hospital claim", y = NULL) + th(11)
  cc <- A$comorbid_count
  p2 <- ggplot(cc, aes(n_komorbid, pct, fill = n_komorbid)) + geom_col(width = .7) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -0.4, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = c("0" = GREY, "1" = TEAL, "2" = AMBER, "3+" = RED), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + labs(title = "Number of conditions per patient", x = "Number of physical conditions", y = "% of patients") + th(11)
  (patchwork::free(p1) / p2) + patchwork::plot_layout(heights = c(1.2, 1)) + patchwork::plot_annotation(tag_levels = "A")
}

# deaths in hospital per year (weighted); reads A$mort_inhosp; writes outputs/tables/mort_fig1.csv.
f_mort <- function() {
  ggplot(A$mort_inhosp, aes(yr, wt_deaths)) + geom_col(fill = GREY, width = .7) +
    geom_text(aes(label = fmt(wt_deaths)), vjust = -0.5, size = 3, colour = ARC_INK) +
    scale_x_continuous(breaks = c(2015, 2023, 2024), labels = function(x) paste0("'", substr(x, 3, 4))) +
    scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .12))) + labs(x = NULL, y = "Deaths in hospital (weighted)") + th()
}

# mental-health and physical-health hospital visits of the same patients, per year; reads A$mental_vs_physical_year; writes outputs/tables/mvp_fig1.csv.
f_mvp <- function() {
  mvp <- A$mental_vs_physical_year |> tidyr::pivot_longer(c(wt_mental, wt_physical), names_to = "kind", values_to = "visits") |>
    dplyr::mutate(kind = dplyr::recode(kind, wt_mental = "Mental-health visits", wt_physical = "Physical (non-mental) visits"))
  ggplot(mvp, aes(yr, visits, fill = kind)) + geom_area(alpha = .9, colour = "white", linewidth = .2) +
    scale_fill_manual(values = c("Mental-health visits" = OCHRE, "Physical (non-mental) visits" = RED), name = NULL) +
    yrx() + scale_y_continuous(labels = lab_s, expand = expansion(mult = c(0, .05))) + guides(fill = guide_legend(nrow = 1)) +
    labs(x = NULL, y = "Hospital visits (weighted)") + th()
}

# physical-health visits by ICD-10 chapter of the primary diagnosis; reads A$phys_chapter; writes outputs/tables/physchapter_fig1.csv.
f_physchapter <- function() {
  pc <- A$phys_chapter |> dplyr::filter(chap != "Other") |> dplyr::mutate(chap = forcats::fct_reorder(chap, wt))
  ggplot(pc, aes(wt, chap, fill = chap)) + geom_col(width = .72) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.1, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = colorRampPalette(c(OCHRE, TEAL, AMBER))(nrow(pc)), guide = "none") +
    scale_x_continuous(labels = lab_s, expand = expansion(mult = c(0, .12))) + labs(x = "Physical-health visits (weighted)", y = NULL) + th()
}

# hospital claim cost per year (verified amount); reads A$cost_year; writes outputs/tables/cost-trend_fig1.csv.
f_cost_trend <- function() {
  ggplot(A$cost_year, aes(yr, total_bil_idr)) + geom_col(fill = OCHRE, width = .7) +
    geom_text(aes(label = f(total_bil_idr, 0)), vjust = -0.5, size = 3, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4))) +
    scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, .12))) + labs(x = NULL, y = "Verified amount (IDR billion)") + th()
}

# visits per patient by island; reads A$equity_island; writes outputs/tables/eq-island_fig1.csv.
f_eq_island <- function() {
  ei <- A$equity_island |> dplyr::filter(island != "Unknown") |> dplyr::mutate(island = forcats::fct_reorder(island, mean_visits))
  ggplot(ei, aes(mean_visits, island)) + geom_col(fill = TEAL, width = .7) +
    geom_text(aes(label = round(mean_visits, 1)), hjust = -0.2, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_x_continuous(expand = expansion(mult = c(0, .12))) + labs(x = "Mean visits per patient (truncated to whole numbers, see Methods)", y = NULL) + th()
}

# representation index of patients against the general JKN population, by sex, age, segment and island; reads A$repr_index; writes outputs/tables/repr_fig1.csv.
f_repr <- function() {
  ri <- A$repr_index |> dplyr::filter(char %in% c("Sex", "Age group", "Membership segment", "Island")) |> dplyr::arrange(repr) |>
    dplyr::mutate(level = factor(level, levels = unique(level)), char = factor(char, levels = c("Sex", "Age group", "Membership segment", "Island")))
  ggplot(ri, aes(repr, level, fill = repr >= 1)) + geom_col(width = .7) + geom_vline(xintercept = 1, linetype = "dashed", colour = GREY) +
    geom_text(aes(label = sprintf("%.2f", repr), hjust = ifelse(repr >= 1, -0.2, 1.2)), size = 3, colour = ARC_INK) +
    facet_wrap(~char, scales = "free_y", ncol = 2) + scale_fill_manual(values = c(`TRUE` = OCHRE, `FALSE` = RED), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(.14, .14))) + labs(x = "Representation index (patients / general JKN population)", y = NULL) + th(10)
}

# patients ever served per 100,000 JKN members by province; reads A$served_rate_prov; writes outputs/tables/rate-prov_fig1.csv.
f_rate_prov <- function() {
  sr <- A$served_rate_prov |> dplyr::filter(prov_name != "Unknown") |> dplyr::mutate(prov_name = forcats::fct_reorder(prov_name, rate_per100k))
  ggplot(sr, aes(rate_per100k, prov_name, fill = island)) + geom_col(width = .74) +
    geom_text(aes(label = scales::comma(rate_per100k)), hjust = -0.1, size = 2.8, colour = ARC_INK) +
    scale_fill_manual(values = ISLAND_COLS, name = NULL) + scale_x_continuous(labels = scales::comma, expand = expansion(mult = c(0, .13))) +
    guides(fill = guide_legend(nrow = 2)) + labs(x = "Patients ever served per 100,000 JKN members", y = NULL) + th(10)
}

# patients ever served per 1,000 members by membership segment; reads A$ses_gradient; writes outputs/tables/ses_fig1.csv.
f_ses <- function() {
  sg <- A$ses_gradient |> dplyr::mutate(segmen = factor(segmen, levels = segmen[order(rate_per1000)]))
  ggplot(sg, aes(rate_per1000, segmen, fill = pbi)) + geom_col(width = .66) +
    geom_text(aes(label = rate_per1000), hjust = -0.15, size = 3.2, colour = ARC_INK, fontface = "bold") +
    scale_fill_manual(values = c("PBI (subsidised)" = RED, "Non-PBI" = OCHRE), name = NULL) + scale_x_continuous(expand = expansion(mult = c(0, .12))) +
    labs(x = "Patients ever served per 1,000 members of the segment", y = NULL) + th()
}
