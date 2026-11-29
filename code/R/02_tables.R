# 02_tables.R  Every number the report shows, as one list `A`
# Reads:  the list from clean_all() (R/01_clean.R): fk, mh, pt, memb, genm, member and reguler tables
# Makes:  make_tables(cl) returns A, a list of data frames with the same names the old engine bundle had; the report
#         draws from it. Weights are PSTV15 ("weighted" = national projection of JKN members); "raw" = sample counts.
# Rounding follows the old engine: where PostgreSQL rounded a numeric value (round_half_up) the same here, where the
# engine rounded in R (round) the same here. Each section is the SQL statement of the old engine rewritten in R.

# progress line with the elapsed minutes (the whole build takes a while; the messages show where it is)
.t0 <- Sys.time()
tick <- function(label) message(sprintf("[%5.1f min] %s", as.numeric(difftime(Sys.time(), .t0, units = "mins")), label))

make_tables <- function(cl, strict_flow = TRUE) {
  .t0 <<- Sys.time()
  DT <- data.table::data.table
  fk <- cl$fk; mh <- cl$mh; pt <- cl$pt; memb <- cl$memb; genm <- cl$genm
  fk_all <- cl$fk_all
  cf <- cl$cost_field
  q50 <- function(x) stats::quantile(x, 0.5, type = 7, names = FALSE)      # percentile_cont(0.5)
  q25 <- function(x) stats::quantile(x, 0.25, type = 7, names = FALSE)
  q75 <- function(x) stats::quantile(x, 0.75, type = 7, names = FALSE)
  A <- list()
  rk <- function(df) { df <- as.data.frame(df); rownames(df) <- NULL; df }

  # --- LAYER 0: cohort flow -------------------------------------------------------------------------------------
  tick("LAYER 0: cohort flow")
  A$meta <- list(built = as.character(Sys.time()), source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema mental (Nesting/Mental RDS), read from the Dataverse files",
    case_def = "Kunjungan jiwa = F00-F99 di diagnosis masuk/primer/sekunder (FKL15A/17A/16/18/SDX) ATAU poli jiwa (FKL11) ; FKTP: FKP15. Definisi diperluas (Edisi 3).",
    years = "2015–2024 (2025 spillover excluded; 2023 retained - complete for mental cohort)",
    weight = "PSTV15 (national projection)", rank_lab = RANK_LAB, mh_rows = nrow(mh), mh_pids = data.table::uniqueN(mh$pid),
    cost_field = cf)
  A$cohort_flow <- data.frame(
    member_cohort = data.table::uniqueN(cl$m_member$PSTV01),
    any_fkrtl_claim = data.table::uniqueN(fk_all$PSTV01),
    fkrtl_fcode_pts = data.table::uniqueN(mh[src == "FKRTL"]$pid),
    fktp_fcode_pts = data.table::uniqueN(mh[src == "FKTP"]$pid),
    analytic_cohort = nrow(pt))
  got <- as.numeric(unlist(A$cohort_flow[1, ])); want <- c(136769, 115531, 102812, 92643, 122372)
  if (strict_flow && !identical(got, want) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
    stop("Cohort flow ", paste(got, collapse = " / "), " differs from the published edition ", paste(want, collapse = " / "),
         ". Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

  # --- patient backbone -----------------------------------------------------------------------------------------
  tick("patient backbone")
  A$pt <- pt
  A$strata_patient <- pt |> dplyr::count(grp, wt = w, name = "weighted") |>
    dplyr::left_join(dplyr::count(pt, grp, name = "raw"), by = "grp") |>
    dplyr::mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> dplyr::arrange(dplyr::desc(weighted))

  # --- mental-mental diagnostic mix (co-occurrence of F-groups per patient) -----------------------------------
  tick("mental-mental diagnostic mix (co-occurrence of F-groups per patient)")
  pw <- mh[, .(w = max(w)), by = pid]
  pg <- unique(mh[!is.na(grank), .(pid, grank)])
  prs <- merge(pg, pg, by = "pid", allow.cartesian = TRUE, suffixes = c("1", "2"))
  prs <- merge(prs, pw, by = "pid")
  mix <- prs[, .(raw = .N, wt = round_half_up(sum(w))), by = .(g1 = grank1, g2 = grank2)][order(g1, g2)]
  A$mental_mix <- rk(mix) |> dplyr::mutate(g1lab = factor(glab(g1), levels = RANK_LAB), g2lab = factor(glab(g2), levels = RANK_LAB))
  ng <- mh[!is.na(grank), .(ng = data.table::uniqueN(grank), w = max(w)), by = pid]
  A$mental_ngroups <- rk(ng[, .(raw = .N, wt = round_half_up(sum(w))), by = .(ng = pmin(ng, 4L))][order(ng)])

  # --- PILLAR 1 prevalence / incidence / geography -------------------------------------------------------------
  tick("PILLAR 1 prevalence / incidence / geography")
  vr <- mh[, .(w = max(w), grank = min(grank)), by = .(pid, yr)]
  A$prev_year <- rk(vr[, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = .(yr, grank)][order(yr, grank)]) |>
    dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$prev_year_total <- A$prev_year |> dplyr::group_by(yr) |>
    dplyr::summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
  A$incidence <- pt |> dplyr::filter(first_yr >= 2016) |> dplyr::count(first_yr, wt = w, name = "wt_new") |>
    dplyr::left_join(dplyr::count(dplyr::filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |>
    dplyr::rename(yr = first_yr)
  prov_lu <- PROV_LU
  A$geo_prov <- pt |> dplyr::count(prov, wt = w, name = "wt_pts") |> dplyr::left_join(dplyr::count(pt, prov, name = "raw_pts"), by = "prov") |>
    dplyr::left_join(prov_lu, by = "prov") |> dplyr::mutate(prov_name = dplyr::coalesce(prov_name, "Tidak diketahui"),
    island = dplyr::coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> dplyr::arrange(dplyr::desc(wt_pts))
  A$geo_island <- A$geo_prov |> dplyr::group_by(island) |>
    dplyr::summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
    dplyr::mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> dplyr::arrange(dplyr::desc(wt_pts))

  # --- PILLAR 2 utilisation / length of stay ---------------------------------------------------------------------
  tick("PILLAR 2 utilisation / length of stay")
  A$util_year <- rk(mh[, .(raw_visits = .N, wt_visits = round_half_up(sum(w))), by = .(yr, lvl)][order(yr, lvl)]) |>
    dplyr::mutate(level = dplyr::recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
  A$visit_rate <- pt |> dplyr::group_by(grp) |>
    dplyr::summarise(n_pts = dplyr::n(), mean_fktp = round(mean_cut(n_fktp), 1), mean_rjtl = round(mean_cut(n_rjtl), 1),
      mean_ritl = round(mean_cut(n_ritl), 2), mean_total = round(mean_cut(visits_total), 1),
      pct_ever_inp = round(100 * mean(any_inp), 1), .groups = "drop") |> dplyr::arrange(dplyr::desc(n_pts))
  inp <- mh[lvl == "fkrtl_inp" & psy_strict & !is.na(dis) & !is.na(d)][, los := as.integer(dis - d)][los >= 0 & los <= 365]
  los_stats <- function(x) x[, .(n_inp = .N, mean_los = round_half_up(mean(los), 1), median_los = q50(los), q1 = q25(los), q3 = q75(los))]
  A$los <- rk(inp[, los_stats(.SD), by = grank][order(grank)]) |> dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))

  # --- PILLAR 3 follow-up after discharge, gaps between visits -------------------------------------------------------
  tick("PILLAR 3 follow-up after discharge, gaps between visits")
  disc <- mh[lvl == "fkrtl_inp" & psy_strict & !is.na(dis), .(pid, w, dis, grank, seg, yr)]
  out_v <- mh[lvl %in% c("fktp", "fkrtl_out") & psy_strict & !is.na(d), .(pid, d)]          # follow-up candidates
  inp_v <- mh[lvl == "fkrtl_inp" & psy_strict & !is.na(d), .(pid, d)]                       # readmission candidates
  # TRUE when the patient has a candidate visit after the discharge date and up to `days` days later
  has_later <- function(cand, base, days) {
    b <- data.table::copy(base[, .(pid, dis)]); b[, lim := dis + days]
    cand[b, on = .(pid, d > dis, d <= lim), .N, by = .EACHI]$N > 0
  }
  disc[, `:=`(f7 = has_later(out_v, disc, 7), f30 = has_later(out_v, disc, 30))]
  A$fuh <- rk(disc[, .(n_disc = .N, fuh7_pct = round_half_up(100 * sum(f7) / .N, 1), fuh30_pct = round_half_up(100 * sum(f30) / .N, 1)), by = grank][order(grank)]) |>
    dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$fuh_overall <- data.frame(n_disc = nrow(disc), fuh7 = round_half_up(100 * sum(disc$f7) / nrow(disc), 1),
                              fuh30 = round_half_up(100 * sum(disc$f30) / nrow(disc), 1))
  g <- mh[lvl %in% c("fktp", "fkrtl_out") & !is.na(d), .(pid, d)]
  data.table::setorder(g, pid, d)
  g[, gap := as.integer(d - data.table::shift(d)), by = pid]
  g <- g[!is.na(gap)]
  A$gaps <- data.frame(n_gaps = nrow(g), median_gap = round(q50(g$gap)), pct_gap_gt180 = round_half_up(100 * sum(g$gap > 180) / nrow(g), 1))

  # --- PILLAR 4 readmission / physical comorbidity / mortality -------------------------------------------------------
  tick("PILLAR 4 readmission / physical comorbidity / mortality")
  ri <- mh[lvl == "fkrtl_inp" & psy_strict & !is.na(d) & !is.na(dis), .(pid, dis)]
  ri[, `:=`(r30 = has_later(inp_v, ri, 30), r90 = has_later(inp_v, ri, 90))]
  A$readmit <- data.frame(n_disc = nrow(ri), readmit30_pct = round_half_up(100 * sum(ri$r30) / nrow(ri), 1),
                          readmit90_pct = round_half_up(100 * sum(ri$r90) / nrow(ri), 1))
  N_MENTAL <- nrow(pt); A$n_mental_pts <- N_MENTAL
  # D8: hospital claims 2015-2024 of the cohort patients; conditions looked up in FKL15A (case-sensitive, as the SQL was)
  COMORB <- data.frame(rx = c("E1[0-4]", "I1[0-5]", "I2[0-5]", "I6", "J", "A1[5-9]", "N1[7-9]"),
    komorbid = c("Diabetes (E10–14)", "Hipertensi (I10–15)", "Penyakit Jantung Iskemik (I20–25)", "Stroke (I60–69)",
                 "Penyakit Pernapasan (J)", "Tuberkulosis (A15–19)", "Gangguan Ginjal (N17–19)"), stringsAsFactors = FALSE)
  fkc <- fk[PSTV01 %in% pt$pid, .(pid = PSTV01, dx = FKL15A)]
  hit <- vapply(COMORB$rx, function(r) grepl(paste0("^", r), fkc$dx, perl = TRUE), logical(nrow(fkc)))   # NA is FALSE: no diagnosis, no condition
  pat <- rowsum(hit * 1L, fkc$pid) > 0                                                                     # patient by condition
  A$comorbid_n_scanned <- nrow(pat)
  n_per <- as.numeric(colSums(pat))
  A$comorbid <- dplyr::tibble(komorbid = COMORB$komorbid, n_pts = n_per, pct = round(100 * n_per / A$comorbid_n_scanned, 1)) |>
    dplyr::arrange(dplyr::desc(n_pts))
  ncc <- rowSums(pat); bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  nn <- vapply(c("0", "1", "2", "3+"), function(b) sum(bin == b), numeric(1))
  A$comorbid_count <- data.frame(n_komorbid = c("0", "1", "2", "3+"), n_pts = unname(nn), pct = round(100 * unname(nn) / sum(nn), 1))
  # internal checks: k conditions need at least k condition records; the count table covers the scanned patients
  km <- c(0, 1, 2, 3)
  if (sum(km * nn) > sum(n_per)) stop("Impossible comorbidity counts: more condition records implied by the count table than recorded per condition.")
  if (sum(nn) != A$comorbid_n_scanned) stop("The comorbidity count table and the per-condition table do not cover the same patients.")
  A$mort_pstv18 <- pt |> dplyr::filter(!is.na(dyear)) |> dplyr::count(dyear, wt = w, name = "wt_deaths") |>
    dplyr::left_join(dplyr::count(dplyr::filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
  A$mort_inhosp <- rk(mh[src == "FKRTL" & fkl14 %in% 3, .(raw_deaths = .N, wt_deaths = round_half_up(sum(w))), by = yr][order(yr)])
  A$mort_overall <- list(n_pts = N_MENTAL, deaths_pstv18 = sum(!is.na(pt$dyear)),
    deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])), crude_pct = round(100 * sum(!is.na(pt$dyear)) / N_MENTAL, 2))
  A$selfharm <- sum((rx(fk_all$FKL16, "^X[67]|^X8[0-4]") | rx(fk_all$FKL18, "^X[67]|^X8[0-4]") | rx(fk_all$FKL15A, "^X")) %in% TRUE)

  # --- PILLAR 5 cost (verified amount, D7) ---------------------------------------------------------------------------
  tick("PILLAR 5 cost (verified amount, D7)")
  cs <- mh[src == "FKRTL" & !is.na(cost)]
  A$cost_year <- rk(cs[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w) / 1e9, 1), mean_cost = round_half_up(mean(cost)),
                           median_cost = q50(cost)), by = yr][order(yr)])
  A$cost_group <- rk(cs[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w) / 1e9, 2), mean_cost = round_half_up(mean(cost)),
                            median_cost = q50(cost)), by = .(grank, setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap", "Rawat Jalan"))][order(grank, setting)]) |>
    dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))
  pc <- pt |> dplyr::filter(!is.na(total_cost) & total_cost > 0) |> dplyr::arrange(dplyr::desc(total_cost)) |>
    dplyr::mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
  A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)

  # --- EQUITY -----------------------------------------------------------------------------------------------------
  tick("EQUITY")
  A$equity_segment <- pt |> dplyr::group_by(pbi) |>
    dplyr::summarise(n_pts = dplyr::n(), wt_pts = round(sum(w)), mean_visits = round(mean_cut(visits_total), 1),
      pct_inp = round(100 * mean(any_inp), 1), median_cost = round(median(total_cost, na.rm = TRUE)), .groups = "drop")
  A$equity_segment_detail <- pt |> dplyr::group_by(seg_lab) |>
    dplyr::summarise(n_pts = dplyr::n(), wt_pts = round(sum(w)), mean_visits = round(mean_cut(visits_total), 1),
      pct_inp = round(100 * mean(any_inp), 1), .groups = "drop") |> dplyr::arrange(dplyr::desc(wt_pts))
  pt$island <- dplyr::coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
  A$equity_island <- pt |> dplyr::group_by(island) |>
    dplyr::summarise(n_pts = dplyr::n(), wt_pts = round(sum(w)), mean_visits = round(mean_cut(visits_total), 1),
      pct_inp = round(100 * mean(any_inp), 1), .groups = "drop") |> dplyr::arrange(dplyr::desc(wt_pts))
  A$pt <- dplyr::mutate(pt, pid = format(pid, scientific = FALSE, trim = TRUE))   # the bundle holds the patient number as text

  # --- EDITION 2: facility and setting ---------------------------------------------------------------------------------
  tick("EDITION 2: facility and setting")
  kelas_rs <- function(h) data.table::fcase(h %in% c(1, 5, 9), "RS Kelas A", h %in% c(2, 6, 10), "RS Kelas B",
    h %in% c(3, 7, 11), "RS Kelas C", h %in% c(4, 8, 12), "RS Kelas D", h %in% 18, "RS Khusus Jiwa (RSJ)", h %in% 25, "Klinik",
    h %in% c(13, 14, 15, 16, 17, 19, 20, 21, 22, 23, 24, 26), "RS Khusus Lain", default = "Lainnya/Missing")
  A$los_class <- rk(inp[, kelas_rs := kelas_rs(htype)][, los_stats(.SD), by = kelas_rs][order(-n_inp)])
  A$care_setting_year <- rk(mh[src == "FKRTL", .(raw = .N, wt = round_half_up(sum(w))), by = .(yr, htype)]) |>
    dplyr::mutate(setting = dplyr::case_when(htype == 18 ~ "RS Khusus Jiwa (RSJ)", htype == 25 ~ "Klinik",
      htype %in% c(1:12) ~ "RS Umum", htype %in% c(13:17, 19:24, 26) ~ "RS Khusus Lain", TRUE ~ "Lainnya")) |>
    dplyr::group_by(yr, setting) |> dplyr::summarise(raw = sum(raw), wt = sum(wt), .groups = "drop")
  A$care_setting_total <- A$care_setting_year |> dplyr::group_by(setting) |>
    dplyr::summarise(wt = sum(wt), .groups = "drop") |> dplyr::mutate(pct = round(100 * wt / sum(wt), 1)) |> dplyr::arrange(dplyr::desc(wt))
  A$rsj_island <- rk(mh[src == "FKRTL", .(rsj = sum(htype %in% 18), tot = .N), by = prov][order(prov)])
  A$emergency_year <- rk(mh[src == "FKRTL", .(raw_igd = sum(poli %in% c(7, 14)), tot_fkrtl = .N,
                                                wt_igd = round_half_up(sum(w[poli %in% c(7, 14)]))), by = yr][order(yr)]) |>
    dplyr::mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))
  A$psych_poli <- data.frame(psy = sum(mh[src == "FKRTL" & !is.na(poli)]$poli %in% c(17, 28, 37, 38, 40)), tot = sum(mh$src == "FKRTL" & !is.na(mh$poli)))
  A$ownership <- rk(mh[src == "FKRTL", .(raw = .N, wt = round_half_up(sum(w))),
                       by = .(owner = data.table::fcase(own %in% 9, "Swasta", own %in% 1:8, "Publik", default = "Lainnya"))][order(-wt)])
  cbg <- mh[src == "FKRTL" & !is.na(cbg) & cbg != ""]
  A$cbg_top <- rk(cbg[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w, na.rm = TRUE) / 1e9, 2),
                          mean_cost = round_half_up(mean(cost, na.rm = TRUE))), by = cbg][order(-n_claims)][1:15])
  disc[, `:=`(had_fuh = f30)]
  A$fuh_year <- rk(disc[, .(n_disc = .N, fuh30 = round_half_up(100 * sum(f30) / .N, 1)), by = yr][order(yr)])
  A$fuh_segment <- rk(disc[, .(n_disc = .N, fuh30 = round_half_up(100 * sum(f30) / .N, 1)),
                           by = .(segmen = data.table::fcase(seg %in% c(2, 3), "PBI (Disubsidi)", seg %in% c(1, 4, 5), "Non-PBI", default = "Missing"))][order(-n_disc)])
  r90 <- has_later(inp_v, disc, 90)
  A$fuh_readmit <- rk(disc[, .(r90 = r90, grp = ifelse(f30, "Ada follow-up 30 hari", "Tanpa follow-up"))][, .(n_disc = .N,
                           readmit90_pct = round_half_up(100 * sum(r90) / .N, 1)), by = grp][order(grp, method = "radix")])

  # --- stable continuously observed sub-cohort, districts, mortality by group -------------------------------------------
  tick("stable continuously observed sub-cohort, districts, mortality by group")
  fl <- mh[, .(fy = min(yr), ly = max(yr)), by = pid]
  st <- fl[fy <= 2016 & ly >= 2023]
  A$stable_prev <- rk(mh[pid %in% st$pid][, .(w = max(w)), by = .(pid, yr)][, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = yr][order(yr)])
  A$stable_n <- nrow(st)
  A$district_prev <- pt |> dplyr::filter(!is.na(kab)) |> dplyr::count(kab, wt = w, name = "wt_pts") |>
    dplyr::left_join(dplyr::count(dplyr::filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> dplyr::arrange(dplyr::desc(wt_pts))
  A$mort_group <- pt |> dplyr::filter(!is.na(dyear)) |> dplyr::count(grp, wt = w, name = "wt_deaths") |>
    dplyr::left_join(pt |> dplyr::count(grp, wt = w, name = "wt_total"), by = "grp") |>
    dplyr::mutate(grp = as.character(grp), mort_per1k = round(1000 * wt_deaths / wt_total, 1)) |> dplyr::arrange(dplyr::desc(mort_per1k))

  # --- EDITION 3: visit typology and physical burden -----------------------------------------------------------------------
  tick("EDITION 3: visit typology and physical burden")
  hv <- mh[src == "FKRTL" & !is.na(vtype)]
  A$visit_typology <- rk(hv[, .(raw = .N, wt = round_half_up(sum(w))), by = vtype][order(-wt)])
  A$visit_typology_year <- rk(hv[, .(raw = .N, wt = round_half_up(sum(w))), by = .(yr, vtype)][order(yr)])
  A$intensity_year <- rk(mh[src == "FKRTL", .(pct_aktif = round_half_up(100 * sum(grepl("^Mental: terapi aktif", vtype)) / .N, 1),
                                               pct_kontrol = round_half_up(100 * sum(grepl("^Mental: kontrol", vtype)) / .N, 1),
                                               pct_sekunder = round_half_up(100 * sum(grepl("^Mental: komorbid sekunder", vtype)) / .N, 1)), by = yr][order(yr)])
  # physical = the claims for which "not a mental claim" is TRUE (an undetermined claim is neither mental nor physical)
  phys <- fk[mental %in% FALSE]
  A$mental_vs_physical_year <- rk(fk[, .(wt_mental = round_half_up(sum(PSTV15[mental %in% TRUE])),
                                         wt_physical = round_half_up(sum(PSTV15[mental %in% FALSE]))), by = .(yr = as.integer(year))][order(yr)])
  chap <- function(x) data.table::fcase(
    grepl("^I", x), "Kardiovaskular (I)", grepl("^E", x), "Endokrin/Metabolik (E)", grepl("^J", x), "Pernapasan (J)",
    grepl("^K", x), "Pencernaan (K)", grepl("^[GH]", x), "Saraf/Indera (G/H)", grepl("^N", x), "Genitourinari (N)",
    grepl("^[AB]", x), "Infeksi (A/B)", grepl("^[MST]", x), "Muskuloskeletal/Cedera (M/S/T)", grepl("^Z", x), "Faktor/kontak layanan (Z)",
    grepl("^[CD]", x), "Neoplasma/Darah (C/D)", default = "Lain")
  A$phys_chapter <- rk(phys[, .(raw = .N, wt = round_half_up(sum(PSTV15))), by = .(chap = chap(FKL15A))][order(-wt)]) |>
    dplyr::mutate(pct = round(100 * wt / sum(wt), 1))
  pd <- phys[!is.na(FKL15A) & gsub("^ +| +$", "", FKL15A) != "" & substr(toupper(gsub("^ +| +$", "", FKL15A)), 1, 1) != "Z"]
  pd[, icd3 := f3(FKL15A)]
  A$phys_dx_top <- rk(pd[, .(label = max(substr(FKL16A, 1, 38), na.rm = TRUE), raw = .N, wt = round_half_up(sum(PSTV15))), by = icd3][order(-raw)][1:15])
  A$cost_split <- data.frame(
    mental_cost_bil = round_half_up(sum((fk[[cf]] * fk$PSTV15)[fk$mental %in% TRUE & fk[[cf]] > 0 & !is.na(fk[[cf]])]) / 1e9, 1),
    physical_cost_bil = round_half_up(sum((fk[[cf]] * fk$PSTV15)[fk$mental %in% FALSE & fk[[cf]] > 0 & !is.na(fk[[cf]])]) / 1e9, 1))
  np <- fk[, .(np = sum(mental %in% FALSE)), by = PSTV01]
  A$burden_patient <- data.frame(n_mental_pts = nrow(pt), n_with_physical = sum(np$np > 0 & np$PSTV01 %in% pt$pid))

  # --- EDITION 4: primary care pillar, referrals, member-facility geography -----------------------------------------------
  tick("EDITION 4: primary care pillar, referrals, member-facility geography")
  A$fktp_dx <- rk(mh[src == "FKTP", .(raw = .N, wt = round_half_up(sum(w))), by = grank][order(-wt)]) |>
    dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$fktp_dx_year <- rk(mh[src == "FKTP" & !is.na(grank), .(raw = .N, wt = round_half_up(sum(w))), by = .(yr, grank)][order(yr, grank)]) |>
    dplyr::mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$fktp_year <- rk(mh[src == "FKTP", .(raw = .N, wt = round_half_up(sum(w))), by = yr][order(yr)])
  ptc <- pt |> dplyr::mutate(grpc = dplyr::case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
  A$coverage <- ptc |> dplyr::count(grpc, wt = w, name = "wt") |>
    dplyr::left_join(dplyr::count(ptc, grpc, name = "raw"), by = "grpc") |>
    dplyr::mutate(pct = round(100 * wt / sum(wt), 1)) |> dplyr::arrange(dplyr::desc(wt))
  A$referral_rate_year <- rk(fk[, .(pct_via_fktp = round_half_up(100 * sum(!is.na(FKP02) & gsub("^ +| +$", "", FKP02) != "") / .N, 1)), by = .(yr = as.integer(year))][order(yr)])
  rt <- fk[FKL10 %in% 2 & !is.na(FKL28) & FKL28 != 98, .(raw = .N), by = .(code = as.integer(FKL28))][order(-raw)]
  A$referrer_type <- rk(rt) |> dplyr::mutate(perujuk = dplyr::recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
  rg <- fk[FKL10 %in% 2 & !is.na(FKL25) & FKL25 != 98]
  A$referral_geo <- data.frame(same_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE),
                               cross_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
                               cross_prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))
  A$referral_geo_prov <- rk(rg[, .(tot = .N,
      pct_keluar_kab = round_half_up(100 * sum(!(FKL05 == FKL25 & FKL06 == FKL26), na.rm = TRUE) / .N, 1),
      pct_keluar_prov = round_half_up(100 * sum(FKL05 != FKL25, na.rm = TRUE) / .N, 1)), by = .(prov = as.integer(FKL05))][tot >= 100][order(prov)])
  fl_ <- mh[, .(f_fktp = bool_or(src == "FKTP"), f_rsu = bool_or(htype >= 1 & htype <= 12), f_rsj = bool_or(htype == 18)), by = pid]
  # (as in the SQL, a patient seen only in primary care has f_rsu and f_rsj undetermined, so "FKTP only" counts
  #  the patients with primary and hospital care but no general hospital and no psychiatric hospital; see README)
  A$flow_levels <- data.frame(n_pts = nrow(fl_), ever_fktp = sum(fl_$f_fktp %in% TRUE), ever_rsu = sum(fl_$f_rsu %in% TRUE),
    ever_rsj = sum(fl_$f_rsj %in% TRUE), rsj_and_fktp = sum((fl_$f_rsj & fl_$f_fktp) %in% TRUE),
    fktp_only = sum((fl_$f_fktp & !fl_$f_rsu & !fl_$f_rsj) %in% TRUE))
  mm <- cl$m_member[!is.na(PSTV09) & !is.na(PSTV13)]
  A$mf_geo <- data.frame(tot = nrow(mm), same_prov = round_half_up(100 * sum(mm$PSTV09 == mm$PSTV13) / nrow(mm), 1),
                         same_kab = round_half_up(100 * sum(mm$PSTV10 == mm$PSTV14, na.rm = TRUE) / nrow(mm), 1))
  A$mf_geo_prov <- rk(mm[, .(members = .N, pct_same_kab = round_half_up(100 * sum(PSTV10 == PSTV14, na.rm = TRUE) / .N, 1)),
                         by = .(prov = as.integer(PSTV09))][members >= 100][order(prov)])

  # --- EDITION 5: Table 1, sample characteristics (overall, primary care, hospital, general population) ----------------------
  tick("EDITION 5: Table 1, sample characteristics (overall, primary care, hospital, general population)")
  mb <- as.data.frame(memb[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07),
                               prov = as.integer(PSTV09), byr = as.integer(format(PSTV03, "%Y")))]) |>
    dplyr::mutate(sex_lab = dplyr::recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
      age = 2024 - byr, age = ifelse(age < 0 | age > 110, NA, age),
      age_kat = as.character(cut(age, c(-Inf, 17, 39, 59, Inf), labels = c("<18", "18–39", "40–59", "≥60"))),
      seg_lab = dplyr::recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
      kelas_lab = dplyr::recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
      island = dplyr::coalesce(prov_lu$island[match(prov, prov_lu$prov)], "Tidak diketahui"))
  wdist <- function(df, var, lab) {
    df |> dplyr::filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
      dplyr::count(level = as.character(.data[[var]]), wt = w, name = "n") |>
      dplyr::mutate(pct = round(100 * n / sum(n), 1), char = lab) |> dplyr::select(char, level, pct) }
  col_long <- function(df, with_grp) {
    out <- dplyr::bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
      wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"), wdist(df, "island", "Pulau"))
    if (with_grp) out <- dplyr::bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
    out }
  char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
  # general population = the regular member sample (latest member row of each member)
  gm <- genm[, .(w = PSTV15, sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09),
                 kab = as.integer(PSTV10), age = as.integer(2024 - as.integer(format(PSTV03, "%Y"))))]
  pulau <- function(p) data.table::fcase(p >= 11 & p <= 21, "Sumatera", p >= 31 & p <= 36, "Jawa", p >= 51 & p <= 53, "Bali-Nusra",
                                        p >= 61 & p <= 65, "Kalimantan", p >= 71 & p <= 76, "Sulawesi", p >= 81, "Maluku-Papua")
  gl <- data.table::rbindlist(list(
    gm[sex %in% c(1, 2), .(w, chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan"))],
    gm[!is.na(age) & age >= 0 & age <= 110, .(w, chr = "Kelompok Usia", level = data.table::fcase(age < 18, "<18", age < 40, "18–39", age < 60, "40–59", default = "≥60"))],
    gm[seg %in% 1:5, .(w, chr = "Segmentasi (Membership)", level = c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")[seg])],
    gm[kelas %in% 1:3, .(w, chr = "Kelas Rawat", level = c("Kelas I", "Kelas II", "Kelas III")[kelas])],
    gm[!is.na(prov), .(w, chr = "Pulau", level = pulau(prov))]))[!is.na(level)]
  gen <- gl[, .(sw = sum(w), n = .N), by = .(chr, level)]
  gen[, pct := round_half_up(100 * sw / sum(sw), 1), by = chr]
  gen <- rk(gen[, .(chr, level, pct, n)])
  A$genpop_dist <- gen |> dplyr::rename(char = chr)
  gp_n <- data.frame(raw = nrow(genm), wt = round_half_up(sum(genm$PSTV15)))
  o  <- col_long(pt, TRUE) |> dplyr::rename(Overall = pct)
  ff <- col_long(dplyr::filter(pt, any_fktp), TRUE) |> dplyr::rename(FKTP = pct)
  fr <- col_long(dplyr::filter(pt, any_fkrtl), TRUE) |> dplyr::rename(FKRTL = pct)
  gp <- gen |> dplyr::transmute(char = chr, level, GeneralPop = pct)
  A$table1 <- ff |> dplyr::full_join(fr, by = c("char", "level")) |> dplyr::full_join(o, by = c("char", "level")) |>
    dplyr::full_join(gp, by = c("char", "level")) |>
    dplyr::mutate(char = factor(char, levels = char_order)) |> dplyr::arrange(char, dplyr::desc(Overall)) |>
    dplyr::select(char, level, FKTP, FKRTL, Overall, GeneralPop)
  A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
    wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
    raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

  # --- EDITION 6: equity and representation against the general population -----------------------------------------------------
  tick("EDITION 6: equity and representation against the general population")
  A$genpop_prov <- rk(gm[!is.na(prov), .(raw = .N, wt = round_half_up(sum(w))), by = prov][order(prov)])
  A$genpop_seg  <- rk(gm[seg %in% 1:5, .(raw = .N, wt = round_half_up(sum(w))), by = seg][order(seg)])
  prov_lu_full <- A$geo_prov |> dplyr::select(prov, prov_name, island) |> dplyr::distinct()
  A$served_rate_prov <- A$geo_prov |> dplyr::select(prov, prov_name, island, mental_wt = wt_pts) |>
    dplyr::left_join(A$genpop_prov |> dplyr::select(prov, genpop_wt = wt), by = "prov") |>
    dplyr::filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
    dplyr::mutate(rate_per100k = round(mental_wt / genpop_wt * 1e5, 0)) |> dplyr::arrange(dplyr::desc(rate_per100k))
  A$genpop_kab <- rk(gm[!is.na(kab), .(raw = .N, wt = round_half_up(sum(w))), by = kab][order(kab)])
  A$genpop_island <- A$genpop_prov |> dplyr::left_join(prov_lu_full |> dplyr::select(prov, island), by = "prov") |>
    dplyr::filter(!is.na(island)) |> dplyr::group_by(island) |> dplyr::summarise(genpop_wt = sum(wt), .groups = "drop")
  A$served_rate_island <- A$geo_island |> dplyr::select(island, mental_wt = wt_pts) |>
    dplyr::left_join(A$genpop_island, by = "island") |> dplyr::filter(!is.na(genpop_wt) & genpop_wt > 0) |>
    dplyr::mutate(rate_per100k = round(mental_wt / genpop_wt * 1e5, 0)) |> dplyr::arrange(dplyr::desc(rate_per100k))
  A$district_rate <- A$district_prev |> dplyr::left_join(A$genpop_kab |> dplyr::select(kab, genpop_wt = wt, genpop_raw = raw), by = "kab") |>
    dplyr::filter(!is.na(genpop_wt) & genpop_wt > 0) |>
    dplyr::mutate(rate_per100k = round(wt_pts / genpop_wt * 1e5, 0)) |> dplyr::arrange(dplyr::desc(rate_per100k))
  seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  mental_seg <- pt |> dplyr::filter(seg %in% 1:5) |> dplyr::count(seg, wt = w, name = "mental_wt")
  A$ses_gradient <- mental_seg |> dplyr::left_join(A$genpop_seg |> dplyr::select(seg, genpop_wt = wt), by = "seg") |>
    dplyr::mutate(segmen = seg_lab_map[as.character(seg)], pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
           rate_per1000 = round(mental_wt / genpop_wt * 1000, 1)) |> dplyr::arrange(dplyr::desc(rate_per1000))
  A$repr_index <- A$table1 |> dplyr::filter(!is.na(GeneralPop) & GeneralPop > 0) |>
    dplyr::mutate(repr = round(Overall / GeneralPop, 2)) |> dplyr::select(char, level, Overall, GeneralPop, repr)

  # --- EDITION 7: cross-check against the regular sample (the unbiased household sample) --------------------------------------
  tick("EDITION 7: cross-check against the regular sample (the unbiased household sample)")
  A$xcheck <- reguler_crosscheck(cl)
  A
}

# ---- reguler cross-check: trends and served rates from the regular 1% household sample ---------------------------------------
# Disease cohorts are enriched individual draws seeded in 2023 and almost disjoint from the regular sample, so their
# per-year counts are sample-construction artefacts; the regular sample gives unbiased trends and served rates.
reguler_crosscheck <- function(cl, icd3 = "^F[0-9]", years = 2015:2024) {
  r <- data.table::copy(cl$r_fkrtl)
  bare <- sub("^\\^", "", icd3)
  hitF <- function(x) rx(toupper(x), icd3)
  r[, m := hitF(FKL15A) | hitF(FKL16) | hitF(FKL17A) | hitF(FKL18) | rx(toupper(SDX), paste0("(^|[^A-Z])", bare))]
  r <- r[year >= min(years) & year <= max(years) & m %in% TRUE]
  trend <- function(x) { pp <- x[, .(w = smax(PSTV15)), by = .(PSTV01, yr = as.integer(year))]
    as.data.frame(pp[, .(raw = .N, wt = round(sum(w))), by = yr][order(yr)]) }
  out <- list()
  out$trend_reguler <- trend(r)
  coh <- data.table::copy(cl$fk)
  coh[, m := hitF(FKL15A) | hitF(FKL16) | hitF(FKL17A) | hitF(FKL18) | rx(toupper(SDX), paste0("(^|[^A-Z])", bare))]
  out$trend_cohort  <- trend(coh[m %in% TRUE])
  out$compare <- merge(transform(out$trend_reguler, sampel = "Reguler (household, unbiased)"),
                       transform(out$trend_cohort, sampel = "Kohort (enriched, seed)"), all = TRUE)
  gm <- cl$genm
  num_prov <- r[, .(prov = smax(as.integer(PSTV09)), w = smax(PSTV15)), by = PSTV01][!is.na(prov), .(raw = .N, num_wt = round(sum(w))), by = prov]
  den_prov <- gm[!is.na(PSTV09), .(den_wt = round(sum(PSTV15)), den_raw = .N), by = .(prov = as.integer(PSTV09))]
  out$served_rate_prov_reg <- merge(as.data.frame(num_prov), as.data.frame(den_prov), by = "prov", all.x = TRUE) |>
    within({ rate_per100k <- round(num_wt / den_wt * 1e5, 0) })
  out$served_rate_prov_reg <- out$served_rate_prov_reg[order(-out$served_rate_prov_reg$rate_per100k), ]
  num_seg <- r[, .(seg = smax(as.integer(PSTV08)), w = smax(PSTV15)), by = PSTV01][seg %in% 1:5, .(num_wt = round(sum(w))), by = seg]
  den_seg <- gm[as.integer(PSTV08) %in% 1:5, .(den_wt = round(sum(PSTV15))), by = .(seg = as.integer(PSTV08))]
  segmap <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  out$served_rate_seg_reg <- merge(as.data.frame(num_seg), as.data.frame(den_seg), by = "seg") |>
    within({ segmen <- segmap[as.character(seg)]; pbi <- ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI")
             rate_per1000 <- round(num_wt / den_wt * 1000, 2) })
  rm_ <- cl$r_member; mm_ <- cl$m_member
  reg_indiv <- data.table::uniqueN(rm_$PSTV01); reg_hh <- data.table::uniqueN(rm_$PSTV02)
  coh_indiv <- data.table::uniqueN(mm_$PSTV01); coh_hh <- data.table::uniqueN(mm_$PSTV02)
  out$design <- list(
    reguler_indiv = reg_indiv, reguler_hh = reg_hh, reguler_per_hh = round(reg_indiv / reg_hh, 2),
    cohort_indiv = coh_indiv, cohort_hh = coh_hh, cohort_per_hh = round(coh_indiv / coh_hh, 2),
    overlap_pct = round(100 * mean(unique(mm_$PSTV01) %in% rm_$PSTV01), 1), seed_year = as.integer(min(mm_$year)))
  out
}
