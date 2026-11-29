# 01_clean.R  Cleaning: from the raw extract to the visit universe `mh`, the patient table `pt` and the member tables
# Reads:  the list from extract_raw() (R/00_extract.R)
# Makes:  clean_all(raw) returns a list with
#           fk     hospital (FKRTL) claims 2015-2024 of the cohort file, with the case-definition flags
#           mh     the F-code visit universe (hospital and primary care), one row per visit
#           pt     one row per cohort patient, the backbone of most tables
#           memb   one row per cohort member (latest member row), genm one row per regular-sample member
#           reg_fkrtl  the regular-sample hospital claims, kept for the cross-check
#
# This file is the old database engine (R/sql_engine, archived) rewritten in R, statement by statement. PostgreSQL rules
# that matter for the numbers are kept on purpose (see "Porting traps" in the reproducibility standard): NULL is not
# FALSE (the flags below carry NA through `|`), a missing diagnosis is no diagnosis, text is trimmed and upper-cased the
# way the SQL did it, and the visit table has no order of its own.
#
# DECISIONS THAT SHAPE THE NUMBERS (change them here and every table follows)
#   D1  Case definition, hospital claim (FKRTL): a mental-health visit when the first three characters (trimmed, upper
#       case) of the admission diagnosis FKL15A or the diagnosis FKL16 start with F and a digit ("masuk"), or those of the
#       primary diagnoses FKL17A or FKL18 do ("primer"), or the secondary-diagnosis list SDX holds an F-code, or the
#       polyclinic FKL11 is a psychiatric one (17, 28, 37, 38, 40).
#   D2  Case definition, primary care (FKTP): a visit when the diagnosis FKP15 starts with F and a digit.
#   D3  Diagnostic group of a visit = the first F-code found in FKL15A, FKL17A, FKL16, FKL18, then SDX (hospital), or in
#       FKP15 (primary care), grouped into nine groups; a patient's group is the lowest group number among the visits.
#   D4  Period: claims with service year 2015 to 2024 (`year` for hospital claims, the year of `date_kap` for primary care).
#       The 494 hospital claims of 2025 in the file are left out.
#   D5  Weights: PSTV15 of the claim row; the patient weight is the largest PSTV15 on the patient's visits.
#   D6  Member characteristics of the patient (sex, segment, class, province, district, year of death, birth date) are read
#       from the patient's visit rows (largest value; birth date smallest), as the engine did, not from the member file.
#   D7  Cost: the VERIFIED amount FKL48 of the hospital visits with an amount above zero (PI decision, 7 Nov 2026; the
#       billed amount FKL47 gave the figures of the edition of 4 June 2026 and is kept only for the parity check).
#   D9  Mean visits per patient in the tables `visit_rate` and `equity_*` are cut to whole numbers, as in the old bundle (the
#       engine averaged database counts, which R reads as 64-bit integers, and the mean of those is truncated). This is a
#       known defect, kept so that the published tables are reproduced; set MEAN_TRUNCATED <- FALSE for the true means
#       (README, notes for the PI, lists both).
#   D8  Physical comorbidity (pillar G): seven conditions looked up in FKL15A of ALL hospital claims 2015-2024 of the
#       cohort patients; the share is over the cohort patients who have at least one hospital claim (the patients scanned),
#       and a patient whose diagnosis fields are all empty has no condition (never "3+").

# data.table is attached first (before dplyr, so dplyr's functions keep their names in the report)
if (!"package:data.table" %in% search()) suppressPackageStartupMessages(library(data.table))

MEAN_TRUNCATED <- TRUE   # D9
mean_cut <- function(x) if (MEAN_TRUNCATED) trunc(mean(x)) else mean(x)

# ---- helpers -------------------------------------------------------------------------------------------------------
# Regular expression that returns NA for a missing text, as SQL `~` returns NULL (R's grepl returns FALSE).
rx <- function(x, p) { r <- grepl(p, x, perl = TRUE); r[is.na(x)] <- NA; r }
# SQL upper(left(trim(x), 3)): spaces trimmed, first three characters, upper case.
f3 <- function(x) toupper(substr(gsub("^ +| +$", "", x), 1, 3))
# SQL fc(): the ICD-3 code when it starts with F and a digit, else NA.
fcode <- function(x) { z <- f3(x); z[!rx(z, "^F[0-9]") %in% TRUE] <- NA_character_; z }
# max / min that return NA (of the same type) when every value is missing, like SQL max()/min().
smax <- function(x) if (all(is.na(x))) x[NA_integer_] else max(x, na.rm = TRUE)
smin <- function(x) if (all(is.na(x))) x[NA_integer_] else min(x, na.rm = TRUE)
# SQL sum(): NA when every value is missing.
ssum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
# SQL bool_or(): TRUE when any value is TRUE, FALSE when none is TRUE but one is FALSE, NA when all are missing.
bool_or <- function(x) if (any(x %in% TRUE)) TRUE else if (any(x %in% FALSE)) FALSE else NA
# Round half away from zero (PostgreSQL round(numeric)); R's round() rounds halves to even.
round_half_up <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5) / 10^d

PROV_LU <- data.frame(
  prov = c(11:19, 21, 31:36, 51:53, 61:65, 71:76, 81, 82, 91, 94, 95, 96, 97),
  prov_name = c("Aceh", "Sumatera Utara", "Sumatera Barat", "Riau", "Jambi", "Sumatera Selatan", "Bengkulu", "Lampung",
                "Kep. Bangka Belitung", "Kepulauan Riau", "DKI Jakarta", "Jawa Barat", "Jawa Tengah", "DI Yogyakarta",
                "Jawa Timur", "Banten", "Bali", "Nusa Tenggara Barat", "Nusa Tenggara Timur", "Kalimantan Barat",
                "Kalimantan Tengah", "Kalimantan Selatan", "Kalimantan Timur", "Kalimantan Utara", "Sulawesi Utara",
                "Sulawesi Tengah", "Sulawesi Selatan", "Sulawesi Tenggara", "Gorontalo", "Sulawesi Barat", "Maluku",
                "Maluku Utara", "Papua Barat", "Papua", "Papua Barat", "Papua Selatan", "Papua Tengah"),
  island = c(rep("Sumatera", 10), rep("Jawa", 6), rep("Bali-Nusra", 3), rep("Kalimantan", 5), rep("Sulawesi", 6),
             rep("Maluku-Papua", 7)),
  stringsAsFactors = FALSE)

RANK_LAB <- c("SMI – Skizofrenia/Psikotik (F20–29)", "SMI – Bipolar (F31)", "SUD – Gangguan Zat (F10–19)",
              "Mood/Depresi (F30,F32–39)", "Ansietas/Stres (F40–48)", "Organik/Demensia (F00–09)",
              "Perilaku/Kepribadian (F50–69)", "Perkembangan/Anak (F70–98)", "Lainnya")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 9, RANK_LAB[r], "Lainnya")
# The nine diagnostic groups from an ICD-3 code (a missing code is group 9).
grank_of <- function(code) {
  out <- rep(9L, length(code))
  out[grepl("^F[789]", code)] <- 8L; out[grepl("^F[56]", code)] <- 7L; out[grepl("^F0", code)] <- 6L
  out[grepl("^F4", code)] <- 5L;     out[grepl("^F3", code)] <- 4L;     out[grepl("^F1", code)] <- 3L
  out[code %in% "F31"] <- 2L;        out[grepl("^F2", code)] <- 1L
  out
}

# ---- hospital claims of the cohort file: flags of the case definition (D1, D3, D4) ----------------------------------
make_fk <- function(fkrtl) {
  fk <- data.table::copy(fkrtl)
  fk <- fk[year >= 2015 & year <= 2024]                                         # D4
  u_sdx <- toupper(fk$SDX)
  fk[, masuk  := rx(f3(FKL15A), "^F[0-9]") | rx(f3(FKL16), "^F[0-9]")]
  fk[, primer := rx(f3(FKL17A), "^F[0-9]") | rx(f3(FKL18), "^F[0-9]")]
  fk[, sdx_f  := rx(u_sdx, "(^|[^A-Z])F[0-9]")]
  fk[, poli_j := ifelse(is.na(FKL11), NA, FKL11 %in% c(17, 28, 37, 38, 40))]
  fk[, mental := masuk | primer | sdx_f | poli_j]                              # three-valued: TRUE, FALSE or NA
  sdx_f3 <- regexpr("F[0-9]{2}", u_sdx, perl = TRUE)
  sdx_code <- ifelse(sdx_f3 > 0, substr(u_sdx, sdx_f3, sdx_f3 + 2), NA_character_)
  fk[, code := data.table::fcoalesce(fcode(FKL15A), fcode(FKL17A), fcode(FKL16), fcode(FKL18), sdx_code)]   # D3
  fk
}

# ---- the F-code visit universe (hospital visits of a mental case + primary-care visits with an F-code) -------------
make_mh <- function(fk, fktp, cost_field = "FKL48") {
  h <- fk[mental %in% TRUE]
  cst <- h[[cost_field]]
  hh <- h[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = PSTV03, seg = as.integer(PSTV08),
              kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
              yr = as.integer(year), src = "FKRTL", lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"),
              d = FKL03, dis = FKL04, cost = ifelse(!is.na(cst) & cst > 0, cst, NA_real_), fkl14 = as.integer(FKL14),
              own = as.integer(FKL07), htype = as.integer(FKL09), poli = as.integer(FKL11), cbg = toupper(gsub("^ +| +$", "", FKL19A)),
              code = code,
              vtype = data.table::fcase(primer %in% TRUE, "Mental: terapi aktif (primer F)",
                                        masuk %in% TRUE, "Mental: kontrol/pemeliharaan (masuk F)",
                                        sdx_f %in% TRUE, "Mental: komorbid sekunder (SDX F)",
                                        poli_j %in% TRUE, "Mental: poli jiwa (tanpa kode F)"),
              psy_strict = (masuk | primer) %in% TRUE)]
  fp <- fktp[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = PSTV03, seg = as.integer(PSTV08),
                 kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
                 yr = as.integer(format(date_kap, "%Y")), src = "FKTP", lvl = "fktp", d = date_kap, dis = date_kap,
                 cost = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_,
                 cbg = NA_character_, code = fcode(FKP15), vtype = "FKTP: layanan primer", psy_strict = TRUE)]
  fp <- fp[yr >= 2015 & yr <= 2024 & !is.na(code)]                              # D2, D4
  mh <- data.table::rbindlist(list(hh, fp), use.names = TRUE)
  mh[, grank := grank_of(code)]
  mh
}

# ---- one row per patient (D5, D6) --------------------------------------------------------------------------------
make_pt <- function(mh) {
  p <- mh[, .(w = smax(w), sex = smax(sex), birth = smin(birth), seg = smax(seg), kelas = smax(kelas), prov = smax(prov),
              kab = smax(kab), dyear = smax(dyear), first_yr = min(yr), last_yr = max(yr),
              n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
              total_cost = ssum(cost), primary_rank = min(grank)), by = pid]
  pt <- as.data.frame(p)
  pt <- dplyr::mutate(pt, grp = factor(glab(primary_rank), levels = RANK_LAB),
    age = first_yr - as.integer(format(birth, "%Y")), age = ifelse(age < 0 | age > 110, NA, age),
    age_kat = cut(age, c(-Inf, 17, 39, 59, Inf), labels = c("<18", "18–39", "40–59", "≥60")),
    sex_lab = dplyr::recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
    seg_lab = dplyr::recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
    pbi = dplyr::case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
    kelas_lab = dplyr::recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
    visits_total = n_fktp + n_rjtl + n_ritl,
    any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
  pt
}

# ---- member tables ---------------------------------------------------------------------------------------------
# One row per member, the latest member row (cohort file: largest `year`; regular sample: latest `member_year`).
latest_member <- function(m, order_vec = NULL) {
  yo  <- if (is.null(order_vec)) m$year else match(m$member_year, order_vec)
  ord <- order(m$PSTV01, -yo, method = "radix")          # newest row of each member first
  m[ord[!duplicated(m$PSTV01[ord])]]
}

# ---- all cleaning in one call ------------------------------------------------------------------------------------
clean_all <- function(raw, cost_field = "FKL48") {
  m <- raw$mental
  tk <- function(x) message(sprintf("[clean %s] %s", format(Sys.time(), "%H:%M:%S"), x))
  tk("hospital claims and case-definition flags"); fk <- make_fk(m$fkrtl)
  tk("visit universe"); mh <- make_mh(fk, m$fktp, cost_field)
  tk("patient table"); pt <- make_pt(mh)
  tk("member tables")
  memb <- latest_member(m$member)
  genm <- latest_member(raw$reguler$member, MEMBER_YEAR_ORDER)
  tk("done")
  list(fk = fk, fk_all = m$fkrtl[, .(PSTV01, FKL15A, FKL16, FKL18)], mh = mh, pt = pt, memb = memb, genm = genm,
       m_member = m$member, r_member = raw$reguler$member, r_fkrtl = raw$reguler$fkrtl, cost_field = cost_field)
}
