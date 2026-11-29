# Step 5. The objects of the paper: list A (every table of the analysis) built from the raw sample files, then English labels.
# Reads the Dataverse files through R/00_extract.R, R/01_clean.R and R/02_tables.R (the same code as the earlier edition; the cost
# is the verified amount FKL48), data/xwalk_bps_kemendagri.csv; writes outputs/mental_jkn_objects.rds (the objects of this render,
# read by the parity check R/03_check_bundle.R). The labels the code carries in Indonesian are turned into English here, once, in
# `relab()`; no number changes.

for (f in c("R/00_extract.R", "R/01_clean.R", "R/02_tables.R")) source(f)

# Developer switch: DEV_A names an rds of list A from an earlier run, so that the text can be edited without a 3-minute rebuild.
# The released paper never sets it; the render of the folder always builds A from the raw files.
.dev <- Sys.getenv("MNT_DEV_A", "")
if (nzchar(.dev) && file.exists(.dev)) {
  A <- readRDS(.dev)
} else {
  raw <- extract_raw()                          # raw sample files, only the columns used
  cl  <- clean_all(raw, cost_field = "FKL48")   # cost = the verified amount FKL48 (PI decision, 7 Nov 2026)
  rm(raw); invisible(gc())
  A   <- make_tables(cl)                        # list A, the same object names as the engine bundle of 3 June 2026
  rm(cl); invisible(gc())
  ## coerce integer64 -> numeric (safe for ggplot and for the tables)
  fix64 <- function(x) {
    if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
    else if (is.list(x)) lapply(x, fix64)
    else if (inherits(x, "integer64")) as.numeric(x) else x }
  A <- fix64(A)
  saveRDS(A, file.path(OUT_DIR, "mental_jkn_objects.rds"))   # the objects of this render, for the parity check
}
A_code <- A       # the copy that keeps the labels of the code (the equity method of R/arc_equity.R ranks the segments by them)

# ---- English labels ---------------------------------------------------------------------------------------------------------
# One lookup for every category the code writes in Indonesian. En and em dashes of the code's labels become hyphens.
LAB <- c(
  # diagnostic groups
  "SMI – Skizofrenia/Psikotik (F20–29)" = "Schizophrenia and psychosis (F20-29)", "SMI – Bipolar (F31)" = "Bipolar disorder (F31)",
  "SUD – Gangguan Zat (F10–19)" = "Substance use (F10-19)", "Mood/Depresi (F30,F32–39)" = "Mood and depression (F30, F32-39)",
  "Ansietas/Stres (F40–48)" = "Anxiety and stress (F40-48)", "Organik/Demensia (F00–09)" = "Organic and dementia (F00-09)",
  "Perilaku/Kepribadian (F50–69)" = "Behavioural and personality (F50-69)", "Perkembangan/Anak (F70–98)" = "Developmental and child (F70-98)",
  "Lainnya" = "Other",
  # sex, age, segment, class, island
  "Laki-laki" = "Male", "Perempuan" = "Female", "18–39" = "18-39", "40–59" = "40-59",
  "PBI APBN" = "PBI APBN", "PBI APBD" = "PBI APBD", "PPU" = "PPU (wage earners)", "PBPU (Mandiri)" = "PBPU (self-paying)",
  "Bukan Pekerja" = "BP (non-workers)", "PBI (Disubsidi)" = "PBI (subsidised)", "PBI (disubsidi)" = "PBI (subsidised)",
  "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Bali-Nusra" = "Bali-Nusa Tenggara", "Tidak diketahui" = "Unknown",
  # characteristics and breakdown names
  "Jenis Kelamin" = "Sex", "Kelas Rawat" = "Inpatient class", "Kelompok Diagnostik" = "Diagnostic group", "Kelompok Usia" = "Age group",
  "Pulau" = "Island", "Segmentasi (Membership)" = "Membership segment",
  # levels and settings of care
  "FKTP (Primer)" = "Primary care (FKTP)", "FKRTL Rawat Jalan" = "Hospital outpatient (FKRTL)", "FKRTL Rawat Inap" = "Hospital inpatient (FKRTL)",
  "RS Umum" = "General hospital", "RS Khusus Jiwa (RSJ)" = "Psychiatric hospital (RSJ)", "RS Khusus Lain" = "Other specialist hospital",
  "Klinik" = "Clinic", "RS Kelas A" = "Class A hospital", "RS Kelas B" = "Class B hospital", "RS Kelas C" = "Class C hospital",
  "RS Kelas D" = "Class D hospital", "Lainnya/Missing" = "Other or missing", "Publik" = "Public", "Swasta" = "Private",
  "Rawat Inap" = "Inpatient", "Rawat Jalan" = "Outpatient",
  "FKRTL saja" = "Hospital only", "FKTP + FKRTL" = "Primary care and hospital", "FKTP saja" = "Primary care only",
  "Apotik" = "Pharmacy", "Dokter Gigi" = "Dentist", "Dokter Umum" = "General practitioner", "Klinik Pratama" = "Primary clinic",
  "Klinik Utama" = "Main clinic", "Puskesmas" = "Puskesmas", "Rumah Sakit" = "Hospital",
  "Ada follow-up 30 hari" = "Follow-up within 30 days", "Tanpa follow-up" = "No follow-up",
  # visit typology
  "Mental: terapi aktif (primer F)" = "Active therapy (F primary)", "Mental: kontrol/pemeliharaan (masuk F)" = "Control or maintenance (F on admission)",
  "Mental: komorbid sekunder (SDX F)" = "Secondary comorbidity (F in secondary list)", "Mental: poli jiwa (tanpa kode F)" = "Psychiatric clinic without F code",
  # sample designs
  "Kohort (enriched, seed)" = "Thematic cohort (enriched, seed year)", "Reguler (household, unbiased)" = "Regular sample (household)",
  # physical comorbidities
  "Penyakit Pernapasan (J)" = "Respiratory disease (J)", "Hipertensi (I10–15)" = "Hypertension (I10-15)", "Stroke (I60–69)" = "Stroke (I60-69)",
  "Diabetes (E10–14)" = "Diabetes (E10-14)", "Penyakit Jantung Iskemik (I20–25)" = "Ischaemic heart disease (I20-25)",
  "Tuberkulosis (A15–19)" = "Tuberculosis (A15-19)", "Gangguan Ginjal (N17–19)" = "Kidney disease (N17-19)",
  # chapters of the physical diagnoses
  "Faktor/kontak layanan (Z)" = "Health service contact (Z)", "Saraf/Indera (G/H)" = "Nervous system and senses (G/H)", "Lain" = "Other",
  "Kardiovaskular (I)" = "Cardiovascular (I)", "Muskuloskeletal/Cedera (M/S/T)" = "Musculoskeletal and injury (M/S/T)",
  "Pencernaan (K)" = "Digestive (K)", "Endokrin/Metabolik (E)" = "Endocrine and metabolic (E)", "Genitourinari (N)" = "Genitourinary (N)",
  "Pernapasan (J)" = "Respiratory (J)", "Neoplasma/Darah (C/D)" = "Neoplasms and blood (C/D)", "Infeksi (A/B)" = "Infections (A/B)",
  # INA-CBG groups
  "PENYAKIT KRONIS KECIL LAIN-LAIN" = "Other minor chronic disease", "PROSEDUR REHABILITASI" = "Rehabilitation procedure",
  "PSIKOTHERAPI INDIVIDU DEWASA BUKAN AKUT" = "Individual psychotherapy, adult, non-acute",
  "KONSULTASI ATAU PEMERIKSAAN LAIN-LAIN" = "Other consultation or examination",
  "PROSEDUR THERAPI FISIK DAN PROSEDUR KECIL MUSKULOSKLETAL" = "Physical therapy and minor musculoskeletal procedure",
  "PENYAKIT AKUT KECIL LAIN-LAIN" = "Other minor acute disease", "PELAYANAN KESEHATAN MENTAL EKSTENSIF" = "Extensive mental health service",
  "PENYAKIT KRONIS KECIL LAINLAIN" = "Other minor chronic disease (second code)", "SCHIZOFRENIA RINGAN" = "Schizophrenia, mild",
  "PROSEDUR TES DIAGNOSTIK KESEHATAN JIWA" = "Mental health diagnostic test procedure",
  "PSIKOTHERAPI INDIVIDU PADA KANAK-KANAK MASALAH KESEHATAN MENTAL" = "Individual psychotherapy, children, mental health problem",
  "TERAPI KELOMPOK" = "Group therapy", "GANGGUAN BIPOLAR RINGAN" = "Bipolar disorder, mild",
  "PROSEDUR TES FUNGSI PADA TELINGA, HIDUNG, MULUT DAN TENGGOROKAN" = "Ear, nose, mouth and throat function test procedure",
  "MEDICAL CHECK-UP" = "Medical check-up")
.dash <- function(x) gsub("[–—]", "-", x)
relab <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, relab); return(x) }
  if (is.list(x)) return(lapply(x, relab))
  if (is.factor(x)) { lv <- relab(levels(x)); return(factor(relab(as.character(x)), levels = unique(lv))) }
  if (is.character(x)) { m <- match(x, names(LAB)); x[!is.na(m)] <- unname(LAB[m[!is.na(m)]]); return(.dash(x)) }
  x
}
A  <- relab(A)
pt <- A$pt
GRP_LEVELS <- A$meta$rank_lab[seq_len(9)]                     # the nine diagnostic groups, most severe first
ISLANDS <- c("Java", "Sumatra", "Sulawesi", "Kalimantan", "Bali-Nusa Tenggara", "Maluku-Papua")
