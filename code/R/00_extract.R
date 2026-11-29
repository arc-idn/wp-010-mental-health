# 00_extract.R  Read the raw BPJS Kesehatan files (ARC Dataverse, read-only)
# Reads:  <DATAVERSE>/3. Facility Based/Data Sampel BPJS/Nesting/Mental/   (the thematic cohort "mental", 2015-2024)
#           MAIN BPJS MEMBER DATASET MENTAL 2015-2024.rds    one row per member and member-year (2023, 2024)
#           MAIN BPJS FKRTL DATASET MENTAL 2015-2024.rds     hospital (FKRTL) claims, 3.0 million rows
#           MAIN BPJS FKTP DATASET MENTAL 2015-2024.rds      primary care (FKTP) claims, 2.4 million rows
#         <DATAVERSE>/3. Facility Based/Data Sampel BPJS/Nesting/Reguler/   (the regular 1% sample, the comparison population)
#           MAIN BPJS MEMBER DATASET 2015-2024.rds           one row per member and member-year
#           MAIN BPJS FKRTL DATASET 2015-2024.rds            hospital claims, 9.5 million rows (only 10 columns are kept)
# Makes:  the list returned by extract_raw(): mental (member, fkrtl, fktp) and reguler (member, fkrtl), each with only
#         the columns the analysis uses.
# No analytic decision is taken here (no cohort, no case definition, no age): that is R/01_clean.R.
# The files are the same rows the old engine loaded into the PostgreSQL schemas "mental" and "reguler", so no database
# and no password are needed. Dataverse is read in place through ONE variable, ARC_DATAVERSE; nothing is written there.

DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
BPJS_ROOT <- file.path(DATAVERSE, "3. Facility Based", "Data Sampel BPJS", "Nesting")
MENTAL_DIR  <- file.path(BPJS_ROOT, "Mental")
REGULER_DIR <- file.path(BPJS_ROOT, "Reguler")

# Columns kept from each file (the others are never read by the analysis).
COLS_M_MEMBER <- c("PSTV01", "PSTV02", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV13", "PSTV14",
                   "PSTV15", "year")
COLS_M_FKRTL  <- c("PSTV01", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV15", "PSTV18", "year",
                   "FKP02", "FKL03", "FKL04", "FKL05", "FKL06", "FKL07", "FKL09", "FKL10", "FKL11", "FKL14", "FKL15A",
                   "FKL16", "FKL16A", "FKL17A", "FKL18", "FKL19A", "FKL25", "FKL26", "FKL28", "FKL47", "FKL48", "SDX")
COLS_M_FKTP   <- c("PSTV01", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV15", "PSTV18",
                   "date_kap", "FKP15")
COLS_R_MEMBER <- c("PSTV01", "PSTV02", "PSTV03", "PSTV05", "PSTV07", "PSTV08", "PSTV09", "PSTV10", "PSTV15", "member_year")
COLS_R_FKRTL  <- c("PSTV01", "PSTV08", "PSTV09", "PSTV15", "year", "FKL15A", "FKL16", "FKL17A", "FKL18", "SDX")
MEMBER_YEAR_ORDER <- c("2015-2016", "2017-2018", "2019-2020", "2021", "2022", "2023", "2024")   # reguler member_year, oldest first

# Read one rds, keep the listed columns that exist, drop the haven labels (plain integers and numbers).
read_cols <- function(file, cols) {
  x <- data.table::as.data.table(readRDS(file))
  x <- x[, intersect(cols, names(x)), with = FALSE]
  for (cc in names(x)) if (inherits(x[[cc]], "haven_labelled")) data.table::set(x, j = cc, value = as.numeric(unclass(x[[cc]])))
  # the patient number is a character in the claim files and a number in the member files: one numeric key for all
  data.table::set(x, j = "PSTV01", value = as.numeric(x$PSTV01))
  x
}

extract_raw <- function(mental_dir = MENTAL_DIR, reguler_dir = REGULER_DIR) {
  for (d in c(mental_dir, reguler_dir))
    if (!dir.exists(d)) stop("BPJS sample not found at ", d, ": set ARC_DATAVERSE (see README.md).")
  message("extract: mental member")
  m_member <- read_cols(file.path(mental_dir, "MAIN BPJS MEMBER DATASET MENTAL 2015-2024.rds"), COLS_M_MEMBER)
  message("extract: mental FKRTL")
  m_fkrtl <- read_cols(file.path(mental_dir, "MAIN BPJS FKRTL DATASET MENTAL 2015-2024.rds"), COLS_M_FKRTL)
  message("extract: mental FKTP")
  m_fktp <- read_cols(file.path(mental_dir, "MAIN BPJS FKTP DATASET MENTAL 2015-2024.rds"), COLS_M_FKTP)
  message("extract: reguler member")
  r_member <- read_cols(file.path(reguler_dir, "MAIN BPJS MEMBER DATASET 2015-2024.rds"), COLS_R_MEMBER)
  message("extract: reguler FKRTL")
  r_fkrtl <- read_cols(file.path(reguler_dir, "MAIN BPJS FKRTL DATASET 2015-2024.rds"), COLS_R_FKRTL)
  gc()
  list(mental = list(member = m_member, fkrtl = m_fkrtl, fktp = m_fktp), reguler = list(member = r_member, fkrtl = r_fkrtl))
}
