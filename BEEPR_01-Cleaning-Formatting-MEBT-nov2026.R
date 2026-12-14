##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Source dataset formatting: MEBT collection -> Darwin Core (DWC-2026 template)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#
#   INPUT   jan2026MEBT.csv                  MEBT specimen list (already in Darwin Core terms)
#           DWC-2026-template.csv            Darwin Core column template (198 terms)
#   OUTPUT  BEEPR-MEBT-formatted-nov2026.txt one row per specimen, 198 Darwin Core columns
#
##############################################################################################################

library(readr)
library(dplyr)
library(stringi)

# ---- Paths: change only these two lines on another computer ----
src_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
out_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"

paths <- list(
  source   = file.path(src_dir, "jan2026MEBT.csv"),
  template = file.path(src_dir, "DWC-2026-template.csv"),
  output   = file.path(out_dir, "BEEPR-MEBT-formatted-nov2026.txt")
)


# ============================================================================================================
# 1. IMPORT
# ============================================================================================================

guess_encoding(paths$source)                     # should report UTF-8

DBBEEPR <- read.csv(paths$source, header = TRUE, fileEncoding = "UTF-8",   # "UTF-8-BOM" if exported from Excel
                    stringsAsFactors = FALSE, sep = ",")
DBBEEPR <- DBBEEPR %>%
  mutate(across(where(is.character), ~ stri_enc_toutf8(.x)))
nrow(DBBEEPR)    # 369

BEEPR_df <- DBBEEPR


# ============================================================================================================
# 2. DARWIN CORE TEMPLATE: same 198 columns, same order
# ============================================================================================================

DCtpl  <- read.csv(paths$template, header = TRUE, fileEncoding = "UTF-8", stringsAsFactors = FALSE, sep = ",")
listDC <- colnames(DCtpl)
length(listDC)   # 198

setdiff(names(BEEPR_df), listDC)                 # source columns that are not Darwin Core terms (dropped)

for (col in setdiff(listDC, names(BEEPR_df))) BEEPR_df[[col]] <- NA   # missing terms created empty
BEEPR_df <- BEEPR_df[, listDC, drop = FALSE]
stopifnot(identical(names(BEEPR_df), listDC))

# text cleaning: no line breaks or tabs inside cells, no leading/trailing spaces
BEEPR_df[] <- lapply(BEEPR_df, function(x) {
  if (is.character(x)) trimws(gsub("[\r\n\t]+", " ", x)) else x
})


# ============================================================================================================
# 3. PERMANENT occurrenceID
# ============================================================================================================
# Built from institutionCode, collectionCode and catalogNumber (same rule as script 04),
# e.g. "urn:catalog:MEBT:MEBT-I:MEBT-l0035823". Identifiers already present in the source are kept.

no_id <- is.na(BEEPR_df$occurrenceID) | BEEPR_df$occurrenceID == ""
BEEPR_df$occurrenceID[no_id] <- paste("urn:catalog", BEEPR_df$institutionCode[no_id],
                                      BEEPR_df$collectionCode[no_id], BEEPR_df$catalogNumber[no_id], sep = ":")

# every record must have a catalog number, and every identifier must be unique
stopifnot(!any(is.na(BEEPR_df$catalogNumber) | BEEPR_df$catalogNumber == ""),
          !anyDuplicated(BEEPR_df$occurrenceID))
head(BEEPR_df$occurrenceID, 3)


# ============================================================================================================
# 4. EXPORT
# ============================================================================================================

write.table(BEEPR_df, paths$output, row.names = FALSE, sep = "\t", quote = FALSE, na = "", fileEncoding = "UTF-8")

# read-back check: same number of rows and columns
back <- read.delim(paths$output, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(BEEPR_df), ncol(back) == length(listDC))

nrow(BEEPR_df)                     # 369
unique(BEEPR_df$family)            # 3
unique(BEEPR_df$genus)             # 14
unique(BEEPR_df$scientificName)    # 26
