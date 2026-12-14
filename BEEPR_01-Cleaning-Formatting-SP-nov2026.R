##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Source dataset formatting: private collection of Sara Prado -> Darwin Core (DWC-2026 template)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#
#   INPUT   jan2026SP.csv                    specimen list (already in Darwin Core terms)
#           DWC-2026-template.csv            Darwin Core column template (198 terms)
#   OUTPUT  BEEPR-SP-formatted-nov2026.txt   one row per specimen, 198 Darwin Core columns
#
#   occurrenceID
#   The specimens have no catalog number, so permanent identifiers are created ONCE and written
#   into the source file itself (a backup is made first). On later runs the identifiers are read
#   from the source like any other field; only new rows without an identifier get the next numbers.
#
##############################################################################################################

library(readr)
library(stringi)

# ---- Paths: change only these two lines on another computer ----
src_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
out_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"

paths <- list(
  source   = file.path(src_dir, "jan2026SP.csv"),
  template = file.path(src_dir, "DWC-2026-template.csv"),
  output   = file.path(out_dir, "BEEPR-SP-formatted-nov2026.txt")
)

# Prefix of the permanent identifiers: urn:catalog:<collection>:<project>:<number>
# (adapt "SGP" if the collection of Sara Guiti-Prado has an official acronym)
ID_PREFIX <- "urn:catalog:SGP:BEEPR:"


# ============================================================================================================
# 1. IMPORT
# ============================================================================================================

guess_encoding(paths$source)                     # should report UTF-8

DBBEEPR <- read.csv(paths$source, header = TRUE, fileEncoding = "UTF-8",   # "UTF-8-BOM" if exported from Excel
                    stringsAsFactors = FALSE, check.names = FALSE)
DBBEEPR[] <- lapply(DBBEEPR, function(x) if (is.character(x)) stri_enc_toutf8(x) else x)
nrow(DBBEEPR)    # 22


# ============================================================================================================
# 2. PERMANENT occurrenceID, WRITTEN INTO THE SOURCE FILE
# ============================================================================================================

if (!"occurrenceID" %in% names(DBBEEPR)) DBBEEPR$occurrenceID <- NA_character_
DBBEEPR$occurrenceID <- trimws(as.character(DBBEEPR$occurrenceID))
no_id <- is.na(DBBEEPR$occurrenceID) | DBBEEPR$occurrenceID == ""

if (any(no_id)) {
  # numbering continues after the highest number already used, so existing identifiers never change
  used  <- suppressWarnings(as.integer(sub(ID_PREFIX, "", DBBEEPR$occurrenceID[!no_id], fixed = TRUE)))
  start <- max(c(0L, used), na.rm = TRUE)
  DBBEEPR$occurrenceID[no_id] <- sprintf("%s%04d", ID_PREFIX, start + seq_len(sum(no_id)))
  stopifnot(!anyDuplicated(DBBEEPR$occurrenceID))
  
  # backup of the source file, then the identifiers are saved in it
  backup <- sub("\\.csv$", paste0("_backup_", format(Sys.time(), "%Y%m%d-%H%M%S"), ".csv"), paths$source)
  stopifnot(file.copy(paths$source, backup))
  write.csv(DBBEEPR, paths$source, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  message(sum(no_id), " occurrenceIDs created and saved in the source file (backup: ", basename(backup), ")")
}

stopifnot(!anyDuplicated(DBBEEPR$occurrenceID), !any(DBBEEPR$occurrenceID == ""))
head(DBBEEPR$occurrenceID, 3)    # e.g. "urn:catalog:SGP:BEEPR:0001"


# ============================================================================================================
# 3. DARWIN CORE TEMPLATE: same 198 columns, same order
# ============================================================================================================

DCtpl  <- read.csv(paths$template, header = TRUE, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
listDC <- colnames(DCtpl)
length(listDC)   # 198

setdiff(names(DBBEEPR), listDC)                  # source columns that are not Darwin Core terms (dropped)

for (col in setdiff(listDC, names(DBBEEPR))) DBBEEPR[[col]] <- NA   # missing terms created empty
DBBEEPR <- DBBEEPR[, listDC, drop = FALSE]
stopifnot(identical(names(DBBEEPR), listDC))

# text cleaning: no line breaks or tabs inside cells, no leading/trailing spaces
DBBEEPR[] <- lapply(DBBEEPR, function(x) {
  if (is.character(x)) trimws(gsub("[\r\n\t]+", " ", x)) else x
})


# ============================================================================================================
# 4. EXPORT
# ============================================================================================================

write.table(DBBEEPR, paths$output, row.names = FALSE, sep = "\t", quote = FALSE, na = "", fileEncoding = "UTF-8")

# read-back check: same number of rows and columns
back <- read.delim(paths$output, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(DBBEEPR), ncol(back) == length(listDC))

nrow(DBBEEPR)                     # 22
unique(DBBEEPR$family)            # 4
unique(DBBEEPR$genus)             # 11
unique(DBBEEPR$scientificName)    # 17
