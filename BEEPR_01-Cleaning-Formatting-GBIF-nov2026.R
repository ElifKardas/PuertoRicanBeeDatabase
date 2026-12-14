##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Source dataset formatting: GBIF occurrence download (incl. iNaturalist) -> Darwin Core (DWC-2026 template)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#
#   INPUT   occurrence.txt                    GBIF download (Darwin Core Archive, file occurrence.txt)
#           DWC-2026-template.csv             Darwin Core column template (198 terms)
#   OUTPUT  BEEPR-GBIF-formatted-nov2026.txt  one row per record, 198 Darwin Core columns
#
#   GBIF requires the download to be cited with its DOI: fill in GBIF_DOWNLOAD below (shown on the
#   download page and in the metadata.xml of the archive); it is printed and must be cited in the datapaper.
#
##############################################################################################################

library(dplyr)
library(stringr)
library(stringi)

# ---- Paths: change only these two lines on another computer ----
src_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
out_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"

paths <- list(
  source   = file.path(src_dir, "2026", "GBIF-PortoRico", "AUG2026", "occurrence.txt"),
  template = file.path(src_dir, "DWC-2026-template.csv"),
  output   = file.path(out_dir, "BEEPR-GBIF-formatted-nov2026.txt")
)

# GBIF download to cite
GBIF_DOWNLOAD <- list(
  doi  = "10.15468/dl.mhs44c",
  date = "2026-08-25"        # date of the download
)


# ============================================================================================================
# 1. IMPORT
# ============================================================================================================
# read as text (quote = "" because GBIF downloads are tab-delimited without quoting);
# every line must have the same number of fields, otherwise a record is split or merged

n_fields <- count.fields(paths$source, sep = "\t", quote = "", comment.char = "")
stopifnot(all(n_fields == n_fields[1]))

GBIF.BEEPR <- read.delim(paths$source, fileEncoding = "UTF-8", quote = "", na.strings = "",
                         colClasses = "character", check.names = FALSE)
GBIF.BEEPR[] <- lapply(GBIF.BEEPR, stri_enc_toutf8)
nrow(GBIF.BEEPR)    # 2184
stopifnot(nrow(GBIF.BEEPR) == length(n_fields) - 1)

if (is.na(GBIF_DOWNLOAD$doi)) warning("Fill in GBIF_DOWNLOAD$doi: the download must be cited in the datapaper.")


# ============================================================================================================
# 2. OVERVIEW: iNaturalist records within the download
# ============================================================================================================

is_inat <- GBIF.BEEPR$institutionCode %in% "iNaturalist"
sum(is_inat)                                  # 1274
unique(GBIF.BEEPR$datasetName[is_inat])       # "iNaturalist research-grade observations"
count(GBIF.BEEPR, basisOfRecord, sort = TRUE)


# ============================================================================================================
# 3. occurrenceID
# ============================================================================================================
# Records are identified by the occurrenceID given by their publisher. A few publishers leave it
# empty: those records get the GBIF occurrence URL (built from gbifID), which is stable and resolvable.

blank_id <- is.na(GBIF.BEEPR$occurrenceID) | trimws(GBIF.BEEPR$occurrenceID) == ""
sum(blank_id)
if (any(blank_id)) {
  stopifnot("gbifID" %in% names(GBIF.BEEPR), !anyNA(GBIF.BEEPR$gbifID[blank_id]))
  GBIF.BEEPR$occurrenceID[blank_id] <- paste0("https://www.gbif.org/occurrence/", GBIF.BEEPR$gbifID[blank_id])
}

# the same occurrenceID used twice (same publisher record downloaded twice, or two publishers using
# the same identifier) is reported; duplicates across sources are handled in script 05
dup_id <- GBIF.BEEPR$occurrenceID[duplicated(GBIF.BEEPR$occurrenceID)]
if (length(dup_id)) {
  warning(length(unique(dup_id)), " occurrenceIDs are used by several GBIF records: ",
          paste(head(unique(dup_id), 5), collapse = "; "))
}


# ============================================================================================================
# 4. DARWIN CORE TEMPLATE: same 198 columns, same order
# ============================================================================================================

DCtpl  <- read.csv(paths$template, header = TRUE, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
listDC <- colnames(DCtpl)
length(listDC)   # 198

setdiff(names(GBIF.BEEPR), listDC)               # GBIF columns that are not Darwin Core terms (dropped)

for (col in setdiff(listDC, names(GBIF.BEEPR))) GBIF.BEEPR[[col]] <- NA   # missing terms created empty
GBIF.BEEPR <- GBIF.BEEPR[, listDC, drop = FALSE]
stopifnot(identical(names(GBIF.BEEPR), listDC))

# text cleaning: no line breaks or tabs inside cells, no leading/trailing spaces
GBIF.BEEPR[] <- lapply(GBIF.BEEPR, function(x) {
  if (is.character(x)) trimws(gsub("[\r\n\t]+", " ", x)) else x
})


# ============================================================================================================
# 5. EXPORT
# ============================================================================================================

write.table(GBIF.BEEPR, paths$output, sep = "\t", row.names = FALSE, quote = FALSE, na = "", fileEncoding = "UTF-8")

# read-back check: same number of rows and columns
back <- read.delim(paths$output, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(GBIF.BEEPR), ncol(back) == length(listDC))

nrow(GBIF.BEEPR)                     # 2184
unique(GBIF.BEEPR$family)            # 3
unique(GBIF.BEEPR$genus)             # 21
unique(GBIF.BEEPR$scientificName)    # 75
message("GBIF download to cite: ", coalesce(GBIF_DOWNLOAD$doi, "DOI NOT FILLED IN"), " (", GBIF_DOWNLOAD$date, ")")
# GBIF download to cite: 10.15468/dl.mhs44c (2026-08-25)