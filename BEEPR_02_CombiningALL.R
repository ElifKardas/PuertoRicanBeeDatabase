##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 02 - Combining the formatted sources into one Darwin Core table
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#
#   INPUT   the outputs of the formatting scripts (01), all in the DWC-2026 template (198 columns):
#             BEEPR-MEBT-formatted-nov2026.txt   MEBT collection
#             BEEPR-MZU-formatted-nov2026.txt    MZUPRRP collection
#             BEEPR-GBIF-formatted-nov2026.txt   GBIF download (incl. iNaturalist)
#             BEEPR-SP-formatted-nov2026.txt     private collection of Sara Prado
#             BEEPR-EM-formatted-nov2026.txt     San Juan urban bee survey (Bees_Of_SJ)
#   OUTPUT  BEEPR-ALLcombined-nov2026.txt        all records, + column databaseSource (input of script 03)
#           BEEPR-ALLcombined-log-<date>.txt     number of records per source and checks
#
#   CHECKS
#     - every file has exactly the 198 template columns, in the same order
#     - every record has an occurrenceID, unique within its source
#     - occurrenceIDs shared by two sources are reported (same specimen published twice;
#       duplicates across sources are handled in script 05)
#     - no empty row; the number of rows written equals the sum of the sources
#
##############################################################################################################

library(dplyr)
library(purrr)
library(tibble)

# ---- Paths: change only these two lines on another computer ----
data_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
src_dir  <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"

template_file <- file.path(src_dir, "DWC-2026-template.csv")
output_file   <- file.path(data_dir, "BEEPR-ALLcombined-nov2026.txt")
log_file      <- file.path(data_dir, paste0("BEEPR-ALLcombined-log-", Sys.Date(), ".txt"))

# Sources: file and databaseSource label (GBIF is split below into GBIF and iNaturalist_fromGBIF)
sources <- tribble(
  ~databaseSource, ~file,
  "MEBT",          "BEEPR-MEBT-formatted-nov2026.txt",
  "MZUPRRP",       "BEEPR-MZU-formatted-nov2026.txt",
  "GBIF",          "BEEPR-GBIF-formatted-nov2026.txt",
  "SaraPrado_PC",  "BEEPR-SP-formatted-nov2026.txt",
  "Bees_Of_SJ",    "BEEPR-EM-formatted-nov2026.txt"
)


# ============================================================================================================
# 1. IMPORT (all values as text)
# ============================================================================================================

listDC <- names(read.csv(template_file, check.names = FALSE, nrows = 0, fileEncoding = "UTF-8"))
length(listDC)   # 198

read_source <- function(label, file) {
  path <- file.path(data_dir, file)
  n_fields <- count.fields(path, sep = "\t", quote = "", comment.char = "")
  if (any(n_fields != n_fields[1])) stop(file, ": some lines do not have the same number of fields")
  x <- read.delim(path, sep = "\t", quote = "", na.strings = "", colClasses = "character",
                  fileEncoding = "UTF-8", check.names = FALSE)
  if (!identical(names(x), listDC)) stop(file, ": columns differ from the Darwin Core template")
  x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]                  # empty rows, if any, are dropped
  if (anyNA(x$occurrenceID)) stop(file, ": ", sum(is.na(x$occurrenceID)), " records without occurrenceID")
  if (anyDuplicated(x$occurrenceID)) stop(file, ": occurrenceID repeated within the source: ",
                                          paste(head(unique(x$occurrenceID[duplicated(x$occurrenceID)]), 5), collapse = "; "))
  x$databaseSource <- label
  message(sprintf("%-14s %5d records", label, nrow(x)))
  x
}

parts <- map2(sources$databaseSource, sources$file, read_source)
# MEBT             369 records
# MZUPRRP          523 records
# GBIF            2184 records
# SaraPrado_PC      22 records
# Bees_Of_SJ      2385 records

# ============================================================================================================
# 2. COMBINE
# ============================================================================================================

combined_df <- bind_rows(parts) %>%
  mutate(databaseSource = if_else(databaseSource == "GBIF" & institutionCode %in% "iNaturalist",
                                  "iNaturalist_fromGBIF", databaseSource))
stopifnot(nrow(combined_df) == sum(map_int(parts, nrow)))

# occurrenceIDs shared by two sources: the same record published twice (reported, handled in script 05)
shared <- combined_df %>%
  group_by(occurrenceID) %>%
  filter(n() > 1) %>%
  summarise(sources = paste(sort(unique(databaseSource)), collapse = " / "), n = n(), .groups = "drop")
if (nrow(shared)) warning(nrow(shared), " occurrenceIDs are shared by several sources (see the log)")

by_source <- count(combined_df, databaseSource, name = "n_records")
print(by_source)
nrow(combined_df)   # 5483


# ============================================================================================================
# 3. EXPORT
# ============================================================================================================

write.table(combined_df, output_file, row.names = FALSE, sep = "\t", quote = FALSE, fileEncoding = "UTF-8", na = "")

# read-back check: same number of rows and columns
back <- read.delim(output_file, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(combined_df), ncol(back) == ncol(combined_df))

# log: records per source and shared occurrenceIDs
log_lines <- c(paste("BEEPR combined dataset -", format(Sys.time(), "%Y-%m-%d %H:%M")),
               paste("Output:", basename(output_file)),
               "",
               "Records per source:",
               sprintf("  %-22s %5d", by_source$databaseSource, by_source$n_records),
               sprintf("  %-22s %5d", "TOTAL", nrow(combined_df)),
               "",
               paste("occurrenceIDs shared by several sources:", nrow(shared)),
               if (nrow(shared)) sprintf("  %s  (%s)", shared$occurrenceID, shared$sources))
writeLines(log_lines, log_file, useBytes = TRUE)
cat(log_lines, sep = "\n")

# BEEPR combined dataset - 2026-11-26 14:48
# Output: BEEPR-ALLcombined-nov2026.txt
# 
# Records per source:
#   Bees_Of_SJ              2385
# GBIF                     910
# MEBT                     369
# MZUPRRP                  523
# SaraPrado_PC              22
# iNaturalist_fromGBIF    1274
# TOTAL                   5483
# 
# occurrenceIDs shared by several sources: 0
cat(log_lines, sep = "\n")