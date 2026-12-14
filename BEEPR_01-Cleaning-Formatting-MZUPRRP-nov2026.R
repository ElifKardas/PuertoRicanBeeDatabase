##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Source dataset formatting: Museum of Zoology of the University of Puerto Rico, Río Piedras (MZUPRRP)
#   -> Darwin Core (DWC-2026 template)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#
#   INPUT   jan2026MZU.csv                    whole MZUPRRP database export (all taxa, all countries)
#           DWC-2026-template.csv             Darwin Core column template (198 terms)
#   OUTPUT  BEEPR-MZU-formatted-nov2026.txt   bees (Apidae, Colletidae, Halictidae, Megachilidae) of
#                                             Puerto Rico, 198 Darwin Core columns
#
#   STEPS
#     1. Import (all values as text)
#     2. Spelling of order / stateProvince / family standardized (extra spaces, "PR", "US")
#     3. Subset: Hymenoptera, Puerto Rico, the four bee families
#     4. Repeated catalogNumber: the record with the oldest 'modified' date keeps it; the later
#        record(s) receive a provisional occurrenceID and a remark, until the museum assigns
#        their correct catalog number
#     5. Darwin Core template, export
#   Every value changed by this script gets a new 'modified' date.
#
##############################################################################################################

library(dplyr)
library(stringr)
library(lubridate)

# ---- Paths: change only these two lines on another computer ----
src_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
out_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"

paths <- list(
  source   = file.path(src_dir, "jan2026MZU.csv"),
  template = file.path(src_dir, "DWC-2026-template.csv"),
  output   = file.path(out_dir, "BEEPR-MZU-formatted-nov2026.txt")
)

BEE_FAMILIES <- c("Apidae", "Colletidae", "Halictidae", "Megachilidae")
NOW <- format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")

# Change a field where `cond` is TRUE and give these records a new 'modified' date
set_value <- function(df, cond, field, value) {
  cond <- cond %in% TRUE
  changed <- cond & !(df[[field]] %in% value)
  df[[field]][cond] <- value
  df$modified[changed] <- NOW
  message(sprintf("%-14s %4d values changed", field, sum(changed)))
  df
}


# ============================================================================================================
# 1. IMPORT
# ============================================================================================================
# all columns as text, so catalog numbers, dates and codes are never converted

DBBEEPR <- read.csv(paths$source, header = TRUE, fileEncoding = "UTF-8", colClasses = "character",
                    na.strings = "", check.names = FALSE)
nrow(DBBEEPR)    # 15546
df <- DBBEEPR


# ============================================================================================================
# 2. SPELLING OF order, stateProvince, family
# ============================================================================================================
# extra spaces ("Hymenoptera ", "Apidae ", "Puerto Rico ") removed in the three fields,
# then "PR" and "US" (for records whose county is Puerto Rico) written "Puerto Rico"

for (f in c("order", "stateProvince", "family")) {
  clean <- str_squish(df[[f]])
  df <- set_value(df, !is.na(df[[f]]) & df[[f]] != clean, f, clean[!is.na(df[[f]]) & df[[f]] != clean])
}
df <- set_value(df, df$stateProvince %in% "PR", "stateProvince", "Puerto Rico")
df <- set_value(df, df$stateProvince %in% "US" & str_squish(df$county) %in% "Puerto Rico", "stateProvince", "Puerto Rico")

# Dates exported by Excel as month/day/two-digit year ("9/6/47"): converted to ISO 8601.
# The century comes from the 'year' column when it agrees with the two digits; otherwise
# (no year, e.g. for 'modified') 00-26 -> 2000s and 27-99 -> 1900s.
to_iso_mdy <- function(x, year_col = NULL) {
  m  <- str_match(x, "^(\\d{1,2})/(\\d{1,2})/(\\d{2})$")
  yy <- as.integer(m[, 4])
  yr <- if (is.null(year_col)) rep(NA_integer_, length(x)) else suppressWarnings(as.integer(year_col))
  full <- ifelse(!is.na(yr) & yr %% 100 == yy, yr, ifelse(yy <= 26, 2000L + yy, 1900L + yy))
  iso  <- sprintf("%04d-%02d-%02d", full, as.integer(m[, 2]), as.integer(m[, 3]))
  ok   <- !is.na(m[, 1]) & !is.na(as.Date(iso, format = "%Y-%m-%d"))
  ifelse(ok, iso, x)                                  # anything else is left as it was
}

n_before <- sum(str_detect(coalesce(df$eventDate, ""), "^\\d{1,2}/\\d{1,2}/\\d{2}$"))
df$eventDate <- to_iso_mdy(df$eventDate, df$year)
df$modified  <- to_iso_mdy(df$modified)
message("eventDate: ", n_before, " dates converted from m/d/yy to ISO")

# check: eventDate must agree with year / month / day wherever both are given
ymd  <- sprintf("%04d-%02d-%02d", as.integer(df$year), as.integer(df$month), as.integer(df$day))
both <- !is.na(df$eventDate) & !is.na(df$year) & !is.na(df$month) & !is.na(df$day) &
  str_detect(df$eventDate, "^\\d{4}-\\d{2}-\\d{2}$")
mismatch <- both & df$eventDate != ymd
sum(mismatch)                                         # should be 0
head(df[mismatch, c("catalogNumber", "eventDate", "year", "month", "day")])


# ============================================================================================================
# 3. SUBSET: HYMENOPTERA, PUERTO RICO, BEE FAMILIES
# ============================================================================================================
# %in% (not ==) so that records with an empty field are excluded instead of becoming empty rows

hym_df <- df[df$order %in% "Hymenoptera", ]
nrow(hym_df)     # 2816

hymPR_df <- hym_df[hym_df$stateProvince %in% "Puerto Rico" | str_squish(hym_df$county) %in% "Puerto Rico", ]
hymPR_df <- set_value(hymPR_df, !hymPR_df$stateProvince %in% "Puerto Rico", "stateProvince", "Puerto Rico")
unique(hymPR_df$stateProvince)   # "Puerto Rico"
nrow(hymPR_df)

BEEPR_df <- hymPR_df[hymPR_df$family %in% BEE_FAMILIES, ]
unique(BEEPR_df$family)          # 4 families
nrow(BEEPR_df)                   # 523


# ============================================================================================================
# 4. REPEATED catalogNumber (rule of 16 Nov. 2026)
# ============================================================================================================
# The record with the oldest ORIGINAL 'modified' date keeps the catalogNumber and the occurrenceID.
# The later record(s) are different specimens wrongly given the same number: their catalogNumber is
# removed and they receive a PROVISIONAL occurrenceID (the original one + "-B", "-C"...), stable
# from one run to the next, until the museum assigns their correct catalog number.

# columns used below must exist, even if the museum export does not have them
for (v in c("catalogNumber", "occurrenceID", "occurrenceRemarks", "scientificName", "eventDate", "modified")) {
  if (!v %in% names(BEEPR_df)) BEEPR_df[[v]] <- NA_character_
}

cat_clean <- str_squish(BEEPR_df$catalogNumber)
has_cat   <- !is.na(cat_clean)

# original 'modified' dates (row names still point to the rows of DBBEEPR)
mod_date <- parse_date_time(DBBEEPR[rownames(BEEPR_df), "modified"],
                            orders = c("Ymd HMS", "Ymd HM", "Ymd", "mdy HMS", "mdy HM", "mdy", "mdY", "dmY"),
                            tz = "UTC", quiet = TRUE)
stopifnot(!anyNA(mod_date[cat_clean %in% dup_cat]))   # the dates being compared must all be readable

dup_cat <- unique(cat_clean[has_cat & duplicated(cat_clean)])
length(dup_cat)                   # number of repeated catalog numbers 
# [1] 1
BEEPR_df[cat_clean %in% dup_cat, c("catalogNumber", "occurrenceID", "scientificName", "eventDate", "modified")]

if (length(dup_cat)) {
  ord  <- order(cat_clean, mod_date, seq_len(nrow(BEEPR_df)), na.last = TRUE)   # oldest first
  rank <- integer(nrow(BEEPR_df))
  rank[ord] <- ave(seq_along(ord), cat_clean[ord], FUN = seq_along)
  later <- has_cat & cat_clean %in% dup_cat & rank > 1
  
  old_id  <- BEEPR_df$occurrenceID[later]
  old_cat <- cat_clean[later]
  BEEPR_df <- set_value(BEEPR_df, later, "occurrenceID", paste0(old_id, "-", LETTERS[rank[later]]))
  BEEPR_df <- set_value(BEEPR_df, later, "catalogNumber", NA_character_)
  note <- paste0("Catalog number ", old_cat, " was also given to an older record; removed from this specimen on ",
                 format(Sys.Date()), " and provisional occurrenceID assigned until the museum gives its correct number")
  BEEPR_df$occurrenceRemarks[later] <- ifelse(is.na(BEEPR_df$occurrenceRemarks[later]) | BEEPR_df$occurrenceRemarks[later] == "",
                                              note, paste(BEEPR_df$occurrenceRemarks[later], note, sep = " | "))
  print(BEEPR_df[later, c("occurrenceID", "scientificName", "eventDate", "occurrenceRemarks")])
}

# no repeated catalog number or occurrenceID left, every record identified
stopifnot(!anyDuplicated(na.omit(str_squish(BEEPR_df$catalogNumber))),
          !anyDuplicated(BEEPR_df$occurrenceID),
          !anyNA(BEEPR_df$occurrenceID))
nrow(BEEPR_df)                   # unchanged: 523
unique(BEEPR_df$genus)


# ============================================================================================================
# 5. DARWIN CORE TEMPLATE AND EXPORT
# ============================================================================================================

DCtpl  <- read.csv(paths$template, header = TRUE, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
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

write.table(BEEPR_df, paths$output, row.names = FALSE, sep = "\t", quote = FALSE, na = "", fileEncoding = "UTF-8")

# read-back check: same number of rows and columns
back <- read.delim(paths$output, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(BEEPR_df), ncol(back) == length(listDC))

nrow(BEEPR_df)                     # 523
unique(BEEPR_df$family)            # 4
unique(BEEPR_df$genus)             # 22
unique(BEEPR_df$scientificName)    # 48