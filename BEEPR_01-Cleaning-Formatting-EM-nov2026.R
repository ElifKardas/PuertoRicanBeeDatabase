##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Source dataset formatting: San Juan urban bee survey (Emily Morris specimen list, MZUPRRP)
#   -> Darwin Core (DWC-2026 template)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-11-18
#
#   INPUT
#     EmilyMorrisUrbanBeeSpecimenList.csv  specimen list (one row per specimen)
#     EmilyMorris-Locations-GPS.csv        survey sites (location, latitude, longitude, habitat)
#     DWC-2026-template.csv                Darwin Core column template (198 terms)
#   OUTPUT
#     BEEPR-EM-formatted-nov2026.txt       Darwin Core table, one row per specimen (all specimens kept;
#                                          records not identified to genus are excluded later, in script 03)
#     BEEPR-EM-formatting-log-<date>.txt   every value that was not taken over as is
#
#   PRINCIPLES
#   - Source values are kept verbatim where Darwin Core has a verbatim term (verbatimEventDate,
#     verbatimIdentification); interpreted values go to the interpreted terms.
#   - Notes written in data columns (e.g. "lost while IDing" as genus) are moved to remark fields
#     and the data column is left empty.
#   - Taxonomic spelling (e.g. "Lasioglossun", "gundlacchi") is NOT corrected here: it is done, with
#     justification, by the nomenclature dictionary in script 03.
#   - Nothing is removed: the table keeps all 2,385 specimens.
#
##############################################################################################################

library(dplyr)
library(stringr)
library(purrr)
library(tibble)

# ============================================================================================================
# 0. CONFIGURATION
# ============================================================================================================

src_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
out_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"

paths <- list(
  specimens = file.path(src_dir, "EmilyMorrisUrbanBeeSpecimenList.csv"),
  sites     = file.path(src_dir, "EmilyMorris-Locations-GPS.csv"),
  template  = file.path(src_dir, "DWC-2026-template.csv"),
  output    = file.path(out_dir, "BEEPR-EM-formatted-nov2026.txt"),        # file read by the integration script
  log       = file.path(out_dir, paste0("BEEPR-EM-formatting-log-", Sys.Date(), ".txt"))
)

RUN_TIME <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Dataset-level values
constants <- list(
  type                 = "PhysicalObject",
  language             = "en",
  license              = "http://creativecommons.org/licenses/by/4.0/legalcode",   # or CC0 / CC BY-NC
  rightsHolder         = "University of Puerto Rico",
  institutionID        = NA_character_,   # "<GRSciColl URL of MZUPRRP>" ?
  institutionCode      = "MZUPRRP",
  collectionCode       = "In",
  ownerInstitutionCode = "MZUPRRP",
  datasetName          = "SanJuanBees-EM",
  datasetID            = "SJB-EM",
  basisOfRecord        = "PreservedSpecimen",
  eventType            = "Survey",
  projectTitle         = "A Checklist of the Bee (Hymenoptera: Anthophila) Species of the San Juan Metropolitan Area, Puerto Rico",
  individualCount      = "1",
  lifeStage            = "adult",
  preparations         = "dry",
  continent            = "North America",
  islandGroup          = "Puerto Rico Archipelago",
  island               = "Puerto Rico",
  country              = "Puerto Rico",
  countryCode          = "PR",
  kingdom              = "Animalia",
  phylum               = "Arthropoda",
  class                = "Insecta",
  order                = "Hymenoptera",
  superfamily          = "Apoidea"
)

# Survey sites: coordinates confirmed by the survey authors; method and datum not documented
SITE_SOURCES  <- "Site coordinates provided by the survey authors (E. Adams, pers. comm. 2026)"
SITE_PROTOCOL <- "One point per survey site provided by the survey authors; recording method and datum not documented"

# Undated collection: "late april/early may" (2022) expressed as an ISO 8601 interval
VAGUE_DATES <- tibble::tribble(
  ~verbatim,              ~eventDate,                 ~remark,
  "late april/early may", "2022-04-15/2022-05-15",    "Collection date recorded as 'late April / early May'; interval approximated"
)

# Values of the "Collector" column that are not people
COLLECTOR_NOT_PERSON <- c("Bowl trap", "white")


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

is_blank    <- function(x) is.na(x) | str_squish(x) == ""
clean       <- function(x) { x <- str_squish(x); x[x %in% ""] <- NA_character_; x }
append_pipe <- function(existing, new) case_when(is.na(new) ~ existing, is.na(existing) ~ new,
                                                 TRUE ~ paste(existing, new, sep = " | "))

change_log <- tibble::tibble(row = integer(), recordNumber = character(), field = character(),
                             source_value = character(), new_value = character(), reason = character())
log_change <- function(idx, field, source_value, new_value, reason) {
  idx <- which(idx %in% TRUE)
  if (length(idx)) change_log <<- bind_rows(change_log, tibble::tibble(
    row = idx, recordNumber = em$recordNumber_src[idx], field = field,
    source_value = as.character(source_value[idx]), new_value = as.character(new_value[idx]), reason = reason))
}


# ============================================================================================================
# 2. IMPORT
# ============================================================================================================
# UTF-8-BOM: both files start with a byte-order mark that would otherwise end up in the first column name

read_src <- function(p) {
  x <- read.csv(p, fileEncoding = "UTF-8-BOM", colClasses = "character", na.strings = "", check.names = FALSE)
  names(x) <- str_squish(names(x))
  x[, names(x) != "", drop = FALSE]           # drop the unnamed empty columns
}

raw   <- read_src(paths$specimens)
sites <- read_src(paths$sites) %>% mutate(across(everything(), clean))
nrow(raw)   # 2385

# unnamed columns of the specimen list: only one note exists ("1 hb on conitre"), kept below
raw_all <- read.csv(paths$specimens, fileEncoding = "UTF-8-BOM", colClasses = "character", na.strings = "",
                    check.names = FALSE)
extra_notes <- apply(raw_all[, str_squish(names(raw_all)) == "", drop = FALSE], 1,
                     function(r) { r <- clean(r); if (all(is.na(r))) NA_character_ else paste(na.omit(r), collapse = " | ") })

em <- raw %>%
  transmute(
    verbatimEventDate_src = clean(`Date (mm/dd/yyyy)`),
    month_src             = clean(Month),
    year_src              = clean(Year),
    locationID            = clean(Location),
    recordNumber_src      = clean(`Bee ID Number`),
    where_src             = clean(`Where the bee currently is`),
    genus_src             = clean(`Bee Genus`),
    epithet_src           = clean(`Bee Species`),
    sex_src               = clean(Sex),
    collector_src         = clean(Collector),
    species_src           = clean(Species),
    extra_note            = extra_notes
  )


# ============================================================================================================
# 3. RECORD-LEVEL TERMS
# ============================================================================================================

out <- tibble::tibble(.rows = nrow(em))
for (f in names(constants)) out[[f]] <- constants[[f]]
out$modified <- RUN_TIME
out$occurrenceRemarks <- em$extra_note
out$materialEntityRemarks <- NA_character_

# 3.1 recordNumber: free-text notes moved out; repeated numbers get A/B by collection date ----
is_note <- !is.na(em$recordNumber_src) & str_detect(em$recordNumber_src, "\\s")
out$recordNumber <- if_else(is_note, NA_character_, em$recordNumber_src)
out$occurrenceRemarks <- append_pipe(out$occurrenceRemarks, if_else(is_note, em$recordNumber_src, NA_character_))
log_change(is_note, "recordNumber", em$recordNumber_src, rep(NA, nrow(em)), "Note, not a number: moved to occurrenceRemarks")

# 3.2 disposition / remarks from "Where the bee currently is" ----
where <- str_to_lower(coalesce(em$where_src, ""))
lost  <- str_detect(where, "lost") | is_note & str_detect(str_to_lower(em$recordNumber_src), "thrown away")
out$disposition <- case_when(lost ~ "missing", str_detect(where, "^upr") ~ "in collection", TRUE ~ NA_character_)
where_note <- if_else(!is.na(em$where_src) & !em$where_src %in% "UPR", paste0("Specimen location: ", em$where_src), NA_character_)
out$materialEntityRemarks <- append_pipe(out$materialEntityRemarks, where_note)

# 3.3 sex: Darwin Core vocabulary; notes moved to occurrenceRemarks ----
sex_l <- str_to_lower(coalesce(em$sex_src, ""))
out$sex <- case_when(sex_l == "female" ~ "female", sex_l == "male" ~ "male", TRUE ~ NA_character_)
sex_note <- !is.na(em$sex_src) & is.na(out$sex)
out$occurrenceRemarks <- append_pipe(out$occurrenceRemarks, if_else(sex_note, paste0("Sex: ", em$sex_src), NA_character_))
log_change(sex_note, "sex", em$sex_src, out$sex, "Note, not a sex: moved to occurrenceRemarks")

# 3.4 recordedBy / samplingProtocol ----
# "Bowl trap" is a method, not a collector; "white" (2 records) is probably a bowl colour but is not
# interpreted: it is kept in occurrenceRemarks. Several people are separated by " | " (Darwin Core).
not_person <- em$collector_src %in% COLLECTOR_NOT_PERSON
person <- if_else(not_person, NA_character_, em$collector_src)
person <- str_to_title(str_replace_all(person, "\\s*/\\s*", " | "))
out$recordedBy <- person
out$samplingProtocol <- case_when(em$collector_src %in% "Bowl trap" ~ "Bowl trap",
                                  !is.na(person)                  ~ "Insect net",
                                  TRUE                            ~ NA_character_)   # unknown when no collector
out$occurrenceRemarks <- append_pipe(out$occurrenceRemarks,
                                     if_else(em$collector_src %in% "white", "Collector field: 'white'", NA_character_))
log_change(!is.na(em$collector_src) & coalesce(person != em$collector_src, TRUE) & !em$collector_src %in% "Bowl trap",
           "recordedBy", em$collector_src, person, "Spelling / separator standardized, or not a person")


# ============================================================================================================
# 4. EVENT: DATES
# ============================================================================================================
# verbatimEventDate keeps the source text; eventDate/year/month/day are interpreted (mm/dd/yy).
# The date is more precise than the separate Month/Year columns and is used when they disagree.

out$verbatimEventDate <- em$verbatimEventDate_src
m <- str_match(coalesce(em$verbatimEventDate_src, ""), "^(\\d{1,2})/(\\d{1,2})/(\\d{2}|\\d{4})$")
mo <- as.integer(m[, 2]); dd <- as.integer(m[, 3]); yy <- as.integer(m[, 4]); yy <- if_else(yy < 100, 2000L + yy, yy)
iso <- if_else(!is.na(mo), sprintf("%04d-%02d-%02d", yy, mo, dd), NA_character_)
valid <- !is.na(iso) & !is.na(as.Date(iso, format = "%Y-%m-%d"))
if (any(!is.na(mo) & !valid)) stop("Impossible dates: ", paste(em$verbatimEventDate_src[!is.na(mo) & !valid], collapse = "; "))

vague <- match(str_to_lower(em$verbatimEventDate_src), VAGUE_DATES$verbatim)
out$eventDate <- coalesce(iso, VAGUE_DATES$eventDate[vague])
out$year  <- coalesce(as.character(yy), em$year_src)
out$month <- if_else(valid, as.character(mo), em$month_src)
out$day   <- if_else(valid, as.character(dd), NA_character_)
out$eventRemarks <- VAGUE_DATES$remark[vague]

conflict <- valid & ((!is.na(em$month_src) & as.integer(em$month_src) != mo) | (!is.na(em$year_src) & as.integer(em$year_src) != yy))
out$eventRemarks <- append_pipe(out$eventRemarks,
                                if_else(conflict, paste0("Source month/year columns (", em$month_src, "/", em$year_src, ") differ from the date; date used"), NA_character_))
log_change(conflict, "month", em$month_src, out$month, "Month column contradicts the full date; date used")
stopifnot(all(!is.na(out$eventDate)))


# ============================================================================================================
# 5. LOCATION
# ============================================================================================================

site <- match(em$locationID, sites$location)
out$locationID <- em$locationID
out$habitat    <- sites$habitat[site]
out$decimalLatitude  <- sites$latitude[site]
out$decimalLongitude <- sites$longitude[site]
has_site <- !is.na(out$decimalLatitude)
out$geodeticDatum        <- if_else(has_site, "not recorded", NA_character_)
out$georeferenceSources  <- if_else(has_site, SITE_SOURCES, NA_character_)
out$georeferenceProtocol <- if_else(has_site, SITE_PROTOCOL, NA_character_)
out$locationRemarks <- if_else(has_site, paste0("Survey site ", em$locationID, " (", sites$habitat[site], ")"),
                               paste0("Survey site ", em$locationID, "; coordinates not available from the survey authors"))
table(has_site)   # 39 specimens from sites PRB, STB, LP, CLL, LEV, 4RPB have no coordinates
# has_site
# FALSE  TRUE 
# 39  2346

# ============================================================================================================
# 6. IDENTIFICATION
# ============================================================================================================
# verbatimIdentification = the "Species" column as written. genus / specificEpithet keep the source
# spelling (corrected in script 03), but notes and placeholders are removed:
#   genus "lost while IDing", "unknown too destroyed", "Megachile?" -> empty (not identified to genus)
#   specificEpithet "sp.", "unknown" -> empty (identified to genus only)

out$verbatimIdentification <- em$species_src
genus_ok   <- !is.na(em$genus_src) & str_detect(em$genus_src, "^[A-Z][a-z]+$")
epithet_ok <- !is.na(em$epithet_src) & !str_to_lower(em$epithet_src) %in% c("sp", "sp.", "spp.", "unknown")
out$genus           <- if_else(genus_ok, em$genus_src, NA_character_)
out$specificEpithet <- if_else(genus_ok & epithet_ok, em$epithet_src, NA_character_)

genus_note <- !is.na(em$genus_src) & !genus_ok
out$identificationRemarks <- if_else(genus_note, paste0("Identification noted as: ", em$genus_src,
                                                        if_else(is.na(em$epithet_src), "", paste0(" ", em$epithet_src))),
                                     NA_character_)
out$identificationQualifier <- if_else(genus_note & str_detect(em$genus_src, "\\?$"), em$genus_src, NA_character_)
log_change(genus_note, "genus", em$genus_src, out$genus, "Note, not a genus: moved to identificationRemarks")
log_change(!is.na(em$epithet_src) & genus_ok & !epithet_ok, "specificEpithet", em$epithet_src, out$specificEpithet,
           "Placeholder, not an epithet")


# ============================================================================================================
# 7. REPEATED recordNumber: SUFFIX A / B BY COLLECTION DATE
# ============================================================================================================
# The same "Bee ID Number" was given to two different specimens (different date, species or sex).
# Each repeated number gets a letter in chronological order (A = earliest collection date, B = next);
# the original number is kept in occurrenceRemarks.

rep_tab <- tibble::tibble(row = seq_len(nrow(out)), recordNumber = out$recordNumber,
                          date = substr(out$eventDate, 1, 10)) %>%
  filter(!is.na(recordNumber)) %>%
  group_by(recordNumber) %>%
  filter(n() > 1) %>%
  arrange(date, row, .by_group = TRUE) %>%
  mutate(new = paste0(recordNumber, LETTERS[row_number()]), same_date = n_distinct(date) < n()) %>%
  ungroup()
if (any(rep_tab$same_date)) warning("Repeated recordNumber with the same date (row order used): ",
                                    paste(unique(rep_tab$recordNumber[rep_tab$same_date]), collapse = "; "))

idx <- seq_len(nrow(out)) %in% rep_tab$row
new_rn <- out$recordNumber; new_rn[rep_tab$row] <- rep_tab$new
out$occurrenceRemarks <- append_pipe(out$occurrenceRemarks, if_else(idx, paste0(
  "recordNumber changed from ", out$recordNumber, " to ", new_rn,
  ": the same number had been given to two specimens (A = earlier collection date, B = later)"), NA_character_))
log_change(idx, "recordNumber", out$recordNumber, new_rn, "Repeated number: letter added by collection date")
out$recordNumber <- new_rn
print(rep_tab %>% select(recordNumber, new, date), n = Inf)
# # A tibble: 12 × 3
# recordNumber new     date      
# <chr>        <chr>   <chr>     
#   1 EDTb20       EDTb20A 2023-03-14
# 2 EDTb20       EDTb20B 2023-04-18
# 3 HEMb12       HEMb12A 2023-01-18
# 4 HEMb12       HEMb12B 2023-04-18
# 5 PGb171       PGb171A 2023-08-01
# 6 PGb171       PGb171B 2023-08-29
# 7 PSJb6        PSJb6A  2023-01-11
# 8 PSJb6        PSJb6B  2023-03-14
# 9 UPR10        UPR10A  2022-07-04
# 10 UPR10        UPR10B  2022-07-20
# 11 UPR11        UPR11A  2022-07-04
# 12 UPR11        UPR11B  2022-07-20
stopifnot(!anyDuplicated(na.omit(out$recordNumber)))


# ============================================================================================================
# 8. occurrenceID
# ============================================================================================================
# Stable identifier built from the record number (same rule as script 04). The specimens without a
# record number (discarded after identification) are numbered by date and source row.

no_rn <- is.na(out$recordNumber)
seq_no_rn <- rank(paste(out$eventDate, sprintf("%05d", seq_len(nrow(out))))[no_rn], ties.method = "first")
out$occurrenceID <- paste0("urn:catalog:MZUPRRP:In:BeesOfSJ:", out$recordNumber)
out$occurrenceID[no_rn] <- sprintf("urn:catalog:MZUPRRP:In:BeesOfSJ:noRecordNumber-%02d", seq_no_rn)
stopifnot(!anyDuplicated(out$occurrenceID))


# ============================================================================================================
# 9. DARWIN CORE TEMPLATE AND EXPORT
# ============================================================================================================

dwc <- names(read.csv(paths$template, check.names = FALSE, nrows = 0))
not_dwc <- setdiff(names(out), dwc)
if (length(not_dwc)) stop("Columns not in the Darwin Core template: ", paste(not_dwc, collapse = ", "))
for (f in setdiff(dwc, names(out))) out[[f]] <- NA_character_
out <- out[, dwc]

out <- out %>% mutate(across(everything(), ~ str_squish(str_replace_all(as.character(.x), "[\r\n\t]+", " "))))
write.table(out, paths$output, row.names = FALSE, sep = "\t", quote = FALSE, na = "", fileEncoding = "UTF-8")
write.table(change_log, paths$log, row.names = FALSE, sep = "\t", quote = FALSE, na = "", fileEncoding = "UTF-8")

# read-back check: same number of rows and columns
back <- read.delim(paths$output, quote = "", colClasses = "character", na.strings = "", check.names = FALSE)
stopifnot(nrow(back) == nrow(raw), ncol(back) == length(dwc))

# Summary
cat("Specimens:", nrow(out), "\n")
cat("With coordinates:", sum(!is.na(out$decimalLatitude)), "| without:", sum(is.na(out$decimalLatitude)), "\n")
cat("Not identified to genus:", sum(is.na(out$genus)), "\n")
print(count(change_log, field, reason), n = Inf)

# # A tibble: 7 × 3
# field           reason                                                 n
# <chr>           <chr>                                              <int>
# 1 genus           Note, not a genus: moved to identificationRemarks      3
# 2 month           Month column contradicts the full date; date used      2
# 3 recordNumber    Note, not a number: moved to occurrenceRemarks         2
# 4 recordNumber    Repeated number: letter added by collection date      12
# 5 recordedBy      Spelling / separator standardized, or not a person     8
# 6 sex             Note, not a sex: moved to occurrenceRemarks            2
# 7 specificEpithet Placeholder, not an epithet                            9

table(has_site)
# has_site
# FALSE  TRUE 
# 39  2346 
# TRUE 2346, FALSE 39 (2330 with coordinates after script 03, which excludes the 16 not identified to genus)