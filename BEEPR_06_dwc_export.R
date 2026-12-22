##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 06 - Final Darwin Core export (run after script 05)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-12-22 (licenses authoritative; GRSciColl institutionID / collectionID)
#
#   PURPOSE
#   Prepares the deduplicated dataset for publication:
#     E1  Controlled vocabularies standardized (sex, lifeStage, occurrenceStatus, language, license)
#     E2  Dataset-level terms of the project records: license (the project table overrides the license
#         set at formatting), institutionID and collectionID (GRSciColl identifiers), collectionCode fixes
#     E3  Validation checks (identifiers, required terms, coordinates, dates, vocabularies)
#     E4  Two exports:
#           - occurrence file for the IPT / GBIF: PROJECT records only. Records that came from GBIF
#             (incl. iNaturalist) are already published on GBIF; publishing them again would
#             duplicate them there. They are cited through the GBIF download DOI instead.
#           - full integrated dataset (all records) for the datapaper supplement (e.g. Zenodo)
#     E5  Summaries for the datapaper (records by source, taxa, decades, georeferencing)
#
#   OUTPUTS (output/)
#     BEEPR_occurrence_IPT_<date>.txt     project records, Darwin Core terms that are not empty
#     BEEPR_occurrence_full_<date>.txt    all records, all Darwin Core terms + databaseSource
#     BEEPR_06_export_report_<date>.xlsx  checks, changes, licenses, summaries
#
##############################################################################################################


# ============================================================================================================
# 0. CONFIGURATION
# ============================================================================================================

library(dplyr)
library(stringr)
library(purrr)
library(tibble)
library(writexl)

base_dir   <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
src_dir    <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES"
output_dir <- file.path(base_dir, "output")

input_file <- sort(list.files(output_dir, pattern = "^BEEPR_05_dedup_\\d{4}-\\d{2}-\\d{2}\\.txt$", full.names = TRUE),
                   decreasing = TRUE)[1]
template_file <- file.path(src_dir, "DWC-2026-template.csv")

RUN_DATE <- Sys.Date()
RUN_TIME <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

PROJECT_SOURCES <- c("MZUPRRP", "MEBT", "SaraPrado_PC", "Bees_Of_SJ")

# Records that came from GBIF (incl. iNaturalist) in the IPT file?
#   FALSE: project records only (no duplication on GBIF); the corrected GBIF records are published
#          in the full file (e.g. Zenodo, registered as a GBIF derived dataset)
#   TRUE : all records; the GBIF records keep their own occurrenceID, license and rightsHolder, so
#          GBIF can cluster them with the original records. The dataset license must then be the
#          most restrictive one of the records (CC BY-NC).
INCLUDE_GBIF_RECORDS_IN_IPT <- FALSE

# Licenses of the PROJECT records, per source (agreed with the data holders, December 2026).
# This table is authoritative: it OVERRIDES the license written by the formatting scripts (01),
# e.g. CC BY set for Bees_Of_SJ in script 01-EM. A license is required by GBIF; the IPT export
# is written only when all of them are filled in.
# MEBT already states "not-for-profit use only" in accessRights, which corresponds to CC BY-NC.
CC0      <- "http://creativecommons.org/publicdomain/zero/1.0/legalcode"
CC_BY    <- "http://creativecommons.org/licenses/by/4.0/legalcode"
CC_BY_NC <- "http://creativecommons.org/licenses/by-nc/4.0/legalcode"
project_licenses <- tribble(
  ~databaseSource, ~license,
  "MZUPRRP",       CC_BY_NC,
  "MEBT",          CC_BY_NC,
  "SaraPrado_PC",  CC_BY_NC,
  "Bees_Of_SJ",    CC_BY_NC
)

# institutionID and collectionID of the project institutions: GRSciColl identifiers (URLs), not names.
# Matched on institutionCode, so the Bees_Of_SJ specimens (institutionCode MZUPRRP) are covered.
# NA = left as it is. The S. Prado collection (private, no institutionCode) gets none.
#   MZUPRRP institution : University of Puerto Rico at Rio Piedras (GRSciColl institution code UPRRP)
#   MZUPRRP collection  : UPRRP Zoological Museum (GRSciColl collection code MZUPRRP)
institution_ids <- tribble(
  ~institutionCode, ~institutionID,
  "MZUPRRP",        "https://scientific-collections.gbif.org/institution/4a6f1f3a-e5da-4cc1-bf9d-a5672f807c20",
  "MEBT",           NA_character_
)

collection_ids <- tribble(
  ~institutionCode, ~collectionID,
  "MZUPRRP",        "https://scientific-collections.gbif.org/collection/dc021441-507a-40b8-a76f-7d3039add5a2",
  "MEBT",           NA_character_
)

# collectionCode typos of the project records: wrong value = correct value
collection_code_fixes <- c("ln" = "In")   # lowercase L instead of "In" (89 MZUPRRP records)

# No placeholder left in the identifiers
stopifnot(!any(str_detect(c(institution_ids$institutionID, collection_ids$collectionID), "[<>]"), na.rm = TRUE))

PR_BBOX <- list(lat = c(17.6, 18.75), lon = c(-68.1, -65.0))


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

is_blank    <- function(x) is.na(x) | str_squish(as.character(x)) == ""
empty_to_na <- function(x) { x <- str_squish(as.character(x)); x[x %in% ""] <- NA_character_; x }
as_num      <- function(x) suppressWarnings(as.numeric(x))
append_pipe <- function(existing, new) {
  existing <- empty_to_na(existing); new <- empty_to_na(new)
  case_when(is.na(new) ~ existing, is.na(existing) ~ new, TRUE ~ paste(existing, new, sep = " | "))
}
write_tab <- function(data, path) {
  data <- mutate(data, across(everything(), as.character),
                 across(everything(), ~ str_squish(str_replace_all(.x, "[\r\n\t]+", " "))))
  write.table(data, path, sep = "\t", quote = FALSE, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  back <- read.delim(path, quote = "", na.strings = "", colClasses = "character", check.names = FALSE)
  stopifnot(nrow(back) == nrow(data), ncol(back) == ncol(data))
}

# Change log: every value changed by this script
changes <- tibble(occurrenceID = character(), field = character(), old = character(), new = character(), note = character())
set_field <- function(data, idx, field, value, note) {
  idx   <- idx %in% TRUE
  value <- rep_len(as.character(value), nrow(data))
  old   <- data[[field]]
  hit   <- idx & (is.na(old) != is.na(value) | (!is.na(old) & !is.na(value) & old != value))
  if (any(hit)) {
    changes <<- bind_rows(changes, tibble(occurrenceID = data$occurrenceID[hit], field = field,
                                          old = old[hit], new = value[hit], note = note))
    data[[field]][hit] <- value[hit]
    data$modified[hit] <- RUN_TIME
  }
  data
}

# Validation checks: severity "error" blocks the IPT export, "warning" is reported only
checks <- tibble(check = character(), severity = character(), n_records = integer(),
                 n_project = integer(), examples = character())
blocking <- rep(FALSE, 0)            # records failing an "error" check (filled below)
add_check <- function(name, fail, severity = "error") {
  fail <- fail %in% TRUE
  checks <<- add_row(checks, check = name, severity = severity, n_records = sum(fail),
                     n_project = sum(fail & project), examples = paste(head(df$occurrenceID[fail], 5), collapse = "; "))
  if (severity == "error") blocking <<- blocking | fail
}


# ============================================================================================================
# 2. IMPORT
# ============================================================================================================

message("Input: ", input_file)
df <- read.delim(input_file, sep = "\t", quote = "", na.strings = "", colClasses = "character",
                 fileEncoding = "UTF-8", check.names = FALSE)
N <- nrow(df)
listDC <- names(read.csv(template_file, check.names = FALSE, nrows = 0, fileEncoding = "UTF-8"))
stopifnot("databaseSource" %in% names(df), all(listDC %in% names(df)))
message(N, " records")


# ============================================================================================================
# 3. E1: CONTROLLED VOCABULARIES
# ============================================================================================================

# sex: Darwin Core / GBIF vocabulary (female, male, hermaphrodite); undetermined -> empty
sex_l <- str_to_lower(str_squish(df$sex))
sex_new <- case_when(sex_l %in% c("female", "f") ~ "female",
                     sex_l %in% c("male", "m")   ~ "male",
                     sex_l %in% "hermaphrodite"  ~ "hermaphrodite",
                     TRUE                        ~ NA_character_)
undetermined <- !is.na(df$sex) & is.na(sex_new)
df <- set_field(df, undetermined, "occurrenceRemarks",
                append_pipe(df$occurrenceRemarks, paste0("Sex given as '", df$sex, "' by the source")), "Sex not determined")
df <- set_field(df, !is.na(df$sex), "sex", sex_new, "Sex vocabulary (female / male)")

# lifeStage: spelling variants of "adult"
ls_l <- str_to_lower(str_squish(df$lifeStage))
df <- set_field(df, ls_l %in% c("adult", "adulto", "adut", "adults", "imago"), "lifeStage", "adult", "lifeStage vocabulary")

# occurrenceStatus: "present" (all records are presence records)
df <- set_field(df, TRUE, "occurrenceStatus", "present", "occurrenceStatus vocabulary")

# language: ISO 639-1 lower case
df <- set_field(df, !is.na(df$language), "language", str_to_lower(str_squish(df$language)), "language code in lower case")

# license: GBIF codes written as the Creative Commons URLs
lic_map <- c(CC0_1_0 = CC0, CC_BY_4_0 = CC_BY, CC_BY_NC_4_0 = CC_BY_NC)
is_code <- df$license %in% names(lic_map)
df <- set_field(df, is_code, "license", unname(lic_map[df$license]), "GBIF license code written as URL")


# ============================================================================================================
# 4. E2: DATASET-LEVEL TERMS OF THE PROJECT RECORDS
# ============================================================================================================

project <- df$databaseSource %in% PROJECT_SOURCES

# license: the project table is authoritative (overrides the license set by the formatting scripts)
k   <- match(df$databaseSource, project_licenses$databaseSource)
lic <- project_licenses$license[k]
df  <- set_field(df, project & !is.na(lic) & (is_blank(df$license) | df$license != lic),
                 "license", lic, "License of the project dataset")

# institutionID and collectionID: GRSciColl identifiers, matched on institutionCode
k <- match(df$institutionCode, institution_ids$institutionCode)
df <- set_field(df, project & !is.na(k) & !is.na(institution_ids$institutionID[k]), "institutionID",
                institution_ids$institutionID[k], "institutionID written as the GRSciColl identifier")

k <- match(df$institutionCode, collection_ids$institutionCode)
df <- set_field(df, project & !is.na(k) & !is.na(collection_ids$collectionID[k]), "collectionID",
                collection_ids$collectionID[k], "collectionID written as the GRSciColl identifier")

# collectionCode typos (table collection_code_fixes, section 0)
fix <- project & df$collectionCode %in% names(collection_code_fixes)
df  <- set_field(df, fix, "collectionCode", unname(collection_code_fixes[df$collectionCode]),
                 "collectionCode typo corrected")

# Two specimens borrowed by S. Prado from the Natural History Museum of Los Angeles County
lacm <- df$occurrenceID %in% c("urn:catalog:SGP:BEEPR:0001", "urn:catalog:SGP:BEEPR:0002")
df <- set_field(df, lacm, "institutionCode", "LACM", "Specimen held at LACM (borrowed by S. Prado)")
df <- set_field(df, lacm, "occurrenceRemarks",
                append_pipe(df$occurrenceRemarks, "Specimen of the Natural History Museum of Los Angeles County, borrowed by S. Prado"),
                "Origin of the specimen")

# institutionID and collectionID must be identifiers (URL / URN): names written there by the sources
# ("University of Puerto Rico", "Insect") are removed; the institution and collection stay
# identified by institutionCode and collectionCode
not_id <- project & !is_blank(df$institutionID) & !str_detect(df$institutionID, "^(https?://|urn:)")
df <- set_field(df, not_id, "institutionID", NA, "Institution name, not an identifier: removed (institutionCode kept)")
not_cid <- project & !is_blank(df$collectionID) & !str_detect(df$collectionID, "^(https?://|urn:)")
df <- set_field(df, not_cid, "collectionID", NA, "Collection name, not an identifier: removed (collectionCode kept)")


# ============================================================================================================
# 5. E3: VALIDATION CHECKS
# ============================================================================================================

blocking <- rep(FALSE, nrow(df))
lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
unc <- as_num(df$coordinateUncertaintyInMeters)
has_xy <- !is.na(lat) & !is.na(lon)
iso_part <- "\\d{4}(-\\d{2}(-\\d{2}(T[0-9:.]+(Z|[+-]\\d{2}:?\\d{2})?)?)?)?"
iso_ok   <- str_detect(coalesce(df$eventDate, ""), paste0("^", iso_part, "(/", iso_part, ")?$"))
single_day <- str_match(coalesce(df$eventDate, ""), "^(\\d{4})-(\\d{2})-(\\d{2})(T|$)")

add_check("occurrenceID missing", is_blank(df$occurrenceID))
add_check("occurrenceID duplicated", duplicated(df$occurrenceID) | duplicated(df$occurrenceID, fromLast = TRUE))
add_check("basisOfRecord not in the Darwin Core vocabulary",
          !df$basisOfRecord %in% c("PreservedSpecimen", "HumanObservation", "MaterialSample", "MaterialCitation",
                                   "MachineObservation", "LivingSpecimen", "FossilSpecimen", "Occurrence"))
add_check("scientificName missing", is_blank(df$scientificName))
add_check("taxonRank not in the vocabulary", !df$taxonRank %in% c("species", "subspecies", "subgenus", "genus"))
add_check("countryCode not PR", !df$countryCode %in% "PR")
add_check("only one of the two coordinates given", xor(!is.na(lat), !is.na(lon)))
add_check("coordinates outside Puerto Rico",
          has_xy & !(between(lat, PR_BBOX$lat[1], PR_BBOX$lat[2]) & between(lon, PR_BBOX$lon[1], PR_BBOX$lon[2])))
add_check("coordinates without geodeticDatum", has_xy & is_blank(df$geodeticDatum))
add_check("coordinateUncertaintyInMeters zero or negative", !is.na(unc) & unc <= 0)
add_check("coordinates without uncertainty", has_xy & is.na(unc), "warning")
add_check("eventDate not ISO 8601", !is_blank(df$eventDate) & !iso_ok)
add_check("eventDate disagrees with year/month/day",
          !is.na(single_day[, 1]) & !is_blank(df$year) & !is_blank(df$month) & !is_blank(df$day) &
            (as.integer(single_day[, 2]) != as.integer(df$year) | as.integer(single_day[, 3]) != as.integer(df$month) |
               as.integer(single_day[, 4]) != as.integer(df$day)))
add_check("no date", is_blank(df$eventDate) & is_blank(df$year), "warning")
add_check("no coordinates", !has_xy, "warning")
add_check("sex not in the vocabulary", !is.na(df$sex) & !df$sex %in% c("female", "male", "hermaphrodite"))
add_check("license missing", is_blank(df$license) & (project | INCLUDE_GBIF_RECORDS_IN_IPT))
add_check("license not a Creative Commons URL",
          !is_blank(df$license) & !df$license %in% c(CC0, CC_BY, CC_BY_NC), "warning")
add_check("project license differs from the project table",
          project & df$license != project_licenses$license[match(df$databaseSource, project_licenses$databaseSource)])
add_check("institutionID or collectionID with a placeholder", str_detect(coalesce(df$institutionID, ""), "[<>]") |
            str_detect(coalesce(df$collectionID, ""), "[<>]"))
add_check("text 'NA' used as a value", apply(df[, listDC] == "NA", 1, any, na.rm = TRUE), "warning")

print(checks, n = Inf)


# ============================================================================================================
# 6. E4: EXPORTS
# ============================================================================================================

df_full <- df[, c(listDC, "databaseSource")]
write_tab(df_full, file.path(output_dir, paste0("BEEPR_occurrence_full_", RUN_DATE, ".txt")))

# IPT / GBIF: project records (+ GBIF records if INCLUDE_GBIF_RECORDS_IN_IPT), non-empty Darwin Core terms
ipt_rows <- if (INCLUDE_GBIF_RECORDS_IN_IPT) rep(TRUE, nrow(df)) else project
ipt <- df[ipt_rows, listDC]
ipt <- ipt[, colSums(!is.na(ipt)) > 0, drop = FALSE]
if (any(blocking & ipt_rows)) {
  warning("IPT file NOT written: ", sum(blocking & ipt_rows), " records of the IPT file fail a blocking check ",
          "(see report sheet 'checks').")
} else {
  write_tab(ipt, file.path(output_dir, paste0("BEEPR_occurrence_IPT_", RUN_DATE, ".txt")))
  message("IPT file written: ", nrow(ipt), " records, ", ncol(ipt), " Darwin Core terms")
  ipt_licenses <- unique(na.omit(ipt$license))
  message("Licenses in the IPT file: ", paste(ipt_licenses, collapse = " ; "),
          if (CC_BY_NC %in% ipt_licenses) " -> the dataset license must be CC BY-NC 4.0" else "")
}


# ============================================================================================================
# 7. E5: SUMMARIES FOR THE DATAPAPER
# ============================================================================================================

yr <- suppressWarnings(as.integer(coalesce(df$year, substr(df$eventDate, 1, 4))))
species_level <- df$taxonRank %in% c("species", "subspecies")
# name without authorship: "Genus epithet" (qualified names such as "Centris cf. lanipes" kept whole)
no_authorship <- str_squish(str_remove(df$scientificName, "\\s+\\(?[A-Z][^()]*\\d{4}\\)?$"))
taxon <- if_else(species_level & is_blank(df$identificationQualifier), word(df$scientificName, 1, 2), no_authorship)
tx <- tibble(family = df$family, genus = df$genus, taxon, species_level, taxonRank = df$taxonRank, year = yr,
             databaseSource = df$databaseSource)

summaries <- list(
  by_source  = count(df, databaseSource, name = "n_records") %>% arrange(desc(n_records)),
  by_basis   = count(df, basisOfRecord, name = "n_records") %>% arrange(desc(n_records)),
  by_family  = tx %>% group_by(family) %>%
                 summarise(n_records = n(), n_genera = n_distinct(genus),
                           n_species = n_distinct(taxon[species_level]), .groups = "drop"),
  taxa       = tx %>%
                 group_by(family, genus, taxon, taxonRank) %>%
                 summarise(n_records = n(), first_year = suppressWarnings(min(year, na.rm = TRUE)),
                           last_year = suppressWarnings(max(year, na.rm = TRUE)),
                           sources = paste(sort(unique(databaseSource)), collapse = " / "), .groups = "drop") %>%
                 mutate(across(c(first_year, last_year), ~ if_else(is.infinite(.x), NA_real_, as.numeric(.x)))) %>%
                 arrange(family, genus, taxon),
  by_decade  = tibble(decade = floor(yr / 10) * 10, databaseSource = df$databaseSource) %>%
                 count(decade, databaseSource) %>% arrange(decade),
  georeferencing = tibble(class = case_when(!has_xy ~ "no coordinates",
                                            is.na(unc) ~ "coordinates, no uncertainty",
                                            unc <= 100 ~ "<= 100 m",
                                            unc <= 1000 ~ "100 m - 1 km",
                                            unc <= 10000 ~ "1 - 10 km",
                                            TRUE ~ "> 10 km")) %>% count(class, name = "n_records"),
  by_municipality = count(df, municipality = county, name = "n_records") %>% arrange(desc(n_records)),
  licenses   = count(df, databaseSource, license, name = "n_records")
)

completeness <- tibble(term = listDC,
                       n_filled_all = map_int(listDC, ~ sum(!is_blank(df[[.x]]))),
                       n_filled_project = map_int(listDC, ~ sum(!is_blank(df[[.x]][project])))) %>%
  mutate(in_IPT_file = n_filled_project > 0)

write_xlsx(c(list(checks = checks,
                  changes_summary = count(changes, field, note, name = "n_values"),
                  changes = changes,
                  term_completeness = completeness),
             summaries,
             list(session = tibble(item = c("R", "input file", "run time", "records", "project records"),
                                   value = c(R.version.string, basename(input_file), RUN_TIME, N, sum(project))))),
           file.path(output_dir, paste0("BEEPR_06_export_report_", RUN_DATE, ".xlsx")))

message("Done: ", N, " records in the full file; ", sum(ipt_rows), " records selected for the IPT.")

# Done: 5414 records in the full file; 3273 records selected for the IPT.
