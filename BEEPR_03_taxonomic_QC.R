##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 03 - Taxonomic quality control (run before georeferencing)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-11-26
#
#   PURPOSE
#   Validates the identification of every record of the integrated dataset and standardizes the
#   Darwin Core taxonomic terms. The project nomenclature dictionary is authoritative for names;
#   the GBIF Backbone Taxonomy and ITIS are used to validate names and complete the classification,
#   but never change a validated name.
#
#   QUALITY CONTROL STEPS
#     QC1  Records not identified to genus                                   -> excluded
#     QC2  BOLD records duplicating MZUPRRP specimens (BEEPR project)         -> excluded
#     QC3  BOLD BIN codes used as names replaced by the identification
#     QC4  Re-identifications: iNaturalist records verified on photographs + any other record
#          re-identified by the author (specimens, photographs), keyed by occurrenceID
#     QC5  Empty scientificName rebuilt from genus/specificEpithet; verbatimIdentification completed
#     QC6  Names standardized with the nomenclature dictionary               -> "-" entries excluded
#     QC7  Names checked against the Puerto Rico bee checklist               (flag)
#     QC8  Names validated against the GBIF Backbone Taxonomy and ITIS       (flag)
#     QC9  Darwin Core taxonomic terms reconciled (internal / GBIF / ITIS / expert decisions)
#     QC10 Documentation: scientificName, taxonRank, identificationQualifier, scientificNameID,
#          taxonRemarks, modified
#
#   RULES
#   - Records are removed only in QC1, QC2 and QC6, always through exclude_records(); every
#     removed record is exported with the step and the reason.
#   - The script stops (with instructions) when a manual input is missing or incomplete:
#     iNaturalist corrections file (QC4), names absent from the dictionary (QC6).
#   - Qualified names (cf., aff., sp. near, sp. nov.) are KEPT in scientificName as working
#     species-level concepts (e.g. "Centris cf. lanipes"), so that they can be listed in the
#     checklist of taxa needing revision; the qualifier is also given in identificationQualifier.
#     Set KEEP_QUALIFIER_IN_NAME <- FALSE to reduce them to the genus instead.
#   - External lookups are cached in output/external_taxonomy_lookups.rds so that the results
#     are reproducible; set REFRESH_EXTERNAL <- TRUE to query GBIF and ITIS again.
#
#   MANUAL INPUTS (input/)
#     unique_scientificNames_corrected.xlsx : TAXON_ERRORS | TAXON_DICO ("-" = delete) | Justification
#     wildBeeChecklist_PR_updated.xlsx      : scientificName | synonym_note | in_2008_checklist | source
#     BEEPR_reidentifications.xlsx          : occurrenceID | old_scientificName | new_scientificName |
#                                             identifiedBy | dateIdentified | identificationRemarks
#                                             (an empty template is created on the first run)
#   Datasets/
#     BEEPR-GBIF-iNat-difID-CORRECTED.xlsx  : catalogNumber | old_scientificName | new_scientificName
#   + the two tables in section 0.3 (taxonomic notes, expert decisions)
#
#   OUTPUTS (output/)
#     BEEPR_03_taxonQC_<date>.txt                   Darwin Core dataset -> input of script 04 (georeferencing)
#     BEEPR_03_taxonQC_full_<date>.txt              same records with all QC / provenance columns
#     BEEPR_03_taxonQC_excluded_<date>.xlsx         excluded records with step and reason
#     BEEPR_03_taxonQC_report_<date>.xlsx           counts per step, name crosswalk, items to review,
#                                                   inputs (md5) and package versions
#
##############################################################################################################


# ============================================================================================================
# 0. CONFIGURATION
# ============================================================================================================

# 0.1 Packages ----
library(dplyr)
library(stringr)
library(purrr)
library(tibble)
library(readxl)
library(writexl)
library(fuzzyjoin)
library(rgbif)   # >= 3.9.0 (GBIF species match API v2 with checklistKey)
library(ritis)   # >= 1.0.0

if (packageVersion("rgbif") < "3.9.0") stop("rgbif >= 3.9.0 is required (install.packages('rgbif')).")

# 0.2 Paths and parameters ----
base_dir   <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
input_dir  <- file.path(base_dir, "input")
output_dir <- file.path(base_dir, "output")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

paths <- list(
  data             = file.path(base_dir,  "BEEPR-ALLcombined-nov2026.txt"),
  dictionary       = file.path(input_dir, "unique_scientificNames_corrected.xlsx"),
  checklist        = file.path(input_dir, "wildBeeChecklist_PR_updated.xlsx"),
  inat_to_review   = file.path(base_dir,  "BEEPR-GBIF-iNat-difID.xlsx"),
  inat_corrections = file.path(base_dir,  "BEEPR-GBIF-iNat-difID-CORRECTED.xlsx"),
  reidentifications = file.path(input_dir, "BEEPR_reidentifications.xlsx"),
  cache            = file.path(output_dir, "external_taxonomy_lookups.rds")
)

RUN_DATE         <- Sys.Date()
RUN_TIME         <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
REFRESH_EXTERNAL <- FALSE                                     # TRUE = query GBIF and ITIS again
GBIF_BACKBONE    <- "d7dddbf4-2cf0-4f39-9b2a-bb099caae36c"    # GBIF Backbone Taxonomy (not COL XR)
CHECKLIST_REF    <- "Genaro & Franz 2008, updated"
WITH_AUTHORSHIP  <- TRUE                                      # scientificName = name + authorship
KEEP_QUALIFIER_IN_NAME <- TRUE                                # "Centris cf. lanipes" stays the scientificName

inat <- list(
  not_reviewed    = c("Apis mellifera", "Xylocopa mordax"),   # unmistakable species in Puerto Rico
  verifier        = "Elif Kardas",
  date_identified = "2026-08-25T13:05:35Z",
  remark          = "Identification modified after examination of the photographs of the iNaturalist record (see references)."
)

taxon_fields <- c("order", "family", "subfamily", "tribe", "genus", "subgenus",
                  "specificEpithet", "scientificNameAuthorship")

# 0.3 Homemade taxonomic decisions ----
# Most homemade verifications live in the two input files:
#   - dictionary Justification of a CHANGED name (e.g. Centris nigerrima -> Centris decolorata)
#     -> copied into taxonRemarks of the records concerned;
#   - dictionary Justification of an UNCHANGED name (e.g. Centris cf. lanipes -> Centris cf. lanipes)
#     -> taxon note, copied into taxonRemarks of every record of the taxon;
#   - checklist in_2008_checklist / source -> taxa added since Genaro & Franz (2008) documented.
# The table below only holds taxon notes that are NOT already written in these files.
taxon_notes_manual <- tribble(
  ~validated_name,                 ~note,
  "Brachymelecta tibialis",        "Genus placement follows Onuferko, Packer & Genaro (2021), in which Xeromelecta was synonymized under Brachymelecta; retained even where external backbones use another treatment.",
  "Megachile (Pseudocentron)",     "Identified to genus (subgenus) level; external backbones may parse Pseudocentron as a separate taxon.",
  "Lasioglossum (Dialictus)",      "Identified to genus (subgenus) level; external backbones may parse Dialictus as a separate taxon.",
  "Hylaeus sp. nov.",              "Undescribed species; external validation applies to the genus only.",
  "Exomalopsis sp. near bahamica", "Identification close to Exomalopsis bahamica; external validation applies to the genus only."
  )

# Expert decisions override GBIF / ITIS / internal values for a field.
# level = "taxon" (dictionary name) or "genus" (all names of the genus).
# This is also where conflicts listed in the report sheet "fields_to_review" are resolved.
gibbs_2018 <- "Gibbs (2018), European Journal of Taxonomy 400"
expert_decisions <- tribble(
  ~level,  ~name,                        ~field,                     ~value,           ~reference,
  "taxon", "Lasioglossum genaroi",       "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum enatum",        "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum dispersum",     "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum monense",       "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum amona",         "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum ferrerii",      "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum gundlachii",    "subgenus",                 "Dialictus",      gibbs_2018,
  "taxon", "Lasioglossum eickwortellum", "subgenus",                 "Habralictellus", gibbs_2018,
  "taxon", "Lasioglossum rufopanticis",  "subgenus",                 "Habralictellus", gibbs_2018,
  "taxon", "Lasioglossum rufopanticis",  "scientificNameAuthorship", "(Engel, 2001)",  paste0(gibbs_2018, " (described in Habralictellus)"),
  "taxon", "Centris smithii",            "subgenus",                 "Centris",        "Moure et al. (2007); Vivallo (2020), Zootaxa 4729",
  "taxon", "Augochlora boriquena",       "scientificNameAuthorship", "Genaro, 2016",   "Genaro (2016), Novitates Caribaea 10 (original description)",
  "genus", "Anthophora",                 "family",                   "Apidae",         "Michener (2007), The Bees of the World",
  "genus", "Hylaeus",                    "tribe",                    "Hylaeini",       "Current Colletidae classification",
  "taxon", "Brachymelecta tibialis",     "scientificNameAuthorship", "(Fabricius, 1793)", "Onuferko, Packer & Genaro (2021)",
  "genus", "Agapostemon",                "tribe",                    "Caenohalictini",    "Michener (2007), The Bees of the World",
  "taxon", "Hylaeus sp. nov.",           "subgenus",                 "Hylaeana",          "Michener (2007), The Bees of the World"
  )


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

# 1.1 Generic helpers ----
is_blank    <- function(x) is.na(x) | str_squish(as.character(x)) == ""
empty_to_na <- function(x) { x <- str_squish(as.character(x)); x[x %in% ""] <- NA_character_; x }
col_chr     <- function(data, col) if (col %in% names(data)) empty_to_na(data[[col]]) else rep(NA_character_, nrow(data))
same        <- function(a, b) !is.na(a) & !is.na(b) & str_to_lower(a) == str_to_lower(b)

append_pipe <- function(existing, new) {
  existing <- empty_to_na(existing); new <- empty_to_na(new)
  case_when(is.na(new) ~ existing, is.na(existing) ~ new, TRUE ~ paste(existing, new, sep = " | "))
}

# Tab-delimited export without line breaks or tabs inside cells
write_tab <- function(data, path) {
  data <- mutate(data, across(where(is.character), ~ str_squish(str_replace_all(.x, "[\r\n\t]+", " "))))
  write.table(data, path, sep = "\t", quote = FALSE, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  back <- read.delim(path, quote = "", na.strings = "", colClasses = "character", check.names = FALSE)
  stopifnot(nrow(back) == nrow(data), ncol(back) == ncol(data))
  invisible(path)
}

# 1.2 QC log and exclusions ----
qc_log   <- tibble(step = character(), description = character(), n_before = integer(),
                   n_after = integer(), n_removed = integer(), n_modified = integer())
excluded <- tibble()

log_step <- function(step, description, n_before, n_after = n_before, n_modified = NA) {
  qc_log <<- add_row(qc_log, step = step, description = description,
                     n_before = as.integer(n_before), n_after = as.integer(n_after),
                     n_removed = as.integer(n_before - n_after), n_modified = as.integer(n_modified))
  message(sprintf("[%s] %s: %d -> %d records%s", step, description, n_before, n_after,
                  if (is.na(n_modified)) "" else sprintf(" (%d modified)", n_modified)))
}

exclude_records <- function(data, remove, step, reason, description) {
  remove <- remove %in% TRUE
  reason <- rep_len(reason, nrow(data))
  excluded <<- bind_rows(excluded, data[remove, ] %>%
                           mutate(across(everything(), as.character),
                                  exclusion_step = step, exclusion_reason = reason[remove]))
  log_step(step, description, nrow(data), sum(!remove))
  data[!remove, ]
}

# 1.3 Name parsing ----
# Splits a validated name into Darwin Core parts. base_name = name without qualifier, i.e. the
# taxon to which the record is reliably identified (used for external validation).
QUALIFIER_REGEX <- "\\s+(cf\\.?|aff\\.?|sp\\.?\\s+near|sp\\.?\\s+nov\\.?)(\\s+[a-z][a-z-]*)?$"

parse_name <- function(x) {
  x         <- str_squish(x)
  qualifier <- str_squish(str_extract(x, QUALIFIER_REGEX))
  base      <- str_squish(str_remove(x, QUALIFIER_REGEX))
  genus     <- word(base, 1)
  subgenus  <- str_match(base, "\\(([^)]+)\\)")[, 2]
  no_sub    <- str_squish(str_remove(base, "\\s*\\([^)]+\\)"))
  n_words   <- str_count(no_sub, "\\S+")
  second    <- word(no_sub, 2)
  is_sp     <- !is.na(second) & str_detect(second, "^spp?\\.?$")          # "Genus sp."
  genus_lvl <- if_else(is.na(subgenus), genus, paste0(genus, " (", subgenus, ")"))
  base      <- if_else(is_sp, genus_lvl, base)

  tibble(
    base_name       = base,
    genus_parsed    = genus,
    subgenus_parsed = subgenus,
    epithet_parsed  = if_else(n_words %in% 2:3 & !is_sp, second, NA_character_),
    qualifier       = qualifier,
    rank_parsed     = case_when(n_words == 2 & !is_sp ~ "species",
                                n_words == 3          ~ "subspecies",
                                !is.na(subgenus)      ~ "subgenus",
                                TRUE                  ~ "genus"),
    # name sent to GBIF / ITIS: subgenus kept only for subgenus-level names
    lookup_name     = if_else(n_words == 1 & !is.na(subgenus), base, if_else(is_sp, genus, no_sub))
  )
}

# 1.4 External lookups ----
get_col <- function(data, col) if (col %in% names(data)) as.character(data[[col]]) else rep(NA_character_, nrow(data))

# GBIF Backbone Taxonomy, species match API v2 (one batched request)
gbif_lookup <- function(names) {
  raw <- as_tibble(name_backbone_checklist(name_data = data.frame(scientificName = names),
                                           kingdom = "Animalia", checklistKey = GBIF_BACKBONE))
  query <- if ("verbatim_name" %in% names(raw)) raw$verbatim_name else names
  stopifnot(length(query) == nrow(raw))
  tibble(
    query = query,
    gbif_usageKey = get_col(raw, "usageKey"),         gbif_name       = get_col(raw, "canonicalName"),
    gbif_authorship = get_col(raw, "authorship"),     gbif_rank       = get_col(raw, "rank"),
    gbif_status = get_col(raw, "status"),             gbif_matchType  = get_col(raw, "matchType"),
    gbif_confidence = get_col(raw, "confidence"),     gbif_accepted   = get_col(raw, "acceptedScientificName"),
    gbif_order = get_col(raw, "order"),               gbif_family     = get_col(raw, "family"),
    gbif_subfamily = get_col(raw, "subfamily"),       gbif_tribe      = get_col(raw, "tribe"),
    gbif_subgenus = get_col(raw, "subgenus"),         gbif_accessed   = as.character(RUN_DATE)
  ) %>% distinct(query, .keep_all = TRUE)
}

# ITIS: exact name, accepted name, authorship and full hierarchy (one name at a time)
itis_lookup_one <- function(name) {
  Sys.sleep(0.25)
  out  <- tibble(query = name, itis_accessed = as.character(RUN_DATE))
  hits <- tryCatch(search_scientific(name), error = function(e) NULL)
  if (is.null(hits) || nrow(hits) == 0 || !"combinedName" %in% names(hits)) {
    return(mutate(out, itis_status = "not_found"))
  }
  exact <- hits[!is.na(hits$combinedName) & hits$combinedName == name, ]
  if (nrow(exact) == 0) {
    return(mutate(out, itis_status = "no_exact_match",
                  itis_name = paste(head(unique(hits$combinedName), 3), collapse = " | ")))
  }
  tsn  <- as.character(exact$tsn[1])
  acc  <- tryCatch(accepted_names(tsn), error = function(e) NULL)
  hier <- tryCatch(hierarchy_full(tsn), error = function(e) NULL)
  rank_value <- function(r) {
    if (is.null(hier) || nrow(hier) == 0) return(NA_character_)
    v <- hier$taxonname[str_to_lower(hier$rankname) == str_to_lower(r)]
    if (length(v)) v[1] else NA_character_
  }
  synonym <- !is.null(acc) && nrow(acc) > 0 && "acceptedName" %in% names(acc)
  mutate(out,
         itis_tsn = tsn, itis_name = exact$combinedName[1], itis_author = get_col(exact, "author")[1],
         itis_status = if (synonym) "synonym" else "accepted",
         itis_accepted = if (synonym) acc$acceptedName[1] else NA_character_,
         itis_order = rank_value("Order"), itis_family = rank_value("Family"),
         itis_subfamily = rank_value("Subfamily"), itis_tribe = rank_value("Tribe"),
         itis_subgenus = rank_value("Subgenus"))
}

# Cached lookups: only names absent from the cache are queried
external_lookup <- function(queries) {
  empty <- list(gbif = tibble(query = character()), itis = tibble(query = character()))
  cache <- if (file.exists(paths$cache) && !REFRESH_EXTERNAL) readRDS(paths$cache) else empty
  new_gbif <- setdiff(queries, cache$gbif$query)
  new_itis <- setdiff(queries, cache$itis$query)
  if (length(new_gbif)) cache$gbif <- bind_rows(cache$gbif, gbif_lookup(new_gbif))
  if (length(new_itis)) cache$itis <- bind_rows(cache$itis, map_dfr(new_itis, itis_lookup_one))
  if (length(new_gbif) || length(new_itis)) saveRDS(cache, paths$cache)
  message(length(new_gbif), " names queried in GBIF, ", length(new_itis), " in ITIS (others from cache).")
  cache
}

# 1.5 Field reconciliation (vectorized) ----
# Internal value kept when confirmed by GBIF or ITIS; missing value filled from GBIF/ITIS;
# internal value replaced only when GBIF and ITIS agree with each other against it;
# any other disagreement is kept and flagged "review_...".
reconcile <- function(internal, gbif, itis) {
  internal <- empty_to_na(internal); gbif <- empty_to_na(gbif); itis <- empty_to_na(itis)
  external <- coalesce(gbif, itis)
  status <- case_when(
    is.na(internal) & same(gbif, itis)              ~ "filled_GBIF_ITIS",
    is.na(internal) & !is.na(gbif) & is.na(itis)    ~ "filled_GBIF",
    is.na(internal) & is.na(gbif) & !is.na(itis)    ~ "filled_ITIS",
    is.na(internal) & !is.na(gbif) & !is.na(itis)   ~ "review_GBIF_ITIS_disagree",
    is.na(internal)                                 ~ "missing",
    same(internal, gbif) | same(internal, itis)     ~ "internal_confirmed",
    same(gbif, itis)                                ~ "replaced_GBIF_ITIS_consensus",
    !is.na(external)                                ~ "review_internal_differs_from_external",
    TRUE                                            ~ "internal_unverified"
  )
  value <- if_else(status %in% c("filled_GBIF_ITIS", "filled_GBIF", "filled_ITIS",
                                 "replaced_GBIF_ITIS_consensus"), external, internal)
  list(value = value, status = status)
}


# ============================================================================================================
# 2. IMPORT
# ============================================================================================================

# every line must have the same number of fields (no record split by a line break)
n_fields <- count.fields(paths$data, sep = "\t", quote = "", comment.char = "")
stopifnot(all(n_fields == n_fields[1]))

df <- read.delim(paths$data, sep = "\t", quote = "", na.strings = "", colClasses = "character",
                 fileEncoding = "UTF-8", check.names = FALSE)
N_START       <- nrow(df)
original_cols <- names(df)
log_step("0", "Integrated dataset imported", N_START)
# [0] Integrated dataset imported: 5483 -> 5483 records

for (v in c(taxon_fields, "occurrenceID", "catalogNumber", "institutionCode", "references", "scientificName", "verbatimIdentification", "previousIdentifications", "identificationRemarks",
            "associatedSequences", "identifiedBy", "dateIdentified", "taxonRank",
            "identificationQualifier", "scientificNameID", "taxonRemarks", "modified")) {
  if (!v %in% names(df)) df[[v]] <- NA_character_
}


# ============================================================================================================
# 3. QC1-QC2: RECORDS NOT IDENTIFIED TO GENUS, DUPLICATED BOLD SEQUENCES
# ============================================================================================================

df <- exclude_records(df, is_blank(df$genus), "QC1",
                      "Not identified to at least genus level (genus empty)",
                      "Records not identified to genus")
# [QC1] Records not identified to genus: 5483 -> 5458 records

df <- exclude_records(df, df$databaseSource %in% "GBIF" & str_detect(coalesce(df$occurrenceID, ""), "^BEEPR"), "QC2",
                      "BOLD record of a BEEPR-project specimen already present in the MZUPRRP dataset",
                      "BOLD duplicates of MZUPRRP specimens")
# [QC2] BOLD duplicates of MZUPRRP specimens: 5458 -> 5440 records

# ============================================================================================================
# 4. QC3: BOLD BIN CODES USED AS NAMES
# ============================================================================================================
# The name is taken from verbatimIdentification (fallback: genus, then family); the BIN is
# moved to associatedSequences and documented in identificationRemarks.

is_bold <- str_detect(coalesce(df$scientificName, ""), fixed("BOLD:"))
bins    <- str_extract(df$scientificName, "BOLD:[A-Z0-9]+")
bold_name <- df$verbatimIdentification
bold_name[is_blank(bold_name) | str_detect(coalesce(bold_name, ""), fixed("BOLD:"))] <- NA
bold_name <- coalesce(bold_name, df$genus, df$family)

df <- df %>%
  mutate(
    identificationRemarks = if_else(is_bold, append_pipe(identificationRemarks,
                                    paste0("GBIF scientificName was ", scientificName)), identificationRemarks),
    associatedSequences   = if_else(is_bold & !str_detect(coalesce(associatedSequences, ""), fixed(coalesce(bins, "@@"))),
                                    append_pipe(associatedSequences, bins), associatedSequences),
    scientificName        = if_else(is_bold, bold_name, scientificName)
  )
stopifnot(!any(str_detect(coalesce(df$scientificName, ""), fixed("BOLD:"))))
log_step("QC3", "BOLD BIN codes replaced by identifications", nrow(df), n_modified = sum(is_bold))
# [QC3] BOLD BIN codes replaced by identifications: 5440 -> 5440 records (29 modified)

# ============================================================================================================
# 5. QC4: RE-IDENTIFICATIONS (manual step)
# ============================================================================================================
# Two sources, applied together:
#   a) iNaturalist records checked on their photographs. 1st run: the records to check are exported
#      and the script stops; fill new_scientificName only for the records that must change, save
#      the file as BEEPR-GBIF-iNat-difID-CORRECTED.xlsx and re-run.
#   b) any other record re-identified by the author (specimen or photographs), one row per record,
#      keyed by occurrenceID, in input/BEEPR_reidentifications.xlsx.
# Darwin Core: the new identification goes to scientificName / identifiedBy / dateIdentified /
# identificationRemarks; the former one is kept in previousIdentifications and verbatimIdentification.

# 5.1 iNaturalist ----
is_inat   <- df$institutionCode %in% "iNaturalist"
to_review <- df[is_inat & !word(df$scientificName, 1, 2) %in% inat$not_reviewed, ]

if (!file.exists(paths$inat_corrections)) {
  write_xlsx(to_review %>% transmute(catalogNumber, references, old_scientificName = scientificName,
                                     new_scientificName = NA_character_),
             paths$inat_to_review)
  stop(nrow(to_review), " iNaturalist records exported to ", paths$inat_to_review,
       ". Verify them on the photographs, save the corrections as ", basename(paths$inat_corrections),
       " and re-run.")
}

# catalog numbers are not unique across institutions: matched among iNaturalist records only
inat_rows <- which(is_inat)
reid_inat <- read_excel(paths$inat_corrections, col_types = "text") %>%
  select(catalogNumber, old_scientificName, new_scientificName) %>%
  mutate(across(everything(), str_squish)) %>%
  filter(!is_blank(new_scientificName)) %>%
  transmute(source = "iNaturalist", key = catalogNumber, old_scientificName, new_scientificName,
            row = map(catalogNumber, ~ inat_rows[df$catalogNumber[inat_rows] %in% .x]),
            identifiedBy = inat$verifier, dateIdentified = inat$date_identified,
            identificationRemarks = inat$remark)

# 5.2 Other re-identifications ----
reid_cols <- c("occurrenceID", "old_scientificName", "new_scientificName",
               "identifiedBy", "dateIdentified", "identificationRemarks")
if (!file.exists(paths$reidentifications)) {
  write_xlsx(as_tibble(setNames(rep(list(character()), length(reid_cols)), reid_cols)), paths$reidentifications)
  message("Empty re-identification template created: ", paths$reidentifications)
}
reid_other <- read_excel(paths$reidentifications, col_types = "text")
stopifnot(all(reid_cols %in% names(reid_other)))
reid_other <- reid_other %>%
  select(all_of(reid_cols)) %>%
  mutate(across(everything(), str_squish)) %>%
  filter(!is_blank(occurrenceID))

if (any(is_blank(reid_other$new_scientificName) | is_blank(reid_other$dateIdentified))) {
  stop("BEEPR_reidentifications.xlsx: new_scientificName and dateIdentified are required for every row.")
}
if (any(is_blank(reid_other$identificationRemarks))) {
  warning("BEEPR_reidentifications.xlsx: some rows have no identificationRemarks (how / why re-identified).")
}
reid_other <- reid_other %>%
  transmute(source = "BEEPR re-identification", key = occurrenceID, old_scientificName, new_scientificName,
            row = map(occurrenceID, ~ which(df$occurrenceID %in% .x)),
            identifiedBy = coalesce(identifiedBy, inat$verifier), dateIdentified, identificationRemarks)
# nothing new other records in addition to iNaturalist.

# 5.3 Checks and application ----
reid <- bind_rows(reid_inat, reid_other)
n_match <- lengths(reid$row)
if (any(n_match != 1)) {
  print(filter(reid, n_match != 1) %>% select(source, key) %>% mutate(n_records_matched = n_match[n_match != 1]))
  stop("Each re-identification must match exactly one record (see above).")
}
reid$row <- unlist(reid$row)
if (anyDuplicated(reid$row)) stop("A record is re-identified twice: ",
                                  paste(reid$key[duplicated(reid$row)], collapse = "; "))

i <- reid$row
mismatch <- !is.na(reid$old_scientificName) & str_squish(df$scientificName[i]) != reid$old_scientificName
if (any(mismatch)) warning(sum(mismatch), " re-identifications: old_scientificName differs from the current name (",
                           paste(reid$key[mismatch], collapse = "; "), ").")

df$previousIdentifications[i] <- append_pipe(df$previousIdentifications[i], paste0(
  df$scientificName[i],
  if_else(is_blank(df$identifiedBy[i]), "", paste0(", identified by ", df$identifiedBy[i])),
  if_else(is_blank(df$dateIdentified[i]), "", paste0(" (", df$dateIdentified[i], ")"))))
df$verbatimIdentification[i] <- coalesce(df$verbatimIdentification[i], df$scientificName[i])
df$scientificName[i]         <- reid$new_scientificName
df$scientificNameAuthorship[i] <- NA_character_          # source authorship belonged to the former name
df$identifiedBy[i]           <- reid$identifiedBy
df$dateIdentified[i]         <- reid$dateIdentified
df$identificationRemarks[i]  <- append_pipe(df$identificationRemarks[i], reid$identificationRemarks)

log_step("QC4", sprintf("Re-identifications (%d iNaturalist, %d other)", nrow(reid_inat), nrow(reid_other)),
         nrow(df), n_modified = nrow(reid))
# [QC4] Re-identifications (29 iNaturalist, 1 other): 5440 -> 5440 records (30 modified)

# ============================================================================================================
# 6. QC5: EMPTY scientificName REBUILT; verbatimIdentification COMPLETED
# ============================================================================================================
# Some sources only provide the atomized fields. The name is rebuilt as "Genus epithet",
# "Genus (Subgenus)" or "Genus". verbatimIdentification keeps the identification as given by
# the source and is never overwritten; it stays empty for rebuilt names (no name string in source).

rebuilt_name <- case_when(
  !is_blank(df$specificEpithet) ~ str_squish(paste(df$genus, df$specificEpithet, coalesce(col_chr(df, "infraspecificEpithet"), ""))),
  !is_blank(df$subgenus)        ~ paste0(df$genus, " (", str_squish(df$subgenus), ")"),
  TRUE                          ~ str_squish(df$genus)
)
df$name_rebuilt <- is_blank(df$scientificName)
df$verbatimIdentification <- if_else(is_blank(df$verbatimIdentification) & !df$name_rebuilt,
                                     df$scientificName, df$verbatimIdentification)
df$scientificName <- if_else(df$name_rebuilt, rebuilt_name, str_squish(df$scientificName))
df$name_before_dictionary <- df$scientificName
stopifnot(!any(is_blank(df$scientificName)))
log_step("QC5", "Empty scientificName rebuilt from atomized fields", nrow(df), n_modified = sum(df$name_rebuilt))
# [QC5] Empty scientificName rebuilt from atomized fields: 5440 -> 5440 records (2369 modified)

# ============================================================================================================
# 7. QC6: NOMENCLATURE DICTIONARY
# ============================================================================================================

dictionary <- read_excel(paths$dictionary, col_types = "text")
if (!"Justification" %in% names(dictionary)) dictionary$Justification <- NA_character_
dictionary <- dictionary %>%
  filter(!is_blank(TAXON_ERRORS)) %>%
  transmute(
    raw_identity  = TAXON_ERRORS == TAXON_DICO,
    TAXON_ERRORS  = str_squish(TAXON_ERRORS),
    TAXON_DICO    = str_squish(TAXON_DICO),
    # a justification such as "typo" on a spacing variant ("Apis  mellifera") is not a taxon note
    Justification = if_else(TAXON_ERRORS == TAXON_DICO & !raw_identity, NA_character_, empty_to_na(Justification))
  )

# Spacing variants ("Exomalopsis" / "Exomalopsis ") collapse into one entry; the same name
# mapped to two different validated names is an error.
conflicts <- dictionary %>% group_by(TAXON_ERRORS) %>% filter(n_distinct(TAXON_DICO) > 1) %>% ungroup()
if (nrow(conflicts)) {
  print(conflicts)
  stop("Names mapped to different validated names in the dictionary: ",
       paste(unique(conflicts$TAXON_ERRORS), collapse = "; "))
}
dictionary <- dictionary %>%
  group_by(TAXON_ERRORS, TAXON_DICO) %>%
  summarise(Justification = first(na.omit(Justification)), .groups = "drop")

# Taxon notes = manual notes + justifications of unchanged names in the dictionary
taxon_notes <- bind_rows(
  taxon_notes_manual,
  dictionary %>%
    filter(TAXON_ERRORS == TAXON_DICO, TAXON_DICO != "-", !is.na(Justification)) %>%
    transmute(validated_name = TAXON_DICO, note = Justification)
) %>%
  group_by(validated_name) %>%
  summarise(note = paste(unique(note), collapse = " | "), .groups = "drop")

df <- left_join(df, dictionary, by = c("scientificName" = "TAXON_ERRORS"))

# Names absent from the dictionary: export with suggestions and stop
missing_names <- df %>% filter(is.na(TAXON_DICO)) %>% count(scientificName, name = "n_records")
if (nrow(missing_names) > 0) {
  suggestions <- stringdist_left_join(missing_names, distinct(filter(dictionary, TAXON_DICO != "-"), TAXON_DICO),
                                      by = c(scientificName = "TAXON_DICO"), method = "jw",
                                      max_dist = 1, distance_col = "distance") %>%
    group_by(scientificName) %>% slice_min(distance, n = 3, with_ties = FALSE) %>% ungroup()
  write_xlsx(list(names_to_add = transmute(missing_names, TAXON_ERRORS = scientificName, n_records,
                                           TAXON_DICO = NA_character_, Justification = NA_character_),
                  suggestions = suggestions),
             file.path(output_dir, "dictionary_names_to_add.xlsx"))
  stop(nrow(missing_names), " names (", sum(missing_names$n_records), " records) are not in the dictionary. ",
       "Add them to ", basename(paths$dictionary), " (see output/dictionary_names_to_add.xlsx) and re-run.")
}

df <- exclude_records(df, df$TAXON_DICO == "-", "QC6",
                      paste0("Name rejected in the nomenclature dictionary",
                             if_else(is_blank(df$Justification), "", paste0(": ", df$Justification))),
                      "Records with names rejected in the dictionary")
# [QC6] Records with names rejected in the dictionary: 5440 -> 5431 records

df <- df %>%
  mutate(
    # justification identical to the taxon note is not repeated
    Justification   = if_else(Justification %in% taxon_notes$note[match(TAXON_DICO, taxon_notes$validated_name)],
                              NA_character_, Justification),
    dictionary_note = if_else(scientificName != TAXON_DICO & !is.na(Justification),
                              paste0("Identification changed from ", scientificName, " to ", TAXON_DICO,
                                     " (nomenclature dictionary): ", Justification),
                              NA_character_)) %>%
  rename(validated_name = TAXON_DICO) %>%
  select(-Justification)
log_step("QC6", "Names standardized with the dictionary", nrow(df),
         n_modified = sum(df$validated_name != df$scientificName))
# [QC6] Names standardized with the dictionary: 5431 -> 5431 records (2200 modified)

# ============================================================================================================
# 8. QC7-QC8: TAXON TABLE, CHECKLIST, GBIF AND ITIS
# ============================================================================================================
# All checks are done once per validated name, then joined back to the records.

taxa <- df %>% distinct(validated_name) %>% arrange(validated_name)
taxa <- bind_cols(taxa, parse_name(taxa$validated_name))

# QC7 Puerto Rico checklist ----
checklist <- read_excel(paths$checklist, col_types = "text")
for (v in c("in_2008_checklist", "source", "synonym_note")) if (!v %in% names(checklist)) checklist[[v]] <- NA_character_
checklist <- checklist %>%
  transmute(name = str_squish(scientificName),
            in_2008 = str_to_upper(str_squish(in_2008_checklist)) == "TRUE",
            checklist_source = empty_to_na(source),
            checklist_synonym = empty_to_na(synonym_note))

taxa <- taxa %>%
  mutate(
    checklist_row = coalesce(match(validated_name, checklist$name), match(lookup_name, checklist$name)),
    in_2008_checklist = checklist$in_2008[checklist_row],
    checklist_source  = checklist$checklist_source[checklist_row],
    # e.g. "NOT IN 2008 CHECKLIST but Gibbs, 2018" -> "Gibbs, 2018"
    added_since_2008_by = if_else(in_2008_checklist %in% FALSE,
                                  str_squish(str_remove(checklist_source, regex("^not in 2008 checklist\\s*(but)?\\s*", ignore_case = TRUE))),
                                  NA_character_),
    checklist_status = case_when(
    validated_name %in% checklist$name |
      (rank_parsed == "species" & lookup_name %in% checklist$name)  ~ "in_checklist",
    rank_parsed == "species" & is.na(qualifier)                      ~ "species_not_in_checklist",
    genus_parsed %in% word(checklist$name, 1)                        ~ "genus_in_checklist",
    TRUE                                                             ~ "genus_not_in_checklist"
  ))

# QC8 GBIF Backbone and ITIS ----
lookups <- external_lookup(unique(c(taxa$lookup_name, taxa$genus_parsed)))
# 0 names queried in GBIF, 0 in ITIS (others from cache).

# columns can be absent when no name returned a given field
ensure_cols <- function(data, cols) { for (v in setdiff(cols, names(data))) data[[v]] <- NA_character_; data }
lookups$gbif <- ensure_cols(lookups$gbif, c("gbif_usageKey", "gbif_name", "gbif_authorship", "gbif_rank",
  "gbif_status", "gbif_matchType", "gbif_confidence", "gbif_accepted", "gbif_order", "gbif_family",
  "gbif_subfamily", "gbif_tribe", "gbif_subgenus", "gbif_accessed"))
lookups$itis <- ensure_cols(lookups$itis, c("itis_tsn", "itis_name", "itis_author", "itis_status",
  "itis_accepted", "itis_order", "itis_family", "itis_subfamily", "itis_tribe", "itis_subgenus", "itis_accessed"))

name_check <- function(source, by_col) {
  x <- lookups[[source]]
  names(x)[-1] <- paste0(names(x)[-1], by_col)
  x
}

taxa <- taxa %>%
  left_join(lookups$gbif, by = c("lookup_name" = "query")) %>%
  left_join(lookups$itis, by = c("lookup_name" = "query")) %>%
  left_join(name_check("gbif", "_g"), by = c("genus_parsed" = "query")) %>%
  left_join(name_check("itis", "_g"), by = c("genus_parsed" = "query")) %>%
  mutate(
    gbif_exact  = same(gbif_name, lookup_name),
    gbif_result = case_when(!gbif_exact ~ "not_found",
                            gbif_status == "ACCEPTED" ~ "accepted",
                            TRUE ~ str_to_lower(coalesce(gbif_status, "unknown"))),
    itis_result = coalesce(if_else(itis_status %in% c("no_exact_match"), "not_found", itis_status), "not_found"),
    name_validation = case_when(
      gbif_result == "accepted" & itis_result == "accepted" ~ "accepted_GBIF_ITIS",
      gbif_result == "synonym"  | itis_result == "synonym"  ~ "synonym_in_GBIF_or_ITIS",
      gbif_result == "accepted"                             ~ "accepted_GBIF",
      itis_result == "accepted"                             ~ "accepted_ITIS",
      TRUE                                                  ~ "not_found_GBIF_ITIS"
    ),
    external_summary = paste0(
      "GBIF Backbone (", lookup_name, "): ", if_else(gbif_result == "synonym", paste0("synonym of ", gbif_accepted), gbif_result),
      "; ITIS (", lookup_name, "): ", if_else(itis_result == "synonym", paste0("synonym of ", itis_accepted), itis_result)),
    # classification taken at genus level (valid for qualified and genus-level names too)
    ext_gbif_order = gbif_order_g,         ext_itis_order = itis_order_g,
    ext_gbif_family = gbif_family_g,       ext_itis_family = itis_family_g,
    ext_gbif_subfamily = gbif_subfamily_g, ext_itis_subfamily = itis_subfamily_g,
    ext_gbif_tribe = gbif_tribe_g,         ext_itis_tribe = itis_tribe_g,
    # subgenus and authorship only from an exact, accepted match of the name itself
    ext_gbif_subgenus = if_else(gbif_result == "accepted", gbif_subgenus, NA_character_),
    ext_itis_subgenus = if_else(itis_result == "accepted", itis_subgenus, NA_character_),
    ext_gbif_scientificNameAuthorship = if_else(gbif_result == "accepted" & is.na(qualifier), gbif_authorship, NA_character_),
    ext_itis_scientificNameAuthorship = if_else(itis_result == "accepted" & is.na(qualifier), itis_author, NA_character_),
    itis_lsid = if_else(itis_result == "accepted" & is.na(qualifier) & !is.na(itis_tsn),
                               paste0("urn:lsid:itis.gov:itis_tsn:", itis_tsn), NA_character_)
  ) %>%
  left_join(taxon_notes, by = "validated_name") %>%
  mutate(needs_review = name_validation %in% c("synonym_in_GBIF_or_ITIS", "not_found_GBIF_ITIS") &
           is.na(note) & is.na(qualifier))

print(count(taxa, name_validation))
# name_validation  n
# 1      accepted_GBIF_ITIS 47
# 2           accepted_ITIS  1
# 3     not_found_GBIF_ITIS  2
# 4 synonym_in_GBIF_or_ITIS  1

print(count(taxa, checklist_status))
# checklist_status  n
# 1 genus_in_checklist 12
# 2       in_checklist 39

# ============================================================================================================
# 9. QC9: DARWIN CORE TAXONOMIC TERMS
# ============================================================================================================

# Expert decisions expanded to one row per validated name and field (taxon level wins over genus level)
expert <- bind_rows(
  expert_decisions %>% filter(level == "taxon") %>% rename(validated_name = name),
  expert_decisions %>% filter(level == "genus") %>%
    inner_join(select(taxa, validated_name, genus_parsed), by = c("name" = "genus_parsed"),
               relationship = "many-to-many")
) %>%
  filter(validated_name %in% taxa$validated_name) %>%
  distinct(validated_name, field, .keep_all = TRUE) %>%
  select(validated_name, field, value, reference)

expert_value <- function(field_name, key) {
  e <- filter(expert, field == field_name)
  list(value = e$value[match(key, e$validated_name)], reference = e$reference[match(key, e$validated_name)])
}

n_before <- nrow(df)
df <- left_join(df, select(taxa, -note, -needs_review), by = "validated_name")
stopifnot(nrow(df) == n_before)

for (f in taxon_fields) df[[paste0(f, "_internal")]] <- empty_to_na(df[[f]])

# Internal authorship refers to the source name: kept only if the dictionary did not change it
name_unchanged <- df$name_before_dictionary == df$validated_name |
  str_starts(df$name_before_dictionary, fixed(paste0(df$validated_name, " ")))
df$scientificNameAuthorship_internal[!name_unchanged | !is.na(df$qualifier)] <- NA

# Internal subgenus shared by the other records of the same taxon
subgenus_by_taxon <- df %>%
  group_by(validated_name) %>%
  summarise(subgenus_taxon_n = n_distinct(subgenus_internal, na.rm = TRUE),
            subgenus_taxon   = if (subgenus_taxon_n == 1) first(na.omit(subgenus_internal)) else NA_character_,
            .groups = "drop")
df <- left_join(df, subgenus_by_taxon, by = "validated_name")

expert_refs <- rep(NA_character_, nrow(df))

for (f in setdiff(taxon_fields, c("genus", "specificEpithet"))) {
  r   <- reconcile(df[[paste0(f, "_internal")]], df[[paste0("ext_gbif_", f)]], df[[paste0("ext_itis_", f)]])
  exp <- expert_value(f, df$validated_name)

  if (f == "subgenus") {
    # name > expert decision > record value > value shared by the other records of the taxon > GBIF/ITIS
    r$status <- case_when(
      !is.na(df$subgenus_parsed)                                ~ "from_scientificName",
      !is.na(exp$value)                                         ~ "expert_decision",
      !is.na(df$subgenus_internal) & df$subgenus_taxon_n > 1    ~ "review_subgenus_differs_between_records",
      !is.na(df$subgenus_internal)                              ~ "internal_record",
      !is.na(df$subgenus_taxon)                                 ~ "filled_from_same_taxon",
      TRUE                                                      ~ r$status
    )
    r$value <- case_when(
      r$status == "from_scientificName"     ~ df$subgenus_parsed,
      r$status == "expert_decision"         ~ exp$value,
      r$status == "filled_from_same_taxon"  ~ df$subgenus_taxon,
      str_detect(r$status, "^review_subgenus|^internal_record") ~ df$subgenus_internal,
      TRUE                                  ~ r$value
    )
  } else {
    r$status <- if_else(!is.na(exp$value), "expert_decision", r$status)
    r$value  <- if_else(!is.na(exp$value), exp$value, r$value)
  }
  if (f == "scientificNameAuthorship") {
    r$status <- if_else(!is.na(df$qualifier), "not_applicable_qualified_name", r$status)
    r$value  <- if_else(!is.na(df$qualifier), NA_character_, r$value)
  }

  used <- r$status == "expert_decision"
  expert_refs[used] <- append_pipe(expert_refs[used], paste0(f, " following ", exp$reference[used]))
  df[[f]] <- r$value
  df[[paste0(f, "_status")]] <- r$status
}

# genus and specificEpithet always follow the validated name
for (f in c("genus", "specificEpithet")) {
  parsed <- if (f == "genus") df$genus_parsed else df$epithet_parsed
  internal <- df[[paste0(f, "_internal")]]
  df[[paste0(f, "_status")]] <- case_when(is.na(parsed) & is.na(internal) ~ "not_applicable",
                                          is.na(parsed)                   ~ "removed_not_in_scientificName",
                                          is.na(internal)                 ~ "from_scientificName",
                                          same(internal, parsed)          ~ "internal_confirmed",
                                          TRUE                            ~ "replaced_to_match_scientificName")
  df[[f]] <- parsed
}

# Taxon x field combinations needing a decision (resolve them in expert_decisions, section 0.3)
fields_to_review <- map_dfr(setdiff(taxon_fields, c("genus", "specificEpithet")), function(f) {
  df %>%
    filter(str_starts(.data[[paste0(f, "_status")]], "review")) %>%
    group_by(validated_name) %>%
    summarise(field = f, status = paste(unique(.data[[paste0(f, "_status")]]), collapse = " | "),
              internal_values = paste(sort(unique(na.omit(.data[[paste0(f, "_internal")]]))), collapse = " | "),
              GBIF = first(.data[[paste0("ext_gbif_", f)]]), ITIS = first(.data[[paste0("ext_itis_", f)]]),
              value_used = paste(sort(unique(na.omit(.data[[f]]))), collapse = " | "),
              n_records = n(), .groups = "drop")
})
print(fields_to_review, n = Inf)

# A tibble: 0 × 8
# ℹ 8 variables: validated_name <chr>, field <chr>, status <chr>, internal_values <chr>, GBIF <chr>, ITIS <chr>, value_used <chr>, n_records <int>

# ============================================================================================================
# 10. QC10: DOCUMENTATION TERMS
# ============================================================================================================

df <- df %>%
  mutate(
    keep_qualified = KEEP_QUALIFIER_IN_NAME & !is.na(qualifier),
    scientificName = case_when(
      keep_qualified                                         ~ validated_name,   # no authorship for informal names
      WITH_AUTHORSHIP & !is.na(scientificNameAuthorship)     ~ paste(base_name, scientificNameAuthorship),
      TRUE                                                   ~ base_name),
    taxonRank = if_else(keep_qualified, "species", rank_parsed),
    scientificNameID = itis_lsid,                     # ITIS LSID of the accepted name, if any
    identificationQualifier = coalesce(empty_to_na(identificationQualifier), qualifier),
    modified = RUN_TIME,
    taxonRemarks = reduce(list(
      taxonRemarks,
      paste0("Name standardized with the BEEPR nomenclature dictionary (", validated_name,
             ") and checked against the Puerto Rico bee checklist (", CHECKLIST_REF,
             "), the GBIF Backbone Taxonomy and ITIS (", external_summary,
             "); external sources did not modify the name"),
      if_else(checklist_status %in% c("species_not_in_checklist", "genus_not_in_checklist"),
              paste0("Not listed in the Puerto Rico bee checklist (", CHECKLIST_REF, ")"), NA_character_),
      if_else(!is.na(added_since_2008_by),
              paste0("Not in the checklist of Genaro & Franz (2008); recorded from Puerto Rico in ", added_since_2008_by),
              NA_character_),
      dictionary_note,
      taxon_notes$note[match(validated_name, taxon_notes$validated_name)],
      expert_refs,
      if_else(name_rebuilt, "scientificName empty in the source record; rebuilt from genus and specificEpithet",
              NA_character_),
      if_else(is.na(dictionary_note) & name_before_dictionary != validated_name &
                (is.na(verbatimIdentification) | verbatimIdentification != name_before_dictionary),
              paste0("Name before dictionary standardization: ", name_before_dictionary), NA_character_)
    ), append_pipe)
  )

stopifnot(df$taxonRank %in% c("species", "subspecies", "subgenus", "genus"))
df <- select(df, -keep_qualified)
log_step("QC9-10", "Darwin Core taxonomic terms standardized", nrow(df))
# [QC9-10] Darwin Core taxonomic terms standardized: 5431 -> 5431 records

# ============================================================================================================
# 11. FINAL CHECKS AND EXPORTS
# ============================================================================================================

# 11.1 Checks ----
stopifnot(
  nrow(df) + nrow(excluded) == N_START,             # every record retained or excluded with a reason
  !any(is_blank(df$scientificName)),
  !anyDuplicated(names(df)),
  all(df$genus == word(df$base_name, 1))
)

if (any(taxa$needs_review)) {
  warning(sum(taxa$needs_review), " names are synonyms or not found in GBIF/ITIS without a taxonomic note: ",
          paste(taxa$validated_name[taxa$needs_review], collapse = "; "),
          ". Document them in taxon_notes (section 0.3).")
}
if (nrow(fields_to_review)) warning(nrow(fields_to_review), " taxon/field conflicts to resolve (report sheet 'fields_to_review').")

dup_ids <- df %>% filter(!is_blank(occurrenceID)) %>% count(occurrenceID) %>% filter(n > 1)
if (nrow(dup_ids)) warning(nrow(dup_ids), " duplicated occurrenceIDs (report sheet 'duplicated_occurrenceID').")

# 11.2 Darwin Core dataset for georeferencing (original columns + standardized terms) ----
dwc_terms <- c(taxon_fields, "scientificName", "taxonRank", "identificationQualifier", "scientificNameID",
               "verbatimIdentification", "identifiedBy", "dateIdentified", "identificationRemarks", "previousIdentifications",
               "associatedSequences", "taxonRemarks", "modified")
df_dwc <- df %>% select(any_of(original_cols), any_of(dwc_terms))

write_tab(df_dwc,   file.path(output_dir, paste0("BEEPR_03_taxonQC_", RUN_DATE, ".txt")))
write_tab(df,       file.path(output_dir, paste0("BEEPR_03_taxonQC_full_", RUN_DATE, ".txt")))
write_xlsx(excluded, file.path(output_dir, paste0("BEEPR_03_taxonQC_excluded_", RUN_DATE, ".xlsx")))

# 11.3 Report ----
input_files <- unlist(paths[c("data", "dictionary", "checklist", "inat_corrections", "reidentifications")])
report <- list(
  qc_log            = qc_log,
  exclusions        = count(excluded, exclusion_step, exclusion_reason, name = "n_records"),
  by_source         = if ("databaseSource" %in% names(df)) {
                        bind_rows(transmute(df, databaseSource, status = "retained"),
                                  transmute(excluded, databaseSource, status = exclusion_step)) %>%
                          count(databaseSource, status, name = "n_records")
                      } else tibble(),
  taxa_crosswalk    = taxa %>% left_join(count(df, validated_name, name = "n_records"), by = "validated_name") %>%
                        select(validated_name, n_records, base_name, qualifier, rank_parsed, checklist_status,
                               name_validation, needs_review, note, starts_with("gbif_"), starts_with("itis_"),
                               itis_lsid, -ends_with("_g")),
  taxa_needing_revision = taxa %>%
                        filter(!is.na(qualifier)) %>%
                        left_join(count(df, validated_name, name = "n_records"), by = "validated_name") %>%
                        transmute(scientificName = validated_name, genus = genus_parsed, qualifier,
                                  n_records, checklist_status, note),
  checklist_additions = taxa %>%
                        filter(!is.na(added_since_2008_by)) %>%
                        left_join(count(df, validated_name, name = "n_records"), by = "validated_name") %>%
                        transmute(scientificName = validated_name, n_records, recorded_in = added_since_2008_by),
  names_to_review   = filter(taxa, needs_review) %>% select(validated_name, name_validation, external_summary),
  fields_to_review  = fields_to_review,
  field_status      = map_dfr(taxon_fields, ~ count(df, status = .data[[paste0(.x, "_status")]]) %>%
                                mutate(field = .x, .before = 1)),
  expert_decisions  = expert_decisions,
  taxon_notes       = taxon_notes,
  dictionary        = dictionary,
  duplicated_occurrenceID = dup_ids,
  reidentifications = reid %>% select(-row),
  inputs            = tibble(file = input_files, md5 = unname(tools::md5sum(input_files)),
                             modified = as.character(file.mtime(input_files))),
  external_sources  = tibble(source = c("GBIF Backbone Taxonomy", "ITIS"),
                             key    = c(GBIF_BACKBONE, "https://www.itis.gov"),
                             accessed = c(paste(range(lookups$gbif$gbif_accessed), collapse = " to "),
                                          paste(range(lookups$itis$itis_accessed), collapse = " to "))),
  session           = tibble(package = c("R", "rgbif", "ritis", "dplyr", "stringr", "fuzzyjoin"),
                             version = c(R.version.string, sapply(c("rgbif", "ritis", "dplyr", "stringr", "fuzzyjoin"),
                                                                  function(p) as.character(packageVersion(p)))))
)
write_xlsx(report, file.path(output_dir, paste0("BEEPR_03_taxonQC_report_", RUN_DATE, ".xlsx")))
writeLines(capture.output(sessionInfo()), file.path(output_dir, paste0("BEEPR_03_sessionInfo_", RUN_DATE, ".txt")))

print(qc_log, n = Inf)
# # A tibble: 9 × 6
# step   description                                       n_before n_after n_removed n_modified
# <chr>  <chr>                                                <int>   <int>     <int>      <int>
#   1 0      Integrated dataset imported                           5483    5483         0         NA
# 2 QC1    Records not identified to genus                       5483    5458        25         NA
# 3 QC2    BOLD duplicates of MZUPRRP specimens                  5458    5440        18         NA
# 4 QC3    BOLD BIN codes replaced by identifications            5440    5440         0         29
# 5 QC4    Re-identifications (29 iNaturalist, 1 other)          5440    5440         0         30
# 6 QC5    Empty scientificName rebuilt from atomized fields     5440    5440         0       2369
# 7 QC6    Records with names rejected in the dictionary         5440    5431         9         NA
# 8 QC6    Names standardized with the dictionary                5431    5431         0       2200
# 9 QC9-10 Darwin Core taxonomic terms standardized              5431    5431         0         NA

message("Done: ", nrow(df_dwc), " records passed to georeferencing, ", nrow(excluded), " excluded.")
# Done: 5431 records passed to georeferencing, 52 excluded.
