##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 05 - Duplicates across sources (run after script 04)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-11-25
#
#   PURPOSE
#   The dataset combines sources that overlap: the same specimen can be published by its collection,
#   by BOLD and GenBank (sequences), by Plazi (literature citation) and by the project datasets.
#   This script groups records that are very probably the same specimen(s), keeps the record closest
#   to the specimen and excludes the others, documenting every decision.
#
#   STEPS
#     D1  Sequence links: a record lists, in associatedSequences or references, the identifier of
#         another record (e.g. BOLD record citing the GenBank accession published as its own record)
#     D2  Same collecting event: same species, same day, same collector surname, different provider,
#         coordinates compatible (within 1 km or within the sum of their uncertainties)
#     D3  Decision per group:
#           - the provider closest to the specimen is kept (priority below);
#           - lower-priority records are excluded only if the kept provider holds at least as many
#             individuals as they describe;
#           - a record describing more individuals (e.g. a Plazi citation of 45 specimens, one of which
#             was sequenced) is a partial overlap and is kept;
#           - several providers of the same rank (e.g. two collections) are kept and left for review
#     D4  Manual decisions (input/duplicate_decisions.xlsx) override D3, and can add duplicates
#         that the automatic rules missed (occurrenceID | decision | reason | duplicate_of)
#     D5  Kept records receive the identifiers and sequences of the excluded records
#         (associatedOccurrences, associatedSequences)
#
#   PROVIDER PRIORITY (kept first)
#     1 project datasets of physical collections (MZUPRRP, MEBT, SaraPrado_PC, Bees_Of_SJ)
#     2 other collection records (GBIF, preserved specimens)
#     3 BOLD (sequenced material samples)
#     4 GenBank (sequences)
#     5 Plazi (citations extracted from the literature)
#     6 iNaturalist and other observations
#
#   OUTPUTS (output/)
#     BEEPR_05_dedup_<date>.txt           dataset without duplicates -> publication
#     BEEPR_05_dedup_excluded_<date>.xlsx excluded duplicates, with group and reason
#     BEEPR_05_dedup_report_<date>.xlsx   log, all groups with their members and decisions
#
##############################################################################################################


# ============================================================================================================
# 0. CONFIGURATION
# ============================================================================================================

library(dplyr)
library(stringr)
library(purrr)
library(tibble)
library(readxl)
library(writexl)

base_dir   <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
input_dir  <- file.path(base_dir, "input")
output_dir <- file.path(base_dir, "output")

input_file <- sort(list.files(output_dir, pattern = "^BEEPR_04_georeferenced_\\d{4}-\\d{2}-\\d{2}\\.txt$", full.names = TRUE),
                   decreasing = TRUE)[1]
decisions_file <- file.path(input_dir, "duplicate_decisions.xlsx")

RUN_DATE <- Sys.Date()
RUN_TIME <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

PROJECT_SOURCES <- c("MZUPRRP", "MEBT", "SaraPrado_PC", "Bees_Of_SJ")
# Coordinates of the same event must be within this distance (or within the sum of their uncertainties).
# 1 km separates neighbouring sampling sites visited on the same day (e.g. S. Prado's Santa Isabel sites,
# 1-4 km apart) while tolerating the rounded coordinates of GenBank and BOLD.
MAX_DISTANCE_M  <- 1000


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

is_blank    <- function(x) is.na(x) | str_squish(as.character(x)) == ""
empty_to_na <- function(x) { x <- str_squish(as.character(x)); x[x %in% ""] <- NA_character_; x }
append_pipe <- function(existing, new) {
  existing <- empty_to_na(existing); new <- empty_to_na(new)
  case_when(is.na(new) ~ existing, is.na(existing) ~ new, TRUE ~ paste(existing, new, sep = " | "))
}
as_num <- function(x) suppressWarnings(as.numeric(x))
haversine <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 6371008.8 * asin(pmin(1, sqrt(a)))
}
write_tab <- function(data, path) {
  data <- mutate(data, across(everything(), as.character),
                 across(everything(), ~ str_squish(str_replace_all(.x, "[\r\n\t]+", " "))))
  write.table(data, path, sep = "\t", quote = FALSE, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  back <- read.delim(path, quote = "", na.strings = "", colClasses = "character", check.names = FALSE)
  stopifnot(nrow(back) == nrow(data), ncol(back) == ncol(data))
}

qc_log <- tibble(step = character(), description = character(), n = integer())
log_step <- function(step, description, n) {
  qc_log <<- add_row(qc_log, step = step, description = description, n = as.integer(n))
  message(sprintf("[%s] %s: %d", step, description, n))
}

# Collector surname: last word of 3+ letters of the first person ("Torres, J A" -> torres, "S.G. Prado" -> prado)
collector_key <- function(x) {
  x <- str_split_fixed(coalesce(x, ""), "\\||;| & | and ", 2)[, 1]                       # first person only
  x <- ifelse(str_detect(x, ","), str_extract(x, "^[^,]+"), x)                          # "Surname, Initials"
  x <- str_to_lower(stringi::stri_trans_general(x, "Latin-ASCII"))
  w <- str_extract_all(x, "[a-z]{3,}")
  out <- map_chr(w, ~ if (length(.x)) tail(.x, 1) else NA_character_)
  out[out %in% c("coll", "leg", "unknown", "anonymous", "none")] <- NA_character_
  out
}

# Union-find to merge records linked by any rule into groups
parent <- NULL
find_root <- function(i) { while (parent[i] != i) { parent[i] <<- parent[parent[i]]; i <- parent[i] }; i }
link <- function(a, b) { ra <- find_root(a); rb <- find_root(b); if (ra != rb) parent[max(ra, rb)] <<- min(ra, rb) }


# ============================================================================================================
# 2. IMPORT AND KEYS
# ============================================================================================================

message("Input: ", input_file)
df <- read.delim(input_file, sep = "\t", quote = "", na.strings = "", colClasses = "character",
                 fileEncoding = "UTF-8", check.names = FALSE)
N_START <- nrow(df)
stopifnot(!anyDuplicated(df$occurrenceID))
for (v in c("associatedOccurrences", "associatedSequences", "references", "datasetName", "individualCount"))
  if (!v %in% names(df)) df[[v]] <- NA_character_
log_step("0", "Georeferenced dataset imported", N_START)

is_plazi   <- str_detect(coalesce(df$occurrenceID, ""), "\\.mc\\.") |
  str_detect(coalesce(df$references, ""), "plazi\\.org")
is_genbank <- str_detect(coalesce(df$institutionCode, ""), "GenBank") |
  str_detect(coalesce(df$references, ""), "ebi\\.ac\\.uk/ena|ncbi\\.nlm\\.nih\\.gov/nuccore")
is_bold    <- str_detect(coalesce(df$references, ""), "boldsystems\\.org")

keys <- tibble(
  i        = seq_len(nrow(df)),
  provider = case_when(df$databaseSource %in% PROJECT_SOURCES ~ df$databaseSource,
                       is_plazi   ~ "Plazi",
                       is_genbank ~ "GenBank",
                       is_bold    ~ "BOLD",
                       df$basisOfRecord %in% "HumanObservation" ~ "Observation",
                       TRUE ~ paste0("Collection: ", coalesce(empty_to_na(df$institutionCode), empty_to_na(df$datasetName), "unknown"))),
  priority = case_when(df$databaseSource %in% PROJECT_SOURCES ~ 1L,
                       is_plazi   ~ 5L,
                       is_genbank ~ 4L,
                       is_bold    ~ 3L,
                       df$basisOfRecord %in% "HumanObservation" ~ 6L,
                       TRUE ~ 2L),
  species  = str_squish(str_remove(coalesce(df$scientificName, ""), "\\s+\\(?[A-Z][^()]*\\d{4}\\)?$")),
  day      = str_extract(coalesce(df$eventDate, ""), "^\\d{4}-\\d{2}-\\d{2}"),
  coll     = collector_key(df$recordedBy),
  lat      = as_num(df$decimalLatitude),
  lon      = as_num(df$decimalLongitude),
  unc      = coalesce(as_num(df$coordinateUncertaintyInMeters), 0),
  n_ind    = coalesce(as.integer(as_num(df$individualCount)), 1L)
)


# ============================================================================================================
# 3. D1-D2: LINKS
# ============================================================================================================

parent <- seq_len(nrow(df))
links  <- tibble(a = integer(), b = integer(), rule = character())

# D1 sequence links: identifiers cited by a record that are the occurrenceID of another record
cited <- str_extract_all(paste(coalesce(df$associatedSequences, ""), coalesce(df$references, "")),
                         "\\b[A-Z]{1,2}\\d{5,8}\\b|\\b[A-Z]{4,5}\\d{3,6}-\\d{2}\\b")
id_index <- setNames(seq_len(nrow(df)), df$occurrenceID)
for (a in which(lengths(cited) > 0)) {
  hits <- id_index[intersect(unique(cited[[a]]), names(id_index))]
  for (b in setdiff(hits, a)) {
    link(a, b)
    links <- add_row(links, a = a, b = b, rule = "D1 sequence link")
  }
}

# D2 same collecting event across providers
ev <- keys %>% filter(!is.na(day), !is.na(coll), species != "")
ev_groups <- ev %>% group_by(species, day, coll) %>% filter(n_distinct(provider) > 1) %>% ungroup()
for (g in split(ev_groups, interaction(ev_groups$species, ev_groups$day, ev_groups$coll, drop = TRUE))) {
  pairs <- combn(g$i, 2, simplify = FALSE)
  for (p in pairs) {
    if (keys$provider[p[1]] == keys$provider[p[2]]) next
    d <- haversine(keys$lat[p[1]], keys$lon[p[1]], keys$lat[p[2]], keys$lon[p[2]])
    ok <- is.na(d) || d <= max(MAX_DISTANCE_M, keys$unc[p[1]] + keys$unc[p[2]])
    if (!ok) next                                  # different sites visited the same day: not the same event
    link(p[1], p[2])
    links <- add_row(links, a = p[1], b = p[2], rule = "D2 same event")
  }
}
log_step("D1", "Sequence links found", sum(links$rule == "D1 sequence link"))
log_step("D2", "Same-event links found (pairs)", sum(str_starts(links$rule, "D2")))


# ============================================================================================================
# 4. D3: GROUPS AND DECISIONS
# ============================================================================================================

keys$group <- map_int(keys$i, find_root)
in_group   <- keys$group %in% keys$group[duplicated(keys$group)]
grp <- keys %>% filter(in_group)

decide <- function(g) {
  best <- min(g$priority)
  kept_providers <- unique(g$provider[g$priority == best])
  n_kept <- sum(g$n_ind[g$priority == best])
  g %>% mutate(
    decision = case_when(
      priority == best & length(kept_providers) == 1                 ~ "keep",
      priority == best                                               ~ "keep (review: several providers of the same rank)",
      length(kept_providers) > 1                                     ~ "keep (review: several providers of the same rank)",
      ave(n_ind, provider, FUN = sum) <= n_kept                      ~ "exclude",
      TRUE                                                           ~ "keep (partial overlap: describes more individuals)"
    ),
    kept_provider = paste(kept_providers, collapse = " / ")
  )
}
grp <- bind_rows(lapply(split(grp, grp$group), decide))

# ---- D4 manual decisions ----
# input/duplicate_decisions.xlsx, one row per record:
#   occurrenceID | decision ("keep" / "exclude") | reason | duplicate_of (optional: occurrenceID of the
#   record it duplicates, which is then kept and documented in associatedOccurrences)
# A manual decision overrides the automatic one. It also works for duplicates the automatic rules
# missed: the record (and the record given in duplicate_of) are added as a new group.
man_cols <- c("occurrenceID", "decision", "reason", "duplicate_of")
grp$manual_reason <- NA_character_
if (!file.exists(decisions_file)) {
  write_xlsx(as_tibble(setNames(rep(list(character()), length(man_cols)), man_cols)), decisions_file)
  message("Empty decisions template created: ", decisions_file)
} else {
  man <- read_excel(decisions_file, col_types = "text")
  if (!"duplicate_of" %in% names(man)) man$duplicate_of <- NA_character_
  man <- man %>% select(all_of(man_cols)) %>% mutate(across(everything(), empty_to_na)) %>% filter(!is.na(occurrenceID))
  unknown <- setdiff(c(man$occurrenceID, na.omit(man$duplicate_of)), df$occurrenceID)
  if (length(unknown)) stop("duplicate_decisions.xlsx: occurrenceIDs not in the dataset: ", paste(unknown, collapse = "; "))
  if (!all(man$decision %in% c("keep", "exclude"))) stop("duplicate_decisions.xlsx: decision must be 'keep' or 'exclude'")
  if (anyDuplicated(man$occurrenceID)) stop("duplicate_decisions.xlsx: a record has two decisions")
  if (any(is.na(man$reason))) stop("duplicate_decisions.xlsx: every decision needs a reason")
  
  # records not yet in a group are added: to the group of duplicate_of if it has one, else a new group
  add_to_group <- function(i, g) {
    grp <<- bind_rows(grp, keys[i, ] %>% mutate(group = g, decision = "keep", kept_provider = provider,
                                                manual_reason = NA_character_))
  }
  for (r in seq_len(nrow(man))) {
    i <- id_index[[man$occurrenceID[r]]]
    j <- if (is.na(man$duplicate_of[r])) NA_integer_ else id_index[[man$duplicate_of[r]]]
    g <- if (!is.na(j) && j %in% grp$i) grp$group[grp$i == j][1] else if (i %in% grp$i) grp$group[grp$i == i][1] else i
    if (!i %in% grp$i) add_to_group(i, g)
    if (!is.na(j) && !j %in% grp$i) add_to_group(j, g)
    if (!is.na(j)) {                                   # both records end up in the same group
      old <- grp$group[grp$i == i][1]
      grp$group[grp$group == old] <- grp$group[grp$i == j][1]
    }
  }
  k <- match(df$occurrenceID[grp$i], man$occurrenceID)
  grp$decision      <- if_else(!is.na(k), paste0(man$decision[k], " (manual)"), grp$decision)
  grp$manual_reason <- man$reason[k]
  grp <- grp %>% group_by(group) %>%
    mutate(kept_provider = {
      kept <- !str_starts(decision, "exclude")
      paste(unique(provider[kept & priority == min(priority[kept])]), collapse = " / ")
    }) %>%
    ungroup()
  log_step("D4", "Manual decisions applied", sum(!is.na(k)))
}

grp <- grp %>% mutate(exclude = str_starts(decision, "exclude"))
log_step("D3", "Records in duplicate groups", nrow(grp))
log_step("D3", "Duplicate groups", n_distinct(grp$group))
log_step("D3", "Groups left for review", n_distinct(grp$group[str_detect(grp$decision, "review")]))


# ============================================================================================================
# 5. D5: DOCUMENT THE KEPT RECORDS, EXPORT
# ============================================================================================================

ex_by_group <- grp %>% filter(exclude) %>%
  group_by(group) %>%
  summarise(ex_ids = paste(df$occurrenceID[i], collapse = "; "),
            ex_seq = paste(na.omit(empty_to_na(df$associatedSequences[i])), collapse = " | "),
            .groups = "drop")
# One kept record: its duplicates are the same specimen(s). Several kept records (e.g. 12 MEBT specimens
# of one event and 1 sequenced record): the excluded record is one of them, which one is unknown.
kept <- grp %>% filter(!exclude, priority == ave(priority, group, FUN = min)) %>%
  left_join(ex_by_group, by = "group") %>% filter(!is.na(ex_ids)) %>%
  mutate(n_kept = ave(i, group, FUN = length))
df$associatedOccurrences[kept$i] <- append_pipe(df$associatedOccurrences[kept$i],
                                                if_else(kept$n_kept == 1, paste0("same specimen(s) also published as: ", kept$ex_ids),
                                                        paste0("one of the specimens of this collecting event also published as: ", kept$ex_ids)))
single <- kept$n_kept == 1
df$associatedSequences[kept$i[single]] <- append_pipe(df$associatedSequences[kept$i[single]], empty_to_na(kept$ex_seq[single]))
df$modified[kept$i] <- RUN_TIME

excluded <- df[grp$i[grp$exclude], ] %>%
  mutate(duplicate_group = grp$group[grp$exclude],
         duplicate_of = map_chr(duplicate_group, ~ paste(df$occurrenceID[grp$i[grp$group == .x & !grp$exclude]], collapse = "; ")),
         exclusion_reason = if_else(!is.na(grp$manual_reason[grp$exclude]),
                                    paste0("Duplicate (manual decision): ", grp$manual_reason[grp$exclude]),
                                    paste0("Duplicate of a record from a provider closer to the specimen (",
                                           grp$kept_provider[grp$exclude], ")")))
df_out <- df[-grp$i[grp$exclude], ]
stopifnot(nrow(df_out) + nrow(excluded) == N_START, !anyDuplicated(df_out$occurrenceID))
log_step("D5", "Duplicates excluded", nrow(excluded))
log_step("D5", "Records in the final dataset", nrow(df_out))

groups_sheet <- grp %>%
  transmute(group, decision, provider, priority, occurrenceID = df$occurrenceID[i],
            scientificName = df$scientificName[i], eventDate = df$eventDate[i], recordedBy = df$recordedBy[i],
            individualCount = n_ind, locality = coalesce(df$locality[i], df$verbatimLocality[i]),
            decimalLatitude = df$decimalLatitude[i], decimalLongitude = df$decimalLongitude[i],
            institutionCode = df$institutionCode[i], references = df$references[i]) %>%
  arrange(group, priority)
# Possible duplicates NOT grouped automatically, to check by eye: same species, same day, different
# providers, compatible coordinates, but collector different or missing (rule D2 needs the same collector)
cand <- keys %>% filter(!is.na(day), species != "", !i %in% grp$i) %>%
  group_by(species, day) %>% filter(n_distinct(provider) > 1) %>% ungroup()
possible_sheet <- cand %>%
  group_by(species, day) %>%
  filter({
    d <- outer(seq_along(i), seq_along(i), Vectorize(function(a, b)
      haversine(lat[a], lon[a], lat[b], lon[b])))
    ok <- is.na(d) | d <= pmax(MAX_DISTANCE_M, outer(unc, unc, "+"))
    diag(ok) <- FALSE
    rowSums(ok & outer(provider, provider, "!=")) > 0
  }) %>%
  ungroup() %>%
  transmute(candidate_set = paste(species, day), provider, priority, occurrenceID = df$occurrenceID[i],
            scientificName = df$scientificName[i], eventDate = df$eventDate[i], recordedBy = df$recordedBy[i],
            individualCount = n_ind, locality = coalesce(df$locality[i], df$verbatimLocality[i]),
            decimalLatitude = df$decimalLatitude[i], decimalLongitude = df$decimalLongitude[i],
            references = df$references[i]) %>%
  arrange(candidate_set, priority)
log_step("D5", "Possible duplicates to check by eye (records)", nrow(possible_sheet))

links_sheet <- links %>% transmute(occurrenceID_a = df$occurrenceID[a], occurrenceID_b = df$occurrenceID[b],
                                   provider_a = keys$provider[a], provider_b = keys$provider[b], rule)

write_tab(df_out, file.path(output_dir, paste0("BEEPR_05_dedup_", RUN_DATE, ".txt")))
write_xlsx(excluded, file.path(output_dir, paste0("BEEPR_05_dedup_excluded_", RUN_DATE, ".xlsx")))
write_xlsx(list(qc_log = qc_log,
                groups = groups_sheet,
                to_review = filter(groups_sheet, group %in% group[str_detect(decision, "review")]),
                possible_duplicates = possible_sheet,
                links = links_sheet,
                providers = count(keys, provider, priority, name = "n_records") %>% arrange(priority, desc(n_records)),
                session = tibble(item = c("R", "input file", "run time"),
                                 value = c(R.version.string, basename(input_file), RUN_TIME))),
           file.path(output_dir, paste0("BEEPR_05_dedup_report_", RUN_DATE, ".xlsx")))

print(qc_log, n = Inf)

# # A tibble: 10 × 3
# step  description                                       n
# <chr> <chr>                                         <int>
#   1 0     Georeferenced dataset imported                 5431
# 2 D1    Sequence links found                             12
# 3 D2    Same-event links found (pairs)                   53
# 4 D4    Manual decisions applied                          1
# 5 D3    Records in duplicate groups                      61
# 6 D3    Duplicate groups                                 18
# 7 D3    Groups left for review                            0
# 8 D5    Duplicates excluded                              17
# 9 D5    Records in the final dataset                   5414
# 10 D5    Possible duplicates to check by eye (records)    56
