##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 07 - Figures and tables for the datapaper: maps, sampling biases, inventory completeness
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-12-22
#
#   INPUT   output/BEEPR_occurrence_full_<date>.txt   final dataset (script 06), all records
#
#   FIGURES (figures/, PDF + PNG 300 dpi)              DATA BEHIND EACH FIGURE (figures/data/, CSV)
#     Figure2   records on the map (uncertainty <= 10 km)   fig2_records_by_precision.csv
#     Figure3   species richness: rarefaction / extrapolation and Chao estimators
#     Figure4   taxonomic coverage (A) and completeness per family (B)
#     Figure5   records per year by source, with (A) and without (B) Bees_Of_SJ
#     Figure6   seasonality per family, with (A) and without (B) Bees_Of_SJ
#     Figure7   sampling effort, 2-km hexagons (all records)
#     Figure8   records on the map, one panel per source
#     Appendix2 completeness of Colletidae
#     Appendix3 sampling effort without Bees_Of_SJ
#     Appendix4 environmental / accessibility bias (elevation, roads, towns)
#     Appendix5 occAssess-type diagnostics per decade (records, species, identification, rarity bias)
#   TABLES (tables/)
#     Table1    taxonomic coverage (Word), Table_richness_estimators, Table_environmental_bias,
#               Table_decade_diagnostics
#
#   METHOD CHOICES (see the configuration below)
#   - Species = taxa identified to species level, qualified names included as distinct working
#     taxa ("Centris cf. lanipes", "Hylaeus sp. nov.", "Exomalopsis sp. near bahamica"); records
#     identified to genus or subgenus only are counted in record totals, not in species counts.
#   - Spatial analyses (hexagons, Chao2, environment) use only records whose coordinates are precise
#     enough for the grain of the analysis; the others are counted and reported, never plotted as
#     precise points.
#   - Environmental tests compare unique collecting localities (not records) with random background
#     points, so that a locality sampled 1,000 times does not weigh 1,000 times.
#   - Richness: Chao2 and incidence-based rarefaction/extrapolation (iNEXT). Sampling units = collecting
#     events by default (every dated species-level record counts, whatever its precision; records of
#     the same event are not independent, so events rather than records are the units); 5-km
#     hexagons as an alternative (RICHNESS_UNITS). Chao1 on records reported for comparison.
#
#   Data downloaded at run time: US Census 2020 boundaries, roads and places (tigris); elevation
#   (elevatr, AWS terrain tiles). They are cached by the packages.
#
##############################################################################################################


# ============================================================================================================
# 0. CONFIGURATION
# ============================================================================================================

library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(ggplot2)
library(patchwork)
library(scales)
library(sf)
library(tigris)      # US Census boundaries, roads, places
library(iNEXT)       # Chao estimators, rarefaction / extrapolation (Hsieh, Ma & Chao 2016)
library(elevatr)     # elevation (Appendix 4)
options(tigris_use_cache = TRUE)
if (packageVersion("iNEXT") < "3.0.0") stop("iNEXT >= 3.0.0 is required (install.packages('iNEXT')).")

base_dir   <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
output_dir <- file.path(base_dir, "output")
fig_dir    <- file.path(base_dir, "figures")
tab_dir    <- file.path(base_dir, "tables")
for (d in c(fig_dir, file.path(fig_dir, "data"), tab_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

input_file <- sort(list.files(output_dir, pattern = "^BEEPR_occurrence_full_\\d{4}-\\d{2}-\\d{2}\\.txt$", full.names = TRUE),
                   decreasing = TRUE)[1]

CRS_PR       <- 32161     # NAD83 / Puerto Rico & Virgin Islands (metres)
HEX_SIZE     <- 5000      # analysis grain: hexagons used as sampling units (Chao2, iNEXT, rarity bias), in m
HEX_MAX_UNC  <- 5000      # records used in these analyses: uncertainty <= 5 km (or not given, see below)
MAP_HEX_SIZE    <- 2000   # map grain: hexagons of the sampling-effort maps (Figure 7, Appendix 3), in m
MAP_HEX_MAX_UNC <- 2000   # records drawn on these maps: uncertainty <= the hexagon size (or not given)
ENV_MAX_UNC  <- 1000      # records used in environmental tests: uncertainty <= 1 km
USE_UNKNOWN_UNCERTAINTY <- TRUE   # records with coordinates but no uncertainty (survey sites, museum
                                  # GPS points) are treated as precise; set FALSE to exclude them
# Sampling units for richness and completeness (Figure 3, Figure 4B, Appendix 2):
#   "events"   = collecting events (source x day x locality x collector): uses EVERY dated species-level
#                record, whatever its coordinate precision (recommended: the question is how many species
#                the inventory holds, not where they are)
#   "hexagons" = 5-km hexagons: uses only records precise to HEX_MAX_UNC
RICHNESS_UNITS <- "events"
N_BACKGROUND <- 5000      # random background points for the environmental tests
SEED         <- 1
DECADE_START <- 1890

# Colours (one per family and per source)
pal_family <- c(Apidae = "#a6611a", Colletidae = "#dfc27d", Halictidae = "#80cdc1", Megachilidae = "#018571")
pal_source <- c(Bees_Of_SJ = "#b35806", GBIF = "#f1a340", iNaturalist_fromGBIF = "#fee0b6",
                MEBT = "#d8daeb", MZUPRRP = "#998ec3", SaraPrado_PC = "#542788")
source_labels <- c(Bees_Of_SJ = "Bees of San Juan", GBIF = "GBIF", iNaturalist_fromGBIF = "iNaturalist (via GBIF)",
                   MEBT = "MEBT", MZUPRRP = "MZUPRRP", SaraPrado_PC = "S. Prado collection")
MAP_XLIM <- c(-68.0, -65.2); MAP_YLIM <- c(17.85, 18.58)


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

theme_beepr <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"),
          strip.text = element_text(face = "bold"),
          plot.caption = element_text(size = base_size - 2, hjust = 0, colour = "grey30"),
          legend.position = "bottom")
}
theme_map <- function(base_size = 10) theme_beepr(base_size) + theme(panel.grid = element_blank(), axis.title = element_blank())

# every figure in PDF (vector, for the journal) and PNG (300 dpi, for drafts and slides)
save_fig <- function(plot, name, width = 17, height = 11) {
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), plot, width = width, height = height, units = "cm")
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot, width = width, height = height, units = "cm", dpi = 300, bg = "white")
  message("Saved: ", name)
}
save_data <- function(x, name) write.csv(x, file.path(fig_dir, "data", paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")

# hexagonal grid over the land, hexagons not clipped (all the same size)
make_hex <- function(land, size) {
  hex <- st_sf(geometry = st_make_grid(land, cellsize = size, square = FALSE))
  hex <- hex[lengths(st_intersects(hex, land)) > 0, ]
  hex$hex_id <- seq_len(nrow(hex))
  hex
}

# records per hexagon (0 where none)
hex_counts <- function(points, hex) {
  n <- lengths(st_intersects(hex, points))
  mutate(hex, n_records = n)
}

plot_hex <- function(hex, land, title, caption) {
  ggplot() +
    geom_sf(data = filter(hex, n_records == 0), fill = "white", colour = "grey85", linewidth = 0.1) +
    geom_sf(data = filter(hex, n_records > 0), aes(fill = n_records), colour = "grey85", linewidth = 0.1) +
    geom_sf(data = land, fill = NA, colour = "grey20", linewidth = 0.3) +
    scale_fill_viridis_c(option = "magma", direction = -1, trans = "log10", name = "Records per hexagon",
                         labels = label_comma()) +
    coord_sf(crs = 4326, xlim = MAP_XLIM, ylim = MAP_YLIM, expand = FALSE) +
    labs(title = title, caption = str_wrap(caption, 120)) +
    theme_map() +
    theme(legend.key.width = unit(1.5, "cm"))
}


# ============================================================================================================
# 2. DATA
# ============================================================================================================

message("Input: ", input_file)
occ <- read.delim(input_file, quote = "", na.strings = "", colClasses = "character", fileEncoding = "UTF-8",
                  check.names = FALSE)

occ <- occ %>%
  mutate(
    databaseSource = factor(databaseSource, levels = names(pal_source)),
    family = factor(family, levels = names(pal_family)),
    year   = suppressWarnings(as.integer(coalesce(year, substr(eventDate, 1, 4)))),
    month  = suppressWarnings(as.integer(coalesce(month, substr(eventDate, 6, 7)))),
    decade = floor(year / 10) * 10,
    lat = suppressWarnings(as.numeric(decimalLatitude)),
    lon = suppressWarnings(as.numeric(decimalLongitude)),
    unc = suppressWarnings(as.numeric(coordinateUncertaintyInMeters)),
    has_xy = !is.na(lat) & !is.na(lon),
    # species-level taxon without authorship; qualified names kept whole as working taxa
    species_level = taxonRank %in% c("species", "subspecies"),
    taxon = if_else(species_level & is.na(identificationQualifier),
                    word(scientificName, 1, 2),
                    str_squish(str_remove(scientificName, "\\s+\\(?[A-Z][^()]*\\d{4}\\)?$"))),
    species = if_else(species_level, taxon, NA_character_),
    precision = case_when(!has_xy ~ "no coordinates",
                          is.na(unc) ~ "not given",
                          unc <= 1000 ~ "<= 1 km",
                          unc <= 10000 ~ "1-10 km",
                          TRUE ~ "> 10 km"),
    use_hex = has_xy & (if (USE_UNKNOWN_UNCERTAINTY) is.na(unc) | unc <= HEX_MAX_UNC else !is.na(unc) & unc <= HEX_MAX_UNC),
    use_map = has_xy & (if (USE_UNKNOWN_UNCERTAINTY) is.na(unc) | unc <= MAP_HEX_MAX_UNC else !is.na(unc) & unc <= MAP_HEX_MAX_UNC),
    use_env = has_xy & (if (USE_UNKNOWN_UNCERTAINTY) is.na(unc) | unc <= ENV_MAX_UNC else !is.na(unc) & unc <= ENV_MAX_UNC)
  )
stopifnot(!anyNA(occ$databaseSource), !anyNA(occ$family))

N <- nrow(occ)
n_species <- n_distinct(na.omit(occ$species))
message(N, " records, ", n_species, " species-level taxa, ", sum(occ$has_xy), " with coordinates")

# land: US Census 2020 municipalities (includes Mona, Vieques, Culebra and the cays)
land <- counties(state = "PR", year = 2020, cb = TRUE) %>% st_union() %>% st_as_sf() %>% st_transform(CRS_PR)
main_island <- st_cast(land, "POLYGON") %>% mutate(area = as.numeric(st_area(.))) %>% slice_max(area, n = 1) %>% select(-area)

pts     <- occ %>% filter(has_xy) %>% st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>% st_transform(CRS_PR)
pts_hex <- filter(pts, use_hex)
pts_map_hex <- filter(pts, use_map)


# ============================================================================================================
# 3. MAPS: FIGURE 2 (all records) AND FIGURE 8 (per source)
# ============================================================================================================
# Only records whose location is meaningful at this scale are drawn: uncertainty <= 10 km or not given.
# Records with larger uncertainty (obscured iNaturalist coordinates, municipality-level localities)
# are not plotted as points; their number is given in the captions and they stay in every count.

MAP_MAX_UNC <- 10000
pts_map  <- pts %>% filter(is.na(unc) | unc <= MAP_MAX_UNC)
n_coarse <- nrow(pts) - nrow(pts_map)
fig2_data <- count(st_drop_geometry(pts), databaseSource, precision, name = "n_records")
save_data(fig2_data, "fig2_records_by_precision")

fig2 <- ggplot() +
  geom_sf(data = land, fill = "grey95", colour = "grey30", linewidth = 0.3) +
  geom_sf(data = pts_map, colour = "#1f4e79", size = 1.4, alpha = 0.6) +
  coord_sf(crs = 4326, xlim = MAP_XLIM, ylim = MAP_YLIM, expand = FALSE) +
  labs(title = "Bee occurrence records in Puerto Rico",
       caption = str_wrap(sprintf(
         "%s records with coordinate uncertainty <= %s km or not given. Not shown: %s records with uncertainty > %s km (obscured iNaturalist coordinates, municipality-level localities) and %s without coordinates. Base map: US Census Bureau 2020.",
         comma(nrow(pts_map)), MAP_MAX_UNC / 1000, comma(n_coarse), MAP_MAX_UNC / 1000, comma(N - nrow(pts))), 120)) +
  theme_map()
save_fig(fig2, "Figure2_records_map")

# panel titles give, per source, the number of records shown out of the total
shown <- count(st_drop_geometry(pts_map), databaseSource, name = "shown")
facet_labels <- occ %>% count(databaseSource, name = "total") %>% left_join(shown, by = "databaseSource") %>%
  mutate(shown = coalesce(shown, 0L),
         label = sprintf("%s: %s of %s records", source_labels[as.character(databaseSource)], comma(shown), comma(total)))
facet_labels <- setNames(facet_labels$label, as.character(facet_labels$databaseSource))

fig8 <- ggplot() +
  geom_sf(data = land, fill = "grey95", colour = "grey30", linewidth = 0.2) +
  # filled circles with a thin dark outline, so that the pale source colours stay visible
  geom_sf(data = pts_map, aes(fill = databaseSource), shape = 21, colour = "grey25", stroke = 0.15,
          size = 1.2, alpha = 0.85, show.legend = FALSE) +
  scale_fill_manual(values = pal_source) +
  facet_wrap(~ databaseSource, ncol = 2, labeller = labeller(databaseSource = facet_labels), drop = FALSE) +
  coord_sf(crs = 4326, xlim = MAP_XLIM, ylim = MAP_YLIM, expand = FALSE) +
  labs(title = "Bee occurrence records by data source",
       caption = str_wrap(sprintf(
         "Records with coordinate uncertainty <= %s km or not given (%s). Not shown: %s records with uncertainty > %s km and %s without coordinates. Base map: US Census Bureau 2020.",
         MAP_MAX_UNC / 1000, comma(nrow(pts_map)), comma(n_coarse), MAP_MAX_UNC / 1000, comma(N - nrow(pts))), 120)) +
  theme_map(9) +
  theme(panel.spacing.x = unit(0.8, "cm"),
        panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.3))
save_fig(fig8, "Figure8_records_map_by_source", width = 17, height = 11)


# ============================================================================================================
# ADDITIONAL: APPENDIX 1: FIELD SAMPLING SITES (E. Kardas, 2021-2023)
# ============================================================================================================
# Sites from the Google My Maps export (KML) or a CSV with columns site, lat, lon
sites_file <- file.path(base_dir, "Appendix1_sites.kml")      # or "Appendix1_sites.csv"
sites <- if (grepl("\\.kml$", sites_file)) {
  st_read(sites_file, quiet = TRUE) %>% st_zm() %>% select(site = Name)
} else {
  read.csv(sites_file) %>% st_as_sf(coords = c("lon", "lat"), crs = 4326)
}
sites <- st_transform(sites, CRS_PR)

appendix1 <- ggplot() +
  geom_sf(data = land, fill = "grey95", colour = "grey30", linewidth = 0.3) +
  geom_sf(data = sites, shape = 21, fill = "#1f4e79", colour = "white", size = 2.6, stroke = 0.5) +
  coord_sf(crs = 4326, xlim = MAP_XLIM, ylim = MAP_YLIM, expand = FALSE) +
  labs(title = "Field sampling sites (2021-2023)",
       caption = paste0(nrow(sites), " sites sampled by E. Kardas. Base map: US Census Bureau 2020.")) +
  theme_beepr()+
  theme(panel.grid = element_blank())
save_fig(appendix1, "Appendix1_field_sampling_sites", width = 17, height = 7)

# ============================================================================================================
# 4. SAMPLING EFFORT: FIGURE 7 (all) AND APPENDIX 3 (without Bees_Of_SJ)
# ============================================================================================================

hex     <- make_hex(land, HEX_SIZE)       # analysis grain (section 6-7)
hex_map <- make_hex(land, MAP_HEX_SIZE)   # map grain
effort_caption <- function(p) sprintf(
  "%s records with coordinate uncertainty <= %s km%s; %s hexagons of %s km, %s with at least one record (%.0f%%).",
  comma(nrow(p$points)), MAP_HEX_MAX_UNC / 1000, if (USE_UNKNOWN_UNCERTAINTY) " or not given" else "",
  comma(nrow(p$hex)), MAP_HEX_SIZE / 1000, comma(sum(p$hex$n_records > 0)), 100 * mean(p$hex$n_records > 0))

effort_all  <- list(points = pts_map_hex)
effort_all$hex  <- hex_counts(effort_all$points, hex_map)
effort_nosj <- list(points = filter(pts_map_hex, databaseSource != "Bees_Of_SJ"))
effort_nosj$hex <- hex_counts(effort_nosj$points, hex_map)

# Densest hexagon without the Bees of San Juan survey: where is it, and what is in it?
top_hex <- effort_nosj$hex %>% slice_max(n_records, n = 1)

# 1. Location of its centre (decimal degrees)
top_hex %>% st_centroid() %>% st_transform(4326) %>% st_coordinates()

# 2. The records that fall in it: source, municipality, locality
in_top <- effort_nosj$points[st_intersects(top_hex, effort_nosj$points)[[1]], ] %>% st_drop_geometry()
in_top <- as_tibble(in_top)
in_top %>% count(databaseSource, sort = TRUE)
in_top %>% count(county, locality, sort = TRUE) %>% print(n = 15)

in_top %>% filter(databaseSource == "iNaturalist_fromGBIF") %>%
  count(decimalLatitude, decimalLongitude, coordinateUncertaintyInMeters, sort = TRUE) %>%
  print(n = 10)
in_top %>% filter(databaseSource == "iNaturalist_fromGBIF") %>% count(recordedBy, sort = TRUE) %>% print(n = 10)

save_fig(plot_hex(effort_all$hex, land, sprintf("Sampling effort (records per %s-km hexagon)", MAP_HEX_SIZE / 1000),
                  effort_caption(effort_all)),
         "Figure7_sampling_effort_hex")
save_fig(plot_hex(effort_nosj$hex, land, "Sampling effort without the Bees of San Juan survey", effort_caption(effort_nosj)),
         "Appendix3_sampling_effort_hex_without_BeesOfSJ")
save_data(st_drop_geometry(effort_all$hex), "fig7_records_per_hexagon")


# ============================================================================================================
# 5. TEMPORAL COVERAGE: FIGURE 5 (records per year) AND FIGURE 6 (seasonality per family)
# ============================================================================================================

dated <- filter(occ, !is.na(year))

# Panels A and B are drawn as ONE plot with two facets, so that they share a single legend
two_panels <- function(d) bind_rows(
  mutate(d, panel = "A. All records"),
  mutate(filter(d, databaseSource != "Bees_Of_SJ"), panel = "B. Without Bees of San Juan"))

fig5 <- ggplot(count(two_panels(dated), panel, year, databaseSource), aes(year, n, fill = databaseSource)) +
  geom_col(width = 1) +
  facet_wrap(~ panel, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = pal_source, labels = source_labels, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = seq(DECADE_START, 2030, 10)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Year", y = "Records",
       caption = sprintf("%s dated records (%s without year).", comma(nrow(dated)), comma(N - nrow(dated)))) +
  theme_beepr() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), strip.text = element_text(face = "bold", hjust = 0, size = 11))
save_fig(fig5, "Figure5_records_per_year", width = 17, height = 17)
save_data(count(dated, year, databaseSource), "fig5_records_per_year_source")

season <- two_panels(dated) %>% filter(!is.na(month)) %>% count(panel, family, month) %>%
  tidyr::complete(panel, family, month = 1:12, fill = list(n = 0)) %>%
  group_by(panel, family) %>% mutate(share = n / sum(n)) %>% ungroup()
fig6 <- ggplot(season, aes(month, share, colour = family)) +
  geom_line(aes(linetype = family == "Colletidae", linewidth = family == "Colletidae")) +
  geom_point(size = 1.4) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
  scale_linewidth_manual(values = c(`FALSE` = 0.8, `TRUE` = 0.4), guide = "none") +
  facet_wrap(~ panel, ncol = 1) +
  scale_colour_manual(values = pal_family, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  scale_y_continuous(labels = label_percent()) +
  labs(x = NULL, y = "Share of the family's records") +
  theme_beepr() +
  theme(strip.text = element_text(face = "bold", hjust = 0, size = 11))+
  guides(colour = guide_legend(override.aes = list(linetype = c("solid", "22", "solid", "solid"),
                                                   linewidth = c(0.8, 0.4, 0.8, 0.8))))
save_fig(fig6, "Figure6_seasonality_family", width = 17, height = 17)
save_data(dated %>% filter(!is.na(month)) %>% count(databaseSource, family, month), "fig6_records_per_month_family")


# ============================================================================================================
# 6. RICHNESS AND COMPLETENESS: FIGURE 3, FIGURE 4, APPENDIX 2
# ============================================================================================================
# Incidence data: species x hexagon (presence). Sampling units = hexagons with at least one
# species-level record of sufficient precision.

if (RICHNESS_UNITS == "events") {
  inc <- occ %>% filter(!is.na(species), !is.na(eventDate)) %>%
    mutate(unit_id = paste(databaseSource, substr(eventDate, 1, 10),
                           coalesce(locality, verbatimLocality, locationID, county, ""), coalesce(recordedBy, ""), sep = " | ")) %>%
    distinct(unit_id, species, family)
  unit_label <- "collecting events"
} else {
  inc <- pts_hex %>% filter(!is.na(species)) %>%
    st_join(hex["hex_id"], join = st_within, left = FALSE) %>% st_drop_geometry() %>%
    transmute(unit_id = as.character(hex_id), species, family) %>% distinct()
  unit_label <- sprintf("%s-km hexagons", HEX_SIZE / 1000)
}
missing_species <- setdiff(na.omit(occ$species), inc$species)
if (length(missing_species)) message("Species not in the richness analysis (no usable sampling unit): ",
                                     paste(missing_species, collapse = "; "))

incidence_freq <- function(x) c(n_distinct(x$unit_id), as.integer(table(x$species)))
inc_all <- incidence_freq(inc)

abund <- occ %>% filter(!is.na(species)) %>% count(species) %>% pull(n)
chao2 <- ChaoRichness(inc_all, datatype = "incidence_freq")
chao1 <- ChaoRichness(abund,   datatype = "abundance")
richness_table <- bind_rows(
  tibble(estimator = paste0("Chao2 (incidence, ", unit_label, ")"), sampling_units = inc_all[1], chao2),
  tibble(estimator = "Chao1 (abundance, records)",       sampling_units = sum(abund),  chao1))
write.csv(richness_table, file.path(tab_dir, "Table_richness_estimators.csv"), row.names = FALSE)
print(richness_table)

# rarefaction / extrapolation up to twice the number of hexagons, with 95% confidence intervals
rare <- iNEXT(list(All = inc_all), q = 0, datatype = "incidence_freq", endpoint = 2 * inc_all[1], knots = 60)
curve <- rare$iNextEst$size_based %>% mutate(Method = factor(Method, levels = c("Rarefaction", "Observed", "Extrapolation")))
cov_obs <- curve %>% filter(Method == "Observed") %>% pull(SC)
save_data(curve, "fig3_rarefaction_extrapolation")

fig3 <- ggplot(curve, aes(t, qD)) +
  geom_ribbon(aes(ymin = qD.LCL, ymax = qD.UCL), fill = "#1f4e79", alpha = 0.15) +
  geom_line(data = filter(curve, Method != "Extrapolation"), colour = "#1f4e79", linewidth = 0.9) +
  geom_line(data = filter(curve, Method != "Rarefaction"), colour = "#1f4e79", linewidth = 0.9, linetype = "dashed") +
  geom_point(data = filter(curve, Method == "Observed"), colour = "#1f4e79", size = 2.5) +
  geom_hline(yintercept = chao2$Estimator, colour = "grey40", linetype = "dotted") +
  annotate("text", x = 2 * inc_all[1], y = chao2$Estimator, hjust = 1, vjust = -0.5, size = 3, colour = "grey30",
           label = sprintf("Chao2 = %.1f (95%% CI %.1f-%.1f)", chao2$Estimator, chao2$`95% Lower`, chao2$`95% Upper`)) +
  labs(title = "Species richness of the inventory",
       x = paste("Number of", unit_label, "sampled"), y = "Number of species",
       caption = str_wrap(sprintf("Rarefaction (solid) and extrapolation (dashed) with 95%% CI (iNEXT); %d species in %s %s; sample coverage %.1f%%.",
                                  length(inc_all) - 1, comma(inc_all[1]), unit_label, 100 * cov_obs), 120)) +
  theme_beepr()
save_fig(fig3, "Figure3_richness_rarefaction")

# per family
# same sampling units (all sampled hexagons) for every family, so the curves are comparable
inc_fam <- split(inc, inc$family, drop = TRUE) %>% map(~ c(inc_all[1], as.integer(table(.x$species))))
inc_fam <- inc_fam[map_int(inc_fam, length) > 2]          # at least 2 species to draw a curve
rare_fam <- iNEXT(inc_fam, q = 0, datatype = "incidence_freq", endpoint = 2 * inc_all[1], knots = 60)
curve_fam <- rare_fam$iNextEst$size_based %>% rename(family = Assemblage)
save_data(curve_fam, "fig4_appendix2_rarefaction_family")

plot_family_curves <- function(d, title) {
  ggplot(d, aes(t, qD, colour = family, fill = family)) +
    geom_ribbon(aes(ymin = qD.LCL, ymax = qD.UCL), alpha = 0.12, colour = NA) +
    geom_line(data = filter(d, Method != "Extrapolation"), linewidth = 0.8) +
    geom_line(data = filter(d, Method != "Rarefaction"), linewidth = 0.8, linetype = "dashed") +
    geom_point(data = filter(d, Method == "Observed"), size = 2) +
    scale_colour_manual(values = pal_family, name = NULL) + scale_fill_manual(values = pal_family, name = NULL) +
    labs(title = title, x = paste("Number of", unit_label, "sampled"), y = "Number of species") +
    theme_beepr()
}

taxo <- occ %>% group_by(family) %>%
  summarise(Records = n(), Species = n_distinct(na.omit(species)), .groups = "drop") %>%
  pivot_longer(c(Records, Species), names_to = "measure", values_to = "n")
fig4a <- ggplot(taxo, aes(family, n, fill = family)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = comma(n)), vjust = -0.3, size = 3) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = pal_family) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "A. Taxonomic coverage", x = NULL, y = NULL) +
  theme_beepr() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
fig4 <- fig4a / plot_family_curves(curve_fam, "B. Species accumulation per family") + plot_layout(heights = c(1, 1.2))
save_fig(fig4, "Figure4_taxonomic_coverage_completeness", width = 17, height = 19)
save_data(taxo, "fig4a_records_species_per_family")

if ("Colletidae" %in% curve_fam$family) {
  save_fig(plot_family_curves(filter(curve_fam, family == "Colletidae"), "Species accumulation: Colletidae"),
           "Appendix2_completeness_Colletidae", height = 9)
} else {
  message("Appendix 2 not drawn: Colletidae has fewer than 2 species (no curve possible); its records are in Figure 4A.")
}


# ============================================================================================================
# 7. APPENDIX 5: DIAGNOSTICS PER DECADE (occAssess-type, computed directly)
# ============================================================================================================
# Per decade and source: records, species, share of records identified to species.
# Rarity bias per decade (as in occAssess): r2 of a linear model between the number of records of
# each species and the number of hexagons where it occurs; high r2 = records proportional to
# range size (little bias towards common or rare species). Computed when >= 5 species.

decade_tab <- dated %>%
  group_by(decade, databaseSource) %>%
  # share computed BEFORE 'species' is redefined as a count inside summarise()
  summarise(records = n(), share_to_species = mean(!is.na(species)),
            n_species = n_distinct(na.omit(species)), .groups = "drop")

rarity <- pts_hex %>% filter(!is.na(species), !is.na(year)) %>%
  st_join(hex["hex_id"], join = st_within, left = FALSE) %>% st_drop_geometry() %>%
  group_by(decade = floor(year / 10) * 10, species) %>%
  summarise(n_records = n(), n_hex = n_distinct(hex_id), .groups = "drop") %>%
  group_by(decade) %>%
  summarise(n_species_hexagons = n(),
            rarity_r2 = if (n() >= 5 && sd(n_hex) > 0) suppressWarnings(summary(lm(n_records ~ n_hex))$r.squared) else NA_real_,
            .groups = "drop")
write.csv(left_join(decade_tab, rarity, by = "decade"), file.path(tab_dir, "Table_decade_diagnostics.csv"), row.names = FALSE)

# one legend (panel A); panels B and C use the same colours without repeating it
a5_records <- ggplot(decade_tab, aes(decade, records, fill = databaseSource)) +
  geom_col() + scale_fill_manual(values = pal_source, labels = source_labels, name = NULL, drop = FALSE) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "A. Records per decade", x = NULL, y = "Records") + theme_beepr()
a5_species <- ggplot(decade_tab, aes(decade, n_species, colour = databaseSource)) +
  geom_line(show.legend = FALSE) + geom_point(show.legend = FALSE) + scale_colour_manual(values = pal_source) +
  labs(title = "B. Species per decade", x = NULL, y = "Species") + theme_beepr()
a5_id <- ggplot(decade_tab, aes(decade, share_to_species, colour = databaseSource)) +
  geom_line(show.legend = FALSE) + geom_point(show.legend = FALSE) + scale_colour_manual(values = pal_source) +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1)) +
  labs(title = "C. Records identified to species", x = "Decade", y = NULL) + theme_beepr()
a5_rarity <- ggplot(filter(rarity, !is.na(rarity_r2)), aes(decade, rarity_r2)) +
  geom_line(colour = "grey30") + geom_point(colour = "grey30") + scale_y_continuous(limits = c(0, 1)) +
  labs(title = "D. Rarity bias (r2 records ~ range)", x = "Decade", y = NULL) + theme_beepr()
appendix5 <- (a5_records + a5_species) / (a5_id + a5_rarity) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_fig(appendix5, "Appendix5_decade_diagnostics", width = 19, height = 17)


# ============================================================================================================
# 8. APPENDIX 4: ENVIRONMENTAL / ACCESSIBILITY BIAS
# ============================================================================================================
# Unique collecting localities on the main island (precision <= 1 km) vs random background points.
# Variables: elevation (AWS terrain tiles), distance to the nearest primary/secondary road and to the
# nearest Census place (towns and communities). Two-sample Kolmogorov-Smirnov tests and medians.

set.seed(SEED)
localities <- pts %>% filter(use_env) %>% st_filter(main_island) %>%
  distinct(lat, lon, .keep_all = TRUE) %>% select(geometry) %>% mutate(type = "Collecting localities")
background <- st_sf(geometry = st_sample(main_island, N_BACKGROUND)) %>% mutate(type = "Random background")
env <- bind_rows(localities, background)

roads  <- primary_secondary_roads(state = "PR", year = 2020) %>% st_transform(CRS_PR)
places <- places(state = "PR", year = 2020, cb = TRUE) %>% st_transform(CRS_PR) %>% st_point_on_surface()
env$dist_road_km  <- as.numeric(st_distance(env, roads[st_nearest_feature(env, roads), ],  by_element = TRUE)) / 1000
env$dist_place_km <- as.numeric(st_distance(env, places[st_nearest_feature(env, places), ], by_element = TRUE)) / 1000
env$elevation_m   <- get_elev_point(st_transform(env, 4326), src = "aws", z = 10)$elevation

env_long <- env %>% st_drop_geometry() %>%
  pivot_longer(c(elevation_m, dist_road_km, dist_place_km), names_to = "variable", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(variable = recode(variable, elevation_m = "Elevation (m)", dist_road_km = "Distance to road (km)",
                           dist_place_km = "Distance to town (km)"))

env_tests <- env_long %>% group_by(variable) %>%
  summarise(n_localities = sum(type == "Collecting localities"), n_background = sum(type == "Random background"),
            median_localities = median(value[type == "Collecting localities"]),
            median_background = median(value[type == "Random background"]),
            KS_D = suppressWarnings(ks.test(value[type == "Collecting localities"], value[type == "Random background"])$statistic),
            KS_p = suppressWarnings(ks.test(value[type == "Collecting localities"], value[type == "Random background"])$p.value),
            .groups = "drop")
write.csv(env_tests, file.path(tab_dir, "Table_environmental_bias.csv"), row.names = FALSE)
print(env_tests)

appendix4 <- ggplot(env_long, aes(value, fill = type, colour = type)) +
  geom_density(alpha = 0.35, linewidth = 0.4) +
  facet_wrap(~ variable, scales = "free", ncol = 1) +
  scale_fill_manual(values = c("Collecting localities" = "#b35806", "Random background" = "grey60"), name = NULL) +
  scale_colour_manual(values = c("Collecting localities" = "#b35806", "Random background" = "grey40"), name = NULL) +
  labs(title = "Environmental and accessibility bias", x = NULL, y = "Density",
       caption = str_wrap(sprintf("%s unique collecting localities on the main island (uncertainty <= %s km) vs %s random points. Sources: AWS terrain tiles; US Census Bureau 2020 roads and places.",
                                  comma(nrow(localities)), ENV_MAX_UNC / 1000, comma(N_BACKGROUND)), 100)) +
  theme_beepr()
save_fig(appendix4, "Appendix4_environmental_bias", width = 15, height = 19)


# ============================================================================================================
# 9. TABLE 1: TAXONOMIC COVERAGE
# ============================================================================================================

table1 <- occ %>%
  mutate(level = case_when(species_level ~ "species", taxonRank == "subgenus" ~ "subgenus", TRUE ~ "genus")) %>%
  group_by(Family = family, Taxon = taxon, level) %>%
  summarise(Records = n(),
            Period = if (all(is.na(year))) "-" else if (min(year, na.rm = TRUE) == max(year, na.rm = TRUE))
              as.character(min(year, na.rm = TRUE)) else paste0(min(year, na.rm = TRUE), "-", max(year, na.rm = TRUE)),
            Sources = paste(source_labels[sort(unique(as.character(databaseSource)))], collapse = ", "),
            .groups = "drop") %>%
  arrange(Family, factor(level, levels = c("species", "subgenus", "genus")), Taxon) %>%
  mutate(Taxon = if_else(level == "species", Taxon, paste0(Taxon, " (", level, " only)"))) %>%
  select(-level)
write.csv(table1, file.path(tab_dir, "Table1_taxonomic_coverage.csv"), row.names = FALSE, fileEncoding = "UTF-8")

if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  ft <- flextable::flextable(table1) |>
    flextable::theme_booktabs() |>
    flextable::italic(j = "Taxon") |>
    flextable::merge_v(j = "Family") |>
    flextable::autofit()
  flextable::save_as_docx(
    "Table 1. Bee taxa recorded in Puerto Rico in the BEEPR database, with the number of records, the collection period and the data sources." = ft,
    path = file.path(tab_dir, "Table1_taxonomic_coverage.docx"))
}

# Records per island, assigned from coordinates and municipality
# (the Darwin Core 'island' field is incomplete)
islands <- occ %>%
  mutate(island_xy = case_when(
    lon < -67.75 & lat < 18.2                                       ~ "Mona",
    county == "Vieques" | (lon > -65.6 & lon < -65.2 & lat < 18.2)  ~ "Vieques",
    county == "Culebra" | (lon > -65.4 & lat > 18.25)               ~ "Culebra",
    lat < 17.91 & lon > -66.6 & lon < -66.45                        ~ "Caja de Muertos",
    TRUE                                                            ~ "Main island or unknown")) %>%
  group_by(island_xy) %>%
  summarise(records = n(), species = n_distinct(na.omit(species)),
            first = min(year, na.rm = TRUE), last = max(year, na.rm = TRUE),
            since_2000 = sum(year >= 2000, na.rm = TRUE), .groups = "drop")
write.csv(islands, file.path(tab_dir, "Records_per_island.csv"), row.names = FALSE)
print(islands)
# ============================================================================================================
# 10. NUMBERS FOR THE TEXT
# ============================================================================================================

numbers <- tibble(
  item = c("records", "records with coordinates", "records used in hexagon analyses (5 km)", "records with a year",
           "first year", "last year", "families", "genera", "species-level taxa", "map hexagons with records",
           "maximum records per hexagon", "maximum records per hexagon without Bees of San Juan",
           "Chao2 estimate", "Chao2 95% CI", "sample coverage", "unique localities (environment)",
           "records on the effort maps", "map hexagon size (km)", "analysis hexagon size (km)"),
  value = c(N, nrow(pts), nrow(pts_hex), nrow(dated), min(dated$year), max(dated$year),
            n_distinct(occ$family), n_distinct(occ$genus), n_species, sum(effort_all$hex$n_records > 0),
            max(effort_all$hex$n_records), max(effort_nosj$hex$n_records),
            round(chao2$Estimator, 1), sprintf("%.1f-%.1f", chao2$`95% Lower`, chao2$`95% Upper`),
            sprintf("%.1f%%", 100 * cov_obs), nrow(localities),
            nrow(pts_map_hex), MAP_HEX_SIZE / 1000, HEX_SIZE / 1000))
stopifnot(length(numbers$item) == length(numbers$value))  # can't catch a swap, only a missing value
write.csv(numbers, file.path(tab_dir, "Numbers_for_the_text.csv"), row.names = FALSE)
print(numbers, n = Inf)
writeLines(capture.output(sessionInfo()), file.path(tab_dir, paste0("sessionInfo_07_", Sys.Date(), ".txt")))

# # A tibble: 17 × 2
# item                                    value     
# <chr>                                   <chr>     
#   1 records                                 5414      
# 2 records with coordinates                5331      
# 3 records used in hexagon analyses (5 km) 4674      
# 4 records with a year                     5347      
# 5 first year                              1899      
# 6 last year                               2026      
# 7 families                                4         
# 8 genera                                  18        
# 9 species-level taxa                      39        
# 10 map hexagons with records               556       
# 11 Chao2 estimate                          47        
# 12 Chao2 95% CI                            40.0-103.8
# 13 sample coverage                         99.9%     
# 14 unique localities (environment)         1245      
# 15 records on the effort maps              4393      
# 16 map hexagon size (km)                   2         
# 17 analysis hexagon size (km)              5     
