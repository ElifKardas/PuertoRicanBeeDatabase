##############################################################################################################
#
#          BEEPR - Creating a database of bees from Puerto Rico
#          Museum collection dataset, all combined
#          SUMMARIZING AND MAPS
#          Elif Kardas (elif.kardas@umons.ac.be) - last update: Aug 3rd 2026
#
##############################################################################################################

setwd("/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES/")

#input file
combined_df <- read.delim(
  "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES/BEEPR-combined-Geocoded.txt",
  header = TRUE,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  quote = ""
)


############################################################
# PUBLICATION-QUALITY MAP – PUERTO RICO OCCURRENCES
############################################################

# ---- 1. PACKAGES ----
library(sf)
library(ggplot2)
library(dplyr)
library(rnaturalearth)
library(rnaturalearthhires)

# ---- 2. BASE MAP (HIGH RES, INCLUDES CULEBRA) ----
pr <- ne_countries(
  scale = "large",
  returnclass = "sf"
) %>%
  filter(admin == "Puerto Rico")

# ---- 3. Count occurrences with georeferences vs. without ----
combined_df %>%
  summarise(
    total_rows = n(),
    rows_with_coordinates = sum(!is.na(decimalLatitude) & !is.na(decimalLongitude)),
    rows_without_coordinates = sum(is.na(decimalLatitude) | is.na(decimalLongitude))
  )

# Create dataframe with and without coordinates
occ_with <- combined_df[!is.na(combined_df$decimalLatitude) & !is.na(combined_df$decimalLongitude), ]
occ_missing <- combined_df[is.na(combined_df$decimalLatitude) | is.na(combined_df$decimalLongitude), ]

# Define the bounding box for Puerto Rico
lat_min <- 17.8
lat_max <- 18.6
lon_min <- -68.0
lon_max <- -65.1

# Keep only coordinates inside the rough bounding box
occ_with <- occ_with %>%
  filter(decimalLatitude  >= lat_min &
           decimalLatitude  <= lat_max &
           decimalLongitude >= lon_min &
           decimalLongitude <= lon_max)

# ---- 4. Convert to sf object for plotting ----
occ_with_sf <- st_as_sf(occ_with,
                        coords = c("decimalLongitude", "decimalLatitude"),
                        crs = 4326)

# ---- 5. Ensure CRS match BEFORE spatial operations ----
occ_with_sf <- st_transform(occ_with_sf, st_crs(pr))

# Keep only points inside the PR polygon (use polygon check, more precise)
occ_with_sf <- occ_with_sf[lengths(st_within(occ_with_sf, pr)) > 0, ]

#################################
# ---- 4. PUBLICATION MAP 1 ----
#################################
# Keep only rows with non-missing databaseSource
occ_with_sf_clean <- occ_with_sf %>%
  filter(!is.na(databaseSource) & databaseSource != "")

p <- ggplot() +
  
  # Land
  geom_sf(
    data = pr,
    fill = "grey95",
    color = "grey30",
    linewidth = 0.4
  ) +
  
  # Occurrence points
  geom_sf(
    data = occ_with_sf,
    color = "#1f4e79",
    size = 2,
    alpha = 0.8
  ) +
  
  # Map extent (Puerto Rico + Vieques + Culebra)
  coord_sf(
    xlim = c(-68.05, -65.2),
    ylim = c(17.5, 18.8),
    expand = FALSE
  ) +
  
  # Titles
  labs(
    title = "Bee occurrence records in Puerto Rico",
    subtitle = "Including Mona, Vieques and Culebra islands",
    caption = "Base map: Natural Earth (1:10m). 
Occurrence data: Bees_Of_SJ, GBIF (clean), MEBT (georeferenced), MZUPRRP, SaraPrado_PC"
  ) +
  
  # Clean theme
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 8, hjust = 0),
    axis.text = element_text(size = 9)
  )

p

#export
ggsave(
  "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES/maps/puerto_rico_occurrences_map1.pdf",
  plot = p,
  width = 15,
  height = 10,
  units = "cm"
)

#################################
# ---- 4. PUBLICATION MAP 2 ----
#################################
############################################################
# FACET MAP BY dataSource
############################################################

# Then plot
p2 <- ggplot() +
  geom_sf(data = pr, fill = "grey95", color = "grey30", linewidth = 0.4) +
  geom_sf(data = occ_with_sf_clean, color = "#1f4e79", size = 1.8, alpha = 0.8) +
  facet_wrap(~ databaseSource, nrow=3, ncol=2) +
  coord_sf(xlim = c(-68.05, -65.2), ylim = c(17.5, 18.8), expand = FALSE) +
  labs(
    title = "Bee occurrence records in Puerto Rico",
    subtitle = "Faceted by database source",
    caption = "Base map: Natural Earth (1:10m)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  )

p2


#export
ggsave(
  "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES/maps/puerto_rico_occurrences_map2.pdf",
  plot = p2,
  width = 25,
  height = 12.5,
  units = "cm"
)



############################################################################################
############################################################################################
############################################################################################
############################################################################################
############################################################################################

# ========================
# 1. PACKAGES
# ========================
#install.packages(c("dplyr", "ggplot2", "sf", "lubridate", "viridis"))
library(dplyr)
library(ggplot2)
library(sf)
library(lubridate)
library(viridis)

# ========================
# 2. DATA CHECKS
# ========================

# Ensure sf object
stopifnot(inherits(occ_with_sf_clean, "sf"))

# Remove records without coordinates
occ_with_sf_clean <- occ_with_sf_clean |> 
  filter(!st_is_empty(geometry))

# ------------------------------------------------------------
# Spatial sampling effort using true spatial hexagons
# Occurrence-record density used as a proxy for sampling effort
# ------------------------------------------------------------

library(sf)
library(dplyr)
library(ggplot2)
library(viridis)


# ------------------------------------------------------------
# 1. Project data to UTM zone 20N
# ------------------------------------------------------------

occ_utm <- st_transform(
  occ_with_sf_clean,
  32620
)

pr_utm <- st_transform(
  pr,
  32620
)


# ------------------------------------------------------------
# 2. Keep valid occurrence points
# ------------------------------------------------------------

occ_utm <- occ_utm |>
  filter(
    st_geometry_type(geometry) == "POINT"
  ) |>
  filter(
    !st_is_empty(geometry)
  ) |>
  filter(
    st_is_valid(geometry)
  )


# ------------------------------------------------------------
# 3. Create a true spatial hexagonal grid
# ------------------------------------------------------------

# Hexagon cell size in meters
# 5000 = 5 km

hex_size <- 5000

hex_grid <- st_make_grid(
  pr_utm,
  cellsize = hex_size,
  square = FALSE,
  what = "polygons"
) |>
  st_as_sf()


# ------------------------------------------------------------
# 4. Keep hexagons intersecting Puerto Rico
# ------------------------------------------------------------

# Keep complete hexagons that intersect the island.
#
# We do NOT clip the hexagons to the coastline.
# This keeps all hexagons geometrically identical and prevents
# distorted/partial hexagons along the coast.
#
# The Puerto Rico coastline is drawn on top of the hexagons
# later in the plot to clearly define the island boundary.

hex_grid <- hex_grid[
  st_intersects(
    hex_grid,
    pr_utm,
    sparse = FALSE
  ) |>
    apply(1, any),
]


# ------------------------------------------------------------
# 5. Give each hexagon a unique ID
# ------------------------------------------------------------

hex_grid$hex_id <- seq_len(
  nrow(hex_grid)
)


# ------------------------------------------------------------
# 6. Count occurrence records in each hexagon
# ------------------------------------------------------------

# Each occurrence point is assigned to the hexagon
# in which it occurs.

occ_hex <- st_join(
  occ_utm,
  hex_grid,
  join = st_intersects,
  left = FALSE
) |>
  st_drop_geometry() |>
  count(
    hex_id,
    name = "record_count"
  )


# ------------------------------------------------------------
# 7. Add record counts to the hexagonal grid
# ------------------------------------------------------------

# Hexagons without occurrence records receive a value of 0.

hex_grid <- hex_grid |>
  left_join(
    occ_hex,
    by = "hex_id"
  ) |>
  mutate(
    record_count = coalesce(
      record_count,
      0L
    )
  )

# ------------------------------------------------------------
# 8. Prepare values for plotting
# ------------------------------------------------------------

hex_grid <- hex_grid |>
  mutate(
    record_count_plot = if_else(
      record_count == 0,
      NA_real_,
      as.numeric(record_count)
    )
  )


# ------------------------------------------------------------
# 9. Plot spatial sampling effort
# ------------------------------------------------------------

p_spatial_bias <- ggplot() +
  
  # ----------------------------------------------------------
# Hexagonal sampling-effort grid
# ----------------------------------------------------------

geom_sf(
  data = hex_grid,
  aes(
    fill = record_count_plot
  ),
  color = NA,
  alpha = 0.9
) +
  
  # ----------------------------------------------------------
# Puerto Rico coastline
#
# Hexagons are NOT clipped to the coastline.
# The boundary is drawn on top of the grid.
# ----------------------------------------------------------

geom_sf(
  data = pr_utm,
  fill = NA,
  color = "grey40",
  linewidth = 0.3
) +
  
  # ----------------------------------------------------------
# Sampling-effort scale
# ----------------------------------------------------------

scale_fill_viridis_c(
  option = "C",
  name = "Occurrence records",
  na.value = "white"
) +
  
  # ----------------------------------------------------------
# Spatial coordinates
# ----------------------------------------------------------

coord_sf(
  expand = FALSE
) +
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  title = "Spatial sampling effort",
  subtitle = "Occurrence-record density in Puerto Rico",
  caption = paste(
    "Occurrence-record density used as a proxy for sampling effort.
    5-km hexagonal grid; UTM zone 20N (EPSG:32620)"
  )
) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank()
  )


# ------------------------------------------------------------
# 10. Display
# ------------------------------------------------------------

p_spatial_bias
#export
#export
ggsave(
  "maps/puerto_rico_spatial_bias.pdf",
  plot = p_spatial_bias,
  width = 15,
  height = 10,
  units = "cm"
)


# ------------------------------------------------------------
# Spatial sampling effort WITHOUT "Bees_Of_SJ"
# True spatial hexagons
# Zero-record cells shown in white
# ------------------------------------------------------------

# ------------------------------------------------------------
# 1. Remove "Bees_Of_SJ" records
# ------------------------------------------------------------

occ_with_sf_clean_wbosj <- occ_with_sf_clean |>
  filter(
    databaseSource != "Bees_Of_SJ"
  )


# ------------------------------------------------------------
# 2. Project data to UTM zone 20N
# ------------------------------------------------------------

occ_utm <- st_transform(
  occ_with_sf_clean_wbosj,
  32620
)

pr_utm <- st_transform(
  pr,
  32620
)


# ------------------------------------------------------------
# 3. Keep valid occurrence points
# ------------------------------------------------------------

occ_utm <- occ_utm |>
  filter(
    st_geometry_type(geometry) == "POINT"
  ) |>
  filter(
    !st_is_empty(geometry)
  ) |>
  filter(
    st_is_valid(geometry)
  )


# ------------------------------------------------------------
# 4. Create a true spatial hexagonal grid
# ------------------------------------------------------------

# Hexagon cell size in meters
# 5000 = 5 km

hex_size <- 5000

hex_grid_wbosj <- st_make_grid(
  pr_utm,
  cellsize = hex_size,
  square = FALSE,
  what = "polygons"
) |>
  st_as_sf()


# ------------------------------------------------------------
# 5. Keep hexagons intersecting Puerto Rico
# ------------------------------------------------------------

# Hexagons are NOT clipped to the coastline.
# This keeps all hexagons geometrically identical.
#
# The Puerto Rico coastline is drawn on top of the grid
# later in the plot.

hex_grid_wbosj <- hex_grid_wbosj[
  st_intersects(
    hex_grid_wbosj,
    pr_utm,
    sparse = FALSE
  ) |>
    apply(1, any),
]


# ------------------------------------------------------------
# 6. Give each hexagon a unique ID
# ------------------------------------------------------------

hex_grid_wbosj$hex_id <- seq_len(
  nrow(hex_grid_wbosj)
)


# ------------------------------------------------------------
# 7. Count occurrence records in each hexagon
# ------------------------------------------------------------

occ_hex_wbosj <- st_join(
  occ_utm,
  hex_grid_wbosj,
  join = st_intersects,
  left = FALSE
) |>
  st_drop_geometry() |>
  count(
    hex_id,
    name = "record_count"
  )


# ------------------------------------------------------------
# 8. Add record counts to the hexagonal grid
# ------------------------------------------------------------

# Hexagons without records receive 0.

hex_grid_wbosj <- hex_grid_wbosj |>
  left_join(
    occ_hex_wbosj,
    by = "hex_id"
  ) |>
  mutate(
    record_count = coalesce(
      record_count,
      0L
    )
  )


# ------------------------------------------------------------
# 9. Prepare values for plotting
# ------------------------------------------------------------

# Zero-record cells are converted to NA for plotting.
# scale_fill_viridis_c() will display those cells as white.

hex_grid_wbosj <- hex_grid_wbosj |>
  mutate(
    record_count_plot = if_else(
      record_count == 0,
      NA_real_,
      as.numeric(record_count)
    )
  )


# ------------------------------------------------------------
# 10. Plot spatial sampling effort
# ------------------------------------------------------------

p_spatial_bias_wbosj <- ggplot() +
  
  # ----------------------------------------------------------
# Hexagonal sampling-effort grid
# ----------------------------------------------------------

geom_sf(
  data = hex_grid_wbosj,
  aes(
    fill = record_count_plot
  ),
  color = NA,
  alpha = 0.9
) +
  
  # ----------------------------------------------------------
# Puerto Rico coastline
#
# Hexagons are NOT clipped to the coastline.
# The boundary is drawn on top of the grid.
# ----------------------------------------------------------

geom_sf(
  data = pr_utm,
  fill = NA,
  color = "grey40",
  linewidth = 0.3
) +
  
  # ----------------------------------------------------------
# Sampling-effort scale
# ----------------------------------------------------------

scale_fill_viridis_c(
  option = "C",
  name = "Occurrence records",
  na.value = "white"
) +
  
  # ----------------------------------------------------------
# Spatial coordinates
# ----------------------------------------------------------

coord_sf(
  expand = FALSE
) +
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  title = "Spatial sampling effort",
  subtitle = paste(
    "Occurrence-record density in Puerto Rico
    (excluding Bees_Of_SJ dataset)"
  ),
  caption = paste(
    "Occurrence-record density used as a proxy for sampling effort.
    5-km hexagonal grid; UTM zone 20N (EPSG:32620)"
  )
) +
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_minimal() +
  
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank()
  )


# ------------------------------------------------------------
# 11. Display
# ------------------------------------------------------------

p_spatial_bias_wbosj


# ------------------------------------------------------------
# 12. Export
# ------------------------------------------------------------

ggsave(
  "maps/puerto_rico_spatial_bias_wbosj.pdf",
  plot = p_spatial_bias_wbosj,
  width = 15,
  height = 10,
  units = "cm",
  dpi = 300
)


# ========================
# 4. TEMPORAL BIAS
# ========================

# ---- A. Records per year ----

occ_year <- occ_with_sf_clean |>
  mutate(year = as.numeric(year)) |>
  filter(!is.na(year)) |>
  count(year)

p_temporal_year <- ggplot(occ_year, aes(x = year, y = n)) +
  geom_col() +
  labs(
    title = "Temporal sampling bias",
    subtitle = "Number of occurrence records per year",
    x = "Year",
    y = "Number of records"
  ) +
  theme_minimal()

p_temporal_year
#export
ggsave(
  "maps/puerto_rico_temporal_year.pdf",
  plot = p_temporal_year,
  width = 15,
  height = 10,
  units = "cm"
)


# ---- B. Seasonal bias (month) ----

occ_month <- occ_with_sf_clean |>
  mutate(month = as.numeric(month)) |>
  filter(!is.na(month)) |>
  count(month)

p_temporal_month <- ggplot(occ_month, aes(x = month, y = n)) +
  geom_col() +
  scale_x_continuous(breaks = 1:12) +
  labs(
    title = "Seasonal sampling bias",
    subtitle = "Number of records per month",
    x = "Month",
    y = "Number of records"
  ) +
  theme_minimal()

p_temporal_month
#export
#export
ggsave(
  "maps/puerto_rico_temporal_month.pdf",
  plot = p_temporal_month,
  width = 15,
  height = 10,
  units = "cm"
)

# Without "Bees_Of_SJ":
season_family_wbosj <- occ_with_sf_clean |>
  filter(
    !is.na(family),
    databaseSource != "Bees_Of_SJ"
  ) |>
  count(family, month_factor)

p_season_family_wbosj <- ggplot(season_family_wbosj,
                                aes(x = month_factor, y = n, fill = family)) +
  geom_col(position = "stack") +
  labs(
    title = "Seasonal sampling bias per bee family in Puerto Rico 
    (excluding Bees_Of_SJ dataset)",
    x = "Month",
    y = "Number of records",
    fill = "Family"
  ) +
  theme_minimal()

p_season_family_wbosj

#export
ggsave(
  "maps/puerto_rico_season_family_bias_wbosj.pdf",
  plot = p_season_family_wbosj,
  width = 15,
  height = 10,
  units = "cm"
)


# ========================
# 5. TAXONOMIC BIAS
# ========================
# Bias among families

occ_family <- occ_with_sf_clean |>
  filter(!is.na(family)) |>
  count(family, sort = TRUE)

p_taxonomic_bias <- ggplot(
  occ_family,
  aes(x = reorder(family, n), y = n)
) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(limits = c(0, 2550)) +
  labs(
    title = "Taxonomic sampling bias",
    subtitle = "Number of occurrence records per bee family",
    x = "Family",
    y = "Number of records"
  ) +
  theme_minimal()

p_taxonomic_bias

#export
ggsave(
  "maps/puerto_rico_taxonomic_bias.pdf",
  plot = p_taxonomic_bias,
  width = 15,
  height = 10,
  units = "cm"
)


############################################################
# SEASONAL BIAS ANALYSIS
# For data paper publication
############################################################

library(dplyr)
library(ggplot2)

# Ensure month is numeric and valid
occ_with_sf_clean <- occ_with_sf_clean |>
  mutate(month = as.numeric(month)) |>
  filter(!is.na(month), month >= 1, month <= 12)

# Convert month to ordered factor with labels
occ_with_sf_clean <- occ_with_sf_clean |>
  mutate(
    month_factor = factor(
      month,
      levels = 1:12,
      labels = month.abb
    )
  )



############################################################
# 1. SEASONAL BIAS PER FAMILY
############################################################

season_family <- occ_with_sf_clean |>
  filter(!is.na(family)) |>
  count(family, month_factor)

p_season_family <- ggplot(season_family,
                          aes(x = month_factor, y = n, fill = family)) +
  geom_col(position = "stack") +
  labs(
    title = "Seasonal sampling bias per bee family in Puerto Rico",
    x = "Month",
    y = "Number of records",
    fill = "Family"
  ) +
  theme_minimal()

p_season_family

#export
ggsave(
  "maps/puerto_rico_season_family_bias.pdf",
  plot = p_season_family,
  width = 15,
  height = 10,
  units = "cm"
)

############################################################
# 2. SEASONAL BIAS PER DATABASE
############################################################

season_database <- occ_with_sf_clean |>
  filter(!is.na(databaseSource)) |>
  count(databaseSource, month_factor)

p_season_database <- ggplot(season_database,
                            aes(x = month_factor, y = n, fill = databaseSource)) +
  geom_col(position = "stack") +
  labs(
    title = "Seasonal sampling bias per data source",
    x = "Month",
    y = "Number of records",
    fill = "Database"
  ) +
  theme_minimal()

p_season_database

#export
ggsave(
  "maps/puerto_rico_season_database_bias.pdf",
  plot = p_season_database,
  width = 15,
  height = 10,
  units = "cm"
)


############################################################
# 3. CIRCULAR SEASONAL PLOT (Ecology-style)
############################################################

season_total <- occ_with_sf_clean |>
  count(month_factor)

p_circular <- ggplot(season_total,
                     aes(x = month_factor, y = n)) +
  geom_col(fill = "#1f4e79") +
  coord_polar(start = 0) +
  labs(
    title = "Circular seasonal sampling pattern",
    subtitle = "Monthly distribution of occurrence records"
  ) +
  theme_minimal() +
  theme(
    axis.title = element_blank(),
    panel.grid = element_blank(),
    axis.text.y = element_blank()
  )

p_circular



############################################################
# SAMPLING EFFORT & TAXONOMIC COMPLETENESS
# For data paper publication
############################################################

library(dplyr)
library(ggplot2)

############################################################
# 1. SAMPLING EFFORT THROUGH TIME BY DATA SOURCE
############################################################

# Clean year
occ_time <- occ_with_sf_clean |>
  mutate(year = as.numeric(year)) |>
  filter(!is.na(year), !is.na(databaseSource)) |>
  count(year, databaseSource)
library(RColorBrewer)

# Get the database names from the full dataset
db_levels <- sort(unique(occ_with_sf_clean$databaseSource))

# Assign one color per database
db_colors <- setNames(
  brewer.pal(length(db_levels), "Set2"),
  db_levels
)

# Plot: stacked bars
p_sampling_time <- ggplot(
  occ_time,
  aes(x = year, y = n, fill = databaseSource)
) +
  geom_col() +
  labs(
    title = "Sampling effort through time",
    subtitle = "Number of occurrence records per year and data source",
    x = "Year",
    y = "Number of records",
    fill = "Data source"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  )+
  scale_fill_manual(values = db_colors)

p_sampling_time

#export
ggsave(
  "maps/puerto_rico_sampling_time_biases.pdf",
  plot = p_sampling_time,
  width = 15,
  height = 10,
  units = "cm"
)



# Without Bees_Of_SJ:

# cleaning year and taking out bees of san juan
occ_time <- occ_with_sf_clean |>
  mutate(year = as.numeric(year)) |>
  filter(!is.na(year), !is.na(databaseSource)) |>
  filter(databaseSource != "Bees_Of_SJ") |>
  count(year, databaseSource)

# Plot: stacked bars
p_sampling_time_wbosj <- ggplot(
  occ_time %>% filter(databaseSource != "Bees_Of_SJ"),
  aes(x = year, y = n, fill = databaseSource)
) +
  geom_col() +
  labs(
    title = "Sampling effort through time",
    subtitle = "Number of occurrence records per year and data source
    (excluding Bees_Of_SJ)",
    x = "Year",
    y = "Number of records",
    fill = "Data source"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  )+
  scale_fill_manual(values = db_colors, drop = FALSE)

p_sampling_time_wbosj

#export
ggsave(
  "maps/puerto_rico_sampling_time_biases_wbosj.pdf",
  plot = p_sampling_time_wbosj,
  width = 15,
  height = 10,
  units = "cm"
)

############################################################
# 2. TAXONOMIC COMPLETENESS CURVE
############################################################
# (Species accumulation curve)

# ---- IMPORTANT ---- species are based on the column: specificEpithet
# 
occ_tax <- occ_with_sf_clean |>
  filter(!is.na(specificEpithet), specificEpithet != "") |>
  arrange(year) |>
  mutate(record_id = row_number())

# Cumulative number of unique scientificName
occ_completeness <- occ_tax |>
  mutate(
    cumulative_species = cumsum(!duplicated(specificEpithet))
  ) |>
  group_by(record_id) |>
  summarise(
    records = max(record_id),
    specificEpithet = max(cumulative_species)
  )

# Plot completeness curve
p_completeness <- ggplot(
  occ_completeness,
  aes(x = records, y = specificEpithet)
) +
  geom_line(linewidth = 1) +
  labs(
    title = "Taxonomic completeness curve",
    subtitle = "Cumulative number of species as a function of sampling effort",
    x = "Number of records",
    y = "Cumulative species richness"
  ) +
  theme_minimal()

p_completeness # this is without the 95% IC for Chao1

#export
ggsave(
  "maps/puerto_rico_species_rarefaction_curve.pdf",
  plot = p_completeness,
  width = 15,
  height = 10,
  units = "cm"
)

# Add the 95% IC of Chao1 in the plot:
library(iNEXT)

# Abundance vector: number of records per species
abund_test <- occ_with_sf_clean %>%                      # your raw occurrence data
  filter(!is.na(specificEpithet), specificEpithet != "") %>%
  count(specificEpithet, name = "n") %>%
  pull(n)

chao_res <- ChaoRichness(abund_test, datatype = "abundance")
chao_res
# Observed Estimator Est_s.e. 95% Lower 95% Upper
# 1       38    42.165    4.882    38.673    63.764

#   Observed Estimator Est_s.e. 95% Lower 95% Upper

chao_est   <- chao_res$Estimator #42.165
chao_lower <- chao_res$`95% Lower` #38.673
chao_upper <- chao_res$`95% Upper` #63.764


p_completeness_95 <- ggplot(
  occ_completeness,
  aes(x = records, y = specificEpithet)
) +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf,
    ymin = chao_lower, ymax = chao_upper,
    fill = "red", alpha = 0.15
  ) +
  geom_line(linewidth = 1) +
  geom_hline(
    yintercept = chao_est,
    linetype = "dashed",
    color = "red",
    linewidth = 0.7
  ) +
  annotate(
    "text",
    x = max(occ_completeness$records), y = chao_est,
    label = paste0("Chao richness: ", round(chao_est, 1)),
    color = "red", vjust = -0.5, hjust = 1, size = 3.5
  ) +
  labs(
    title = "Taxonomic completeness curve",
    subtitle = "Cumulative number of species as a function of sampling effort",
    x = "Number of records",
    y = "Cumulative species richness"
  ) +
  theme_minimal()

p_completeness_95

ggsave(
  "maps/puerto_rico_species_rarefaction_curve_IC95.pdf",
  plot = p_completeness_95,
  width = 15,
  height = 10,
  units = "cm"
)


############################################################
# FAMILY-LEVEL TAXONOMIC COMPLETENESS CURVES
############################################################

library(dplyr)
library(ggplot2)

# ---- IMPORTANT ---- calculations are based on the column: family (no na and not empty) and the genus+species (for Colletidae, to not loose the entire family as none of the specimens were identified up to the species)

occ_family_comp <- occ_with_sf_clean |>
  filter(!is.na(family), family != "") |>
  filter(!is.na(genus), genus != "") |>                 # need at least genus-level ID
  mutate(
    year = as.numeric(year),
    taxon = if_else(
      !is.na(specificEpithet) & specificEpithet != "",
      paste(genus, specificEpithet),
      genus
    )
  ) |>
  arrange(year) |>
  group_by(family) |>
  mutate(
    record_order = row_number(),
    cumulative_species = cumsum(!duplicated(taxon))
  ) |>
  ungroup()

# Plot curves
p_family_completeness <- ggplot(
  occ_family_comp,
  aes(x = record_order,
      y = cumulative_species,
      color = family)
) +
  geom_line(linewidth = 1) +
  labs(
    title = "Family-level taxonomic completeness",
    subtitle = "Cumulative species richness per bee family",
    x = "Number of records (per family)",
    y = "Cumulative taxonomic richness (species)",
    color = "Family"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  )

p_family_completeness

#export
ggsave(
  "maps/puerto_rico_family_raref.pdf",
  plot = p_family_completeness,
  width = 15,
  height = 10,
  units = "cm"
)


# Colletidae is not seen, let's highlight its curve in another graph:

library(gghighlight)

p_family_completeness_colletidae <- ggplot(
  occ_family_comp,
  aes(x = record_order,
      y = cumulative_species,
      color = family)
) +
  geom_line(linewidth = 1) +
  gghighlight(
    family == "Colletidae",
    use_direct_label = FALSE,
    unhighlighted_params = list(linewidth = 0.6, colour = "grey85")
  ) +
  labs(
    title = "Family-level taxonomic completeness",
    subtitle = "Cumulative species richness per bee family (Colletidae highlighted)",
    x = "Number of records (per family)",
    y = "Cumulative taxonomic richness (species)",
    color = "Family"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  )

p_family_completeness_colletidae
ggsave(
  "maps/puerto_rico_family_raref_colletidae.pdf",
  plot = p_family_completeness_colletidae,
  width = 15,
  height = 10,
  units = "cm"
)
    



# Creating the panels sampling effort through time (with and without Bees_Of_SJ), with A and B 
# p_taxonomic_bias and p_family_completeness

# Combine the two plots
p_AB_Taxo <- p_family_completeness + p_taxonomic_bias +
  plot_annotation(tag_levels = "A")

# Display
p_AB_Taxo
# Save
ggsave(
  "maps/Panel_TaxoBias+Completeness.pdf",
  p_AB_Taxo,
  width = 25,
  height = 10,
  units = "cm",
  dpi = 300
)


# Creating the panels Taxonomic sampling bias and Family-level taxonomic completeness, with A and B 
# p_sampling_time and p_sampling_time_wbosj
library(patchwork)

# Combine the two plots
p_AB_samplingEffort <- p_sampling_time + p_sampling_time_wbosj +
  plot_annotation(tag_levels = "A")

# Display
p_AB_samplingEffort
# Save
ggsave(
  "maps/Panel_SamplingEffort_with_without_BOSJ.pdf",
  p_AB_samplingEffort,
  width = 25,
  height = 10,
  units = "cm",
  dpi = 300
)


# Creating the panels Taxonomic sampling bias and Family-level taxonomic completeness, with A and B 
# p_sampling_time and p_sampling_time_wbosj
library(patchwork)

# Combine the two plots
p_AB_seasonFam <- p_season_family + p_season_family_wbosj +
  plot_annotation(tag_levels = "A")

# Display
p_AB_seasonFam
# Save
ggsave(
  "maps/Panel_SeasonFam_with_without_BOSJ.pdf",
  p_AB_seasonFam,
  width = 26,
  height = 10,
  units = "cm",
  dpi = 300
)


# #CHAO1 ANALYSIS (additional calculation - not used)
# 
# ############################################################
# # CHAO1 RICHNESS ESTIMATION
# ############################################################
# 
# library(dplyr)
# library(vegan)
# 
# ############################################################
# # 1. PREPARE SPECIES ABUNDANCE VECTOR
# ############################################################
# 
# # Replace 'species' if needed => scientificName involves genera as well. Consider only species
# species_counts <- occ_with_sf_clean |>
#   filter(!is.na(specificEpithet)) |>
#   count(specificEpithet)
# 
# abundance_vector <- species_counts$n
# 
# ############################################################
# # 2. CHAO1 ESTIMATOR
# ############################################################
# 
# chao_result <- estimateR(abundance_vector)
# chao_result
# # S.obs   S.chao1  se.chao1     S.ACE    se.ACE 
# # 39.000000 42.750000  4.202839 44.253610  3.228119
# observed_richness <- chao_result["S.obs"]
# # S.obs 
# # 39 
# chao1_estimate    <- chao_result["S.chao1"]
# # S.chao1 
# # 42.75 
# se_chao1          <- chao_result["se.chao1"]
# # se.chao1 
# # 4.202839 
# 
# ############################################################
# # 3. SAMPLING COMPLETENESS
# ############################################################
# 
# sampling_completeness <- observed_richness / chao1_estimate * 100
# 
# ############################################################
# # 4. PRINT RESULTS
# ############################################################
# 
# cat("Observed richness:", observed_richness, "\n") #Observed richness: 39
# cat("Chao1 estimate:", round(chao1_estimate, 2), "\n") # Chao1 estimate: 42.75 
# cat("Standard error:", round(se_chao1, 2), "\n") # Standard error: 4.2
# cat("Sampling completeness (%):",
#     round(sampling_completeness, 1), "\n") # Sampling completeness (%): 91.2


#last df:
combined_df <- read.delim(
  "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/PhDThesis_Elif-2020-2024/BEE-DATABASES/BEEPR-combined-Geocoded.txt",
  header = TRUE,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  quote = ""
)
# doing a table to summarize the list of species in the database:

library(sf)
library(dplyr)
library(flextable)
library(officer)


# Create the summary table
species_table <- combined_df |>
  filter(
    !is.na(family),
    !is.na(scientificName),
    !is.na(year)
  ) |>
  group_by(family, scientificName) |>
  summarise(
    Records = n(),
    Years = if_else(
      min(year) == max(year),
      as.character(min(year)),
      paste0(min(year), "–", max(year))
    ),
    .groups = "drop"
  ) |>
  arrange(family, scientificName)

# Format the table
ft <- flextable(species_table) |>
  theme_booktabs() |>
  autofit() |>
  italic(j = "scientificName") |>
  set_header_labels(
    family = "Family",
    scientificName = "Scientific name",
    Records = "Records",
    Years = "Collection period"
  )

# Export to Word
save_as_docx(
  "Table 1. Inventory of bees collected in Puerto Rico between 1899 and 2023 listed from the different datasets (Bees_Of_SJ, GBIF, MEBT, MZUPRRP, and SaraPrado_PC)." = ft,
  path = "Table1_Taxonomic_coverage.docx"
)
