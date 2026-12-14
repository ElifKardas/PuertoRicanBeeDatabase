

# Replace YOUR_GOOGLE_API_KEY with your actual key
Sys.setenv(GOOGLEGEOCODE_API_KEY = "AIzaSyB53tfdURuzrzM3ymkO9OEtOKowiYZRxtE")

# Test that R sees it
Sys.getenv("GOOGLEGEOCODE_API_KEY")
# Should print your key

##############################################################################################################
#
#   BEEPR - Bees of Puerto Rico occurrence database
#   Script 04 - Georeferencing, spatial and temporal quality control (run after script 03)
#
#   Author : Elif Kardas (elif.kardas@umons.ac.be)
#   Version: 2026-11-16
#
#   PURPOSE
#   Completes and validates the location and date of every record of the taxonomically validated
#   dataset, and standardizes the record-level Darwin Core terms needed for publication.
#
#   STEPS
#     G0a Plazi extraction errors corrected from the material lists of Gibbs (2018)
#     G0b Repeated Bees_Of_SJ recordNumber made unique (suffix A = oldest date, B = next)
#     G1  occurrenceID created where missing (stable, derived from catalog / record numbers)
#     G2  Controlled vocabularies and administrative fields (basisOfRecord, type, continent,
#         country, islandGroup, island, stateProvince / county / municipality)
#     G3  Coordinates recovered from verbatim fields (verbatimCoordinateSystem, verbatimLatitude/
#         verbatimLongitude, verbatimCoordinates)
#     G4  Coordinate validation: (0,0), sign errors, swapped latitude/longitude, points outside
#         Puerto Rico (removed and flagged), record-level corrections, precision-based uncertainty,
#         geodetic datum, spurious decimals
#     G5  Geocoding of records without coordinates from their locality (Google Maps, restricted to
#         Puerto Rico), with point-radius uncertainty and full documentation; vague localities are
#         NOT geocoded
#     G6  Optional land check (points at sea beyond their uncertainty), flag only
#     G7  Event dates: dates parsed from verbatimEventDate for curated collections, year/month/day
#         corrected when they contradict the label, eventDate built and validated (ISO 8601)
#
#   RULES
#   - No record is removed in this script. Wrong coordinates are removed from the record (and the
#     record flagged), never replaced by a guess.
#   - Every value changed is written to a change log (report sheet "changes") with old/new values.
#   - Geocoding results are cached (output/geocoding_cache.rds): re-running gives identical results;
#     set REFRESH_GEOCODING <- TRUE to query Google again.
#   - Google API key: Sys.setenv(GOOGLEGEOCODE_API_KEY = "...") before running (tidygeocoder).
#
#   MANUAL DECISIONS: section 0.2 (Bees_Of_SJ survey sites) and section 0.3 (verbatim coordinates,
#   locality and record corrections)
#
#   OUTPUTS (output/)
#     BEEPR_04_georeferenced_<date>.txt   dataset -> input of the next step / publication
#     BEEPR_04_georef_report_<date>.xlsx  log, change log, geocoding table, records to check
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
library(tidygeocoder)
library(sf)

# 0.2 Paths and parameters ----
base_dir   <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
output_dir <- file.path(base_dir, "output")

# latest taxonomic QC output (BEEPR_03_taxonQC_<date>.txt)
input_file <- sort(list.files(output_dir, pattern = "^BEEPR_03_taxonQC_\\d{4}-\\d{2}-\\d{2}\\.txt$", full.names = TRUE),
                   decreasing = TRUE)[1]
geocoding_cache <- file.path(output_dir, "geocoding_cache.rds")

RUN_DATE          <- Sys.Date()
RUN_TIME          <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
REFRESH_GEOCODING <- FALSE
GEOREFERENCER     <- "Elif Kardas"

# Puerto Rico, including Mona, Monito, Desecheo, Vieques and Culebra, with a margin for coastal and
# obscured points (iNaturalist): anything outside cannot be Puerto Rico; points at sea are checked in G6
PR_BBOX <- list(lat_min = 17.6, lat_max = 18.75, lon_min = -68.1, lon_max = -65.0)
PR_CENTROIDS <- tribble(~lat, ~lon,               # country centroids returned by geocoders
                        18.220833, -66.590149,
                        18.2208,   -66.5901)

# Standard values
CONTINENT    <- "North America"
ISLAND_GROUP <- "Puerto Rico Archipelago"

# Sources whose geodetic datum is known (iNaturalist always stores WGS84)
DATUM_BY_SOURCE <- c(iNaturalist_fromGBIF = "WGS84")

# Bees_Of_SJ survey sites (San Juan bee checklist). One point per site; the coordinates of 19 sites
# were confirmed by the survey authors (E. Adams, pers. comm. 2026). The recording method and datum
# are not documented, and no coordinates are available for 6 sites (lat/lon NA below).
# uncertainty = radius of the site in metres: leave NA, or measure it on satellite imagery
# (Georeferencing Calculator, datum "not recorded") and fill it in.
SURVEY_SOURCE  <- "Bees_Of_SJ"
SURVEY_SOURCES <- "Site coordinates provided by the survey authors (E. Adams, pers. comm. 2026)"
SURVEY_PROTOCOL <- "One point per survey site provided by the survey authors; recording method and datum not documented"
survey_sites <- tribble(
  ~locationID, ~type,               ~lat,       ~lon,        ~uncertainty,
  "4RP",       "Residential",       18.394195,  -66.067529,  NA,
  "5R",        "Residential",       18.41112,   -66.063634,  NA,
  "ESC",       "Park",              18.463401,  -66.089558,  NA,
  "JB",        "Botanical Garden",  18.391164,  -66.053479,  NA,
  "OP",        "Park",              18.450374,  -66.049051,  NA,
  "PG",        "Park",              18.422362,  -66.059742,  NA,
  "UPR",       "Community Garden",  18.402721,  -66.04622,   NA,
  "VAL",       "Park",              18.411663,  -66.039162,  NA,
  "HEM",       "Peri-urban",        18.38198,   -66.2505,    NA,
  "KEN",       "Peri-urban",        18.37082,   -65.9798,    NA,
  "TBA",       "Peri-urban",        18.44511,   -66.2328,    NA,
  "GYB",       "Peri-urban",        18.33831,   -66.1337,    NA,
  "PSJ",       "Peri-urban",        18.34249,   -66.0572,    NA,
  "PMA",       "Peri-urban",        18.36333,   -66.0237,    NA,
  "CAN",       "Peri-urban",        18.36859,   -65.919,     NA,
  "CRF",       "Peri-urban",        18.39351,   -66.2002,    NA,
  "EDT",       "Peri-urban",        18.3613,    -66.199,     NA,
  "NEW",       "Peri-urban",        18.37213,   -65.9779,    NA,
  "TJA",       "Peri-urban",        18.34552,   -66.0384,    NA,
  # requested from the survey authors, not provided
  "PRB",       NA,                  NA,         NA,          NA,
  "STB",       NA,                  NA,         NA,          NA,
  "LP",        NA,                  NA,         NA,          NA,
  "CLL",       NA,                  NA,         NA,          NA,
  "LEV",       NA,                  NA,         NA,          NA,
  "4RPB",      NA,                  NA,         NA,          NA
)

# Sources whose verbatimEventDate is a label / field-book transcription, used to check year/month/day
DATE_FROM_VERBATIM_SOURCES <- c("MEBT", "MZUPRRP", "SaraPrado_PC", "Bees_Of_SJ")
DMY_SOURCES                <- c("SaraPrado_PC")   # numeric dates written day/month/year
# Datasets whose verbatimEventDate is written month/day/year (checked: second number > 12 in 66 of 123 dates,
# first number never > 12); used only to fill records that have no date at all
MDY_DATASETS <- c("AMNH Hymenoptera")
TWO_DIGIT_YEAR_PIVOT       <- 26                  # "23" -> 2023, "43" -> 1943

# 0.3 Manual decisions ----

# a) verbatimCoordinateSystem strings that cannot be parsed as degrees + decimal minutes.
#    Two of them are decimal degrees written with a degree mark (17"94.1302 = 17.941302).
vcs_manual <- tribble(
  ~verbatimCoordinateSystem,           ~lat,       ~lon,        ~uncertainty, ~remark,
  "N17\"94.1302; W066\"95.241'",       17.941302,  -66.952410,  NA,           "Verbatim value read as decimal degrees written with a degree-minute symbol (17\"94.1302 = 17.941302)",
  "N17\"97.0569, W 066\"87.4106'",     17.970569,  -66.874106,  NA,           "Verbatim value read as decimal degrees written with a degree-minute symbol (17\"97.0569 = 17.970569)",
  "N17\"54.496'; W066\"95.26.582'",    17.9916,    -66.443033,  100,          "Verbatim value invalid (17°54.496' / 066°95.26.582'); read as 17°59.496'N 66°26.582'W, the coordinates of the S.W. River site in the collector's other records"
)

# b) verbatimCoordinates strings that cannot be parsed automatically
vc_manual <- tribble(
  ~verbatimCoordinates,                 ~lat,       ~lon,        ~remark,
  "N: 18.46.186 W: 066.42380",          18.46186,   -66.42380,   "Misplaced decimal point corrected (18.46.186 -> 18.46186), consistent with the other coordinates of the same site"
)
# strings are matched ignoring quotation marks and extra spaces

# c) Localities georeferenced manually instead of by Google (pattern = regular expression matched
#    on the locality string sent to the geocoder). Coordinates/uncertainty must be checked.
locality_overrides <- tribble(
  ~pattern,                                ~lat,        ~lon,         ~uncertainty, ~remark,
  
  # ---- Mona Island: two places (smallest circle containing both; most specific patterns first) ----
  "Sardiner.*P[aá]jaros",                  18.0772,     -67.90375,    4600,
  "Playa Sardinera and Playa de Pájaros, Mona Island: midpoint of the two beaches; uncertainty = half the distance between them (3,840 m) + extent of a beach (710 m). Beach coordinates from NYBG Mona Island specimens (WGS84)",
  "Sardiner.*Mona Plateau",                18.0829054,  -67.8927472,  7000,
  "Playa Sardinera and the Mona plateau: point at the centre of Mona Island, uncertainty covering the island",
  
  # ---- Mona Island: single places ----
  "Cueva (del |de los |de )?Lirios?",      18.08511,    -67.84978,    1000,
  "Cueva del Lirio, Mona Island: position from the USGS Mineral Resources Data System (record 10057005; Briggs & Seiders 1972); uncertainty covers the coastal extent of the cave and the error of the source point",
  "Camp K?C?ofres[ií]",                    18.0892,     -67.9378,     1300,
  "'Camp Kofresi' = Camp Cofresí, the Civilian Conservation Corps camp at Sardinera, Mona Island (1937-1942; F. H. Wadsworth); coordinates of Playa Sardinera (NYBG specimens, WGS84); uncertainty = extent of the Sardinera area (710 m) + 'near' (about 500 m)",
  "Caigo o no Caigo",                      18.09081,    -67.84344,    800,
  "Punta Caigo o no Caigo, the eastern point of Mona Island (Barnés 1946); coordinates = easternmost point of Mona in the US Census 2020 boundaries; uncertainty covers the headland and its surroundings",
  "Sardiner",                              18.0892,     -67.9378,     750,
  "Playa Sardinera, Mona Island: coordinates from NYBG Mona Island specimens (WGS84); extent 0.71 km (MCZ georeference of the same beach)",
  "P[aá]jaros",                            18.0652,     -67.8697,     750,
  "Playa de Pájaros, Mona Island: coordinates from NYBG Mona Island specimens (WGS84); extent estimated as for Playa Sardinera",
  
  # ---- Experiment stations ----
  # Fortuna substation (Estación Experimental Agrícola de Juana Díaz)
  "(Agr\\.? )?(Expt\\.? Sta\\.?|Experiment(al)? (Sub)?[Ss]tation|Sub-?station|Estaci[oó]n Experimental).*(Fortuna|Juana D[ií]az)|Fortuna.*(Sub-?station|Juana D[ií]az|Expt)",
  18.0525,     -66.506667,   1000,
  "Juana Díaz (Fortuna) Agricultural Experiment Substation of the UPR (Estación Experimental Agrícola de Juana Díaz, 'La Fortuna'), founded 1959, 283 acres: GNIS coordinates; uncertainty covers the station grounds and the error of the gazetteer point",
  # Isabela substation
  "(E\\.\\s?E\\.\\s?A\\.?|Estaci[oó]n Experimental|Experiment(al)? (Sub)?[Ss]tation|Sub-?station).*Isabela|Isabela.*Sub-?station",
  18.46856,    -67.05629,    1000,
  "Agricultural Experiment Station (UPR Mayagüez), Isabela substation, barrio Guerrero, PR-2 km 114.7: coordinates from GNIS ('Estacion Experimental de Isabella'); uncertainty covers the station grounds and the error of the gazetteer point",
  # Río Piedras (all variants)
  "(E\\.\\s?E\\.\\s?A\\.?|Agr\\.? Expt\\.? Sta\\.?|Estaci[oó]n Experimental|^Experimental\\b).*R[ií]o ?Piedras|R[ií]o ?Piedras.*(Agr\\.? Expt\\.? Sta|Experiment(al)? Station)|Estaci[oó]n Experimental Agr.*San Juan",
  18.38884,    -66.05461,    1000,
  "Agricultural Experiment Station (E.E.A.) of the UPR, Río Piedras, San Juan: GNIS coordinates of the 'Estación Experimental Agrícola' locale; uncertainty covers the station grounds and the adjacent UPR Botanical Garden",
  
  # ---- Other named places ----
  "Stanwood Grove, Bayamón, Puerto Rico",  18.36223,    -66.16947,    12300,
  "Stanwood Grove, Bayamón (collecting site of H. Morrison, 1917) could not be located; georeferenced to the municipality of Bayamón as it was in 1917 (including Cataño), US Census 2020 boundaries; point-radius method (Chapman & Wieczorek 2020)",
  "Tort[ou]g?u?eros? (Lake|Lagoon)|Laguna Tortuguero", 18.46333, -66.44139, 3000,
  "'Tortogueros Lake' interpreted as Laguna Tortuguero (Manatí / Vega Baja): reference coordinates of the lagoon; uncertainty = half its length (2.3 km) + shores (0.7 km)",
  "R[ií]o Coamo|Creek next to the hot ?springs?", 18.036435, -66.373867, 500,
  "Riverbanks of the Río Coamo and the adjacent creek next to the Baños de Coamo hot springs ('Río Coamo' and 'Creek next to the hotspring(s)' on the labels); collecting site confirmed by E. Kardas, who took part in the fieldwork (2023); coordinates from her GPS records at the same site",
  "Bah[ií]a (Las|de) Cabezas",             18.3719,     -65.6414,     2000,
  "Bahía Las Cabezas, Fajardo: coordinates of a NYBG specimen P. Acevedo-Rodríguez 6972 (Bahia Las Cabezas, 1994; C. V. Starr Virtual Herbarium, irn 906911); uncertainty covers the shoreline of the bay to Las Croabas",
  "(Reserva Forestal|Bosque (Estatal|Seco)( de)?|Guánica State Forest|Guanica Forest).*Gu[aá]nica|Gu[aá]nica (Dry )?Forest",
  17.96556,    -66.87917,    9000,
  "Guánica State Forest (formerly Reserva Forestal de Guánica; Guánica, Guayanilla, Yauco): reference coordinates of the forest; uncertainty covers its main units (excluding the keys off Ponce and Peñuelas). 'Yauco' is not on the original label (county 'Not Stated')",
  "(B(o|arrio)\\.? )?Beatriz.*Cayey",         18.15006,    -66.10066,    2200,
  "Barrio Beatriz, Cayey: point-radius from the US Census 2020 barrio boundary",
  "Balne(ario|iro|rio)( de)? Luquillo|Balneario La Monserrate|Luquillo Beach", 18.3855917, -65.7294722, 500,
  "Balneario de Luquillo (Balneario La Monserrate, Luquillo; also written 'Balneiro' in the sources); coordinates of the DRNA beach monitoring station RW-1A; uncertainty covers the beach (about 400 m) and the balneario grounds",
  "Caimito( vicinity)?.*R[ií]o Piedras|Caimito.*San Juan", 18.33477, -66.07161, 5100,
  "'Caimito vicinity, Rio Piedras' (1971) = barrio Caimito, San Juan (formerly in the municipality of Río Piedras, merged into San Juan in 1951); point-radius from the US Census 2020 barrio boundary, + 1,000 m for 'vicinity'",
  "Fac(undo)?\\.? Bueso",                  18.401772,   -66.051410,   150,
  "Facundo Bueso building (Faculty of Natural Sciences), UPR Río Piedras campus, San Juan: coordinates from the UPR-RP emergency plan for the building; uncertainty covers the building and its immediate surroundings",
  "^(U\\.? ?P\\.? ?R\\.?( ?-? ?R\\.? ?P\\.?)?|UPRRP),",   18.40278,   -66.05,   800,
  "University of Puerto Rico, Río Piedras campus (labels 'U.P.R.', 'UPRRP', 'UPR-RP'): campus coordinates (18°24'10\"N 66°03'00\"W); uncertainty covers the campus (1.17 km²). Google had matched an office suite on Av. Universidad",
  "Inst(ituto)?\\.? (del )?Tab(aco)?\\.?", 18.3958,     -66.0523,     1800,
  "Instituto del Tabaco de Puerto Rico (1930s), Río Piedras: exact building unknown; the Institute worked with the Agricultural Experiment Station from its beginnings; circle covering the Experiment Station grounds (GNIS) and the UPR Río Piedras campus",
  "Combate R(oa)?d\\.? ?301|Carr(etera)?\\.? 301", 17.98368, -67.17592, 5600,
  "'Combate Rd 301' (1987) = highway PR-301, the road to El Combate, Cabo Rojo; point-radius on the PR-301 line (US Census 2020 roads), + 200 m for the roadsides",
  "Islote (de )?Juan P[eé]r[eé]z",            18.43606,    -65.93433,    200,
  "Islote de Juan Pérez, Loíza (off Piñones): GNIS coordinates (feature 1611198, NAD83); uncertainty covers the islet",
  "Ramey (Base|Air Force Base|AFB)",       18.49444,    -67.12944,    3000,
  "Ramey Base (former Ramey Air Force Base / Borinquen Field), Aguadilla: base coordinates; uncertainty covers the 1,536 ha of the base",
  "Coffee Plantation.*Ciales",             18.275,      -66.54167,    4500,
  "Coffee plantation, Ciales (R. R. Borkhataria, Nov. 1999): one of the three shaded coffee plantations studied by the Collazo/Groom research group in Ciales (Frontón: 18°18'N 66°32'W and 18°17'N 66°33'W; Cialitos: 18°15'N 66°33'W; Ornitología Neotropical 17, 2006); circle covering the three plantations, including the precision of their published coordinates (whole minutes)",
  "Road to Villalba,? (about )?km ?23",    18.29086,    -66.50868,    3000,
  "'Road to Villalba, about km 23', Ciales (F. Sein, 1921) = today's PR-149 (Manatí-Ciales-Villalba road, kilometres counted from Manatí); point 23 km along PR-149 from its northern end (US Census 2020 road lines); uncertainty covers 'about' and possible changes in the road's alignment and kilometre markers since 1921",
  "Laguna Cartagena",                      18.01389,    -67.10111,    2000,
  "Laguna Cartagena National Wildlife Refuge, Lajas: refuge coordinates; uncertainty covers the refuge (laguna and Tinaja tracts)",
  "Jard[ií]n Bot[aá]nico|Botanical Garden",  18.38884,  -66.05461,    1000,
  "UPR Botanical Garden, Río Piedras, San Juan, on the grounds of the Agricultural Experiment Station: GNIS coordinates of the station locale; uncertainty covers the garden and the station grounds",
  # ---- Barrio Juan Alonso, Mayagüez (R. Franqui / R. Inglés, 1984) ----
  "Juan Alon[sz]o,? (lim|km)\\.? ?4 hm\\.? ?4", 18.19523,  -67.11203,    1000,
  "Barrio Juan Alonso, Mayagüez, km 4.4 ('lim.' read as 'km'): PR-105, the main road through the barrio. On today's road (US Census 2020 lines) km 4.4 lies 790 m before PR-105 enters Juan Alonso (at 5.19 km from downtown), so the 1984 markers were offset; point where PR-105 enters Juan Alonso, uncertainty reaching the computed km 4.4 + 300 m",
  "Juan Alon[sz]o,? km\\.? ?4 (km|hm)\\.? ?9",  18.19523,  -67.11203,    600,
  "Barrio Juan Alonso, Mayagüez, km 4.9: PR-105, the main road through the barrio. On today's road (US Census 2020 lines) km 4.9 lies 290 m before PR-105 enters Juan Alonso (at 5.19 km from downtown), so the 1984 markers were offset; point where PR-105 enters Juan Alonso, uncertainty reaching the computed km 4.9 + 300 m",
  "Juan Alon[sz]o,? km\\.? ?115",               18.19395,  -67.09782,    2100,
  "Barrio Juan Alonso, Mayagüez: 'km 115 hm 2' cannot be on a road through Juan Alonso (PR-105 is 43 km long) and equals the address of the Isabela experiment substation (PR-2 km 115.2) written by the same collector in March 1984; georeferenced to the barrio given on the label (US Census 2020 boundary), point-radius method",
  "Juan Alon[sz]o,? carr\\.? ?105",             18.19688,  -67.09617,    2000,
  "Barrio Juan Alonso, Mayagüez, carretera 105: point-radius on the stretch of PR-105 inside barrio Juan Alonso (5.19-9.97 km from downtown; US Census 2020 road lines and barrio boundary), + 200 m for the roadsides",
  "Henry Barracks|Universidad de Puerto Rico en Cayey",   18.1179805,	-66.1617325,   1500,
  "Henry Barracks, Cayey: former US Army base (1898-1965, 178 ha) whose main post became the UPR Cayey campus in 1967; point at the campus, uncertainty covers the former reservation",
  # El Yunque National Forest as a whole
  "National Forest,? Luquillo|Luquillo National Forest|Luquillo Forest|^Yunque, R[ií]o Grande",   18.317,   -65.783,   12000,
  "El Yunque National Forest ('National Forest, Luquillo': named Luquillo National Forest from 1907 to 1935; 'Luquillo Forest', wrongly matched by Google to a street 'Ave Luquillo, Rio Mar'; 'Yunque, Río Grande', wrongly matched by Google to a street called Calle Yunque): gazetteer coordinates of the forest (18°19'N 65°47'W); uncertainty covers the forest (115 km², seven municipalities)",
  # UPR El Verde Field Station (all forms)
  "U\\.? ?P\\.? ?R\\.? Field (House|Station)|El Verde Field Station",   18.3212684,   -65.8199266,   1000,
  "El Verde Field Station of the University of Puerto Rico (PR-186, Río Grande), in El Yunque National Forest: point from the Google Maps Geocoding API for the station's address; uncertainty covers the station grounds and the surrounding collecting area",
  "Costa Sur.*Guayanilla",                 18.000946,   -66.754115,   1500,
  "Costa Sur, Guayanilla: Costa Sur power plant on Guayanilla Bay (state road 127, Cedros ward); coordinates from Global Energy Monitor (WGS84); uncertainty covers the plant grounds and surrounding coastal scrub. Google had matched a 'Costa Sur' in Guayama",
  "Humacao Beach",                         18.1584139,  -65.7551861,  3000,
  "'Humacao Beach' (1939) = the beach of Humacao at Punta Santiago: coordinates of the DRNA beach monitoring station RW-4 (Balneario Punta Santiago); uncertainty covers the Punta Santiago coast, since the label does not say which stretch",
  "Cerro de Punta",                        18.17250,    -66.59194,    1000,
  "Cerro de Punta (Jayuya / Ponce), highest peak of Puerto Rico, in Toro Negro State Forest: summit coordinates; uncertainty covers the summit area",
  "Toro Negro",                            18.17342,    -66.49231,    12000,
  "Toro Negro State Forest (Ciales, Jayuya, Juana Díaz, Orocovis, Ponce; 32.24 km²): reference coordinates of the forest; uncertainty covers its units, including Cerro de Punta about 10.5 km west",
  #point-radius of multiple towns:
  "^Cayey, Cidra",                         18.13033,    -66.15363,    11200,
  "'Cayey, Cidra' (G.C. Eickwort, 1985): the label names two adjacent municipalities; point-radius on Cayey + Cidra (US Census 2020 boundaries)",
  "^Cayey-Caguas",                         18.17025,    -66.10151,    17400,
  "'Cayey-Caguas' (N. Galariza, 1988), read as the road between Cayey and Caguas ('Aibonito' in the source contradicts it); point-radius on Cayey + Caguas (US Census 2020 boundaries)",
  "Real( and| y)? An[oó]n",                18.10934,    -66.57972,    7600,
  "'Real and Anon', Ponce = barrios Real and Anón of Ponce (J.A. Genaro); point-radius on the two barrios (US Census 2020 boundaries)",
  "Valley of Lajas|^El Valle, Lajas",      18.00124,    -67.04234,    9600,
  "Lajas Valley (O. Cotte, 1979): georeferenced to the municipality of Lajas, which holds most of the valley (US Census 2020 boundary), point-radius method",
  "^Isabela, Arecibo",                     18.45423,    -67.01188,    11700,
  "'Isabela, Arecibo' (L.F. Martorell, 1948): Isabela, then part of the Arecibo district; georeferenced to the municipality of Isabela (US Census 2020 boundary), point-radius method",
  "Finca McConnie",                        18.42053,    -66.39422,    8800,
  "'Finca McConnie', Vega Baja (A. Pantoja, 1980): private farm not located; georeferenced to the municipality of Vega Baja (US Census 2020 boundary), point-radius method",
  "Finca Pantoja",   18.42780, -66.37943,   2100,
  "'Finca Pantoja' (L.I. Centeno, 1987) interpreted as Finca (Hacienda) Pantoja, sector Río Abajo, Vega Baja, near the Vega Alta boundary; estate not located precisely, georeferenced to barrio Río Abajo (US Census 2020 boundary), point-radius method",
  "Finca (Alzamora|Rum)",                  18.2161113,  -67.1464238,  1000,
  "'Finca Rum' (A.M. Armstrong, 1979) = Finca Alzamora, the laboratory farm of the Recinto Universitario de Mayagüez (RUM), founded 1946; point from the Google Maps Geocoding API for Finca Alzamora; uncertainty covers the farm",
  "Puntas? (Las )?Tunas?,? Maunabo",       17.98836,    -65.88530,    1000,
  "'Puntas Las Tunas' interpreted as Punta Tuna, the southeasternmost point of Puerto Rico (Maunabo): coordinates of the Punta Tuna lighthouse; uncertainty covers the headland and the adjacent beach",
  "(Bosque|Parque)( del)? Cente?r?nario",  18.40316,    -66.04802,    150,
  "Parque del Centenario (also 'Bosque Centenario'), UPR Río Piedras campus, San Juan: coordinates of Google plus code CX32+7Q9 (San Juan, 00925); uncertainty covers the park"
  )

# Municipality-only localities ("Ciales, Puerto Rico"): point-radius on the municipality
# (main island part), instead of Google's town centre. Exact-match patterns (^...$), placed
# after the hand-written rows so specific decisions always win.
accent_class <- function(x) {
  x <- gsub("[aá]", "[aá]", x); x <- gsub("[eé]", "[eé]", x); x <- gsub("[ií]", "[ií]", x)
  x <- gsub("[oó]", "[oó]", x); x <- gsub("[uúü]", "[uúü]", x); gsub("[nñ]", "[nñ]", x)
}
muni_table <- read.csv(file.path(base_dir, "input", "pr_municipalities_point_radius.csv"), fileEncoding = "UTF-8")
locality_overrides <- bind_rows(
  locality_overrides,
  muni_table %>% transmute(
    pattern     = paste0("^", accent_class(municipality), ", Puerto Rico$"),
    lat, lon, uncertainty,
    remark      = paste0("Locality given only as the municipality of ", municipality,
                         ": point-radius on the municipality (main island part; US Census 2020 boundary)"))
)

# # COMPUTING A TABLE OF POINT RADIUS FOR TOWNS OF PUERTO RICO (INPUT FOR GEOCODING)
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# muni  <- st_transform(counties(state = "PR", year = 2020, cb = TRUE), 32161)
# ponce <- st_transform(county_subdivisions(state = "PR", county = "Ponce", year = 2020, cb = TRUE), 32161)
# print(sort(ponce$NAME))                                   # check the spelling of "Real" and "Anón"
# 
# # largest piece of an area (main island part: drops Mona, Caja de Muertos, cays)
# largest <- function(g) { p <- st_cast(st_sfc(g, crs = 32161), "POLYGON"); p[which.max(st_area(p))] }
# 
# # point-radius on the union of one or several areas
# pr_circle <- function(geoms) {
#   area <- st_union(do.call(c, lapply(geoms, largest)))
#   edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
#   set.seed(1)
#   cand <- st_sample(area, 2000, type = "regular")
#   far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
#   stopifnot(!anyNA(far))
#   best <- st_coordinates(st_transform(cand[which.min(far)], 4326))
#   c(lat = round(best[, "Y"], 6), lon = round(best[, "X"], 6), uncertainty = ceiling(min(far) / 100) * 100)
# }
# m <- function(...) { n <- c(...); stopifnot(all(n %in% muni$NAME));  st_geometry(muni)[muni$NAME %in% n] }
# b <- function(...) { n <- c(...); stopifnot(all(n %in% ponce$NAME)); st_geometry(ponce)[ponce$NAME %in% n] }
# 
# rbind(
#   cayey_cidra  = pr_circle(m("Cayey", "Cidra")),
#   cayey_caguas = pr_circle(m("Cayey", "Caguas")),
#   real_anon    = pr_circle(b("Real", "Anón")),
#   lajas        = pr_circle(m("Lajas")),
#   isabela      = pr_circle(m("Isabela")),
#   vega_baja    = pr_circle(m("Vega Baja")),
#   vegas        = pr_circle(m("Vega Baja", "Vega Alta")),
#   mayaguez     = pr_circle(m("Mayagüez"))
# )
# 
# # Method barrio Río Abajo from Vega Baja
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# sub <- county_subdivisions(state = "PR", county = "Vega Baja", year = 2020, cb = TRUE)
# print(sort(sub$NAME))                                     # vérifier l'orthographe : "Río Abajo"
# stopifnot(sum(sub$NAME == "Río Abajo") == 1)
# area <- st_transform(st_union(sub[sub$NAME == "Río Abajo", ]), 32161)
# 
# edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
# set.seed(1)
# cand <- st_sample(area, 2000, type = "regular")
# far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
# stopifnot(!anyNA(far))
# best <- st_transform(cand[which.min(far)], 4326)
# 
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100
# 
# # HELPER
# library(sf)
# library(tigris)
# library(dplyr)
# library(purrr)
# library(stringr)
# options(tigris_use_cache = TRUE)
# 
# base_dir <- "/Users/elifka/Library/CloudStorage/OneDrive-UMONS/DATABASE-BEEPR/DB-BEEPR/OCTOBER2027/Datasets"
# 
# # barrios (Census county subdivisions) with the name of their municipality
# muni    <- counties(state = "PR", year = 2020, cb = TRUE)
# barrios <- county_subdivisions(state = "PR", year = 2020, cb = TRUE) %>%
#   left_join(st_drop_geometry(muni) %>% select(COUNTYFP, municipality = NAME), by = "COUNTYFP") %>%
#   st_transform(32161)
# stopifnot(!anyNA(barrios$municipality))
# 
# # point-radius on the largest piece of each barrio (drops small cays)
# point_radius_largest <- function(geom) {
#   parts <- st_cast(st_sfc(geom, crs = 32161), "POLYGON")
#   area  <- parts[which.max(st_area(parts))]
#   edge  <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
#   set.seed(1)
#   cand  <- st_sample(area, 800, type = "regular")
#   far   <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
#   stopifnot(!anyNA(far))
#   best  <- st_coordinates(st_transform(cand[which.min(far)], 4326))
#   tibble(lat = round(best[, "Y"], 6), lon = round(best[, "X"], 6), uncertainty = ceiling(min(far) / 100) * 100)
# }
# 
# # names from NAMELSAD: "Lajas barrio" -> "Lajas", "Lajas barrio-pueblo" stays as is
# barrio_table <- bind_cols(
#   tibble(municipality = barrios$municipality,
#          barrio = str_remove(barrios$NAMELSAD, " barrio$")),
#   map_dfr(st_geometry(barrios), point_radius_largest, .progress = TRUE)
# )
# 
# stopifnot(!anyDuplicated(barrio_table[, c("municipality", "barrio")]))
# nrow(barrio_table)      # 901
# 
# write.csv(barrio_table, file.path(base_dir, "input", "pr_barrios_point_radius.csv"),
#           row.names = FALSE, fileEncoding = "UTF-8")


# Barrio-level localities ("Bo. Coto, Isabela, Puerto Rico"): point-radius on the barrio
# (US Census 2020) instead of Google's point. Exact-match patterns requiring barrio + municipality.
regex_escape <- function(x) str_replace_all(x, "([.()\\[\\]?*+^$|\\\\{}])", "\\\\\\1")

barrio_table <- read.csv(file.path(base_dir, "input", "pr_barrios_point_radius.csv"), fileEncoding = "UTF-8")
locality_overrides <- bind_rows(
  locality_overrides,
  barrio_table %>% transmute(
    pattern = paste0("^((B(o|a|arrio)|Sect(or)?)\\.? )?", accent_class(regex_escape(barrio)), ", ",
                     accent_class(regex_escape(municipality)), ", Puerto Rico$"),
    lat, lon, uncertainty,
    remark  = paste0("Barrio ", barrio, ", ", municipality,
                     ": point-radius on the barrio (main part; US Census 2020 boundary)"))
)


# Checks: plausible coordinates for Puerto Rico, no duplicated pattern
stopifnot(
  all(between(locality_overrides$lat, 17.6, 18.75)),
  all(between(locality_overrides$lon, -68.1, -65.0)),
  all(locality_overrides$uncertainty > 0),
  !anyDuplicated(locality_overrides$pattern)
)




# HELPER TO LOCATE BAYAMON AND CATANO:
# library(sf)
# library(tigris)   # US Census boundaries (Puerto Rico municipios = county-equivalents)
# 
# muni <- counties(state = "PR", year = 2020, cb = FALSE)
# area_1917 <- st_union(muni[muni$NAME %in% c("Bayamón", "Cataño"), ])   # Bayamón as it was in 1917
# 
# centre <- st_point_on_surface(area_1917)                                # point inside the area
# edge   <- st_cast(st_cast(st_boundary(area_1917), "MULTIPOINT"), "POINT")
# radius <- max(st_distance(st_transform(centre, 4326), st_transform(edge, 4326)))
# 
# st_coordinates(st_transform(centre, 4326))   # lat / lon to use
# ceiling(as.numeric(radius) / 100) * 100      # uncertainty in m, rounded up to 100 m

# TO LOCATE CAIGO O NO CAIGO (MONA):
# sub  <- county_subdivisions(state = "PR", county = "Mayaguez", year = 2020, cb = TRUE)
# mona <- sub[grepl("Mona", sub$NAME), ]
# print(mona$NAME)                                     # check the barrio name
# 
# pts  <- st_cast(st_cast(st_transform(st_union(mona), 4326), "MULTIPOINT"), "POINT")
# xy   <- st_coordinates(pts)
# east <- xy[which.max(xy[, "X"]), ]                   # easternmost vertex of the island
# 
# round(c(lat = east[["Y"]], lon = east[["X"]]), 6)

# TO LOCATE AGUADILLA:
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# muni <- counties(state = "PR", year = 2020, cb = TRUE)    # cartographic boundaries, clipped to the coastline
# stopifnot(sum(muni$NAME == "Aguadilla") == 1)
# 
# area <- st_transform(st_union(muni[muni$NAME == "Aguadilla", ]), 32161)   # select the row, then union
# 
# edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
# cand <- st_sample(area, 2000, type = "regular")
# far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
# best <- st_transform(cand[which.min(far)], 4326)
# 
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100

# TO LOCATE BO. BEATRIZ IN CAYEY
# sub  <- county_subdivisions(state = "PR", county = "Cayey", year = 2020, cb = TRUE)
# stopifnot(sum(sub$NAME == "Beatriz") == 1)
# area <- st_transform(st_union(sub[sub$NAME == "Beatriz", ]), 32161)
# edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
# cand <- st_sample(area, 2000, type = "regular")
# far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
# best <- st_transform(cand[which.min(far)], 4326)
# 
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100

# TO GET CAIMITO FROM RIO PIEDRAS:
# sub  <- county_subdivisions(state = "PR", county = "San Juan", year = 2020, cb = TRUE)
# stopifnot(sum(sub$NAME == "Caimito") == 1)
# area <- st_transform(st_union(sub[sub$NAME == "Caimito", ]), 32161)
# edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
# cand <- st_sample(area, 2000, type = "regular")
# far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
# best <- st_transform(cand[which.min(far)], 4326)
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100


# TO GET CABO ROJO:
# roads_cr <- roads(state = "PR", county = "Cabo Rojo", year = 2020)
# unique(grep("301", roads_cr$FULLNAME, value = TRUE))      # check how PR-301 is named in the Census data
# 
# road <- st_transform(st_union(roads_cr[roads_cr$FULLNAME %in% c("Carr 301", "Pr-301", "Pr- 301"), ]), 32161)
# road <- st_segmentize(road, dfMaxLength = 100)                 # a vertex at least every 100 m along the road
# 
# pts  <- st_cast(st_cast(road, "MULTIPOINT"), "POINT")          # all vertices of the road
# far  <- apply(matrix(as.numeric(st_distance(pts, pts)), nrow = length(pts)), 1, max)
# stopifnot(!anyNA(far))
# best <- st_transform(pts[which.min(far)], 4326)
# 
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100 + 200                            # + 200 m for the roadsides



# TO GET MANATI
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# # Municipality boundaries (cartographic, clipped to the coastline)
# muni <- counties(state = "PR", year = 2020, cb = TRUE)
# 
# # Point-radius for one or several municipalities:
# # point inside the area whose farthest boundary point is closest; radius = that distance
# point_radius_municipality <- function(names) {
#   stopifnot(all(names %in% muni$NAME))
#   area <- st_transform(st_union(muni[muni$NAME %in% names, ]), 32161)   # metres (NAD83 / Puerto Rico)
#   edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
#   cand <- st_sample(area, 2000, type = "regular")
#   far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
#   stopifnot(!anyNA(far))
#   best <- st_transform(cand[which.min(far)], 4326)
#   c(lat = round(st_coordinates(best)[, "Y"], 6),
#     lon = round(st_coordinates(best)[, "X"], 6),
#     uncertainty = ceiling(min(far) / 100) * 100)
# }
# 
# point_radius_municipality("Manatí")

# # TO GET MAYAGUEZ
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# muni <- counties(state = "PR", year = 2020, cb = TRUE)
# stopifnot(sum(muni$NAME == "Mayagüez") == 1)

# Mayagüez on the main island only (excludes Mona, Monito and Desecheo)
# parts <- st_cast(st_transform(muni[muni$NAME == "Mayagüez", ], 32161), "POLYGON")
# area  <- st_union(parts[which.max(st_area(parts)), ])
# 
# edge <- st_cast(st_cast(st_boundary(area), "MULTIPOINT"), "POINT")
# cand <- st_sample(area, 2000, type = "regular")
# far  <- apply(matrix(as.numeric(st_distance(cand, edge)), nrow = length(cand)), 1, max)
# stopifnot(!anyNA(far))
# best <- st_transform(cand[which.min(far)], 4326)
# 
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100

# TO GET CIALES:
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# # PR-149 in Manatí and Ciales (county names WITHOUT accents in roads())
# rr <- rbind(roads(state = "PR", county = "Manati", year = 2020),
#             roads(state = "PR", county = "Ciales", year = 2020))
# unique(grep("149", rr$FULLNAME, value = TRUE))      # check how PR-149 is named
# 
# road <- st_line_merge(st_union(st_transform(rr[rr$FULLNAME %in% c("Pr- 149"), ], 32161)))
# lines <- st_cast(road, "LINESTRING")
# length(lines)                                        # should be 1: one continuous road
# 
# xy <- st_coordinates(lines[1])[, c("X", "Y")]
# if (xy[1, "Y"] < xy[nrow(xy), "Y"]) xy <- xy[nrow(xy):1, ]    # start at the northern end (Manatí)
# cum <- c(0, cumsum(sqrt(rowSums(diff(xy)^2))))                # distance along the road, in m
# i   <- which.min(abs(cum - 23000))
# pt  <- st_transform(st_sfc(st_point(xy[i, ]), crs = 32161), 4326)
# 
# round(c(lat = st_coordinates(pt)[, "Y"], lon = st_coordinates(pt)[, "X"]), 6)
# round(max(cum) / 1000, 1)                            # total length measured, in km (for the check below)
# 
# # check: the point must fall in Ciales
# muni <- counties(state = "PR", year = 2020, cb = TRUE)
# st_join(st_sf(geometry = pt), st_transform(muni["NAME"], 4326))$NAME


# # TO GET STREET in MAYAGUEZ:
# library(sf)
# library(tigris)
# options(tigris_use_cache = TRUE)
# 
# rr    <- roads(state = "PR", county = "Mayaguez", year = 2020)
# road  <- st_line_merge(st_union(st_transform(rr[rr$FULLNAME == "P R - 105", ], 32161)))
# lines <- st_cast(road, "LINESTRING")
# 
# # one row per piece: length and westernmost longitude (the piece starting downtown is the westernmost)
# data.frame(piece = seq_along(lines),
#            length_m = round(as.numeric(st_length(lines))),
#            west_x = sapply(lines, function(l) min(st_coordinates(l)[, "X"])))
# 
# # use the piece that starts downtown (westernmost)
# w  <- which.min(sapply(lines, function(l) min(st_coordinates(l)[, "X"])))
# xy <- st_coordinates(lines[w])[, c("X", "Y")]
# if (xy[1, "X"] > xy[nrow(xy), "X"]) xy <- xy[nrow(xy):1, ]
# cum <- c(0, cumsum(sqrt(rowSums(diff(xy)^2))))
# round(max(cum))                                         # must be well over 5,000 m
# 
# # where does PR-105 enter barrio Juan Alonso?
# barrios <- county_subdivisions(state = "PR", county = "Mayaguez", year = 2020, cb = TRUE)
# ja      <- st_transform(st_union(barrios[barrios$NAME == "Juan Alonso", ]), 32161)
# inside  <- st_intersects(st_sfc(lapply(seq_len(nrow(xy)), function(i) st_point(xy[i, ])), crs = 32161), ja, sparse = FALSE)[, 1]
# range(cum[inside])                                      # stretch of PR-105 inside Juan Alonso (m from downtown)
# 
# km_point <- function(m) { i <- which.min(abs(cum - m)); st_transform(st_sfc(st_point(xy[i, ]), crs = 32161), 4326) }
# rbind(km4.4 = st_coordinates(km_point(4400)), km4.9 = st_coordinates(km_point(4900)))
# entry_m  <- min(cum[inside])                             # 5,190 m: where PR-105 enters Juan Alonso
# entry_pt <- km_point(entry_m)
# 
# values_for <- function(m) {
#   d <- as.numeric(st_distance(st_transform(km_point(m), 32161), st_transform(entry_pt, 32161)))
#   c(lat = round(st_coordinates(entry_pt)[, "Y"], 6),
#     lon = round(st_coordinates(entry_pt)[, "X"], 6),
#     uncertainty = ceiling((d + 300) / 100) * 100)
# }
# rbind(km4.4 = values_for(4400), km4.9 = values_for(4900))
# Bo. Juan Alonso carr. 105:
# seg <- xy[cum >= 5190 & cum <= 9966, ]                 # PR-105 inside Juan Alonso
# pts <- st_sfc(lapply(seq_len(nrow(seg)), function(i) st_point(seg[i, ])), crs = 32161)
# far <- apply(matrix(as.numeric(st_distance(pts, pts)), nrow = length(pts)), 1, max)
# best <- st_transform(pts[which.min(far)], 4326)
# round(c(lat = st_coordinates(best)[, "Y"], lon = st_coordinates(best)[, "X"]), 6)
# ceiling(min(far) / 100) * 100 + 200                    # + 200 m for the roadsides

record_overrides <- tribble(
  ~occurrenceID,                                                          ~lat,        ~lon,         ~uncertainty, ~remark,
  # L. enatum holotype: longitude error in Plazi/GBIF
  "03F00D28AB1DFF908175FE99FB70FBE7.mc.3B31B663AB1DFF9683BFFB90FD24FB2D", 17.983233,   -67.140917,   30,
  "Holotype of Lasioglossum (Dialictus) enatum: coordinates from the original label (N 17°58.994' W 67°08.455'); the longitude published by Plazi/GBIF (-17.983232) was a copy of the latitude. Same coordinates as the paratype collected in the same event",
  "MG895404", 17.995083, -66.41772,  100, "Santa Isabel, Gomez (S. Prado): site coordinates from the specimen labels (17°59.705'N 66°25.063'W, Gibbs 2018); GenBank coordinates rounded to whole degrees",
  "MG895406", 18.000284, -66.43525,  100, "Santa Isabel, N.W. River (S. Prado): site coordinates from her other records of this site (Plazi); GenBank coordinates rounded to whole degrees",
  "MG895402", 18.000284, -66.43525,  100, "Santa Isabel, N.W. River (S. Prado): site coordinates from her other records of this site (Plazi); GenBank coordinates rounded to whole degrees",
  "MG895412", 18.000284, -66.43525,  100, "Santa Isabel, N.W. River (S. Prado): site coordinates from her other records of this site (Plazi); GenBank coordinates rounded to whole degrees",
  "MG895405", 18.000284, -66.447716, 100, "Santa Isabel, Rodríguez (S. Prado): site coordinates from her other records of this site (Plazi); GenBank coordinates rounded to whole degrees",
  "MG895399", 17.992,    -66.443,    300, "Santa Isabel, 'S. Prado' site: coordinates of the same specimen's BOLD record (BOWGF3194-14); GenBank coordinates rounded and longitude inconsistent (-66.08)",
  "MCZ:Ent:792581", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:798771", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:794178", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:794179", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:794180", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:794181", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "MCZ:Ent:794182", 18.43198, -65.88074, 2000,
  "'Loiza Aldea' (H.E. Evans, 8 Feb. 1967) = the town (pueblo) of Loíza; MCZ georeference (San Juan, 41 km) replaced by the point-radius of Loíza barrio-pueblo (US Census 2020 boundary) + 1,000 m for the surroundings of the town",
  "http://www.inaturalist.org/observations/1058559", NA, NA, NA,
  "Coordinates of the observation removed (point at sea, uncertainty 1,068 km); record georeferenced from its locality instead",
  "MZUPRRP-In-0017235", 18.3212684, -65.8199266, 1000,
  "'El Yunque Verde' (E. Kardas, 2019) = El Verde Field Station of the University of Puerto Rico (PR-186, Río Grande), in El Yunque National Forest, as confirmed by the collector; point from the Google Maps Geocoding API for the station's address; uncertainty covers the station grounds and the surrounding collecting area. The source coordinates (18.1931, -65.50224) were at sea",
  "http://www.inaturalist.org/observations/1054405", 18.34177, -66.05363, 5000,
  "'Cupey, Puerto Rico' = barrio Cupey, San Juan: point-radius on the barrio (US Census 2020 boundary), as for the other Cupey records; the observation's own uncertainty (882 km) was implausible"
)

# each record may appear only once
stopifnot(!anyDuplicated(record_overrides$occurrenceID))


# Localities that must never be geocoded (too vague)
VAGUE_LOCALITY <- regex("^(unknown|unspecified|not stated|\\[not stated\\]|sin datos?|n/?a|none|\\.|-|\\?|puerto rico|porto rico|pr|p\\.r\\.|west indies|w\\.i\\.)$",
                        ignore_case = TRUE)
# Addresses that match several different places and cannot be resolved from the label
AMBIGUOUS_ADDRESSES <- c(
  "Cerro Gordo, Puerto Rico"     # barrios, summits and places of this name in many municipalities; no municipality on the label
)

# Address strings rewritten before geocoding: duplicated parts, abbreviations to interpret.
# The remark (if any) is added to georeferenceRemarks of the records concerned.
address_fixes <- tribble(
  ~from,                                                                              ~to,                                                                 ~remark,
  "Salinas, PR, Salinas, Puerto Rico, Salinas, Puerto Rico", "Salinas, Puerto Rico", NA,
  "Pinones, Playa Linda,Pinones, Loiza, Playa Linda,Pinones, Loiza, Puerto Rico", "Playa Linda, Pinones, Loiza, Puerto Rico", NA,
  "Parque del Centenario, UPRRP, Rio Piedras, Rio Piedras, San Juan, Puerto Rico", "Parque del Centenario, UPRRP, Rio Piedras, San Juan, Puerto Rico", NA,
  "Coamo, PR, Banos de Coamo, Coamo, Puerto Rico", "Banos de Coamo, Coamo, Puerto Rico", NA,
  "Puerto Rico, Loiza, Pinones, Pinones, PR, Loiza, Puerto Rico", "Pinones, Loiza, Puerto Rico", NA,
  "S.W.River, Santa Isabel, Puerto Rico", "Santa Isabel, Puerto Rico", NA,
  "Guanica, Guanica Dry Forest, Guanica Dry Forest, Guanica, Puerto Rico", "Guanica Dry Forest, Guanica, Puerto Rico", NA,
  # copy "from" exactly from the column full_address of the report sheet geocoding_table (to tackle high uncertainty)
  "Sant., Puerto Rico", "Santurce, San Juan, Puerto Rico", "'Sant.' interpreted as Santurce, based on another collection locality of the same collector (G. Rey)",
  "Ba. Tocones, Isabela, Puerto Rico", "Sect Tocones, Isabela, Puerto Rico", NA,
  "Guanajivo, Mayagüez, Puerto Rico", "Guanajibo, Mayagüez, Puerto Rico", NA,
  "Playa del Maní, Mayagüez, Puerto Rico", "Playa Del Mar", "Playa Del Mar is the beach from the sector El Mani in Mayagüez, Puerto Rico",
  "La Puntila vicinity, Adjuntas, Puerto Rico", "Sector La Puntilla, Adjuntas, Puerto Rico", "'La Puntila' interpreted as Sector La Puntilla (Adjuntas); label says 'vicinity'",
  "Henry Barracks, Cayey, Puerto Rico", "Universidad de Puerto Rico en Cayey, Cayey, Puerto Rico", "Henry Barracks: former US Army base (1898-1965) east of the town of Cayey, whose main post is now the UPR Cayey campus (opened 1967)",
  "Bosque Buenos Aires, Trujillo Alto, Puerto Rico", "Sector Buenos Aires, Trujillo Alto, Puerto Rico", "'Bosque Buenos Aires' interpreted as woodland at Sector Buenos Aires, Trujillo Alto (sector listed by the Comisión Estatal de Elecciones, precinct 109)",
  "UPR rio piedras, Facultad de Naturales, Puerto Rico", "College of Natural Sciences, University of Puerto Rico, Río Piedras, San Juan, Puerto Rico",
  "'UPR rio piedras, Facultad de Naturales' = College of Natural Sciences (Facultad de Ciencias Naturales), UPR Río Piedras campus; the observation's own coordinates were at sea with an uncertainty of 1,068 km",
  "Guajataca Reservoir, Isabela, Puerto Rico",    "Guajataca Lake, Isabela, Puerto Rico", "'Guajataca Reservoir' = Lago Guajataca",
  "Guajataca Reservoir, Guajataca, Puerto Rico",  "Guajataca Lake, Isabela, Puerto Rico", "'Guajataca Reservoir' = Lago Guajataca",
  "Monasillo, San Juan, Puerto Rico", "Monacillo, San Juan, Puerto Rico", NA,
  "Botijas 2, Orocovis, Puerto Rico", "Botijas, Orocovis, Puerto Rico", "'Botijas 2' read as barrio Botijas (the number 2 dropped)",
  "Saturce, Santurce, San Juan, Puerto Rico",          "Santurce, San Juan, Puerto Rico",       "'Saturce' read as Santurce",
  "Humacao, Punta Santiago, Puerto Rico",              "Punta Santiago, Humacao, Puerto Rico",  NA,
  "PR Canovanas Cubuy, Canóvanas, Puerto Rico",        "Cubuy, Canóvanas, Puerto Rico",         NA,
  "PR. Canovanas Cubuy, Canóvanas, Puerto Rico",       "Cubuy, Canóvanas, Puerto Rico",         NA,
  "Cupey, Puerto Rico",                                "Cupey, San Juan, Puerto Rico",          NA,
  "Barros (now Orocovis), Puerto Rico",          "Barros, Orocovis, Puerto Rico",   "'Barros' = barrio Barros, Orocovis (formerly the municipality of Barros, renamed Orocovis in 1928)",
  "San Tucci (Santurce), San Juan, Puerto Rico", "Santurce, San Juan, Puerto Rico", "'San Tucci' read as Santurce, as written on the AMNH record",
  "Barros, Puerto Rico", "Barros, Orocovis, Puerto Rico", "'Barros' = barrio Barros, Orocovis (formerly the municipality of Barros, renamed Orocovis in 1928)"
  )

# The 78 municipalities of Puerto Rico (official spelling)
PR_MUNICIPALITIES <- c(
  "Adjuntas", "Aguada", "Aguadilla", "Aguas Buenas", "Aibonito", "Añasco", "Arecibo", "Arroyo", "Barceloneta",
  "Barranquitas", "Bayamón", "Cabo Rojo", "Caguas", "Camuy", "Canóvanas", "Carolina", "Cataño", "Cayey", "Ceiba",
  "Ciales", "Cidra", "Coamo", "Comerío", "Corozal", "Culebra", "Dorado", "Fajardo", "Florida", "Guánica", "Guayama",
  "Guayanilla", "Guaynabo", "Gurabo", "Hatillo", "Hormigueros", "Humacao", "Isabela", "Jayuya", "Juana Díaz", "Juncos",
  "Lajas", "Lares", "Las Marías", "Las Piedras", "Loíza", "Luquillo", "Manatí", "Maricao", "Maunabo", "Mayagüez",
  "Moca", "Morovis", "Naguabo", "Naranjito", "Orocovis", "Patillas", "Peñuelas", "Ponce", "Quebradillas", "Rincón",
  "Río Grande", "Sabana Grande", "Salinas", "San Germán", "San Juan", "San Lorenzo", "San Sebastián", "Santa Isabel",
  "Toa Alta", "Toa Baja", "Trujillo Alto", "Utuado", "Vega Alta", "Vega Baja", "Vieques", "Villalba", "Yabucoa", "Yauco"
)
MUNICIPALITY_ALIASES <- c("mayagez" = "Mayagüez")   # spellings that lost a letter in a source


# ============================================================================================================
# 1. FUNCTIONS
# ============================================================================================================

# 1.1 Helpers ----
is_blank    <- function(x) is.na(x) | str_squish(as.character(x)) == ""
empty_to_na <- function(x) { x <- str_squish(as.character(x)); x[x %in% ""] <- NA_character_; x }
append_pipe <- function(existing, new) {
  existing <- empty_to_na(existing); new <- empty_to_na(new)
  case_when(is.na(new) ~ existing, is.na(existing) ~ new, TRUE ~ paste(existing, new, sep = " | "))
}
coord_key <- function(x) str_squish(str_remove_all(x, "[\"'’]"))
fold <- function(x) str_to_lower(stringi::stri_trans_general(str_squish(x), "Latin-ASCII"))
as_num <- function(x) suppressWarnings(as.numeric(str_remove(str_replace_all(str_squish(x), c("−" = "-", "," = ".")), "\\.$")))
n_decimals <- function(x) { d <- str_match(str_squish(x), "\\.(\\d+)")[, 2]; if_else(is.na(d), 0L, nchar(d)) }
in_pr <- function(lat, lon) !is.na(lat) & !is.na(lon) &
  lat >= PR_BBOX$lat_min & lat <= PR_BBOX$lat_max & lon >= PR_BBOX$lon_min & lon <= PR_BBOX$lon_max

haversine <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 6371008.8 * asin(pmin(1, sqrt(a)))
}

# Uncertainty due to coordinate precision: half-diagonal of a cell of 10^-d degrees
precision_uncertainty <- function(lat, d) {
  cell <- 10^(-d)
  ceiling(haversine(lat - cell / 2, -66 - cell / 2, lat + cell / 2, -66 + cell / 2) / 2)
}

write_tab <- function(data, path) {
  data <- mutate(data, across(everything(), as.character),
                 across(everything(), ~ str_squish(str_replace_all(.x, "[\r\n\t]+", " "))))
  write.table(data, path, sep = "\t", quote = FALSE, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  back <- read.delim(path, quote = "", na.strings = "", colClasses = "character", check.names = FALSE)
  stopifnot(nrow(back) == nrow(data), ncol(back) == ncol(data))
}

# 1.2 Logs ----
qc_log  <- tibble(step = character(), description = character(), n_records = integer())
changes <- tibble(occurrenceID = character(), databaseSource = character(), step = character(),
                  field = character(), old = character(), new = character(), note = character())

log_step <- function(step, description, n) {
  qc_log <<- add_row(qc_log, step = step, description = description, n_records = as.integer(n))
  message(sprintf("[%s] %s: %d records", step, description, n))
}

# Assign new values to df[[field]] where idx is TRUE, logging every real change
set_field <- function(df, idx, field, new, step, note = NA_character_) {
  idx <- idx %in% TRUE
  if (!field %in% names(df)) df[[field]] <- NA_character_
  new <- rep_len(as.character(new), nrow(df))
  note <- rep_len(as.character(note), nrow(df))
  old <- as.character(df[[field]])
  changed <- idx & !(is.na(old) & is.na(new[seq_along(old)])) &
    (is.na(old) != is.na(new) | coalesce(old != new, FALSE))
  if (any(changed)) {
    changes <<- bind_rows(changes, tibble(
      occurrenceID = df$occurrenceID[changed], databaseSource = df$databaseSource[changed], step = step,
      field = field, old = old[changed], new = new[changed], note = note[changed]))
  }
  df[[field]][idx] <- new[idx]
  df
}

# Set the georeference fields of a group of records in one call
set_georef <- function(df, idx, lat, lon, step, uncertainty = NA, datum = "WGS84", by = GEOREFERENCER,
                       date = as.character(RUN_DATE), protocol = NA, sources = NA, remarks = NA, note = NA) {
  df <- set_field(df, idx, "decimalLatitude", lat, step, note)
  df <- set_field(df, idx, "decimalLongitude", lon, step, note)
  df <- set_field(df, idx, "coordinateUncertaintyInMeters", uncertainty, step, note)
  df <- set_field(df, idx, "geodeticDatum", datum, step, note)
  df <- set_field(df, idx, "georeferencedBy", by, step, note)
  df <- set_field(df, idx, "georeferencedDate", date, step, note)
  df <- set_field(df, idx, "georeferenceProtocol", protocol, step, note)
  df <- set_field(df, idx, "georeferenceSources", sources, step, note)
  set_field(df, idx, "georeferenceRemarks", remarks, step, note)
}


# 1.3 Coordinate parsers ----
# Degrees + decimal minutes, whatever the symbol (" * ' ° or none) and separator
parse_ddm <- function(x) {
  m <- str_match(x, "N\\s*(\\d+)[^\\d]+(\\d+\\.\\d+).*?W\\s*(\\d+)[^\\d]+(\\d+\\.\\d+)")
  lat_min <- as.numeric(m[, 3]); lon_min <- as.numeric(m[, 5])
  tibble(lat = as.numeric(m[, 2]) + lat_min / 60, lon = -(as.numeric(m[, 4]) + lon_min / 60),
         valid = lat_min < 60 & lon_min < 60)
}

parse_verbatim_coordinates <- function(x) {
  xs <- str_squish(x)
  m1 <- str_match(xs, "(\\d+)[°˚\\s]+(\\d+)['’]\\s*([\\d.]+)[\"'’]*\\s*N.*?(\\d+)[°˚\\s]+(\\d+)['’]\\s*([\\d.]+)[\"'’]*\\s*W")
  if (any(is.na(m1[1, 2:7])))   # hemisphere letters before the numbers, or none: "N 18˚16' 48.96 W 65˚52' 00.85"
    m1 <- str_match(xs, "(\\d+)[°˚\\s]+(\\d+)['’]\\s*([\\d.]+)\\D+?(\\d+)[°˚\\s]+(\\d+)['’]\\s*([\\d.]+)")
  if (!any(is.na(m1[1, 2:7]))) {
    v <- as.numeric(m1[1, 2:7])
    return(tibble(lat = v[1] + v[2] / 60 + v[3] / 3600, lon = -(v[4] + v[5] / 60 + v[6] / 3600), method = "DMS"))
  }
  m2 <- str_match(xs, "N:?\\s*(-?\\d+\\.\\d+)[,\\s]*W:?\\s*(-?\\d+\\.\\d+)")
  if (!any(is.na(m2[1, 2:3]))) return(tibble(lat = as.numeric(m2[1, 2]), lon = -abs(as.numeric(m2[1, 3])), method = "labelled decimal"))
  xs <- str_replace(xs, "-0\\.(\\d)", "-\\1")           # "-0.66.1077" -> "-66.1077"
  m4 <- str_match(xs, "(-?\\d+\\.\\d+)\\s*N?[,\\s]+(-?\\d+\\.\\d+)\\s*W?")
  if (!any(is.na(m4[1, 2:3]))) return(tibble(lat = as.numeric(m4[1, 2]), lon = -abs(as.numeric(m4[1, 3])), method = "decimal"))
  tibble(lat = NA_real_, lon = NA_real_, method = "unparsed")
}

# 1.4 Date parser ----
ROMAN  <- c(i = 1, ii = 2, iii = 3, iv = 4, v = 5, vi = 6, vii = 7, viii = 8, ix = 9, x = 10, xi = 11, xii = 12)
MONTHS <- c(jan = 1, ene = 1, feb = 2, mar = 3, apr = 4, abr = 4, may = 5, jun = 6, jul = 7, aug = 8, ago = 8,
            sep = 9, set = 9, oct = 10, nov = 11, dec = 12, dic = 12)
month_value <- function(x) {
  x <- str_to_lower(str_remove(x, "\\.$"))
  if (str_detect(x, "^[ivx]+$")) return(unname(ROMAN[x]))
  if (x == "ag") return(8)
  unname(MONTHS[substr(x, 1, 3)])
}
full_year <- function(y) { y <- as.integer(y); if_else(y < 100, if_else(y <= TWO_DIGIT_YEAR_PIVOT, 2000L + y, 1900L + y), y) }

# Returns start/end year-month-day of an unambiguous date written in verbatimEventDate, or NA
parse_verbatim_date <- function(v, dmy = FALSE) {
  out <- function(y1, m1 = NA, d1 = NA, y2 = y1, m2 = m1, d2 = d1, pattern = NA, amb = c(NA, NA, NA))
    tibble(y1 = as.integer(y1), m1 = as.integer(m1), d1 = as.integer(d1),
           y2 = as.integer(y2), m2 = as.integer(m2), d2 = as.integer(d2), pattern = pattern,
           amb_y = as.integer(amb[1]), amb_a = as.integer(amb[2]), amb_b = as.integer(amb[3]))
  none <- out(NA, pattern = "unparsed")
  x <- str_squish(str_remove(v, "[.,]$"))
  if (is.na(x) || x == "") return(none)
  M <- "([A-Za-z]+\\.?)"; S <- "[\\s./-]+"
  # ISO
  if (!is.na(m <- str_match(x, "^(\\d{4})-(\\d{1,2})-(\\d{1,2})([ T].*)?$"))[1, 1]) return(out(m[2], m[3], m[4], pattern = "ISO"))
  if (!is.na(m <- str_match(x, "^(\\d{4})-(\\d{1,2})$"))[1, 1]) return(out(m[2], m[3], pattern = "ISO year-month"))
  if (!is.na(m <- str_match(x, "^(\\d{4})$"))[1, 1]) return(out(m[2], pattern = "year"))
  # day range + month (roman or name) + year: "18-19-II-96"
  if (!is.na(m <- str_match(x, paste0("^(\\d{1,2})\\s*-\\s*(\\d{1,2})", S, M, S, "(\\d{4}|\\d{2})$")))[1, 1]) {
    mo <- month_value(m[4]); return(out(full_year(m[5]), mo, m[2], full_year(m[5]), mo, m[3], pattern = "day range"))
  }
  # day + month (roman or name) + year: "21.XII.1979", "15-IX-43", "1 Feb 1992", "5-Feb-2020"
  if (!is.na(m <- str_match(x, paste0("^(\\d{1,2})", S, M, S, "(\\d{4}|\\d{2})$")))[1, 1]) {
    mo <- month_value(m[3]); if (is.na(mo)) return(out(NA, pattern = "invalid month"))
    return(out(full_year(m[4]), mo, m[2], pattern = "day month year"))
  }
  # month name + day + year: "Nov-13-2013", "Oct. 28 1993"
  if (!is.na(m <- str_match(x, paste0("^", M, S, "(\\d{1,2})[\\s,./-]+(\\d{4}|\\d{2})$")))[1, 1] && !str_detect(m[2], "^[IVXivx]+$")) {
    mo <- month_value(m[2]); if (is.na(mo)) return(none)
    return(out(full_year(m[4]), mo, m[3], pattern = "month day year"))
  }
  # month (roman or name) + year: "VIII.1940", "July 2014"
  if (!is.na(m <- str_match(x, paste0("^", M, S, "(\\d{4})$")))[1, 1]) {
    mo <- month_value(m[2]); if (is.na(mo)) return(out(NA, pattern = "invalid month"))
    return(out(m[3], mo, pattern = "month year"))
  }
  # day/month range (day-first sources): "15/08-12/09/2014", "5/12-15/01/2015"
  if (dmy && !is.na(m <- str_match(x, "^(\\d{1,2})/(\\d{1,2})-(\\d{1,2})/(\\d{1,2})/(\\d{4})$"))[1, 1]) {
    y2 <- as.integer(m[6]); m1 <- as.integer(m[3]); m2 <- as.integer(m[5])
    return(out(if_else(m1 > m2, y2 - 1L, y2), m1, m[2], y2, m2, m[4], pattern = "day-first range"))
  }
  # numeric day/month/year: day-first sources, or unambiguous (one part > 12)
  if (!is.na(m <- str_match(x, "^(\\d{1,2})[/-](\\d{1,2})[/-](\\d{4}|\\d{2})$"))[1, 1]) {
    a <- as.integer(m[2]); b <- as.integer(m[3]); y <- full_year(m[4])
    if (dmy || a > 12) return(out(y, b, a, pattern = "day-first numeric"))
    if (b > 12)        return(out(y, a, b, pattern = "month-first numeric"))
    return(out(NA, pattern = "ambiguous numeric", amb = c(y, a, b)))
  }
  none
}

date_ok <- function(y, m, d) {
  !is.na(y) & (is.na(m) | (m >= 1 & m <= 12)) &
    (is.na(d) | !is.na(as.Date(sprintf("%04d-%02d-%02d", y, coalesce(m, 1L), coalesce(d, 1L)), format = "%Y-%m-%d")))
}
fmt_date <- function(y, m, d) case_when(is.na(y) ~ NA_character_,
                                        is.na(m) ~ sprintf("%04d", y),
                                        is.na(d) ~ sprintf("%04d-%02d", y, m),
                                        TRUE     ~ sprintf("%04d-%02d-%02d", y, m, d))
ISO_EVENT_DATE <- "^\\d{4}(-\\d{2}(-\\d{2}(T\\d{2}:\\d{2}(:\\d{2}(\\.\\d+)?)?(Z|[+-]\\d{2}(:?\\d{2})?)?)?)?)?(/\\d{4}(-\\d{2}(-\\d{2}(T\\d{2}:\\d{2}(:\\d{2}(\\.\\d+)?)?(Z|[+-]\\d{2}(:?\\d{2})?)?)?)?)?)?$"
iso_valid <- function(x) {
  ok <- !is.na(x) & str_detect(x, ISO_EVENT_DATE)
  parts <- str_extract_all(coalesce(x, ""), "\\d{4}(-\\d{2})?(-\\d{2})?")
  ok & map_lgl(parts, ~ length(.x) > 0 && all(!is.na(as.Date(case_when(
    nchar(.x) == 4 ~ paste0(.x, "-01-01"), nchar(.x) == 7 ~ paste0(.x, "-01"), TRUE ~ .x), format = "%Y-%m-%d"))))
}


# ============================================================================================================
# 2. IMPORT
# ============================================================================================================

message("Input: ", input_file)
df <- read.delim(input_file, sep = "\t", quote = "", na.strings = "", colClasses = "character",
                 fileEncoding = "UTF-8", check.names = FALSE)
N_START <- nrow(df)
log_step("0", "Taxonomically validated dataset imported", N_START)
# [0] Taxonomically validated dataset imported: 5431 records

for (v in c("occurrenceID", "basisOfRecord", "type", "continent", "country", "countryCode", "islandGroup", "island",
            "stateProvince", "county", "municipality", "locality", "verbatimLocality",
            "decimalLatitude", "decimalLongitude", "geodeticDatum", "coordinateUncertaintyInMeters",
            "coordinatePrecision", "verbatimCoordinates", "verbatimCoordinateSystem", "verbatimLatitude",
            "verbatimLongitude", "verbatimSRS", "georeferencedBy", "georeferencedDate", "georeferenceProtocol",
            "georeferenceSources", "georeferenceRemarks", "eventDate", "year", "month", "day",
            "verbatimEventDate", "eventRemarks", "locationRemarks")) {
  if (!v %in% names(df)) df[[v]] <- NA_character_
}

# ============================================================================================================
# 2a. G0a: PLAZI EXTRACTION ERRORS (Gibbs 2018, EJT 400) - corrected after checking the material lists
# ============================================================================================================
# In a cell: NA = leave the field as it is; "" = empty the field; text = new value.

plazi_fix <- tibble::tribble(
  ~occurrenceID,                                                          ~locality,              ~county,         ~municipality, ~recordedBy, ~typeStatus, ~note,
  # L. ferrerii treatment
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B8096FEBDFD99FEE8", "",                     "Mayagüez",      "",            NA,          "",          "Mayagüez, [no locality], Jan. 1899, A. Busck",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B863DFE9EFC3EFECD", "",                     "Manatí",        "",            NA,          "",          "Manatí, [no locality], 27-29 Jun. 1915",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B87B3FEC0FB2CFE0B", NA,                     "San Juan",      NA,            "",          "",          "Rio Piedras, 24 Apr. 1926; G.C. Eickwort designated it homotype of Halictus proangularis, he is not the collector",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B87FAFEE7FDA7FE36", NA,                     "San Juan",      NA,            NA,          NA,          "Rio Piedras, 23 May 1926",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B8176FEC0FB65FEE8", "",                     "Mayagüez",      "",            NA,          "",          "Mayagüez, [no locality], 15 Nov. 1981, R.A. Olivieri",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9A8656FDD1FBAAFD04", NA,                     "Luquillo",      "",            NA,          "",          "Luquillo: Balneiro de Luquillo, 9 May 1985",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9B8763FDF4FDE8FEA1", "Balneiro de Luquillo", "Luquillo",      "",            NA,          "",          "same collection data as preceding = Balneiro de Luquillo, 10 May 1985",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B8123FE99FADAFEA1", "Balneiro de Luquillo", "Luquillo",      "",            NA,          "",          "same collection data as preceding = Balneiro de Luquillo, 14 May 1985",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9A82A0FDD1FB7DFDDA", NA,                     "Loíza",         "",            NA,          "",          "Loíza: Islote de Juan Pérez, 28 Jun. 1986",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB10FF9B817DFE0BFE3AFE51", NA,                     "Santa Isabel",  "",            NA,          "",          "Santa Isabel: Gomez, 13 Mar. 2013",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9A81ECFDB2FEA7FDD9", "Laguna Cartagena",     "Lajas",         "",            NA,          "",          "same locality as preceding = Laguna Cartagena, Lajas, Mar. 2008",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9A87DAFEE2FD07FE2A", "",                     "Aguadilla",     "",            NA,          "",          "Aguadilla, [no locality], Jan. 1899, A. Busck",
  "03F00D28AB17FF9B82AAFC8FFE65FAF8.mc.3B31B663AB11FF9A83E8FEE2FB0DFE0E", NA,                     "Aguadilla",     "",            NA,          "",          "Aguadilla: Ramey Base, 4 Jan. 1948"
)

stopifnot(all(plazi_fix$occurrenceID %in% df$occurrenceID))
for (f in c("locality", "county", "municipality", "recordedBy", "typeStatus")) {
  if (!f %in% names(df)) df[[f]] <- NA_character_
  k   <- match(df$occurrenceID, plazi_fix$occurrenceID)
  new <- plazi_fix[[f]][k]
  idx <- !is.na(k) & !is.na(new)
  df  <- set_field(df, idx, f, if_else(new == "", NA_character_, new), "G0a",
                   paste0("Plazi extraction error corrected from Gibbs (2018): ", plazi_fix$note[k]))
}
k <- match(df$occurrenceID, plazi_fix$occurrenceID)
df <- set_field(df, !is.na(k), "stateProvince", NA, "G0a", "Plazi extraction error corrected from Gibbs (2018)")
df <- set_field(df, !is.na(k), "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks,
                            paste0("Locality fields corrected from Gibbs (2018, EJT 400: 27-30): ", plazi_fix$note[k])), "G0a")
log_step("G0a", "Plazi records corrected from Gibbs (2018)", sum(!is.na(k)))
# [G0a] Plazi records corrected from Gibbs (2018): 13 records

# ============================================================================================================
# 2b. G0b: DUPLICATED recordNumber IN BEES_OF_SJ
# ============================================================================================================
# The same recordNumber was given to two different specimens (different date, species or sex).
# Each repeated number gets a letter in chronological order: A = oldest collection date,
# B = next one, etc. The original number is kept in occurrenceRemarks.

if (!"occurrenceRemarks" %in% names(df)) df$occurrenceRemarks <- NA_character_
rn_rows <- which(df$databaseSource == "Bees_Of_SJ" & !is_blank(df$recordNumber) &
                   !str_detect(df$recordNumber, "\\s"))      # free-text notes are not record numbers
rn_tab <- tibble(row = rn_rows, recordNumber = str_squish(df$recordNumber[rn_rows]),
                 date = as.Date(substr(coalesce(df$eventDate[rn_rows],
                                                paste(df$year[rn_rows], df$month[rn_rows], df$day[rn_rows], sep = "-")), 1, 10),
                                format = "%Y-%m-%d")) %>%
  group_by(recordNumber) %>%
  filter(n() > 1) %>%
  arrange(date, row, .by_group = TRUE) %>%
  mutate(new_recordNumber = paste0(recordNumber, LETTERS[row_number()]),
         same_date = n_distinct(date) < n()) %>%
  ungroup()

if (any(rn_tab$same_date)) warning("Repeated recordNumber with identical dates (order of the rows used): ",
                                   paste(unique(rn_tab$recordNumber[rn_tab$same_date]), collapse = "; "))
if (any(is.na(rn_tab$date))) warning("Repeated recordNumber without a date (order of the rows used): ",
                                     paste(unique(rn_tab$recordNumber[is.na(rn_tab$date)]), collapse = "; "))

idx <- seq_len(nrow(df)) %in% rn_tab$row
new_rn <- rep(NA_character_, nrow(df)); new_rn[rn_tab$row] <- rn_tab$new_recordNumber
old_rn <- df$recordNumber
df <- set_field(df, idx, "recordNumber", new_rn, "G0b",
                "Repeated recordNumber: letter added in chronological order (A = oldest)")
df <- set_field(df, idx, "occurrenceRemarks",
                append_pipe(df$occurrenceRemarks,
                            paste0("recordNumber changed from ", old_rn, " to ", new_rn,
                                   ": the same number had been given to two specimens (A = earlier collection date, B = later)")),
                "G0b")
recordNumber_changes <- rn_tab %>% transmute(old_recordNumber = recordNumber, new_recordNumber,
                                             eventDate = as.character(date),
                                             scientificName = df$scientificName[row], locationID = df$locationID[row])
print(recordNumber_changes, n = Inf)
log_step("G0b", "Repeated Bees_Of_SJ recordNumber made unique (A/B)", nrow(rn_tab))
# [G0b] Repeated Bees_Of_SJ recordNumber made unique (A/B): 0 records

# ============================================================================================================
# 3. G1: occurrenceID
# ============================================================================================================
# Derived from stable fields so that the same record always gets the same identifier:
#   catalogued specimens   -> urn:catalog:<institutionCode>:<collectionCode>:<catalogNumber>
#   Bees_Of_SJ             -> urn:catalog:MZUPRRP:In:BeesOfSJ:<recordNumber>
#   other records          -> BEEPR:<databaseSource>:<4-digit row number in the source> (to be
#                             replaced by permanent identifiers stored in the source file)
# Write the created identifiers back into the source files so they stay permanent.

no_id <- is_blank(df$occurrenceID)
id_new <- case_when(
  !is_blank(df$catalogNumber) & !is_blank(df$institutionCode) ~
    paste("urn:catalog", df$institutionCode, coalesce(df$collectionCode, ""), df$catalogNumber, sep = ":"),
  df$databaseSource == "Bees_Of_SJ" & !is_blank(df$recordNumber) &
    !str_detect(df$recordNumber, "\\s") ~ paste0("urn:catalog:MZUPRRP:In:BeesOfSJ:", df$recordNumber),
  TRUE ~ NA_character_
)
row_in_source <- ave(seq_len(nrow(df)), df$databaseSource, FUN = seq_along)
id_new <- coalesce(id_new, sprintf("BEEPR:%s:%04d", df$databaseSource, row_in_source))

# identifiers must be unique: duplicates get a suffix and are reported
all_ids <- if_else(no_id, id_new, df$occurrenceID)
dup <- no_id & all_ids %in% all_ids[duplicated(all_ids)]
id_new[dup] <- paste0(id_new[dup], "-", ave(seq_len(nrow(df)), all_ids, FUN = seq_along)[dup])
df <- set_field(df, no_id, "occurrenceID", id_new, "G1", "occurrenceID created")
occurrenceID_check <- df %>% filter(no_id) %>%
  transmute(occurrenceID, databaseSource, catalogNumber, recordNumber, duplicated_key = dup[no_id])

dup_final <- df$occurrenceID[duplicated(df$occurrenceID)]
if (length(dup_final)) stop("Duplicated occurrenceIDs: ", paste(unique(dup_final), collapse = "; "))
log_step("G1", "occurrenceID created", sum(no_id))
# [G1] occurrenceID created: 392 records

# ============================================================================================================
# 4. G2: CONTROLLED VOCABULARIES AND ADMINISTRATIVE FIELDS
# ============================================================================================================

# basisOfRecord / type (Darwin Core and DCMI vocabularies)
bor_key <- str_remove_all(fold(df$basisOfRecord), "[^a-z]")
bor_new <- case_when(bor_key %in% c("preservedspecimen", "preserverspecimen") ~ "PreservedSpecimen",
                     bor_key == "humanobservation" ~ "HumanObservation",
                     bor_key == "materialcitation" ~ "MaterialCitation",
                     bor_key == "materialsample"   ~ "MaterialSample",
                     bor_key == "machineobservation" ~ "MachineObservation",
                     bor_key == "livingspecimen"   ~ "LivingSpecimen",
                     bor_key == "occurrence"       ~ "Occurrence")
if (any(is.na(bor_new))) stop("Unknown basisOfRecord: ", paste(unique(df$basisOfRecord[is.na(bor_new)]), collapse = "; "))
df <- set_field(df, TRUE, "basisOfRecord", bor_new, "G2", "Darwin Core basisOfRecord vocabulary")
df <- set_field(df, str_remove_all(fold(df$type), "[^a-z]") == "physicalobject", "type", "PhysicalObject", "G2",
                "DCMI type vocabulary")

# Geography: every record is from Puerto Rico
df <- set_field(df, TRUE, "country", "Puerto Rico", "G2", "Standardized")
df <- set_field(df, TRUE, "countryCode", "PR", "G2", "ISO 3166-1 code of Puerto Rico")
df <- set_field(df, TRUE, "continent", CONTINENT, "G2", "Standardized")
df <- set_field(df, TRUE, "islandGroup", ISLAND_GROUP, "G2", "Standardized")
island_key <- fold(df$island)
df <- set_field(df, TRUE, "island", case_when(
  island_key %in% c("mona", "mona island", "isla de mona", "mona isl")          ~ "Mona Island",
  str_detect(island_key, "muertos")                                             ~ "Caja de Muertos",
  island_key %in% c("puerto rico", "pr")                                        ~ "Puerto Rico",
  TRUE                                                                          ~ empty_to_na(df$island)), "G2", "Standardized")

# Municipalities (municipios, county-equivalents) belong in county, not in stateProvince
std_municipality <- function(x) {
  k <- str_remove(fold(x), "\\s+municipality$")
  out <- PR_MUNICIPALITIES[match(k, fold(PR_MUNICIPALITIES))]
  coalesce(out, unname(MUNICIPALITY_ALIASES[k]))
}
for (f in c("stateProvince", "county", "municipality")) {
  v <- df[[f]]
  vague <- !is.na(v) & str_detect(v, VAGUE_LOCALITY)
  df <- set_field(df, vague & fold(v) != "puerto rico", f, NA, "G2", "Empty value placeholder removed")
  m <- std_municipality(df[[f]])
  df <- set_field(df, !is.na(m), f, m, "G2", "Official municipality spelling")
}
sp_muni <- !is.na(std_municipality(df$stateProvince))
df <- set_field(df, sp_muni & is_blank(df$county), "county", df$stateProvince, "G2", "Municipality moved from stateProvince")
df <- set_field(df, !is_blank(df$stateProvince), "stateProvince", NA, "G2",
                "stateProvince left empty (Puerto Rico has no state-level division below the country code)")
df <- set_field(df, df$island %in% "Mona Island" & is_blank(df$county), "county", "Mayagüez", "G2",
                "Mona Island belongs to the municipality of Mayagüez")
log_step("G2", "Vocabularies and administrative fields: values changed", sum(changes$step == "G2"))
# [G2] Vocabularies and administrative fields: values changed: 16416 records

# ============================================================================================================
# 5. G3: COORDINATES FROM VERBATIM FIELDS
# ============================================================================================================
# Used only when decimalLatitude/decimalLongitude are missing or outside Puerto Rico.

lat0 <- as_num(df$decimalLatitude); lon0 <- as_num(df$decimalLongitude)
need <- function() !in_pr(as_num(df$decimalLatitude), as_num(df$decimalLongitude))

# 5.1 verbatimCoordinateSystem holding coordinates (degrees + decimal minutes) ----
vcs <- df$verbatimCoordinateSystem
has_vcs <- !is_blank(vcs) & str_detect(vcs, "\\d")
vcs_tab <- bind_cols(tibble(verbatimCoordinateSystem = unique(vcs[has_vcs])),
                     parse_ddm(unique(vcs[has_vcs]))) %>%
  mutate(valid = valid & in_pr(lat, lon)) %>%
  mutate(key = coord_key(verbatimCoordinateSystem)) %>%
  left_join(vcs_manual %>% transmute(key = coord_key(verbatimCoordinateSystem), m_lat = lat, m_lon = lon, uncertainty, remark), by = "key") %>%
  mutate(lat = if_else(valid, lat, m_lat), lon = if_else(valid, lon, m_lon),
         remark = if_else(valid, "Converted from degrees and decimal minutes", remark))
unresolved <- vcs_tab %>% filter(is.na(lat))
if (nrow(unresolved)) stop("verbatimCoordinateSystem values to add to vcs_manual: ",
                           paste(unresolved$verbatimCoordinateSystem, collapse = " || "))
k <- match(vcs, vcs_tab$verbatimCoordinateSystem)
idx <- has_vcs & need()
df <- set_georef(df, idx, vcs_tab$lat[k], vcs_tab$lon[k], "G3", uncertainty = vcs_tab$uncertainty[k],
                 datum = coalesce(df$verbatimSRS, "WGS84"),
                 protocol = "Coordinates converted from the verbatim coordinates recorded with the specimen",
                 sources = "Specimen label / collector notes", remarks = vcs_tab$remark[k],
                 note = "From verbatimCoordinateSystem")
# The coordinate string belongs in verbatimCoordinates; verbatimCoordinateSystem names the system
df <- set_field(df, has_vcs & is_blank(df$verbatimCoordinates), "verbatimCoordinates", vcs, "G3",
                "Coordinate string moved from verbatimCoordinateSystem")
df <- set_field(df, has_vcs, "verbatimCoordinateSystem", "degrees decimal minutes", "G3", "Darwin Core vocabulary")

# 5.2 verbatimLatitude / verbatimLongitude ----
vlat <- as_num(df$verbatimLatitude); vlon <- as_num(df$verbatimLongitude)
idx <- in_pr(vlat, vlon) & need()
df <- set_georef(df, idx, vlat, vlon, "G3", uncertainty = NA, datum = coalesce(df$verbatimSRS, df$geodeticDatum),
                 by = df$georeferencedBy, date = df$georeferencedDate,
                 protocol = coalesce(df$georeferenceProtocol, "Coordinates transcribed from verbatimLatitude/verbatimLongitude"),
                 sources = df$georeferenceSources, remarks = df$georeferenceRemarks, note = "From verbatimLatitude/Longitude")

# 5.3 verbatimCoordinates ----
vc <- df$verbatimCoordinates
has_vc <- !is_blank(vc) & !has_vcs
vc_tab <- tibble(verbatimCoordinates = unique(vc[has_vc]))
vc_tab <- bind_cols(vc_tab, map_dfr(vc_tab$verbatimCoordinates, parse_verbatim_coordinates)) %>%
  mutate(key = coord_key(verbatimCoordinates)) %>%
  left_join(vc_manual %>% transmute(key = coord_key(verbatimCoordinates), m_lat = lat, m_lon = lon, remark), by = "key") %>%
  mutate(auto = in_pr(lat, lon) & is.na(m_lat),
         lat = if_else(auto, lat, m_lat), lon = if_else(auto, lon, m_lon),
         remark = if_else(auto, paste0("Converted from verbatimCoordinates (", method, ")"), remark))
unresolved <- vc_tab %>% filter(is.na(lat))
if (nrow(unresolved)) stop("verbatimCoordinates values to add to vc_manual: ",
                           paste(unresolved$verbatimCoordinates, collapse = " || "))
k <- match(vc, vc_tab$verbatimCoordinates)
idx <- has_vc & need()
df <- set_georef(df, idx, vc_tab$lat[k], vc_tab$lon[k], "G3", uncertainty = NA, datum = coalesce(df$verbatimSRS, "WGS84"),
                 protocol = "Coordinates converted from the verbatim coordinates recorded with the specimen",
                 sources = "Specimen label / collector notes", remarks = vc_tab$remark[k], note = "From verbatimCoordinates")
log_step("G3", "Coordinates recovered from verbatim fields", n_distinct(changes$occurrenceID[changes$step == "G3" & changes$field == "decimalLatitude"]))
# [G3] Coordinates recovered from verbatim fields: 31 records

# ============================================================================================================
# 6. G4: COORDINATE VALIDATION
# ============================================================================================================

lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
coord_flag <- rep(NA_character_, nrow(df))

# 6.1 Sign errors and swapped coordinates (only when the corrected point falls in Puerto Rico) ----
fix_sign <- !in_pr(lat, lon) & in_pr(lat, -abs(lon))
fix_swap <- !in_pr(lat, lon) & !fix_sign & in_pr(abs(lon), -abs(lat))
df <- set_field(df, fix_sign, "decimalLongitude", -abs(lon), "G4", "Missing minus sign of the western longitude added")
df <- set_field(df, fix_swap, "decimalLatitude", abs(lon), "G4", "Latitude and longitude were swapped")
df <- set_field(df, fix_swap, "decimalLongitude", -abs(lat), "G4", "Latitude and longitude were swapped")
df <- set_field(df, fix_sign | fix_swap, "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks, if_else(fix_sign, "Sign of the longitude corrected", "Swapped latitude/longitude corrected")),
                "G4")

# 6.2 Coordinates that are impossible for Puerto Rico are removed, never guessed ----
lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
null_island <- !is.na(lat) & !is.na(lon) & lat == 0 & lon == 0
outside <- !is.na(lat) & !is.na(lon) & !in_pr(lat, lon)
# country centroid without uncertainty: the record is only known to be from Puerto Rico
centroid <- !is.na(lat) & map2_lgl(lat, lon, ~ any(abs(.x - PR_CENTROIDS$lat) < 1e-4 & abs(.y - PR_CENTROIDS$lon) < 1e-4)) &
  is_blank(df$coordinateUncertaintyInMeters)
coord_flag[null_island] <- "coordinates (0, 0) removed"
coord_flag[outside & !null_island] <- "coordinates outside Puerto Rico removed"
coord_flag[centroid] <- "country centroid without uncertainty removed"
removed <- null_island | outside | centroid

removed_coords <- df[removed, c("occurrenceID", "databaseSource", "decimalLatitude", "decimalLongitude",
                                "locality", "verbatimLocality")] %>% mutate(reason = coord_flag[removed])
df <- set_georef(df, removed, NA, NA, "G4", uncertainty = NA, datum = NA, by = NA, date = NA, protocol = NA,
                 sources = NA, remarks = paste0("Source coordinates (", df$decimalLatitude, ", ", df$decimalLongitude,
                                                ") removed: ", coord_flag), note = coord_flag)

# AMNH Hymenoptera: town-level gazetteer points, several in the wrong municipality, uncertainty 0;
# removed and the records georeferenced from their locality instead (only when a locality is given)
amnh <- df$datasetName %in% "AMNH Hymenoptera" & !is.na(as_num(df$decimalLatitude)) &
  !is_blank(coalesce(df$locality, df$verbatimLocality))
removed_coords <- bind_rows(
  removed_coords,
  df[amnh, c("occurrenceID", "databaseSource", "decimalLatitude", "decimalLongitude", "locality", "verbatimLocality")] %>%
    mutate(reason = "AMNH town-level coordinates removed; georeferenced from the locality")
)
df <- set_georef(df, amnh, NA, NA, "G4", uncertainty = NA, datum = NA, by = NA, date = NA, protocol = NA,
                 sources = NA,
                 remarks = paste0("AMNH coordinates (", df$decimalLatitude, ", ", df$decimalLongitude,
                                  ") removed: town-level gazetteer points, several in the wrong municipality, uncertainty 0; georeferenced from the locality"),
                 note = "AMNH coordinates removed")
log_step("G4", "AMNH town-level coordinates removed (georeferenced from the locality)", sum(amnh))
# [G4] AMNH town-level coordinates removed (georeferenced from the locality): 114 records

# 6.3 Record-level corrections decided after checking the source ----
k <- match(df$occurrenceID, record_overrides$occurrenceID)
idx <- !is.na(k)
df <- set_georef(df, idx, record_overrides$lat[k], record_overrides$lon[k], "G4",
                 uncertainty = record_overrides$uncertainty[k], protocol = "Manual correction after checking the source record",
                 remarks = record_overrides$remark[k], note = "Record override")
coord_flag[idx] <- NA     # records corrected by record_overrides are no longer flagged
removed_coords <- removed_coords %>%
  mutate(reason = if_else(occurrenceID %in% record_overrides$occurrenceID,
                          paste0(reason, "; corrected coordinates restored from the source (record_overrides)"),
                          reason))

# 6.4 Precision, uncertainty, datum ----
lat <- as_num(df$decimalLatitude)
nd  <- n_decimals(df$decimalLatitude)
low_prec <- !is.na(lat) & nd <= 2 & is_blank(df$coordinateUncertaintyInMeters)
df <- set_field(df, low_prec, "coordinatePrecision", as.character(10^(-nd)), "G4", "Precision of the source coordinates")
df <- set_field(df, low_prec, "coordinateUncertaintyInMeters", precision_uncertainty(lat, nd), "G4",
                "Uncertainty due to coordinate precision (half-diagonal of the precision cell)")
df <- set_field(df, low_prec, "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks, "Uncertainty derived from the precision of the source coordinates"), "G4")

# spurious decimals (spreadsheet artefacts): rounded to 6 decimals (0.1 m)
for (f in c("decimalLatitude", "decimalLongitude")) {
  long_dec <- n_decimals(df[[f]]) > 7
  df <- set_field(df, long_dec, f, as.character(round(as_num(df[[f]]), 6)), "G4", "Rounded to 6 decimals")
}

has_coords <- !is.na(as_num(df$decimalLatitude))
for (s in names(DATUM_BY_SOURCE)) {
  df <- set_field(df, has_coords & df$databaseSource == s & is_blank(df$geodeticDatum), "geodeticDatum",
                  DATUM_BY_SOURCE[[s]], "G4", "Datum used by the source")
}
# Bees_Of_SJ survey sites
in_survey <- df$databaseSource == SURVEY_SOURCE
k <- match(df$locationID, survey_sites$locationID)
if (any(in_survey & is.na(k))) stop("Bees_Of_SJ locationID missing from survey_sites: ",
                                    paste(unique(df$locationID[in_survey & is.na(k)]), collapse = "; "))
site_known   <- in_survey & !is.na(survey_sites$lat[k])
site_unknown <- in_survey & is.na(survey_sites$lat[k])

# the data must agree with the coordinates confirmed by the authors (tolerance 1 m)
lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
site_mismatch <- site_known & !is.na(lat) &
  haversine(lat, lon, survey_sites$lat[k], survey_sites$lon[k]) > 1
if (any(site_mismatch)) warning(sum(site_mismatch), " Bees_Of_SJ records differ from the site coordinates confirmed by the authors; they are replaced.")
df <- set_georef(df, site_known & (is.na(lat) | site_mismatch), survey_sites$lat[k], survey_sites$lon[k], "G4",
                 uncertainty = survey_sites$uncertainty[k], datum = "not recorded", by = NA, date = NA,
                 protocol = SURVEY_PROTOCOL, sources = SURVEY_SOURCES,
                 remarks = paste0("Survey site ", df$locationID), note = "Survey site coordinates")
df <- set_field(df, site_known & is_blank(df$geodeticDatum), "geodeticDatum", "not recorded", "G4",
                "Datum not documented by the survey authors")
df <- set_field(df, site_known & is_blank(df$coordinateUncertaintyInMeters) & !is.na(survey_sites$uncertainty[k]),
                "coordinateUncertaintyInMeters", survey_sites$uncertainty[k], "G4", "Radius of the survey site")
df <- set_field(df, site_known & is_blank(df$georeferenceProtocol), "georeferenceProtocol", SURVEY_PROTOCOL, "G4",
                "Survey site georeference")
df <- set_field(df, site_known & is_blank(df$georeferenceSources), "georeferenceSources", SURVEY_SOURCES, "G4",
                "Survey site georeference")
df <- set_field(df, site_known & is_blank(df$georeferenceRemarks), "georeferenceRemarks",
                paste0("Survey site ", df$locationID), "G4", "Survey site georeference")

# sites without coordinates: left without coordinates (not geocoded), and documented
df <- set_field(df, site_unknown, "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks, paste0("Coordinates of survey site ", df$locationID,
                                                           " not available from the survey authors; record not georeferenced")),
                "G4", "Survey site without coordinates")

# 944 records with coordinates have no geodeticDatum (GBIF and MZUPRRP source coordinates). Darwin Core recommends writing "not recorded" rather than leaving it empty.
has_coords <- !is.na(as_num(df$decimalLatitude))
df <- set_field(df, has_coords & is_blank(df$geodeticDatum), "geodeticDatum", "not recorded", "G4",
                "Datum not given by the source")

log_step("G4", "Bees_Of_SJ records at survey sites confirmed by the authors", sum(site_known))
#[G4] Bees_Of_SJ records at survey sites confirmed by the authors: 2330 records
log_step("G4", "Bees_Of_SJ records at survey sites without coordinates", sum(site_unknown))
# [G4] Bees_Of_SJ records at survey sites without coordinates: 39 records
log_step("G4", "Coordinates corrected (sign / swap)", sum(fix_sign | fix_swap))
# [G4] Coordinates corrected (sign / swap): 2 records
log_step("G4", "Coordinates removed (0,0, outside Puerto Rico, country centroid)", sum(removed))
# [G4] Coordinates removed (0,0, outside Puerto Rico, country centroid): 3 records

# ============================================================================================================
# 7. G5: GEOCODING
# ============================================================================================================

# locality parts from the most to the least precise, each part once, "Puerto Rico" once at the end
clean_address <- function(...) {
  x <- str_squish(unlist(str_split(na.omit(c(...)), ",")))
  x <- x[x != "" & !str_detect(x, VAGUE_LOCALITY)]
  x <- coalesce(std_municipality(x), x)          # "Anasco" -> "Añasco"
  x <- c(x, "Puerto Rico")
  str_c(x[!duplicated(fold(x))], collapse = ", ")
}
to_geocode <- is.na(as_num(df$decimalLatitude)) & !site_unknown   # survey sites are never geocoded
df$full_address <- NA_character_
df$full_address[to_geocode] <- pmap_chr(
  df[to_geocode, c("verbatimLocality", "locality", "municipality", "county", "island")], clean_address)
fix_k <- match(df$full_address, address_fixes$from)
df$address_remark <- address_fixes$remark[fix_k]
df$full_address <- coalesce(address_fixes$to[fix_k], df$full_address)
vague_address <- to_geocode & df$full_address == "Puerto Rico"

ambiguous_address <- to_geocode & df$full_address %in% AMBIGUOUS_ADDRESSES
addresses <- sort(unique(df$full_address[to_geocode & !vague_address & !ambiguous_address]))

# 7.1 Manual localities ----
manual_hit <- map_int(addresses, function(a) { h <- which(str_detect(a, regex(locality_overrides$pattern, ignore_case = TRUE))); if (length(h)) h[1] else NA_integer_ })
manual_tab <- tibble(full_address = addresses[!is.na(manual_hit)]) %>%
  bind_cols(locality_overrides[manual_hit[!is.na(manual_hit)], c("lat", "lon", "uncertainty", "remark")])

# 7.2 Google (cached, restricted to Puerto Rico) ----
cache <- if (file.exists(geocoding_cache) && !REFRESH_GEOCODING) readRDS(geocoding_cache) else tibble(full_address = character())
new_addresses <- setdiff(addresses[is.na(manual_hit)], cache$full_address)
if (length(new_addresses)) {
  if (Sys.getenv("GOOGLEGEOCODE_API_KEY") == "") stop("Set the Google API key: Sys.setenv(GOOGLEGEOCODE_API_KEY = '...')")
  res <- geo(address = new_addresses, method = "google", full_results = TRUE,
             custom_query = list(components = "country:PR"), quiet = TRUE)
  get <- function(col) if (col %in% names(res)) res[[col]] else rep(NA, nrow(res))
  types <- get("types")
  cache <- bind_rows(cache, tibble(
    full_address      = res$address,
    g_lat             = as.numeric(res$lat), g_lon = as.numeric(res$long),
    formatted_address = as.character(get("formatted_address")),
    location_type     = as.character(get("geometry.location_type")),
    types             = if (is.list(types)) map_chr(types, ~ paste(unlist(.x), collapse = ",")) else as.character(types),
    ne_lat = as.numeric(get("geometry.viewport.northeast.lat")), ne_lon = as.numeric(get("geometry.viewport.northeast.lng")),
    sw_lat = as.numeric(get("geometry.viewport.southwest.lat")), sw_lon = as.numeric(get("geometry.viewport.southwest.lng")),
    geocoded_date     = as.character(RUN_DATE)
  ))
  saveRDS(cache, geocoding_cache)
}
message(length(new_addresses), " addresses sent to Google, ", length(addresses) - length(new_addresses), " from cache or manual.")
# 0 addresses sent to Google, 251 from cache or manual. 

# Point-radius uncertainty: distance from the returned point to the farthest corner of the
# feature's viewport (Chapman & Wieczorek 2020), at least 30 m for addresses and 100 m otherwise
geocoding_table <- cache %>%
  filter(full_address %in% addresses[is.na(manual_hit)]) %>%     # manual localities replace any cached result
  mutate(
    radius = pmax(haversine(g_lat, g_lon, ne_lat, ne_lon), haversine(g_lat, g_lon, sw_lat, sw_lon)),
    uncertainty = ceiling(pmax(radius, if_else(location_type %in% "ROOFTOP", 30, 100),
                               if_else(location_type %in% "APPROXIMATE", 1000, 0)) / 10) * 10,
    status = case_when(
      is.na(g_lat)                                                     ~ "not found",
      str_detect(coalesce(types, ""), "\\bcountry\\b") |
        coalesce(formatted_address, "") %in% c("Puerto Rico", "PR")   ~ "rejected: country-level match only",
      !in_pr(g_lat, g_lon)                                             ~ "rejected: outside Puerto Rico",
      is.na(radius)                                                    ~ "accepted: no extent returned, uncertainty to set",
      TRUE                                                             ~ "accepted")
  ) %>%
  bind_rows(manual_tab %>% transmute(full_address, g_lat = lat, g_lon = lon, uncertainty, status = "manual",
                                     formatted_address = remark))

# Google matched only a municipality: use its point-radius (muni_table) instead of Google's viewport
muni_hit  <- geocoding_table$status %in% "accepted" &
  str_detect(coalesce(geocoding_table$types, ""), "administrative_area_level_1")
muni_name <- str_squish(str_extract(geocoding_table$formatted_address, "^[^,0-9]+"))
km        <- match(fold(muni_name), fold(muni_table$municipality))
fix       <- muni_hit & !is.na(km)
geocoding_table$g_lat[fix]       <- muni_table$lat[km[fix]]
geocoding_table$g_lon[fix]       <- muni_table$lon[km[fix]]
geocoding_table$uncertainty[fix] <- muni_table$uncertainty[km[fix]]
geocoding_table$formatted_address[fix] <- paste0(geocoding_table$formatted_address[fix],
                                                 " -> municipality point-radius (US Census 2020)")

# 7.3 Apply ----
k <- match(df$full_address, geocoding_table$full_address)
ok <- to_geocode & !is.na(k) & str_starts(geocoding_table$status[k], "accepted|manual")
is_manual <- ok & geocoding_table$status[k] == "manual"
df <- set_georef(
  df, ok, geocoding_table$g_lat[k], geocoding_table$g_lon[k], "G5",
  uncertainty = geocoding_table$uncertainty[k], datum = "WGS84",
  date = coalesce(geocoding_table$geocoded_date[k], as.character(RUN_DATE)),
  protocol = if_else(is_manual,
                     "Georeferenced manually from the locality description (point-radius method, Chapman & Wieczorek 2020)",
                     "Georeferenced from the locality description with the Google Maps Geocoding API restricted to Puerto Rico; uncertainty = distance from the point to the farthest corner of the matched feature (point-radius method, Chapman & Wieczorek 2020)"),
  sources = if_else(is_manual, "Manual georeference", "Google Maps Platform Geocoding API"),
  remarks = append_pipe(if_else(amnh, df$georeferenceRemarks, NA_character_),
                        paste0("Locality used: ", df$full_address,
                               if_else(is_manual, paste0(" | ", geocoding_table$formatted_address[k]),
                                       paste0(" | Google match: ", geocoding_table$formatted_address[k], " (", geocoding_table$location_type[k], ")")))),
  note = "Geocoded")
df <- set_field(df, ok & !is.na(df$address_remark), "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks, df$address_remark), "G5", "Interpretation of the locality")

not_georeferenced <- to_geocode & !ok
df <- set_field(df, not_georeferenced, "georeferenceRemarks",
                append_pipe(df$georeferenceRemarks,
                            case_when(ambiguous_address ~ "Locality name shared by places in several municipalities and no municipality given; not georeferenced",
                                      vague_address     ~ "Locality too vague to be georeferenced (country only)",
                                      TRUE              ~ paste0("Locality could not be georeferenced: ", coalesce(geocoding_table$status[k], "no result")))),
                "G5")
log_step("G5", "Records geocoded", sum(ok))
# [G5] Records geocoded: 960 records
log_step("G5", "Records left without coordinates", sum(not_georeferenced))
# [G5] Records left without coordinates: 44 records


# ============================================================================================================
# 8. G6: LAND CHECK (optional, needs sf + rnaturalearth; flag only)
# ============================================================================================================

lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
unc <- as_num(df$coordinateUncertaintyInMeters)
df$distance_to_land_m <- NA_real_
if (requireNamespace("sf", quietly = TRUE) && requireNamespace("tigris", quietly = TRUE)) {
  land <- st_transform(tigris::counties(state = "PR", year = 2020, cb = TRUE), 4326)
  pts_i <- which(!is.na(lat))
  pts <- sf::st_as_sf(data.frame(lon = lon[pts_i], lat = lat[pts_i]), coords = c("lon", "lat"), crs = 4326)
  df$distance_to_land_m[pts_i] <- as.numeric(sf::st_distance(pts, sf::st_union(land)))
  at_sea <- !is.na(df$distance_to_land_m) & df$distance_to_land_m > pmax(coalesce(unc, 0), 500)
  log_step("G6", "Points at sea beyond their uncertainty (US Census 2020 boundaries)", sum(at_sea))
} else {
  at_sea <- rep(FALSE, nrow(df))
  message("Land check skipped (install sf, rnaturalearth and rnaturalearthdata to run it).")
}
# • Using FIPS code 72 for PR
# [G6] Points at sea beyond their uncertainty (US Census 2020 boundaries): 1 records

# ============================================================================================================
# 9. G7: EVENT DATES
# ============================================================================================================

use_verbatim <- df$databaseSource %in% DATE_FROM_VERBATIM_SOURCES & !is_blank(df$verbatimEventDate)
vd <- tibble(v = df$verbatimEventDate, dmy = df$databaseSource %in% DMY_SOURCES) %>%
  distinct()
vd <- bind_cols(vd, map2_dfr(vd$v, vd$dmy, parse_verbatim_date))
p <- left_join(tibble(v = df$verbatimEventDate, dmy = df$databaseSource %in% DMY_SOURCES), vd, by = c("v", "dmy"))
p_ok <- use_verbatim & !is.na(p$y1) & date_ok(p$y1, p$m1, p$d1) & date_ok(p$y2, p$m2, p$d2)

# 9.1 Invalid stored values are emptied (e.g. day "18-19", month 0) ----
for (f in c("year", "month", "day")) {
  v <- df[[f]]; n <- suppressWarnings(as.integer(v))
  bad <- !is_blank(v) & (is.na(n) | !str_detect(str_squish(v), "^\\d+$") |
                           (f == "month" & !between(n, 1, 12)) | (f == "day" & !between(n, 1, 31)) |
                           (f == "year" & !between(n, 1700, as.integer(format(RUN_DATE, "%Y")))))
  df <- set_field(df, bad, f, NA, "G7", paste0("Invalid ", f, " removed"))
}
y0 <- as.integer(df$year); m0 <- as.integer(df$month); d0 <- as.integer(df$day)

# 9.2a year/month/day checked against the label (curated collections only) ----
# components common to the start and end of the verbatim date (a range keeps only what is shared)
common <- function(a, b) if_else(!is.na(a) & !is.na(b) & a == b, a, NA_integer_)
ny <- common(p$y1, p$y2)
nm <- if_else(is.na(ny), NA_integer_, common(p$m1, p$m2))
nd <- if_else(is.na(nm), NA_integer_, common(p$d1, p$d2))
differs <- function(new, old) !is.na(new) & (is.na(old) | new != old)
# a range spanning two years / months / days leaves that component (and finer ones) empty;
# a label without day (or month) leaves the stored day only if year and month are confirmed
span_y <- p_ok & p$y1 != p$y2
span_m <- p_ok & (span_y | coalesce(p$m1 != p$m2, FALSE))
span_d <- p_ok & (span_m | coalesce(p$d1 != p$d2, FALSE))
coarse_change <- p_ok & (differs(ny, y0) | differs(nm, m0) | span_y | (span_m & !is.na(m0)))
century_doubt <- p_ok & !is.na(ny) & !is.na(y0) & abs(ny - y0) > 20     # e.g. "15" read as 2015, stored 1915
upd_y <- p_ok & !century_doubt & (differs(ny, y0) | (span_y & !is.na(y0)))
upd_m <- p_ok & (differs(nm, m0) | (span_m & !is.na(p$m1) & !is.na(m0)) | (coarse_change & is.na(p$m1) & !is.na(m0)))
upd_d <- p_ok & (differs(nd, d0) | (span_d & !is.na(p$d1) & !is.na(d0)) | (coarse_change & is.na(p$d1) & !is.na(d0)))
date_note <- paste0("Corrected from verbatimEventDate (", df$verbatimEventDate, ")")
df <- set_field(df, upd_y, "year", ny, "G7", date_note)
df <- set_field(df, upd_m, "month", nm, "G7", date_note)
df <- set_field(df, upd_d, "day", nd, "G7", date_note)
corrected_date <- upd_y | upd_m | upd_d
df <- set_field(df, corrected_date, "eventRemarks",
                append_pipe(df$eventRemarks, "year/month/day corrected to match verbatimEventDate"), "G7")

# 9.2b Records without any date: filled from verbatimEventDate written month/day/year ----
mdy <- str_match(coalesce(df$verbatimEventDate, ""), "^(\\d{1,2})/(\\d{1,2})/(\\d{4})$")
mo <- as.integer(mdy[, 2]); da <- as.integer(mdy[, 3]); ye <- as.integer(mdy[, 4])
fill_mdy <- df$datasetName %in% MDY_DATASETS & is_blank(df$eventDate) & is_blank(df$year) &
  !is.na(ye) & (date_ok(ye, mo, da) %in% TRUE)
mdy_note <- "Date filled from verbatimEventDate (written month/day/year by the source)"
df <- set_field(df, fill_mdy, "year",  ye, "G7", mdy_note)
df <- set_field(df, fill_mdy, "month", mo, "G7", mdy_note)
df <- set_field(df, fill_mdy, "day",   da, "G7", mdy_note)
df <- set_field(df, fill_mdy, "eventRemarks",
                append_pipe(df$eventRemarks, "year/month/day filled from verbatimEventDate (month/day/year)"), "G7")
log_step("G7", "Dates filled from month/day/year verbatimEventDate (AMNH)", sum(fill_mdy))
# [G7] Dates filled from month/day/year verbatimEventDate (AMNH): 121 records

# 9.3 eventDate (ISO 8601) ----
y <- as.integer(df$year); m <- as.integer(df$month); d <- as.integer(df$day)
from_label <- if_else(p_ok & !(p$y1 == p$y2 & coalesce(p$m1, 0L) == coalesce(p$m2, 0L) & coalesce(p$d1, 0L) == coalesce(p$d2, 0L)),
                      paste0(fmt_date(p$y1, p$m1, p$d1), "/", fmt_date(p$y2, p$m2, p$d2)),
                      if_else(p_ok, fmt_date(p$y1, p$m1, p$d1), NA_character_))
from_ymd <- if_else(date_ok(y, m, d), fmt_date(y, m, d), NA_character_)
expected <- coalesce(from_label, from_ymd)
ed <- empty_to_na(df$eventDate)
ed_start <- str_extract(ed, "^\\d{4}(-\\d{2})?(-\\d{2})?")
replace_ed <- !is.na(expected) & (is.na(ed) | !iso_valid(ed) |
                                    (p_ok & !str_starts(coalesce(ed_start, ""), fixed(str_extract(expected, "^[^/]+")))))
df <- set_field(df, replace_ed, "eventDate", expected, "G7",
                if_else(is.na(ed), "eventDate built from the date fields", "Invalid or contradicting eventDate replaced"))

# 9.4 Flags ----
ed <- empty_to_na(df$eventDate)
date_flag <- case_when(
  is.na(ed) & is.na(df$year)                                             ~ "no date",
  !is.na(ed) & !iso_valid(ed)                                            ~ "eventDate not ISO 8601",
  !is.na(ed) & !is.na(df$year) & !str_detect(ed, "/") &
    substr(ed, 1, 4) != df$year                                           ~ "eventDate year differs from year",
  use_verbatim & p$pattern %in% "invalid month"                                ~ "verbatimEventDate has an invalid month",
  use_verbatim & p$pattern %in% "ambiguous numeric" &
    !(coalesce(as.integer(df$year) == p$amb_y, FALSE) &
        ((coalesce(as.integer(df$month) == p$amb_a, FALSE) & coalesce(as.integer(df$day) == p$amb_b, FALSE)) |
           (coalesce(as.integer(df$month) == p$amb_b, FALSE) & coalesce(as.integer(df$day) == p$amb_a, FALSE)))) ~
    "date fields match neither reading of verbatimEventDate (day/month or month/day)",
  century_doubt ~ "year on the label differs from the stored year by more than 20 years (two-digit year?)",
  TRUE ~ NA_character_)
log_step("G7", "Dates corrected from verbatimEventDate", sum(corrected_date))
# [G7] Dates corrected from verbatimEventDate: 31 records

log_step("G7", "eventDate built or replaced", sum(replace_ed))
# [G7] eventDate built or replaced: 996 records

log_step("G7", "Records with a date to check", sum(!is.na(date_flag)))
# [G7] Records with a date to check: 72 records

# ============================================================================================================
# 10. FINAL CHECKS AND EXPORTS
# ============================================================================================================

lat <- as_num(df$decimalLatitude); lon <- as_num(df$decimalLongitude)
stopifnot(
  nrow(df) == N_START,
  !anyDuplicated(df$occurrenceID),
  all(is.na(lat) | in_pr(lat, lon)),
  all(is.na(lat) == is.na(lon))
)

records_to_check <- df %>%
  mutate(issue = pmap_chr(list(coord_flag, if_else(at_sea, "point at sea beyond its uncertainty", NA_character_),
                               if_else(not_georeferenced & !vague_address, "locality could not be georeferenced", NA_character_),
                               if_else(vague_address, "locality too vague (country only)", NA_character_),
                               if_else(ambiguous_address, "locality ambiguous (several places of this name)", NA_character_),
                               if_else(site_unknown, "survey site coordinates not available", NA_character_),
                               date_flag),
                          ~ paste(na.omit(c(...)), collapse = "; "))) %>%
  filter(issue != "") %>%
  select(occurrenceID, databaseSource, scientificName, issue, decimalLatitude, decimalLongitude,
         coordinateUncertaintyInMeters, distance_to_land_m, locality, verbatimLocality, georeferenceRemarks,
         verbatimEventDate, eventDate, year, month, day)

metadata_gaps <- df %>%
  filter(!is.na(as_num(decimalLatitude))) %>%
  group_by(databaseSource) %>%
  summarise(with_coordinates = n(), no_uncertainty = sum(is_blank(coordinateUncertaintyInMeters)),
            no_datum = sum(is_blank(geodeticDatum)), no_protocol = sum(is_blank(georeferenceProtocol)), .groups = "drop")

df_out <- df %>% select(-full_address, -address_remark, -distance_to_land_m)
df_out$modified <- RUN_TIME
write_tab(df_out, file.path(output_dir, paste0("BEEPR_04_georeferenced_", RUN_DATE, ".txt")))

write_xlsx(list(
  qc_log            = qc_log,
  records_to_check  = records_to_check,
  metadata_gaps     = metadata_gaps,
  geocoding_table   = geocoding_table,
  removed_coordinates = removed_coords,
  occurrenceID_created = occurrenceID_check,
  recordNumber_changes = recordNumber_changes,
  verbatim_coordinate_strings = bind_rows(
    vcs_tab %>% transmute(field = "verbatimCoordinateSystem", value = verbatimCoordinateSystem, lat, lon, remark),
    vc_tab  %>% transmute(field = "verbatimCoordinates", value = verbatimCoordinates, lat, lon, remark)),
  changes_summary   = count(changes, step, field, note, name = "n_records"),
  changes           = changes,
  session           = tibble(item = c("R", "tidygeocoder", "input file", "run time"),
                             value = c(R.version.string, as.character(packageVersion("tidygeocoder")),
                                       basename(input_file), RUN_TIME))
), file.path(output_dir, paste0("BEEPR_04_georef_report_", RUN_DATE, ".xlsx")))

print(qc_log, n = Inf)

# # A tibble: 18 × 3
# step  description                                                           n_records
# <chr> <chr>                                                                     <int>
#   1 0     Taxonomically validated dataset imported                                   5431
# 2 G0a   Plazi records corrected from Gibbs (2018)                                    13
# 3 G0b   Repeated Bees_Of_SJ recordNumber made unique (A/B)                            0
# 4 G1    occurrenceID created                                                          0
# 5 G2    Vocabularies and administrative fields: values changed                    16176
# 6 G3    Coordinates recovered from verbatim fields                                   31
# 7 G4    AMNH town-level coordinates removed (georeferenced from the locality)       114
# 8 G4    Bees_Of_SJ records at survey sites confirmed by the authors                2330
# 9 G4    Bees_Of_SJ records at survey sites without coordinates                       39
# 10 G4    Coordinates corrected (sign / swap)                                           2
# 11 G4    Coordinates removed (0,0, outside Puerto Rico, country centroid)              3
# 12 G5    Records geocoded                                                            960
# 13 G5    Records left without coordinates                                             44
# 14 G6    Points at sea beyond their uncertainty (US Census 2020 boundaries)            1
# 15 G7    Dates filled from month/day/year verbatimEventDate (AMNH)                   121
# 16 G7    Dates corrected from verbatimEventDate                                       31
# 17 G7    eventDate built or replaced                                                 520
# 18 G7    Records with a date to check                                                 72


message("Done: ", sum(!is.na(lat)), " of ", nrow(df), " records with coordinates; ",
        nrow(records_to_check), " records to check (report sheet 'records_to_check').")
# Done: 5348 of 5431 records with coordinates; 123 records to check (report sheet 'records_to_check').