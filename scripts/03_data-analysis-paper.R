##
## Selected data analysis to showcase the main results
## Nicholas W Daudt
##

# The final analysis for the paper are stored in `./results-paper/`.

# (Many other Exploratory Data Analysis (EDA) were done previously using
# scripts `02-*`, and stored in `./results/` using "EDA_" as the filename prefix).

# Libraries ####
library(plyr)
library(ggplot2)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(sf)
library(ggh4x)
library(ggspatial)
library(ggforce)
library(patchwork)
library(networkD3)
library(webshot)
library(colorspace)
library(scales)
library(iNEXT)

# Data ####

# ---
# ---- Read the various sources of data, and carry out some data grooming
# ---

## Bibliographic data ('bib') #### 

# ---
# ---- Datasets related to the 'bibliographic' and 'paper-level' information
# ---

### Read the data ####

df_bib_turtles <- 
  read.csv("./data-processed/bib_sea-turtles.csv") %>% 
  dplyr::mutate(Year_5yr = case_when(
    Year >= 1951 & Year <= 1955 ~ "1951-1955",
    Year >= 1956 & Year <= 1960 ~ "1956-1960",
    Year >= 1961 & Year <= 1965 ~ "1961-1965",
    Year >= 1966 & Year <= 1970 ~ "1966-1970",
    Year >= 1971 & Year <= 1975 ~ "1971-1975",
    Year >= 1976 & Year <= 1980 ~ "1976-1980",
    Year >= 1981 & Year <= 1985 ~ "1981-1985",
    Year >= 1986 & Year <= 1990 ~ "1986-1990",
    Year >= 1991 & Year <= 1995 ~ "1991-1995",
    Year >= 1996 & Year <= 2000 ~ "1996-2000",
    Year >= 2001 & Year <= 2005 ~ "2001-2005",
    Year >= 2006 & Year <= 2010 ~ "2006-2010",
    Year >= 2011 & Year <= 2015 ~ "2011-2015",
    Year >= 2016 & Year <= 2020 ~ "2016-2020",
    Year >= 2021 & Year <= 2025 ~ "2021-2025*"),
    .after = Year
  )

df_bib_seabirds <- 
  read.csv("./data-processed/bib_seabirds.csv") %>% 
  dplyr::mutate(Year_5yr = case_when(
    Year >= 1951 & Year <= 1955 ~ "1951-1955",
    Year >= 1956 & Year <= 1960 ~ "1956-1960",
    Year >= 1961 & Year <= 1965 ~ "1961-1965",
    Year >= 1966 & Year <= 1970 ~ "1966-1970",
    Year >= 1971 & Year <= 1975 ~ "1971-1975",
    Year >= 1976 & Year <= 1980 ~ "1976-1980",
    Year >= 1981 & Year <= 1985 ~ "1981-1985",
    Year >= 1986 & Year <= 1990 ~ "1986-1990",
    Year >= 1991 & Year <= 1995 ~ "1991-1995",
    Year >= 1996 & Year <= 2000 ~ "1996-2000",
    Year >= 2001 & Year <= 2005 ~ "2001-2005",
    Year >= 2006 & Year <= 2010 ~ "2006-2010",
    Year >= 2011 & Year <= 2015 ~ "2011-2015",
    Year >= 2016 & Year <= 2020 ~ "2016-2020",
    Year >= 2021 & Year <= 2025 ~ "2021-2025*"),
    .after = Year
  )

df_bib_mammals <- 
  read.csv("./data-processed/bib_marine-mammals.csv") %>% 
  dplyr::mutate(Year_5yr = case_when(
    Year >= 1951 & Year <= 1955 ~ "1951-1955",
    Year >= 1956 & Year <= 1960 ~ "1956-1960",
    Year >= 1961 & Year <= 1965 ~ "1961-1965",
    Year >= 1966 & Year <= 1970 ~ "1966-1970",
    Year >= 1971 & Year <= 1975 ~ "1971-1975",
    Year >= 1976 & Year <= 1980 ~ "1976-1980",
    Year >= 1981 & Year <= 1985 ~ "1981-1985",
    Year >= 1986 & Year <= 1990 ~ "1986-1990",
    Year >= 1991 & Year <= 1995 ~ "1991-1995",
    Year >= 1996 & Year <= 2000 ~ "1996-2000",
    Year >= 2001 & Year <= 2005 ~ "2001-2005",
    Year >= 2006 & Year <= 2010 ~ "2006-2010",
    Year >= 2011 & Year <= 2015 ~ "2011-2015",
    Year >= 2016 & Year <= 2020 ~ "2016-2020",
    Year >= 2021 & Year <= 2025 ~ "2021-2025*"),
    .after = Year
  )

### Merge Ecoregion info with 'bib' ####

## Read 'spp' data (where MEOW data lives), 
## and get the ECOREGION(s) where each 'Number' (paper) occurs

ecoregion_turtles <- 
  read.csv("./data-processed/spp_sea-turtles_meow.csv") %>% 
  dplyr::group_by(Number, ECOREGION) %>% 
  dplyr::distinct(Number)

ecoregion_birds <- 
  read.csv("./data-processed/spp_seabirds_meow.csv") %>% 
  dplyr::group_by(Number, ECOREGION) %>% 
  dplyr::distinct(Number)

ecoregion_mammals <- 
  read.csv("./data-processed/spp_marine-mammals_meow.csv") %>% 
  dplyr::group_by(Number, ECOREGION) %>% 
  dplyr::distinct(Number)

## Merge this info with 'bib' datasets

df_bib_turtles_MEOW <- 
  dplyr::full_join(ecoregion_turtles, df_bib_turtles,
                   by = "Number", relationship = "many-to-many")

df_bib_seabirds_MEOW <- 
  dplyr::full_join(ecoregion_birds, df_bib_seabirds,
                   by = "Number", relationship = "many-to-many")

df_bib_mammals_MEOW <- 
  dplyr::full_join(ecoregion_mammals, df_bib_mammals,
                   by = "Number", relationship = "many-to-many")

rm(ecoregion_turtles, ecoregion_birds, ecoregion_mammals)

## Records data ('spp') ####

# ---
# ---- Datasets related to 'occurrence' records
# ---

### Read data ####

df_spp_turtles <- read.csv("./data-processed/spp_sea-turtles_meow.csv")
df_spp_seabirds <- read.csv("./data-processed/spp_seabirds_meow.csv")
df_spp_mammals <- read.csv("./data-processed/spp_marine-mammals_meow.csv")

### Taxonomic filter ####

## -- No need to clean 'sea turtle' taxonomy: 
# unique(df_spp_turtles$Species)

## -- Clean 'bird' taxonomy

### Filter at family-level
df_spp_seabirds <-
  dplyr::filter(df_spp_seabirds,
                Family %in% c(
                  ### Charadriiformes
                  "Charadriidae", # filter 'Oreopholus' e 'Vanellus'
                  "Haematopodidae", "Recurvirostridae", "Chionidae",
                  "Scolopacidae", # filter 'Gallinago', 'Thinocorus', 'Jacana', 'Nycticryphes' e 'Glareola'
                  "Stercorariidae", "Laridae",
                  ### Phaethontiformes, Sphenisciformes, Procellariiformes
                  "Phaethontidae",
                  "Spheniscidae",
                  "Diomedeidae", "Hydrobatidae", "Oceanitidae", "Procellariidae",
                  ### Suliformes - not including 'Anhingidae'
                  "Fregatidae", "Sulidae", "Phalacrocoracidae",
                  ### Pelecaniformes
                  "Ardeidae", "Pelecanidae", 
                  ### Podicipediformes
                  "Podicipedidae"))

## Filter genus that are typically terrestrial or freshwater-associated species, and " sp"
genus_strings <- c('Oreopholus', 'Vanellus', 
                   'Gallinago', 'Thinocorus', 'Jacana', 'Nycticryphes', 'Glareola',
                   'Tigrisoma', 'Agamia', 'Botaurus', 'Butorides', 'Ixobrychus', 'Nyctanassa', 'Syrigma',
                   'Podilymbus', 'Rollandia', 'Tachybaptus')

df_spp_seabirds <-
  df_spp_seabirds %>% 
  # genus_strings
  dplyr::filter(! stringr::str_detect(Species, 
                                      pattern = paste(genus_strings, collapse = "|"))) %>% 
  # Remove 'Hybrid' and 'sp.' taxa
  dplyr::filter(! stringr::str_detect(string = Species, pattern = " sp")) %>% 
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Hybrid"))

rm(genus_strings)

# Check 'Species' again
# sort(unique(df_spp_seabirds$Species)) # OK

#### -- Clean 'mammals' taxonomy

# sort(unique(df_spp_mammals$Order))
## Filter 'Orders' away
df_spp_mammals <-
  df_spp_mammals %>% 
  dplyr::filter(! Order %in% c("Chiroptera", "Cingulata", "Didelphimorphia", 
                               "Lagomorpha", "Pilosa", "Rodentia")) 

# sort(unique(df_spp_mammals$Family))
## Filter 'Families' away
df_spp_mammals <-
  df_spp_mammals %>% 
  dplyr::filter(! Family %in% c("Bovidae", "Canidae", "Cervidae", "Felidae", 
                                "Mephitidae", "Procyonidae", "Suidae"))

# sort(unique(df_spp_mammals$Species))

# Filter
df_spp_mammals <-
  df_spp_mammals %>%
  dplyr::filter(! stringr::str_detect(string = Species, pattern = " sp")) %>% 
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Hybrid")) %>%
  dplyr::filter(! is.na(Species)) %>% 
  # Remove typical 'estuarine' taxa
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Trichechus inunguis")) %>%
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Lontra longicaudis")) %>% 
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Inia araguaiaensis")) %>% 
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Inia geoffrensis")) %>% 
  dplyr::filter(! stringr::str_detect(string = Species, pattern = "Sotalia fluviatilis"))

## Fix and order levels of `Ecoregion` ####

dfs_to_fix_ecoregion <- list(
  "df_bib_turtles_MEOW" = df_bib_turtles_MEOW,
  "df_bib_seabirds_MEOW" = df_bib_seabirds_MEOW,
  "df_bib_mammals_MEOW" = df_bib_mammals_MEOW,
  "df_spp_turtles" = df_spp_turtles,
  "df_spp_seabirds" = df_spp_seabirds,
  "df_spp_mammals" = df_spp_mammals
  )

for (df in 1:length(dfs_to_fix_ecoregion)) {
  
  ## Get data.frame name
  df_name <- names(dfs_to_fix_ecoregion)[df]
  
  ## Get data according to data.frame name
  tmp <- dfs_to_fix_ecoregion[[df_name]]
  
  ## Fix two typos in MEOW names
  tmp$ECOREGION <- gsub(x = tmp$ECOREGION,
                        pattern = "Fernando de Naronha and Atoll das Rocas",
                        replacement = "Fernando de Noronha and Atoll das Rocas")
  
  tmp$ECOREGION <- gsub(x = tmp$ECOREGION,
                        pattern = "Sao Pedro and Sao Paulo Islands",
                        replacement = "São Pedro and São Paulo Islands")
  
  ## Specify ECOREGION as a ordered factor
  tmp$ECOREGION <- factor(tmp$ECOREGION,
                          levels = c("Amazonia",
                                     "Northeastern Brazil",
                                     "Fernando de Noronha and Atoll das Rocas",
                                     "São Pedro and São Paulo Islands",
                                     "Eastern Brazil",
                                     "Trindade and Martin Vaz Islands",
                                     "Southeastern Brazil",
                                     "Rio Grande",
                                     "North Oceanic - Extended Blue Amazon",
                                     "Southeastern Oceanic - Extended Blue Amazon",
                                     "South Oceanic - Extended Blue Amazon",
                                     "Rio Grande Rise - Extended Blue Amazon"),
                          labels = c("Amazonia",
                                     "Northeastern Brazil",
                                     "Fernando de Noronha and Atoll das Rocas",
                                     "São Pedro and São Paulo Islands",
                                     "Eastern Brazil",
                                     "Trindade and Martin Vaz Islands",
                                     "Southeastern Brazil",
                                     "Rio Grande",
                                     "North Oceanic",
                                     "Southeastern Oceanic",
                                     "South Oceanic",
                                     "Rio Grande Rise"))
  
  ## Replace objects in the Global Environment
  .GlobalEnv[[df_name]] <- tmp
  
  rm(df, df_name, tmp)
}

rm(dfs_to_fix_ecoregion)

## Merge individual dfs into a single list/df ####

## --- 'bib'

# list
dfs_bib_list <- list(
  bib_turtles = df_bib_turtles,
  bib_seabirds = df_bib_seabirds,
  bib_mammals = df_bib_mammals
)

# merged dfs
dfs_bib_merged <- 
  rbind(cbind(df_bib_turtles, Megafauna_group = "Sea turtles"),
        cbind(df_bib_seabirds, Megafauna_group = "Seabirds"),
        cbind(df_bib_mammals, Megafauna_group = "Marine mammals")
  )

dfs_bib_merged$Megafauna_group <- 
  factor(dfs_bib_merged$Megafauna_group,
         levels = c("Sea turtles", "Seabirds", "Marine mammals"))

## --- 'bib' + 'MEOW'

# list
dfs_bib_list_MEOW <- list(
  bib_turtles = df_bib_turtles_MEOW,
  bib_seabirds = df_bib_seabirds_MEOW,
  bib_mammals = df_bib_mammals_MEOW
)

# merged df
dfs_bib_merged_MEOW <- 
  rbind(cbind(df_bib_turtles_MEOW, Megafauna_group = "Sea turtles"),
        cbind(df_bib_seabirds_MEOW, Megafauna_group = "Seabirds"),
        cbind(df_bib_mammals_MEOW, Megafauna_group = "Marine mammals")
  )

dfs_bib_merged_MEOW$Megafauna_group <- 
  factor(dfs_bib_merged_MEOW$Megafauna_group,
         levels = c("Sea turtles", "Seabirds", "Marine mammals"))

## --- 'spp'

# list
dfs_spp_list <- list(
  spp_turtles = df_spp_turtles,
  spp_seabirds = df_spp_seabirds,
  spp_mammals = df_spp_mammals
)

# merged df
dfs_spp_merged <- 
  rbind(cbind(df_spp_turtles, Megafauna_group = "Sea turtles"),
        cbind(df_spp_seabirds, Megafauna_group = "Seabirds"),
        cbind(df_spp_mammals, Megafauna_group = "Marine mammals")
  )

dfs_spp_merged$Megafauna_group <- 
  factor(dfs_spp_merged$Megafauna_group,
         levels = c("Sea turtles", "Seabirds", "Marine mammals"))

## Read spatial data ####

sf_world <- 
  sf::read_sf("./data-spatial/World.gpkg") %>% 
  sf::st_transform(4326)

sf_meow <- 
  sf::read_sf("./data-spatial/MEOW-plus-Blue-Amazon.gpkg") %>% 
  dplyr::select(ECOREGION, PROVINCE) %>% 
  sf::st_transform(4326)

## Fix same typos as above in Ecoregion names
sf_meow$ECOREGION <- gsub(x = sf_meow$ECOREGION,
                          pattern = "Fernando de Naronha and Atoll das Rocas",
                          replacement = "Fernando de Noronha and Atoll das Rocas")

sf_meow$ECOREGION <- gsub(x = sf_meow$ECOREGION,
                          pattern = "Sao Pedro and Sao Paulo Islands",
                          replacement = "São Pedro and São Paulo Islands")

sf_brazil <- 
  sf::read_sf("./data-spatial/Brazil_Federal-states.gpkg") %>% 
  sf::st_transform(4326)

## Add 'geopolitical_regions'
sf_brazil <- 
  sf_brazil %>% 
  dplyr::mutate(geopolitical_regions = case_when(
    SIGLAUF3 %in% c("TO", "RO", "AC", "AM", "PA", "AP", "RR") ~ "North",
    SIGLAUF3 %in% c("BA", "SE", "AL", "PE", "PB",
                    "RN", "CE", "PI", "MA") ~ "Northeast",
    SIGLAUF3 %in% c("MS", "MT", "GO", "DF") ~ "Center-West",
    SIGLAUF3 %in% c("SP", "RJ", "ES", "MG") ~ "Southeast",
    SIGLAUF3 %in% c("RS", "SC", "PR") ~ "South" 
  ), .after = SIGLAUF3) %>% 
  dplyr::mutate(geopolitical_regions = factor(geopolitical_regions,
                                              levels = c("North", "Northeast", 
                                                         "Southeast", "South", 
                                                         "Center-West")))

sf_blue_amazon <- 
  sf::read_sf("./data-spatial/Brazil_Blue-Amazon-extended.gpkg") %>% 
  sf::st_transform(4326)

# [OK] Overall summaries ####

df_summary <- 
  data.frame(
    "Megafauna_group" = c("Sea turtles", 
                          "Seabirds", 
                          "Marine mammals"),
    "No_publications" = c(length(unique(df_bib_turtles$Number)),
                          length(unique(df_bib_seabirds$Number)),
                          length(unique(df_bib_mammals$Number))),
    "Oldest_publication" = c(min(df_bib_turtles$Year), 
                             min(df_bib_seabirds$Year), 
                             min(df_bib_mammals$Year)),
    "Data_availability_Y" = c(nrow(df_bib_turtles[df_bib_turtles$Data_availability == "Y", ]),
                              nrow(df_bib_seabirds[df_bib_seabirds$Data_availability == "Y", ]),
                              nrow(df_bib_mammals[df_bib_mammals$Data_availability == "Y", ])),
    "Geo_data_availability_Y" = c(nrow(df_bib_turtles[df_bib_turtles$Georeferencing_data == "Y", ]),
                                  nrow(df_bib_seabirds[df_bib_seabirds$Georeferencing_data == "Y", ]),
                                  nrow(df_bib_mammals[df_bib_mammals$Georeferencing_data == "Y", ])),
    "No_records" = c(nrow(df_spp_turtles),
                     nrow(df_spp_seabirds),
                     nrow(df_spp_mammals)),
    "No_species" = c(length(unique(df_spp_turtles$Species))-2, # (-2) == "NA"+"Hybrid"
                     length(unique(df_spp_seabirds$Species)),
                     length(unique(df_spp_mammals$Species)))
  )

write.csv(df_summary, "./results-paper/overall-summary_megafauna.csv",
          row.names = FALSE)

rm(df_summary)

## Top-10 studies that contributed the most to the records dataset ('spp')
head(
  dplyr::arrange(
    plyr::count(dfs_spp_merged[dfs_spp_merged$Coord_source=="Author",]$Number), 
    dplyr::desc(freq)),
  n = 10)

## 'Contribution' of the number of records from the top-1 and top-3 studies for the records dataset
round(
  (nrow(dfs_spp_merged[dfs_spp_merged$Number=="10_602",]) / 
     nrow(dfs_spp_merged) * 100), 
  digits = 2) ## 43.40%

round(
  (nrow(dfs_spp_merged[dfs_spp_merged$Number %in% c("10_602", "10_903", "10_569"),]) / 
     nrow(dfs_spp_merged) * 100), 
  digits = 2) ## 56.55%

# Research effort ####

# ---
# ---- Spatio-temporal patterns of research effort
# ---

## [OK] When: Publications ~ Year, by Region ####

tmp <- 
  dfs_bib_merged %>% 
  tidyr::separate_rows(Region, sep = " \\| ") %>% 
  dplyr::filter(Region %in% c("NE", "SE", "S", "N")) %>% 
  dplyr::group_by(Year, Region, Megafauna_group) %>% 
  dplyr::summarise(n = n(), .groups = 'drop') %>% 
  dplyr::arrange(Year) %>% 
  dplyr::mutate(Region = factor(Region,
                                levels = c("N", "NE", "SE", "S"),
                                labels = c("North", "Northeast", "Southeast", "South")))

map_brazil_geopolitical <- 
  ggplot() + 
  geom_sf(data = sf_world, fill = "grey30", colour = "grey30") + #fill = "grey85", colour = "grey70") +
  geom_sf(data = sf_brazil,
          aes(fill = geopolitical_regions), color = NA) + 
  scale_fill_manual(values = c("North" = "#1B9E77", "Northeast" = "#D95F02",
                                "Southeast" = "#7570B3", "South" = "#E7298A",
                                "Center-West" = "grey")) +
  coord_sf(xlim = c(-73, -33), ylim = c(-34.5, 5.3)) +
  theme_minimal() +
  # theme_void() + 
  theme(legend.position = "none",
        axis.line = element_line(colour = "grey30", linewidth = 0.2),
        axis.text = element_blank(),
        panel.grid.major = element_blank())

plot <- 
  ggplot(tmp, aes(x = Year, y = n, color = Region)) +
  geom_line(linewidth = 0.8, alpha = 0.7) + 
  geom_point(data = subset(tmp, n > 0), # Add points only when `n > 0`
             size = 1.2, alpha = 0.8) + 
  scale_color_manual(values = c("North" = "#1B9E77", "Northeast" = "#D95F02",
                                "Southeast" = "#7570B3", "South" = "#E7298A"),
                     name = "Regions") +
  facet_wrap(~ Megafauna_group, nrow = 3, scales = "free_y") +
  xlab("") + ylab("Number of publications") + 
  theme_bw() + 
  theme(axis.title = element_text(size = 12, face = "bold"),
        axis.text = element_text(size = 12),
        strip.text = element_text(size = 12, face = "bold"),
        legend.position = c(0.35, 0.91),
        legend.title = element_blank(),
        legend.text = element_text(size = 12))

plot <- 
  plot + 
  patchwork::inset_element(map_brazil_geopolitical, 
                           left = 0, bottom = 0.84, right = 0.25, top = 0.99)

ggsave(plot, 
       filename = paste0("./results-paper/number-of-pubs-by-year-and-region_megafauna.pdf"),
       height = 20, width = 14.5, units = "cm", dpi = 200)

rm(tmp, map_brazil_geopolitical, plot)

## [OK] Where: Number of studies [+ no. records and species], by Ecoregion ####
# ...plus number of records and species ('Biodiversity' -- see further below in the code)

tmp <- 
  dfs_spp_merged %>%
  dplyr::filter(! is.na(Species)) %>%
  dplyr::filter(! is.na(ECOREGION)) %>% 
  dplyr::group_by(ECOREGION, Megafauna_group) %>%
  dplyr::summarise(n_studies = n_distinct(Number),
                   n_records = n(),
                   n_species = n_distinct(Species),
                   .groups = "drop") %>% 
tidyr::pivot_longer(cols = c(n_studies, n_records, n_species),
                    names_to = "number_of",
                    values_to = "value") %>% 
dplyr::mutate(number_of = factor(number_of,
                                 levels = c("n_studies",
                                            "n_records",
                                            "n_species"),
                                 labels = c("No. studies",
                                            "No. records",
                                            "No. species")))

meow_spp <- 
  dplyr::left_join(
    (sf_meow %>% dplyr::select(-PROVINCE)), tmp,
    by = "ECOREGION")

# Add "value = 0" to Sea turtles in the North Oceanic Ecoregion
meow_spp <- 
  rbind(
    meow_spp,
    (meow_spp %>% 
       dplyr::filter(ECOREGION == "North Oceanic - Extended Blue Amazon") %>% 
       dplyr::filter(Megafauna_group == "Seabirds") %>% 
       dplyr::mutate(Megafauna_group = "Sea turtles") %>% 
       dplyr::mutate(value = 0)))

plot <- 
  ggplot() + 
  geom_sf(data = sf_world, fill = "grey85", colour = "grey70") +
  geom_sf(data = sf_brazil, fill = "grey65", colour = "grey30") +
  geom_sf(data = base::subset(meow_spp, number_of == "No. studies"), 
          aes(fill_studies = log(value)), color = "black", alpha = 0.7) +
  geom_sf(data = base::subset(meow_spp, number_of == "No. records"), 
          aes(fill_records = log(value)), color = "black", alpha = 0.7) +
  geom_sf(data = base::subset(meow_spp, number_of == "No. species"), 
          aes(fill_spp = log(value)), color = "black", alpha = 0.7) +
  geom_sf_text(data = meow_spp, aes(label = value), 
               nudge_x = 0.4, size = 1.7, color = "black", fontface = "bold") +
  coord_sf(xlim = c(-60, -20), ylim = c(-37, 7)) +
  ggh4x::scale_fill_multi(
    # <https://teunbrand.github.io/ggh4x/reference/scale_fill_multi.html>
    aesthetics = c("fill_studies", "fill_records", "fill_spp"),
    colours = list(
      c("#fcfbfd","#9e9ac8","#3f007d"),
      c("#f7fcf5","#a1d99b","#00441b"),
      c("#fff5eb","#fee6ce","#a63603")
    ),
    na.value = "lightblue") +
  facet_grid(number_of ~ Megafauna_group) + 
  theme_bw() +
  theme(
    legend.position = "none",
    axis.title = element_blank(),
    axis.text =  element_text(size = 5.5),
    strip.text = element_text(size = 5.5, face = "bold")
  )

ggsave(plot, 
       filename = "./results-paper/map_number-studies-records-and-species-by-ecoregion_Megafauna.png",
       height = 16, width = 16, units = "cm", dpi = 350)

rm(tmp, meow_spp, plot)

### ------------------------------------------------------------------------- ##
### ------------------------------------------------------------------------- ##

## Code used to produce plots for each group separately -- not used.

# ## Get both maps for each megafauna group, patchwork them, save
# for (df in 1:length(dfs_spp_list)) {
#   
#   ## Get data.frame name
#   df_name <- names(dfs_spp_list)[df]
#   
#   ## Get data according to data.frame name
#   df <- dfs_spp_list[[df_name]]
#   
#   tmp <- 
#     df %>%
#     dplyr::filter(! is.na(Species)) %>%
#     dplyr::filter(! is.na(ECOREGION)) %>% 
#     dplyr::group_by(ECOREGION) %>%
#     dplyr::summarise(n_studies = n_distinct(Number),
#                      n_records = n(),
#                      n_species = n_distinct(Species),
#                      .groups = "drop")
#   
#   meow_spp <- 
#     dplyr::left_join(
#       (sf_meow %>% dplyr::select(-PROVINCE)), tmp,
#       by = "ECOREGION")
#   
#   plot_species <- 
#     ggplot() + 
#     geom_sf(data = meow_spp, aes(fill = n_species), color = "black", alpha = 0.7) +
#     geom_sf_text(data = meow_spp, aes(label = n_species), 
#                  nudge_x = 0.4, size = 1.7, color = "black", fontface = "bold") +
#     geom_sf(data = sf_world, fill = "grey85", colour = "grey70") +
#     geom_sf(data = sf_brazil, fill = "grey65", colour = "grey30") +
#     coord_sf(xlim = c(-60, -20), ylim = c(-37, 7)) +
#     scale_fill_gradient2(
#       low    = "#fff5eb",     # "Oranges"
#       mid    = "#fee6ce",
#       high   = "#a63603",
#       na.value = "lightblue",
#       name   = "No. species",
#       breaks = round(seq(0, max(meow_spp$n_species, na.rm = TRUE), 
#                          by = max(meow_spp$n_species, na.rm = TRUE)/5, 
#                      digits = 0))
#     ) +
#     theme_bw() +
#     theme(
#       legend.position = "none",
#       axis.title = element_blank(),
#       axis.text.y = element_blank(),
#       axis.text.x =  element_text(size = 5.5)
#     ) +
#     ggspatial::annotation_north_arrow(
#       location = "br", which_north = "true",
#       style = north_arrow_fancy_orienteering(text_size = 6),
#       height = unit(0.5, "cm"),
#       width = unit(0.5, "cm")
#     )
#   
#   plot_studies <- 
#     ggplot() + 
#     geom_sf(data = meow_spp, aes(fill = n_studies), color = "black", alpha = 0.7) +
#     geom_sf_text(data = meow_spp, aes(label = n_studies), 
#                  nudge_x = 0.4, size = 1.7, color = "black", fontface = "bold") +
#     geom_sf(data = sf_world, fill = "grey85", colour = "grey70") +
#     geom_sf(data = sf_brazil, fill = "grey65", colour = "grey30") +
#     coord_sf(xlim = c(-60, -20), ylim = c(-37, 7)) +
#     scale_fill_gradient2(
#       low    = "#fcfbfd",     # "Purples"
#       mid    = "#9e9ac8",
#       high   = "#3f007d",
#       na.value = "lightblue",
#       name   = "No. studies",
#       breaks = round(seq(0, max(meow_spp$n_studies, na.rm = TRUE), 
#                          by = max(meow_spp$n_studies, na.rm = TRUE)/5), 
#                      digits = 0)
#     ) +
#     theme_bw() +
#     theme(
#       legend.position = "none",
#       axis.title = element_blank(),
#       axis.text = element_text(size = 5.5)
#     )
#   
#   plot_records <- 
#     ggplot() + 
#     geom_sf(data = meow_spp, aes(fill = n_records), color = "black", alpha = 0.7) +
#     geom_sf_text(data = meow_spp, aes(label = n_records), 
#                  nudge_x = 0.4, size = 1.7, color = "black", fontface = "bold") +
#     geom_sf(data = sf_world, fill = "grey85", colour = "grey70") +
#     geom_sf(data = sf_brazil, fill = "grey65", colour = "grey30") +
#     coord_sf(xlim = c(-60, -20), ylim = c(-37, 7)) +
#     scale_fill_gradient2(
#       low    = "#f7fcf5",     # "Greens"
#       mid    = "#a1d99b",
#       high   = "#00441b",
#       na.value = "lightblue",
#       name   = "No. records",
#       breaks = seq(0, log(max(meow_spp$n_records, na.rm = TRUE)), 
#                    by = log(max(meow_spp$n_records, na.rm = TRUE))/5)
#     ) +
#     theme_bw() +
#     theme(
#       legend.position = "none",
#       axis.title = element_blank(),
#       axis.text.y = element_blank(),
#       axis.text.x = element_text(size = 5.5)
#     )
#   
#   plot <- plot_studies + plot_records + plot_species
#   
#   # ggsave(plot, 
#   #        filename = paste0("./results-paper/map_number-studies-records-and-species-by-ecoregion_", 
#   #                          gsub(pattern = "spp_", replacement = "", x = df_name),
#   #                          ".pdf"),
#   #        height = 5.7, width = 14.5, units = "cm", dpi = 300)
#          # height = 8, width = 20, units = "cm", dpi = 200)
#   
#   ggsave(plot, 
#          filename = paste0("./results-paper/map_number-studies-records-and-species-by-ecoregion_", 
#                            gsub(pattern = "spp_", replacement = "", x = df_name),
#                            ".png"),
#          height = 5.7, width = 14.5, units = "cm", dpi = 350)
#   
#   ## Clean environment
#   rm(df, df_name, tmp, meow_spp, 
#      plot_studies, plot_species, plot_records, plot)
# }

## [Not used] Where: Habitats & sub-habitats, by Ecoregion (Suppl. Mat.) ####

# NOTE hierarchical 'Habitat' info is stored in the 'Global_filling' column,
# after adjustments made through script `01-1-2`

# for (df in 1:length(dfs_bib_list_MEOW)) {
#   
#   ## Get data.frame name
#   df_name <- names(dfs_bib_list_MEOW)[df]
#   
#   ## Get data according to data.frame name
#   df <- dfs_bib_list_MEOW[[df_name]] %>% dplyr::ungroup()
#   
#   ## Wrangle 'Global_filling'
#   tmp <- 
#     df %>% 
#     dplyr::select(ECOREGION, Number, Global_filling) %>% 
#     tidyr::separate_rows(Global_filling, sep = " \\| ") %>% 
#     dplyr::filter(! is.na(Global_filling)) %>% 
#     tidyr::separate_wider_delim(col = Global_filling,
#                                 names = c("Habitat", "Habitat_sub"),
#                                 delim = "_", too_few = "align_start") #%>% 
#     # dplyr::mutate(Habitat = gsub(x = Habitat,
#     #                              pattern = "Oceanic Island",
#     #                              replacement = "Oceanic island"))
#   
#   ## Summarise
#   tmpX <-
#     tmp %>% 
#     dplyr::filter(! is.na(ECOREGION)) %>% 
#     dplyr::group_by(ECOREGION, Habitat, Habitat_sub) %>% 
#     dplyr::summarise(n = n_distinct(Number), .groups = "drop") %>% 
#     dplyr::mutate(ECOREGION = as.character(ECOREGION))
#   
#   links <- 
#     rbind(
#       # ECOREGION <-> Habitat
#       (tmpX %>%
#          dplyr::group_by(ECOREGION, Habitat) %>%
#          dplyr::summarise(value = sum(n), .groups = "drop") %>%
#          dplyr::rename(source = ECOREGION, target = Habitat)), 
#       # Habitat <-> Habitat_sub
#       (tmpX %>%
#          dplyr::group_by(Habitat, Habitat_sub) %>%
#          dplyr::summarise(value = sum(n), .groups = "drop") %>%
#          dplyr::rename(source = Habitat, target = Habitat_sub) %>% 
#          dplyr::filter(! is.na(target)))) %>% 
#     as.data.frame(.)
#   
#   nodes <- 
#     data.frame(name = unique(c(links$source, links$target)))
#   
#   # Formatting perks of '{networkD3}'...
#   links$source_id <- match(links$source, nodes$name) - 1
#   links$target_id <- match(links$target, nodes$name) - 1
#   
#   ## Sankey plot
#   plot <- 
#     networkD3::sankeyNetwork(Links = links,
#                              Nodes = nodes,
#                              Source = "source_id",
#                              Target = "target_id",
#                              Value = "value",
#                              NodeID = "name",
#                              fontSize = 12,
#                              fontFamily = "Arial",
#                              nodeWidth = 20,
#                              sinksRight = FALSE)
#   
#   ## Save it as an html
#   networkD3::saveNetwork(
#     plot, 
#     paste0("./results-paper/Ecoregion-habitat-Sankey_",
#            gsub(pattern = "bib_", replacement = "", x = df_name),
#            ".html"))
#   
#   # ## Convert the HTML to PDF
#   # webshot::webshot(
#   #   paste0("./results-paper/Ecoregion-habitat-Sankey_",
#   #          gsub(pattern = "bib_", replacement = "", x = df_name),
#   #          ".html"),
#   #   paste0("./results-paper/Ecoregion-habitat-Sankey_",
#   #          gsub(pattern = "bib_", replacement = "", x = df_name),
#   #          ".pdf"),
#   #   vwidth = 1000, vheight = 900)
#   
#   ## Convert the HTML to PNG
#   webshot::webshot(
#     paste0("./results-paper/Ecoregion-habitat-Sankey_",
#            gsub(pattern = "bib_", replacement = "", x = df_name),
#            ".html"),
#     paste0("./results-paper/Ecoregion-habitat-Sankey_",
#            gsub(pattern = "bib_", replacement = "", x = df_name),
#            ".png"),
#     vwidth = 1000, vheight = 900, zoom = 2)
#   
#   ## Clean environment
#   rm(df, df_name, tmp, 
#      tmpX, links, nodes,
#      plot)
# }

## [Not used] Why: Study aims (Sankey -- Megafauna/Ecoregion/Theme/Theme_sub) ####

# Sankey plot 'Group->Ecoregion->Themes'

tmp <- 
  dfs_bib_merged_MEOW %>% 
  dplyr::select(Megafauna_group, ECOREGION, Number, Primary_theme, Secondary_theme) %>% 
  # Merge Primary and Secondary cols into a single 'Theme' col
  dplyr::mutate(Theme = paste(as.character(Primary_theme), 
                              as.character(Secondary_theme),
                              sep = " | "), .after = Number) %>% 
  dplyr::select(- Primary_theme, - Secondary_theme) %>% 
  # Separate rows
  tidyr::separate_rows(Theme, sep = " \\| ") %>% 
  # Assign true NA for "NA" - and filter these away
  dplyr::mutate(Theme = ifelse(Theme == "NA", yes = NA, no = Theme)) %>% 
  dplyr::filter(! is.na(Theme)) %>% 
  # Split Themes and nested categories
  tidyr::separate_wider_delim(col = Theme,
                              names = c("Theme", "Theme_nested"),
                              delim = "_", too_few = "align_start")

# sort(unique(tmp$Theme))
# sort(unique(tmp$Theme_nested))

## Summarise
tmpX <-
  tmp %>% 
  dplyr::filter(! is.na(ECOREGION)) %>% 
  dplyr::group_by(Megafauna_group, ECOREGION, Theme, Theme_nested) %>% 
  dplyr::summarise(n = n_distinct(Number), .groups = "drop") %>% 
  dplyr::mutate(ECOREGION = as.character(ECOREGION))

links <- 
  rbind(
    # Megafauna group <-> ECOREGION
    (tmpX %>%
       dplyr::group_by(Megafauna_group, ECOREGION) %>%
       dplyr::summarise(value = sum(n), .groups = "drop") %>%
       dplyr::rename(source = Megafauna_group, target = ECOREGION)), 
    # ECOREGION <-> Theme
    (tmpX %>%
       dplyr::group_by(ECOREGION, Theme) %>%
       dplyr::summarise(value = sum(n), .groups = "drop") %>%
       dplyr::rename(source = ECOREGION, target = Theme)), 
    # Theme <-> Theme_nested
    (tmpX %>%
       dplyr::group_by(Theme, Theme_nested) %>%
       dplyr::summarise(value = sum(n), .groups = "drop") %>%
       dplyr::rename(source = Theme, target = Theme_nested) %>% 
       dplyr::filter(! is.na(target)))) %>% 
  as.data.frame(.) %>% 
  dplyr::mutate(source = as.character(source),
                target = as.character(target))

nodes <- 
  data.frame(name = unique(c(links$source, links$target)))

# Formatting perks of '{networkD3}'...
links$source_id <- match(links$source, nodes$name) - 1
links$target_id <- match(links$target, nodes$name) - 1

## -- Manually setting colours to Sankey -- ## 
fixed_colors <- c(
  "Sea turtles" = "#30123B",
  "Seabirds" = "#A2FC3C",
  "Marine mammals" = "#7A0403",
  "Amazonia" = "#3283FE",
  "Northeastern Brazil" = "#FEAF16",
  "Fernando de Noronha and Atoll das Rocas" = "#B00068",
  "São Pedro and São Paulo Islands" = "#1CFFCE",
  "Eastern Brazil" = "#90AD1C",
  "Trindade and Martin Vaz Islands" = "#2ED9FF",
  "Southeastern Brazil" = "#DEA0FD",
  "Rio Grande" = "#AA0DFE",
  "North Oceanic - Extended Blue Amazon" = "#F8A19F",
  "Southeastern Oceanic - Extended Blue Amazon" = "#325A9B",
  "South Oceanic - Extended Blue Amazon" = "#C4451C",
  "Rio Grande Rise - Extended Blue Amazon" = "#1C8356"
)

extra_colors <- colorspace::qualitative_hcl(
  n = 34,
  palette = "Dark 3"
)

# Get 'nodes' names
node_names <- nodes$name

# Identify which node names are not already in 'fixed_colors'
remaining_names <- setdiff(node_names, names(fixed_colors))

# Assign generated colours to remaining names
names(extra_colors) <- remaining_names

# Combine
all_colors <- c(fixed_colors, extra_colors)
# scales::show_col(all_colors) ## Check colours

all_colors <- all_colors[nodes$name]

nodes$group_id <- paste0("g", seq_len(nrow(nodes)))
names(all_colors) <- paste0("g", seq_len(nrow(nodes)))

rm(fixed_colors, extra_colors, node_names, remaining_names)

### Build D3 color scale string
domain_str <- paste0('"', names(all_colors), '"', collapse = ", ")
range_str  <- paste0('"', all_colors, '"', collapse = ", ")

colour_scale <- sprintf(
  'd3.scaleOrdinal()
    .domain([%s])
    .range([%s])',
  domain_str, range_str
)

rm(domain_str, range_str, all_colors)
## ---------------------------------------------------- ##

## Sankey plot
plot <- 
  networkD3::sankeyNetwork(Links = links,
                           Nodes = nodes,
                           Source = "source_id",
                           Target = "target_id",
                           Value = "value",
                           NodeID = "name",
                           NodeGroup = "group_id",
                           colourScale = colour_scale,
                           fontSize = 12,
                           fontFamily = "Arial",
                           nodeWidth = 20,
                           sinksRight = FALSE
                           )

## Save it as an html
networkD3::saveNetwork(
  plot, 
  "./results-paper/Ecoregion-habitat-Sankey_Megafauna.html")

## Convert the HTML to PDF
# webshot::webshot(
#   "./results-paper/Ecoregion-habitat-Sankey_Megafauna.html",
#   "./results-paper/Ecoregion-habitat-Sankey_Megafauna.pdf",
#   vwidth = 1000, vheight = 900, zoom = 2)

## Convert the HTML to PNG
webshot::webshot(
  "./results-paper/Ecoregion-habitat-Sankey_Megafauna.html",
  "./results-paper/Ecoregion-habitat-Sankey_Megafauna.png",
  vwidth = 1000, vheight = 900, zoom = 2)

## Clean environment
rm(tmp, tmpX, 
   links, nodes,
   plot, colour_scale)

## [OK] Why: Study aims - by Ecoregion ####

tmp <- 
  dfs_bib_merged_MEOW %>% 
  dplyr::select(Megafauna_group, ECOREGION, Number, Primary_theme, Secondary_theme) %>% 
  # Merge Primary and Secondary cols into a single 'Theme' col
  dplyr::mutate(Theme = paste(as.character(Primary_theme), 
                              as.character(Secondary_theme),
                              sep = " | "), .after = Number) %>% 
  dplyr::select(- Primary_theme, - Secondary_theme) %>% 
  # Separate rows
  tidyr::separate_rows(Theme, sep = " \\| ") %>% 
  # Assign true NA for "NA" - and filter these away
  dplyr::mutate(Theme = ifelse(Theme == "NA", yes = NA, no = Theme)) %>% 
  dplyr::filter(! is.na(Theme)) %>% 
  # Split Themes and nested categories
  tidyr::separate_wider_delim(col = Theme,
                              names = c("Theme", "Theme_nested"),
                              delim = "_", too_few = "align_start") %>% 
  ## Simplify one theme category "Conservation and environmental management"
  dplyr::mutate(Theme = gsub(pattern = "Conservation and environmental management",
                             replacement = "Conservation",
                             x = Theme)) %>% 
  ## Remove 'Modeling'
  dplyr::filter(! Theme == "Modeling")

## Summary of total numbers for each theme
# write.csv(
#   (tmp %>%
#      dplyr::filter(! is.na(ECOREGION)) %>%
#      dplyr::group_by(Theme) %>%
#      dplyr::summarise(n = n_distinct(Number), .groups = "drop") %>%
#      dplyr::arrange(desc(n))),
#   file = "./results-paper/study-aims_total-numbers.csv",
#   row.names = FALSE)

## Summarise
tmpX <-
  tmp %>% 
  dplyr::filter(! is.na(ECOREGION)) %>% 
  dplyr::group_by(Megafauna_group, ECOREGION, Theme) %>% 
  dplyr::summarise(n = n_distinct(Number), .groups = "drop")

study_aims_plot_n <-
  ggplot(data = tmpX,
         aes(x = n, y = ECOREGION, fill = Theme)) + 
  geom_bar(stat = "identity", colour = "black", linewidth = 0.2) + 
  scale_fill_manual(values = 
                      as.vector(palette.colors(palette = "Polychrome 36")[1:length(unique(tmpX$Theme))])) +
  facet_wrap(~ Megafauna_group, ncol = 3, scales = "free_x") + 
  xlab("Number of publications") + ylab("") + 
  theme_bw() + 
  theme(axis.text = element_text(size = 5.5),
        axis.title = element_text(size = 6),
        legend.position = "none",
        strip.text = element_text(size = 6, face = "bold"))

study_aims_plot_pct <-
  ggplot(data = tmpX,
         aes(x = n, y = ECOREGION, fill = Theme)) + 
  geom_bar(stat = "identity", position = "fill",
           colour = "black", linewidth = 0.1) + 
  scale_fill_manual(values = 
                      as.vector(palette.colors(palette = "Polychrome 36")[1:length(unique(tmpX$Theme))])) +
  scale_x_continuous(labels = c("0%", "25%", "50%", "75%", "100%")) +
  facet_wrap(~ Megafauna_group, ncol = 3, scales = "free_x") + 
  xlab("Percentage of publications") + ylab("") + 
  theme_bw() + 
  theme(axis.text = element_text(size = 5.5),
        axis.title = element_text(size = 6),
        strip.text = element_text(size = 6, face = "bold"),
        legend.title = element_blank(),
        legend.text = element_text(size = 6.5),
        legend.key.size = unit(0.3, "cm")) + 
  guides(fill = guide_legend(ncol = 1))

# plot_aims_spatial <-
#   study_aims_plot_n / study_aims_plot_pct +
#   patchwork::plot_layout(guides = "collect")
# 
# ggsave(plot_aims_spatial,
#        filename = "./results-paper/study-aims_spatial_Megafauna.pdf",
#        height = 12, width = 22, units = "cm", dpi = 200)

## Clean environment
rm(tmp, tmpX,
   #study_aims_plot_n, study_aims_plot_pct,
   plot_aims_spatial)

## [OK] Why: Study aims - over time ####

tmp <- 
  dfs_bib_merged_MEOW %>% 
  dplyr::ungroup(.) %>% 
  dplyr::select(Megafauna_group, Year_5yr, Number, Primary_theme, Secondary_theme) %>% 
  # Merge Primary and Secondary cols into a single 'Theme' col
  dplyr::mutate(Theme = paste(as.character(Primary_theme), 
                              as.character(Secondary_theme),
                              sep = " | "), .after = Number) %>% 
  dplyr::select(- Primary_theme, - Secondary_theme) %>% 
  # Separate rows
  tidyr::separate_rows(Theme, sep = " \\| ") %>% 
  # Assign true NA for "NA" - and filter these away
  dplyr::mutate(Theme = ifelse(Theme == "NA", yes = NA, no = Theme)) %>% 
  dplyr::filter(! is.na(Theme)) %>% 
  # Split Themes and nested categories
  tidyr::separate_wider_delim(col = Theme,
                              names = c("Theme", "Theme_nested"),
                              delim = "_", too_few = "align_start") %>% 
  ## Simplify one theme category "Conservation and environmental management"
  dplyr::mutate(Theme = gsub(pattern = "Conservation and environmental management",
                             replacement = "Conservation",
                             x = Theme)) %>% 
  ## Remove 'Modeling'
  dplyr::filter(! Theme == "Modeling")

## Summarise
tmpX <-
  tmp %>% 
  dplyr::filter(! is.na(Year_5yr)) %>% 
  dplyr::group_by(Megafauna_group, Year_5yr, Theme) %>% 
  dplyr::summarise(n = n_distinct(Number), .groups = "drop")

## Get number of studies, by 5-yr period
tmp2 <- 
  tmpX %>% 
  dplyr::group_by(Year_5yr, Megafauna_group) %>% 
  dplyr::summarise(n_studies = sum(n)) %>% 
  dplyr::mutate(y = 1.05)

study_aims_plot_temporal <- 
  ggplot(data = tmpX,
         aes(y = n, x = Year_5yr)) + 
  geom_bar(aes(fill = Theme),
           position = "fill", stat = "identity", colour = "black", linewidth = 0.2) +
  scale_fill_manual(values = 
                      as.vector(palette.colors(palette = "Polychrome 36")[1:length(unique(tmpX$Theme))])) +
  scale_y_continuous(labels = c("0%", "25%", "50%", "75%", "100%")) +
  geom_text(data = tmp2, 
            aes(x = Year_5yr, y = y, label = n_studies),
            size = 2) +
  facet_wrap(~ Megafauna_group, nrow = 3) + 
  # guides(fill = guide_legend(ncol = 1)) +
  xlab("") + ylab("Percentage of publications") + 
  theme_bw() +
  theme(axis.text = element_text(size = 5.5),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title = element_text(size = 6),
        strip.text = element_text(size = 6, face = "bold"),
        # legend.position = "right",
        # legend.text = element_text(size = 6.5)
        legend.position = "none"
        )

# ggsave(study_aims_plot_temporal,
#        filename = "./results-paper/study-aims_temporal_Megafauna.pdf",
#        height = 22, width = 16, units = "cm", dpi = 200)

rm(tmp, tmpX, tmp2)

### {patchwork} them ####

layout <- "
AAAAACCC#
AAAAACCC#
BBBBBCCC#
BBBBBCCC#
"

plot_aims <-
  (study_aims_plot_n / study_aims_plot_pct) + study_aims_plot_temporal +
  patchwork::plot_annotation(tag_levels = "A") +
  patchwork::plot_layout(design = layout) +
  patchwork::plot_layout(guides = "collect")

ggsave(plot_aims,
       filename = "./results-paper/study-aims_Megafauna.pdf",
       height = 14.5, width = 28, units = "cm", dpi = 200)

rm(study_aims_plot_n, study_aims_plot_pct, study_aims_plot_temporal,
   plot_aims, layout)

## [OK] Spatio-temporal characteristics of the datasets, total ####

tmp_spatiotemporal <- 
  dfs_bib_merged %>% 
  dplyr::group_by(Megafauna_group, Time_scale, Spatial_scale) %>% 
  dplyr::summarise(n = n()) %>% 
  dplyr::filter(! is.na(Time_scale)) %>% 
  dplyr::filter(! is.na(Spatial_scale)) %>% 
  dplyr::mutate(Time_scale = factor(Time_scale,
                                    levels = c("Short-term", 
                                               "Mid-term", 
                                               "Long-term"))) %>% 
  dplyr::mutate(Spatial_scale = factor(Spatial_scale,
                                       levels = c("Local", "National", 
                                                  "Regional", "Global")))
plot <- 
  ggplot(data = tmp_spatiotemporal,
         aes(y = Time_scale, x = Spatial_scale, fill = log(n))) +
  geom_tile(color = "white") +
  geom_text(aes(label = n), size = 2.5, fontface = "bold") +
  scale_fill_gradient2(low = "white", high = "deepskyblue2") +
  # scale_fill_viridis_c(name = "No. publications", option = "E") +
  facet_wrap(~ Megafauna_group, ncol = 3) +
  xlab("") + ylab("") + 
  theme_bw() + 
  theme(strip.text = element_text(size = 8, face = "bold"), 
        axis.text = element_text(size = 8, colour = "black"),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        legend.position = "none")

ggsave(plot,
       filename = "./results-paper/spatiotemporal-scales-datasets-total_Megafauna.pdf",
       height = 6.5, width = 16, units = "cm", dpi = 200)

rm(tmp_spatiotemporal, plot)

## [OK] Spatio-temporal characteristics of the datasets, over time ####

## Spatial... 
tmp_spatial <- 
  dfs_bib_merged %>% 
  dplyr::group_by(Year_5yr, Spatial_scale, Megafauna_group) %>% 
  dplyr::summarise(n = n()) %>% 
  dplyr::filter(! is.na(Spatial_scale)) %>% 
  dplyr::filter(! is.na(Year_5yr)) %>% 
  dplyr::mutate(Spatial_scale = factor(Spatial_scale,
                                       levels = c("Local", "National", 
                                                  "Regional", "Global")))
plot_spatial <- 
  ggplot(data = tmp_spatial,
         aes(y = n, x = Year_5yr)) + 
  geom_bar(aes(fill = Spatial_scale),
           position = "stack", stat = "identity") +
  scale_fill_viridis_d(option = "inferno", name = "") +
  facet_wrap(~ Megafauna_group, nrow = 3, scales = "free_y") +
  xlab("") + ylab("Number of publications") + 
  theme_bw() +
  theme(axis.text = element_text(size = 9.5),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title = element_text(size = 9.5, face = "bold"),
        strip.text = element_text(size = 9.5, face = "bold"),
        legend.position = c(0.2, 0.87),
        legend.title = element_blank())

## Temporal...
tmp_temporal <- 
  dfs_bib_merged %>% 
  dplyr::group_by(Year_5yr, Time_scale, Megafauna_group) %>% 
  dplyr::summarise(n = n()) %>% 
  dplyr::filter(! is.na(Time_scale)) %>% 
  dplyr::filter(! is.na(Year_5yr)) %>% 
  dplyr::mutate(Time_scale = factor(Time_scale,
                                    levels = c("Short-term", 
                                               "Mid-term", 
                                               "Long-term")))

plot_temporal <- 
  ggplot(data = tmp_temporal,
         aes(y = n, x = Year_5yr)) + 
  geom_bar(aes(fill = Time_scale),
           position = "stack", stat = "identity") +
  scale_fill_viridis_d(option = "rocket", name = "") +
  facet_wrap(~ Megafauna_group, nrow = 3, scales = "free_y") +
  xlab("") + ylab("") + 
  theme_bw() +
  theme(axis.text = element_text(size = 9.5),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.text = element_text(size = 9.5, face = "bold"),
        legend.position = c(0.2, 0.89),
        legend.title = element_blank())

## Patchwork and save

datasets_spatiotemporal_characteristics <-
  plot_spatial + plot_temporal

ggsave(datasets_spatiotemporal_characteristics,
       filename = "./results-paper/spatiotemporal-scales-datasets-5yr-stack_Megafauna.pdf",
       height = 16, width = 26, units = "cm", dpi = 200)

rm(tmp_spatial, tmp_temporal,
   plot_spatial, plot_temporal, datasets_spatiotemporal_characteristics)

## [OK] How: sampling methods ####

# facet_turtles -- Species
# facet_seabirds -- Order
# facet_mammals -- Family

for (df in 1:length(dfs_spp_list)) {
  
  ## Get data.frame name
  df_name <- names(dfs_spp_list)[df]
  
  ## Get data according to data.frame name
  df <- dfs_spp_list[[df_name]]
  
  if(df_name == "spp_turtles"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      #dplyr::filter(! Coord_source == "NA") %>% 
      
      # Remove records without Species ID
      dplyr::filter(! is.na(Species)) %>% 
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Species, Data_type) %>% 
      dplyr::summarise(n = n())
    
    plot <- 
      ggplot(data = tmp,
             aes(y = n, x = Data_type)) + 
      geom_bar(stat = "identity", 
               fill = "lightblue", color = "black", width = 0.7) +
      xlab("") + ylab("Number of records") + 
      coord_flip() +
      facet_wrap(~ Species, ncol = length(unique(tmp$Species)),
                 scales = "free_x") +
      theme_bw() +
      theme(axis.title = element_text(size = 7, face = "bold"),
            axis.text = element_text(size = 7),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 6.5, face = "italic"))
    
    ggsave(plot, 
           filename = paste0("./results-paper/barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 22, units = "cm", dpi = 200)
  }
  
  if(df_name == "spp_seabirds"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      #dplyr::filter(! Coord_source == "NA") %>% 
      
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Order, Data_type) %>% 
      dplyr::summarise(n = n())
    
    plot <- 
      ggplot(data = tmp,
             aes(y = n, x = Data_type)) + 
      geom_bar(stat = "identity", 
               fill = "lightblue", color = "black", width = 0.7) +
      xlab("") + ylab("Number of records") + 
      coord_flip() +
      facet_wrap(~ Order, ncol = length(unique(tmp$Order)),
                 scales = "free_x") +
      theme_bw() +
      theme(axis.title = element_text(size = 7, face = "bold"),
            axis.text = element_text(size = 7),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 6.5))
    
    ggsave(plot, 
           filename = paste0("./results-paper/barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 22, units = "cm", dpi = 200)
  }
  
  if(df_name == "spp_mammals"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      # dplyr::filter(! Coord_source == "NA") %>% 
      
      # Fix a wrong data entry ("Fishery" should be "Fisheries_Fishing")
      dplyr::mutate(Data_type = gsub(pattern = "Fishery", replacement = "Fisheries_Fishing", x = Data_type)) %>% 
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Family, Data_type) %>% 
      dplyr::summarise(n = n()) %>% 
      # Remove *one* record wrongly assigned as 'Extraction' ('Extraction | Stranding')
      dplyr::filter(! Data_type == "Extraction")
    
    plot <- 
      ggplot(data = tmp,
             aes(y = n, x = Data_type)) + 
      geom_bar(stat = "identity", 
               fill = "lightblue", color = "black", width = 0.7) +
      xlab("") + ylab("Number of records") + 
      coord_flip() +
      facet_wrap(~ Family, ncol = length(unique(tmp$Family)),
                 scales = "free_x") +
      theme_bw() +
      theme(axis.title = element_text(size = 7, face = "bold"),
            axis.text = element_text(size = 7),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 6.5))
    
    ggsave(plot, 
           filename = paste0("./results-paper/barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 35, units = "cm", dpi = 200)
  }
  
  ## Clean environment
  rm(df, df_name, tmp, plot)
}

## [Not used] How: sampling methods (mirrored barplots) ####

# facet_turtles -- Species
# facet_seabirds -- Order
# facet_mammals -- Family

for (df in 1:length(dfs_spp_list)) {
  
  ## Get data.frame name
  df_name <- names(dfs_spp_list)[df]
  
  ## Get data according to data.frame name
  df <- dfs_spp_list[[df_name]]
  
  if(df_name == "spp_turtles"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      #dplyr::filter(! Coord_source == "NA") %>% 
      
      # Remove records without Species ID
      dplyr::filter(! is.na(Species)) %>% 
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Species, Data_type) %>% 
      dplyr::summarise(n = n())
    
    tmp2 <- 
      tmp %>% 
      dplyr::mutate(n2 = n*-1, .after = n) %>% 
      dplyr::mutate(n2 = case_when(
        Data_type == "Sighting" ~ NA,
        Data_type == "Stranding" ~ NA,
        .default = n2)) %>% 
      tidyr::pivot_longer(cols = c("n", "n2"),
                          names_to = "with_without",
                          values_to = "n") %>% 
      dplyr::filter(! is.na(n)) %>% 
      dplyr::filter(! is.na(Data_type))
    
    plot <- 
      ggplot(data = tmp2,
             aes(y = n, x = Data_type, fill = with_without)) + 
      geom_bar(stat = "identity",
               color = "black", width = 0.5) +
      xlab("") + ylab("Number of records") + 
      scale_fill_manual(values = c("lightblue", "lightcoral")) + 
      coord_flip() +
      facet_wrap(~ Species, ncol = length(unique(tmp$Species)),
                 scales = "free_x") +
      geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.5, colour = "grey30") +
      theme_bw() +
      theme(axis.title = element_text(size = 6, face = "bold"),
            axis.text = element_text(size = 6),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 5.5, face = "italic"),
            legend.position = "none")
    
    ggsave(plot, 
           filename = paste0("./results-paper/mirrored-barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 22, units = "cm", dpi = 200)
  }
  
  if(df_name == "spp_seabirds"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      #dplyr::filter(! Coord_source == "NA") %>% 
      
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Order, Data_type) %>% 
      dplyr::summarise(n = n())
    
    tmp2 <- 
      tmp %>% 
      dplyr::mutate(n2 = n*-1, .after = n) %>% 
      dplyr::mutate(n2 = case_when(
        Data_type == "Sighting" ~ NA,
        Data_type == "Stranding" ~ NA,
        .default = n2)) %>% 
      tidyr::pivot_longer(cols = c("n", "n2"),
                          names_to = "with_without",
                          values_to = "n") %>% 
      dplyr::filter(! is.na(n)) %>% 
      dplyr::filter(! is.na(Data_type))
    
    plot <- 
      ggplot(data = tmp2,
             aes(y = n, x = Data_type, fill = with_without)) + 
      geom_bar(stat = "identity",
               color = "black", width = 0.5) +
      xlab("") + ylab("Number of records") + 
      scale_fill_manual(values = c("lightblue", "lightcoral")) + 
      coord_flip() +
      facet_wrap(~ Order, ncol = length(unique(tmp$Order)),
                 scales = "free_x") +
      geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.5, colour = "grey30") +
      theme_bw() +
      theme(axis.title = element_text(size = 6, face = "bold"),
            axis.text = element_text(size = 6),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 5.5),
            legend.position = "none")
    
    ggsave(plot, 
           filename = paste0("./results-paper/mirrored-barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 22, units = "cm", dpi = 200)
  }
  
  if(df_name == "spp_mammals"){
    tmp <- 
      df %>%
      
      # Remove records without any (geospatial) 'source' (hence, missing location...)
      # dplyr::filter(! Coord_source == "NA") %>% 
      
      # Fix a wrong data entry ("Fishery" should be "Fisheries_Fishing")
      dplyr::mutate(Data_type = gsub(pattern = "Fishery", replacement = "Fisheries_Fishing", x = Data_type)) %>% 
      # Split 'Data_type' 
      tidyr::separate_rows(Data_type, sep = " \\| ") %>% 
      dplyr::group_by(Family, Data_type) %>% 
      dplyr::summarise(n = n()) %>% 
      # Remove *one* record wrongly assigned as 'Extraction' ('Extraction | Stranding')
      dplyr::filter(! Data_type == "Extraction")
    
    tmp2 <- 
      tmp %>% 
      dplyr::mutate(n2 = n*-1, .after = n) %>% 
      dplyr::mutate(n2 = case_when(
        Data_type == "Sighting" ~ NA,
        Data_type == "Stranding" ~ NA,
        .default = n2)) %>% 
      tidyr::pivot_longer(cols = c("n", "n2"),
                          names_to = "with_without",
                          values_to = "n") %>% 
      dplyr::filter(! is.na(n)) %>% 
      dplyr::filter(! is.na(Data_type))
    
    plot <- 
      ggplot(data = tmp2,
             aes(y = n, x = Data_type, fill = with_without)) + 
      geom_bar(stat = "identity",
               color = "black", width = 0.5) +
      xlab("") + ylab("Number of records") + 
      scale_fill_manual(values = c("lightblue", "lightcoral")) + 
      coord_flip() +
      facet_wrap(~ Family, ncol = length(unique(tmp$Family)),
                 scales = "free_x") +
      geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.5, colour = "grey30") +
      theme_bw() +
      theme(axis.title = element_text(size = 6, face = "bold"),
            axis.text = element_text(size = 6),
            axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
            strip.text = element_text(size = 5.5),
            legend.position = "none")
    
    ggsave(plot, 
           filename = paste0("./results-paper/mirrored-barplot-data-type_", 
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 13, width = 35, units = "cm", dpi = 200)
  }
  
  ## Clean environment
  rm(df, df_name, tmp, tmp2, plot)
}

## [CHECK] Refs that contributed the most for spatialised records #### 

### --> Importance of open-access data

head(dplyr::arrange(plyr::count(df_turtles_spp[df_turtles_spp$Coord_source=="Author", ]$Citation), dplyr::desc(freq)), n = 15)
head(dplyr::arrange(plyr::count(df_birds_spp[df_birds_spp$Coord_source=="Author", ]$Citation), dplyr::desc(freq)), n = 15)
head(dplyr::arrange(plyr::count(df_mammals_spp[df_mammals_spp$Coord_source=="Author", ]$Citation), dplyr::desc(freq)), n = 15)

# Biodiversity ####

# ---
# ---- Spatio-temporal patterns of biodiversity
# ---

## [OK] Number of occurrences, by species and Ecoregion ####

tmp <- 
  dfs_spp_merged %>% 
  dplyr::group_by(Megafauna_group, Species, ECOREGION) %>% 
  dplyr::summarise(n = n()) %>% 
  dplyr::filter(!is.na(Species)) %>% 
  dplyr::filter(!is.na(ECOREGION)) %>% 
  tidyr::pivot_wider(id_cols = c(Megafauna_group, Species), 
                     names_from = ECOREGION, 
                     values_from = n, 
                     values_fill = 0)

write.csv(tmp,
          file = "./results-paper/list-of-spp_n-occurrences-by-ecoregion.csv",
          row.names = FALSE)

rm(tmp)

## [OK] Where: Number of records and species, by Ecoregion ####

# --- See code section "Where: Number of studies [+ no. records and species], by Ecoregion" (above)

## [OK] When-Where: Species richness by Ecoregion and Season ####

tmp <- dfs_spp_merged

tmp$Period <- gsub(x = tmp$Period,
                   pattern = " ", replacement = "")
# unique(tmp$Period)

tmp$Period <- gsub(x = tmp$Period,
                   pattern = "1", replacement = "Summer")
tmp$Period <- gsub(x = tmp$Period,
                   pattern = "2", replacement = "Autumn")
tmp$Period <- gsub(x = tmp$Period,
                   pattern = "3", replacement = "Winter")
tmp$Period <- gsub(x = tmp$Period,
                   pattern = "4", replacement = "Spring")
tmp$Period <- gsub(x = tmp$Period,
                   pattern = "All", replacement = "Summer|Autumn|Winter|Spring")
# unique(tmp$Period)

tmp <- 
  tmp %>% 
  # Split Periods
  tidyr::separate_longer_delim(Period, delim = "|") %>% 
  # Make sure to remove NAs
  dplyr::filter(! is.na(Period)) %>% 
  dplyr::filter(! is.na(ECOREGION)) %>% 
  dplyr::filter(! is.na(Species)) %>% 
  # Group-by and summarise
  dplyr::group_by(Megafauna_group, ECOREGION, Period) %>% 
  dplyr::summarise(n = n_distinct(Species), .groups = "drop") %>% 
  # Reorder Period as factor
  dplyr::mutate(Period = factor(Period,
                                levels = c("Summer", "Autumn", "Winter", "Spring")))

# To make sure colours align with others/among viz, 
# explicitly name each Ecoregion-color combination
ecoregion_cols <- c("Amazonia"= "#3283FE", 
                    "Northeastern Brazil" = "#FEAF16",
                    "Fernando de Noronha and Atoll das Rocas" = "#B00068",
                    "São Pedro and São Paulo Islands" = "#1CFFCE",
                    "Eastern Brazil" = "#90AD1C",
                    "Trindade and Martin Vaz Islands" = "#2ED9FF",
                    "Southeastern Brazil" = "#DEA0FD",
                    "Rio Grande" = "#AA0DFE",
                    "North Oceanic" = "#F8A19F",
                    "Southeastern Oceanic" = "#325A9B",
                    "South Oceanic" = "#C4451C",
                    "Rio Grande Rise" = "#1C8356")

# Plot
plot <- 
  ggplot(tmp, aes(x = n, y = forcats::fct_rev(ECOREGION), fill = ECOREGION)) +
  geom_bar(stat = "identity") + 
  scale_fill_manual(values = ecoregion_cols,
                     name = "", na.value = "#E4E1E3") +
  facet_grid(Period ~ Megafauna_group,
             scales = "free_x") +
  xlab("Species richness") + ylab("") +
  theme_bw() + 
  theme(axis.text = element_text(size = 7.5),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        axis.title.x = element_text(size = 7.5, face = "bold"),
        strip.text = element_text(size = 7.5, face = "bold"),
        legend.position = "none")

ggsave(plot, 
       filename = "./results-paper/species-richnes-by-season-and-Ecoregion_Megafauna.pdf",
       height = 16, width = 22, units = "cm", dpi = 200)

rm(tmp, plot, ecoregion_cols)

## [OK] Diversity curves, by Ecoregion ####

diversity_curves_plots <- list()

for (df in 1:length(dfs_spp_list)) {
  
  ## Get data.frame name
  df_name <- names(dfs_spp_list)[df]
  
  ## Get data according to data.frame name
  df <- dfs_spp_list[[df_name]]
  
  tmp <- 
    df %>% 
    # Remove missing species ID, and records without ECOREGION
    dplyr::filter(! is.na(Species)) %>% 
    dplyr::filter(! is.na(ECOREGION)) %>% 
    # Get species occurrences
    dplyr::group_by(ECOREGION, Number, Species) %>% 
    dplyr::summarise(species_occurrence = n(), .groups = "drop") %>% 
    # Transform occurrences larger than 1 to 1
    dplyr::mutate(species_occurrence = ifelse(species_occurrence >= 1, 
                                              yes = 1, no = 0)) %>% 
    # Pivot wider species
    tidyr::pivot_wider(id_cols = c(ECOREGION, Number),
                       names_from = Species,
                       values_from = species_occurrence,
                       values_fill = 0) %>% 
    # Remove 'Number' to create the iNEXT matrix (next step, below)
    dplyr::select(- Number)
  
  if(df_name == "spp_turtles"){
    tmp <- 
      tmp %>% 
      dplyr::select(- Hybrid)
  }
  
  if(df_name == "spp_seabirds"){
    tmp <- 
      tmp %>% 
      dplyr::filter(! ECOREGION == "North Oceanic")
  }
  
  if(df_name == "spp_mammals"){
    tmp <- 
      tmp %>% 
      dplyr::filter(! ECOREGION == "North Oceanic") %>% 
      dplyr::filter(! ECOREGION == "South Oceanic")
  }
  
  lvls <- unique(tmp$ECOREGION)
  
  # Store data here
  inext_list <- list()
  
  for (lvl in lvls) {
    name <- as.character(lvl)
    inext_list[[name]] <- data.frame(t(tmp[tmp$ECOREGION == lvl, 
                                           2:ncol(tmp)]))
    rm("name", "lvl")
  }
  
  if(df_name == "spp_turtles") {
    inext_obj <- 
      iNEXT::iNEXT(inext_list, q = 0, datatype = "incidence_raw", endpoint = 200)
  }
  
  if(df_name == "spp_seabirds") {
    inext_obj <- 
      iNEXT::iNEXT(inext_list, q = 0, datatype = "incidence_raw", endpoint = 250)
  }
  
  if(df_name == "spp_mammals") {
    inext_obj <- 
      iNEXT::iNEXT(inext_list, q = 0, datatype = "incidence_raw", endpoint = 500)
  }
  
  ## To make sure colours align with others/among viz, 
  ## explicitly name each Ecoregion-color combination
  ecoregion_cols <- c("Amazonia"= "#3283FE", 
                      "Northeastern Brazil" = "#FEAF16",
                      "Fernando de Noronha and Atoll das Rocas" = "#B00068",
                      "São Pedro and São Paulo Islands" = "#1CFFCE",
                      "Eastern Brazil" = "#90AD1C",
                      "Trindade and Martin Vaz Islands" = "#2ED9FF",
                      "Southeastern Brazil" = "#DEA0FD",
                      "Rio Grande" = "#AA0DFE",
                      "North Oceanic" = "#F8A19F",
                      "Southeastern Oceanic" = "#325A9B",
                      "South Oceanic" = "#C4451C",
                      "Rio Grande Rise" = "#1C8356")
  
  if(df_name == "spp_turtles" | df_name == "spp_mammals") {
    sample_size_based <- 
      iNEXT::ggiNEXT(inext_obj, type = 1, se = FALSE) +
      scale_color_manual(values = ecoregion_cols,
                         name = "", na.value = "#E4E1E3",
                         breaks = lvls) +
      # scale_fill_manual(values = ecoregion_cols,
      #                   name = "", na.value = "#E4E1E3",
      #                   breaks = lvls) +
      scale_shape_manual(values = rep(20, times = length(lvls))) +
      xlab("Number of publications") + ylab("Species richness") +
      theme_bw() +
      theme(legend.position = "none")
  } else {
    sample_size_based <- 
    iNEXT::ggiNEXT(inext_obj, type = 1, se = FALSE) +
    scale_color_manual(values = ecoregion_cols,
                       name = "", na.value = "#E4E1E3",
                       breaks = lvls) +
    # scale_fill_manual(values = ecoregion_cols,
    #                   name = "", na.value = "#E4E1E3",
    #                   breaks = lvls) +
    scale_shape_manual(values = rep(20, times = length(lvls))) +
    xlab("Number of publications") + ylab("Species richness") +
    theme_bw() +
    theme(legend.position = "right",
          legend.text = element_text(size = 7)) +
    guides(color = guide_legend(ncol = 1),
           fill = "none",
           shape = "none")
  }
  
  coverage_based <- 
    iNEXT::ggiNEXT(inext_obj, type = 3, se = FALSE) +
    scale_color_manual(values = ecoregion_cols,
                       name = "", na.value = "#E4E1E3",
                       breaks = lvls) +
    scale_fill_manual(values = ecoregion_cols,
                      name = "", na.value = "#E4E1E3",
                      breaks = lvls) +
    scale_shape_manual(values = rep(20, times = length(lvls))) +
    ylab("Species richness") +
    theme_bw() +
    theme(legend.position = "none")
  
  diversity_curves <- sample_size_based / coverage_based
  
  # ggsave(diversity_curves, 
  #        filename = paste0("./results-paper/diversity-curves-by-Ecoregion_", 
  #                          gsub(pattern = "spp_", replacement = "", x = df_name),
  #                          ".pdf"),
  #        height = 20, width = 16, units = "cm", dpi = 200)
  
  diversity_curves_plots[[df_name]] <- diversity_curves
  
  rm(df_name, df, tmp, 
     lvls, inext_list, inext_obj, 
     sample_size_based, coverage_based, diversity_curves,
     ecoregion_cols)
}

divcurves_patchwork <-
  (diversity_curves_plots[[1]] | 
  diversity_curves_plots[[2]] | 
  diversity_curves_plots[[3]]) + 
  patchwork::plot_annotation(tag_levels = "A") + 
  patchwork::plot_layout(guides = "collect")

ggsave(divcurves_patchwork,
       filename = paste0("./results-paper/diversity-curves-by-Ecoregion_Megafauna.pdf"),
       height = 16, width = 30, units = "cm", dpi = 200)

rm(diversity_curves_plots, divcurves_patchwork)

## [OK] Most studied species, overall + over time ####

## top-5 all-times, by group
for (df in 1:length(dfs_spp_list)) {
  
  ## Get data.frame name
  df_name <- names(dfs_spp_list)[df]
  
  ## Get data according to data.frame name
  df <- dfs_spp_list[[df_name]]
  
  df %>% 
    dplyr::distinct(Number, Species, .keep_all = TRUE) %>% 
    dplyr::group_by(Species) %>% 
    dplyr::summarise(n = n()) %>% 
    dplyr::arrange(desc(n)) %>% 
    head(5) %>% 
    print()
  
  rm(df, df_name)
}

# Top-20, over time

tile_plots <- list()

for (df in 1:length(dfs_spp_list)) {
  
  ## Get data.frame name
  df_name <- names(dfs_spp_list)[df]
  
  ## Get data according to data.frame name
  df <- dfs_spp_list[[df_name]]
  
  top20_alltimes <- 
    df %>% 
    dplyr::distinct(Number, Species, .keep_all = TRUE) %>% 
    dplyr::mutate(Publication_date = 
                    as.numeric(stringr::str_sub(Citation, start= -4)),
                  .after = Citation) %>% 
    dplyr::filter(! is.na(Species)) %>% 
    dplyr::group_by(Species) %>% 
    dplyr::summarise(n = n()) %>% 
    dplyr::arrange(desc(n)) %>% 
    head(20) %>% 
    dplyr::pull(Species)
  
  tmp <- 
    df %>% 
    dplyr::distinct(Number, Species, .keep_all = TRUE) %>% 
    dplyr::mutate(Publication_date = 
                    as.numeric(stringr::str_sub(Citation, start= -4)),
                  .after = Citation) %>% 
    dplyr::mutate(Year_5yr = case_when(
      Publication_date >= 1951 & Publication_date <= 1955 ~ "1951-1955",
      Publication_date >= 1956 & Publication_date <= 1960 ~ "1956-1960",
      Publication_date >= 1961 & Publication_date <= 1965 ~ "1961-1965",
      Publication_date >= 1966 & Publication_date <= 1970 ~ "1966-1970",
      Publication_date >= 1971 & Publication_date <= 1975 ~ "1971-1975",
      Publication_date >= 1976 & Publication_date <= 1980 ~ "1976-1980",
      Publication_date >= 1981 & Publication_date <= 1985 ~ "1981-1985",
      Publication_date >= 1986 & Publication_date <= 1990 ~ "1986-1990",
      Publication_date >= 1991 & Publication_date <= 1995 ~ "1991-1995",
      Publication_date >= 1996 & Publication_date <= 2000 ~ "1996-2000",
      Publication_date >= 2001 & Publication_date <= 2005 ~ "2001-2005",
      Publication_date >= 2006 & Publication_date <= 2010 ~ "2006-2010",
      Publication_date >= 2011 & Publication_date <= 2015 ~ "2011-2015",
      Publication_date >= 2016 & Publication_date <= 2020 ~ "2016-2020",
      Publication_date >= 2021 & Publication_date <= 2025 ~ "2021-2025*"),
      .after = Publication_date
    ) %>%
    dplyr::filter(! is.na(Species)) %>% 
    dplyr::filter(! is.na(Year_5yr)) %>% 
    dplyr::group_by(Species, Year_5yr) %>% 
    dplyr::summarise(n = n()) %>% 
    dplyr::filter(Species %in% top20_alltimes) %>% 
    dplyr::mutate(Species_ordered = factor(Species, 
                                           levels = rev(top20_alltimes)))
  
  plot <- 
    ggplot(data = tmp,
           aes(y = Species_ordered, x = Year_5yr, fill = n)) +
    geom_tile(color = "white") +
    scale_fill_viridis_c(name = "No. publications", option = "C") +
    xlab("") + ylab("") + 
    theme_bw() + 
    theme(axis.text = element_text(size = 8),
          axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
          axis.text.y = element_text(face = "italic"))
  
  if(df_name == "spp_turtles"){
    ggsave(plot,
           filename = paste0("./results-paper/species-most-studied-20top-by-5yr_",
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 7, width = 16, units = "cm", dpi = 200)
  }

  if(df_name == "spp_seabirds" | df_name == "spp_mammals"){
    ggsave(plot,
           filename = paste0("./results-paper/species-most-studied-20top-by-5yr_",
                             gsub(pattern = "spp_", replacement = "", x = df_name),
                             ".pdf"),
           height = 16, width = 16, units = "cm", dpi = 200)
  }
  
  tile_plots[[df_name]] <- 
    (plot + 
       theme(legend.position = "bottom", 
             legend.title = element_blank()))
  
  ## Clean environment
  rm(df, df_name, top20_alltimes, tmp, plot)
}

### {patchwork} them
layout <- "
AAABBBCCC#
AAABBBCCC#
###BBBCCC#
###BBBCCC#
"

most_studied_spp <- 
  (tile_plots[["spp_turtles"]] +
   tile_plots[["spp_seabirds"]] +
   tile_plots[["spp_mammals"]]) +
  patchwork::plot_annotation(tag_levels = "A") +
  patchwork::plot_layout(design = layout)

ggsave(most_studied_spp,
       filename = "./results-paper/species-most-studied-20top-by-5yr_Megafauna.pdf",
       height = 16, width = 33, units = "cm", dpi = 200)

rm(layout,
   most_studied_spp,
   tile_plots)

# Anthropic impacts ####

# ---
# ---- Patterns of reported Anthropic impacts
# ---

## Base data.frame for the three subsequent plots ####

tmp <- 
  dfs_bib_merged_MEOW %>% 
  dplyr::select(Number, ECOREGION, Year_5yr, Megafauna_group, Anthropogenic_threats) %>% 
  tidyr::separate_rows(Anthropogenic_threats, sep = " \\| ") %>% 
  dplyr::filter(! is.na(Anthropogenic_threats)) %>% 
  dplyr::filter(! is.na(ECOREGION))

tmp <- 
  cbind(
    tmp,
    stringr::str_extract_all(string = tmp$Anthropogenic_threats, 
                             pattern = "[^_]+", 
                             simplify = T)) %>% 
  # Fix cols names
  dplyr::rename(Main_threat = `...6`,
                Sub_threat = `...7`,
                Subsub_threat = `...8`) %>% 
  # Specify missing string as 'NA'
  dplyr::mutate(Sub_threat = ifelse(Sub_threat == "", 
                                    yes = NA, no = Sub_threat),
                Subsub_threat = ifelse(Subsub_threat == "", 
                                       yes = NA, no = Subsub_threat))

## [OK] Number of reported impacts for each group ####

# Bar plot for each tetrapod group (top panel)

tmp_bar <- 
  tmp %>% 
  dplyr::filter(! Main_threat == "Y") %>% 
  dplyr::filter(! Main_threat == "N") %>% 
  dplyr::group_by(Megafauna_group, Main_threat) %>% 
  summarise(n = n())

plot_bar <- 
  ggplot(data = tmp_bar,
         aes(x = n, y = forcats::fct_reorder(.f = Main_threat, .x = n), 
             fill = Megafauna_group)) +
  geom_bar(stat = "identity") + 
  scale_fill_manual(values = c("Sea turtles" = "#30123B",
                               "Seabirds" = "#A2FC3C",
                               "Marine mammals" = "#7A0403")) +
  facet_wrap(~ Megafauna_group, ncol = 3, scales = "free_x") + 
  xlab("Number of publications") + ylab("") +
  theme_bw() +
  theme(legend.position = "none",
        strip.text = element_text(size = 6.5, face = "bold"),
        axis.text = element_text(size = 6.5),
        axis.title = element_text(size = 6.5))

## [OK] Temporal line plot of the top-5 (overall) for each tetrapod group (mid panel) ####

tmp_time <- 
  tmp %>% 
  dplyr::filter(! Main_threat == "Y") %>% 
  dplyr::filter(! Main_threat == "N") %>% 
  dplyr::group_by(Megafauna_group, Year_5yr, Main_threat) %>% 
  summarise(n = n()) %>% 
  ## 5-top threats (overall)
  dplyr::filter(Main_threat %in% c("Fisheries", "Pollution",
                                   "Animal disturbance", "Habitat disturbance",
                                   "Climate change"))

plot_lines <- 
  ggplot(data = tmp_time,
         aes(y = n, x = Year_5yr, 
             color = Megafauna_group, group = Megafauna_group)) + 
  geom_line() + 
  geom_point() + 
  scale_color_manual(values = c("Sea turtles" = "#30123B",
                                "Seabirds" = "#A2FC3C",
                                "Marine mammals" = "#7A0403")) +
  facet_wrap(~ Main_threat, nrow = 5, scales = "free_y") + 
  xlab("") + ylab("Number of publications") +
  theme_bw() + 
  theme(legend.position = "none",
        strip.text = element_text(size = 6.5, face = "bold"),
        axis.text = element_text(size = 6.5),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title = element_text(size = 6.5))

## [OK] Map, donut 'top5 + others' (bottom panel) ####

tmp_donut <- 
  tmp %>% 
  ## Classify 'Others' based on the top-5 Main_threats for each group
  dplyr::mutate(threat = case_when(
    Megafauna_group == "Sea turtles" & 
      ! Main_threat %in% c("Fisheries", "Pollution",
                         "Animal disturbance", "Habitat disturbance",
                         "Climate change") ~ "Other",
    Megafauna_group == "Seabirds" & 
      ! Main_threat %in% c("Fisheries", "Pollution",
                           "Animal disturbance", "Habitat disturbance",
                           "Climate change") ~ "Other",
    Megafauna_group == "Marine mammals" & 
      ! Main_threat %in% c("Fisheries", "Pollution",
                           "Animal disturbance", "Habitat disturbance",
                           "Invasive species") ~ "Other",
    .default = as.character(Main_threat)
  ), .after = Anthropogenic_threats) %>% 
  ## Remove 'Y' and 'N'
  dplyr::filter(! Main_threat == "N") %>% 
  dplyr::filter(! Main_threat == "Y") %>% 
  dplyr::group_by(ECOREGION, Megafauna_group, threat) %>% 
  dplyr::summarise(n = n(), .groups = "drop")

## Get centroids for each ECOREGION 

# Turn off spherical geometry
sf::sf_use_s2(FALSE)

# Get centroids
centroid_ecoregion <-
  sf_meow %>% 
  dplyr::mutate(centroid_geom = sf::st_centroid(geom)) %>% 
  dplyr::select(ECOREGION, centroid_geom)

# Turn spherical geometry back on, as the default, just in case
sf::sf_use_s2(TRUE) 

# plot(sf_meow$geom)
# plot(centroid_ecoregion$centroid_geom, col = 'red', add = T)

## Merge tmp_donut + centroids_ecoregion
tmp_donut <-
  left_join(tmp_donut, centroid_ecoregion, by = "ECOREGION") %>% 
  sf::st_drop_geometry() %>% 
  dplyr::select(- geom)

tmp_donut$x0 <- as.numeric(sf::st_coordinates(tmp_donut$centroid_geom)[, 1])
tmp_donut$y0 <- as.numeric(sf::st_coordinates(tmp_donut$centroid_geom)[, 2])

tmp_donut <-
  tmp_donut %>% 
  dplyr::group_by(ECOREGION, Megafauna_group) %>% 
  dplyr::mutate(
    total = sum(n),
    proportion = n / total,
    angle = 2 * pi * cumsum(proportion),   # accumulated angle 
    start = lag(angle, default = 0),       # initial angle from each slice
    end = angle,
    mid = (start + end) / 2
  )

plot_donut <- 
  ggplot() + 
  geom_sf(data = sf_world, fill = "grey85", colour = "grey70") +
  geom_sf(data = sf_brazil, fill = "grey65", colour = "grey30") +
  geom_sf(data = sf_meow, color = "black", fill = NA) + 
  # Donut plot
  ggforce::geom_arc_bar(
    data = tmp_donut,
    aes(x0 = x0, y0 = y0, 
        r0 = 0.6, r = 2.2, # donut size
        start = start, end = end,
        fill = threat),
    color = "black", linewidth = 0.2) +
  coord_sf(xlim = c(-60, -20), ylim = c(-37, 7)) +
  scale_fill_manual( 
    # scales::show_col(c(grDevices::hcl.colors(n = 6, "Spectral"), "grey"))
    values = c("Fisheries" = "#A71B4B",
               "Pollution" = "#BAEEAE",
               "Animal disturbance" = "#00B1B5",
               "Habitat disturbance" = "#584B9F",
               "Invasive species" = "#FCDE85",
               "Climate change" = "#ED820A",
               "Other" = "grey"), name = "") +
  facet_wrap(~ Megafauna_group, ncol = 3) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.title = element_blank(),
    legend.position = c(0.5, -0.3), #"bottom",
    legend.direction = "horizontal",
    legend.text = element_text(size = 5.5),
    legend.key.size = unit(0.25, "cm"),
    axis.title = element_blank(),
    axis.text = element_text(size = 5.5),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    strip.text = element_text(size = 6.5, face = "bold")
  ) + 
  guides(fill = guide_legend(nrow = 1))

### {patchwork} them ####

layout <- "
AAAACCC#
BBBBCCC#
BBBBCCC#
BBBBCCC#
"

threats_plot <-
  (plot_bar /
     (patchwork::free(plot_donut))) +
  patchwork::free(plot_lines) +
  patchwork::plot_annotation(tag_levels = 'A') +
  patchwork::plot_layout(design = layout)

# ggsave(threats_plot,
#        filename = "./results-paper/reported-threats_Megafauna.pdf",
#        height = 16, width = 22, units = "cm", dpi = 200)

ggsave(threats_plot,
       filename = "./results-paper/reported-threats_Megafauna.png",
       height = 16, width = 22, units = "cm", dpi = 200)

rm(plot_bar, plot_donut, plot_lines, threats_plot)

## [OK] Sub-categories for 'Fisheries' and 'Pollution' ####

## Note - ignore records without a 'sub*' category

# With 'sub' but no 'subsub' category
tmp1 <- 
  tmp %>% 
  dplyr::filter(Main_threat %in% c("Fisheries", "Pollution", "Animal disturbance")) %>% 
  dplyr::filter(! is.na(Sub_threat)) %>% 
  dplyr::filter(is.na(Subsub_threat)) %>% 
  dplyr::mutate(sub_subsub = Sub_threat)

# With 'sub' and 'subsub' categories
tmp2 <- 
  tmp %>% 
  dplyr::filter(Main_threat %in% c("Fisheries", "Pollution", "Animal disturbance")) %>% 
  dplyr::filter(! is.na(Sub_threat)) %>% 
  dplyr::filter(! is.na(Subsub_threat)) %>% 
  dplyr::mutate(sub_subsub = paste0(Sub_threat, " - ", Subsub_threat))

tmpX <- 
  # Merge both 'tmp' objs
  rbind(tmp1, tmp2) %>% 
  # Summarise data for plot
  dplyr::group_by(Megafauna_group, Main_threat, sub_subsub) %>% 
  dplyr::summarise(n = n_distinct(Number)) %>% 
  dplyr::mutate(fct_sub_subsub = forcats::fct_reorder2(.f = sub_subsub,
                                                       .x = Main_threat,
                                                       .y = n))

# unique(tmpX$sub_subsub[tmpX$Main_threat == "Animal disturbance"]) # 3
# unique(tmpX$sub_subsub[tmpX$Main_threat == "Fisheries"]) # 4
# unique(tmpX$sub_subsub[tmpX$Main_threat == "Pollution"]) # 12

# scales::show_col(c(hcl.colors(3, "Greens2"), 
#                    hcl.colors(4, "Dark3"),
#                    hcl.colors(12, "Batlow")))

plot_bar_subsub <- 
  ggplot(data = tmpX,
         aes(x = n, y = forcats::fct_rev(fct_sub_subsub), fill = fct_sub_subsub)) +
  geom_bar(stat = "identity", width = 0.7,
           color = "black", linewidth = 0.1) + 
  scale_fill_manual(values = c(hcl.colors(3, "Greens2"), 
                               hcl.colors(4, "Dark3"),
                               hcl.colors(12, "Batlow"))) +
  facet_grid(Main_threat ~ Megafauna_group, scales = "free", space = "free_y") + 
  xlab("Number of publications") + ylab("") +
  theme_bw() +
  theme(legend.position = "none",
        strip.text = element_text(size = 6.5, face = "bold"),
        axis.text = element_text(size = 6.5),
        axis.title = element_text(size = 6.5))

ggsave(plot_bar_subsub,
       filename = "./results-paper/barplot-subthreats-Megafauna.pdf",
       height = 17, width = 16, units = "cm", dpi = 200)

rm(tmp1, tmp2, tmpX,
   plot_bar_subsub)

## [OK] Check how many studies actually 'investigated' the impacts ####

reported_investigated_impacts <- 
  cbind(
  
  ## Get the number of studies that *Reported* impacts
  (tmp %>% # (Note 'tmp' is the object created at the beginning of this Section)
     dplyr::group_by(Megafauna_group) %>% 
     dplyr::summarise(reported_impacts = n_distinct(Number))),
  
  ## Get the number of studies that *Investigated* impacts
  (dfs_bib_merged %>% 
     ### --> First, a bit of wrangling to get all data sorted
     dplyr::select(Megafauna_group, Number, Primary_theme, Secondary_theme) %>% 
     # Merge Primary and Secondary cols into a single 'Theme' col
     dplyr::mutate(Theme = paste(as.character(Primary_theme), 
                                 as.character(Secondary_theme),
                                 sep = " | "), .after = Number) %>% 
     dplyr::select(- Primary_theme, - Secondary_theme) %>% 
     # Separate rows
     tidyr::separate_rows(Theme, sep = " \\| ") %>%
     # Assign true NA for "NA" - and filter these away
     dplyr::mutate(Theme = ifelse(Theme == "NA", yes = NA, no = Theme)) %>% 
     dplyr::filter(! is.na(Theme)) %>% 
     # Split Themes and nested categories
     tidyr::separate_wider_delim(col = Theme,
                                 names = c("Theme", "Theme_nested"),
                                 delim = "_", too_few = "align_start") %>%
     ### --> Then, filter only studies that *investigated* 'Anthropogenic impact'
     dplyr::filter(Theme == "Anthropogenic impact") %>% 
     ### --> Now, summarise the data to contrast with numbers above
     dplyr::group_by(Megafauna_group) %>% 
     dplyr::summarise(directly_investigated_impacts = n_distinct(Number)) %>% 
     dplyr::select(- Megafauna_group))
  )

reported_investigated_impacts <- 
  reported_investigated_impacts %>% 
  dplyr::mutate(percentage = round(directly_investigated_impacts/reported_impacts * 100,
                                   digits = 2))

write.csv(reported_investigated_impacts,
          file = "./results-paper/threats_reported-vs-investigated.csv",
          row.names = FALSE)

rm(reported_investigated_impacts)
rm(tmp)
