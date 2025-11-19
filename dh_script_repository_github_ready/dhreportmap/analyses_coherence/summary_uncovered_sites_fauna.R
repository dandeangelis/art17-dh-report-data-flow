library(sf)
library(dplyr)
library(writexl)

##### FAUNA TERRESTRE

# Define the directory
dir_path <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale/fauna"

# List all .gpkg files containing "Siti_scoperti" in the filename
gpkg_files <- list.files(dir_path, pattern = "Siti_scoperti.*\\.gpkg$", full.names = TRUE, recursive=T)

# Read all the files and bind them together
sf_list <- lapply(gpkg_files, st_read)
sf_combined <- do.call(rbind, sf_list)

# Summarize the number of polygons per code (SP_CODE or HAB_CODE) and per region (regione)
# Summarize the number of polygons and concatenate SITE_CODE
summary_table_faunaT <- sf_combined %>%
  distinct(regione, SPECIES_CODE, SPECIES_NAME, SPECIES_GROUP, SITE_CODE) %>%
  group_by(regione, SPECIES_CODE, SPECIES_NAME, SPECIES_GROUP) %>%
  summarise(
    n_polygons = n(),
    site_codes = paste(unique(SITE_CODE), collapse = ", "),
    .groups = "drop"
  ) %>% st_drop_geometry()


##### FLORA TERRESTRE

# Define the directory
dir_path <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale/flora"

# List all .gpkg files containing "Siti_scoperti" in the filename
gpkg_files <- list.files(dir_path, pattern = "Siti_scoperti.*\\.gpkg$", full.names = TRUE, recursive=T)

# Read all the files and bind them together
sf_list <- lapply(gpkg_files, st_read)
sf_combined <- do.call(rbind, sf_list)

# Summarize the number of polygons per code (SP_CODE or HAB_CODE) and per region (regione)
# Summarize the number of polygons and concatenate SITE_CODE
summary_table_floraT <- sf_combined %>%
  distinct(regione, SPECIES_CODE, SPECIES_NAME, SPECIES_GROUP, SITE_CODE) %>%
  group_by(regione, SPECIES_CODE, SPECIES_NAME, SPECIES_GROUP) %>%
  summarise(
    n_polygons = n(),
    site_codes = paste(unique(SITE_CODE), collapse = ", "),
    .groups = "drop"
  ) %>% st_drop_geometry()

siti_scoperti_specie <- rbind(summary_table_floraT,summary_table_faunaT)
names(siti_scoperti_specie) <- c("regione", "codice specie", "nome specie", "gruppo tax", "N Siti Scoperti", "Codici siti")

# Save the summary table as an Excel file
dir_path0 <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale"
excel_path <- file.path(dir_path0, "Siti_scoperti_specie_sintesi.xlsx")
write_xlsx(siti_scoperti_specie, excel_path)


# Identify duplicates
duplicates <- sf_combined %>%
  group_by(regione, SPECIES_CODE, SPECIES_NAME, SPECIES_GROUP, SITE_CODE) %>%
  filter(n() > 1)  # Keep only repeated rows


