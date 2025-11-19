library(sf)
library(dplyr)
library(writexl)

##### HABITAT TERRESTRE

# Define the directory
dir_path <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale/habitat"

# List all .gpkg files containing "Siti_scoperti" in the filename
gpkg_files <- list.files(dir_path, pattern = "Celle_verifica.*\\.gpkg$", full.names = TRUE, recursive=T)

# Read all the files and bind them together
sf_list <- lapply(gpkg_files, st_read)
sf_combined <- do.call(rbind, sf_list)

# Summarize the number of polygons per code (SP_CODE or HAB_CODE) and per region (regione)
# Summarize the number of polygons and concatenate SITE_CODE
summary_table_habitatT <- sf_combined %>%
  group_by(schema, NAME_SP, VERIFICA) %>%
  summarise(n_polygons = n()) %>% 
  st_drop_geometry()


##### HABITAT MARINI

# Define the directory
dir_path <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale/habitat_mar"

# List all .gpkg files containing "Siti_scoperti" in the filename
gpkg_files <- list.files(dir_path, pattern = "Siti_scoperti.*\\.gpkg$", full.names = TRUE, recursive=T)

# Read all the files and bind them together
sf_list <- lapply(gpkg_files, st_read)
sf_combined <- do.call(rbind, sf_list)

# Summarize the number of polygons per code (SP_CODE or HAB_CODE) and per region (regione)
# Summarize the number of polygons and concatenate SITE_CODE
summary_table_habitatM <- sf_combined %>%
  group_by(regione, HABITAT_CODE) %>%
  summarise(
    n_polygons = n(),
    site_codes = paste(unique(SITE_CODE), collapse = ", "),
    .groups = "drop"
  ) %>% st_drop_geometry()

siti_scoperti_habitat <- rbind(summary_table_habitatT,summary_table_habitatM)
names(siti_scoperti_habitat) <- c("regione", "codice habitat","N Siti Scoperti", "Codici siti")

# Save the summary table as an Excel file
dir_path0 <- "./data/Verifica Coerenza 2025/Coerenza_sintesi2/10Mar2025/scala_nazionale"
excel_path <- file.path(dir_path0, "Siti_scoperti_habitat.xlsx")
write_xlsx(siti_scoperti_habitat, excel_path)


