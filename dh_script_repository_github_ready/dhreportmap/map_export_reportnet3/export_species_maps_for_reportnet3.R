library(sf)
library(dplyr)
library(ggplot2)
library(ggpattern)
library(readxl)
library(xfun)

# Set the folders
output_path <- c("./data/Mappe_Distribuzione_per_Regione/Mappe_per_reportnet3")
dir.create(output_path, recursive = T)
file_paths_ <- list.files("./data/Mappe_Distribuzione_per_Regione/BACKUP_MAPPE_FINALE_220725_2/", recursive=T, full.names = T)
file_paths <- file_paths_[grepl("^(AN_|RE_|IN_|PE_|MA_|PI_|MAR_)", basename(file_paths_))]

hab_marini_daescludere <- c("MAR_1110",
                            "MAR_1120",
                            "MAR_1130",
                            "MAR_1140",
                            "MAR_1160",
                            "MAR_1170",
                            "MAR_1180",
                            "MAR_8330",
                            "HAB_",
                            "MAR_1223",
                            "MAR_1227",
                            "MAR_1345",
                            "MA_1361",
                            "MAR_2027",
                            "PI_1409",
                            "PI_1413")

pattern<-(paste(hab_marini_daescludere, collapse="|"))

filtered_paths <- file_paths[!grepl(pattern, basename(file_paths))]


# Loop su ogni file
lista_mappe <- list()
for (i in seq_along(filtered_paths)) {
  # Leggi il file
  layer <- st_read(filtered_paths[i], quiet = TRUE)
  
  # Filtra e seleziona le colonne desiderate
  df_filtrato <- layer %>%
    filter(V_REPORT == 1) %>%
    select(CELLCODE, CODE_SP)
  
  # Aggiungi alla lista
  lista_mappe[[i]] <- df_filtrato
}

# Unisci tutti i data.frame in uno solo
df_completo <- bind_rows(lista_mappe)

df_completo$CODE_SP[df_completo$CODE_SP == "NEW1"] <- '7073' #Aqulegia lucensis
df_completo$CODE_SP[df_completo$CODE_SP == "NEW2"] <- '7035' #Aquilegia ophiolitica
df_completo$CODE_SP[df_completo$CODE_SP == "NEW3"] <- '7036' #Asplenium presolanense
df_completo$CODE_SP[df_completo$CODE_SP == "NEW4"] <- '7041' #Crocus ilvensis

df_completo$CODE_SP[df_completo$CODE_SP == "1322"] <- '7059' #Myotis nattererii

table(df_completo$CODE_SP)

head(df_completo)

export_file1 <- data.frame("species_code" = df_completo$CODE_SP,
                           "gridcell_code" = df_completo$CELLCODE)

export_file2 <- data.frame(species_code = NA,
                           spatial_file = NA,
                           spatial_file_description = NA)


library(openxlsx)

# Create workbook and add sheets with custom names
wb <- createWorkbook()
addWorksheet(wb, "Species_Distribution_GridCells")
addWorksheet(wb, "Species_AdditionalMaps")

writeData(wb, sheet = "Species_Distribution_GridCells", export_file1)
writeData(wb, sheet = "Species_AdditionalMaps", export_file2)

# Save the workbook
pathh <- "./data/_Raccolta Dati V Report/Reportnet3 Imports/CARICAMENTO_REPORTNET_FINALE3"
saveWorkbook(wb, paste0(pathh, "/R3_mappe_specie_24072025.xlsx"), overwrite = TRUE)

