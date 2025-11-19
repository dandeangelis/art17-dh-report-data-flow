library(sf)
library(dplyr)
library(tidyr)
library(readxl)

rn_33 <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/N2000_spatial_IT_2024_12_15_region_WGS_1984_UTM_Zone_32N/N2000_spatial_IT_2024_12_15_region_WGS_1984_UTM_Zone_32N.shp")
rn_32 <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/N2000_spatial_IT_2024_12_15_region_WGS_1984_UTM_Zone_33N/N2000_spatial_IT_2024_12_15_region_WGS_1984_UTM_Zone_33N.shp")

rn_33 <- rn_33 %>% st_transform(3035)
rn_32 <- rn_32 %>% st_transform(3035)

rn <- rbind(rn_33, rn_32)
#rn <- st_union(rn_33, rn_32)

names(rn)[names(rn) == "codice"] <- "SITE_CODE"

#plot(rn$geometry)

fs <- read_xlsx("./data/Rete Natura 2000/Rete N2000 2024/N2000_descr_IT_2024/species.xlsx")

names(fs)

combined_with_info <- rn %>%
  left_join(fs, by = "SITE_CODE")

write_sf(combined_with_info, "RNAT2000_dic2024_joined_with_DBspecies.gpkg")

View(combined_with_info)

combined_with_info_noBP <- combined_with_info %>% filter(!SPECIES_GROUP %in% c("B","P", "p") & !tipo_sito %in% c("A"))
#View(combined_with_info_noBP)

table(combined_with_info_noBP$tipo_sito)
table(combined_with_info_noBP$SPECIES_GROUP)

#export gpkg
write_sf(combined_with_info_noBP, "RNAT2000_dic2024_joined_with_DBspecies_fauna.gpkg")

#export shp
combined_with_info_noBP_renamedCols <- combined_with_info_noBP
names(combined_with_info_noBP_renamedCols) <- gsub("SPECIES_", "SP_", names(combined_with_info_noBP_renamedCols))
write_sf(combined_with_info_noBP_renamedCols, "RNAT_2000_join_DB_FS_specie_dic2024.shp")

combined_with_info_P <- combined_with_info %>% filter(SPECIES_GROUP %in% c("P", "p") & !tipo_sito %in% c("A"))
table(combined_with_info_P$tipo_sito)
table(combined_with_info_P$SPECIES_GROUP)

write_sf(combined_with_info_P, "./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBspecies_flora.gpkg")

#### OTHER SPCIES
os <- read_xlsx("./data/Rete Natura 2000/Rete N2000 2024/N2000_descr_IT_2024/other_species.xlsx")

names(os)

combined_with_info <- rn %>%
  left_join(os, by = "SITE_CODE")

combined_with_info_othersp <- combined_with_info %>% filter(!OTHER_SPECIES_GROUP %in% c("B","P", "p", "b", "Fu", "V", "L") & !tipo_sito %in% c("A"))
#View(combined_with_info_noBP)
#View(filter(combined_with_info_othersp, OTHER_SPECIES_GROUP == "L"))

table(combined_with_info_othersp$tipo_sito)
table(combined_with_info_othersp$OTHER_SPECIES_GROUP)

#export gpkg
write_sf(combined_with_info_othersp, "RNAT2000_dic2024_joined_with_DBotherspecies_fauna.gpkg")

