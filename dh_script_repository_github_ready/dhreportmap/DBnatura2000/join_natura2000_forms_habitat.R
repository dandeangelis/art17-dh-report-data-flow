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

plot(rn$geometry)

fs <- read_xlsx("./data/Rete Natura 2000/Rete N2000 2024/N2000_descr_IT_2024/habitat.xlsx")

names(fs)

combined_with_info <- rn %>%
  left_join(fs, by = "SITE_CODE")

write_sf(combined_with_info, "RNAT2000_dic2024_joined_with_DBhabitat.gpkg")

combined_with_info_noA <- combined_with_info %>% filter(!tipo_sito %in% c("A"))
write_sf(combined_with_info_noA, "RNAT2000_dic2024_joined_with_DBhabitat_noA.gpkg")


# View(combined_with_info)
# 
# combined_with_info_noBP <- combined_with_info %>% filter(!SPECIES_GROUP %in% c("B","P", "p") & !tipo_sito %in% c("A"))
# #View(combined_with_info_noBP)
# 
# table(combined_with_info_noBP$tipo_sito)
# table(combined_with_info_noBP$SPECIES_GROUP)
# 
# write_sf(combined_with_info_noBP, "RNAT2000_dic2024_joined_with_DBspecies_fauna.gpkg")
# 
# combined_with_info_P <- combined_with_info %>% filter(SPECIES_GROUP %in% c("P", "p") & !tipo_sito %in% c("A"))
# table(combined_with_info_P$tipo_sito)
# table(combined_with_info_P$SPECIES_GROUP)
# 
# write_sf(combined_with_info_noBP, "./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBspecies_flora.gpkg")

