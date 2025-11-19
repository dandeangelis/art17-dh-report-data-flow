# Install and load the RPostgreSQL package
#install.packages("RPostgreSQL")
library(RPostgreSQL)
library(dplyr)
library(sf)

# Replace these values with your PostgreSQL connection details
dbname <- "replace_with_dbname"
host <- "replace_with_host"
port <- "replace_with_port"
user <- "replace_with_username"
password <- "replace_with_password"

# Create a connection to the PostgreSQL database
con <- dbConnect(dbDriver("PostgreSQL"),
                 dbname = dbname,
                 host = host,
                 port = port,
                 user = user,
                 password = password)


#List all tables
dbListTables(con)

dbListTables(con)[grep("pres", dbListTables(con))]


####################################
#---- TABLE PRESSURES #############

#tbl_pressures
query_press <- "SELECT * FROM tbl_pressure"
head(tbl_press <- dbGetQuery(con, query_press))
names(tbl_press)


# Replace lk_pressure
dbListTables(con)[grep("press", dbListTables(con))]
lk_pressure <- "SELECT * FROM lk_pressure"
head(lk_pressure <- dbGetQuery(con, lk_pressure))
MAIN_TABLE <- tbl_press %>%
  left_join(lk_pressure, by = c("fk_pressure" = "id_pressure")) %>%
  select(-fk_pressure) %>%
  rename('8.1a_pressure' = pressure)


# Replace lk_timing
dbListTables(con)[grep("tim", dbListTables(con))]
lk_timing <- "SELECT * FROM lk_timing"
head(lk_timing <- dbGetQuery(con, lk_timing))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_timing, by = c("fk_timing" = "id_timing")) %>%
  select(-fk_timing) %>%
  rename('8.1b_TIMING' = timing)


# Replace lk_scope
dbListTables(con)[grep("scop", dbListTables(con))]
lk_scope <- "SELECT * FROM lk_scope"
head(lk_scope <- dbGetQuery(con, lk_scope))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_scope, by = c("fk_scope" = "id_scope")) %>%
  select(-fk_scope) %>%
  rename('8.1c_SCOPE' = scope)


# Replace lk_influence
dbListTables(con)[grep("infl", dbListTables(con))]
lk_influence <- "SELECT * FROM lk_influence"
head(lk_influence <- dbGetQuery(con, lk_influence))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_influence, by = c("fk_inluence" = "id_influence")) %>%
  select(-fk_inluence) %>%
  rename('8.1d_INFLUENCE' = influence)


# Replace invasive_alien_species
dbListTables(con)[grep("al", dbListTables(con))]
invasive_alien_species <- "SELECT * FROM invasive_alien_species"
head(invasive_alien_species <- dbGetQuery(con, invasive_alien_species))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(invasive_alien_species, by = c("fk_invasive_alien_species" = "id_invasive_alien_spescies")) %>%
  select(-fk_invasive_alien_species)%>%
  rename('8.1e_INVASIVE_ALIEN_SPECIES' = specie)%>%
  rename(IAS_NOME_COMUNE = nome_comune)%>%
  rename(IAS_GRUPPO = gruppo)%>%
  rename(IAS_PRESENZA_IT = presenza_in_italia)%>%
  rename('8.1f_OTHER_INVASIVE_ALIEN_SPECIES' = other_invasive_alien_species)


names(MAIN_TABLE)

selected_columns <- c("8.1a_pressure", 
                      "8.1b_TIMING",
                      "8.1c_SCOPE",
                      "8.1d_INFLUENCE",
                      "8.1e_INVASIVE_ALIEN_SPECIES",
                      "8.1f_OTHER_INVASIVE_ALIEN_SPECIES",
                      "codice_regione",
                      "fk_specie",
                      "userid"
                      
)

selected_columns[which(!selected_columns %in% names(MAIN_TABLE))]

MAIN_TABLE_s <- MAIN_TABLE[, selected_columns]


# Replace codice_regione
dbListTables(con)[grep("regi", dbListTables(con))]
tbl_regioni <- "SELECT * FROM tbl_regioni"
head(tbl_regioni <- dbGetQuery(con, tbl_regioni))
MAIN_TABLE2 <- MAIN_TABLE_s %>%
  left_join(tbl_regioni, by = c("codice_regione" = "codice_regione"))

names(MAIN_TABLE2)

# Replace fk_specie
names(tbl_press)[grep("spec", names(tbl_press))]
dbListTables(con)[grep("spec", dbListTables(con))]
tbl_specie <- "SELECT * FROM tbl_specie"
head(tbl_specie <- dbGetQuery(con, tbl_specie))
MAIN_TABLE2 <- MAIN_TABLE2 %>%
  left_join(tbl_specie, by = c("fk_specie" = "id_specie")) #id_specie

names(MAIN_TABLE2)

# Replace id_specie
dbListTables(con)[grep("spec", dbListTables(con))]
tbl_checklist_species_bis <- "SELECT * FROM tbl_checklist_species_bis"
head(tbl_checklist_species_bis <- dbGetQuery(con, tbl_checklist_species_bis))
MAIN_TABLE3 <- MAIN_TABLE2 %>%
  left_join(tbl_checklist_species_bis, by = c("specie" = "id_checklist_species"))

head(MAIN_TABLE3)

names(MAIN_TABLE3)

str(MAIN_TABLE3)

selected_columns <- c("8.1a_pressure", 
                      "8.1b_TIMING",
                      "8.1c_SCOPE",
                      "8.1d_INFLUENCE",
                      "8.1e_INVASIVE_ALIEN_SPECIES",
                      "8.1f_OTHER_INVASIVE_ALIEN_SPECIES",
                      "userid.x",
                      
                      
                      "regione",
                      "region",
                      "species_name_for_article_17_reporting",
                      "taxonomical_group",
                      "speciescode_t"
                      
                      
)



selected_columns[which(!selected_columns %in% names(MAIN_TABLE3))]

#MAIN_TABLE_s <- MAIN_TABLE[, selected_columns]


final_table <- MAIN_TABLE3[, selected_columns]
names(final_table)
names(final_table) <- tolower(names(final_table))

final_table <- final_table %>% 
  rename(reg_bio = region) %>%
  rename(species_name_art17 = species_name_for_article_17_reporting) %>%
  rename("userid" = userid.x) %>%
  rename("species_code" = speciescode_t)

names(final_table) <- c(
           "8_1_a_pressure_code", 
           "8_1_b_timing",
           "8_1_c_scope",
           "8_1_d_influence",
           "8_1_e_IAS_union_concern",
           "8_1_f_invasive_other",
           "userid", 
           "regione",
           "region_code",
           "species_name_for_article_17_reporting",
           "taxonomical_group",
           "species_code"                                          
)

final_table$reg_amm <- final_table$regione

final_table$reg_amm[final_table$reg_amm == "Valle D'Aosta"] <-"VAL"
final_table$reg_amm[final_table$reg_amm == "Veneto"] <-"VEN"
final_table$reg_amm[final_table$reg_amm == "Provincia Autonoma di Trento"] <-"PAT"
final_table$reg_amm[final_table$reg_amm == "Provincia Autonoma di Bolzano"] <-"PAB"
final_table$reg_amm[final_table$reg_amm == "Lombardia"] <-"LOM"
final_table$reg_amm[final_table$reg_amm == "Piemonte"] <-"PIE"
final_table$reg_amm[final_table$reg_amm == "Friuli Venezia Giulia"] <-"FVG"
final_table$reg_amm[final_table$reg_amm == "Liguria"] <-"LIG"
final_table$reg_amm[final_table$reg_amm == "Emilia Romagna"] <-"EMR"
final_table$reg_amm[final_table$reg_amm == "Toscana"] <-"TOS"
final_table$reg_amm[final_table$reg_amm == "Marche"] <-"MAR"
final_table$reg_amm[final_table$reg_amm == "Umbria"] <-"UMB"
final_table$reg_amm[final_table$reg_amm == "Abruzzo"] <-"ABR"
final_table$reg_amm[final_table$reg_amm == "Lazio"] <-"LAZ"
final_table$reg_amm[final_table$reg_amm == "Basilicata"] <-"BAS"
final_table$reg_amm[final_table$reg_amm == "Molise"] <-"MOL"
final_table$reg_amm[final_table$reg_amm == "Campania"] <-"CAM"
final_table$reg_amm[final_table$reg_amm == "Calabria"] <-"CAL"
final_table$reg_amm[final_table$reg_amm == "Puglia"] <-"PUG"
final_table$reg_amm[final_table$reg_amm == "Sardegna"] <-"SAR"
final_table$reg_amm[final_table$reg_amm == "Sicilia"] <-"SIC"

final_table$cod_spe <- paste(final_table$reg_amm,final_table$species_code,final_table$region_code, sep="_")

final_table$taxonomical_group_abbr <- as.factor(final_table$taxonomical_group)
levels(final_table$taxonomical_group_abbr) <- c("AN", "IN", "PE", "MA", "IN", "PI", "IN", "RE", "PI")
final_table$taxonomical_group_abbr <- ifelse(final_table$region_code == "MMED", "MAR", paste(final_table$taxonomical_group_abbr))
final_table$cod_map <- paste(final_table$taxonomical_group_abbr,
                             gsub("_add","",final_table$species_code),
                             final_table$reg_amm, sep="_")

# Reordering the columns
desired_order <- c("species_code", "region_code", "taxonomical_group", "species_name_for_article_17_reporting")
all_columns <- colnames(final_table)
new_order <- c(desired_order, setdiff(all_columns, desired_order))
final_table <- final_table[, new_order]

final_table <- final_table %>% 
  select(-taxonomical_group_abbr)

final_table_tos <- subset(final_table, reg_amm == "TOS")

data_oggi <- gsub("-","",as.Date(Sys.time()))

final_table$cod_map <- gsub("9991", "NEW1", final_table$cod_map)
final_table$cod_map <- gsub("9992", "NEW2", final_table$cod_map)
final_table$cod_map <- gsub("9993", "NEW3", final_table$cod_map)
final_table$cod_map <- gsub("9994", "NEW4", final_table$cod_map)


writexl::write_xlsx(final_table, paste0("./data/_Raccolta Dati V Report/pressures_threats_sp_", data_oggi, ".xlsx"))
# writexl::write_xlsx(final_table_tos, paste0("./data/_Raccolta Dati V Report/pressures_threats_sp_TOS_", data_oggi, ".xlsx"))


# Get the unique regions
regions <- unique(final_table$reg_amm)

# Loop through each region
for (region in regions) {
  # Create a folder with the region's name if it doesn't exist
  dir_name <- paste0("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/Esportazioni per regioni/Esportazioni 2025/",region)
  if (!dir.exists(dir_name)) {
    dir.create(dir_name)
  }
  
  # Filter the table for the current region
  region_data <- final_table %>% filter(reg_amm == !!region)
  
  # Create the file path
  file_path <- file.path(paste0(dir_name,"/pressures_threats_sp_", region, ".xlsx"))
  
  # Write the subset data to a CSV file
  writexl::write_xlsx(region_data, file_path)
  
  cat("Data for region '", region, "' saved to '", file_path, "'.\n", sep = "")
}


dbDisconnect(con)
rm(list=ls())



