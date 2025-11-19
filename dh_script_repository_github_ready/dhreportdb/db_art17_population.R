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

####################################
#---- TABLE POPULATION #############

#tbl_population
query_pop <- "SELECT * FROM tbl_population"
head(tbl_pop <- dbGetQuery(con, query_pop))
names(tbl_pop)

dbListTables(con)
dbListTables(con)[grep("method", dbListTables(con))]

# Replace lk_pop_size
lk_class_pop_size <- "SELECT * FROM lk_class_pop_size"
head(lk_class_pop_size <- dbGetQuery(con, lk_class_pop_size))
MAIN_TABLE <- tbl_pop %>%
  left_join(lk_class_pop_size, by = c("fk_class_population_size" = "id_ class_pop_size")) %>%
  select(-fk_class_population_size) %>%
  rename(POP_CLASS_SIZE = class_pop_size)

# Replace lk_method_pop_size
lk_method_pop_size <- "SELECT * FROM lk_method_pop_size"
head(lk_method_pop_size <- dbGetQuery(con, lk_method_pop_size))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_method_pop_size, by = c("fk_method_pop_size" = "id_method_pop_size")) %>%
  select(-fk_method_pop_size) %>%
  rename(METHOD_POP_SIZE = method_pop_size)

# Replace lk_quality_estimate
dbListTables(con)[grep("quality", dbListTables(con))]
lk_quality_estimate <- "SELECT * FROM lk_quality_estimate"
head(lk_quality_estimate <- dbGetQuery(con, lk_quality_estimate))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_quality_estimate, by = c("fk_quality_extrapolation" = "id_quality_estimate")) %>%
  select(-fk_quality_extrapolation ) %>%
  rename(QUALITY_EXTRAPOLATION  = quality_estimate)

# Replace lk_short_trend_direction
dbListTables(con)[grep("trend", dbListTables(con))]
lk_short_trend_direction <- "SELECT * FROM lk_short_trend_direction"
head(lk_short_trend_direction <- dbGetQuery(con, lk_short_trend_direction))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_short_trend_direction, by = c("fk_short_trend_direction" = "id_short_trend_period")) %>%
  select(-fk_short_trend_direction) %>%
  rename(SHORT_TREND_DIR  = short_trend_period.y)

# Replace fk_type_estimate
dbListTables(con)[grep("type", dbListTables(con))]
lk_type_estimate <- "SELECT * FROM lk_type_estimate"
head(lk_type_estimate <- dbGetQuery(con, lk_type_estimate))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_type_estimate, by = c("fk_type_estimate" = "id_type_estimate")) %>%
  select(-fk_type_estimate) %>%
  rename(TYPE_OF_ESTIMATE  = type_estimate)


names(MAIN_TABLE)

# Replace lk_unit
dbListTables(con)[grep("unit", dbListTables(con))]
lk_unit <- "SELECT * FROM lk_unit"
head(lk_unit <- dbGetQuery(con, lk_unit))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_unit, by = c("fk_unit_specify" = "id_unit")) %>%
  select(-fk_unit_specify) %>%
  rename(SPECIFY_UNIT  = unit)

names(MAIN_TABLE)


# Replace lk_add_pop_size
dbListTables(con)[grep("type", dbListTables(con))]
lk_type_estimate <- "SELECT * FROM lk_type_estimate"
head(lk_type_estimate <- dbGetQuery(con, lk_type_estimate))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_type_estimate, by = c("fk_add_pop_size_type_estimate" = "id_type_estimate")) %>%
  select(-fk_add_pop_size_type_estimate) %>%
  rename(ADDITIONAL_POP_SIZE_TYPE_ESTIMATE  = type_estimate)

names(MAIN_TABLE)

# Replace lk_add_pop_size_unit
lk_add_pop_size_unit <- 'SELECT * FROM "lk_additional_Population_Size"'
head(lk_add_pop_size_unit <- dbGetQuery(con, lk_add_pop_size_unit))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_add_pop_size_unit, by = c("fk_add_pop_size_unit" = "id_add_pop_size")) %>%
  select(-fk_add_pop_size_unit) %>%
  rename(ADDITIONAL_POP_SIZE_UNIT_LABEL  = label) %>%
  rename(ADDITIONAL_POP_SIZE_UNIT_CODE  = code)


# Replace lk_add_pop_size
dbListTables(con)[grep("range", dbListTables(con))]
lk_magnitude_estimated_range <- "SELECT * FROM lk_magnitude_estimated_range"
head(lk_magnitude_estimated_range <- dbGetQuery(con, lk_magnitude_estimated_range))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_magnitude_estimated_range, by = c("lk_short_magnitude_estimated_range" = "id_magnitude_range")) %>%
  select(-lk_short_magnitude_estimated_range) %>%
  rename(SHORT_MAGNITUDE_ESTIMATED_RANGE  = magnitude_range)

# Replace lk_tipo_trend_method_used
dbListTables(con)[grep("tipo", dbListTables(con))]
lk_tipo_trend_method_used <- "SELECT * FROM lk_tipo_trend_method_used"
head(lk_tipo_trend_method_used <- dbGetQuery(con, lk_tipo_trend_method_used))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_tipo_trend_method_used, by = c("type_of_estimate" = "id_tipo_trend_method_used")) %>%
  select(-type_of_estimate) %>%
  rename(SHORT_MAGNITUDE_TYPE_OF_ESTIMATE  = tipo_trend_method_used)

# Replace lk_method_pop_size
lk_method_pop_size <- "SELECT * FROM lk_method_pop_size"
head(lk_method_pop_size <- dbGetQuery(con, lk_method_pop_size))
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_method_pop_size, by = c("fk_tipo_trend_method_used" = "id_method_pop_size")) %>%
  select(-fk_tipo_trend_method_used) %>%
  rename(SHORT_MAGNITUDE_METHOD_USED = method_pop_size)

selected_columns <- c("fk_unit", 
                      "SPECIFY_UNIT",
                      "minimum",
                      "maximum",
                      "best_single_value",
                      "POP_CLASS_SIZE",
                      "TYPE_OF_ESTIMATE",
                      "QUALITY_EXTRAPOLATION",
                      "ADDITIONAL_POP_SIZE_UNIT_CODE",
                      "ADDITIONAL_POP_SIZE_UNIT_LABEL",
                      "fk_add_pop_size_min",
                      "fk_add_pop_size_max",
                      "fk_add_pop_size_best_single_value",
                      "ADDITIONAL_POP_SIZE_TYPE_ESTIMATE",
                      "METHOD_POP_SIZE",
                      "short_trend_period.x",
                      "SHORT_TREND_DIR",
                      "short_magnitude_estimated_min",
                      "short_magnitude_estimated_max",
                      "SHORT_MAGNITUDE_ESTIMATED_RANGE",
                      "short_magnitude_estimated_unknow",
                      "SHORT_MAGNITUDE_TYPE_OF_ESTIMATE",
                      "SHORT_MAGNITUDE_METHOD_USED",
                      "additional_information",
                      "codice_regione",
                      "fk_specie",
                      "userid"
                      )
 
selected_columns[which(!selected_columns %in% names(MAIN_TABLE))]

MAIN_TABLE_s <- MAIN_TABLE[, selected_columns]

rename_columns <- c("6.2a_fk_unit", 
                      "6.2a_SPECIFY_UNIT",
                      "6.2b_minimum",
                      "6.2c_maximum",
                      "6.2d_best_single_value",
                      "6.2e_POP_CLASS_SIZE",
                      "6.3_TYPE_OF_ESTIMATE",
                      "6.4_QUALITY_EXTRAPOLATION",
                      "6.5a_ADDITIONAL_POP_SIZE_UNIT_CODE",
                      "6.5a_ADDITIONAL_POP_SIZE_UNIT_LABEL",
                      "6.5b_fk_add_pop_size_min",
                      "6.5c_fk_add_pop_size_max",
                      "6.5d_fk_add_pop_size_best_single_value",
                      "6.6a_ADDITIONAL_POP_SIZE_TYPE_ESTIMATE",
                      "6.7_METHOD_POP_SIZE",
                      "6.9_short_trend_period",
                      "6.10_SHORT_TREND_DIR",
                      "6.11a_short_magnitude_estimated_min",
                      "6.11b_short_magnitude_estimated_max",
                      "6.11c_SHORT_MAGNITUDE_ESTIMATED_RANGE",
                      "6.11d_short_magnitude_estimated_unknow",
                      "6.12_SHORT_MAGNITUDE_TYPE_OF_ESTIMATE",
                      "6.13_SHORT_MAGNITUDE_METHOD",
                      "6.20_ADDITIONAL_INFORMATION",
                      "codice_regione",
                      "fk_specie",
                    "userid")


names(MAIN_TABLE_s) <- rename_columns

# Replace codice_regione
dbListTables(con)[grep("regi", dbListTables(con))]
tbl_regioni <- "SELECT * FROM tbl_regioni"
head(tbl_regioni <- dbGetQuery(con, tbl_regioni))
MAIN_TABLE2 <- MAIN_TABLE_s %>%
  left_join(tbl_regioni, by = c("codice_regione" = "codice_regione"))

names(MAIN_TABLE2)

# Replace fk_specie
names(tbl_pop)[grep("spec", names(tbl_pop))]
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


selected_columns <- c("6.2a_fk_unit", 
                    "6.2a_SPECIFY_UNIT",
                    "6.2b_minimum",
                    "6.2c_maximum",
                    "6.2d_best_single_value",
                    "6.2e_POP_CLASS_SIZE",
                    "6.3_TYPE_OF_ESTIMATE",
                    "6.4_QUALITY_EXTRAPOLATION",
                    "6.5a_ADDITIONAL_POP_SIZE_UNIT_CODE",
                    "6.5a_ADDITIONAL_POP_SIZE_UNIT_LABEL",
                    "6.5b_fk_add_pop_size_min",
                    "6.5c_fk_add_pop_size_max",
                    "6.5d_fk_add_pop_size_best_single_value",
                    "6.6a_ADDITIONAL_POP_SIZE_TYPE_ESTIMATE",
                    "6.7_METHOD_POP_SIZE",
                    "6.9_short_trend_period",
                    "6.10_SHORT_TREND_DIR",
                    "6.11a_short_magnitude_estimated_min",
                    "6.11b_short_magnitude_estimated_max",
                    "6.11c_SHORT_MAGNITUDE_ESTIMATED_RANGE",
                    "6.11d_short_magnitude_estimated_unknow",
                    "6.12_SHORT_MAGNITUDE_TYPE_OF_ESTIMATE",
                    "6.13_SHORT_MAGNITUDE_METHOD",
                    "6.20_ADDITIONAL_INFORMATION",
                    
                    "userid.x",
                    "regione",
                    "region",
                    "species_name_for_article_17_reporting",
                    "taxonomical_group",
                    "speciescode_t")

selected_columns[which(!selected_columns %in% names(MAIN_TABLE3))]

final_table <- MAIN_TABLE3[,selected_columns]

final_table <- final_table %>% 
  rename(reg_bio = region) %>%
  rename(species_name_art17 = species_name_for_article_17_reporting) %>%
  rename("userid" = userid.x) %>%
  rename("species_code" = speciescode_t)

names(final_table) <- c("6_2_a_population_size_unit", 
                           "6.2a_specified_unit",
                           "6_2_b_population_size_min",
                           "6_2_c_population_size_max",
                           "6_2_d_population_size_best_value",
                           "6_2_e_population_size_class",
                           "6_3_population_size_estimate_type",
                           "6_4_population_size_quality_of_extrapolation",
                           "6_5_a_additional_size_unit",
                           "6_5_a_additional_size_unit_label",
                           "6_5_b_additional_size_min",
                           "6_5_c_additional_size_max",
                           "6_5_d_additional_size_best_value",
                           "6_6_additional_size_estimate_type",
                           "6_7_population_size_method",
                           "6.9_short_trend_period",
                           "6_10_short_term_trend_direction",
                           "6_11_a_short_term_trend_magnitude_min",
                           "6_11_b_short_term_trend_magnitude_max",
                           "6_11_c_short_term_trend_magnitude_predefined",
                           "6_11_d_short_term_trend_magnitude_unknown",
                           "6_12_short_term_estimate_type",
                           "6_13_short_term_trend_method",
                           "6_20_additional_information_population",
                           
                           "userid.x",
                           "regione",
                           "region_code",
                           "species_name_for_article_17_reporting",
                           "taxonomical_group",
                           "species_code") 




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

final_table <- final_table %>% 
  select(-taxonomical_group_abbr)

names(final_table) <- tolower(names(final_table))

# Reordering the columns
desired_order <- c("species_code", "region_code", "taxonomical_group", "species_name_for_article_17_reporting")
all_columns <- colnames(final_table)
new_order <- c(desired_order, setdiff(all_columns, desired_order))
final_table <- final_table[, new_order]

#View(final_table)
data_di_oggi <- gsub("-","",as.Date(Sys.time(),))

final_table_tos <- subset(final_table, reg_amm == "TOS")

final_table$cod_map <- gsub("9991", "NEW1", final_table$cod_map)
final_table$cod_map <- gsub("9992", "NEW2", final_table$cod_map)
final_table$cod_map <- gsub("9993", "NEW3", final_table$cod_map)
final_table$cod_map <- gsub("9994", "NEW4", final_table$cod_map)

writexl::write_xlsx(final_table, 
                    paste0("./data/_Raccolta Dati V Report/population_", data_di_oggi, ".xlsx"))

# writexl::write_xlsx(final_table_tos, 
#                     paste0("./data/_Raccolta Dati V Report/population_TOS_", data_di_oggi, ".xlsx"))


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
  file_path <- file.path(paste0(dir_name,"/population_", region, ".xlsx"))
  
  # Write the subset data to a CSV file
  writexl::write_xlsx(region_data, file_path)
  
  cat("Data for region '", region, "' saved to '", file_path, "'.\n", sep = "")
}

dbDisconnect(con)
rm(list=ls())

# table(final_table$'6.7_method_pop_size', final_table$regione)

