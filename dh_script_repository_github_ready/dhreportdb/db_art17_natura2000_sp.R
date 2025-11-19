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

dbListTables(con)
dbListTables(con)[grep("natura", dbListTables(con))]


####################################
#---- TABLE POPULATION #############

#tbl_naturaulation
query_pop <- "SELECT * FROM tbl_natura"
head(tbl_natura <- dbGetQuery(con, query_pop))
names(tbl_natura)

dbListTables(con)[grep("typ", dbListTables(con))]

# Replace fk_type_estimate
names(tbl_natura)[grep("type", names(tbl_natura))]
dbListTables(con)[grep("type", dbListTables(con))]
lk_type_estimate <- "SELECT * FROM lk_type_estimate"
head(lk_type_estimate <- dbGetQuery(con, lk_type_estimate))
MAIN_TABLE <- tbl_natura %>%
  left_join(lk_type_estimate, by = c("fk_pop_size_ins_type_estimate" = "id_type_estimate")) %>%
  select(-fk_pop_size_ins_type_estimate) %>%
  rename("12.2_type_of_estimate"  = type_estimate) %>%
  rename("12.1a_pop_size_unit" = fk_pop_size_ins_unit) %>%
  rename("specify_unit" = fk_specify_unit ) %>%
  rename("12.1b_pop_size_min" = pop_size_ins_min) %>%
  rename("12.1c_pop_size_max" = pop_size_ins_max) %>%
  rename("12.1d_pop_size_best" = pop_size_ins_best)

# Replace lk_method_pop_size
lk_method_pop_size <- "SELECT * FROM lk_method_pop_size"
head(lk_method_pop_size <- dbGetQuery(con, lk_method_pop_size))
names(tbl_natura)[grep("method", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_method_pop_size, by = c("fk_pop_size_ins_method" = "id_method_pop_size")) %>%
  select(-fk_pop_size_ins_method) %>%
  rename("12.5_method_pop_size" = method_pop_size)


# Replace lk_short_trend_direction
dbListTables(con)[grep("trend", dbListTables(con))]
lk_short_trend_direction <- "SELECT * FROM lk_short_trend_direction"
head(lk_short_trend_direction <- dbGetQuery(con, lk_short_trend_direction))
names(tbl_natura)[grep("direction", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_short_trend_direction, by = c("fk_short_term_trend_direction" = "id_short_trend_period")) %>%
  select(-fk_short_term_trend_direction) %>%
  rename("12.6_short_trend_dir"  = short_trend_period)


# Replace fk_short_term_trend_method
lk_method_pop_size <- "SELECT * FROM lk_method_pop_size"
head(lk_method_pop_size <- dbGetQuery(con, lk_method_pop_size))
names(tbl_natura)[grep("method", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_method_pop_size, by = c("fk_short_term_trend_method" = "id_method_pop_size")) %>%
  select(-fk_short_term_trend_method) %>%
  rename("12.7_short_trend_method"  = method_pop_size)


# Replace fk_short_term_trend_habitat_inside_direction
dbListTables(con)[grep("dir", dbListTables(con))]
lk_short_trend_direction <- "SELECT * FROM lk_short_trend_direction"
head(lk_short_trend_direction <- dbGetQuery(con, lk_short_trend_direction))
names(tbl_natura)[grep("method", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_short_trend_direction, by = c("lk_short_term_trend_hab_method" = "id_short_trend_period")) %>%
  select(-lk_short_term_trend_hab_method) %>%
  rename("12.8_short_trend_hab_ins_dir"  = short_trend_period)


# Replace fk_short_term_trend_method
dbListTables(con)[grep("dir", dbListTables(con))]
lk_method_pop_size <- "SELECT * FROM lk_method_pop_size"
head(lk_method_pop_size <- dbGetQuery(con, lk_method_pop_size))
names(tbl_natura)[grep("dir", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_method_pop_size, by = c("fk_short_term_trend_hab_direction" = "id_method_pop_size")) %>%
  select(-fk_short_term_trend_hab_direction) %>%
  rename("12.9_short_trend_hab_ins_method"  = method_pop_size)


# Replace fk_short_term_trend_method
dbListTables(con)[grep("additional", dbListTables(con))]
lk_add_pop_size_unit <- 'SELECT * FROM "lk_additional_Population_Size"'
head(lk_add_pop_size_unit <- dbGetQuery(con, lk_add_pop_size_unit))
names(tbl_natura)[grep("dir", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_add_pop_size_unit, by = c("fk_add_pop_size_inside_net_unit" = "id_add_pop_size")) %>%
  select(-fk_add_pop_size_inside_net_unit) %>%
  rename("12.3a_add_pop_size_unit_code"  = code) %>% 
  rename("12.3a_add_pop_size_unit_label"  = label)
  

# Replace fk_short_term_trend_method
names(tbl_natura)[grep("type", names(tbl_natura))]
dbListTables(con)[grep("type", dbListTables(con))]
lk_type_estimate <- "SELECT * FROM lk_type_estimate"
head(lk_type_estimate <- dbGetQuery(con, lk_type_estimate))
names(tbl_natura)[grep("fk", names(tbl_natura))]
MAIN_TABLE <- MAIN_TABLE %>%
  left_join(lk_type_estimate, by = c("fk_pop_size_inside_net_estimate" = "id_type_estimate")) %>%
  select(-fk_pop_size_inside_net_estimate) %>%
  rename("12.3b_add_pop_size_min" = add_pop_size_inside_net_min) %>%
  rename("12.3c_add_pop_size_max" = add_pop_size_inside_net_max) %>%
  rename("12.3d_add_pop_size_best" = add_pop_size_inside_net_best) %>%
  rename("12.4_add_pop_size_in_type_of_estimate"  = type_estimate) %>%
  rename("uniqueid"  = id_natura)

sort(names(MAIN_TABLE))
head(MAIN_TABLE[, sort(names(MAIN_TABLE))])


selected_columns <- c("12.1a_pop_size_unit",
                      "specify_unit",
                      "12.1b_pop_size_min",
                       "12.1c_pop_size_max",                 
                       "12.1d_pop_size_best",                   
                       "12.2_type_of_estimate",                 
                       "12.3a_add_pop_size_unit_code",         
                       "12.3a_add_pop_size_unit_label",         
                       "12.3b_add_pop_size_min",                
                       "12.3c_add_pop_size_max",               
                       "12.3d_add_pop_size_best",               
                       "12.4_add_pop_size_in_type_of_estimate", 
                       "12.5_method_pop_size",                 
                       "12.6_short_trend_dir",                  
                       "12.7_short_trend_method",               
                       "12.8_short_trend_hab_ins_dir" ,        
                       "12.9_short_trend_hab_ins_method",       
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
names(tbl_natura)[grep("spec", names(tbl_natura))]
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


selected_columns <- c("12.1a_pop_size_unit",
                      "specify_unit",
                      "12.1b_pop_size_min",
                      "12.1c_pop_size_max",                 
                      "12.1d_pop_size_best",                   
                      "12.2_type_of_estimate",                 
                      "12.3a_add_pop_size_unit_code",         
                      "12.3a_add_pop_size_unit_label",         
                      "12.3b_add_pop_size_min",                
                      "12.3c_add_pop_size_max",               
                      "12.3d_add_pop_size_best",               
                      "12.4_add_pop_size_in_type_of_estimate", 
                      "12.5_method_pop_size",                 
                      "12.6_short_trend_dir",                  
                      "12.7_short_trend_method",               
                      "12.8_short_trend_hab_ins_dir" ,        
                      "12.9_short_trend_hab_ins_method",       
                      "userid.x",
                      
                      "regione",
                      "region",
                      "species_name_for_article_17_reporting",
                      "taxonomical_group",
                      "speciescode_t"
)

selected_columns[which(!selected_columns %in% names(MAIN_TABLE3))]


final_table <- MAIN_TABLE3[, selected_columns]
names(final_table)
names(final_table) <- tolower(names(final_table))

final_table <- final_table %>% 
  rename(reg_bio = region) %>%
  rename(species_name_art17 = species_name_for_article_17_reporting) %>%
  rename("userid" = userid.x) %>%
  rename("species_code" = speciescode_t)

names(final_table) <- c("12_1_a_natura2000_population_size_unit",
                        "specify_unit",
                        "12_1_b_natura2000_population_size_min",
                        "12_1_c_natura2000_population_size_max",                 
                        "12_1_d_natura2000_population_size_best_value",                   
                        "12_2_natura2000_population_size_estimate_type",                 
                        "12_3_a_natura2000_additional_size_unit",         
                        "12_3_a_natura2000_additional_size_unit_label",        # manca nel file CE
                        "12_3_b_natura2000_additional_size_min",                
                        "12_3_c_natura2000_additional_size_max",               
                        "12_3_d_natura2000_additional_size_best_value",               
                        "12_4_natura2000_additional_size_estimate_type", 
                        "12_5_natura2000_population_size_method",                 
                        "12_6_natura2000_short_term_trend_population_direction",                  
                        "12_7_natura2000_short_term_trend_population_method",               
                        "12_8_natura2000_short_term_trend_habitat_direction" ,        
                        "12_9_natura2000_short_term_trend_habitat_method",       
                        "userid.x",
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

final_table <- final_table %>% 
  select(-taxonomical_group_abbr)

# Reordering the columns
desired_order <- c("species_code", "region_code", "taxonomical_group", "species_name_for_article_17_reporting")
all_columns <- colnames(final_table)
new_order <- c(desired_order, setdiff(all_columns, desired_order))
final_table <- final_table[, new_order]


final_table_tos <- subset(final_table, reg_amm == "TOS")

data_oggi <- gsub("-","",as.Date(Sys.time()))

final_table$cod_map <- gsub("9991", "NEW1", final_table$cod_map)
final_table$cod_map <- gsub("9992", "NEW2", final_table$cod_map)
final_table$cod_map <- gsub("9993", "NEW3", final_table$cod_map)
final_table$cod_map <- gsub("9994", "NEW4", final_table$cod_map)

writexl::write_xlsx(final_table, paste0("./data/_Raccolta Dati V Report/natura2000_sp_", data_oggi, ".xlsx"))
# writexl::write_xlsx(final_table_tos, paste0("./data/_Raccolta Dati V Report/natura2000_sp_TOS_", data_oggi, ".xlsx"))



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
  file_path <- file.path(paste0(dir_name,"/natura2000_sp_", region, ".xlsx"))
  
  # Write the subset data to a CSV file
  writexl::write_xlsx(region_data, file_path)
  
  cat("Data for region '", region, "' saved to '", file_path, "'.\n", sep = "")
}



dbDisconnect(con)
rm(list=ls())

# table(final_table$'6.7_method_pop_size', final_table$regione)

