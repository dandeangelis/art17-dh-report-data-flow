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
#table(substr(dbListTables(con),0,3))

#tbl_checklist_habitat_bis
querybis <- "SELECT * FROM tbl_checklist_habitat_bis"
(tbl_checklist_habitat_bis <- dbGetQuery(con, querybis))


##################################
#---- STRUCTURE AND FUNCTIONS ####
#tbl_structure_function
query <- "SELECT * FROM tbl_structure_function"
(tbl_structure_function <- dbGetQuery(con, query))
names(tbl_structure_function)[names(tbl_structure_function)=="fk_habitat"] <- "id_checklist_habitat"

# associa tabella checklist habitat a file caricati
table_1 <- merge(tbl_structure_function, tbl_checklist_habitat_bis, by="id_checklist_habitat")
head(table_1)

#users
queryUSERS <- "SELECT * FROM users"
(users <- dbGetQuery(con, queryUSERS))

# associa tabella checklist habitat a file caricati
table_2 <- left_join(table_1, users, by="userid")
head(table_2)

rilievi_tab <- table_2[,c("habitatcode_x", "region", "upload_survey", "regione")]
rilievi_tab <- rilievi_tab %>% filter(regione != "Toscana")
writexl::write_xlsx(rilievi_tab, "Riepilogo_Rilievi_07012025.xlsx")


##################################
#---- TABLE SPECIES  #############

#tbl_specie
query <- "SELECT * FROM tbl_specie"
(tbl_specie <- dbGetQuery(con, query))

#tbl_regioni
query142 <- "SELECT * FROM tbl_regioni"
(tbl_regioni <- dbGetQuery(con, query142))

#tbl_checklist_species_bis
query123 <- "SELECT * FROM tbl_checklist_species_bis"
(tbl_checklist_species_bis <- dbGetQuery(con, query123))
names(tbl_checklist_species_bis)[names(tbl_checklist_species_bis)=="id_checklist_species"] <- "id_specie"

tab_sp1 <- merge(tbl_specie, tbl_regioni, by="codice_regione")
tab_sp2 <- merge(tab_sp1, tbl_checklist_species_bis, by="id_specie")
tab_sp2$codice_aggr <- paste(tab_sp2$speciescode_t,tab_sp2$region,sep="_")

#View(tab_sp2)

df_count <- tab_sp2 %>%
  count(regione, taxonomical_group , species_name_for_article_17_reporting, codice_aggr)

data_oggi <- gsub("-","",as.Date(Sys.time()))
writexl::write_xlsx(df_count, paste0("resoconto_specie_", data_oggi, ".xlsx"))

unique(df_count$regione)


#tbl_specie
query <- "SELECT * FROM tbl_habitat"
(tbl_habitat <- dbGetQuery(con, query))

#tbl_regioni
query142 <- "SELECT * FROM tbl_regioni"
(tbl_regioni <- dbGetQuery(con, query142))

#tbl_checklist_habitat_bis
query123 <- "SELECT * FROM tbl_checklist_habitat_bis"
(tbl_checklist_habitat_bis <- dbGetQuery(con, query123))
names(tbl_checklist_habitat_bis)[names(tbl_checklist_habitat_bis)=="id_checklist_habitat"] <- "id_habitat"

tab_sp1 <- merge(tbl_habitat, tbl_regioni, by="codice_regione")
tab_sp2 <- merge(tab_sp1, tbl_checklist_habitat_bis, by="id_habitat")
tab_sp2$codice_aagr <- paste(tab_sp2$habitatcode_x,tab_sp2$region,sep="_")

df_count <- tab_sp2 %>%
  count(regione, habitat_group, description, codice_aagr)

writexl::write_xlsx(df_count, "resoconto_habitat_07012025.xlsx")


dbDisconnect(con)
rm(list=ls())



