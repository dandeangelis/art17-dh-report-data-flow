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

final_table <- MAIN_TABLE3[,c(28,37,38,41,51,1:24)]
names(final_table)
names(final_table) <- tolower(names(final_table))
View(final_table)

writexl::write_xlsx(final_table, "./data/prova_population3.xlsx")

dbDisconnect(con)


table(final_table$'6.7_method_pop_size', final_table$regione)

