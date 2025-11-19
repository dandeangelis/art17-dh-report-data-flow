#### UPLOAD TO POSTGRES DB NATURA2000 SITI
library(dplyr)
library(dbplyr)
library(RPostgreSQL)
library(sf)
library(DBI)
library(readxl)

fauna <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBspecies_fauna.gpkg")
flora <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBspecies_flora.gpkg")
habitat <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBhabitat_noA.gpkg")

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

st_write(fauna, con, "RNAT2000_dic2024_fauna", layer_options = "SCHEMA=public", delete_layer =  F)
st_write(flora, con, "RNAT2000_dic2024_flora", layer_options = "SCHEMA=public", delete_layer = F)
st_write(habitat, con, "RNAT2000_dic2024_habitat", layer_options = "SCHEMA=public", delete_layer = F)


# Function to get all tables from a specific schema
get_tables_in_schema <- function(schema) {
  query <- sprintf(
    "SELECT table_name 
     FROM information_schema.tables 
     WHERE table_schema = '%s';", 
    schema
  )
  dbGetQuery(con, query)$table_name
}

get_tables_in_schema("public")



dbDisconnect(con)
