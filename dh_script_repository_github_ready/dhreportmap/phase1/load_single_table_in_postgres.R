# Install and load the RPostgreSQL package
#install.packages("RPostgreSQL")
library(dplyr)
library(dbplyr)
library(RPostgreSQL)
library(sf)
library(DBI)
basegrid <- read_sf("./data/Marini/Mappe_Spec_Hab_Marini/1001_All.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO")]



#CONNECT TO DB -------------------#####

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

(tables<-dbListTables(con))
head(dbListTables(con))

#DOWNLAOD SAMPLE TABLE -------------------#####
table_name <- "MA_1095_TOS"
schema <- "LAZ"
data <- dbGetQuery(con, paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema, "\".", "\"", table_name, "\"")) # "ST_AsText(geom) AS geometry" in the SQL query to convert the geometry column to Well-Known Text (WKT) format.
str(data)

pg_shapefile_data <- st_read(con, query = paste0("SELECT * FROM", "\"", schema, "\".", "\"", table_name, "\""))
str(pg_shapefile_data)


#OPEN MAP TO UPLOAD IN DB -------------------#####
#upload table
lista_specie<-gsub("//.zip","",list.files("./data/Mappe_Distribuzione_per_Regione/zipped_fauna",full.names = T))
# Define the path to the zipped shapefile
zip_file <- lista_specie[grep("1095_TOS",lista_specie)] # Define the path to the zipped shapefile

for(f in 1:length(zip_file)){
unzip_dir <- "./data/Mappe_Distribuzione_per_Regione/temp"
#Unzip the shapefile
unzip(paste0(zip_file[f]), exdir = unzip_dir)
# List the files in the unzipped directory to find the .shp file
shp_files <- list.files(unzip_dir, pattern = "\\.shp$", full.names = TRUE)
# Read the shapefile
table_to_upload <- st_read(shp_files[1])
#table_to_upload <- table_to_upload[,!colnames(table_to_upload)%in%c("OLD_NAMES","OLD_CODES","OLD_NOTES")]
#names(pg_shapefile_data)
names(table_to_upload)
# Extract the geometry
st_geometry(table_to_upload) <- "the_geom"
class(table_to_upload)

# Add a new column
table_to_upload <- table_to_upload %>%
  mutate(fid = as.integer(1:nrow(table_to_upload))) %>%
  select(fid, everything())

names(table_to_upload)
#names(pg_shapefile_data)

table..<-gsub(".shp","",basename(shp_files))
schema..<-substr(table.., nchar(table..) - 2, nchar(table..))

table_to_upload<-st_cast(table_to_upload, "MULTIPOLYGON")
st_write(table_to_upload, 
         dsn = con, 
         layer = c(schema..[[1]],table..),
         layer_options = "OVERWRITE=YES")

# Prepare the SQL query to set the column as primary key using a constraint
query <- paste("ALTER TABLE ", 
               paste0("\"", schema, "\".", 
               "\"", table_name, "\""),
               paste(schema_name, table_name, sep = "."),
               "ADD CONSTRAINT", paste(table_name, column_name, "pkey", sep = "_"),
               "PRIMARY KEY (", column_name, ");")

# Execute the query
dbSendQuery(con, query)


# REMOVE TABLE
# tail(tables<-dbListTables(con))
# dbRemoveTable(con, "MA_1352_LAZ")
# tail(tables<-dbListTables(con))


#CHECK IF THE TABLE IS IN THE CORRECT SCHEMA
# Get a list of all tables in all schemas
query <- "SELECT table_schema, table_name FROM information_schema.tables WHERE table_type = 'BASE TABLE' 
AND table_schema NOT IN ('information_schema', 'pg_catalog', 'public','EXP') 
AND table_name NOT IN ('newdata','temp_merged_table')"
tables_ <- dbGetQuery(con, query)
head(tables_, 30)
tail(tables_, 30)
tables_[tables_$table_name==table..,]

# table_name <- "MA_1352_VEN"
# query <- paste("SELECT column_name FROM information_schema.columns WHERE table_name = '", table_name, "';", sep = "")
# (column_names <- dbGetQuery(con, query))

file.remove(list.files(unzip_dir, full.names = TRUE))

}

dbDisconnect(con)





