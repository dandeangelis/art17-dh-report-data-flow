# Load the packages
library(sf)
library(utils)

#Compilo codici tabella da caricare
group <- "MA"
specode <- "1352"
schema <- "LOM"
(table_name <- paste(group, specode, schema, sep="_"))

#Codice di una tabella di esempio da cui prendere i codici univoci del campo fid
specode.ex <- "1358"
group2 <- "MA"
  
# Specify the path to your zipped sha_ANpefile and the directory to unzip
zip_file <- paste0("./data/Mappe_Distribuzione_per_Regione/zipped_fauna/", table_name, ".zip")
unzip_dir <- "./data/Mappe_Distribuzione_per_Regione/temp"

# Unzip the file
unzip(zip_file, exdir = unzip_dir)

# Find the .shp file in the unzipped directory
shp_file <- list.files(unzip_dir, pattern = "\\.shp$", full.names = TRUE)

# Read the shapefile
shapefile <- st_read(shp_file)
plot(shapefile$geometry, col=shapefile$IV_REPORT)


# Carica tabella EMR per quella specie/habitat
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

#Check if table exists in Postgres
query0<- paste0("SELECT * FROM", "\"", schema, "\".", "\"", table_name, "\"")
doyouexist <- st_read(con, query = query0)


#Retrieve fid associated to cellcode from a table in the same SCHEMA
another_table_as_template <- paste(group2, specode.ex, schema, sep="_")
query1<- paste0("SELECT * FROM", "\"", schema, "\".", "\"", another_table_as_template, "\"")
toedit <- st_read(con, query = query1)
any(duplicated(toedit$fid))
#plot(toedit$the_geom, col=toedit$IV_REPORT)

#Join the two tables
uploadme<-merge(shapefile, st_drop_geometry(toedit[,c("fid","CELLCODE")]), by="CELLCODE")
any(duplicated(uploadme$fid))
st_geometry(uploadme) <- "the_geom"
names(uploadme)
uploadme <- uploadme[,c(13,1,2,3,4,5,6,7,8,9,10,11,12)]
plot(uploadme$the_geom, col=uploadme$IV_REPORT)
names(uploadme)

if(any(duplicated(uploadme$CELLCODE))){
  print("There are duplicated cellcodes!")
  which(duplicated(uploadme$CELLCODE))
  uploadme <- uploadme %>%
    distinct(CELLCODE, .keep_all = TRUE)
}else{print("No duplicated cellcodes")}

if(any(duplicated(uploadme$fid))){
  print("There are duplicated fids!")
  which(duplicated(uploadme$fid))
  uploadme <- uploadme %>%
    distinct(fid, .keep_all = TRUE)
}else{print("No duplicated fids")}

##### UPLOAD TABLE, SET PRIMARY KEY AND GRANT PERMISSION ########

# Write the new grid cells to the PostGIS table
require(RPostgres)
conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port, 
                  user = user, password = password)

uploadme <- st_cast(uploadme, "MULTIPOLYGON")
st_write(obj = uploadme, dsn = conn, Id(schema=schema, table = table_name), delete_layer = T)

# Query to get geometry types of all tables in the schema
query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                 schema)
tab<-dbGetQuery(con, query)
tab[grep(specode, tab$table_name),]

# Revoke all permissions on the table
GRANT_all_query <- sprintf("GRANT ALL PRIVILEGES ON TABLE \"%s\".\"%s\" TO %s;",
                            schema, table_name, user)
dbExecute(con, GRANT_all_query)

# Alter table to change geometry type to MULTIPOLYGON
alter_query <- paste0("ALTER TABLE ", 
                      "\"", schema, "\".", "\"", table_name, "\"",
                      " ALTER COLUMN the_geom TYPE geometry(MULTIPOLYGON, 3035) USING ST_SetSRID(the_geom, 3035);")
dbGetQuery(con, alter_query)
# Query to get geometry types of all tables in the schema
query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                 schema)
tab<-dbGetQuery(con, query)
tab[grep(specode,tab$table_name),]

# Add primary key to the existing table
add_primary_key_query <- sprintf("
  ALTER TABLE \"%s\".\"%s\"
  ADD PRIMARY KEY (%s);",
  schema, table_name, "fid")

# Execute the query
dbExecute(con, add_primary_key_query)

# Revoke all permissions on the table
revoke_all_query <- sprintf("REVOKE ALL PRIVILEGES ON TABLE \"%s\".\"%s\" FROM %s;",
                            schema, table_name, user)
dbExecute(con, revoke_all_query)

# Grant SELECT permission on the table
grant_select_query <- sprintf("GRANT SELECT ON TABLE \"%s\".\"%s\" TO %s;",
                              schema, table_name, user)
dbExecute(con, grant_select_query)

# Grant specific permissions on the editable columns
editable_columns <- c(schema, paste0("NOTE_",schema), "RETEN2000")
for (column in editable_columns) {
  grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
                                paste0("\"", column, "\""), schema, table_name, user)
  dbExecute(con, grant_column_query)
}

file.remove(list.files(unzip_dir, full.names = TRUE))

# Close the connection
dbDisconnect(con)
