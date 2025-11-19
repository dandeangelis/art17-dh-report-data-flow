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
head(dbListTables(con),100)
tail(dbListTables(con),100)


#Codici (CELLCODE) da aggiungere a tabelle FVG
codici_celle_da_aggiungere<-c("10kmE450N255","10kmE451N255")

#Seleziona lo schema dell'FVG
schema <- "FVG" 

#Seleziona il codice
for(ccc in 1:length(codici)){
 
codice <- codici[ccc] #seleziona codice
print(codice)

if(!codice %in% dupcodes){
  
tables[grep(paste0(codice, "_FVG"), tables)]
table_name <- tab2[grep(codice, tab2)] #seleziona tabella 


# Carica tabella del Veneto da cui prendere dati per quella specie/habitat
query3<- paste0("SELECT * FROM", "\"", "VEN", "\".", "\"", gsub("FVG","VEN", table_name), "\"") #estrai tabella del Veneto da cui prendere la cella
celmar <- st_read(con, query = query3)
toadd <- celmar %>% filter(CELLCODE %in% codici_celle_da_aggiungere)
toadd$REG_AMM[toadd$REG_AMM=="VEN"] <- "FVGVEN"
names(toadd)[names(toadd)=="VEN"] <- "FVG" #rinomina colonne regionali
names(toadd)[names(toadd)=="NOTE_VEN"] <- "NOTE_FVG" #rinomina colonne regionali

# Carica tabella FVG per quella specie/habitat
#query1<- paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema, "\".", "\"", table_name, "\"")
query1<- paste0("SELECT * FROM", "\"", schema, "\".", "\"", table_name, "\"")
toedit <- st_read(con, query = query1)

# Add consecutive fids for these three cells
fid_ <- max(st_drop_geometry(toedit)[,"fid"])
toadd$fid <- as.integer(c(fid_+1))
combined_shapefile <- rbind(toedit, toadd)

if(any(duplicated(combined_shapefile$CELLCODE))){
  which(duplicated(combined_shapefile$CELLCODE))
  combined_shapefile <- combined_shapefile %>%
    distinct(CELLCODE, .keep_all = TRUE)
  
}

combined_shapefile <- st_cast(combined_shapefile, "MULTIPOLYGON")

# Convert to sf object
grid_cells_sf <- st_as_sf(toadd, wkt = "the_geom", crs = 3035)

# Write the new grid cells to the PostGIS table
require(RPostgres)
conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port, 
                  user = user, password = password)
st_write(obj = combined_shapefile, dsn = conn, Id(schema=schema, table = table_name), delete_layer = T)

# Query to get geometry types of all tables in the schema
query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                 "FVG")
tab<-dbGetQuery(con, query)
tab[grep(codice,tab$table_name),]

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
                 "FVG")

tab<-dbGetQuery(con, query)
tab[grep(codice,tab$table_name),]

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
editable_columns <- c("FVG", "NOTE_FVG", "RETEN2000")
for (column in editable_columns) {
  grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
                                paste0("\"", column, "\""), schema, table_name, user)
  dbExecute(con, grant_column_query)
}
}
}


### CODICI DUPLICATI

#Seleziona il codice
for(ccc in dupcodes){
  
  codice <- ccc #seleziona codice
  print(codice)
  table_name <- NULL
  
    for(num in 1:2){
    tables[grep(paste0(codice, "_FVG"), tables)]
    table_name <- tab2[grep(codice, tab2)][num] #seleziona tabella 
    
    # Carica tabella delle Marche da cui prendere dati per quella specie/habitat
    query3<- paste0("SELECT * FROM", "\"", "VEN", "\".", "\"", gsub("FVG","VEN", table_name), "\"") #estrai tabella del Veneto da cui prendere la cella
    celmar <- st_read(con, query = query3)
    toadd <- celmar %>% filter(CELLCODE %in% codici_celle_da_aggiungere)
    toadd$REG_AMM[toadd$REG_AMM=="VEN"] <- "FVGVEN"
    names(toadd)[names(toadd)=="VEN"] <- "FVG" #rinomina colonne regionali
    names(toadd)[names(toadd)=="NOTE_VEN"] <- "NOTE_FVG" #rinomina colonne regionali
    
    # Carica tabella FVG per quella specie/habitat
    #query1<- paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema, "\".", "\"", table_name, "\"")
    query1<- paste0("SELECT * FROM", "\"", schema, "\".", "\"", table_name, "\"")
    toedit <- st_read(con, query = query1)
    
    # Add consecutive fids for these three cells
    fid_ <- max(st_drop_geometry(toedit)[,"fid"])
    toadd$fid <- as.integer(c(fid_+1))
    combined_shapefile <- rbind(toedit, toadd)
    
    if(any(duplicated(combined_shapefile$CELLCODE))){
      which(duplicated(combined_shapefile$CELLCODE))
      combined_shapefile <- combined_shapefile %>%
        distinct(CELLCODE, .keep_all = TRUE)
      
    }
    
    combined_shapefile <- st_cast(combined_shapefile, "MULTIPOLYGON")
    
    # Convert to sf object
    grid_cells_sf <- st_as_sf(toadd, wkt = "the_geom", crs = 3035)
    
    # Write the new grid cells to the PostGIS table
    require(RPostgres)
    conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port, 
                      user = user, password = password)
    st_write(obj = combined_shapefile, dsn = conn, Id(schema=schema, table = table_name), delete_layer = T)
    
    # Query to get geometry types of all tables in the schema
    query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                     "FVG")
    tab<-dbGetQuery(con, query)
    tab[grep(codice,tab$table_name),]
    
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
                     "FVG")
    
    tab<-dbGetQuery(con, query)
    tab[grep(codice,tab$table_name),]
    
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
    editable_columns <- c("FVG", "NOTE_FVG", "RETEN2000")
    for (column in editable_columns) {
      grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
                                    paste0("\"", column, "\""), schema, table_name, user)
      dbExecute(con, grant_column_query)
    }
  }
}

# Close the connection
dbDisconnect(con)

# Close the database connection
dbDisconnect(con)
dbDisconnect(conn)


# ### GET PRIMARY KEY ###
# # Check if the schema and table exist
# check_table_query <- sprintf("
#   SELECT table_schema, table_name
#   FROM information_schema.tables
#   WHERE table_schema = '%s' AND table_name = '%s';",
#                              schema, table_name)
# 
# table_exists <- dbGetQuery(con, check_table_query)
# print(table_exists)
# 
# if (nrow(table_exists) == 0) {
#   stop("The specified schema or table does not exist.")
# }
# 
# # Query to get the primary key column(s)
# query <- sprintf("
#   SELECT kcu.column_name
#   FROM information_schema.table_constraints tc
#   JOIN information_schema.key_column_usage kcu
#     ON tc.constraint_name = kcu.constraint_name
#     AND tc.table_schema = kcu.table_schema
#   WHERE tc.constraint_type = 'PRIMARY KEY'
#     AND tc.table_schema = '%s'
#     AND tc.table_name = '%s';",
#                  schema, table_name)
# 
# # Execute the query
# (primary_key_columns <- dbGetQuery(con, query))
