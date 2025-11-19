library(DBI)
library(RPostgres)
library(sf)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)

# provato con 5357 bombina pachypus
# le nuove colonne vengono mostrate solo facendo un update dei metadati; fare il refresh dello store non è sufficiente
# come fare un update dei metadati su tutti i layers?

# PostgreSQL Connection Details
dbname <- "replace_with_dbname"
host <- "replace_with_host"
port <- "replace_with_port"
user <- "replace_with_username"
password <- "replace_with_password"

# Connect to PostgreSQL
con <- dbConnect(
  RPostgres::Postgres(),
  dbname = dbname,
  host = host,
  port = port,
  user = user,
  password = password
)

# Define the schemas to extract tables from
schemas <- c("FINALE")

conc <- readxl::read_xlsx("./data/Mappe_Distribuzione_per_Regione/Celle10x10_Concertazione_Fauna.xlsx")
codici <- unique(conc$CODE_SP)

outpath <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_RICARICATE_SUGEONODE_POSTCONCERTAZIONE"
start <- Sys.time()

path_to_map <- paste0("./data/Mappe_Distribuzione_per_Regione/BACKUP_MAPPE_FINALE_270525_POST_CONCERTAZIONE/Fauna")

  my_files <- list.files(path_to_map, pattern="gpkg$", recursive=TRUE, full.names=TRUE)
  
  # Create a regular expression from the vector of codes
  pattern <- paste(codici, collapse = "|")
  
  # Filter the files that contain any of the codes
  my_files <- my_files[grepl(pattern, my_files)]
  
  
  for(openfile in 1:length(my_files)){
    
   #grep("5357",my_files)
   mapf2 <- st_read(my_files[openfile])
   #mapf2$NOTE_ISPRA <- NA
   mapf2$fid <- 1:nrow(mapf2)
   
   # Rename it to "geom"
   names(mapf2)[names(mapf2) == attr(mapf2, "geom")] <- "the_geom"
   
   # Update the sf object to recognize the new geometry column
   st_geometry(mapf2) <- "the_geom"
   
   print(any(duplicated(mapf2$CELLCODE)))
   print(any(duplicated(mapf2$fid)))
   
   mapname <- gsub(".gpkg", "", basename(my_files[openfile]))
   my_map_name <- gsub("FASE3", "END", mapname)
   schema_finale="FINALE"
   
   st_write(obj = mapf2, paste0(outpath,my_map_name,".gpkg"),
             delete_layer = T)
   
 
      ###---CARICAMENTO MAPPA SU POSTGRES!!!-----######
      ###---CARICAMENTO MAPPA SU POSTGRES!!!-----######
      ###---CARICAMENTO MAPPA SU POSTGRES!!!-----######
      ### this writes the table on the DB after checking if the map already exists
      require(RPostgres)
      conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port,
                        user = user, password = password)
      st_write(obj = mapf2, dsn = conn, Id(schema=schema_finale, table = my_map_name), delete_layer = T)
     

      #### IMPOSTARE TIPO DI GEOMETRIA; PRIMARY KEY, E PERMESSI

      # Query to get geometry types of all tables in the schema
      query <- sprintf("
          SELECT f_table_name AS table_name, type AS geometry_type
          FROM geometry_columns
          WHERE f_table_schema = '%s';",
                       schema_finale)
      tab<-dbGetQuery(con, query)
      tab[grep(my_map_name, tab$table_name),]


      # Alter table to change geometry type to MULTIPOLYGON
      alter_query <- paste0("ALTER TABLE ", "\"", schema_finale, "\".", "\"", my_map_name, "\"", " ALTER COLUMN the_geom TYPE geometry(MULTIPOLYGON, 3035) USING ST_SetSRID(the_geom, 3035);")
      dbGetQuery(con, alter_query)


      # # Alter table to change RETEN2000 to TEXT
      # alter_query2 <- paste0("ALTER TABLE ", "\"", schema_finale, "\".", "\"", my_map_name, "\"",  paste0(" ALTER COLUMN ","\"", "RETEN2000", "\"", "TYPE TEXT;"))
      # dbGetQuery(con, alter_query2)

      
      # Alter table to change NOTE_ISPRA to TEXT
      alter_query2 <- paste0("ALTER TABLE ", "\"", schema_finale, "\".", "\"", my_map_name, "\"",  paste0(" ALTER COLUMN ","\"", "NOTE_ISPRA", "\"", "TYPE TEXT;"))
      dbGetQuery(con, alter_query2)

      # Query to get geometry types of all tables in the schema
      query <- sprintf("SELECT f_table_name AS table_name, type AS geometry_type FROM geometry_columns WHERE f_table_schema = '%s';", schema_finale)
      tab<-dbGetQuery(con, query)
      tab[grep(my_map_name, tab$table_name),]


      # Add primary key (fid) to the existing table
      add_primary_key_query <- sprintf("ALTER TABLE \"%s\".\"%s\"ADD PRIMARY KEY (%s);", schema_finale, my_map_name, "fid")
      # Execute the query
      dbExecute(con, add_primary_key_query)


      # Revoke all permissions on the table
      revoke_all_query <- sprintf("REVOKE ALL PRIVILEGES ON TABLE \"%s\".\"%s\" FROM %s;",  schema_finale, my_map_name, user)
      dbExecute(con, revoke_all_query)


      # Grant SELECT permission on the table
      grant_select_query <- sprintf("GRANT SELECT ON TABLE \"%s\".\"%s\" TO %s;",  schema_finale, my_map_name, user)
      dbExecute(con, grant_select_query)


      # Grant specific permissions on the editable columns
      editable_columns <- c("V_REPORT", "NOTE_ISPRA")

      for (column in editable_columns) {
        grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
                                      paste0("\"", column, "\""), schema_finale, my_map_name, user)
        dbExecute(con, grant_column_query)
      }
      print(paste0(openfile, ": Finito: ", mapname))
      print(Sys.time()-start)
   
   }
   
end <- Sys.time()#5min
end-start

dbDisconnect(con)
dbDisconnect(conn)


