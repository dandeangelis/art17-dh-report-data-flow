# - Layer to re-import:
# - 1352 (LAZ, ABR);
# - AN_5358_TOS
# - PI_7004_LAZ


# Install and load the RPostgreSQL package
#install.packages("RPostgreSQL")
library(dplyr)
library(dbplyr)
library(RPostgreSQL)
library(sf)
library(DBI)
library(readxl)
basegrid <- read_sf("./data/Mappe Distribuzione IV Report/Marini/Mappe_Spec_Hab_Marini/1001_All.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO")]
ckl <- read_xlsx("./data/Checklist/Art 17 checklist_ITALY_dda_NOV2024.xlsx",2)

NOTE_IVR <- read_xlsx("./data/NOTE IV REPORT/NOTE_IV_REPORT_FLORA.xlsx")

### Bibliography
note_unipv<-read_xlsx("./data/Mappe_Distribuzione_per_Regione/MAPPE EXP FLORA/bibliography unipv.xlsx")
note1<-read_xlsx("./data/Mappe_Distribuzione_per_Regione/MAPPE EXP FLORA/bibliography.xlsx")

unique(note_unipv$CODICE)
unique(note1$CODICE)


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
tail(dbListTables(con))

table(substr(dbListTables(con),0,3))/21
#RPostgreSQL::dbDisconnect(con)

last_three <- substr(tables, nchar(tables)-3, nchar(tables))
table(last_three)

# check that all species/habitats are in the list
tables



##############------------------------------- AGGREGATE NATIONAL MAPS ---------------------------------------###########################
### GET ALL SCHEMA NAMES
# Query to select schema names
query <- "SELECT schema_name FROM information_schema.schemata;"
# Execute the query
schema_names <- dbGetQuery(con, query)


# Get a list of all tables in all schemas
query <- "SELECT table_schema, table_name FROM information_schema.tables WHERE table_type = 'BASE TABLE' 
AND table_schema NOT IN ('information_schema', 'pg_catalog', 'public','EXP',    'EXP_PE', 'EXP_MA', 'EXP_OD', 'EXP_OI', 'EXP_AR', 'EXP_PI', 'EXP_HAB', 'EXP_HSM') 
AND table_name NOT IN ('newdata','temp_merged_table')"

tables_ <- dbGetQuery(con, query)
head(tables_, 30)
tail(tables_, 30)

regioni <- c("ABR", "BAS" , "CAL", "CAM", "EMR", "FVG", "LAZ", "LIG", "LOM", "MAR", "MOL", 
             "PAB", "PAT", "PIE", "PUG", "SAR", "SIC", "TOS", "UMB", "VAL", "VEN")

#(spcodes <- as.numeric(gsub("\\D", "", tables_$table_name)))
# spcodes <- c("1657","1749","1849","1866","1898","1900","1902","1903","4104","6216")
# spcodes <- c("4104","6216")

codici_odonati <-read_excel("./data/Mappe_Distribuzione_per_Regione/codici_odonati.xlsx")
codici_odonati <- unique(codici_odonati$codice)



library(tidyverse)
map_tab_spec <- tables_ %>%
  separate(table_name, into = c("group", "code", "region"), sep = "_") %>%
  filter(group %in% c("PI"))

tab_to_check <- tables_$table_name

spcodes <- unique(map_tab_spec$code)
# spcodes <- c("1657", "1749", "1849", "1866") #plants

open_exp_file <- list.files(paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE EXP FLORA/Invio_ISPRA_nov_2024/"), 
                            full.names = T, pattern = ".shp", recursive = T)

listval_sintesireg <- list()
listval_sintesi1 <- list()

start <- Sys.time()
length(spcodes)

#c(12, 21, 22, 24, 41, 118)


for(kl in 1:length(spcodes)){
  
  national_tables <- NULL
  
  sp = spcodes[kl]
  
  group <- unique(ckl[ckl$speciescode==sp,"taxonomical group"])
  gruppo <- "PI"
  my_map_name <- paste0(gruppo, "_", sp, "_", "EXP")
  print(paste0("Processing map:", "  ", my_map_name))
  
  # Initialize a list to store aggregated data
  national_tables <- list()
  #select all tables of a species by code
  tables <- tables_[grep(sp, tables_$table_name),]

 
  # Loop through each table
  for (nt in 1:nrow(tables)) {
    schema_tab <- tables[nt, "table_schema"]
    table_name <- tables[nt, "table_name"]
    
    # Try fetching data from the table
    tryCatch({
      # # Fetch data from the table with schema name included
      # data <- dbGetQuery(con, paste0("SELECT * FROM", "\"", schema, "\".", "\"", table_name, "\""))
      
      # Fetch data from the table with schema name included
      data <- dbGetQuery(con, paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema_tab, "\".", "\"", table_name, "\"")) # "ST_AsText(geom) AS geometry" in the SQL query to convert the geometry column to Well-Known Text (WKT) format.
      
      names(data)[names(data)=="RETEN2000"]<-paste0("N2000_",schema_tab)
      # data <- data[!is.na(data$the_geom),]
      
      # # Convert WKT geometry to sf object
      # data <- st_as_sf(data, wkt = "geometry")
      
      # # Add a column to indicate the schema
      data$schema <- schema_tab
      
      #### REMOVE 999 and REPLACE WITH NULL
      data[[schema_tab]][data[[schema_tab]] == "999"]<-NA
      
      #print(data$schema)
      
      # Combine data into a national table (you can use rbind or dplyr::bind_rows)
      national_tables[[table_name]] <- data #rbind(national_tables[[table_name]], data)
      
      
    }, error = function(e) {
      # Print error message
      cat("Error occurred while fetching data from", schema_tab, ".", table_name, ":", conditionMessage(e), "/n")
      # Skip to the next table
      next
    })
  }
  
  pippo <- do.call(bind_rows, national_tables)
  pippo2 <- pippo[!is.na(pippo$geometry),]
  merged_sf <- st_as_sf(pippo2, wkt = "geometry")
  #plot(merged_sf$geometry, col=as.factor(merged_sf$IV_REPORT))
  
  #any(duplicated(merged_sf$CELLCODE))
  #View(merged_sf[, c(1:13, which(colnames(merged_sf)%in% regioni))])
  
  note_regioni <- paste0("NOTE_", regioni)
  rn2000_regioni <- paste0("N2000_", regioni)
  
  
  # Collapse data frame
  collapsed_df <- merged_sf %>%
    group_by(CELLCODE) %>%
    summarize(across(all_of( c("fid", "the_geom", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM", "GRUPPO", "NAME_SP", "CODE_SP", "IV_REPORT", regioni, note_regioni, rn2000_regioni)), ~na.omit(.x)[1]),
              schema = paste(na.omit(schema), collapse = ", "))
  
  collapsed_df
  
  
  ### COLLAPSE REGIONAL NOTES ###
  # Step 1: Find columns that start with "NOTE_"
  note_cols <- grep("^NOTE_", names(collapsed_df), value = TRUE)
  # Loop through each column of the data frame
  for (col in note_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("NOTE_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$NOTE_REG <- apply(st_drop_geometry(collapsed_df[,note_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  
  ### COLLAPSE REGIONAL RNAT2000 ###
  # Step 1: Find columns that start with "NOTE_"
  rnat_cols <- grep("^N2000", names(collapsed_df), value = TRUE)
  # Loop through each column of the data frame
  for (col in rnat_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("N2000_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$N2000_REG <- apply(st_drop_geometry(collapsed_df[,rnat_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  
  S1<-Sys.time()
  SINTESI_REG <- c()
  for(i in 1:nrow(collapsed_df)){
    temp <- st_drop_geometry(collapsed_df)[i,]
    selez_regioni <- unlist(strsplit(temp$schema, ", "))
    temp2 <- temp[, selez_regioni]
    
    SINTESI_REG[i]<-
      ifelse(temp$IV_REPORT == 1 & all(is.na(temp2)), 888, #se TUTTI i valori nelle colonne di pertinenza regionale sono NA e la colonna IV Report contiene una presenza (1), contrassegnamo la cella come presenza "vecchia" (OLD)
             ifelse(any(data.frame(temp2) == 1, na.rm=T), 1, #se QUALUNQUE valore nelle colonne di pertinenza regionale è 1, consideriamo la specie presente (NEW or CONF)
                    ifelse(!is.na(all(rowSums(temp2) == 0)), 0,  #se TUTTI i valori nelle colonne di pertinenza regionale sono 0, consideriamo la cella come da spegnere (DEL)
                           ifelse(is.na(all(rowSums(temp2) == 0)), 2)))) # nei casi in cui una regione indica l'intenzione di spegnere una cella e l'altra non indica nulla (NA) metto 2 per indicare dato DUBBIO
    
  }
  Sys.time()  - S1
  
  collapsed_df$SINTESI_REG <- SINTESI_REG
  listval_sintesireg[[kl]] <- table(SINTESI_REG)
  #View(collapsed_df)
  
  collapsed_df$SINTESI1 <- 
    ifelse(is.na(collapsed_df$IV_REPORT) & collapsed_df$SINTESI_REG == 1, "NEW",
           ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 1, "CONF",
                ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 0, "DEL",
                      ifelse(collapsed_df$SINTESI_REG == 2, "DUB",
                                ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 888, "OLD", "WRONG")))))
  
  print(table(collapsed_df$SINTESI1))
  
  listval_sintesi1[[kl]]<-c(sp, table(collapsed_df$SINTESI1))
  
  #plot(collapsed_df$geometry, col=as.factor(collapsed_df$SINTESI1))
  
  #dbWriteTable(con, name = "collapsed_df", value = collapsed_df, overwrite = TRUE)
  
  # collapsed_df$EXP <- as.integer(NA)
  # collapsed_df$NOTE_EXP <- as.character(NA)
  # collapsed_df$N2000_EXP <- as.character(NA)
  
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), note_cols)]
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), rnat_cols)]
  
  names(collapsed_df)[names(collapsed_df$schema)=="schema"]
  names(collapsed_df)[names(collapsed_df)=="SINTESI_REG"] <- "SINTESI0"
  
  st_crs(collapsed_df) <- st_crs(basegrid)

  
  
  # MERGE WITH EXPERT MAP
  exp_file <- st_drop_geometry(read_sf(open_exp_file[[grep(sp, open_exp_file)]]))[,c("CellCode","EXP","NOTE_EXP","RETEN2000")]
  names(exp_file)<-toupper(names(exp_file))

  collapsed_df$GRUPPO <- paste(group)
  
  collapsed_df <- collapsed_df %>%
    left_join(exp_file, by = "CELLCODE")

  # collapsed_df$EXP <- NA
  # collapsed_df$NOTE_EXP <- NA
  # collapsed_df$RETEN2000 <- NA
  
  
  collapsed_df$fid <- 1:nrow(collapsed_df)
  collapsed_df <- collapsed_df %>% select(-the_geom)
  collapsed_df <- collapsed_df %>% rename(the_geom = geometry)
  st_geometry(collapsed_df) <- collapsed_df$the_geom
  collapsed_df <- collapsed_df %>% select(-SINTESI0)
  
  
  #### EXPERT NOTES #########
  #check if there are rows in the file with notes corresponding to sp
  if(sp %in% unique(note1$CODICE)){
    note1.ss <- filter(note1, (CODICE == sp) & note1$'NOTE NELLO SHAPEFILE' %in% collapsed_df$NOTE_EXP[!is.na(collapsed_df$NOTE_EXP)]) %>% #considero solo le righe dove le note dello shapefile sono presenti anche nel file note
    select("NOTE NELLO SHAPEFILE", "NOTE PER ESTESO")
    collapsed_df <- collapsed_df %>%
    left_join(note1.ss, by = c("NOTE_EXP" = "NOTE NELLO SHAPEFILE"))
    collapsed_df$NOTE_EXP <- ifelse(is.na(collapsed_df$`NOTE PER ESTESO`), collapsed_df$NOTE_EXP, collapsed_df$`NOTE PER ESTESO`) # se nel campo "note per esteso" non c'è una nota per esteso tengo quella breve, se c'è quella estesa la sostituisco
    collapsed_df <- collapsed_df %>%
      select(-'NOTE PER ESTESO')
  }


  #check if there are rows in the file with notes corresponding to sp
  if(sp %in% unique(note_unipv$CODICE)){
    note_unipv.ss <- filter(note_unipv, CODICE == sp) %>% #considero solo le righe dove le note dello shapefile sono presenti anche nel file note
      select("ID CELLA", "NOTE NELLO SHAPEFILE", "NOTE PER ESTESO")
    collapsed_df <- collapsed_df %>%
      left_join(note_unipv.ss, by = c("CELLCODE" = "ID CELLA"))
    collapsed_df$NOTE_EXP <- ifelse(is.na(collapsed_df$`NOTE PER ESTESO`), collapsed_df$NOTE_EXP, collapsed_df$`NOTE PER ESTESO`) # se nel campo "note per esteso" non c'è una nota per esteso tengo quella breve, se c'è quella estesa la sostituisco
    collapsed_df <- collapsed_df %>%
      select(-'NOTE PER ESTESO') %>%
      select(- "NOTE NELLO SHAPEFILE")
  }

  
  NOTE_IVR_s <- NOTE_IVR %>% filter(CODE == sp)
  
  collapsed_df$NOTE_IVREG <- as.character(NA)
  
   collapsed_df <- collapsed_df %>%
   left_join(NOTE_IVR_s %>% select(CELLCODE, NOTE_SOC), by = "CELLCODE") %>%
    mutate(NOTE_IVEXP = NOTE_SOC) %>%
    select(-NOTE_SOC)  # Optionally remove the NOTE_REG column after the join
  
   # Convert Encoding of Problematic Columns
   collapsed_df <- collapsed_df %>%
     mutate(across(where(is.character), ~ iconv(.x, from = "LATIN1", to = "UTF-8")))
  
  #############################################
  # EXPORT IN SEVERAL FORMATS
  ### FILENAME
  # filename_to_export <- paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/new/",
  #                              my_map_name,
  #                              "_exp.geojson")
  
  
  outpath <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/prova_exp/flora/"
  
  #CSV
  # write.csv(collapsed_df, paste0(outpath,my_map_name,".csv"))
  
  #SHP
  write_sf(collapsed_df, paste0(outpath,my_map_name,".gpkg"), append = F, delete_layer = T)
  
  # #ZIP
  #  # Create a list of files in the shapefile directory
  #  shapefile_files <- list.files("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/prova_exp/", full.names = T)
  #  # Define the path to your shapefile directory
  #  shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/"
  #  #Set the name for the output zip file
  #  output_zip <- paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/",  my_map_name)
  #  #Add each shapefile component to the zip file
  #  zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
  #     zip = "C://Program Files//7-Zip//7Z")
  #  #Optionally, remove the unzipped shapefile components
  #  file.remove(shapefile_files)
  # 
   
   # ----------------------------------------------------------------------- #
   # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
   # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
   # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
   
   suffix_map  <- sub("_.*", "", my_map_name)
   schema_expert <- 
     ifelse(spcodes[kl] %in% codici_odonati, "OD",
            ifelse(spcodes[kl] %in% c("NEW1", "NEW2", "NEW3", "NEW4"), "PI",
                   ifelse(suffix_map %in% c("PE"), "PE",
                          ifelse(suffix_map %in% c("MA"), "MA",
                                 ifelse(suffix_map %in% c("IN"), "OI",
                                        ifelse(suffix_map %in% c("AN", "RE"), "AR",
                                               ifelse(suffix_map %in% c("PI"), "PI",
                                                      ifelse(suffix_map %in% c("HAB"), "HAB",
                                                             ifelse(suffix_map %in% c("MAR"), "HSM", "NA")))))))))
   
   
   schema_expert <- paste0("EXP_", schema_expert)
   print(schema_expert)
   print(my_map_name)
   
  require(RPostgres)
  conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port,
                    user = user, password = password)
  collapsed_df <- st_cast(collapsed_df, "MULTIPOLYGON")
  st_write(obj = collapsed_df, dsn = conn, Id(schema=schema_expert, table = my_map_name), delete_layer = T)

  # Query to get geometry types of all tables in the schema
  query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                   schema_expert)
  tab<-dbGetQuery(con, query)
  tab[grep(sp,tab$table_name),]

  # Alter table to change geometry type to MULTIPOLYGON
  alter_query <- paste0("ALTER TABLE ",
                        "\"", schema_expert, "\".", "\"", my_map_name, "\"",
                        " ALTER COLUMN the_geom TYPE geometry(MULTIPOLYGON, 3035) USING ST_SetSRID(the_geom, 3035);")
  dbGetQuery(con, alter_query)

  # Alter table to change RETEN2000 to TEXT
  alter_query2 <- paste0("ALTER TABLE ",
                         "\"", schema_expert, "\".", "\"", my_map_name, "\"",
                         paste0(" ALTER COLUMN ","\"", "RETEN2000", "\"", "TYPE TEXT;"))
  dbGetQuery(con, alter_query2)
  
  # Query to get geometry types of all tables in the schema
  query <- sprintf("
  SELECT f_table_name AS table_name, type AS geometry_type
  FROM geometry_columns
  WHERE f_table_schema = '%s';",
                   schema_expert)

  tab<-dbGetQuery(con, query)
  tab[grep(sp,tab$table_name),]

  # Add primary key to the existing table
  add_primary_key_query <- sprintf("
  ALTER TABLE \"%s\".\"%s\"
  ADD PRIMARY KEY (%s);",
                                   schema_expert, my_map_name, "fid")

  # Execute the query
  dbExecute(con, add_primary_key_query)

  # Revoke all permissions on the table
  revoke_all_query <- sprintf("REVOKE ALL PRIVILEGES ON TABLE \"%s\".\"%s\" FROM %s;",
                              schema_expert, my_map_name, user)
  dbExecute(con, revoke_all_query)

  # Grant SELECT permission on the table
  grant_select_query <- sprintf("GRANT SELECT ON TABLE \"%s\".\"%s\" TO %s;",
                                schema_expert, my_map_name, user)
  dbExecute(con, grant_select_query)

  # Grant specific permissions on the editable columns
  editable_columns <- c("EXP", "NOTE_EXP", "RETEN2000")
  for (column in editable_columns) {
    grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
                                  paste0("\"", column, "\""), schema_expert, my_map_name, user)
    dbExecute(con, grant_column_query)
  }

    
}

#View(collapsed_df)

finish <- Sys.time() #55 secs (più di sei ore per 489 mappe)
finish - start

##############------------------------------- END OF AGGREGATE NATIONAL MAPS ---------------------------------------###########################

dbDisconnect(con)




# SQL query to count tables containing "EXP" and "PI" in their names
query <- "
  SELECT COUNT(*)
  FROM information_schema.tables
  WHERE table_schema = 'EXP_PI'
    AND table_name LIKE '%EXP%'
    AND table_name LIKE '%PI%'
"

# Execute the query
result <- dbGetQuery(conn, query)

# Print the result
print(result)



# SQL query to extract the central part of table names
query <- "
  SELECT 
    table_name,
    SUBSTRING(table_name FROM POSITION('PI_' IN table_name) + 3 FOR POSITION('_EXP' IN table_name) - POSITION('PI_' IN table_name) - 3) AS central_part
  FROM information_schema.tables
  WHERE table_schema = 'EXP_PI'
    AND table_name LIKE 'PI_%_EXP'
"

# Execute the query
result <- dbGetQuery(conn, query)

length(spcodes)
length(result$central_part)

spcodes[which(!spcodes %in% result$central_part)]

# Print the results
print(result)





### Problematiche:

###OK#### PI_1883_EXP kl = 79 OKK risolto eliminando spazion in "RETE N2000"
# Error in `st_drop_geometry(read_sf(open_exp_file[[grep(sp, open_exp_file)]]))[, c("CellCode", "EXP", "NOTE_EXP", "RETEN2000")]`:
#   ! Can't subset columns that don't exist.
# ✖ Column `RETEN2000` doesn't exist.
# Run `rlang::last_trace()` to see where the error occurred.
# Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)
# > kl
# [1] 79

###OK#### PI_1468_EXP kl = 35 OKK risolto eliminando spazion in "RETE N2000"
# Error in `st_drop_geometry(read_sf(open_exp_file[[grep(sp, open_exp_file)]]))[, c("CellCode", "EXP", "NOTE_EXP", "RETEN2000")]`:
#   ! Can't subset columns that don't exist.
# ✖ Column `RETEN2000` doesn't exist.
# Run `rlang::last_trace()` to see where the error occurred.
# Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)

### PI_NEW1_EXP kl = 24 ORA è ok: problema nelle note. C'erano due note estese per la stessa nota nel file. Controllare manualmente NOTE_EXP
# Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
#   si tenta di selezionare più di un elemento in vectorIndex
# In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)

### PI_1413_EXP kl = 12 (Lycopodium manca) ORA è ok:caricato senza informazioni dagli esperti
### Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
### si tenta di selezionare meno di un elemento in get1index
### In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


### PI_6216_EXP kl = 21 #### ORa ok. C'erano due mappe con lo stesso nome nella cartella di Chiara. Ho tenuto quella nella cartella "Briofite"
# Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
#   si tenta di selezionare più di un elemento in vectorIndex
# In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


### PI_1409_EXP kl = 22 Ok. La mappa di CHiara non c'era. Messe quelle regionali
# Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
#   si tenta di selezionare meno di un elemento in vectorIndex
# In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


### PI_6909_EXP kl = 41 La mappa di CHiara non c'era. Messe quelle regionali
# Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
#   si tenta di selezionare meno di un elemento in get1index
# In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


# kl = 118 "PI_NEW3_EXP"
# Errore in open_exp_file[[grep(sp, open_exp_file)]] : 
#   si tenta di selezionare meno di un elemento in get1index
# In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


lista_specie_val <- read_xlsx("C:/Users/daniele.deangelis/Downloads/Specie VR in ordine di codice.xlsx", 2)
kodici <- lista_specie_val$Codice
length(kodici)

which(!kodici %in% spcodes)
#"1516" "1832" sono ExP




# ##############------------------------------- SPLIT MAPS BACK INTO REGIONAL AND POPULATE THE DB WOTH THE EXP, NOTE_EXP, RETEN200, SINTESI2 COLUMNS ---------------------------------------###########################
# 
# ### PER OGNI REGIONE: SELEZIONO LE RIGHE REGIONALI DALLA MAPPA NAZIONALE
# map_exp_reg <- collapsed_df[grep("TOS", collapsed_df$REG_AMM),]
# 
# #popolo la colonna EXP con dati simulati
# map_exp_reg[map_exp_reg$REG_AMM == "LAZTOS","EXP"] <- sample(0:1, nrow(map_exp_reg[map_exp_reg$REG_AMM == "LAZTOS",]), replace = TRUE) #simulo alcuni dati
# map_exp_reg[map_exp_reg$REG_AMM == "LAZTOS","EXP"]
# 
# ### 
# schema <- "TOS"
# table_name <- "AN_5358_TOS"
# regional_table_data <- dbGetQuery(con, paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema, "\".", "\"", table_name, "\""))
# regional_table_data$EXP <- map_exp_reg$EXP
# 
# 
# # Define the schema, table, and column names
# schema <- "TOS"
# table_name <- "AN_5358_TOS"
# column_name <- paste0("\"", "EXP", "\"")
# 
# 
# 
# ##### ------- Add a new column to the existing table ----- ######
# # Step 1: Add a new column to the existing table
# query_add_column <-  paste0("ALTER TABLE", 
#                             "\"", schema, "\".", 
#                             "\"", table_name, "\"",
#                             " ADD COLUMN ", column_name, " integer;
#                             ")
# 
# dbExecute(con, query_add_column)
# 
# # Step 2. Create a vector with the values to populate the new column
# new_column_values <-  regional_table_data$EXP # Replace with your values
# #new_column_values <- ifelse(is.na(new_column_values), "NULL" , new_column_values)
# 
# 
# (query_grant_permission <- paste0("GRANT INSERT (", column_name, ") ON ", 
#                                   "\"", schema, "\".", 
#                                   "\"", table_name, "\"",
#                                   " TO repdirhab;"))
# dbExecute(con, query_grant_permission)
# 
# # Step 3: Populate the new column with values from the vector
# (query_update_column <- paste0("INSERT INTO ",
#                                "\"", schema, "\".", 
#                                "\"", table_name, "\" (", 
#                                column_name, ") VALUES ($1);"))
# 
# for (value in new_column_values) {
#   if (is.na(value)) {
#     dbExecute(con, query_update_column, list(999)) #uso 999 perché non riesco a definire NA, NULL, o emtpy values
#   } else {
#     dbExecute(con, query_update_column, list(value))
#   }
# }
# 
# regional_table_data <- dbGetQuery(con, paste0("SELECT *, ST_AsText(the_geom) AS geometry FROM", "\"", schema, "\".", "\"", table_name, "\""))
# regional_table_data$EXP
# 
# 
# 
# 
# #-----#
# 
# # Define the schema, table, and column names
# schema <- "TOS"
# table_name <- "AN_5358_TOS"
# column_name <- column_name <- paste0("\"", "EXP", "\"")
# 
# 
# ##### ------- Add a new column to the existing table ----- ######
# # Step 1: Add a new column to the existing table
# query_add_column <-  paste0("ALTER TABLE", 
#                             "\"", schema, "\".", 
#                             "\"", table_name, "\"",
#                             " ADD COLUMN ", column_name, " integer;")
# 
# dbExecute(con, query_add_column)
# 
# # Step 2. Create a vector with the values to populate the new column
# new_column_values <-  regional_table_data$EXP # Replace with your values
# #new_column_values <- ifelse(is.na(new_column_values), "NULL" , new_column_values)
# 
# 
# (query_grant_permission <- paste0("GRANT INSERT (", column_name, ") ON ", 
#                                   "\"", schema, "\".", 
#                                   "\"", table_name, "\"",
#                                   " TO repdirhab;"))
# dbExecute(con, query_grant_permission)
# 
# 
# # Step 1: Add a new column to the existing table
# query_add_column <-  paste0("ALTER TABLE", 
#                             "\"", schema, "\".", 
#                             "\"", table_name, "\"",
#                             " ADD COLUMN ", column_name, " integer;")
# 
# dbExecute(con, query_add_column)
# 
# # Step 3: Populate the new column with values from the vector
# (query_update_column <- paste0("INSERT INTO ",
#                                "\"", schema, "\".", 
#                                "\"", table_name, "\" (", 
#                                column_name, ") VALUES ($1);"))
# 
# for (value in new_column_values) {
#   if (is.na(value)) {
#     dbExecute(con, query_update_column, list(999))
#   } else {
#     dbExecute(con, query_update_column, list(value))
#   }
# }
# 
# (tables2<-dbListTables(con))
# length(which("MA_1352_ABR" %in% tables2))
# 
# 
# 
# 
# #-----------------------------#
# 
# # Define the schema and table names
# schema <- "TOS"
# table_name <- "AN_5358_TOS"
# 
# # Get column names and their data types from newdata
# query <- paste0("SELECT column_name, data_type 
#                  FROM information_schema.columns 
#                  WHERE table_schema = 'TOS' AND table_name = 'newdata'")
# columns_info <- dbGetQuery(con, query)
# 
# # Iterate through column names and add them to table1
# for (i in 1:nrow(columns_info)) {
#   column_name <- columns_info$column_name[i]
#   data_type <- columns_info$data_type[i]
#   
#   # Construct the ALTER TABLE query
#   alter_query <- paste0("ALTER TABLE ", 
#                         "\"", schema, "\".", 
#                         "\"", table_name, "\"",
#                         "ADD COLUMN \"", column_name, "\" ", data_type)
#   
#   # Execute the query to add the column
#   dbSendQuery(con, alter_query)
# }
# 
# # Close the database connection

dbDisconnect(con)



