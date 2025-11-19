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

NOTE_IVR <- readRDS("./data/Note IV Report/TABELLE_ATTRIBUTI_FAUNA_CON_NOTE_IV_REPORT.rds")
NOTE_IVR <- NOTE_IVR %>% filter(CODE != "1352")
NOTE_IVR$CODE <- as.factor(NOTE_IVR$CODE)
levels(NOTE_IVR$CODE)[levels(NOTE_IVR$CODE)=="1352_old"] <- "1352"
levels(NOTE_IVR$CODE)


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

query <- "SELECT schema_name FROM information_schema.schemata;"
schemas <- dbGetQuery(con, query)
print(schemas)

table(substr(dbListTables(con),0,3))/21
#RPostgreSQL::dbDisconnect(con)

last_three <- substr(tables, nchar(tables)-3, nchar(tables))
table(last_three)

# check that all species/habitats are in the list
tables







#### ESTRAI INFORMAZIONI DA VERIFICHE COERENZA (Population D) ####
library(readxl)

# Function to read Excel files and select specific columns
read_excel_and_select_columns <- function(file_path, columns_to_keep) {
  data <- readxl::read_excel(file_path)
  data$CODEVR <- gsub("_PopD_Check.xlsx", "", basename(file_path))
  subset_data <- data[, columns_to_keep, drop = FALSE] # Keep only specified columns
  return(subset_data)
}

# Function to recursively list all Excel files in a directory and its subdirectories
list_all_excel_files <- function(directory) {
  files <- list.files(directory, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE)
  return(files)
}

# Directory containing Excel files
directory <- "./data/Verifica_coerenza/Verifica_coerenza_final/"

# Columns to keep in each Excel file
columns_to_keep <- c("CELLCODE", "EOFORIGIN",	"NOFORIGIN",	"REG_BIO",	"REG_AMM", "AZIONE_SUGGERITA",	"MOTIVAZIONE", "NOTE_AGGIUNTIVE", "CODEVR")

# List all Excel files recursively
excel_files <- list_all_excel_files(directory)

# Read Excel files and select specific columns
data_list <- lapply(excel_files, function(file) {
  read_excel_and_select_columns(file, columns_to_keep)
})



# Row-bind the data.frames
popDcheck<-bind_rows(data_list)

popDcheck$MOTIVAZIONE <- as.factor(popDcheck$MOTIVAZIONE)
levels(popDcheck$MOTIVAZIONE) <- c("Altro", 
                                   "Da eliminare per assenza di habitat idoneo",
                                   "Da eliminare per mancanza segnalazioni nella cella (post 2000)",
                                   "Da mantenere per presenza di nuove segnalazioni nella cella",
                                   "Da mantenere per presenza significativa di altri siti con popolazioni diverse da D",
                                   "Non valutabile per assenza di elementi")

popDcheck$MOTIVAZIONE2 <- ifelse(
  !is.na(popDcheck$NOTE_AGGIUNTIVE),
  paste(popDcheck$MOTIVAZIONE, popDcheck$NOTE_AGGIUNTIVE, sep = "; "),
  paste(popDcheck$MOTIVAZIONE)
)
 
names(popDcheck)[names(popDcheck)=="AZIONE_SUGGERITA"]<-"EXP"
names(popDcheck)[names(popDcheck)=="MOTIVAZIONE2"]<-"NOTE_EXP"

# Replace Mantenere = 1, Eliminare = 0, "Non valutabile" = 2
table(popDcheck$EXP)
popDcheck$EXP[popDcheck$EXP == "Mantenere"] <-1
popDcheck$EXP[popDcheck$EXP == "Eliminare"] <-0
popDcheck$EXP[popDcheck$EXP == "Non valutabile"] <-NA
table(popDcheck$EXP)


# popDcheck$CODEVR[popDcheck$CODEVR=="1084_6966"] <- "1084"
# popDcheck$CODEVR[popDcheck$CODEVR=="1163_6965"] <- "1163"


# table(popDcheck$EXP)
# table(popDcheck$CODEVR)
# head(sort(table(popDcheck$NOTE_EXP)))




##############------------------------------- AGGREGATE NATIONAL MAPS ---------------------------------------###########################
### GET ALL SCHEMA NAMES
# Query to select schema names
query <- "SELECT schema_name FROM information_schema.schemata;"
# Execute the query
dbGetQuery(con, query)


# Get a list of all tables in all schemas
query <- "SELECT table_schema, table_name FROM information_schema.tables WHERE table_type = 'BASE TABLE' 
AND table_schema NOT IN ('information_schema', 'pg_catalog', 'public','EXP',    'EXP_PE', 'EXP_MA', 'EXP_OD', 'EXP_OI', 'EXP_AR', 'EXP_PI', 'EXP_HAB', 'EXP_HSM') 
AND table_name NOT IN ('newdata','temp_merged_table')"

query2 <- "SELECT table_schema, table_name FROM information_schema.tables WHERE table_type = 'BASE TABLE' 
AND table_schema IN ('EXP_PE', 'EXP_MA', 'EXP_OD', 'EXP_OI', 'EXP_AR', 'EXP_PI', 'EXP_HAB', 'EXP_HSM') 
AND table_name NOT IN ('newdata','temp_merged_table')"
tables_exp <- dbGetQuery(con, query2)
library(tidyverse)
map_tab_spec2 <- tables_exp %>%
  separate(table_name, into = c("group", "code", "region"), sep = "_") %>%
  filter(group %in% c("MA", "RE", "AN", "IN", "PE"))
unique(map_tab_spec2$code)


tables_ <- dbGetQuery(con, query)
head(tables_, 30)
tail(tables_, 30)

regioni <- c("ABR", "BAS" , "CAL", "CAM", "EMR", "FVG", "LAZ", "LIG", "LOM", "MAR", "MOL", 
             "PAB", "PAT", "PIE", "PUG", "SAR", "SIC", "TOS", "UMB", "VAL", "VEN")


codici_odonati <-read_excel("./data/Mappe_Distribuzione_per_Regione/codici_odonati.xlsx")
codici_odonati <- unique(codici_odonati$codice)



library(tidyverse)
map_tab_spec <- tables_ %>%
  separate(table_name, into = c("group", "code", "region"), sep = "_") %>%
  filter(group %in% c("MA", "RE", "AN", "IN", "PE"))

tab_to_check <- tables_$table_name

spcodes <- unique(map_tab_spec$code)
#spcodes <- unique(popDcheck$CODEVR)

listval_sintesireg <- list()
listval_sintesi1 <- list()

start <- Sys.time()
length(spcodes)  

# which(spcodes == "4026")
#1:101 da fare
for(kl in 96:length(spcodes)){
  
  national_tables <- NULL
  
  sp = spcodes[kl]
  
  group <- unique(ckl[ckl$speciescode==sp,"taxonomical group"])
  gruppo <- ifelse(
    group %in% c("Arthropods", "Molluscs", "Other invertebrates"), "IN", ifelse(
      group %in% c("Mammals"), "MA", ifelse(
        group %in% c("Reptiles"), "RE", ifelse(
          group %in% c("Amphibians"), "AN", ifelse(
            group %in% c("Fish"), "PE", NA)))))
  
  my_map_name <- paste0(gruppo, "_", sp, "_", "EXP")
  print(paste0("Processing map:", "  ", my_map_name))
  
  # Initialize a list to store aggregated data
  national_tables <- list()
  #select all tables of a species by code
  tables <- tables_[grep(paste0(gruppo, "_", sp), tables_$table_name),]

 
  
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
      ifelse(temp$IV_REPORT == 1 & all(is.na(temp2)), 888, # se TUTTI i valori nelle colonne di pertinenza regionale sono NA e la colonna IV Report contiene una presenza (1), contrassegnamo la cella come presenza "vecchia" (OLD)
             ifelse(any(data.frame(temp2) == 1, na.rm=T), 1, # se QUALUNQUE valore nelle colonne di pertinenza regionale è 1, consideriamo la specie presente (NEW or CONF)
                    ifelse(!is.na(all(rowSums(temp2) == 0)), 0,  # se TUTTI i valori nelle colonne di pertinenza regionale sono 0, consideriamo la cella come da spegnere (DEL)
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
  
  #print(table(collapsed_df$SINTESI1))
  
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
  exp_file <- popDcheck[popDcheck$CODEVR == sp,c("CELLCODE","EXP","NOTE_EXP")]
  names(exp_file)<-toupper(names(exp_file))
  
  collapsed_df$GRUPPO <- paste(group)
  
  collapsed_df <- collapsed_df %>%
    left_join(exp_file, by = "CELLCODE")
  
  collapsed_df$fid <- 1:nrow(collapsed_df)
  collapsed_df <- collapsed_df %>% select(-the_geom)
  collapsed_df <- collapsed_df %>% rename(the_geom = geometry)
  st_geometry(collapsed_df) <- collapsed_df$the_geom
  collapsed_df <- collapsed_df %>% select(-SINTESI0)
  collapsed_df$RETEN2000 <- NA
  
  #--
  #View(collapsed_df[,c("CELLCODE","EXP","NOTE_EXP")])
  
  ##### NOTE IV REPORT ###########################
  
  NOTE_IVR_s <- NOTE_IVR %>% filter(CODE == sp)
  #NOTE_IVR_s <- NOTE_IVR %>% filter(CODE == sp & (!is.na(NOTE_REG4R) | !is.na(NOTE_SOC4R)))
  
  collapsed_df <- collapsed_df %>%
    left_join(NOTE_IVR_s %>% select(CELLCODE, NOTE_REG4R), by = "CELLCODE") %>%
    mutate(NOTE_IVREG = NOTE_REG4R) %>%
    select(-NOTE_REG4R)  # Optionally remove the NOTE_REG column after the join
  
  collapsed_df <- collapsed_df %>%
    left_join(NOTE_IVR_s %>% select(CELLCODE, NOTE_SOC4R), by = "CELLCODE") %>%
    mutate(NOTE_IVEXP = NOTE_SOC4R) %>%
    select(-NOTE_SOC4R)  # Optionally remove the NOTE_REG column after the join
  
  if (any(duplicated(collapsed_df$CELLCODE))) {print(spcodes[kl])}
  if (any(duplicated(collapsed_df$fid))) {print(spcodes[kl])}

  #View(collapsed_df[,c("CELLCODE","EXP","NOTE_EXP","NOTE_IVEXP","NOTE_IVREG)])
  # collapsed_df$NOTE_IVREG <- as.character("prova")
  # collapsed_df$NOTE_IVEXP <- as.character("prova")
  ####
  
  # Convert Encoding of Problematic Columns
  collapsed_df <- collapsed_df %>%
    mutate(across(where(is.character), ~ iconv(.x, from = "LATIN1", to = "UTF-8")))
 
  # #############################################
  # # EXPORT IN SEVERAL FORMATS
  # ### FILENAME
  # # filename_to_export <- paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/new/",
  # #                              my_map_name,
  # #                              "_exp.geojson")
  # 
  # 
  # outpath <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/prova_exp/fauna/"
  # 
  # #CSV
  # # write.csv(collapsed_df, paste0(outpath,my_map_name,".csv"))
  # 
  # #SHP
  # write_sf(collapsed_df, paste0(outpath,my_map_name,".gpkg"), append = F, delete_layer = F)
  # 
  # # #ZIP
  # #  # Create a list of files in the shapefile directory
  # #  shapefile_files <- list.files("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/prova_exp/", full.names = T)
  # #  # Define the path to your shapefile directory
  # #  shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/"
  # #  #Set the name for the output zip file
  # #  output_zip <- paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/",  my_map_name)
  # #  #Add each shapefile component to the zip file
  # #  zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
  # #     zip = "C://Program Files//7-Zip//7Z")
  # #  #Optionally, remove the unzipped shapefile components
  # #  file.remove(shapefile_files)
  # 
  # 
  # 
  # # ----------------------------------------------------------------------- #
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  # 
  # suffix_map  <- sub("_.*", "", my_map_name)
  # schema_expert <-
  #   ifelse(spcodes[kl] %in% codici_odonati, "OD",
  #           ifelse(spcodes[kl] %in% c("NEW1", "NEW2", "NEW3", "NEW4"), "PI",
  #             ifelse(suffix_map %in% c("PE"), "PE",
  #                 ifelse(suffix_map %in% c("MA"), "MA",
  #                        ifelse(suffix_map %in% c("IN"), "OI",
  #                               ifelse(suffix_map %in% c("AN", "RE"), "AR",
  #                                      ifelse(suffix_map %in% c("PI"), "PI",
  #                                             ifelse(suffix_map %in% c("HAB"), "HAB",
  #                                                    ifelse(suffix_map %in% c("MAR"), "HSM", "NA")))))))))
  # 
  # schema_expert <- paste0("EXP_", schema_expert)
  # 
  # print(schema_expert)
  # print(my_map_name)
  # 
  # require(RPostgres)
  # conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port,
  #                   user = user, password = password)
  # collapsed_df <- st_cast(collapsed_df, "MULTIPOLYGON")
  # 
  # 
  # ### this writes the table on the DB after checking if the map already exists
  # if(!my_map_name %in% tab_to_check){
  # st_write(obj = collapsed_df, dsn = conn, Id(schema=schema_expert, table = my_map_name), delete_layer = F)
  # }else{print(paste0("Non ho caricato ", my_map_name))}
  # 
  # 
  # # Query to get geometry types of all tables in the schema
  # query <- sprintf("
  # SELECT f_table_name AS table_name, type AS geometry_type
  # FROM geometry_columns
  # WHERE f_table_schema = '%s';",
  #                  schema_expert)
  # tab<-dbGetQuery(con, query)
  # tab[grep(sp,tab$table_name),]
  # 
  # # Alter table to change geometry type to MULTIPOLYGON
  # alter_query <- paste0("ALTER TABLE ",
  #                       "\"", schema_expert, "\".", "\"", my_map_name, "\"",
  #                       " ALTER COLUMN the_geom TYPE geometry(MULTIPOLYGON, 3035) USING ST_SetSRID(the_geom, 3035);")
  # dbGetQuery(con, alter_query)
  # 
  # # Alter table to change RETEN2000 to TEXT
  # alter_query2 <- paste0("ALTER TABLE ",
  #                        "\"", schema_expert, "\".", "\"", my_map_name, "\"",
  #                        paste0(" ALTER COLUMN ","\"", "RETEN2000", "\"", "TYPE TEXT;"))
  # dbGetQuery(con, alter_query2)
  # 
  # 
  # # Query to get geometry types of all tables in the schema
  # query <- sprintf("
  # SELECT f_table_name AS table_name, type AS geometry_type
  # FROM geometry_columns
  # WHERE f_table_schema = '%s';",
  #                  schema_expert)
  # 
  # tab<-dbGetQuery(con, query)
  # tab[grep(sp,tab$table_name),]
  # 
  # # Add primary key to the existing table
  # add_primary_key_query <- sprintf("
  # ALTER TABLE \"%s\".\"%s\"
  # ADD PRIMARY KEY (%s);",
  #                                  schema_expert, my_map_name, "fid")
  # 
  # # Execute the query
  # dbExecute(con, add_primary_key_query)
  # 
  # # Revoke all permissions on the table
  # revoke_all_query <- sprintf("REVOKE ALL PRIVILEGES ON TABLE \"%s\".\"%s\" FROM %s;",
  #                             schema_expert, my_map_name, user)
  # dbExecute(con, revoke_all_query)
  # 
  # # Grant SELECT permission on the table
  # grant_select_query <- sprintf("GRANT SELECT ON TABLE \"%s\".\"%s\" TO %s;",
  #                               schema_expert, my_map_name, user)
  # dbExecute(con, grant_select_query)
  # 
  # # Grant specific permissions on the editable columns
  # editable_columns <- c("EXP", "NOTE_EXP", "RETEN2000")
  # for (column in editable_columns) {
  #   grant_column_query <- sprintf("GRANT UPDATE (%s) ON \"%s\".\"%s\" TO %s;",
  #                                 paste0("\"", column, "\""), schema_expert, my_map_name, user)
  #   dbExecute(con, grant_column_query)
  # }

  
}

#View(collapsed_df)
finish <- Sys.time()  # 1 ora e 15 mins per 212 mappe
finish - start

##############------------------------------- END OF AGGREGATE NATIONAL MAPS ---------------------------------------###########################

dbDisconnect(con)


### PROBLEMI RISCONTRATI ####
## kl = 96 (sp 1095 problemi: errore in st_write.sf(..., quiet = quiet, append = append, delete_layer = delete_layer) : failed writing to temporary file C:\Users\DANIEL~1.DEA\AppData\Local\Temp\Rtmp6NggTq\fileaa418db4966.gpkg)
## kl = 152 "MA_1352_EXP". Errore: COPY returned error : ERRORE:  sequenza di byte non valida per la codifica "UTF8": 0xe0 0x20 0x64 CONTEXT:  COPY MA_1352_EXP, linea 912; In aggiunta: Ci sono 50 o più avvertimenti (utilizza warnings() per visualizzare i primi 50)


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



