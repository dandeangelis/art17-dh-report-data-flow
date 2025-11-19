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
ckl <- readxl::read_xlsx("./data/Checklist/Art 17 checklist_v1.3_complete_2019-2024.xlsx",2) %>% filter(country == "IT")
ckl.h <- readxl::read_xlsx("./data/Checklist/Art 17 checklist_v1.3_complete_2019-2024.xlsx",3) %>% filter(country == "IT")

codici_specie <- as.character(unique(ckl$speciescode))
codici_habitat <- unique(ckl.h$habitatcode)

codicii<-c(codici_specie,codici_habitat)
codicii[which(duplicated(codicii))]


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

ckl <- readxl::read_xlsx("./data/Checklist/Art 17 checklist_v1.3_complete_2019-2024.xlsx",2) %>% filter(country == "IT")
piante_vascolari <-ckl$speciescode[ckl$`taxonomical group`=="Vascular plants"]
piante_non_vascolari <-ckl$speciescode[ckl$`taxonomical group`=="Non-vascular plants"]

# 7035	Aquilegia ophiolitica	new2
# 7036	Asplenium presolanense	new3
# 7041	Crocus ilvensis	new4
# 7073	Aquilegia lucensis 	new1
piante_vascolari[piante_vascolari == "7073"] <- "NEW1"
piante_vascolari[piante_vascolari == "7035"] <- "NEW2"
piante_vascolari[piante_vascolari == "7036"] <- "NEW3"
piante_vascolari[piante_vascolari == "7041"] <- "NEW4"

library(tidyverse)
map_tab_spec <- tables_ %>%
  separate(table_name, into = c("group", "code", "region"), sep = "_") %>%
  filter(group %in% c("PI"))

tab_to_check <- tables_$table_name

# spcodes <- unique(map_tab_spec$code)
# spcodes <- c("1657", "1749", "1849", "1866") #plants


listval_sintesireg <- list()
listval_sintesi1 <- list()

#c(12, 21, 22, 24, 41, 118)

# 7035	Aquilegia ophiolitica	new2
# 7036	Asplenium presolanense	new3
# 7041	Crocus ilvensis	new4
# 7073	Aquilegia lucensis 	new1
# piante_vascolari[piante_vascolari == "7073"] <- "NEW1"
# piante_vascolari[piante_vascolari == "7035"] <- "NEW2"
# piante_vascolari[piante_vascolari == "7036"] <- "NEW3"
# piante_vascolari[piante_vascolari == "7041"] <- "NEW4"


# spcodes_excl = c("1431","6176","1674",
#             "1630","1474","1646","NEW1",
#             "6269","1558","1548",
#             "1555","1613","1498",
#             "1494","4071","1791",
#             "1798","6909","4091",
#             "NEW4","1546","4092",
#             "1502","6947","1661",
#             "1547","1467","1591",
#             "6217","6288","1768",
#             "1790","6281","6223",
#             "1634","1642","1643",
#             "1715","4114","1710",
#             "1572","1458","1905",
#             "2097","6950","1531",
#             "1608","1525","1527",
#             "1530","1522","1461",
#             "1465","6994")



# codes_file_valeria <- c(
#   "1378", "1379", "1381", "1384", "1386", "1387", "1395", "1400", "1409", "1413",
#   "1415", "1419", "1426", "1428", "1429", "1431", "1443", "1458", "1461", "1465",
#   "1467", "1468", "1474", "1479", "1480", "1494", "1496", "1498", "1502", "1516",
#   "1522", "1524", "1525", "1527", "1530", "1531", "1545", "1546", "1547", "1548",
#   "1555", "1558", "1572", "1581", "1583", "1591", "1604", "1608", "1613", "1627",
#   "1628", "1629", "1630", "1634", "1642", "1643", "1646", "1656", "1657", "1661",
#   "1674", "1689", "1710", "1714", "1715", "1725", "1749", "1750", "1751", "1762",
#   "1763", "1764", "1768", "1790", "1791", "1798", "1832", "1849", "1866", "1873",
#   "1876", "1880", "1883", "1897", "1898", "1900", "1902", "1903", "1905", "2097",
#   "4066", "4068", "4071", "4091", "4092", "4096", "4104", "4114", "6166", "6176",
#   "6216", "6217", "6223", "6269", "6281", "6282", "6288", "6909", "6947", "6950",
#   "6955", "6985", "6989", "6994", "7004", "7010", "7035", "7036", "7041", "7073"
# )
#spcodes[which(!spcodes %in% codes_file_valeria)]
#saltata specie 1516 e 1832 perché EXp

spcodes <- unique(c(piante_vascolari, piante_non_vascolari))
spcodes <- spcodes[!spcodes %in% c("1376","1377")]

codicii[which(duplicated(codicii))] %in% spcodes

start <- Sys.time()
length(spcodes)

for(kl in 69:length(spcodes)){
  
  national_tables <- NULL
  
  sp = spcodes[kl]
  
  group <- unique(ckl[ckl$speciescode==sp,"taxonomical group"])
  gruppo <- "PI"
  my_map_name <- paste0(gruppo, "_", sp, "_", "FASE3")
  print(paste0("Processing map:", "  ", my_map_name))
  spname <- as.character(unique(ckl[ckl$speciescode==sp,"species name for  Article 17 reporting"]))
  
  # Initialize a list to store aggregated data
  national_tables <- list()
  #select all tables of a species by code
  tables <- tables_[grep(sp, tables_$table_name),]
  tables <- tables %>% filter(!grepl("HAB_", tables$table_name))
  
  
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
      non_region_cols <- setdiff(names(data), regioni)
      data <-data[,c(non_region_cols, schema_tab)]
      
      
      note_column <- paste0("NOTE_", schema_tab)
      data <- data %>%
        mutate(
          MODF3 = case_when(
            # Condition where REGFASE1 is NA but schema_tab is NOT NA
            (is.na(REGFASE1) & !is.na(!!sym(schema_tab))) ~ "yes",
            # Condition where REGFASE1 and schema_tab are both not NA but different
            (!is.na(REGFASE1) & !is.na(!!sym(schema_tab)) & REGFASE1 != !!sym(schema_tab)) ~ "yes",
            # Condition where one is NA and the other is not
            (xor(is.na(REGFASE1), is.na(!!sym(schema_tab)))) ~ "yes",
            # Condition where note_column is not empty
            (!is.na(!!sym(note_column)) & !!sym(note_column) != "") ~ "yes",
            
            # Default case: NA
            TRUE ~ NA_character_
          )
        )
      
      data$REGFASE1<-as.character(data$REGFASE1)
      data$REGFASE3 <-as.character(data[, paste0(schema_tab)])
      names(data)[names(data)=="RETEN2000"]<-paste0("N2000_",schema_tab)
      names(data)[names(data)=="REGFASE1"]<-paste0("REGF1_",schema_tab)
      names(data)[names(data)=="REGFASE3"]<-paste0("REGF3_",schema_tab)
      names(data)[names(data)=="NOTE_REG"]<-"NOTE_REGF1"
      names(data)[names(data)=="MODF3"]<-paste0("MODF3_",schema_tab)
      
      print(schema_tab)
      print(table(data$CODE_SP))
      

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
  regfase1 <- paste0("REGF1_", regioni)
  regfase3 <- paste0("REGF3_", regioni)
  modf3 <-  paste0("MODF3_", regioni)
  
  # Collapse data frame
  collapsed_df <- merged_sf %>%
    group_by(CELLCODE) %>%
    summarize(across(all_of( c("fid", "the_geom", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM", "GRUPPO", 
                               "NAME_SP", "CODE_SP", "IV_REPORT", "EXP", "NOTE_EXP", "NOTE_REGF1",
                               "SINTESI1","SINTESI2", "N2000_EXP", "CHECK_NOTE_EXP",
                               regioni, note_regioni, rn2000_regioni, regfase1, regfase3, modf3)), ~na.omit(.x)[1]),
              schema = paste(na.omit(schema), collapse = ", "))
  
  collapsed_df
  any(duplicated(collapsed_df$CELLCODE))
  
  ### COLLAPSE REGIONAL NOTES ###
  # Step 1: Find columns that start with "NOTE_"
  note_cols <- grep("^NOTE_", names(collapsed_df), value = TRUE)
  note_cols <- note_cols[!note_cols%in% c("NOTE_EXP","NOTE_REGF1")]
  # Loop through each column of the data frame
  for (col in note_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("NOTE_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$NOTE_REGF3 <- apply(st_drop_geometry(collapsed_df[,note_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  ### COLLAPSE REGFASE1 ###
  # Step 1: Find columns that start with "NOTE_"
  regf1_cols <- grep("REGF1_", names(collapsed_df), value = TRUE)
  # Loop through each column of the data frame
  for (col in regf1_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("REGF1_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$REGF1 <- apply(st_drop_geometry(collapsed_df[,regf1_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  ### COLLAPSE REGFASE3 ###
  # Step 1: Find columns that start with "NOTE_"
  regf3_cols <- grep("REGF3_", names(collapsed_df), value = TRUE)
  # Loop through each column of the data frame
  for (col in regf3_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("REGF3_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$REGF3 <- apply(st_drop_geometry(collapsed_df[,regf3_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  #View(collapsed_df[,c("IV_REPORT", "VEN", "SINTESI1", "EXP", "REGF1", "REGF3", "REGF1_VEN", "REGF3_VEN")])
  
  
  ### COLLAPSE MODF3 ###
  # Step 1: Find columns that start with "NOTE_"
  modf3_cols <- grep("MODF3_", names(collapsed_df), value = TRUE)
  # Loop through each column of the data frame
  for (col in modf3_cols) {
    # Get the suffix from the column name after the first underscore
    suffix <- paste0("[", sub("MODF3_", "", col), "]")
    
    # Apply the transformation only to non-empty and non-NA values
    collapsed_df[[col]] <- ifelse(!is.na(collapsed_df[[col]]) & collapsed_df[[col]] != "NA" & collapsed_df[[col]] != "", 
                                  paste0(st_drop_geometry(collapsed_df)[[col]], " ", suffix), 
                                  collapsed_df[[col]])
  }
  
  collapsed_df$MODF3 <- apply(st_drop_geometry(collapsed_df[,modf3_cols]), 1, function(row) {
    # Filter out NA, empty strings, and NULL values
    valid_values <- row[!is.na(row) & row != "" & !is.null(row)]
    # Concatenate the valid values with ";"
    paste(valid_values, collapse = "; ")
  })
  
  ### COLLAPSE REGIONAL RNAT2000 ###
  # Step 1: Find columns that start with "NOTE_"
  rnat_cols <- grep("^N2000", names(collapsed_df), value = TRUE)
  rnat_cols <- rnat_cols[rnat_cols!="N2000_EXP"]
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
  
  collapsed_df$SINTESI_REGF3 <- 
    ifelse(is.na(collapsed_df$IV_REPORT) & collapsed_df$SINTESI_REG == 0, "DEL",
           ifelse(is.na(collapsed_df$IV_REPORT) & collapsed_df$SINTESI_REG == 1, "NEW",
                  ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 1, "CONF",
                         ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 0, "DEL",
                                ifelse(collapsed_df$SINTESI_REG == 2, "DUB",
                                       ifelse(collapsed_df$IV_REPORT == 1 & collapsed_df$SINTESI_REG == 888, "OLD", "WRONG"))))))
  
  
  
  #plot(collapsed_df$geometry, col=as.factor(collapsed_df$SINTESI1))
  
  #dbWriteTable(con, name = "collapsed_df", value = collapsed_df, overwrite = TRUE)
  
  # collapsed_df$EXP <- as.integer(NA)
  # collapsed_df$NOTE_EXP <- as.character(NA)
  # collapsed_df$N2000_EXP <- as.character(NA)
  
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), note_cols)]
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), rnat_cols)]
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), regf1_cols)]
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), regf3_cols)]
  collapsed_df <- collapsed_df[, setdiff(names(collapsed_df), modf3_cols)]
  
  names(collapsed_df)[names(collapsed_df)=="SINTESI_REG"] <- "SINTESI0"
  
  st_crs(collapsed_df) <- st_crs(basegrid)

 
  ###CREO COLONNA SINTESI3 (come SINTESI2, ma controllo i campi potenzialmente aggiornati dall regioni)
  collapsed_df <- collapsed_df %>%
    mutate(SINTESI3 = case_when(
      SINTESI_REGF3 %in% c("OLD") & EXP == "1" ~ "CONF",  #1
      SINTESI_REGF3 %in% c("CONF") & EXP == "1" ~ "CONF", #2
      SINTESI_REGF3 %in% c("NEW") & EXP == "1" ~ "NEW",   #3
      SINTESI_REGF3 %in% c("DEL") & EXP == "1" ~ "CHECK", #4
      
      #(is.na(EXP) | EXP == "") & (!is.na(NOTE_EXP) & !NOTE_EXP %in% c("NA", "NULL")) ~ "CHECK_NOTE_EXP", #18 (non inserito in SINTESI2; è solo una regola di colorazione)
      
      (is.na(SINTESI_REGF3) | SINTESI_REGF3 %in% c("")) & EXP == "1" ~ "NEW_EXP", #5
      
      SINTESI_REGF3 %in% c("OLD") & EXP == "0" ~ "DEL_EXP", #6
      SINTESI_REGF3 %in% c("DEL") & EXP == "0" ~ "DEL",    #9
      SINTESI_REGF3 %in% c("CONF") & EXP == "0" ~ "CHECK", #7
      SINTESI_REGF3 %in% c("NEW") & EXP == "0" ~ "CHECK",  #8
      
      (is.na(SINTESI_REGF3) | SINTESI_REGF3 %in% c("")) & EXP == "0" ~ NA_character_, #10
      
      SINTESI_REGF3 %in% c("OLD") & (is.na(EXP) | EXP == "") ~ "OLD", #11
      SINTESI_REGF3 %in% c("CONF") & (is.na(EXP) | EXP == "") ~ "CONF", #12
      SINTESI_REGF3 %in% c("NEW") & (is.na(EXP) | EXP == "") ~ "NEW",   #13
      SINTESI_REGF3 %in% c("DEL") & (is.na(EXP) | EXP == "") ~ "DEL",   #14
      
      SINTESI_REGF3 %in% c("DUB") & EXP == "0" ~ "DEL", #16
      SINTESI_REGF3 %in% c("DUB") & EXP == "1" ~ "CONF", #17
      SINTESI_REGF3 %in% c("DUB") & (is.na(EXP) | EXP == "") ~ "DUB", #19
      
      TRUE ~ NA_character_ #15
    ))
  
 
  collapsed_df <- collapsed_df %>%
    mutate(V_REPORT = case_when(
      #CELLE ACCESE IN ACCORDO TRA REGIONE ED ESPERTO
      # Condition 1: SINTESI3 is one of OLD, CONF, NEW, NEW_EXP
      SINTESI3 %in% c("OLD", "CONF", "NEW", "NEW_EXP") ~ 1L,
      
      #PRENDO IL DATO DELLA REGIONE SE LA CELLA E' CHECK E LA REGIONE HA EDITATO I CAMPI FASE3
      # Condition 2: SINTESI3 is CHECK AND MODF3 contains at least one "yes" 
      # AND SINTESI_REGF3 is OLD, NEW, or CONF
      SINTESI3 == "CHECK" & grepl("\\byes\\b", MODF3) & SINTESI_REGF3 %in% c("OLD", "NEW", "CONF") ~ 1L,
      
      #PRENDO IL DATO DELL'ESPERTO  SE LA CELLA E' CHECK E LA REGIONE NON HA EDITATO I CAMPI FASE3
      # Condition 3: SINTESI3 is CHECK AND MODF3 does NOT contain "yes" AND EXP = 1
      SINTESI3 == "CHECK" & !grepl("\\byes\\b", MODF3) & EXP == 1 ~ 1L,
      
      # Default case: NA (or another value if needed)
      TRUE ~ NA_integer_
    ))
  
  collapsed_df <- collapsed_df %>% select(c("fid", "CELLCODE","EOFORIGIN", "NOFORIGIN", 
                                            "REG_BIO", "REG_AMM", "GRUPPO", "NAME_SP", "CODE_SP", "IV_REPORT", 
                                            all_of(regioni), 
                                            "REGF1", "NOTE_REGF1", "SINTESI1", "EXP", "NOTE_EXP", 
                                            "SINTESI2", "REGF3", "NOTE_REGF3", "SINTESI3", "N2000_REG", "N2000_EXP",
                                            "CHECK_NOTE_EXP", "MODF3", "V_REPORT"))
  
  print(table(collapsed_df$SINTESI3))
  listval_sintesi1[[kl]]<-c(sp, table(collapsed_df$SINTESI3))
  
  collapsed_df$GRUPPO <- ifelse(!is.na(collapsed_df$CODE_SP) & collapsed_df$CODE_SP %in% piante_vascolari, "Vascular plants",collapsed_df$GRUPPO)
  collapsed_df$GRUPPO <- ifelse(!is.na(collapsed_df$CODE_SP) & collapsed_df$CODE_SP %in% piante_non_vascolari, "Non-vascular plants",collapsed_df$GRUPPO)
  collapsed_df$CODE_SP <- sp
  collapsed_df$NAME_SP <- spname
  
  #############################################
  # EXPORT IN SEVERAL FORMATS
  ### FILENAME
  # filename_to_export <- paste0("./data/Mappe_Distribuzione_per_Regione/MAPPE_EXP/new/",
  #                              my_map_name,
  #                              "_exp.geojson")
  
  
  outpath <- "./data/Mappe_Distribuzione_per_Regione/MAPPE_FINE_FASE3/flora_all/"
  
  #CSV
  # write.csv(collapsed_df, paste0(outpath,my_map_name,".csv"))
  
  #SHP
  if(!any(duplicated(collapsed_df$CELLCODE))){
  collapsed_df$fid <-1:nrow(collapsed_df)
  write_sf(collapsed_df, paste0(outpath,my_map_name,".gpkg"), append = F, delete_layer = T)}else{
    print("ATTENZIONE DUPLICATI IN ", my_map_name)
  }
  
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
   
  #  # ----------------------------------------------------------------------- #
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  #  # WARNING !!!!!!!!!!!!!!!!!!! Write the new grid cells to the PostGIS table
  #  
  #  suffix_map  <- sub("_.*", "", my_map_name)
  #  schema_expert <- 
  #    ifelse(spcodes[kl] %in% codici_odonati, "OD",
  #           ifelse(spcodes[kl] %in% c("NEW1", "NEW2", "NEW3", "NEW4"), "PI",
  #                  ifelse(suffix_map %in% c("PE"), "PE",
  #                         ifelse(suffix_map %in% c("MA"), "MA",
  #                                ifelse(suffix_map %in% c("IN"), "OI",
  #                                       ifelse(suffix_map %in% c("AN", "RE"), "AR",
  #                                              ifelse(suffix_map %in% c("PI"), "PI",
  #                                                     ifelse(suffix_map %in% c("HAB"), "HAB",
  #                                                            ifelse(suffix_map %in% c("MAR"), "HSM", "NA")))))))))
  #  
  #  
  #  schema_expert <- paste0("EXP_", schema_expert)
  #  print(schema_expert)
  #  print(my_map_name)
  #  
  # require(RPostgres)
  # conn <- dbConnect(Postgres(), dbname = dbname, host = host, port = port,
  #                   user = user, password = password)
  # collapsed_df <- st_cast(collapsed_df, "MULTIPOLYGON")
  # st_write(obj = collapsed_df, dsn = conn, Id(schema=schema_expert, table = my_map_name), delete_layer = T)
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

finish <- Sys.time() #55 secs (più di sei ore per 489 mappe)
finish - start
listval_sintesi3<-listval_sintesi1
listval_sintesi3

##############------------------------------- END OF AGGREGATE NATIONAL MAPS ---------------------------------------###########################

saveRDS(listval_sintesi3,"listval_sintesi_flora_all.rds")
listval_sintesi1<-readRDS("listval_sintesi_flora_all.rds")


library(dplyr)
library(tidyr)
library(purrr)

# Convert the list into a data frame
df <- map_dfr(listval_sintesi1, function(x) {
  tibble(sp = x[1], Group = names(x[-1]), Count = as.numeric(x[-1]))
})

# Reshape into wide format
df_wide <- df %>%
  pivot_wider(names_from = Group, values_from = Count, values_fill = list(Count = 0)) %>%
  arrange(sp)
View(df_wide)

names(df_wide)[1]<-"speciescode"
ckl$speciescode <- as.character(ckl$speciescode)
cklu <- ckl %>%
  select("speciescode","taxonomical group","species name for  Article 17 reporting", "AnnexII", "AnnexV")%>%
  distinct(speciescode,"taxonomical group", .keep_all = TRUE)

jjj <- left_join(df_wide, cklu, by="speciescode")
writexl::write_xlsx(jjj, "Sintesi3_mappe_flora.xlsx")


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





