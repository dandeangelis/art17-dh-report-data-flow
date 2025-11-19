library(DBI)
library(RPostgres)
library(dplyr)
library(dbplyr)
library(RPostgreSQL)
library(sf)
library(DBI)
library(writexl)
library(readxl)

setwd("./data/Mappe_Distribuzione_per_Regione")
data_oggi <- gsub("-","",as.Date(Sys.time()))
ckl <- read_xlsx("./data/Checklist/Checklist art 17.xlsx",2)

#CONNECT TO DB -------------------#####

# Replace these values with your PostgreSQL connection details
dbname <- "replace_with_dbname"
host <- "replace_with_host"
port <- "replace_with_port"
user <- "replace_with_username" # ipla
password <- "replace_with_password" # "ipla2024"

# Create a connection to the PostgreSQL database
con <- dbConnect(dbDriver("PostgreSQL"),
                 dbname = dbname,
                 host = host,
                 port = port,
                 user = user,
                 password = password)

(tables_<-dbListTables(con))

modified_maps <- c()
# Function to extract the last three characters of each string
get_last_three_chars <- function(x) {
  # Ensure the string has at least three characters
  if (nchar(x) >= 3) {
    return(substr(x, nchar(x) - 2, nchar(x)))
  } else {
    return(x)
  }
}

# # Apply the function to each element in the vector
# #regs <- unique(sapply(tables_, get_last_three_chars))
# regs <- read.csv("regioni.csv")[,2]
# 
# for (r in 1:length(regs)){
#   reg = regs[r]
#   print(reg)
#   # Define your schema
#   schema <- reg
# 
# # Get all table names in the specified schema
# get_tables_query <- sprintf("
#   SELECT table_name
#   FROM information_schema.tables
#   WHERE table_schema = '%s';",
#                             schema)
# 
# tables <- dbGetQuery(con, get_tables_query)
# tables <- tables[!tables$table_name %in% c("temp_merged_table"),]
# 
# # Function to check REG column for non-NULL values
# check_emr_column <- function(table_name) {
#   query <- sprintf(paste0("
#     SELECT DISTINCT \"", schema , "\"
#     FROM \"%s\".\"%s\"
#     WHERE \"", schema,"\" IS NOT NULL;"),
#                    schema, table_name)
#   
#   emr_values <- dbGetQuery(con, query)
#   
#   if (nrow(emr_values) > 0) {
#     return(list(table = table_name, values = emr_values))
#   } else {
#     return(NULL)
#   }
# }
# 
# # Apply the function to all tables and collect results
# results <- lapply(tables, check_emr_column)
# results <- Filter(Negate(is.null), results)
# 
# # # Print the results
# # for (result in results) {
# #   cat(sprintf("Table: %s\n", result$table))
# #   print(result$values)
# #   cat("\n")
# # }
# 
# df<-data.frame()
# if (length(results) > 0) {
#   for (result in 1:length(results)) {
#     modified_maps[[length(modified_maps) + 1]] <- list(
#       table = results[[result]]$table,
#       values = results[[result]]$values
#     )
#   }
# 
# # # Save the results
# # if(length(results)>0){
# # for (result in 1:length(results)) {
# #  modified_maps <- c(modified_maps, results[[result]]$table)
# # }
# # }
# }
# }
# 
# # Close the connection
# dbDisconnect(con)
# 
# 
# ddff<-data.frame("maps" = modified_maps,
#            "action" = NA)
# 
# edit(ddff)



#### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### ####
#### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### 
#### UNISCI TUTTE LE RIGHE DELLE MAPPE CHE SONO STATE MODIFICATE NELLA COLONNA REG   #### #### 
#### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### ####
#### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### #### 

library(DBI)

# Read region names (schemas)
regs <- read.csv("regioni.csv")[,2]

PROCESS_STARTS <- Sys.time()

# Initialize an empty data frame to store combined results
combined_results <- data.frame()

# Loop through each schema
for (r in 1:length(regs)) {
  reg = regs[r]
  print(paste("Processing schema:", reg))
  
  # Define schema
  schema <- reg
  
  # Get all table names in the specified schema
  get_tables_query <- sprintf("
    SELECT table_name
    FROM information_schema.tables
    WHERE table_schema = '%s'
    AND table_name NOT LIKE '%%MAR_%%';",
                              schema)
  
  tables <- dbGetQuery(con, get_tables_query)
  tables <- subset(tables, table_name != "temp_merged_table")
  
  # Function to select non-NULL rows from the schema-named column
  get_non_null_rows <- function(table_name) {
    note_column <- sprintf("NOTE_%s", schema)
    query <- sprintf(paste0("
      SELECT * 
      FROM \"%s\".\"%s\"
      WHERE \"%s\" IS NOT NULL
      AND \"%s\" IS NOT NULL;"),
                     schema, table_name, schema)
    
    non_null_rows <- dbGetQuery(con, query)
    
    if (nrow(non_null_rows) > 0) {
      return(non_null_rows)
    } else {
      return(NULL)
    }
  }
  
  # Apply the function to all tables and collect non-null results
  results <- lapply(tables$table_name, get_non_null_rows)
  results <- Filter(Negate(is.null), results)  # Remove NULL results
  
  
  # Combine all non-NULL rows for the current schema into one data frame
  if (length(results) > 0) {
    
    schema_combined <- do.call(rbind, results)
    schema_combined$schema <- schema  # Add a column for the schema name
    names(schema_combined)[names(schema_combined)==reg] <- "REG"
    names(schema_combined)[names(schema_combined)==paste0("NOTE_",reg)] <- "NOTE_REG"
    
    # Combine with the overall results
    combined_results <- rbind(combined_results, schema_combined)
  }
}

combined_results$GRUPPO[is.na(combined_results$GRUPPO)] <- "Plants"


PROCESS_ENDS <- Sys.time()
(DURATION <- PROCESS_ENDS -PROCESS_STARTS) #<5min


writexl::write_xlsx(combined_results, paste0("Aggiornamento_Mappe_SpHab_Terrestri_", data_oggi, ".xlsx"))



#### MARINI


# Read region names (schemas)
regs <- read.csv("regioni.csv")[,2]

PROCESS_STARTS <- Sys.time()

# Initialize an empty data frame to store combined results
combined_results_mar <- data.frame()

# Loop through each schema
for (r in 1:length(regs)) {
  reg = regs[r]
  print(paste("Processing schema:", reg))
  
  # Define schema
  schema <- reg
  
  # Get all table names in the specified schema
  get_tables_query <- sprintf("
    SELECT table_name
    FROM information_schema.tables
    WHERE table_schema = '%s'
    AND table_name LIKE '%%MAR_%%';",
                              schema)
  
  tables <- dbGetQuery(con, get_tables_query)
  tables <- subset(tables, table_name != "temp_merged_table")
  
  # Function to select non-NULL rows from the schema-named column
  get_non_null_rows <- function(table_name) {
    note_column <- sprintf("NOTE_%s", schema)
    query <- sprintf(paste0("
      SELECT * 
      FROM \"%s\".\"%s\"
      WHERE \"%s\" IS NOT NULL
      AND \"%s\" IS NOT NULL;"),
                     schema, table_name, schema)
    
    non_null_rows <- dbGetQuery(con, query, note_column)
    
    if (nrow(non_null_rows) > 0) {
      return(non_null_rows)
    } else {
      return(NULL)
    }
  }
  
  # Apply the function to all tables and collect non-null results
  results <- lapply(tables$table_name, get_non_null_rows)
  results <- Filter(Negate(is.null), results)  # Remove NULL results
  
  
  # Combine all non-NULL rows for the current schema into one data frame
  if (length(results) > 0) {
    
    schema_combined <- do.call(rbind, results)
    schema_combined$schema <- schema  # Add a column for the schema name
    names(schema_combined)[names(schema_combined)==reg] <- "REG"
    names(schema_combined)[names(schema_combined)==paste0("NOTE_",reg)] <- "NOTE_REG"
    
    # Combine with the overall results
    combined_results_mar <- rbind(combined_results_mar, schema_combined)
  }
}

PROCESS_ENDS <- Sys.time()
(DURATION <- PROCESS_ENDS -PROCESS_STARTS) #10 min

combined_results_mar$GRUPPO[is.na(combined_results_mar$GRUPPO)] <- "Plants"



#----
# The combined_results now contains rows from all schemas where the schema-named column is not NULL
# Example: Display or further process the combined results
print(combined_results_mar)


#-----
writexl::write_xlsx(combined_results_mar, paste0("Aggiornamento_Mappe_SpHab_Marini_", data_oggi, ".xlsx"))

combined_results_m <- readxl::read_xlsx(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Marini_", data_oggi, ".xlsx"), 1)
combined_results_i <- readxl::read_xlsx(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Terrestri_", data_oggi, ".xlsx"), 1)


table(combined_results_i$schema)
table(combined_results_m$schema)

with(subset(combined_results_i, schema == "TOS"), table(CODE_SP))

bas <- combined_results_i[combined_results_i$schema == "BAS",]
length(unique(bas$CODE_SP))
#visualizza celle da spegnere
#View(combined_results_i[combined_results_i$REG %in% c("0"),])


#visualizza celle con valori diversi da 0 e 1
#View(combined_results_i[!combined_results_i$REG %in% c("0","1"),])

# d1<-data.frame(table(combined_results_i$schema))
# d2<-data.frame(table( combined_results$GRUPPO,combined_results_i$schema))
# write_xlsx(d2, "TabellaConta_Mappe_SpHab_Terrestri_perGruppo_26Set24.xlsx")


df_count <- combined_results_i %>%
  count(schema, GRUPPO, NAME_SP, CODE_SP)

table(df_count$schema)
length(table(df_count$schema))


df_count$GRUPPO <- ifelse(df_count$GRUPPO == "NA", "Plants", df_count$GRUPPO)
write_xlsx(df_count, paste0("Conta_Mappe_SpHab_Terrestri_", data_oggi, ".xlsx"))


df_count_m <- combined_results_m %>%
  count(schema, GRUPPO, NAME_SP, CODE_SP)

table(df_count_m$schema)
length(table(df_count_m$schema))


MAPS_PER_REGION <- combined_results_i %>%
  group_by(schema, GRUPPO) %>%  # Keep only unique rows based on var1 and var2
  summarise(species_count = n_distinct(CODE_SP))
MAPS_PER_REGION

mmm<-combined_results_i %>%
  group_by(CODE_SP) %>%  # Keep only unique rows based on var1 and var2
  summarise(region_count = n_distinct(schema, CODE_SP))
View(mmm)

df_count_m$GRUPPO <- ifelse(df_count_m$GRUPPO == "NA", "Plants", df_count_m$GRUPPO)
write_xlsx(df_count_m, paste0("Conta_Mappe_SpHab_Marini_", data_oggi, ".xlsx"))


names(combined_results_m)
names(combined_results_i)
combined_results_m

