# Load required libraries
library(RPostgreSQL)
library(dplyr)

# Install and load the RPostgreSQL package
#install.packages("RPostgreSQL")
library(RPostgreSQL)
library(dplyr)
library(sf)
library(writexl)

#setwd("./data/Backups DB Art 17")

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



# Get all table names in the public schema
query <- "
SELECT table_name 
FROM information_schema.tables 
WHERE table_schema = 'public';
"
table_names <- dbGetQuery(con, query)

# Loop through each table and save as CSV
for (table in table_names$table_name) {
  # Fetch the table data
  table_data <- dbReadTable(con, table)
  
  # Save the table to a CSV file
  csv_filename <- paste0("./data/_Raccolta Dati V Report/dhREPORTdb/Backups DB Art 17/", table, ".xlsx")
  write_xlsx(table_data, csv_filename)
  
  cat(paste("Table", table, "saved to", csv_filename, "\n"))
}

# Close the connection
dbDisconnect(con)
rm(list=ls())

