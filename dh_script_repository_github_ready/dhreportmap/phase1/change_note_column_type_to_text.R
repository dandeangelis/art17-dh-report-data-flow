# Load necessary libraries
library(DBI)
library(RPostgreSQL)

#CONNECT TO DB -------------------#####

# Replace these values with your PostgreSQL connection details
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


# Query to find all columns containing 'NOTE' and are of type 'VARCHAR'
query <- "
SELECT table_schema, table_name, column_name
FROM information_schema.columns
WHERE column_name LIKE '%NOTE%'
AND data_type = 'character varying';"

# Fetch the results
columns_to_change <- dbGetQuery(con, query)

# Iterate over the results and generate ALTER TABLE statements
alter_statements <- apply(columns_to_change, 1, function(row) {
  table_schema <- row["table_schema"]
  table_name <- row["table_name"]
  column_name <- row["column_name"]
  paste0("ALTER TABLE ", paste0( "\"", table_schema, "\".", 
                                 "\"", table_name, "\""), 
         " ALTER COLUMN ", paste0("\"",column_name,"\""), " TYPE TEXT;")
})

# Execute each ALTER TABLE statement
for (statement in alter_statements) {
  dbExecute(con, statement)
}

# Query to get the column names and data types for the specified table
query <- sprintf("
SELECT column_name, data_type
FROM information_schema.columns
WHERE table_schema = '%s'
AND table_name = '%s';",
                 "CAL", "RE_1240_CAL")

# Fetch the results
(column_types <- dbGetQuery(con, query))


# Disconnect from the database
dbDisconnect(con)


