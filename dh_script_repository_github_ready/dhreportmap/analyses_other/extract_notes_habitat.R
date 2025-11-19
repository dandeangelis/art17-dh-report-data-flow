library(dplyr)
library(sf)


#### aprsf#### apri tutte le mappe della SISV e crea file note reg e note soc
folder_path <- "./data/Mappe da SISV mag 2019/Mappe da SISV mag 2019/"

# List all shapefiles in the folder and subfolders
shapefile_paths <- list.files(folder_path, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)

# Function to read a shapefile, add a filename column, and return it as an sf object
read_shapefile_with_name <- function(filepath) {
  # Read shapefile
  shapefile_data <- st_read(filepath)
  
  # Extract the file name without extension
  file_name <- gsub("SISV", "", basename(filepath))
  file_name <- gsub(".shp", "", file_name)
  # Add a new column with the file name
  shapefile_data <- shapefile_data %>% mutate(hab_code = file_name)
  
  return(shapefile_data)
}


# Read and bind all shapefiles
all_shapefiles <- lapply(shapefile_paths, read_shapefile_with_name) %>%
  bind_rows()

str(all_shapefiles)
table(all_shapefiles$hab_code)

all_notes <-all_shapefiles[(!is.na(all_shapefiles$NoteReg) | !is.na(all_shapefiles$NoteSISV) | !is.na(all_shapefiles$NoteISPRA)),]

View(all_notes)
table(all_notes$hab_code)
writexl::write_xlsx(all_notes, "NOTE_IV_REPORT_HABITAT.xlsx")

