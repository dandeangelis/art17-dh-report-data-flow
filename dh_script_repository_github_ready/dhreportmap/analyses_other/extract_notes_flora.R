library(dplyr)
library(sf)


#### aprsf#### apri tutte le mappe della SISV e crea file note reg e note soc
folder_path <- "./data/Mappe Distribuzione IV Report/Flora/FLORA_mappe IVR per Daniele/IVR_DISTRIBUTION DEF_celle singole/"

# List all shapefiles in the folder and subfolders
shapefile_paths <- list.files(folder_path, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)

# Function to read a shapefile, add a filename column, and return it as an sf object
read_shapefile_with_name <- function(filepath) {
  # Read shapefile
  shapefile_data <- st_read(filepath)
  names(shapefile_data) <- toupper(names(shapefile_data))
  
  shapefile_data$N2K_CODE <- as.character(shapefile_data$N2K_CODE)
  
  # Extract the file name without extension
  file_name <- gsub("_def.shp", "", basename(filepath))
  file_name <- gsub("_def_new.shp", "", file_name)
  file_name <- gsub(".shp", "", file_name)
  # Add a new column with the file name
  shapefile_data <- shapefile_data %>% mutate(sp_code = file_name)
  shapefile_data <- data.frame(shapefile_data)
  
  return(shapefile_data)
}

# Read and bind all shapefiles
all_shapefiles <- lapply(shapefile_paths, read_shapefile_with_name)

all_shapefiles <- all_shapefiles %>%  bind_rows()

str(all_shapefiles)
table(all_shapefiles$sp_code)

all_notes <-all_shapefiles[(!is.na(all_shapefiles$NOTE_SOC)),]

table(all_notes$sp_code)
writexl::write_xlsx(all_notes, "NOTE_IV_REPORT_FLORA.xlsx")

