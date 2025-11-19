library(dplyr)
library(sf)


#### aprsf#### apri tutte le mappe della SISV e crea file note reg e note soc
folder_path <- "./data/Mappe_Distribuzione"

# List all shapefiles in the folder and subfolders
shapefile_paths <- list.files(folder_path, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)

# Function to read a shapefile, add a filename column, and return it as an sf object
read_shapefile_with_name <- function(filepath) {
  # Read shapefile
  shapefile_data <- st_read(filepath, options = "ENCODING=latin1")
  st_crs(shapefile_data) <- 3035
  # Extract the file name without extension
  file_name <- gsub("SISV", "", basename(filepath))
  file_name <- gsub(".shp", "", file_name)
  # Add a new column with the file name
  shapefile_data <- shapefile_data %>% mutate(sp_code = file_name)
  
  # Standardize the column type of 'new_code' to character
  if ("new_code" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(new_code = as.character(new_code))
  }
  
  # Standardize the column type of 'new_code' to character
  if ("Data" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(Data = as.character(Data))
  }
  
  # Standardize the column type of 'new_code' to character
  if ("N2K_Code" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(N2K_Code = as.character(N2K_Code))
  }
  
  # Standardize the column type of 'new_code' to character
  if ("Data_1" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(Data_1 = as.character(Data_1))
  }
  
  # Standardize the column type of 'new_code' to character
  if ("data" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(data = as.character(data))
  }
  
  # Standardize the column type of 'new_code' to character
  if ("Data_agg" %in% colnames(shapefile_data)) {
    shapefile_data <- shapefile_data %>%
      mutate(Data_agg = as.character(Data_agg))
  }
  
  
  shapefile_data <- as.data.frame(shapefile_data)
  
  return(shapefile_data)
}


# Read and bind all shapefiles
all_shapefiles <- lapply(shapefile_paths, read_shapefile_with_name)

binded <- all_shapefiles %>% bind_rows()
write.csv(binded, "note_iv_report_binded.csv")

binded2 <- binded

str(all_shapefiles)
table(all_shapefiles$hab_code)

all_notes <-all_shapefiles[(!is.na(all_shapefiles$NoteReg) | !is.na(all_shapefiles$NoteSISV) | !is.na(all_shapefiles$NoteISPRA)),]

View(all_notes)
table(all_notes$hab_code)
write.csv(all_notes, "NOTE_IV_REPORT_SPECIE.csv")

