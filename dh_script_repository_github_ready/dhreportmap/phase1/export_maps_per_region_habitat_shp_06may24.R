library(sf)

START <- Sys.time()

poly <- read_sf("./data/IV Report/Habitat/HABITAT_MAPPE DI DISTRIBUZIONE _shp/MAPPE DI DISTRIBUZIONE _SHAPEFILE/IT_Art17_habitats_distribution_code_1430.shp")
#plot(poly$geometry, add=T, col="red")

ckldf<-readxl::read_xlsx("./data/Checklist/Art 17 checklist_ITALY_completa_dda3_030424.xlsx", 3)

# open grid template (all reporting cells - terrestrial)
m2 <- read_sf("./data/Mappe_Distribuzione/MAMMIFERI/1355.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM")]
str(m2)
cent <- st_centroid(m2)
#plot(cent$geometry, pch=20, cex=.1)

identical(st_crs(poly), st_crs(cent))
ciccio<-st_intersection(poly, cent)
dim(ciccio)
head(ciccio)
m2_sp <- subset(m2, CELLCODE %in% ciccio$CELLCODE)
#plot(poly$geometry, col="red")
#plot(m2_sp$geometry, add=T)

###
hfiles<-list.files("./data/IV Report/Habitat/HABITAT_MAPPE DI DISTRIBUZIONE _shp/MAPPE DI DISTRIBUZIONE _SHAPEFILE/", pattern = ".shp")
sub1<-gsub("IT_Art17_habitats_distribution_code_", "", hfiles)
hcodes<-gsub(".shp", "", sub1)
length(hcodes)

# nomi regioni
RN<-read.csv("regioni.csv")[,2]

pathfile <- c("./data/Mappe_Distribuzione_per_Regione/Habitat/")


for(i in 1:length(hcodes)){
hcode <- hcodes[i]
file_to_open <- paste0("./data/IV Report/Habitat/HABITAT_MAPPE DI DISTRIBUZIONE _shp/MAPPE DI DISTRIBUZIONE _SHAPEFILE/IT_Art17_habitats_distribution_code_", hcode, ".shp")
poly <- read_sf(file_to_open)

if(identical(st_crs(poly), st_crs(cent))){
  ciccio<-st_intersection(poly, cent)
  m2_sp <- subset(m2, CELLCODE %in% ciccio$CELLCODE)

  m2$GRUPPO <- unique(ckldf$`habitat group`[ckldf$habitatcode ==hcode])
  m2$EXP <- as.integer(NA)
  m2$NAME_SP <- unique(ckldf$description[ckldf$habitatcode==hcode])
  m2$CODE_SP <- hcode
  m2$IV_REPORT <- ifelse(m2$CELLCODE %in% ciccio$CELLCODE, 1, NA)
  
  # export shapefile 
  for (reg in RN){
    
    if(!any(unique(ckldf$`region`[ckldf$habitatcode ==hcode]) == "MMED")){
      
      group_ <- "HAB"
    
    
    (nam<- paste0(getwd(), "/Habitat/", group_, "_", hcode, "_", reg, ".shp"))
    
    m3<-m2
    # m3$OLD_NAMES <- as.character(NA)
    # m3$OLD_CODES <- as.character(NA)
    # m3$OLD_NOTES <- as.character(NA)
    m3[,reg] <- as.integer(NA)
    m3[,paste0("NOTE_", reg)] <- as.character(NA)
    exp2<- m3[, !names(m3) %in% c("CODE", "CODEVR")]
    
    exp2$REG_AMM <- toupper(exp2$REG_AMM)
    exp2$REG_AMM <- gsub("PBZ", "PAB", exp2$REG_AMM)
    exp2$REG_AMM <- gsub("PTN", "PAT", exp2$REG_AMM)
    exp2$REG_AMM <- gsub("ERO", "EMR", exp2$REG_AMM)

    exp2$RETEN2000 <- as.character(NA)
    
    
    exp3<- exp2[grep(reg, exp2$REG_AMM,ignore.case = TRUE),]
    exp4<- exp3[,
                c("CELLCODE",  "EOFORIGIN", "NOFORIGIN", "REG_BIO",   "REG_AMM",
                  "GRUPPO" , "NAME_SP", "CODE_SP", "IV_REPORT",
                  paste0(reg), paste0("NOTE_", reg),  "RETEN2000")] 
    #"SINTESI1", "EXP", "NOTE_EXP", "SINTESI2",  "V_REPORT",  "RETEN2000")]
    
    sf::st_write(exp4, nam, append=F, delete_layer=T, quiet=T)
    
    
    # Create a list of files in the shapefile directory
    shapefile_files <- list.files(pathfile, full.names = T)
    
    # Define the path to your shapefile directory
    shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/Habitat/"
    
    # Set the name for the output zip file
    output_zip <- paste0(getwd(), "/zipped_habitat_new/", group_, "_", hcode, "_", reg)
    
    # Create a list of files in the shapefile directory
    (shapefile_files <- list.files(shapefile_dir, full.names = TRUE))
    
    # Add each shapefile component to the zip file
    zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
        zip = "C:\\Program Files\\7-Zip\\7Z")
    
    # Optionally, remove the unzipped shapefile components
    file.remove(shapefile_files)
    }else{print(paste0(hcode, " is a MARINE habitat!!!"))}
  }
}else{print("Different CRS between the grid and the polygon")}
}

END <- Sys.time()

END-START #12 mins
