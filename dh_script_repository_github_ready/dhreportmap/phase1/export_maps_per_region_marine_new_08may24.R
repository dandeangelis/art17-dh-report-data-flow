library(sf)

START <- Sys.time()

poly <- read_sf("./data/IV Report/Habitat/HABITAT_MAPPE DI DISTRIBUZIONE _shp/MAPPE DI DISTRIBUZIONE _SHAPEFILE/IT_Art17_habitats_distribution_code_1110.shp")
#plot(poly$geometry, add=T, col="red")

ckldfS <-readxl::read_xlsx("./data/Checklist/Art 17 checklist_ITALY_completa_dda3_030424.xlsx", 2)
ckldfH <-readxl::read_xlsx("./data/Checklist/Art 17 checklist_ITALY_completa_dda3_030424.xlsx", 3)

#### controllo coerenza codici nei file mappe e checklist ###
codici.specie.in.mappe <- unique(substr(gsub(".shp", "", basename(list.files("./data/Mappe_Distribuzione_per_Regione/zipped_marini",
                                                                             pattern = "\\.zip$", recursive = TRUE, full.names = FALSE))),5,8))

codici.checklist_<-ckl[(ckl$HD_name %in% c("All other Cetacea")) | (ckl$region %in% c("MMED")),]
codici.checklist<-codici.checklist_$speciescode

#Quali codici per cui abbiamo mappe non sono nella checklist 
unique(codici.specie.in.mappe[which(!codici.specie.in.mappe %in% codici.checklist)])

#Quali specie animali terrestri nella checklist non hanno una mappa corrispondente?
unique(indx<-codici.checklist[which(!codici.checklist %in% codici.specie.in.mappe)])
# View(ckl[ckl$speciescode %in% indx,])


# open grid template (all reporting cells - marine)
m2 <- read_sf("./data/Marini/Mappe_Spec_Hab_Marini/1001_All.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO")]
str(m2)
cent <- st_centroid(m2)
#plot(cent$geometry, pch=20, cex=.1)

identical(st_crs(poly), st_crs(cent))
ciccio<-st_intersection(poly, cent)
dim(ciccio)
head(ciccio)
m2_sp <- subset(m2, CELLCODE %in% ciccio$CELLCODE)
plot(poly$geometry, col="red")
plot(m2_sp$geometry, add=T)

###
m_hcodes <- unique(ckldfH$habitatcode[ckldfH$region == "MMED"])
m_scodes <- unique(ckldfS$speciescode[ckldfS$region == "MMED"])[!unique(ckldfS$speciescode[ckldfS$region == "MMED"])%in%c("1225","1226","2028","2033","2618","1366","1376","1377")]
mcodes <- c(m_hcodes, m_scodes)

# nomi regioni
RN<-read.csv("regioni.csv")[,2]

pathfile <- c("./data/Mappe_Distribuzione_per_Regione/Marini/")


for(i in 21:length(mcodes)){
  poly <- NULL
  mcode <- mcodes[i]
  
  if(mcode %in% m_hcodes){
  file_to_open <- paste0("./data/IV Report/Habitat/HABITAT_MAPPE DI DISTRIBUZIONE _shp/MAPPE DI DISTRIBUZIONE _SHAPEFILE/IT_Art17_habitats_distribution_code_", mcode, ".shp")
  poly <- read_sf(file_to_open)
  m2$NAME_SP <- NA
  }else if(mcode %in% m_scodes){
    file_to_open <- paste0("./data/IV Report/Poligoni_Distribuzione_IVReport/SPECIE_MAPPE DI DISTRIBUZIONE_shp/MAPPE DI DISTRIBUZIONE_SHAPEFILE/IT_Art17_species_distribution_code_", mcode, ".shp")
    poly <- read_sf(file_to_open)
    m2$NAME_SP <- unique(ckldfS$`species name for  Article 17 reporting`[ckldfS$speciescode==mcode])
  }else{print("Something is wrong!")}
  
  if(identical(st_crs(poly), st_crs(cent))){
    ciccio<-st_intersection(poly, cent)
    m2_sp <- subset(m2, CELLCODE %in% ciccio$CELLCODE)
    
    m2$GRUPPO <- ifelse(mcode %in% m_scodes, unique(ckldfS$`taxonomical group`[ckldfS$speciescode ==mcode]), ifelse(mcode %in% m_hcodes, unique(ckldfH$`habitat group`[ckldfH$habitatcode ==mcode]), NA))
    m2$EXP <- as.integer(NA)
    m2$CODE_SP <- mcode
    m2$IV_REPORT <- ifelse(m2$CELLCODE %in% ciccio$CELLCODE, 1, NA)
    
    # export shapefile 
    for (reg in RN){
      
        group_ <- "MAR"
        
        (nam<- paste0(getwd(), "/Marini/", group_, "_", mcode, "_", reg, ".shp"))
        
        m3<-m2
        # m3$OLD_NAMES <- as.character(NA)
        # m3$OLD_CODES <- as.character(NA)
        # m3$OLD_NOTES <- as.character(NA)
        m3[,reg] <- as.integer(NA)
        m3[,paste0("NOTE_", reg)] <- as.character(NA)
        exp2<- m3[, !names(m3) %in% c("CODE", "CODEVR")]
        
        # exp2$REG_AMM <- toupper(exp2$REG_AMM)
        # exp2$REG_AMM <- gsub("PBZ", "PAB", exp2$REG_AMM)
        # exp2$REG_AMM <- gsub("PTN", "PAT", exp2$REG_AMM)
        # exp2$REG_AMM <- gsub("ERO", "EMR", exp2$REG_AMM)
        
        exp2$RETEN2000 <- as.character(NA)
        
        
        #exp3<- exp2[grep(reg, exp2$REG_AMM,ignore.case = TRUE),]
        exp4<- exp2[,
                    c("CELLCODE",  "EOFORIGIN", "NOFORIGIN", "REG_BIO",
                      "GRUPPO" , "NAME_SP", "CODE_SP", "IV_REPORT",
                      paste0(reg), paste0("NOTE_", reg),  "RETEN2000")] 
        #"SINTESI1", "EXP", "NOTE_EXP", "SINTESI2",  "V_REPORT",  "RETEN2000")]
        
        sf::st_write(exp4, nam, append=F, delete_layer=T, quiet=T)
        
        
        # Create a list of files in the shapefile directory
        shapefile_files <- list.files(pathfile, full.names = T)
        
        # Define the path to your shapefile directory
        shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/Marini/"
        
        # Set the name for the output zip file
        output_zip <- paste0(getwd(), "/zipped_marini/", group_, "_", mcode, "_", reg)
        
        # Create a list of files in the shapefile directory
        (shapefile_files <- list.files(shapefile_dir, full.names = TRUE))
        
        # Add each shapefile component to the zip file
        zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
            zip = "C:\\Program Files\\7-Zip\\7Z")
        
        # Optionally, remove the unzipped shapefile components
        file.remove(shapefile_files)
      
    }
  }else{print("Different CRS between the grid and the polygon")}
  }


END <- Sys.time()

END-START
