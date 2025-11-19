library(sf)
start <- Sys.time()

#### CHECKLIST SPECIE ######
ckl<-readxl::read_xlsx("./data/Checklist/Art 17 checklist_ITALY_completa_dda3_030424.xlsx", 2)
ckldf<-ckl[,c("HD_name", "speciescode", "species name for  Article 17 reporting", "taxonomical group")]

#### controllo coerenza codici nei file mappe e checklist ###
codici.specie.in.mappe <- unique(substr(gsub(".shp", "", basename(list.files("./data/Mappe_Distribuzione_per_Regione/zipped_flora",
                                                               pattern = "\\.zip$", recursive = TRUE, full.names = FALSE))),4,7))

codici.checklist_<-ckl[(ckl$`taxonomical group` %in% c("Non-vascular plants", "Vascular plants")) & (!ckl$HD_name %in% c("All other Cetacea")) & (!ckl$region %in% c("MMED")),]
codici.checklist<-codici.checklist_$speciescode

#Quali codici per cui abbiamo mappe non sono nella checklist 
unique(codici.specie.in.mappe[which(!codici.specie.in.mappe %in% codici.checklist)])

#Quali specie vegetali terrestri nella checklist non hanno una mappa corrispondente?
unique(indx<-codici.checklist[which(!codici.checklist %in% codici.specie.in.mappe)])
# View(ckl[ckl$speciescode %in% indx,])


# Apri il template per la griglia (all reporting cells - terrestrial)
basegrid <- read_sf("./data/Mappe_Distribuzione/MAMMIFERI/1355.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM")]
str(basegrid)

# Apri il template per le colonne da inserire (all columns to be added)
template1 <- st_drop_geometry(read_sf("./data/Mappe_Distribuzione_per_Regione/old/TOS/PE_1156_TOS.gpkg"))[1,]
str(template1)
# Replace all values of "template1" with "NA" without changing class
template1[] <- lapply(template1, function(x) {
  if (is.numeric(x) || is.integer(x) || is.logical(x) || is.character(x)) {
    replace(x, TRUE, NA)
  } else {
    x
  }
})

str(template1)
template1<-template1[,!names(template1)%in%c("OLD_NAMES","OLD_CODES","OLD_NOTES")]
str(template1)

# Recupera nomi dei file da aprire (assumo che ci siano tanti file quante sono le specie a cui far corrispondere le mappe, 
# e che il nome di ciascun file includa il codice univoco. userò questa stringa per associare il file alla specie tramite 
# il codice riportato nel nome [vedi sotto])
to_open<-list.files(
  path= "./data/Flora/FLORA_mappe IVR per Daniele/IVR_DISTRIBUTION DEF_celle singole/",
  pattern = ".shp", full.names = T
)
to_open

RN<-read.csv("regioni.csv")[,2] #file contenente l'abbreviazione delle regioni

# # Definisco il percorso file di destinazione degli shapefile
# pathfile <- c("./data/Mappe_Distribuzione_per_Regione/new/")
  
for (i in 1:length(to_open)){
  
  # Unisci (merge) griglia base con colonne V report ecc.
  sj <- merge(basegrid, template1[,c(1,6:ncol(template1))], all.x=T, by="CELLCODE")
  dim(sj)
  str(sj)
  
  m.iv <- read_sf(to_open[i]) #Apro lo shapefile contenente le sole celle di presenza della specie
  names(m.iv) <- toupper(names(m.iv))
  names(m.iv)[names(m.iv)=="GEOMETRY"]<-"geometry"
  
  code <- gsub("_def_new.shp", "", gsub("_def.shp", "", basename(to_open[i]))) #estrai codice specie dal nome del file
  sp <- unique(ckldf[ckldf$speciescode == code, "species name for  Article 17 reporting"]) #estrai il nome della specie associato al codice nella cklist ufficiale
    
  print(code)
  # print(to_open[i])
  # print(names(m.iv))
  
  pres <- m.iv$CELLCODE
  
  sj$IV_REPORT[which(sj$CELLCODE %in% pres)] <- 1
  
  names(m.iv)
  
  for(reg in RN){
    
    print(reg)
    
    # if (!dir.exists(reg)) {
    #   # Crea cartella regione
    #   dir.create(reg)
    # }
    
    # Gruppo piante
    group_ <- "PI" # cambiare il prefisso in base al gruppo (p. es. "UC", per uccelli)
    
    # nome file di export
    (nam<- paste0(getwd(), "/new/", group_, "_", code, "_", reg, ".shp"))
    
    sj$REG_AMM <- toupper(sj$REG_AMM)
    sj$REG_AMM <- gsub("PBZ", "PAB", sj$REG_AMM)
    sj$REG_AMM <- gsub("PTN", "PAT", sj$REG_AMM)
    sj$REG_AMM <- gsub("ERO", "EMR", sj$REG_AMM)
    
    exp3<- sj[grep(reg, sj$REG_AMM, ignore.case = TRUE),]
    
    # correggi nome delle colonne (REG e NOTE_REG) in base alla regione
    names(exp3)[names(exp3) == "TOS"] <- reg
    names(exp3)[names(exp3) == "NOTE_TOS"] <- paste("NOTE", reg, sep="_")
    
    exp3$CODE_SP <- paste(code) #codice species
    exp3$NAME_SP <- paste(sp) #nome scientifico della specie
    
    st_write(exp3[,c(1:11,17,18)], nam, append=F, delete_layer=T, quiet=T) #selezionare solo le colonne che si intende esportare
    
    # # Create a list of files in the shapefile directory
    # shapefile_files <- list.files(pathfile, full.names = T)
    
    # Define the path to your shapefile directory
    shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/new/"
    
    # Set the name for the output zip file
    output_zip <- paste0(getwd(), "/zipped_flora/", group_, "_", code, "_", reg) #cambiare nome del percorso file
    
    # Create a list of files in the shapefile directory
    (shapefile_files <- list.files(shapefile_dir, full.names = TRUE))
    
    # Add each shapefile component to the zip file
    zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
        zip = "C:\\Program Files\\7-Zip\\7Z")
    
    # Remove the unzipped shapefile components
    file.remove(shapefile_files)
    
  }
  
  }


end <- Sys.time() #10 mins



