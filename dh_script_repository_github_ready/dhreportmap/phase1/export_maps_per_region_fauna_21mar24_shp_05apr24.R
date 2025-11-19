library(sf)
library(dplyr)
library(readxl)

group<- c("Mammiferi", "Chirotteri", "Anfibi e rettili", "Invertebrati", "Pesci")

# for(j in 1:length(group)){
#   
#   print(group[j])
#   (spp<-list.files(paste0("./data/Mappe_Distribuzione/",group[j],"/"),
#                    pattern="*.shp$", full.names = T, recursive=T))
#   
# 
# # QUICK CHECK: Quali colonne contengono il nome "NOTE"?
# for(i in 1:length(spp)){
#   SP <-read_sf(spp[i])
#   names(SP)[names(SP)=="Società"]<-"societa"
#   names(SP)[names(SP)=="Societ/xe0"]<-"SOCIETA"
#   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
#   names(SP)[names(SP)=="Societ<e0>"]<-"SOCIETA"
# 
#   names(SP)<-toupper(gsub(" ", "_", names(SP)))
#   print(basename(spp[i]))
#   print(colnames(SP)[grepl("NOTE_1", colnames(SP))])
#   print(length(colnames(SP)))
#   print(cat("i=",i))
# }
# }


group<- c("Mammiferi", "Chirotteri", "Anfibi e rettili", "Invertebrati", "Pesci")
LISTA <- list()
for(j in 1:length(group)){
  SP<-c()
  lista1 <- list()
  print(group[j])
  (spp<-list.files(paste0("./data/Mappe_Distribuzione/",group[j],"/"),
                   pattern="*.shp$", full.names = T, recursive=T))
  
  (standard_names <- c("CELLCODE", "EOFORIGIN", "NOFORIGIN",
                       "REG_BIO", "REG_AMM", "NAME_SP_3R", "CODE_3R",
                       "NAME_SP_4R", "CODE_4R", "GRUPPO",
                       "III_REPORT", "IV_REPORT",
                       "SOCIETA", "NREG4RA", "NREG4RB",  "NOTE_SOC", "NOTE_AG", "REGIONE",
                       "SPEC_NEW", "REG2022", "NEW2022", "CODE", "geometry"))
  
  for(i in 1:length(spp)){
    
    SP <-read_sf(spp[i])
    st_crs(SP) = 3035
    
    
    
    ### HARMONIZE COLUMN NAMES
    "SOCIETA"->names(SP)[names(SP) %in% c("Società", "SOCIETA", "società", "Societ/xe0", "Societ\xe0","SOCIETÃ_", "SocietÃ_","Societo")]
    names(SP)<-toupper(gsub(" ", "_", names(SP)))
    
    "geometry"->names(SP)[names(SP) %in% c("GEOMETRY")]
    
    # if("REG_NOTE" %in% names(SP) & "NOTES" %in% names(SP)){
    #   SP$REG_NOTE <- paste0("[", SP$REG_NOTE, "] ", SP$NOTES)
    # }
    
    # IF NOTE_12 and NOTE_12_13 are both present, merge the in NREG4RA column
    # if("NOTE_12" %in% names(SP) & "NOTE_12_13" %in% names(SP)){
    #   SP <- SP %>% dplyr::mutate(NREG4RA = paste0(SP$NOTE_12, "; ", SP$NOTE_12_13))
    #   SP<-SP[,!names(SP) %in% c("NOTE_12","NOTE_12_13")]
    # }
    
    "REG_BIO"->names(SP)[names(SP) %in% c("REG_BIO")]
    "REG_AMM"->names(SP)[names(SP) %in% c("REG_AMM")]
    "NAME_SP_3R"->names(SP)[names(SP) %in% c("SPECIES_1", "SPECIE", "NAME_OLD", "SPECIES")]
    "CODE_3R"->names(SP)[names(SP) %in% c("N2K_CODE", "CODE_OLD")]
    "NAME_SP_4R"->names(SP)[names(SP) %in% c("NEW_NAME",  "SPECIES_NE","SPECIES_NEW", "SPEC_NEW", "SPECIE_NEW", "NEW_SPECIE", "CODE_SPE", "NAME_SP_4R")]
    "CODE_4R"->names(SP)[names(SP) %in% c("CODE_NEW", "NEW_CODE", "CODE_4R")]
    "NREG4RA"->names(SP)[names(SP) %in% c("NOTE", "NOTES")]
    "NREG4RB"->names(SP)[names(SP) %in% c("NOTE_REG", "REG_NOTE", "NOTE_12_13")]
    "NOTE_AG"->names(SP)[names(SP) %in% c("NOTE_1", "NOTE_12", "NOTE_CC")]
    "REGIONE"->names(SP)[names(SP) %in% c("REGIONE", "REGIONE_AMM", "REGIONE_AM", "REG_AM", "REG_ALL", "REGIONE_1", "REGIONI")]
    "REG2022"->names(SP)[names(SP) %in% c("REG2022")]
    "NEW2022"->names(SP)[names(SP) %in% c("NEW_2022")]
    #"SPEC_NEW"->names(SP)[names(SP) %in% c("SPECIES_NE","SPECIES_NEW", "SPEC_NEW", "SPECIE_NEW", "NEW_SPECIE")]
    "NOTE_SOC"->names(SP)[names(SP) %in% c("NOTE_SOCIE","NOTE_SOC", "NOTE_SOCE", "NOTE_SOCI", "NOTE_SOC_1","NOTE_12_13")]
    "SOCIETA"->names(SP)[names(SP) %in% c("SOCIETA","SOCIETÓ", "SOCIETO","SOCIETG")]
    
    
    
    ### CREATE MISSING COLUMNS
    if(!"III_REPORT" %in% names(SP)){
      SP$III_REPORT <-NA
    }
    if(!"NAME_SP_3R" %in% names(SP)){
      SP$NAME_SP_3R <-NA
    }
    if(!"CODE_3R" %in% names(SP)){
      SP$CODE_3R <-NA
    }   
    if(!"NAME_SP_4R" %in% names(SP)){
      SP$NAME_SP_4R <-NA
    }
    if(!"CODE_4R" %in% names(SP)){
      SP$CODE_4R <-NA
    }
    if(!"NREG4RA" %in% names(SP)){
      SP$NREG4RA <-NA
    }
    if(!"NREG4RB" %in% names(SP)){
      SP$NREG4RB <-NA
    }
    if(!"REGIONE" %in% names(SP)){
      SP$REGIONE <-NA
    }
    if(!"REG2022" %in% names(SP)){
      SP$REG2022 <-NA
    }
    if(!"NOTE_SOC" %in% names(SP)){
      SP$NOTE_SOC <-NA
    }
    if(!"SOCIETA" %in% names(SP)){
      SP$SOCIETA <-NA
    }
    if(!"GRUPPO" %in% names(SP)){
      SP$GRUPPO <-NA
    }
    if(!"NOTE_AG" %in% names(SP)){
      SP$NOTE_AG <-NA
    }
    if(!"NREG4RB" %in% names(SP)){
      SP$NREG4RB <-NA
    }
    if(!"REG2022" %in% names(SP)){
      SP$REG2022 <-NA
    }
    if(!"NEW2022" %in% names(SP)){
      SP$NEW2022 <-NA
    }
    
    
    ### HARMONIZE FORMAT
    SP$CELLCODE <- as.character(SP$CELLCODE)
    SP$EOFORIGIN <- as.numeric(SP$EOFORIGIN)
    SP$NOFORIGIN <- as.numeric(SP$NOFORIGIN)
    SP$REG_BIO <- as.character(SP$REG_BIO)
    SP$REG_AMM <- as.character(SP$REG_AMM)
    SP$NAME_SP_3R <- as.character(SP$NAME_SP_3R)
    SP$CODE_3R <- as.character(SP$CODE_3R)
    SP$NAME_SP_4R <- as.character(SP$NAME_SP_4R)
    SP$CODE_4R <- as.character(SP$CODE_4R)
    SP$GRUPPO <- as.character(SP$GRUPPO)
    SP$III_REPORT <- as.character(SP$III_REPORT)
    SP$IV_REPORT <- as.character(SP$IV_REPORT)
    SP$NREG4RA <- as.character(SP$NREG4RA)
    SP$NREG4RB <- as.character(SP$NREG4RB)
    SP$NOTE_AG<-as.character(SP$NOTE_AG)
    SP$NOTE_SOC<-as.character(SP$NOTE_SOC)
    SP$REGIONE<-as.character(SP$REGIONE)
    
    
    SP$CODE <- paste0(gsub(".shp", "", basename(spp[i])))
    
    SP_ <- SP[,names(SP) %in% standard_names]
    
    
    lista1[[i]]<- SP_
    
  }
  
  LISTA[[j]] <- lista1
  
}

# "REG_BIO_1" "REG_AMM_1" : ridondanti, buttare
# "REG2022" : buttare? info ridondante con REG_AMM, inserita solo per poche righe

LLL <- unlist(LISTA, recursive=FALSE)
length(LLL)
bbb<-bind_rows(LLL)
length(unique(bbb$CODE))

bbb_txt<-data.frame(st_drop_geometry(bbb))
sel<-bbb_txt[!is.na(bbb_txt$NREG4RA) | !is.na(bbb_txt$NREG4RB),]
write.csv(sel[-c(655,664,663,662,66),], "NoteRegioni_Mappe_Fauna_IVReport.csv")


bbb$NREG4RB
bbb$NREG4RB<-ifelse(is.na(bbb$NREG4RB), NA, paste0("[", bbb$NREG4RB, "]"))
bbb$NOTE_REG4R<-paste(bbb$NREG4RA, bbb$NREG4RB)
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA NA"] <- NA
bbb$REGIONE<-ifelse(is.na(bbb$REGIONE), NA, paste0("[", bbb$REGIONE, "]"))
bbb$NOTE_REG4R<-paste(bbb$NREG4RA, bbb$REGIONE)
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA NA"] <- NA
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA"] <- NA
bbb$NOTE_REG4R
bbb$NAME_SP <- NA
bbb$CODE_SP <- NA

bbb$NREG4RB
bbb$SOCIETA<-ifelse(is.na(bbb$SOCIETA), NA, paste0("[", bbb$SOCIETA, "]"))
bbb$NOTE_SOC4R<-ifelse(is.na(bbb$SOCIETA), paste(bbb$NOTE_SOC), paste(bbb$NOTE_SOC, bbb$SOCIETA))
bbb$NOTE_SOC4R[bbb$NOTE_SOC4R == "NA NA"] <- NA
bbb$NOTE_SOC4R[bbb$NOTE_SOC4R == "NA"] <- NA

head(bbb)


#### SELEZIONA COLONNE DA INSERIRE NELLO SHAPEFILE FINALE
# bbb2<-bbb[,c("CELLCODE","EOFORIGIN","NOFORIGIN","REG_BIO", "REG_AMM",
#              "NAME_SP_3R","CODE_3R", "NAME_SP_4R", "CODE_4R",  
#              "GRUPPO",  "III_REPORT",  "IV_REPORT", 
#              "NOTE_REG4R","NOTE_SOC4R", "CODE")]



bbb2<-bbb[,c("CELLCODE","EOFORIGIN","NOFORIGIN","REG_BIO", "REG_AMM",
             "NAME_SP","CODE_SP", 
             "GRUPPO", "IV_REPORT", "CODE")]
str(bbb2)
hab<-read_sf("./data/Habitat/4xxx/SISV4060.shp")
regioni.names<-names(hab[9:29])
regioni.names[regioni.names=="VDA"]<-"VAL"

bbb2$EXP <- as.integer(NA)
bbb2$NOTE_EXP <- as.character(NA)
bbb2$SINTESI1 <- as.character(NA)
bbb2$SINTESI2 <- as.character(NA)
bbb2$V_REPORT <- as.integer(NA)
bbb2$RETEN2000 <- as.character(NA)

str(bbb2)


table(unique(bbb2$REG_AMM))

#### CHECKLIST SPECIE ######
ckl<-readxl::read_xlsx("./data/Checklist/Art 17 checklist_ITALY_completa_dda3_030424.xlsx", 2)
ckldf<-ckl[,c("HD_name", "speciescode", "species name for  Article 17 reporting", "taxonomical group")]


#### controllo coerenza codici nei file mappe e checklist ###
codici.specie.in.mappe <- gsub(".shp", "", basename(list.files("./data/Mappe_Distribuzione",
                                                               pattern = "\\.shp$", recursive = TRUE, full.names = FALSE)))

codici.checklist_<-ckl[(!ckl$`taxonomical group` %in% c("Non-vascular plants", "Vascular plants")) & (!ckl$HD_name %in% c("All other Cetacea")) & (!ckl$region %in% c("MMED")),]
codici.checklist<-codici.checklist_$speciescode

#Quali codici per cui abbiamo mappe non sono nella checklist 
unique(codici.specie.in.mappe[which(!codici.specie.in.mappe %in% codici.checklist)])

#Quali specie animali terrestri nella checklist non hanno una mappa corrispondente?
unique(indx<-codici.checklist[which(!codici.checklist %in% codici.specie.in.mappe)])
# View(ckl[ckl$speciescode %in% indx,])

# #Quali specie vegetali terrestri nella checklist non hanno una mappa corrispondente?
# codici.checklist_P<-ckl[(ckl$`taxonomical group` %in% c("Non-vascular plants", "Vascular plants")) & (!ckl$HD_name %in% c("All other Cetacea")) & (!ckl$region %in% c("MMED")),]
# codici.checklist.P<-codici.checklist_P$speciescode
# unique(indx<-codici.checklist.P[which(!codici.checklist.P %in% codici.specie.in.mappe)])
# # View(ckl[ckl$speciescode %in% indx,])
# 
# 


#### ESTRAI INFORMAZIONI DA VERIFICHE COERENZA (Population D) ####
library(readxl)

# Function to read Excel files and select specific columns
read_excel_and_select_columns <- function(file_path, columns_to_keep) {
  data <- readxl::read_excel(file_path)
  data$CODEVR <- gsub("_PopD_Check.xlsx", "", basename(file_path))
  subset_data <- data[, columns_to_keep, drop = FALSE] # Keep only specified columns
  return(subset_data)
}

# Function to recursively list all Excel files in a directory and its subdirectories
list_all_excel_files <- function(directory) {
  files <- list.files(directory, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE)
  return(files)
}

# Directory containing Excel files
directory <- "./data/Verifica_coerenza/Verifica_Coerenza_PopD"

# Columns to keep in each Excel file
columns_to_keep <- c("CELLCODE", "EOFORIGIN",	"NOFORIGIN",	"REG_BIO",	"REG_AMM", "AZIONE_SUGGERITA",	"MOTIVAZIONE", "CODEVR")

# List all Excel files recursively
excel_files <- list_all_excel_files(directory)

# Read Excel files and select specific columns
data_list <- lapply(excel_files, function(file) {
  read_excel_and_select_columns(file, columns_to_keep)
})

# Row-bind the data.frames
popDcheck<-bind_rows(data_list)
names(popDcheck)[names(popDcheck)=="AZIONE_SUGGERITA"]<-"EXP"
names(popDcheck)[names(popDcheck)=="MOTIVAZIONE"]<-"NOTE_EXP"

# Replace Mantenere = 1, Eliminare = 0, "Non valutabile" = 2
popDcheck$EXP[popDcheck$EXP == "Mantenere"] <-1
popDcheck$EXP[popDcheck$EXP == "Eliminare"] <-0
popDcheck$EXP[popDcheck$EXP == "Non valutabile"] <-NA

table(popDcheck$EXP)

### CREA GRIGLIA DI BASE CON TUTTE LE CELLE (uso specie 1103 perché quella con il maggior numero di celle; due in più sulla costa adriatica) ####
print( "WARINING: please substitute with official empty grid to avoid problems due to file- or species-specific errors")
BASE_GRID<-st_drop_geometry(read_sf("./data/Mappe_Distribuzione/Pesci/1103.shp")[,c("CELLCODE", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM")])



##### PREPARA ESPORTAZONE #######
regioni.amm<-unique(na.omit(toupper(bbb2$REG_AMM)))
# bbb2[which(is.na(bbb2$REG_AMM)),]
RN <-regioni.names[1:21]
# write.csv(RN, "regioni.csv")
# regioni.amm[grep("PIE", regioni.amm)]
# regioni.amm[grep(RN[1], regioni.amm)]

pathfile <- c("./data/Mappe_Distribuzione_per_Regione/new/")

start <- Sys.time()
for(h in 1:length(unique(bbb2$CODE))){
  
  (sph<- unique(bbb2$CODE)[h])
  (exp<- subset(bbb2, CODE == sph))
  
  if(sph != "1352_old"){ # & sph != "5381" & sph != "5380"){
    
    # if (sph %in% unique(popDcheck$CODEVR)){
    selected_popD <- popDcheck[popDcheck$CODEVR == sph,]
    m1<-merge(BASE_GRID, selected_popD[,c("CELLCODE", "EXP", "NOTE_EXP", "CODEVR")], by="CELLCODE", all.x=T)
    m2<-st_as_sf(merge(m1, exp[,!names(exp) %in% c("EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM", "EXP", "NOTE_EXP", "CODEVR")],  by="CELLCODE", all.x=T))
    # } else {
    #   m2<-st_as_sf(merge(BASE_GRID, exp[,!names(exp) %in% c("EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM", "CODEVR")],  by="CELLCODE", all.x=T))
    # }
    
    m2$EXP <- as.integer(m2$EXP)
    m2$NAME_SP <- unique(ckldf$`species name for  Article 17 reporting`[ckldf$speciescode==sph])
    m2$GRUPPO <- unique(ckldf$`taxonomical group`[ckldf$speciescode==sph])
    m2$CODE_SP <- sph
    m2$IV_REPORT[m2$IV_REPORT=="si"]<-1
    m2$IV_REPORT[m2$IV_REPORT=="no"]<-NA
    m2$IV_REPORT<-as.integer(m2$IV_REPORT)
    
    # m2 <- m2[, c(setdiff(names(exp3), c("SINTESI1", "EXP", "NOTE_EXP", "SINTESI2",  "V_REPORT",  "RETEN2000", "geometry")),  
    #              c("SINTESI1", "EXP", "NOTE_EXP", "SINTESI2",  "V_REPORT",  "RETEN2000", "geometry"))]
    # names(m2)
    
    
    # export shapefile 
    for (reg in RN){
      
      # if (!dir.exists(reg)) {
      #   # Crea cartella regione
      #   dir.create(reg)
      # }
      
      # if (!dir.exists(paste0(getwd(), "/", reg, "/", unique(ckldf$`taxonomical group`[ckldf$speciescode==sph])))) {
      #   # Crea cartella gruppo tassonomico
      #   dir.create(paste0(getwd(), "/", reg, "/", unique(ckldf$`taxonomical group`[ckldf$speciescode==sph])))
      # }
      
      # (nam<- paste0(getwd(), "/", reg, "/", unique(ckldf$`taxonomical group`[ckldf$speciescode==sph]), "/", sph, "_", reg, ".gpkg"))
      
      group_ <- unique(ckldf$`taxonomical group`[ckldf$speciescode==sph])
      group_ <- ifelse(
        group_ %in% c("Arthropods", "Molluscs", "Other invertebrates"), "IN", ifelse(
          group_ %in% c("Mammals"), "MA", ifelse(
            group_ %in% c("Reptiles"), "RE", ifelse(
              group_ %in% c("Amphibians"), "AN", ifelse(
                group_ %in% c("Fish"), "PE", NA)))))
      
      
      
      (nam<- paste0(getwd(), "/new/", group_, "_", sph, "_", reg, ".shp"))
      
      m3<-m2
      m3$OLD_NAMES <- as.character(NA)
      m3$OLD_CODES <- as.character(NA)
      m3$OLD_NOTES <- as.character(NA)
      m3[,reg] <- as.integer(NA)
      m3[,paste0("NOTE_", reg)] <- as.character(NA)
      exp2<- m3[, !names(m3) %in% c("CODE", "CODEVR")]
      
      exp2$REG_AMM <- toupper(exp2$REG_AMM)
      exp2$REG_AMM <- gsub("PBZ", "PAB", exp2$REG_AMM)
      exp2$REG_AMM <- gsub("PTN", "PAT", exp2$REG_AMM)
      exp2$REG_AMM <- gsub("ERO", "EMR", exp2$REG_AMM)
      
      
      exp3<- exp2[grep(reg, exp2$REG_AMM,ignore.case = TRUE),]
      exp4<- exp3[,
                  c("CELLCODE",  "EOFORIGIN", "NOFORIGIN", "REG_BIO",   "REG_AMM",
                    "GRUPPO", "NAME_SP", "CODE_SP", "IV_REPORT",
                    paste0(reg), paste0("NOTE_", reg),  "RETEN2000")] 
      #"SINTESI1", "EXP", "NOTE_EXP", "SINTESI2",  "V_REPORT",  "RETEN2000")]
      
      st_write(exp4, nam, append=F, delete_layer=T, quiet=T)
      
      
      # Create a list of files in the shapefile directory
      shapefile_files <- list.files(pathfile, full.names = T)
      
      # Define the path to your shapefile directory
      shapefile_dir <- "./data/Mappe_Distribuzione_per_Regione/new/"
      
      # Set the name for the output zip file
      output_zip <- paste0(getwd(), "/zipped_fauna/", group_, "_", sph, "_", reg)
      
      # Create a list of files in the shapefile directory
      (shapefile_files <- list.files(shapefile_dir, full.names = TRUE))
      
      # Add each shapefile component to the zip file
      zip(zipfile = output_zip, files = shapefile_files, flags = " a -tzip",
          zip = "C:\\Program Files\\7-Zip\\7Z")
      
      # Optionally, remove the unzipped shapefile components
      file.remove(shapefile_files)
      
    }
  }
}
end<-Sys.time()
end-start #20 mins



