library(sf)
library(dplyr)

group<- c("Mammiferi", "Chirotteri", "Anfibi e rettili", "Invertebrati", "Pesci")

for(j in 1:length(group)){
  
  print(group[j])
  (spp<-list.files(paste0("./data/Mappe_Distribuzione/",group[j],"/"),
                   pattern="*.shp$", full.names = T, recursive=T))
  
  
# # # QUICK CHECK: La colonna 12 è SEMPRE la colonna con l'indicazione della presenza della specie nel quarto report?

# # QUICK CHECK: Come si chiamano le colonne?
 # for(i in 1:length(spp)){
 #   SP <-read_sf(spp[i])
 #   names(SP)[names(SP)=="Società"]<-"societa"
 #   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
 #   names(SP)<-toupper(gsub(" ", "_", names(SP)))
 #   print(basename(spp[i]))
 #   print(colnames(SP))
 #   print(length(colnames(SP)))
 #   print(cat("i=",i))
 # }

# # QUICK CHECK: Quali colonne contengono il nome "REG"?
#   for(i in 1:length(spp)){
#     SP <-read_sf(spp[i])
#     names(SP)[names(SP)=="Società"]<-"societa"
#     names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
#     names(SP)<-toupper(gsub(" ", "_", names(SP)))
#     print(basename(spp[i]))
#     print(colnames(SP)[grepl("REG", colnames(SP))])
#     print(length(colnames(SP)))
#     print(cat("i=",i))
#   }

  

# QUICK CHECK: Quali colonne contengono il nome "NOTE"?
for(i in 1:length(spp)){
  SP <-read_sf(spp[i])
  names(SP)[names(SP)=="Società"]<-"societa"
  names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
  names(SP)<-toupper(gsub(" ", "_", names(SP)))
  print(basename(spp[i]))
  print(colnames(SP)[grepl("NOTE_1", colnames(SP))])
  print(length(colnames(SP)))
  print(cat("i=",i))
}
}




# 
# 
# 
# group<- c("Mammiferi", "Chirotteri", "Anfibi e rettili", "Invertebrati", "Pesci")
# for(j in 1:length(group)){
#   lista1 <- list()
#   print(group[j])
#   (spp<-list.files(paste0("./data/Mappe_Distribuzione/",group[j],"/"),
#                    pattern="*.shp$", full.names = T, recursive=T))
#   
#   
# 
# ref.layer <-read_sf(spp[16])
# names(ref.layer)[names(ref.layer) %in% c("Società", "SOCIETA", "società", "Societ\xe0", "SOCIETÃ_")]<-"SOCIETA"
# names(ref.layer)<-toupper(gsub(" ", "_", names(ref.layer)))
# names(ref.layer)[names(ref.layer) %in% c("GEOMETRY")]<-"geometry"
# names(ref.layer)[names(ref.layer) %in% c("NOTE_SOCIE","NOTE_SOC")]<-"NOTE_SOC"
# names(ref.layer)[names(ref.layer) %in% c("REGIONE_AM","REGIONE_AMM", "REG_AMM", "REG_AM")]<-"REG_AMM"
# names(ref.layer)[names(ref.layer) %in% c("SPECIES_NE","SPECIES_NEW")]<-"SPEC_NEW"
# names(ref.layer)[names(ref.layer) %in% c("CODE_NEW", "N2K_CODE")]<-"CODE_NEW"
# 
# (nomicolonne<-colnames(ref.layer))
# 
# (standard_names <- c("CELLCODE", "EOFORIGIN", "NOFORIGIN",
#                      "REG_BIO", "REG_AMM", "NAME_SP_3R", "CODE_3R",
#                      "NAME_SP_4R", "CODE_4R", "GRUPPO",
#                      "III_REPORT", "IV_REPORT",
#                      "SOCIETA",  "NOTE_REG_4R",  "NOTE_SOC",   "CODE_NEW",
#                      "SPEC_NEW",  "geometry"))
# 
# for(i in 1:length(spp)){
#   
#   SP <-read_sf(spp[i])
#   st_crs(SP) = 3035
#   
#   "SOCIETA"->names(SP)[names(SP) %in% c("Società", "SOCIETA", "società", "Societ\xe0", "SOCIETÃ_", "SocietÃ_")]
#   names(SP)<-toupper(gsub(" ", "_", names(SP)))
#   "geometry"->names(SP)[names(SP) %in% c("GEOMETRY")]
#   
#   "REG_BIO"->names(SP)[names(SP) %in% c("REG_BIO")]
#   
#   "REG_AMM"->names(SP)[names(SP) %in% c("REG_AMM", "REG_AMM_1")]
#   "NOTE_REG_3R"->names(SP)[names(SP) %in% c("NOTE_REG", "NOTE",  "REG_NOTE")]
#   "NOTE_REG_4R"->names(SP)[names(SP) %in% c("NOTE_1", "NOTE_12_13", "NOTE_12", "NOTES")]
#   "REGIONE"->names(SP)[names(SP) %in% c("REGIONE", "REGIONE_AMM", 
#                                         "REGIONE_AM", "REG_AM", 
#                                         "REG_ALL", "REGIONE_1", 
#                                         "REGIONI")]
#   "REG2022"->names(SP)[names(SP) %in% c("REG2022")]
#   "SPEC_NEW"->names(SP)[names(SP) %in% c("SPECIES_NE","SPECIES_NEW", "SPEC_NEW", "SPECIE_NEW", "NEW_SPECIE")]
#   "NOTE_SOC"->names(SP)[names(SP) %in% c("NOTE_SOCIE","NOTE_SOC", "NOTE_SOCE", "SOCIETO", "NOTE_SOCI", "NOTE_SOC_1")]
#   "SOCIETA"->names(SP)[names(SP) %in% c("SOCIETA","SOCIETÓ", "SOCIETO","SOCIETG")]
#   "CODE_3R"->names(SP)[names(SP) %in% c("N2K_CODE", "CODE_OLD")]
#   "CODE_4R"->names(SP)[names(SP) %in% c("CODE_NEW", "NEW_CODE")]
#   "NAME_SP_3R"->names(SP)[names(SP) %in% c("SPECIES_1", "SPECIE", "NAME_OLD", "SPECIES")]
#   "NAME_SP_4R"->names(SP)[names(SP) %in% c("NEW_NAME", "SPECIE_NEW")]
# 
#    
#    ix<-which(!names(SP) %in% standard_names)
#    xi<-which(!names(standard_names) %in% SP)
#    print(ix)
# 
#    cat(paste0(basename(spp[i])," -- COLONNE MANCANTI IN SHP (ELIMINARE?):  "))
#    print(names(SP)[ix])
#    # print(paste0(basename(spp[i])," -- COLONNE DA ELIMINARE? -> ", names(SP)[xi]))
# }
# 
# 
# }
# 
# # "REG_BIO_1" "REG_AMM_1" : ridondanti, buttare
# # "REG2022" : buttare? info ridondante con REG_AMM, inserita solo per poche righe
#  
# 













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
    "SOCIETA"->names(SP)[names(SP) %in% c("Società", "SOCIETA", "società", "Societ\xe0", "SOCIETÃ_", "SocietÃ_","Societo")]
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

bbb$NREG4RB
bbb$NREG4RB<-ifelse(is.na(bbb$NREG4RB), NA, paste0("[", bbb$NREG4RB, "]"))
bbb$NOTE_REG4R<-paste(bbb$NREG4RA, bbb$NREG4RB)
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA NA"] <- NA
bbb$REGIONE<-ifelse(is.na(bbb$REGIONE), NA, paste0("[", bbb$REGIONE, "]"))
bbb$NOTE_REG4R<-paste(bbb$NREG4RA, bbb$REGIONE)
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA NA"] <- NA
bbb$NOTE_REG4R[bbb$NOTE_REG4R == "NA"] <- NA
bbb$NOTE_REG4R


bbb$NREG4RB
bbb$SOCIETA<-ifelse(is.na(bbb$SOCIETA), NA, paste0("[", bbb$SOCIETA, "]"))
bbb$NOTE_SOC4R<-ifelse(is.na(bbb$SOCIETA), paste(bbb$NOTE_SOC), paste(bbb$NOTE_SOC, bbb$SOCIETA))
bbb$NOTE_SOC4R[bbb$NOTE_SOC4R == "NA NA"] <- NA
bbb$NOTE_SOC4R[bbb$NOTE_SOC4R == "NA"] <- NA

head(bbb)


bbb2<-bbb[,c("CELLCODE","EOFORIGIN","NOFORIGIN","REG_BIO", "REG_AMM",
             "NAME_SP_3R","CODE_3R", "NAME_SP_4R", "CODE_4R",  
             "GRUPPO",  "III_REPORT",  "IV_REPORT", 
             "NOTE_REG4R","NOTE_SOC4R", "CODE")]


hab<-read_sf("C:/Users/daniele.deangelis/Downloads/4xxx/4xxx/SISV4060.shp")
regioni.names<-names(hab[9:29])
bbb2[,regioni.names[1:21]] <- NA
bbb2[,paste0("NOTE_", regioni.names[1:21])] <- NA

bbb2$NOTE_SOC <- NA

st_write(subset(bbb2, CODE  =="1086"), paste0("1086", "_prova_file.shp"), append=F)


for(h in 1:length(unique(bbb2$CODE))){
  sph<- unique(bbb2$CODE)[h]
  exp<- subset(bbb2, CODE == sph)
  nam<- paste0("newmap_", sph, ".shp")
  exp2<-exp[,!names(exp) %in% c("CODE")]
  write_sf(exp2, )
}

