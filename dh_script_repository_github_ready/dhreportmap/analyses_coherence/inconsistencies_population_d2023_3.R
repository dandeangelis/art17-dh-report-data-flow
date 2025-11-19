library(readxl)
library(sf)
library(raster)
library(xlsx)
library(openxlsx)

# Confini regionali
reg<-read_sf("./data/Limiti01012023_g/Reg01012023_g/Reg01012023_g_WGS84.shp")
reg.3035<-st_transform(reg,3035)

#Rete Natura 2000: file scaricato da https://download.mase.gov.it/Natura2000/Trasmissione%20CE_dicembre2023/
#1. File UTM32 e UTM33 aperti in QGIS
#2. Geometrie risolte
#3. Ottenuto il merge dei due shapefile:
rnat.<-read_sf("./data/Rete Natura 2000/N2000_2023_12_15_UTM32_UTM33_Merged.shp")
rnat<-subset(rnat., tipo_sito != "A") #seleziono solo siti non A
nrow(rnat) #2646 siti
head(rnat)
head(rnat$codice)

#File contentente informazioni sulle popolazioni in categoria D
popD. <-read_xlsx("C:/Users/daniele.deangelis/OneDrive - ISPRA/Documenti/Work/Teams/Convenzione MiTE/IT NAT2000_2023/species_extracted.xlsx", 1)
table(popD.$SPECIES_POPULATION, useNA = "ifany")
popD <- subset(popD., (SPECIES_POPULATION == "D" & popD.$SITE_CODE %in% rnat$codice)) #tengo solo specie con popolazioni D presenti in siti non A

# Vettore Unit createo da alessandra
unito<-read_sf("./data/Rete Natura 2000/IT_N2000_dic_2023/Nuovo vettore unito 2023.shp")


library(dplyr)
#N specie con popolazione D per ciascun gruppo
popD %>% filter(SPECIES_GROUP %in% c("I","F","A","R","M", "P")) %>% group_by(SPECIES_GROUP) %>% summarise(unique_levels = n_distinct(SPECIES_NAME))
#N siti con popolazione D
popD %>% filter(SPECIES_GROUP %in% c("I","F","A","R","M","P")) %>% group_by(SPECIES_GROUP) %>% group_by(SPECIES_CODE) %>% count()

#Siti contententi popolazioni D
(sitesD <- popD$SITE_CODE)
length(unique(sitesD)) #N siti RNAT2000 contenenti specie categoria D

#Seleziona siti RNAT2000 contenenti specie categoria D
rnat.etrs89<-st_transform(rnat,3035)
rnatD.etrs89 <- subset(rnat.etrs89, rnat.etrs89$codice %in% sitesD)
nrow(rnatD.etrs89) #N siti contenenti specie categoria D


group<- c("Mammiferi", "Chirotteri", "Anfibi e rettili", "Invertebrati", "Pesci")
GROU<-c()
specie<-c()
NROWS<-c()
for(j in 1:length(group)){
  
  print(group[j])
  (spp<-list.files(paste0("./data/Mappe_Distribuzione/",group[j],"/"),
                   pattern="*.shp$", full.names = T, recursive=T))
  
  
  
  
  # 
  # 
  # # # QUICK CHECK: La colonna 12 è SEMPRE la colonna con l'indicazione della presenza della specie nel quarto report?
  # # for(i in 1:length(spp)){
  # #   SP <-read_sf(spp[i])
  # #   print(names(SP[,12]))
  # # }
  # # #NO
  # 
  # 
  # # QUICK CHECK: Come si chiamano le colonne?
  # for(i in 1:length(spp)){
  #   SP <-read_sf(spp[i])
  #   names(SP)[names(SP)=="Società"]<-"societa"
  #   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
  #   names(SP)<-toupper(gsub(" ", "_", names(SP)))
  #   print(basename(spp[i]))
  #   print(colnames(SP))
  # }
  # 
  # 
  # # QUICK CHECK: Esiste in TUTTI i layers una colonna chiamata "IV_REPORT"?
  # for(i in 1:length(spp)){
  #   SP <-read_sf(spp[i])
  #   names(SP)[names(SP)=="Società"]<-"societa"
  #   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
  #   names(SP)<-toupper(gsub(" ", "_", names(SP)))
  #   print("IV_REPORT" %in% names(SP))
  # }
  
  # 
  # tofix<-c()
  # for(i in 1:length(spp)){
  #   SP <-read_sf(spp[i])
  #   names(SP)[names(SP)=="Società"]<-"societa"
  #   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
  #   names(SP)<-toupper(gsub(" ", "_", names(SP)))
  #   tofix[i]<-paste(("IV_REPORT" %in% names(SP)))
  #   #print("IV_REPORT" %in% names(SP))
  # }
  # (sk <-spp[which(tofix == FALSE)])#QUali shapefile non hanno un campo "IV_REPORT"
  # skip_for_now <- gsub(".shp", "", skip_for_now<-basename(sk))
  # 
  # # # QUICK CHECK: Quale campo indica presenza?
  # for(i in 1:length(spp)){
  #   SP <-read_sf(spp[i])
  #   names(SP)[names(SP)=="Società"]<-"societa"
  #   names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
  #   names(SP)<-toupper(gsub(" ", "_", names(SP)))
  #   print(table(SP$IV_REPORT, useNA = "ifany"))
  # }
  
  
  # A quali specie è associata almeno una popolazione di categoria D?
  sp.<-gsub(".shp", "", basename(spp))
  sp.[which(sp. %in% popD$SPECIES_CODE)]
  spindex<-which(sp. %in% popD$SPECIES_CODE)
  spp[spindex]
  
  (path<-paste0("./data/Verifica_coerenza/results/",group[j], "/"))
  
  
  # Per ciascuna specie, apri il layer distribuzione, seleziona celle "si", interseca con siti natura 2000
  for(i in 1:length(spindex)){
    aggregated<-NULL
    output<-NULL
    openfile<-spp[spindex[i]]#select file corresponding to species with population D
    SP <-read_sf(openfile) #open distribution grid
    
    #fix some column names
    names(SP)[names(SP)=="Società"]<-"societa"
    names(SP)[names(SP)=="Societ\xe0"]<-"SOCIETA"
    names(SP)[-ncol(SP)]<-toupper(gsub(" ", "_", names(SP)[-which(names(SP)=="geometry")])) #risolve un problema dovuto al cambio nome nella colonna "geometry" che in questo modo escludiamo e resta col suo nome
    sp.id<- gsub(".shp", "", basename(openfile)) #extract species id
    print(sp.id) #print species id
    
    sites_with_sp<-subset(popD., SPECIES_CODE == as.numeric(sp.id))$SITE_CODE
    
    sites_with_spD<-subset(popD, SPECIES_CODE == as.numeric(sp.id))$SITE_CODE #select code(s) of site(s) where sepecies "sp.id" has population D
    SP.pres<-subset(SP, IV_REPORT=="si") #select only cell(s) with presence
    st_crs(SP.pres)<-3035
    sint <- st_intersects(SP.pres,rnatD.etrs89[rnatD.etrs89$codice %in% sites_with_spD,], sparse=F) #find cell(s) where the species is present and intersects sites where the population is D
    
    #####
    Sp.mat<-SP.pres[apply(sint, 1, any),] #cells where the species is present and the population is D
    #####
    
    if(nrow(Sp.mat)>0){
      #####
      joined <- st_join(Sp.mat, subset(rnat.etrs89, codice %in% sites_with_sp))
      #aggregated <- stats::aggregate(joined$codice, by = list(joined$CELLCODE), FUN = function(x) x, simplify=T)
      aggregated <- aggregate(codice~CELLCODE, data = joined, paste0, collapse="; ")
      
      names(aggregated)<-c("CELLCODE", "SITI_RNAT2000")
      aggregated$SITI_RNAT2000 <- lapply(aggregated$SITI_RNAT2000, 2, FUN=unlist)
      final<-merge(Sp.mat, aggregated, by="CELLCODE")
      final$SITI_RNAT2000<-sapply(final$SITI_RNAT2000, function(lst) paste(lst, collapse = ", "))
      #####
      
      output<-as.data.frame(st_drop_geometry(final))
      output_filename1<-paste0(path, sp.id, "_PopD_Check.xlsx")
      output_filename2<-paste0(path, sp.id, "_PopD_Check.shp")
      write_sf(final, output_filename2)
      
      if("NOTE" %in% colnames(output)){
        output$NOTE<- stringr::str_conv(output$NOTE, "UTF-8")}
      if("NOTE_SOC" %in% colnames(output)){
        output$NOTE_SOC<- stringr::str_conv(output$NOTE_SOC, "UTF-8")}
      
      output$AZIONE_SUGGERITA <- NA
      output$MOTIVAZIONE <- NA
      output$NOTE_AGGIUNTIVE <- NA
      output$NOME_COGNOME_VALIDATORE <- NA
      
      
      
      # Create workbook
      wb = createWorkbook()
      # Add worksheet "Sheet1" to the workbook
      addWorksheet(wb, "Sheet1")
      # Add Customers dataframe to the sheet "Sheet1"
      writeData(wb, sheet = "Sheet1", x = output, startCol = 1)
      # Add worksheet "Drop-down values" to the workbook
      addWorksheet(wb, "AZIONE_SUGGERITA")
      addWorksheet(wb, "MOTIVAZIONE")
      
      # Create drop-down values dataframe
      keep_or_drop = data.frame("AZIONE_SUGGERITA" = c("Mantenere", "Eliminare", "Non valutabile"))
      MOTIVAZIONE = data.frame("MOTIVAZIONE" = c("Da mantenere per presenza di nuove segnalazioni nella cella (indicare numero e tipo di ogni segnalazione)", 
                                                 "Da mantenere per presenza significativa di altri siti con popolazioni diverse da D",
                                                 "Da eliminare per mancanza segnalazioni nella cella (post 2000)",
                                                 "Da eliminare per assenza di habitat idoneo",
                                                 "Altro (specificare in 'Note aggiuntive')",
                                                 "Non valutabile per assenza di elementi")
      )
      
      # Add drop-down values dataframe to the sheet "Drop-down values"
      writeData(wb, sheet = "AZIONE_SUGGERITA", x = keep_or_drop, startCol = 1)
      writeData(wb, sheet = "MOTIVAZIONE", x = MOTIVAZIONE, startCol = 1)
      
      # Add drop-downs to the column Gender on the worksheet "Customers"
      dataValidation(wb, "Sheet1", col = ncol(output)-3, rows = 1:nrow(output)+1, type = "list", value = 
                       "'AZIONE_SUGGERITA'!$A$2:$A$4")
      # Add drop-downs to the column Gender on the worksheet "Customers"
      dataValidation(wb, "Sheet1", col = ncol(output)-2, rows = 1:nrow(output)+1, type = "list", value = 
                       "'MOTIVAZIONE'!$A$2:$A$7")
      # Save workbook
      saveWorkbook(wb,output_filename1, overwrite = TRUE)
      
      #write.xlsx2(output, output_filename1)
      
      
      # png(paste0(path, sp.id,".png"))
      # plot(st_geometry(reg.3035))
      # plot(SP.pres$geometry, add=T)
      # title(paste(sp.id))
      # plot(Sp.mat$geometry, add=T, col="red")
      # dev.off()
      
      GROU <-c(GROU, group[j])
      specie<-c(specie, sp.id)
      NROWS<-c(NROWS, nrow(output))
    }else{
      print(paste0("WARNING! Species ", sp.id, " has no cells where species is present containing sites with population D."))
    }
    
    
  }
}
DF<-data.frame(group=GROU, species_code=specie, n_cells=NROWS)
write.xlsx(DF, "Summary_analysis.xlsx")

