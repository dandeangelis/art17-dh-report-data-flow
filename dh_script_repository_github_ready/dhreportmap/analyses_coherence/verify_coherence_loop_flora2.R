library(sf)
library(dplyr)
library(ggplot2)
library(ggpattern)
library(readxl)
regioni <- c("ABR", "BAS" , "CAL", "CAM", "EMR", "FVG", "LAZ", "LIG", "LOM", "MAR", "MOL", 
             "PAB", "PAT", "PIE", "PUG", "SAR", "SIC", "TOS", "UMB", "VAL", "VEN")
### La presente verifica di coerenza è sviluppata a partire dalle mappe di inizio Fase 2 - mappe regionali aggregate senza giudizio degli esperti.
### Carico il file join tra poligoni RN2000 e DB RN2000, selezionando solo i siti che riportano la presenza di specie di flora, ed estraggo i codici delle specie di flora indicate nei siti
siti_ <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBspecies_flora.gpkg")
siti_all <- filter(siti_, tipo_sito %in% c("B","C"))
siti_popD <- filter(siti_, tipo_sito %in% c("B","C") & siti_$SPECIES_POPULATION %in% c("D"))
siti <- filter(siti_all, tipo_sito %in% c("B","C") & siti_all$SPECIES_POPULATION %in% c("A","B","C"))
rm(siti_)

codici_flora_nei_siti <- sort(unique(siti_all$SPECIES_CODE))
print(codici_flora_nei_siti)

#Eliminazioni (MASE)
elim <- read_xlsx("./data/Verifica Coerenza 2025/documenti MASE/confronti_per ISPRA/eliminazioni_aggiunte_N2000_2017_2024/Specie eliminate_2017_2024.xlsx")
elim <- filter(elim, is.na(elim$'2024SPECIES_NAME'))

### Seleziono i codici delle specie di flora in allegato II (AnnexII = "Y" o "Y-CTC" o "Y-HTL")) riportate nella checklist italiana ("Art 17 checklist_v1.2_complete.xlsx")
ckl <- readxl::read_xlsx("./data/Checklist/2. Art 17 checklist_v1.2_complete.xlsx",2) %>% filter(country == "IT")
specie_allegato_II <- filter(ckl, AnnexII %in% c("Y","Y-CTC","Y-HTL")) #'Y-CTC' and 'Y-HTL' means the species is listed in this annex under a different name (split taxa or a synonym) or at a higher level
#Seleziona specie flora in ckl
flora_allegato_II <- specie_allegato_II %>% 
  rename(taxonomical_group = `taxonomical group`) %>% 
  filter(taxonomical_group %in% c("Vascular plants","Non-vascular plants"))
#table(flora_allegato_II$taxonomical_group)
codici_flora_allegatoII <- sort(unique(flora_allegato_II$speciescode))
print(codici_flora_allegatoII)

### Domanda 1: quali specie di allegato II non sono riportate nei FS dei siti?
specie_scoperte <- codici_flora_allegatoII[which(!codici_flora_allegatoII %in% codici_flora_nei_siti)]
left_join(data.frame(speciescode = specie_scoperte), ckl, by="speciescode")

### Domanda 2: quali specie sono riportate nei FS dei siti ma non sono in checklist Ann II?
specie_scoperte2 <- codici_flora_nei_siti[which(!codici_flora_nei_siti %in% codici_flora_allegatoII)]
specie_scoperte2 <- as.double(codici_flora_nei_siti[which(!codici_flora_nei_siti %in% codici_flora_allegatoII)])
left_join(data.frame(speciescode = specie_scoperte2[!is.na(specie_scoperte2)]), ckl, by="speciescode")
#Osmoderma italicum è già stato segnalato come da aggiungere nella ckl CE.

output_path <- c("./data/Verifica Coerenza 2025/outputR/flora")
file_paths <- list.files("./data/_Raccolta Dati V Report/dhREPORTmap/Mappe aggregate per Fase2/flora/", recursive=T, full.names = T)


### ESCLUDO SPECIE MARINE
ckl_non_marini <- filter(ckl, region != "MMED")
codici_flora_nei_siti <- codici_flora_nei_siti[codici_flora_nei_siti %in% ckl_non_marini$speciescode]

start <- Sys.time()

sink("./data/Verifica Coerenza 2025/outputR/flora/outputR_coerenza_flora.txt")
DF <- data.frame()
for (i in 1:length(codici_flora_nei_siti)){
  
  print("------------------")
  
  celle_fuori_rete <- NULL
  celle_popD <- NULL
  celle_siti_eliminati <- NULL
  celle_fuori_rete0 <- NULL
  
  all_subsets <- list()
  
  #codice specie nel sito
  
  print(codice_ <- codici_flora_nei_siti[i])
  
  #apri mappa (inizio Fase 2)
  mappa <- read_sf(file_paths[grep(codice_, file_paths)])
  
  #nome specie nella mappa
  print(nome_ <- unique(mappa$NAME_SP))
  
  #seleziona celle accese 
  celle_accese <- filter(mappa, SINTESI1 %in% c("CONF","DUB","NEW", "OLD")) #quali celle definiamo accese dopo il lavoro degli esperti?
  
  #seleziona siti di presenza
  siti_di_presenza <- filter(siti, SPECIES_CODE == codice_)
  nrow(siti_di_presenza)
  
  #ex CASO II: Siti con presenza specie/habitat (esclusi i siti con popolazione D) che non intersecano nemmeno una cella accesa
  intersect_siti_presenza_celle_accese <- st_intersects(siti_di_presenza, celle_accese)
  siti_scoperti <- siti_di_presenza[lengths(intersect_siti_presenza_celle_accese) == 0, ]
  if(nrow(siti_scoperti)>0){
    # plot(celle_accese$geom, col="green")
    # plot(siti_di_presenza$geom, col="grey",add=T)
    # plot(siti_scoperti$geom, col="red")
    write_sf(siti_scoperti, paste0(output_path,"/Siti_scoperti_per_",nome_,"_codice_",codice_,".gpkg"))
    print(paste0(nrow(siti_scoperti), " sito/i in cui è riportata la specie/habitat non intersecano almeno una cella di presenza"))
  }else{print("Tutti i siti in cui è riportata la specie/habitat intersecano almeno una cella di presenza")}
  
  #ex CASO I  - verifica copertura rete: celle fuori rete = celle di presenza della specie/habitat che non intersecano nemmeno un sito (A,B,C) dove è riportata la specie/habitat
  intersect_celle_accese_siti_presenza <- st_intersects(celle_accese, siti_di_presenza)
  #celle_fuori_rete <- celle_accese[lengths(intersect_celle_accese_siti_presenza) == 0, ]
  celle_fuori_rete0 <- celle_accese[lengths(intersect_celle_accese_siti_presenza) == 0, ]
  celle_fuori_rete <- celle_fuori_rete0 %>% #CASO 1 + 3
    filter(
      N2000_REG == "" | is.na(N2000_REG) | # Includo tutte le celle in cui il campo N2000_REG è vuoto 
        grepl("den|parz|non so", N2000_REG, ignore.case = TRUE) # includo tutti i campi in cui almeno una regione riporta la presenza "dentro" o "parzialmente" o "non so"
      
    )
  
  table(celle_fuori_rete$N2000_REG)
  
  if(nrow(celle_fuori_rete) > 0){
    celle_fuori_rete$VERIFICA <- "Caso a: cella fuori rete, verificare la solidità dei dati"
    print(paste0(nrow(celle_fuori_rete), " celle non intersecano neanche un sito (Pop A, B o C)"))
    # celle_fuori_rete
    # plot(celle_accese$geom, col="green")
    # plot(siti_di_presenza$geom, col="grey",add=T)
    # plot(celle_fuori_rete$geom, col="red",add=T)
    all_subsets <- append(all_subsets, list(celle_fuori_rete))
    
    
    # # CASO 4: Celle di presenza che non intersecano siti di presenza (CASO 1) dove l'unico valore in RNAT2000 = "fuori" (e mai "dentro" o "parzialmente"): sono celle che potrebbero restare accese
    # filtered_df2 <- subset(
    #   celle_fuori_rete,
    #   grepl("fuo", N2000_REG, ignore.case = TRUE) & !grepl("dentro|parzialmente", N2000_REG, ignore.case = TRUE)
    # )
    # if(nrow(filtered_df2)>0){
    #   plot(celle_accese$geom, col="green")
    #   plot(siti_di_presenza$geom, col="grey",add=T)
    #   plot(siti_scoperti$geom, col="darkred", add=T)
    #   plot(filtered_df2$geom, col="purple", add=T)}else{print("Nessuna cella")}
    # 
    # }
    
    
    ### CASO POP D
    siti_popD_i <- filter(siti_popD, SPECIES_CODE == codice_)
    # Convert the matrix output of st_intersects to a logical vector using rowSums
    intersects_logical <- rowSums(st_intersects(celle_fuori_rete, siti_popD_i, sparse = FALSE)) > 0
    # Subset the grid cells
    celle_popD <- celle_fuori_rete[intersects_logical, ]
    if(nrow(celle_popD) > 0){
      celle_popD$VERIFICA <- "caso a1: cella intersecante solo siti con pop D"
      all_subsets <- append(all_subsets, list(celle_popD))
      print(paste0(nrow(celle_popD), " celle intersecano solo siti con pop D"))
      n_celle_popD <- nrow(celle_popD)
      
    }else{
      n_celle_popD <- 0
      print("Nessuna cella interseca solo siti con pop D")}
    
    
    ### ex CASO 5: la cella contiene solo un sito dove la specie/habitat è stata eliminata
    elim_i <- filter(elim, elim$'2017SPECIES_CODE'== codice_) %>% select('2017SITE_CODE')
    if(nrow(elim_i) > 0){
      siti_eliminati <- siti %>% filter(siti$SITE_CODE %in% elim_i$'2017SITE_CODE')
      intersects_logical2 <- rowSums(st_intersects(celle_fuori_rete, siti_eliminati, sparse = FALSE)) > 0
      celle_siti_eliminati <- celle_fuori_rete[intersects_logical2, ]
      
      if(nrow(celle_siti_eliminati) > 0 ){
        celle_siti_eliminati$VERIFICA <- "caso a2: cella intersecante sito/i dove la specie/habitat è stata eliminata"
        all_subsets <- append(all_subsets, list(celle_siti_eliminati))
        print(paste0(nrow(celle_siti_eliminati), " celle intersecano siti dove la specie è stata eliminata"))
        n_celle_siti_elim <- nrow(celle_siti_eliminati)
      }else{print(paste0("Nessuna cella interseca solo siti dove la specie/habitat è stata eliminata"))}
      
      n_celle_siti_elim <- 0
      
    }else{
      n_celle_siti_elim <- 0
      print(paste0("Nessun sito in cui la specie/habitat è stata eliminata"))}
    
    
    # Merge all subsets into one sf object
    if (length(all_subsets) > 0) {
      merged_subsets <- do.call(rbind, all_subsets)
    } else {
      merged_subsets <- NULL # Handle the case where no subsets are created
    }
    
    
    if (!is.null(merged_subsets)) {
      # Aggregate by CELLCODE and concatenate 'description'
      aggregated_shapefile <- merged_subsets %>%
        group_by(CELLCODE) %>%                           # Group by CELLCODE
        summarise(
          across(all_of( c("geom", "EOFORIGIN", "NOFORIGIN", "REG_BIO", "REG_AMM", 
                           "GRUPPO", "NAME_SP", "CODE_SP", "IV_REPORT", regioni, "schema", 
                           "NOTE_REG", "N2000_REG","SINTESI1",
                           "NOTE_IVREG","NOTE_IVEXP")), ~na.omit(.x)[1]),
          VERIFICA = paste(VERIFICA, collapse = "; ") # Concatenate descriptions
        ) %>%
        st_as_sf()                                       # Ensure it remains an sf object
      
      write_sf(aggregated_shapefile, paste0(output_path,"/Celle_verifica_coerenza_",nome_,"_codice_",codice_,".gpkg"))
      
      df <- data.frame(
        "codice" <- codice_,
        "siti_scoperti" = nrow(siti_scoperti),
        "Caso_A" = nrow(celle_fuori_rete),
        "Caso_B" = n_celle_popD,
        "Caso_C" = n_celle_siti_elim,
        "tot" = nrow(aggregated_shapefile),
        "Tot_Celle_accese" = nrow(celle_accese),
        "Tot_celle_fuori_rete" = nrow(celle_fuori_rete0),
        "%Celle fuori" = nrow(celle_fuori_rete0)/nrow(celle_accese)
      )
      
      DF <- rbind(DF,df)
      
    } else {
      aggregated_shapefile <- NULL
    }
  }else{
    print("Tutte le celle intersecano almeno un sito (Pop A, B o C) o sono riportate 'fuori' rete dalla regione")}
}
end <- Sys.time()
end-start

sink()


writexl::write_xlsx(DF, "./data/Verifica Coerenza 2025/outputR/outputR_coerenza_flora.xlsx")



### AGGREGA SITI SCOPERTI FLORA ####
folder_path <- "./data/Verifica Coerenza 2025/outputR/flora"

# Get a list of all the GeoPackage files in the folder
gpkg_files <- list.files(folder_path, pattern = "\\.gpkg$", full.names = TRUE)
  
# Filter the GeoPackage files based on the codes in the vector
  relevant_files <- gpkg_files[sapply(gpkg_files, function(file) {
    any(sapply(vector, function(code) grepl("Siti", file)))
  })]
  
  # Load the relevant GeoPackages into a list of Simple Features (sf) objects
  layers <- lapply(relevant_files, st_read)
  
  # Stack the layers together (assuming you want to bind them by rows or columns)
  # Use `st_union()` for spatial union or `st_combine()` depending on your needs.
  combined_layer <- do.call(rbind, layers)  # For spatial union of all layers
  
  # Save the combined layer as a new GeoPackage
  output_file <- file.path(folder_path, paste("Siti_scoperti_", "flora", ".gpkg", sep = ""))
  st_write(combined_layer, output_file, delete_layer = T)
  

  
  ### AGGREGA CELLE VERIFICA COERENZA FLORA ####
  folder_path <- "./data/Verifica Coerenza 2025/outputR/flora"
  
  # Get a list of all the GeoPackage files in the folder
  gpkg_files <- list.files(folder_path, pattern = "\\.gpkg$", full.names = TRUE)
  
  # Filter the GeoPackage files based on the codes in the vector
  relevant_files <- gpkg_files[sapply(gpkg_files, function(file) {
    any(sapply(vector, function(code) grepl("Celle", file)))
  })]
  
  # Load the relevant GeoPackages into a list of Simple Features (sf) objects
  layers <- lapply(relevant_files, st_read)
  
  # Stack the layers together (assuming you want to bind them by rows or columns)
  # Use `st_union()` for spatial union or `st_combine()` depending on your needs.
  combined_layer <- do.call(rbind, layers)  # For spatial union of all layers
  
  # Save the combined layer as a new GeoPackage
  output_file <- file.path(folder_path, paste("Celle_verifica_coerenza_", "flora", ".gpkg", sep = ""))
  st_write(combined_layer, output_file, delete_layer = T)

