library(DBI)
library(RPostgres)
library(sf)
library(dplyr)
# 
# # PostgreSQL Connection Details
# dbname <- "replace_with_dbname"
# host <- "replace_with_host"
# port <- "replace_with_port"
# user <- "replace_with_username"
# password <- "replace_with_password"
# 
# # Connect to PostgreSQL
# con <- dbConnect(
#   RPostgres::Postgres(),
#   dbname = dbname,
#   host = host,
#   port = port,
#   user = user,
#   password = password
# )



# Define the schemas to extract tables from
schemas <- c("EXP_HAB",
             "EXP_AR",
             "EXP_MA",
             "EXP_OI",
             "EXP_OD",
             "EXP_PE",
             "EXP_PI",
             "EXP_HSM")

############# CREA SINTESI2 ##############

files_to_open<-list.files("./data/Mappe_Distribuzione_per_Regione/Mappe_EXP_Fase2_06mar2025/", recursive = T, full.names = T)  

DF <- data.frame()


start<-Sys.time()

for(skema in schemas){
  
  dir.create(paste0(getwd(), "/Mappe_EXP_Sintesi2_10mar2025/", skema))
  
  files_to_open_skema <- files_to_open[grep(skema, files_to_open)]
  
  for(k in 1:length(files_to_open_skema)){
    
    open_file<-files_to_open_skema[k]
    sf_data <- st_read(open_file)
    sf_data$EXP <- ifelse(!sf_data$EXP %in% c(1,0,"1","0"), NA, sf_data$EXP)
    
    sf_data <- sf_data %>%
      mutate(SINTESI2 = case_when(
        SINTESI1 %in% c("OLD") & EXP == "1" ~ "CONF",  #1
        SINTESI1 %in% c("CONF") & EXP == "1" ~ "CONF", #2
        SINTESI1 %in% c("NEW") & EXP == "1" ~ "NEW",   #3
        SINTESI1 %in% c("DEL") & EXP == "1" ~ "CHECK", #4
        
        #(is.na(EXP) | EXP == "") & (!is.na(NOTE_EXP) & !NOTE_EXP %in% c("NA", "NULL")) ~ "CHECK_NOTE_EXP", #18 (non inserito in SINTESI2; è solo una regola di colorazione)
        
        (is.na(SINTESI1) | SINTESI1 %in% c("")) & EXP == "1" ~ "NEW_EXP", #5
        
        SINTESI1 %in% c("OLD") & EXP == "0" ~ "DEL_EXP", #6
        SINTESI1 %in% c("DEL") & EXP == "0" ~ "DEL",    #9
        SINTESI1 %in% c("CONF") & EXP == "0" ~ "CHECK", #7
        SINTESI1 %in% c("NEW") & EXP == "0" ~ "CHECK",  #8
        
        (is.na(SINTESI1) | SINTESI1 %in% c("")) & EXP == "0" ~ NA_character_, #10
        
        SINTESI1 %in% c("OLD") & (is.na(EXP) | EXP == "") ~ "OLD", #11
        SINTESI1 %in% c("CONF") & (is.na(EXP) | EXP == "") ~ "CONF", #12
        SINTESI1 %in% c("NEW") & (is.na(EXP) | EXP == "") ~ "NEW",   #13
        SINTESI1 %in% c("DEL") & (is.na(EXP) | EXP == "") ~ "DEL",   #14
        
        SINTESI1 %in% c("DUB") & EXP == "0" ~ "DEL", #16
        SINTESI1 %in% c("DUB") & EXP == "1" ~ "CONF", #17
        SINTESI1 %in% c("DUB") & (is.na(EXP) | EXP == "") ~ "DUB", #19
        
        TRUE ~ NA_character_ #15
      ))
    
      
   # table(sf_data$SINTESI2, useNA="ifany")
    
    df <- data.frame(
      "schema" = skema,
      "map" = gsub(".gpkg","",basename(open_file)),
      "name"= unique(sf_data$NAME_SP),
      "code"= unique(sf_data$CODE_SP),
      "group" = unique(sf_data$GRUPPO),
      "iv_rep" = nrow(filter(sf_data, IV_REPORT == "1")),
      "celle_fase1" = nrow(filter(sf_data, SINTESI1 %in% c("OLD","NEW","CONF","DUB"))),
      "celle_fase2" = nrow(filter(sf_data, SINTESI2 %in% c("OLD","NEW","CONF","NEW_EXP","DUB"))),
      "old.s1" = nrow(filter(sf_data, SINTESI1 == "OLD")),
      "old.s2" = nrow(filter(sf_data, SINTESI2 == "OLD")),
      "new.s1" = nrow(filter(sf_data, SINTESI1 == "NEW")),
      "new.s2" = nrow(filter(sf_data, SINTESI2 == "NEW")),
      "conf.s1" = nrow(filter(sf_data, SINTESI1 == "CONF")),
      "conf.s2" = nrow(filter(sf_data, SINTESI2 == "CONF")),
      "del.s1" = nrow(filter(sf_data, SINTESI1 == "DEL")),
      "del.s2" = nrow(filter(sf_data, SINTESI2 == "DEL")),
      "dub.s1" = nrow(filter(sf_data, SINTESI1 == "DUB")),
      "dub.s2" = nrow(filter(sf_data, SINTESI2 == "DUB")),
      "check.s2"= nrow(filter(sf_data, SINTESI2 == "CHECK")),
      "del_exp.s2"= nrow(filter(sf_data, SINTESI2 == "DEL_EXP")),
      "new_exp.s2"= nrow(filter(sf_data, SINTESI2 == "NEW_EXP")),
      "check_note_exp"= nrow(filter(sf_data, (is.na(EXP) | EXP == "") & (!is.na(NOTE_EXP) & !NOTE_EXP %in% c("NA", "NULL"))))
    )
    
    DF <- rbind(
      DF, df
    )
    
    # Save to GeoPackage
    
    gpkg_filename2 <- paste0(
      "./data/Mappe_Distribuzione_per_Regione/Mappe_EXP_Sintesi2_10mar2025/",
      skema, "/",
      basename(open_file)
    )
    
    st_write(sf_data, gpkg_filename2, delete_layer = T, quiet = TRUE)
    
    #message(paste("Saved", table, "to", gpkg_filename))
    
    rm(sf_data)  
  }
}
message("Finished exporting all tables!")

end<-Sys.time()

end-start #  12.6 mins

writexl::write_xlsx(DF, "Sintesi2_Mappe_10mar2025_delexp.xlsx")
DF<-readxl::read_excel("Sintesi2_Mappe_10mar2025_delexp.xlsx")
# dbDisconnect(con)

###
ckl <- readxl::read_xlsx("./data/Checklist/Art 17 checklist_v1.3_complete_2019-2024.xlsx",2) %>% filter(country == "IT")
DF$speciescode <- as.character(DF$code)
ckl$speciescode <- as.character(ckl$speciescode)

ckl_ <- ckl[!duplicated(ckl$speciescode),]

DF$speciescode<-gsub("NEW1","7073",DF$speciescode) #9991
DF$speciescode<-gsub("NEW2","7035",DF$speciescode) #9992
DF$speciescode<-gsub("NEW3","7036",DF$speciescode) #9993
DF$speciescode<-gsub("NEW4","7041",DF$speciescode) #9994
DF$speciescode<-gsub("1322","7059",DF$speciescode) #1322_Myotis nattereri ora la specie nella check list art. 17 ha cambiato nome e codice in 7059

DF_ann <- left_join(DF[!DF$schema %in% c("EXP_HAB"),], ckl_[,c(3,9:13)], by="speciescode")

writexl::write_xlsx(DF_ann, "Sintesi2_Mappe_10mar2025_delexp_annex.xlsx")





