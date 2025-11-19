library(sf)
library(dplyr)

#apro il modello preparato per la fauna
template<-read_sf("./data/Verifica_coerenza/1086_prova_file.shp")

#apro tutte le tabelle per la flora
def<-st_drop_geometry(read_sf("./data/Flora/Materiali realizzazione mappe IV Report ex art17/1426_W. radicans_da esperti SBI/1426_W. radicans_da esperti SBI/1426_def_SBI.shp"))
soc<-st_drop_geometry(read_sf("./data/Flora/Materiali realizzazione mappe IV Report ex art17/1426_W. radicans_da esperti SBI/1426_W. radicans_da esperti SBI/1426_respinte_SBI.shp"))
reg<-st_drop_geometry(read_sf("./data/Flora/Materiali realizzazione mappe IV Report ex art17/1426_W. radicans_da REG Calabria/1426_W. radicans_da REG Calabria/1426_Cal.shp"))

names(template)
names(def)<-toupper(names(def))
#names(def)[names(def)=="GEOMETRY"]<-"geometry"
names(soc)<-toupper(names(soc))
#names(soc)[names(soc)=="GEOMETRY"]<-"geometry"
names(reg)<-toupper(names(reg))
#names(reg)[names(reg)=="GEOMETRY"]<-"geometry"

#unisco tutte le tabelle di flora
names(def)[names(def)=="GRUPPO"] <- "GROUP"
names(soc)[names(soc)=="NOTE_SOC"] <- "NOTE_SOC2"


j<-merge(template, def[,c("CELLCODE", names(def[!names(def) %in% names(template)]))], 
         by="CELLCODE", all.x=T)
jj<-merge(j, soc[,c("CELLCODE", names(soc[!names(soc) %in% names(j)]))],
          by="CELLCODE", all.x=T)
jjj<-merge(jj, reg[,c("CELLCODE", names(reg[!names(reg) %in% names(jj)]))],
           by="CELLCODE", all.x=T)

# j<-st_join(template, def[,!names(def) %in% names(template)])
# jj<-st_join(j, soc[,!names(soc) %in% names(j)])
# jjj<-st_join(jj, reg[,!names(reg) %in% names(jj)])

jjj$GRUPPO <- jjj$GROUP
jjj$NAME_SP_3R <- jjj$SPECIES_1
jjj$CAL[which(jjj$AGGIUNTO == "si")] <- 1
jjj$CAL[which(jjj$ELIMINATO == "si")] <- 0
jjj$NOTE_SOC <-jjj$NOTE_SOC2
jjj$NOTE_CAL <- jjj$NOTE
jjj$APPROV_SOC <- NA
jjj$APPROV_REG <- NA
jjj$NOTE_SOC[which(!is.na(jjj$SOC_SCIEN))] <- jjj$SOC_SCIEN[which(!is.na(jjj$SOC_SCIEN))]

jjj$V_REPORT <- NA
jjj$IV_REPORT[which(jjj$CELLCODE %in% def$CELLCODE)] <- "si"
# jjj$V_REPORT[which(jjj$CAL == 1)] <- "NEW"
# jjj$V_REPORT[which(jjj$CAL == 0)] <- "DEL"
# jjj$IV_REPORT[which(jjj$V_REPORT == "CONF")] <- "si"

jjj.export<-jjj[,c(names(st_drop_geometry(template)),"APPROV_SOC", "APPROV_REG", "V_REPORT", "geometry")]

# View(jjj.export[,c("CELLCODE", "NAME_SP_3R", "REG_AMM", "IV_REPORT",  "CAL", "NOTE_CAL", "NOTE_SOC", "V_REPORT")])

names(jjj.export)
st_write(jjj.export, "./data/WEBGIS/Prova_flora.shp", append=F)



