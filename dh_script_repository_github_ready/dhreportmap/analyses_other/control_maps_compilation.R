# Casi da correggere:
# 1) REG diverso da 0,1,999
# 2) REG = 0 + campo note vuoto
# 3) Campo "IV Report" vuoto + Campo "REG" = 1 (cella NUOVA) + campo note vuoto
# 4) REG = 0 + campo RETEN2000 = "fuori"/"dentro"
# 5) REG = 999 + campo RETEN2000 = "fuori"/"dentro"
# 6) REG = 0 + campo note + campo RETE2000 questo caso è nella regione Sardegna riferito ad Alosa fallax e Testudo hermanni
# 7) REG=999, campo "IV Report" vuoto + campo NOTE REG e campo RETEN2000 compilato
# 8) REG = 0, campo "IV report" vuoto 

ckl.sp <- read_xlsx("./data/Checklist/Checklist art 17.xlsx",2)
ckl.sp <- ckl.sp %>% select("speciescode", "taxonomical group")

names(ckl.sp) <- c("CODE_SP", "GRUPPO")
ckl.sp$CODE_SP <- as.character(ckl.sp$CODE_SP)

vascular <- ckl.sp %>% filter(GRUPPO == "Vascular plants")
nonvascular <- ckl.sp %>% filter(GRUPPO == "Non-vascular plants")


library(readxl)
library(dplyr)

combined_results_m <- readxl::read_xlsx(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Marini_", "20241106", ".xlsx"), 1)
#combined_results_i <- readxl::read_xlsx(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Terrestri_", "20241106", ".xlsx"), 1)
combined_results_i <- read.csv(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Terrestri_", "20241106", ".csv"))

combined_results_m$REG_AMM <-NA

mappe_modificate <-rbind(combined_results_i, combined_results_m[,names(combined_results_i)])

mappe_modificate$CODE_SP <- as.character(mappe_modificate$CODE_SP)

map999_marini <-combined_results_m %>% filter(REG == "999")
unique(map999_marini$CODE_SP)

map999_terrestri <-combined_results_i %>% filter(REG == "999")

toedit<-map999_terrestri[!map999_terrestri$GRUPPO %in% c("", "Mammals","Reptiles","Molluscs", "Fish", "Amphibians", "Arthropods"),]
unique(toedit$GRUPPO)
unique(toedit$CODE_SP)


table(mappe_modificate$GRUPPO, useNA = "ifany")
mappe_modificate$GRUPPO <- ifelse(
  is.na(mappe_modificate$GRUPPO) & mappe_modificate$CODE_SP %in% vascular$CODE_SP, "Vascular plants", ifelse(
    is.na(mappe_modificate$GRUPPO) & mappe_modificate$CODE_SP %in% nonvascular$CODE_SP, "Non-vascular plants",
    mappe_modificate$GRUPPO
  )
)
table(mappe_modificate$GRUPPO, useNA = "ifany")



as.vector(unique(mappe_modificate[is.na(mappe_modificate$GRUPPO),"CODE_SP"]))

codice_ <- paste(mappe_modificate$CODE_SP, mappe_modificate$schema, sep="_")
codice_u <- unique(codice_)
cc<-unlist(lapply(strsplit(codice_u, "_"), "[[", 1))
rr<-unlist(lapply(strsplit(codice_u, "_"), "[[", 2))

mmm<-mappe_modificate %>%
  group_by(schema, CODE_SP) %>%  # Keep only unique rows based on var1 and var2
  summarise(count=n())
table(mmm$schema)

### 1. VALORI ERRATI NEL CAMPO REG (diversi da 1, 0 ,999) 
# (AZIONE RICHIESTA: CORREGGERE VALORE INSERITO)
err_reg1 <- mappe_modificate %>% filter(!REG %in%  c("1","0","999"))
table(err_reg1$schema)# n celle errate per regione
err_reg1 %>% 
  group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>% 
  select(schema) %>%
  table() #n mappe errate per regione
err_reg1$TIPO_ERRORE <- "ERRORE1: VALORI NEL CAMPO REG DIVERSI DA 1, 0 ,999"
err_reg1$AZIONE_RICHIESTA <- "CORREGGERE VALORE INSERITO"



### 2. MANCATA COMPILAZIONE DEL CAMPO NOTE PER CELLE DA SPEGNERE; REG = 0 + campo note vuoto 
# (AZIONE RICHIESTA: COMPILARE CAMPO NOTE [oppure correggere in caso di errore inserimento nel campo REG])
err_reg2 <- mappe_modificate %>% filter(REG %in% c("0") & is.na(NOTE_REG) & !is.na(IV_REPORT))
table(err_reg2$schema)# n celle errate per regione
err_reg2 %>% 
  group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>% 
  select(schema) %>%
  table() #n mappe errate per regione
err_reg2$TIPO_ERRORE <- "ERRORE2: MANCATA COMPILAZIONE DEL CAMPO NOTE PER CELLE DA SPEGNERE"
err_reg2$AZIONE_RICHIESTA <- "COMPILARE CAMPO NOTE"


### 3. MANCATA COMPILAZIONE DEL CAMPO NOTE PER CELLA ACCESA EX NOVO; Campo "IV Report" vuoto + Campo "REG" = 1 (cella NUOVA) + campo note vuoto 
# (AZIONE RICHIESTA: COMPILARE CAMPO NOTE)
err_reg3 <- mappe_modificate %>% filter(is.na(IV_REPORT) & REG %in% c("1") & is.na(NOTE_REG))
table(err_reg3$schema)# n celle errate per regione
err_reg3 %>% group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>%
  select(schema) %>%
  table() #n mappe errate per regione
err_reg3$TIPO_ERRORE <- "ERRORE3: MANCATA COMPILAZIONE DEL CAMPO NOTE PER CELLA ACCESA EX NOVO"
err_reg3$AZIONE_RICHIESTA <- "COMPILARE CAMPO NOTE E CAMPO RETEN2000"


### 4. POSSIBILE ERRATO INSERIMENTO: CELLA DA SPEGNERE CON INDICAZIONE in campo RETEN2000; REG = 0 + campo RETEN2000 non nullo 
# (AZIONE RICHIESTA: VA SOSTITUITO CON '1' o va modificato il testo in RETEN2000? Se una segnalazione ricade "fuori" la rete ma dentro la cella, la cella deve essere mantenuta accesa; oppure va corretto il campo RETEN2000)
err_reg4 <- mappe_modificate %>% filter(REG %in% c("0") & !is.na(RETEN2000) & !RETEN2000 %in% c("non so", "Non so", "NON SO"))
table(err_reg4$schema)# n celle errate per regione
err_reg4 %>% group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>%
  select(schema) %>%
  table() #n mappe errate per regione
err_reg4$TIPO_ERRORE <- "ERRORE4: POSSIBILE INCOERENZA TRA CAMPO REG E CAMPO RETEN2000"
err_reg4$AZIONE_RICHIESTA <- "SOSTITUIRE CAMPO REG CON '1' O CORREGGERE ELIMINANDO CAMPO RETEN2000"



### 5. POSSIBILE ERRATO UTILIZZO DEL CODICE 999: CAMPO "SVUOTATO" (REG = 999) + campo NOTE o RETEN2000 non vuoti. 
# (AZIONE RICHIESTA: VERIFICARE. '999' VA SOSTITUITO CON '0'?);
# Verificare che '999' sia correttamente utilizzato per indicare un errore di digitazione nella tabella attributi di GeoNode
# Se si vuole indicare lo spegnimento della cella, bisogna inserire il valore '0', non '999', e va mantenuta l'informazione nei campi NOTE e RETEN2000; 
err_reg5 <- mappe_modificate %>% filter(REG %in% c("999") & (!is.na(NOTE_REG) | !is.na(RETEN2000)) & IV_REPORT == 1)
table(err_reg5$schema)# n celle errate per regione
err_reg5 %>% group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>%
  select(schema) %>%
  table() #n mappe errate per regione
err_reg5$TIPO_ERRORE <- "ERRORE5: ERRATO UTILIZZO DEL CODICE 999"
err_reg5$AZIONE_RICHIESTA <- "SOSTITUIRE CON 0 PER CELLE DA SPEGNERE"


### 6. POSSIBILE ERRATO UTILIZZO DEL CODICE 999: CAMPO "SVUOTATO" (REG = 999) + campo NOTE o RETEN2000 non vuoti. 
# (AZIONE RICHIESTA: VERIFICARE. '999' VA SOSTITUITO CON '0'?);
# Verificare che '999' sia correttamente utilizzato per indicare un errore di digitazione nella tabella attributi di GeoNode
# Se si vuole indicare lo spegnimento della cella, bisogna inserire il valore '0', non '999', e va mantenuta l'informazione nei campi NOTE e RETEN2000; 
err_reg6 <- mappe_modificate %>% filter(REG %in% c("999") & (!is.na(NOTE_REG) | !is.na(RETEN2000)) & is.na(IV_REPORT))
table(err_reg6$schema)# n celle errate per regione
err_reg6 %>% group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>%
  select(schema) %>%
  table() #n mappe errate per regione
err_reg6$TIPO_ERRORE <- "ERRORE6: ERRATO UTILIZZO DEL CODICE 999"
err_reg6$AZIONE_RICHIESTA <- "SOSTITUIRE CON 1 PER CELLE DA ACCENDERE"


### 7. CELLA NON ACCESA NEL IV REPORT "DA SPEGNERE";  REG = 0, campo "IV report" vuoto
# (AZIONE RICHIESTA: controllare inserimento note per cella non accesa nel IV REPORT indicata dalla regione come "da spegnere") 
err_reg7 <- mappe_modificate %>% filter(is.na(IV_REPORT) & REG %in% c("0") & is.na(NOTE_REG))

table(err_reg7$schema)# n celle errate per regione
err_reg7 %>% group_by(schema, CODE_SP) %>% 
  summarise(count= n()) %>%
  select(schema) %>%
  table() #n mappe errate per regione
err_reg7$TIPO_ERRORE <- "ERRORE7: SI INDICA DI SPEGNERE CELLA NON ACCESA NEL IV REPORT"
err_reg7$AZIONE_RICHIESTA <- "COMPILARE CAMPO NOTE"

tab_err <- rbind(err_reg1, err_reg2,err_reg3,err_reg4,err_reg5,err_reg6, err_reg7)


table(tab_err$TIPO_ERRORE, tab_err$schema)


#View(tab_err[tab_err$schema=="VEN",])
#View(tab_err[tab_err$schema=="VEN",c("CELLCODE","REG","NOTE_REG", "RETEN2000", "TIPO_ERRORE", "AZIONE_RICHIESTA")])
library(writexl)

write_xlsx(tab_err, "./data/_Raccolta Dati V Report/Correzioni mappe richieste/Correzioni_Mappe_all_06112024.xlsx")

regions <- unique(tab_err$schema)
# Loop through each region and export to Excel
for (region in regions) {
  # Subset the data for each region
  subset_df <- tab_err %>% filter(schema == region)
  
  # Create a filename based on the region
  file_name <- paste0("./data/_Raccolta Dati V Report/Correzioni mappe richieste/Correzioni_Mappe_06112024", region, ".xlsx")
  
  # Write the subset to an Excel file
  write_xlsx(subset_df, file_name)
}

# ### xxx. SPEGNIMENTO CELLA DA VERIFICARE (la compilazione del campo RETEN2000 lascia presuporre un'errata interpretazione delle linee guida). REG = 0 + campo RETE2000  non nullo - questo caso è nella regione Sardegna riferito ad Alosa fallax e Testudo hermanni
# # (AZIONE RICHIESTA: VA SOSTITUITO CON '0'?)
# err_reg6 <- mappe_modificate %>% filter(REG %in% c("0") & !is.na(RETEN2000) & !is.na(NOTE_REG))
# table(err_reg6$schema)# n celle errate per regione
# err_reg6 %>% group_by(schema, CODE_SP) %>% 
#   summarise(count= n()) %>%
#   select(schema) %>%
#   table() #n mappe errate per regione

# ### xxx. PRESUNTO: REG=999, campo "IV Report" vuoto + campo NOTE REG e campo RETEN2000 compilati
# # (AZIONE RICHIESTA: VA SOSTITUITO CON '0'?); Verficare. Se si vuole indicare lo spegnimento della cella, bisogna inserire il valore '0', non '999', e va mantenuta l'informazione nei campi NOTE e RETEN2000; 
# err_reg7 <- mappe_modificate %>% filter(REG %in% c("999") & !is.na(NOTE_REG) & !is.na(RETEN2000))
# table(err_reg7$schema)# n celle errate per regione
# err_reg7 %>% group_by(schema, CODE_SP) %>% 
#   summarise(count= n()) %>%
#   select(schema) %>%
#   table() #n mappe errate per regione
# err_reg7$TIPO_ERRORE <- "ERRORE 6"

