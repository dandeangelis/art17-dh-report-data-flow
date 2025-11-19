#Quantificazioni
library(readxl)
library(dplyr)


########################## SPECIE ########################################################

#### EXPLOITATION
expl <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/exploitation_annV_20250107.xlsx")

(df <- expl %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(count = n()))
sum(df$count)

(df <- expl %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(unique_codes = n_distinct(species_code)))
sum(df$unique_codes)

(df.expl <- expl %>%
    group_by(regione, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(n.cases.expl = n()))



#### POPULATION
pop <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/Versioni precedenti/population_20250107.xlsx")

(df <- pop %>%
  group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n()))
sum(df$count)

(df <- pop %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(unique_codes = n_distinct(species_code)))
sum(df$unique_codes)

(df.pop <- pop %>%
    group_by(regione, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(n.cases.pop = n()))


#### HABITAT PER LA SPECIE#### HABITAT PER LA SPECIE
hbs <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/Versioni precedenti/habitat_for_sp_20250107.xlsx")

(df <- hbs %>%
  group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n()))
sum(df$count)

(df <- hbs %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(unique_codes = n_distinct(species_code)))
sum(df$unique_codes)

(df.hbs <- hbs %>%
    group_by(regione, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(n.cases.habforsp = n()))
sum(df.hbs$n.cases.habforsp)


#### NATURA 2000
n2k_sp <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/natura2000_sp_20250107.xlsx")
(df <- n2k_sp %>%
  group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n()))

table(df$regione)

(df.n2k <- n2k_sp %>%
    group_by(regione, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(n.cases.n2k = n()))


# Ensure column names are in quotes
df.joined <- df.pop %>%
  full_join(df.hbs, by = c("regione", "taxonomical_group")) %>%
  full_join(df.n2k, by = c("regione", "taxonomical_group"))


writexl::write_xlsx(df.joined, "N_SchedeSpecie_per_Gruppo_e_Regione.xlsx")



library(ggplot2)

# Assuming your data frame is named df and columns are 'regione', 'taxonomical_group', 'n.cases.pop', etc.
ggplot(df.joined, aes(x = regione, y = n.cases.pop, fill = taxonomical_group)) +
  geom_bar(stat = "identity") +
  labs(title = "Count of Cases by Region and Taxonomical Group",
       x = "Region",
       y = "Count of Cases") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# Pivot data to long format to use facets for each metric
library(tidyr)
df_long <- df.joined %>%
  pivot_longer(cols = c(n.cases.pop, n.cases.habforsp, n.cases.n2k),
               names_to = "param",
               values_to = "count")

df_long$param <- as.factor(df_long$param)
levels(df_long$param) <- c("n.cases.pop","n.cases.habforsp","n.cases.n2k")

# Plot with facets for each metric
ggplot(df_long, aes(x = regione, y = taxonomical_group, fill = count)) +
  geom_tile() +
  geom_text(aes(label = count), color = "white") +
  facet_wrap(~ param, scales = "free") +  # Facet by metric with independent color scales
  labs(title = "Specie - numero di casi per ciascun parametro 'urgente' ",
       x = "Region",
       y = "Taxonomical Group") +
  scale_fill_gradient(low = "lightblue", high = "darkblue", na.value = "white") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


(pop %>%
    group_by(regione, taxonomical_group, cod_spe) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(n.cases.pop = n()))

#################http://127.0.0.1:34781/graphics/8ba0327d-8781-4d41-9f7b-93ca58f43543.png######### HABITAT ########################################################


####### AREA COVERED BY HABITAT

area <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/area_covered_by_hab_20250107.xlsx")

(df <- area %>%
  group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n()))
sum(df$count)

(df <- area %>%
    group_by(regione, habitat_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(ncases_area = n()))

#writexl::write_xlsx(df, "N_SchedeHabitatArea_per_Gruppo_e_Regione.xlsx")


n2k_hab <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/natura2000_hab_20250107.xlsx")
(df.n2k_hab <- n2k_hab %>%
  group_by(regione, habitat_group) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(n_cases_nat2000 = n()))

# Ensure column names are in quotes
df.joined.hab0 <- df %>%
  full_join(df.n2k_hab, by = c("regione", "habitat_group"))

writexl::write_xlsx(df.joined.hab0, "N_Schede_Urgenti_per_GruppoHabitat_e_Regione.xlsx")

meas <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/measures_hab_20250107.xlsx")

df <- meas %>%
  group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n())

sum(df.meas$count)

press <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/pressures_threats_hab_20250107.xlsx")

df <- press %>%
  group_by(regione, habitat_code) %>%  # Replace 'variable_name' with the column you want to group by
  summarise(count = n(), .groups= "drop")


# Ensure column names are in quotes
df.joined.hab <- df.area %>%
  full_join(df.meas, by = c("regione", "taxonomical_group")) %>%
  full_join(df.press, by = c("regione", "taxonomical_group"))



############## MAPPE #######
library(readxl)
library(dplyr)

ckl.sp <- readxlckl.sp <- read_xlsx("./data/Checklist/Checklist art 17.xlsx",2)
ckl.sp <- ckl.sp[ckl.sp$country == "IT",]
ckl.sp <- ckl.sp %>% select("speciescode", "taxonomical group")

names(ckl.sp) <- c("CODE_SP", "GRUPPO")
ckl.sp$CODE_SP <- as.character(ckl.sp$CODE_SP)

vascular <- ckl.sp %>% filter(GRUPPO == "Vascular plants")
nonvascular <- ckl.sp %>% filter(GRUPPO == "Non-vascular plants")

combined_results_m <- readxl::read_xlsx(paste0("./data/_Raccolta Dati V Report/dhREPORTmap/Celle aggiornate/Aggiornamento_Mappe_SpHab_Marini_20241106.xlsx"),1)
#combined_results_i <- readxl::read_xlsx(paste0("./data/Mappe_Distribuzione_per_Regione/Aggiornamento_Mappe_SpHab_Terrestri_20241106", ".xlsx")), 1)
combined_results_i <- read.csv(paste0("./data/_Raccolta Dati V Report/dhREPORTmap/Celle aggiornate/Aggiornamento_Mappe_SpHab_Terrestri_", "20241106", ".csv"))[,-1]

combined_results_m$REG_AMM <-NA
combined_results_m$REG_BIO <-"MMED"

mappe_modificate <-rbind(combined_results_i, combined_results_m[,names(combined_results_i)])

mappe_modificate$CODE_SP <- as.character(mappe_modificate$CODE_SP)

map999_marini <-combined_results_m %>% filter(REG == "999")
unique(map999_marini$CODE_SP)

table(map999_marini$CODE_SP)

map999_terrestri <-combined_results_i %>% filter(REG == "999")

toedit<-map999_terrestri[!map999_terrestri$GRUPPO %in% c("", "Mammals","Reptiles","Molluscs", "Fish", "Amphibians", "Arthropods"),]
unique(toedit$GRUPPO)
unique(toedit$CODE_SP)

table(mappe_modificate$GRUPPO, useNA = "ifany")
mappe_modificate$GRUPPO <- ifelse(
   mappe_modificate$CODE_SP %in% vascular$CODE_SP, "Vascular plants", 
   ifelse(mappe_modificate$CODE_SP %in% nonvascular$CODE_SP, "Non-vascular plants",
    mappe_modificate$GRUPPO
  )
)
table(mappe_modificate$GRUPPO, useNA = "ifany")



# ####COMBI
# combi <- mappe_modificate[grep("combi",mappe_modificate$NOTE_REG, ignore.case = T), ]
# combi_veg <- combi[combi$GRUPPO %in% c("Vascular plants", "Non-vascular plants"), ]
# writexl::write_xlsx(combi_veg, "Celle_COMBI_veg.xlsx")

table(mappe_modificate$REG, useNA = "ifany")
notnull <- mappe_modificate[!is.na(mappe_modificate$REG) | mappe_modificate$NOTE_REG != "",]

#writexl::write_xlsx(notnull, "Mappe_Modificate_REG_NOTE_REG.xlsx")

### MAPPE MODIFICATE REGIONI ######
# tos <- notnull %>% filter(schema == "TOS")
# mappe_modificate_toscana <- tos %>% distinct(CODE_SP, NAME_SP, .keep_all = TRUE) %>% select(GRUPPO, CODE_SP, NAME_SP, "REG_BIO")
# nrow(mappe_modificate_toscana)
# mappe_modificate_toscana$GRUPPO<-factor(mappe_modificate_toscana$GRUPPO)
# mappe_modificate_toscana$NOME_MAPPA <- ifelse(mappe_modificate_toscana$GRUPPO == "Mammals", "MA",
#                                           ifelse(mappe_modificate_toscana$GRUPPO == "Fish", "PE",
#                                                  ifelse(mappe_modificate_toscana$GRUPPO %in% c("Non-vascular plants", "Vascular plants"), "PI",
#                                                         ifelse(mappe_modificate_toscana$GRUPPO %in% c("Arthropods", "Other invertebrates", "Molluscs"), "IN",
#                                                                ifelse(mappe_modificate_toscana$GRUPPO %in% c("Reptiles"), "RE",
#                                                                       ifelse(mappe_modificate_toscana$GRUPPO %in% c("Amphibians"), "AN", "HAB"
#                                                                              ))))))
# mappe_modificate_toscana$NOME_MAPPA<-ifelse(mappe_modificate_toscana$REG_BIO == "MMED", "MAR", mappe_modificate_toscana$NOME_MAPPA)
# mappe_modificate_toscana$NOME_MAPPA <- paste(mappe_modificate_toscana$NOME_MAPPA,mappe_modificate_toscana$CODE_SP,"TOS",sep="_")
# mappe_modificate_toscana <- mappe_modificate_toscana %>% select(GRUPPO, CODE_SP, NAME_SP, NOME_MAPPA)
# writexl::write_xlsx(mappe_modificate_toscana, "Mappe_aggiornate_tos_16122024.xlsx")

# pab <- notnull %>% filter(schema == "PAB")
# pab1 <- pab %>% group_by(CODE_SP) %>% slice(1) %>% ungroup()
# pab1 <- data.frame(
#   "GRUPPO" = pab1$GRUPPO,
#   "CODE_SP"= pab1$CODE_SP)
# sort(unique(pab$CODE_SP))
# sort(pab1$CODE_SP)
# nrow(pab1)#42
# writexl::write_xlsx(pab1, "Mappe_aggiornate_pab.xlsx")

#####################################
notnull$GROUP2 <- ifelse(notnull$GRUPPO == "Mammals", "MA",
                                          ifelse(notnull$GRUPPO == "Fish", "PE",
                                                 ifelse(notnull$GRUPPO %in% c("Non-vascular plants", "Vascular plants"), "PI",
                                                        ifelse(notnull$GRUPPO %in% c("Arthropods", "Other invertebrates", "Molluscs"), "IN",
                                                               ifelse(notnull$GRUPPO %in% c("Reptiles"), "RE",
                                                                      ifelse(notnull$GRUPPO %in% c("Amphibians"), "AN", "HAB"
                                                                             ))))))
notnull$GROUP2 <- ifelse(notnull$REG_BIO == "MMED", "MAR", notnull$GROUP2)
notnull$NOME_MAPPA <- paste(notnull$GROUP2,notnull$CODE_SP,notnull$schema,sep="_")

unique(notnull$NOME_MAPPA)

notnull$COMPONENTE <- ifelse(notnull$GROUP2 == "MAR", "Spec_Hab_Marini",
                             ifelse(notnull$GROUP2 == "PI", "Flora_t",
                                    ifelse(notnull$GROUP2 == "HAB", "Habitat_t",
                                           ifelse(notnull$GROUP2 %in% c("MA","PE","AN", "IN", "RE"), "Fauna_t","ERRORE")     
                                           )))
table(notnull$COMPONENTE)

maps_per_region <- notnull %>%
  group_by(schema, COMPONENTE) %>% 
  summarise(count = n_distinct(CODE_SP))

library(tidyr)
reshaped_data <- maps_per_region %>%
  pivot_wider(
    names_from = COMPONENTE,
    values_from = count,
    values_fill = NA # Use NA for missing combinations
  )

df_count_mappe2 <- reshaped_data %>% 
  select(Fauna_t, Habitat_t, Spec_Hab_Marini, Flora_t) %>%
  mutate(Tot = rowSums(across(everything()), na.rm = TRUE))


df_count_mappe2$schema <- as.factor(df_count_mappe2$schema)
levels(df_count_mappe2$schema) <- c("Abruzzo", "Basilicata", "Calabria",
                                    "Emilia Romagna", "Friuli Venezia Giulia", "Lazio", 
                                    "Liguria", "Lombardia","Marche",
                                    "Molise", "Provincia Autonoma di Bolzano","Provincia Autonoma di Trento", 
                                    "Piemonte", "Puglia", "Sardegna",
                                    "Toscana", "Umbria", "Valle D'Aosta", "Veneto")

names(df_count_mappe2) <- c("Regione","Fauna", "Habitat", "Hab_Spec Marini", "Flora", "Tot.")
writexl::write_xlsx(df_count_mappe2, "Quantificazioni_mappe_regioni_17122024.xlsx")


# df_count_mappe <- notnull %>%
#   group_by(schema, GRUPPO) %>% 
#   summarise(count = n_distinct(CODE_SP))
#write_xlsx(df.joined2, "Sintesi_Raccolta_Dati_Urgenti_06112024.xlsx")

# Ensure column names are in quotes
# df.joined2 <- df.joined %>%
#   right_join(df_count_mappe, by = c("regione", "taxonomical_group"))
# writexl::write_xlsx(df.joined2, "Sintesi_Raccolta_Dati_Urgenti_06112024_new2.xlsx")

