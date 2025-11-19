## Quantificazioni parametri non urgenti ###

#Quantificazioni
library(readxl)
library(dplyr)


########################## SPECIE ########################################################

#### CONSERVATION MEASURES (sp)
conmes <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/measures_sp_20250107.xlsx")

(df.conmes <- conmes %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Misure (Specie)" = n()))


#### PRESSURES THREATS (sp)
prtr <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/pressures_threats_sp_20250107.xlsx")
prtr$case <- paste0(prtr$species_code, "_", prtr$region_code)

(df.prtr <- prtr %>%
    group_by(regione, species_code, region_code) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Pressioni (Specie)" = n()))

(df.prtr2 <- df.prtr %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Pressioni (Specie)" = n()))


#### CONSERVATION MEASURES (hab)
conmes.h <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/measures_hab_20250107.xlsx")

(df.conmes.h <- conmes.h %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Misure (Habitat)" = n()))

#### PRESSURES THREATS (hab)
prtr.h <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/pressures_threats_hab_20250107.xlsx")
prtr.h$case <- paste0(prtr.h$habitat_code, "_", prtr.h$region_code)

(df.prtr.h <- prtr.h %>%
    group_by(regione, habitat_code, region_code) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Pressioni (Habitat)" = n()))

(df.prtr.h2 <- df.prtr.h %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise("Pressioni (Habitat)" = n()))


#### STRUCTURES FUNCTIONS
strf <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/Riepilogo_Rilievi_07012025.xlsx")

(df.strf <- strf %>%
    group_by(regione) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(Rilievi_fito = n()))

# Ensure column names are in quotes
df.joined <- df.conmes %>%
  full_join(df.prtr2, by = c("regione")) %>%
  full_join(df.conmes.h, by = c("regione")) %>%
  full_join(df.prtr.h2, by = c("regione")) %>%
  full_join(df.strf, by = c("regione"))
  
writexl::write_xlsx(df.joined, "N_Schede_Sezioni_non_Urgenti.xlsx")
