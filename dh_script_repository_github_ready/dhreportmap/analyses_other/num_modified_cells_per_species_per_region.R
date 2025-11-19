data <- read_xlsx("./data/_Raccolta Dati V Report/Documenti/Mappe_Modificate_REG_NOTE_REG.xlsx",2)
table(data$GRUPPO)

regione <- "UMB"

data_fauna <- filter(data, schema == regione & GRUPPO %in% c("Amphibians", "Mammals", "Arthropods", "Fish", "Other arthropods", "Reptiles"))
table(data_fauna$NAME_SP)

data_flora <- filter(data, schema == regione & GRUPPO %in% c("Vascular plants", "Non-vascular plants"))
table(data_flora$NAME_SP)

data_habitat <- filter(data, schema == regione & !GRUPPO %in% c("Amphibians", "Mammals", "Arthropods", "Fish", "Other arthropods", "Reptiles", "Vascular plants", "Non-vascular plants"))
table(data_habitat$CODE_SP)
