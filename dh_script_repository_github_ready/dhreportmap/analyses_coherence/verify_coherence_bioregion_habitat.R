library(sf)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(writexl)

# Load shapefile con i siti della Rete Natura 2000
sites <- read_sf("./data/Rete Natura 2000/Rete N2000 2024/RNAT2000_dic2024_joined_with_DBhabitat_noA.gpkg") %>%
  filter(tipo_sito %in% c("B", "C") & HABITAT_REPRESENTATIVITY %in% c("A", "B", "C", "D"))

sites$regbio<-as.factor(sites$reg_biog)
levels(sites$regbio) <- c("ALP", "CON", "MED")

file_paths <- list.files("./data/Mappe_Distribuzione_per_Regione/BACKUP_MAPPE_FINALE_180725", recursive=T, full.names = T)
file_paths <- file_paths[grep("HAB_", file_paths)]


### specie di fauna PRE riportate nella checklist italiana ("Art 17 checklist_v1.2_complete.xlsx")
ckl <- readxl::read_xlsx("./data/Checklist/Art 17 checklist_v1.3_complete_2019-2024.xlsx",3) %>% filter(country == "IT" & occurrence %in% c("PRE"))

codes_mmed <- ckl[ckl$region == "MMED","habitatcode"]

# Funzione per espandere le regioni biogeografiche (es. ALPMED → ALP, MED)
split_bioregions <- function(reg_bio) {
  unlist(str_extract_all(reg_bio, "(ALP|MED|CON)"))
}

# Lista delle specie (habitat codes)
habitat_codes <- unique(sites$HABITAT_CODE)
habitat_codes <- habitat_codes[!habitat_codes %in% codes_mmed$habitatcode]

# Output
output_path <- "./data/Verifica Coerenza 2025/Coerenza_analisi_finale/Per_Reg_Bio/"
dir.create(output_path, showWarnings = T)

# Inizializzazione lista risultati
results <- list()


START <- Sys.time()
for (sp in sort(habitat_codes)) {
  
  message("Processing habitat: ", sp)
  
  # 1. Seleziono i siti della specie
  sp_sites <- sites %>% filter(HABITAT_CODE == sp)
  
  if (nrow(sp_sites) == 0) next
  
  # 2. Seleziono le celle accese della mappa della specie
  mappa <- file_paths[grep(sp, file_paths)]
  grids <- read_sf(mappa)
  
  sp_grid <- grids %>%
    filter(V_REPORT == 1) %>%
    mutate(REGION_SPLIT = lapply(REG_BIO, split_bioregions)) %>%
    unnest(REGION_SPLIT) %>%
    rename(BIOREGION = REGION_SPLIT)
  
  # Calcolo una sola volta i siti della specie non coperti da alcuna cella accesa
  site_cell_intersections <- st_intersects(sp_sites, sp_grid, sparse = FALSE)
  
  # Se nessuna intersezione, tutti i siti sono "scoperti"
  if (nrow(site_cell_intersections) == 0 || ncol(site_cell_intersections) == 0) {
    uncovered_sites <- unique(sp_sites$SITE_CODE)
  } else {
    sites_with_matches <- apply(site_cell_intersections, 1, any)
    uncovered_sites <- unique(sp_sites$SITE_CODE[!sites_with_matches])
  }
  
  # Salvo i codici dei siti scoperti come stringa separata da virgole
  uncovered_sites_str <- if (length(uncovered_sites) > 0) {
    paste(uncovered_sites, collapse = ", ")
  } else {
    NA
  }
  
  # 3. Trovo le regioni in cui la specie è presente dalla checklist
  sp_regions <- ckl %>%
    filter(habitatcode == sp) %>%
    pull(region) %>%
    unique()
  
  # 4. Per ciascuna regione biogeografica
  for (reg in sp_regions) {
    
    if (reg == "ALP" & sp == '3170') next
    
    message("  Region: ", reg)
    
    # Celle accese in quella regione
    region_cells <- sp_grid %>% filter(BIOREGION == reg)
    
    # 5. Siti della specie in quella regione
    region_sites <- sp_sites %>% filter(regbio == reg)
    
    # Inizializza lo stato dell'intersezione
    intersect_status <- "ok"
    
    # Verifica che esistano sia siti sia celle prima di calcolare le intersezioni
    if (nrow(region_sites) > 0 && nrow(region_cells) > 0) {
      intersection_matrix <- st_intersects(region_sites, region_cells, sparse = FALSE)
      
      if (nrow(intersection_matrix) > 0 && ncol(intersection_matrix) > 0) {
        region_sites <- region_sites[apply(intersection_matrix, 1, any), ]
      } else {
        region_sites <- region_sites[0, ]  # tabella vuota
        intersect_status <- "no_intersection"
      }
    } else {
      region_sites <- region_sites[0, ]
      intersect_status <- "no_intersection"
    }
    
    # 6. Totale celle accese in quella regione
    n_cells_total <- nrow(region_cells)
    
    # Celle non intersecanti alcun sito
    cells_no_site_intersection <- region_cells[!apply(st_intersects(region_cells, region_sites, sparse = FALSE), 1, any), ]
    
    # Filtra celle che hanno "dentro" o "parzialmente" in N2000_EXP o N2000_REG
    cells_with_text <- cells_no_site_intersection %>%
      filter(grepl("dentro|parzialmente", N2000_EXP, ignore.case = TRUE) |
               grepl("dentro|parzialmente", N2000_REG, ignore.case = TRUE))
    
    n_cells_with_text <- nrow(cells_with_text)
    
    cells_with_text_codes <- if (n_cells_with_text > 0) {
      paste(unique(cells_with_text$CELLCODE), collapse = ", ")
    } else {
      NA
    }
    
    # 7. Celle che intersecano siti
    if (nrow(region_sites) > 0 && n_cells_total > 0) {
      intersection <- st_intersects(region_cells, region_sites, sparse = FALSE)
      n_cells_intersecting <- sum(apply(intersection, 1, any))
      
      # Codici siti non intersecanti nessuna cella
      sites_with_intersections <- unique(unlist(st_intersects(region_sites, region_cells)))
      sites_all <- 1:nrow(region_sites)
      sites_no_match <- region_sites[setdiff(sites_all, sites_with_intersections), ]
      sites_not_covered <- paste(unique(sites_no_match$SITE_CODE), collapse = ", ")
    } else {
      n_cells_intersecting <- 0
      sites_not_covered <- paste(unique(region_sites$SITE_CODE), collapse = ", ")
    }
    
    # Numero totale di siti nella regione per quella specie
    n_sites_region <- region_sites_all <- sp_sites %>% filter(regbio == reg)
    n_sites_region <- nrow(region_sites_all)
    
    results[[length(results) + 1]] <- data.frame(
      habitatcode = sp,
      regione_biog = reg,
      totale_celle = n_cells_total,
      celle_intersecanti_siti_ancheD = n_cells_intersecting,
      #perc_cells = ifelse(n_cells_total > 0, round(100 * n_cells_total / n_cells_total, 1), 0),
      perc_celle_dentro = ifelse(n_cells_total > 0, round(100 * n_cells_intersecting / n_cells_total, 1), 0),
      perc_celle_fuori = ifelse(n_cells_total > 0, round(100 * (n_cells_total-n_cells_intersecting) / n_cells_total, 1), 0),
      n_siti_inDB_RN2000 = n_sites_region,
      siti_scoperti = uncovered_sites_str,
      n_celle_non_intersecanti_ma_dentro = n_cells_with_text,
      celle_non_intersecanti_ma_dentro= cells_with_text_codes,
      note = NA
    )
    
    # # Salvo il risultato
    # results[[length(results) + 1]] <- data.frame(
    #   habitatcode = sp,
    #   regione_biog = reg,
    #   totale_celle = n_cells_total,
    #   celle_intersecanti_siti = n_cells_intersecting,
    #   #perc_cells = ifelse(n_cells_total > 0, round(100 * n_cells_total / n_cells_total, 1), 0),
    #   perc_celle_intersecanti_siti = ifelse(n_cells_total > 0, round(100 * n_cells_intersecting / n_cells_total, 1), 0),
    #   siti_scoperti = sites_not_covered,
    #   intersect_status = intersect_status
    # )
  }
}

END <- Sys.time()

END - START #1,5mins

# Combino tutto in un'unica tabella
final_table <- bind_rows(results)

ckl$uniquecode <- paste(as.character(ckl$habitatcode), ckl$region, sep="_")
final_table$uniquecode <- paste(as.character(final_table$habitatcode), final_table$regione_biog, sep="_")
final_table <- left_join(final_table, ckl[,c(3:7,36)], by="uniquecode")

write_xlsx(final_table, paste0(output_path,"verifica_coerenza_habitat_per_regbio_conSitiD.xlsx"))
