library(sf)
library(readxl)
library(ggplot2)
library(gridExtra)
library(ggrepel)
library(tidyverse)
library(viridis)

reg <- read_sf("C:/Users/daniele.deangelis/Downloads/prov/21_RegProv_2016_32632.shp")
names(reg)[5] <- "reg_amm"
plot(reg$geometry, col=as.factor(reg$ID_regione))


#### POPULATION
pop <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/population_20241205.xlsx")
pop$taxonomical_group <- as.factor(pop$taxonomical_group)
levels(pop$taxonomical_group)


# tipo di dato
pop$tipo_dato <- as.factor(ifelse((!is.na(pop$'6_2_b_population_size_min') & !is.na(pop$'6_2_c_population_size_max')), "range",
                        ifelse(!is.na(pop$'6_2_d_population_size_best_value'), "best_single_value",
                               ifelse(!is.na(pop$'6_2_e_population_size_class'), "class",
                                      ifelse(is.na(pop$'6_2_c_population_size_max') & !is.na(pop$'6_2_b_population_size_min'), "best_single_value",
                                             "boh")))))

palette_type_data <- viridis(length(levels(pop$tipo_dato)), option = "D")

summary_data <- pop %>%
  group_by(taxonomical_group, tipo_dato) %>%
  summarise(n_cases = n())

library(tidyr)
reshaped_data <- summary_data %>%
  pivot_wider(
    names_from = tipo_dato,
    values_from = n_cases,
    values_fill = NA # Use NA for missing combinations
  )

writexl::write_xlsx(reshaped_data,"Population_Tipo_di_dato_per_Taxon_dhREPORTdb.xlsx")

# Tipo di stima
names(pop)[names(pop) == "6_3_population_size_estimate_type"] <- "type_of_estimate"
pop$type_of_estimate <- as.factor(pop$type_of_estimate)
palette_type_estim <- viridis(length(levels(pop$type_of_estimate)), option = "D")


df <- pop %>%
  group_by(taxonomical_group, type_of_estimate) %>%
  summarise(count = n()) %>%
  mutate(value = count / sum(count) * 100)

df2 <- df %>%
  group_by(taxonomical_group) %>%
  mutate(csum = rev(cumsum(rev(value))), 
         pos = value/2 + lead(csum, 1),
         pos = if_else(is.na(pos), value/2, pos)) %>% ungroup()

# Create the plot with faceting by 'tax_group'
png("Pie_chart_type_estimate_16122024.png", width = 3000, height = 4000, res = 300)
ggplot(df, aes(x = "" , y = value, fill = fct_inorder(type_of_estimate))) +
  geom_col(width = 1, color = 1) +
  coord_polar(theta = "y") +
  geom_label_repel(data = df2,
                   aes(y = pos, label = paste0(round(value,2), "%")),
                   size = 3.5, nudge_x = 1, show.legend = FALSE, fill=NA) +
  guides(fill = guide_legend(title = "Tipo di stima")) +
  scale_fill_manual(values = palette_type_estim[c(1,2,4,3)]) +
  facet_wrap(~ taxonomical_group) +  # Facet by 'tax_group'
  theme_void()+
  theme(
    strip.text = element_text(size = 16, face = "bold")  # Increase facet title size
  )
dev.off()


####### AREA COVERED BY HABITAT
area <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/area_covered_by_hab_20241204.xlsx")
area$habitat_group <- as.factor(area$habitat_group)
levels(area$habitat_group)
names(area)[names(area) == "5_3_area_estimate_type"] <- "type_of_estimate"


df <- area %>%
  group_by(habitat_group, type_of_estimate) %>%
  summarise(count = n()) %>%
  mutate(value = count / sum(count) * 100)

df2 <- df %>%
  group_by(habitat_group) %>%
  mutate(csum = rev(cumsum(rev(value))), 
         pos = value/2 + lead(csum, 1),
         pos = if_else(is.na(pos), value/2, pos)) %>% ungroup()

# Create the plot with faceting by 'tax_group'
png("Pie_chart_type_estimate_hab_16122024.png", width = 3000, height = 4000, res = 300)
ggplot(df, aes(x = "" , y = value, fill = fct_inorder(type_of_estimate))) +
  geom_col(width = 1, color = 1) +
  coord_polar(theta = "y") +
  geom_label_repel(data = df2,
                   aes(y = pos, label = paste0(round(value,2), "%")),
                   size = 3.5, nudge_x = 1, show.legend = FALSE, fill=NA) +
  guides(fill = guide_legend(title = "Tipo di stima")) +
  scale_fill_manual(values = palette_type_estim[c(1,2,4,3)]) +
  facet_wrap(~ habitat_group) +  # Facet by 'tax_group'
  theme_void()+
  theme(
    strip.text = element_text(size = 16, face = "bold")  # Increase facet title size
  )
dev.off()


