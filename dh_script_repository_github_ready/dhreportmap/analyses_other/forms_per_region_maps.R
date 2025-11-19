library(sf)
library(readxl)
library(ggplot2)
library(gridExtra)

reg <- read_sf("C:/Users/daniele.deangelis/Downloads/prov/21_RegProv_2016_32632.shp")
names(reg)[5] <- "reg_amm"
plot(reg$geometry, col=as.factor(reg$reg_amm))


#### POPULATION
pop <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/population_20241204.xlsx")
pop$taxonomical_group <- as.factor(pop$taxonomical_group)

levels(pop$taxonomical_group)
levels(pop$taxonomical_group) <- c("Amphibians" , "Invertebrates" ,  "Fish", "Mammals", "Invertebrates" ,          
                                         "Non-vascular plants", "Invertebrates", "Reptiles", "Vascular plants")



(df.pop <- pop %>%
    group_by(reg_amm, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(population = n()))


#### HABITAT PER LA SPECIE#### HABITAT PEspecies_codeR LA SPECIE
hbs <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/habitat_for_sp_20241204.xlsx")
hbs$taxonomical_group <- as.factor(hbs$taxonomical_group)
levels(hbs$taxonomical_group)
levels(hbs$taxonomical_group) <- c("Amphibians" , "Invertebrates" ,  "Fish", "Mammals", "Invertebrates" ,          
                                   "Non-vascular plants", "Invertebrates", "Reptiles", "Vascular plants")


(df.hbs <- hbs %>%
    group_by(reg_amm, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(habitat_for_sp = n()))
sum(df.hbs$habitat_for_sp)


#### NATURA 2000
n2k_sp <- read_xlsx("./data/_Raccolta Dati V Report/dhREPORTdb/Tabelle decodificate/natura2000_sp_20241204.xlsx")
n2k_sp$taxonomical_group <- as.factor(n2k_sp$taxonomical_group)
levels(n2k_sp$taxonomical_group)
levels(n2k_sp$taxonomical_group) <- c("Amphibians" , "Invertebrates" ,  "Fish", "Mammals", "Invertebrates" ,          
                                   "Non-vascular plants", "Invertebrates", "Reptiles", "Vascular plants")


(df.n2k <- n2k_sp %>%
    group_by(reg_amm, taxonomical_group) %>%  # Replace 'variable_name' with the column you want to group by
    summarise(natura2000 = n()))



# Ensure column names are in quotes
df.joined <- df.pop %>%
  full_join(df.hbs, by = c("reg_amm", "taxonomical_group")) %>%
  full_join(df.n2k, by = c("reg_amm", "taxonomical_group"))

df.joined$population <- as.numeric(df.joined$population)
df.joined$habitat_for_sp <- as.numeric(df.joined$habitat_for_sp)
df.joined$natura2000 <- as.numeric(df.joined$natura2000)


########### Population ############################
########### Population ############################
########### Population ############################
########### Population ############################
########### Population ############################
########### Population ############################

Mammals <- df.joined%>%filter(taxonomical_group == "Mammals")
m.p <- left_join(reg,Mammals, by="reg_amm")
pdf("Mammals.pdf")
(gMammals<-ggplot(m.p) +
  geom_sf(aes(fill = population), color = "black") +
  scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
  theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
  labs(title = "Mammals"))
dev.off()


Reptiles <- df.joined%>%filter(taxonomical_group == "Reptiles")
m.p <- left_join(reg,Reptiles, by="reg_amm")
pdf("Reptiles.pdf")
(gReptiles <- ggplot(m.p) +
  geom_sf(aes(fill = population), color = "black") +
  scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
  theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
  labs(title = "Reptiles"))
dev.off()


Amphibians <- df.joined%>%filter(taxonomical_group == "Amphibians")
m.p <- left_join(reg,Amphibians, by="reg_amm")
pdf("Amphibians.pdf")
(gAmphibians <- ggplot(m.p) +
    geom_sf(aes(fill = population), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Amphibians"))
dev.off()


Invertebrates <- df.joined%>%filter(taxonomical_group == "Invertebrates")
m.p <- left_join(reg,Invertebrates, by="reg_amm")
pdf("Invertebrates.pdf")
(gInvertebrates <- ggplot(m.p) +
    geom_sf(aes(fill = population), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Invertebrates"))
dev.off()


Fish <- df.joined%>%filter(taxonomical_group == "Fish")
m.p <- left_join(reg,Fish, by="reg_amm")
pdf("Fish.pdf")
(gFish <- ggplot(m.p) +
    geom_sf(aes(fill = population), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Fish"))
dev.off()


png("Composta_pop.png", width = 28, height = 11,  units = "cm", res = 300)
multiplot <- grid.arrange(gMammals, 
                          gReptiles,
                          gAmphibians, 
                          gFish,
                          gInvertebrates, 
                          ncol = 3)
print(multiplot)
dev.off()




########### Habitat for the species ############################
########### Habitat for the species ############################
########### Habitat for the species ############################
########### Habitat for the species ############################
########### Habitat for the species ############################

Mammals <- df.joined%>%filter(taxonomical_group == "Mammals")
m.p <- left_join(reg,Mammals, by="reg_amm")
pdf("Mammals_habsp.pdf")
(gMammals<-ggplot(m.p) +
    geom_sf(aes(fill = habitat_for_sp), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Mammals"))
dev.off()


Reptiles <- df.joined%>%filter(taxonomical_group == "Reptiles")
m.p <- left_join(reg,Reptiles, by="reg_amm")
pdf("Reptiles_habsp.pdf")
(gReptiles <- ggplot(m.p) +
    geom_sf(aes(fill = habitat_for_sp), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Reptiles"))
dev.off()


Amphibians <- df.joined%>%filter(taxonomical_group == "Amphibians")
m.p <- left_join(reg,Amphibians, by="reg_amm")
pdf("Amphibians_habsp.pdf")
(gAmphibians <- ggplot(m.p) +
    geom_sf(aes(fill = habitat_for_sp), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Amphibians"))
dev.off()


Invertebrates <- df.joined%>%filter(taxonomical_group == "Invertebrates")
m.p <- left_join(reg,Invertebrates, by="reg_amm")
pdf("Invertebrates_habsp.pdf")
(gInvertebrates <- ggplot(m.p) +
    geom_sf(aes(fill = habitat_for_sp), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Invertebrates"))
dev.off()


Fish <- df.joined%>%filter(taxonomical_group == "Fish")
m.p <- left_join(reg,Fish, by="reg_amm")
pdf("Fish_habsp.pdf")
(gFish <- ggplot(m.p) +
    geom_sf(aes(fill = habitat_for_sp), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Fish"))
dev.off()


png("Composta_habsp.png", width = 28, height = 11,  units = "cm", res = 300)
multiplot <- grid.arrange(gMammals, 
                          gReptiles,
                          gAmphibians, 
                          gFish,
                          gInvertebrates, 
                          ncol = 3)
print(multiplot)
dev.off()




########### Natura 2000 ############################
########### Natura 2000 ############################
########### Natura 2000 ############################
########### Natura 2000 ############################
########### Natura 2000 ############################

Mammals <- df.joined%>%filter(taxonomical_group == "Mammals")
m.p <- left_join(reg,Mammals, by="reg_amm")
pdf("Mammals_nk2000.pdf")
(gMammals<-ggplot(m.p) +
    geom_sf(aes(fill = natura2000), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Mammals"))
dev.off()


Reptiles <- df.joined%>%filter(taxonomical_group == "Reptiles")
m.p <- left_join(reg,Reptiles, by="reg_amm")
pdf("Reptiles_nk2000.pdf")
(gReptiles <- ggplot(m.p) +
    geom_sf(aes(fill = natura2000), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Reptiles"))
dev.off()


Amphibians <- df.joined%>%filter(taxonomical_group == "Amphibians")
m.p <- left_join(reg,Amphibians, by="reg_amm")
pdf("Amphibians_nk2000.pdf")
(gAmphibians <- ggplot(m.p) +
    geom_sf(aes(fill = natura2000), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Amphibians"))
dev.off()


Invertebrates <- df.joined%>%filter(taxonomical_group == "Invertebrates")
m.p <- left_join(reg,Invertebrates, by="reg_amm")
pdf("Invertebrates_nk2000.pdf")
(gInvertebrates <- ggplot(m.p) +
    geom_sf(aes(fill = natura2000), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Invertebrates"))
dev.off()


Fish <- df.joined%>%filter(taxonomical_group == "Fish")
m.p <- left_join(reg,Fish, by="reg_amm")
pdf("Fish_nk2000.pdf")
(gFish <- ggplot(m.p) +
    geom_sf(aes(fill = natura2000), color = "black") +
    scale_fill_gradient(low = "yellow", high = "red", na.value = "grey90", name = " ") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold"),  # Enlarged title
      axis.title = element_blank(),                # Enlarged axis titles
      axis.text = element_blank(),                 # Enlarged axis text
      legend.title = element_blank(),              # Enlarged legend title
      legend.text = element_text(size = 12)             # Enlarged legend text
    ) +
    labs(title = "Fish"))
dev.off()


png("Composta_nk2000.png", width = 28, height = 11,  units = "cm", res = 300)
multiplot <- grid.arrange(gMammals, 
                          gReptiles,
                          gAmphibians, 
                          gFish,
                          gInvertebrates, 
                          ncol = 3)
print(multiplot)
dev.off()