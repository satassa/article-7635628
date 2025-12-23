#analyse de donnees Lawatan

library(rio)
library(dplyr)
library(tidyverse)
library(BiodiversityR)
library(vegan)
#importation de la base
library(rio)
perma<- import("Lawatan.xlsx", which = "PT")
names(perma)

##Pratiques permacoles
library(tidyverse)
library(reshape2)
library(pheatmap)
####PCA des praticque permacoles de Lawatn
library(FactoMineR)
library(factoextra)
library(ggplot2)
library(ggrepel)
# Préparer les données
perma_pca <- perma
row.names(perma_pca) <- perma_pca$Land
perma_pca <- perma_pca[,-1]

# PCA
res.pca <- PCA(perma_pca, graph = FALSE)

# Biplot amélioré
fviz_pca_biplot(res.pca,
                repel = TRUE,                      # Évite le chevauchement des labels
                col.var = "#BC8",               # Couleur des variables
                col.ind = "#FC4E07",               # Couleur des individus
                pointshape = 21,                   # Forme des points
                pointsize = 4,                      # Taille des points
                addEllipses = TRUE,                # Ajouter ellipse de confiance
                ellipse.level = 0.95,              # Niveau de confiance 95%
                labelsize = 5,                      # Taille des labels
                col.ind.sup = "darkgreen",          # Couleur des individus supplémentaires si présents
                mean.point = FALSE,                # Ne pas montrer le centre
                title = "") +
  theme_minimal(base_size = 14) +       # Fond clair et texte plus lisible
  theme(panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_blank())

# Mettre Land comme rownames
row.names(perma) <- perma$Land
perma2 <- perma[ , -1]

# Heatmap
pheatmap(perma2,
         color = colorRampPalette(c("grey100", "yellow", "green"))(50),
         cluster_rows = TRUE,
         cluster_cols = TRUE,
         fontsize = 9,
         angle_col = 45,
         main = "")


###calul des indice de diversity

library(tidyverse)
library(readxl)

lawant <- import("Lawatan.xlsx", which = "diversity")

# Définition des classes de diamètres
lawant <- lawant %>%
  mutate(DHP_class = cut(Dhp,
      breaks = c(5,10,15,20,25,30,35,40,45,50, Inf),
      labels = c("[5-10[", "[10-15[", "[15-20[", "[20-25[",
                 "[25-30[", "[30-35[", "[35-40[", "[40-45[",
                 "[45-50[", ">50"),right = FALSE
    )
  )

###
dhp_counts <- lawant %>%
  group_by(Land_use, DHP_class) %>%
  summarise(total_individuals = n(), .groups = "drop")
dhp_counts

mid_dhp <- function(class_label) {
  c <- as.character(class_label)
  if (c == "[5-10[") return(7.5)
  if (c == "[10-15[") return(12.5)
  if (c == "[15-20[") return(17.5)
  if (c == "[20-25[") return(22.5)
  if (c == "[25-30[") return(27.5)
  if (c == "[30-35[") return(32.5)
  if (c == "[35-40[") return(37.5)
  if (c == "[40-45[") return(42.5)
  if (c == "[45-50[") return(47.5)
  if (c == ">50") return(55)
}

dhp_counts <- dhp_counts %>%
  mutate(mi = sapply(DHP_class, mid_dhp))

regen_AS <- dhp_counts %>% filter(Land_use == "AS")
regen_SS <- dhp_counts %>% filter(Land_use == "SS")
regen_TS <- dhp_counts %>% filter(Land_use == "TS")

#classe de diametr
ggplot(dhp_counts %>% filter(Land_use == "AS"),
       aes(x = DHP_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "grey40") +
  labs(
    title = "Agroforestry systems",
    x = "Diameter classes (cm)",
    y = "Density (ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
####
ggplot(dhp_counts %>% filter(Land_use == "SS"),
       aes(x = DHP_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "grey40") +
  labs(
    title = "Shrub Savanna",
    x = "Diameter classes (cm)",
    y = "Density(ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
###########

ggplot(dhp_counts %>% filter(Land_use == "TS"),
       aes(x = DHP_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "grey40") +
  labs(
    title = "Tree Savanna",
    x = "Diameter classes (cm)",
    y = "Density (ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
####
dhp_total <- dhp_counts %>%
  group_by(DHP_class) %>%
  summarise(total_individuals = sum(total_individuals), .groups = "drop")

ggplot(dhp_total, aes(x = DHP_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "grey40") +
  labs(
    title = "Whole site",
    x = "Diameter classes (cm)",
    y = "Density (ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

################## regression
# --- Modèles linéaires pour chaque type d'usage ---
model_AS  <- lm(log(total_individuals) ~ mi, data = regen_AS)
model_SS  <- lm(log(total_individuals) ~ mi, data = regen_SS)
model_TS  <- lm(log(total_individuals) ~ mi, data = regen_TS)

# --- Modèle pour l'ensemble du site ---
dhp_total <- dhp_counts %>%
  group_by(DHP_class, mi) %>%
  summarise(total_individuals = sum(total_individuals), .groups = "drop")

model_total <- lm(log(total_individuals) ~ mi, data = dhp_total)

summary(model_AS)
summary(model_SS)
summary(model_TS)
summary(model_total)


############structre des especes les plus importantes
species_focus <- c(
  "Daniellia oliveri",
  "Detarium microcarpum",
  "Lannea acida",
  "Lannea microcarpa",
  "Parkia biglobosa",
  "Pericopsis laxiflora",
  "Terminalia avicennioides",
  "Terminalia laxiflora",
  "Vitellaria paradoxa"
)
##
lawant <- lawant %>%
  mutate(
    DHP_class = cut(
      Dhp,
      breaks = c(5,10,15,20,25,30,35,40,45,50, Inf),
      labels = c("[5-10[", "[10-15[", "[15-20[", "[20-25[",
                 "[25-30[", "[30-35[", "[35-40[", "[40-45[",
                 "[45-50[", ">50"),
      right = FALSE
    )
  )

##
dominant_species_data <- lawant %>%
  filter(Species %in% species_focus)

############
dhp_by_species <- dominant_species_data %>%
  group_by(Species, DHP_class) %>%
  summarise(total_individuals = n(), .groups = "drop")

library(ggplot2)

ggplot(dhp_by_species, aes(x = DHP_class, y = total_individuals, group = Species)) +
  geom_line(color = "black", linewidth = 1.2) +
  geom_point(size = 3, color = "black") +
  facet_wrap(~ Species, scales = "free_y", ncol = 3) +
  labs(
    title = "Structure diamétrique des principales espèces",
    x = "Classe de diamètre (cm)",
    y = "Nombre d'individus"
  ) +
  theme_classic(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(face = "bold", size = 12)
  )

# ggplot(dhp_by_species %>% filter(Species %in% species_focus),
ggplot(dhp_by_species %>% filter(Species %in% species_focus),
       aes(x = DHP_class, y = total_individuals,
           color = Species, group = Species)) +
  
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +
  
  scale_y_continuous(
    breaks = seq(0, max(dhp_by_species$total_individuals), by = 100)
  ) +
  
  labs(
    title = "",
    x = "Diameter classes (cm)",
    y = "Density (ind/ha)",
    color = "Dominant species"
  ) +
  
  theme_classic(base_size = 12) +
  theme(axis.text.x = element_text(angle = 35, hjust = 0.5))


###whole site
total_site <- dhp_counts %>%
  group_by(DHP_class) %>%
  summarise(total_individuals = sum(total_individuals), .groups = "drop") %>%
  mutate(mi = sapply(DHP_class, mid_dhp))


###
model_AS <- lm(log(total_individuals + 1) ~ mi, data = regen_AS)
model_SS <- lm(log(total_individuals + 1) ~ mi, data = regen_SS)
model_TS <- lm(log(total_individuals + 1) ~ mi, data = regen_TS)
model_total <- lm(log(total_individuals + 1) ~ mi, data = total_site)
##equation
eq <- function(model, name){
  a <- round(coef(model)[1], 4)
  b <- round(coef(model)[2], 4)
  cat(paste0(name, ":  ln(N) = ", a, " + ", b, " * mi\n"))
}

eq(model_AS, "AS")
eq(model_SS, "SS")
eq(model_TS, "TS")
eq(model_total, "Total Site")

#############

##ANAYSE REGENERATION 
#calcule pour regeneration
dataj <- import("Lawatan.xlsx", which = "Juvenil")
names(dataj)

library(tidyr)

data_long <- dataj %>%
  pivot_longer(
    cols = c("[0-25[", "]25-50]", "]50-75]", "]75 -100]",
             "]100 -125]", "]125-150]", "]150 -175]",
             "]175-200]", "> 200"),
    names_to = "classe",
    values_to = "n_ind"
  )

# 2. Calcul du nombre total d'individus par placette et par espèce
# -------------------------------
data_sum <- data_long %>%
  group_by(`Land use`, `N°placette`, Espèces) %>%
  summarise(
    total_ind = sum(n_ind, na.rm = TRUE),
    .groups = "drop"
  )

# Coefficient de conversion = 10000 / 125 = 80
data_dens <- data_sum %>%
  mutate(
    densite_ind_ha = total_ind * 80
  )
# 4. Calcul de la régénération moyenne par espèce et par Land use
regeneration_par_espece <- data_dens %>%
  group_by(`Land use`, Espèces) %>%
  summarise(
    Nrl = mean(densite_ind_ha),     # densité moyenne de régénération
    nl = n(),                       # nombre de placettes où l’espèce est trouvée
    .groups = "drop"
  )
# Résultat final

print(regeneration_par_espece)
library(writexl)
# Étape 7 : Exporter vers Excel
write_xlsx(regeneration_par_espece, "Juvenil density.xlsx")
###
library(ggplot2)
# -------------------------------

data_long <- dataj %>%
  pivot_longer(
    cols = c("[0-25[", "]25-50]", "]50-75]", "]75 -100]",
             "]100 -125]", "]125-150]", "]150 -175]",
             "]175-200]", "> 200"),
    names_to = "classe",
    values_to = "n_ind"
  )
# 2. Reclassification des classes
# Seedlings : 0 à 100 mm
# Saplings : >100 à 200 mm
# -------------------------------
data_long <- data_long %>%
  mutate(
    type_regen = case_when(
      classe %in% c("[0-25[", "]25-50]", "]50-75]", "]75 -100]") ~ "Seedling",
      classe %in% c("]100 -125]", "]125-150]", "]150 -175]", "]175-200]") ~ "Sapling",
      classe == "> 200" ~ "Excluded",     # facultatif : >200 mm hors régénération
      TRUE ~ NA
    )
  ) %>%
  filter(type_regen != "Excluded")        # On retire la classe >200 mm
# 3. Densité (ind/ha)
# Surface = 125 m² → coefficient = 80
# -------------------------------

data_long <- data_long %>%
  mutate(
    densite = n_ind * 80
  )
# 4. Agrégation par placette
# -------------------------------

data_regen_class <- data_long %>%
  group_by(`Land use`, `N°placette`, type_regen) %>%
  summarise(
    densite_totale = sum(densite),
    .groups = "drop"
  )

library(ggplot2)

ggplot(data_regen_class, aes(x = `Land use`, y = densite_totale, fill = type_regen)) +
  geom_boxplot(width = 0.7, alpha = 0.85, outlier.size = 2) +
  
  scale_fill_manual(values = c("Seedling" = "#4DAF4A", 
                               "Sapling"  = "#377EB8")) +
  
  labs(
    x = "Land use types",
    y = "Density (individuals/ha)",
    fill = "Legend"
  ) +
  
  theme_classic(base_size = 16) +
  
  theme(
    plot.title = element_blank(),        # no title
    legend.position = "right",
    legend.title = element_text(size = 14),
    legend.text  = element_text(size = 13),
    axis.text.x  = element_text(size = 13, angle = 0, hjust = 0.5),
    axis.text.y  = element_text(size = 13),
    axis.title.x = element_text(size = 15),
    axis.title.y = element_text(size = 15),
    panel.grid.major.y = element_line(color = "grey85", size = 0.4),
    panel.grid.minor = element_blank()
  )

names(dataj)
# 1. Convert the dataset to long format
# -----------------------------------------------------

data_height_long <- dataj %>%
  pivot_longer(
    cols = c("[0-25[", "]25-50]", "]50-75]", "]75 -100]",
             "]100 -125]", "]125-150]", "]150 -175]",
             "]175-200]", "> 200"),
    names_to = "height_class",
    values_to = "count"
  )
# 2. Order height classes correctly
# -----------------------------------------------------

data_height_long <- data_height_long %>%
  mutate(
    height_class = factor(
      height_class,
      levels = c("[0-25[", "]25-50]", "]50-75]", "]75 -100]",
                 "]100 -125]", "]125-150]", "]150 -175]",
                 "]175-200]", "> 200")
    )
  )

# 3. Sum the number of individuals per land use & height class
# -----------------------------------------------------

regen_counts <- data_height_long %>%
  group_by(`Land use`, height_class) %>%
  summarise(
    total_individuals = sum(count, na.rm = TRUE),
    .groups = "drop"
  )

# 4. Plot: structure of regeneration by height class
# -----------------------------------------------------

ggplot(regen_counts, aes(x = height_class, y = total_individuals, fill = `Land use`)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.85) +
  labs(
    x = "Height class (cm)",
    y = "Number of individuals",
    fill = "Land use type"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 13, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13),
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    panel.grid.minor = element_blank()
  )

#######Representation grpahique

# Supposons que regen_counts est déjà prêt
# Filtrer et créer un graphique pour chaque type d'usage de terre individuellement

# Exemple pour AS
regen_AS <- regen_counts %>% filter(`Land use` == "AS")
ggplot(regen_AS, aes(x = height_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.85) +
  labs(
    title = "Agroforestry Systems",
    x = "Height class (cm)",
    y = "Density(ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )

# Exemple pour SS
regen_SS <- regen_counts %>% filter(`Land use` == "SS")
ggplot(regen_SS, aes(x = height_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.85) +
  labs(
    title = "Shurb Savanna",
    x = "Height class (cm)",
    y = "Density (ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )

# Exemple pour TS
regen_TS <- regen_counts %>% filter(`Land use` == "TS")
ggplot(regen_TS, aes(x = height_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.85) +
  labs(
    title = "Tree Savanna",
    x = "Height class (cm)",
    y = "Density(ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )

# Agréger toutes les données pour considérer tous les types d'usage de terre comme un seul site
total_site <- regen_counts %>%
  group_by(height_class) %>%
  summarise(total_individuals = sum(total_individuals, na.rm = TRUE), .groups = "drop")

# Graphique
ggplot(total_site, aes(x = height_class, y = total_individuals)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.85) +
  labs(
    title = "Whole site",
    x = "Height class (cm)",
    y = "Density (ind/ha)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    legend.position = "none"  # supprime la légende
  )

##
library(dplyr)
library(fitdistrplus)

# Fonction pour obtenir le milieu d'une classe
mid_height <- function(height_class) {
  if (height_class == "> 200") return(225) # choix arbitraire, par ex. 225 cm
  # Supprimer espaces et crochets
  nums <- gsub("\\]|\\[|\\s", "", height_class)
  limits <- strsplit(nums, "-")[[1]]
  return(mean(as.numeric(limits)))
}

# Fonction pour créer un vecteur de hauteurs répliquées selon l'abondance
expand_heights <- function(df){
  df %>%
    rowwise() %>%
    mutate(mid = mid_height(height_class),
           heights_rep = list(rep(mid, total_individuals))) %>%
    unnest(cols = c(heights_rep)) %>%
    pull(heights_rep)
}

# AS
heights_AS <- expand_heights(regen_AS)
fit_AS <- fitdist(heights_AS, "weibull")
summary(fit_AS)  # paramètres et test d'ajustement

# SS
heights_SS <- expand_heights(regen_SS)
fit_SS <- fitdist(heights_SS, "weibull")
summary(fit_SS)

# TS
heights_TS <- expand_heights(regen_TS)
fit_TS <- fitdist(heights_TS, "weibull")
summary(fit_TS)

# Site total
heights_total <- expand_heights(total_site)
fit_total <- fitdist(heights_total, "weibull")
summary(fit_total)
#tester l adequation du test de kolmaogorov
# AS
gofstat(fit_AS)  # test d'ajustement (KS, CVM, AD)

# SS
gofstat(fit_SS)

# TS
gofstat(fit_TS)

# Site total
gofstat(fit_total)

#############bonne equation
library(dplyr)

# Fonction pour calculer le milieu des classes
mid_height <- function(height_class) {
  if (height_class == "> 200") return(225)  # ou autre valeur médiane
  nums <- gsub("\\]|\\[|\\s", "", height_class)
  limits <- strsplit(nums, "-")[[1]]
  return(mean(as.numeric(limits)))
}

# Ajouter la colonne médiane pour chaque site
regen_counts_num <- regen_counts %>%
  mutate(mi = sapply(height_class, mid_height))


# AS
regen_AS <- regen_counts_num %>% filter(`Land use` == "AS")
model_AS <- lm(log(total_individuals + 1) ~ mi, data = regen_AS)
summary(model_AS)
regen_AS_nonzero <- regen_AS %>% filter(total_individuals > 0)
model_AS <- lm(log(total_individuals) ~ mi, data = regen_AS_nonzero)
summary(model_AS)


# SS
regen_SS <- regen_counts_num %>% filter(`Land use` == "SS")
model_SS <- lm(log(total_individuals + 1) ~ mi, data = regen_SS)  # ajouter +1
summary(model_SS)

# TS
regen_TS <- regen_counts_num %>% filter(`Land use` == "TS")
model_TS <- lm(log(total_individuals + 1) ~ mi, data = regen_TS)  # ajouter +1
summary(model_TS)

# Site total
total_site <- regen_counts_num %>%
  group_by(height_class, mi) %>%
  summarise(total_individuals = sum(total_individuals, na.rm = TRUE), .groups = "drop")
model_total <- lm(log(total_individuals + 1) ~ mi, data = total_site)  # ajouter +1
summary(model_total)



# Import du fichier Excel Analyse des indices de diversites
data <- import("Lawatan.xlsx", which = "diversity")

######

# 1️⃣ Créer la matrice de présence/absence pour tout le site
mat_all <- with(data, table(Plot, Species))

# 2️⃣ Calcul de la courbe de richesse cumulée pour l'ensemble du site
specaccum_all <- specaccum(mat_all, method = "random", permutations = 100)

# 3️⃣ Créer le dataframe correspondant
df_allsite <- data.frame(
  Sites = specaccum_all$sites,
  Richness = specaccum_all$richness,
  SD = specaccum_all$sd,
  LandUse = "Whole site"
)

# 4️⃣ Ajouter cette courbe aux précédentes
df_total <- bind_rows(df_all, df_allsite)

# 5️⃣ Tracer la courbe incluant l'ensemble du site
ggplot(df_total, aes(Sites, Richness, color = LandUse, fill = LandUse)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = Richness - SD, ymax = Richness + SD),
              alpha = 0.2, color = NA) +
  labs(x = "Number of plots", y = "Species richness") +
  scale_color_manual(
    values = c(
      "TS" = "forestgreen",
      "SS" = "sienna",
      "AS" = "steelblue",
      "Whole site" = "black"
    ),
    labels = c(
      "TS" = "Tree savanna",
      "SS" = "Shrub savanna",
      "AS" = "Agroforestry systems",
      "Whole site" = "Whole site"
    )
  ) +
  scale_fill_manual(
    values = c(
      "TS" = "forestgreen",
      "SS" = "sienna",
      "AS" = "steelblue",
      "Whole site" = "grey40"
    ),
    labels = c(
      "TS" = "Tree savanna",
      "SS" = "Shrub savanna",
      "AS" = "Agroforestry systems",
      "Whole site" = "Whole site"
    )
  ) +
  theme_classic(base_size = 13) +
  theme(legend.title = element_blank(), legend.position = "right")

library(dplyr)

# 1️⃣ Richesse par type d’occupation du sol
richesse_par_usage <- data %>%
  group_by(Land_use) %>%
  summarise(
    Familles = n_distinct(Famillies),
    Genres = n_distinct(genera),
    Especes = n_distinct(Species)
  ) %>%
  mutate(Land_use = recode(Land_use,
                           "AS" = "Agroforestry systems",
                           "SS" = "Shrub savanna",
                           "TS" = "Tree savanna"))

richesse_par_usage

# 2️⃣ Richesse totale pour tout le site (sans double comptage)
richesse_totale <- data %>%
  summarise(
    Familles = n_distinct(Famillies),
    Genres = n_distinct(genera),
    Especes = n_distinct(Species)
  )

richesse_totale
########################INDICES
# Créer une base "propre" avec une ligne par Plot × Species

library(dplyr)
library(tidyr)

# Surface des placettes selon le type d'occupation du sol (en m²)
surface_plot <- data.frame(
  Land_use = c("AS", "SS"),  # adapte selon tes types réels
  S = c(2500, 1000)
)

# Fusion avec ta base pour ajouter la surface
data2 <- data %>%
  left_join(surface_plot, by = "Land_use")

# Création de la base synthétique corrigée
data3 <- data2 %>%
  group_by(Plot, Land_use, Species, Famillies, genera, S) %>%
  summarise(
    Abond = n(),                                         # nombre d'individus
    Dhp_moy = mean(Dhp, na.rm = TRUE),                   # Dhp moyen
    Somme_Dhp2 = sum(Dhp^2, na.rm = TRUE),               # somme des diamètres²
    HL = sum(Basal_area * Hauteur, na.rm = TRUE) / 
      sum(Basal_area, na.rm = TRUE),                  # hauteur de Lorey
    .groups = "drop"
  ) %>%
  mutate(
    # Surface terrière moyenne (G) selon Philip (2002)
    G_moy = (pi / (40000 * S)) * Somme_Dhp2,
    # Densité (nombre d'individus par hectare)
    N_ha = (Abond / S)
  ) %>%
  select(Plot, Land_use, Species, Famillies, genera, Abond, Dhp_moy, HL, G_moy, N_ha)

# Vérifier le résultat
head(data3)
###
attach(data3)
names(data3)
#renommer les colonnes
data3 <- data3 %>%
  rename(
    Dbh = Dhp_moy,
    G = G_moy,
    N = N_ha
  )
names(data3)

#######calcul des indices avec la base 3
library(tidyr)
library(readxl)
library(tibble)

# ---- Regrouper toutes les placettes par type d’occupation du sol ----
div_summary <- data3 %>%
  group_by(Land_use, Species) %>%
  summarise(Abond = sum(Abond), .groups = "drop") %>%
  pivot_wider(
    names_from = Species,
    values_from = Abond,
    values_fill = 0
  ) %>%
  group_by(Land_use) %>%
  summarise(across(everything(), sum))   # Somme des abondances par habitat


# ---- Calcul des indices de diversité alpha pour chaque type d’occupation ----
div_summary_indices <- div_summary %>%
  rowwise() %>%
  mutate(
    N0 = specnumber(c_across(-Land_use)),                   # Richesse spécifique
    H  = diversity(c_across(-Land_use), index = "shannon"), # Shannon
    D  = diversity(c_across(-Land_use), index = "simpson"), # Simpson
    N1 = exp(H),                                            # Hill N1
    N2 = 1 / D,                                             # Hill N2
    Evenness = H / log(N0)                                  # Équitabilité de Pielou
  ) %>%
  select(Land_use, N0, H, D, N1, N2, Evenness)
# ---- Afficher le résultat ----
print(div_summary_indices)

###Indice for the whole site
# 1️⃣ Calculer la somme d’abondance de chaque espèce sur tout le site
# (chaque espèce n’apparaît qu’une seule fois dans le total)
total_abond <- data3 %>%
  group_by(Species) %>%
  summarise(Abond = sum(Abond, na.rm = TRUE), .groups = "drop")

# Vérification du nombre d’espèces uniques
N0 <- n_distinct(total_abond$Species)
print(paste("Nombre total d'espèces uniques sur le site :", N0))

# 2️⃣ Convertir en vecteur d’abondances
abond_vector <- total_abond$Abond
names(abond_vector) <- total_abond$Species

# 3️⃣ Calcul des indices de diversité
H <- diversity(abond_vector, index = "shannon")       # Shannon
D <- diversity(abond_vector, index = "simpson")       # Simpson
N1 <- exp(H)                                          # Hill N1
N2 <- 1 / D                                           # Hill N2
Evenness <- H / log(N0)                               # Équitabilité de Pielou

# 4️⃣ Tableau des résultats
indices_totaux <- data.frame(
  Site = "Ensemble du site",
  N0 = N0,
  H = round(H, 2),
  D = round(D, 3),
  N1 = round(N1, 2),
  N2 = round(N2, 2),
  Evenness = round(Evenness, 3)
)

print(indices_totaux)

###calcul de IVI
library(dplyr)

data3 <- data3 %>%
  mutate(G = ifelse(is.na(G) & !is.na(Dhp_moy), pi * (Dhp_moy^2)/4, G))

calculate_IVI_by_landuse <- function(df, landuse_type) {
  # Filtrer le type de sol
  df_lu <- df %>% filter(Land_use == landuse_type)
  
  # Définir la surface des placettes
  df_lu <- df_lu %>%
    mutate(Plot_area_m2 = case_when(
      Land_use == "AS" ~ 2500,
      Land_use %in% c("SS", "TS") ~ 1000,
      TRUE ~ NA_real_
    )) %>%
    # Calcul de la densité par hectare
    mutate(Density_ha = Abond / Plot_area_m2 * 10000)
  
  # Résumé par espèce
  res <- df_lu %>%
    group_by(Species) %>%
    summarise(
      Frequency = n_distinct(Plot),
      Density = sum(Density_ha, na.rm = TRUE),
      Dominance = sum(G, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calcul des composantes relatives
    mutate(
      Frequency_rel = Frequency / sum(Frequency) * 100,
      Density_rel   = Density / sum(Density) * 100,
      Dominance_rel = Dominance / sum(Dominance) * 100,
      IVI          = Frequency_rel + Density_rel + Dominance_rel,
      Land_use     = landuse_type
    )
  
  return(res)
}

# Appliquer pour chaque type de sol
IVI_AS <- calculate_IVI_by_landuse(data3, "AS")
IVI_SS <- calculate_IVI_by_landuse(data3, "SS")
IVI_TS <- calculate_IVI_by_landuse(data3, "TS")

# Combiner tous les résultats
IVI_all <- bind_rows(IVI_AS, IVI_SS, IVI_TS)

# Extraire les espèces avec IVI > 10
IVI_above_10 <- IVI_all %>% filter(IVI > 10)

# Exporter si besoin
library(writexl)
write_xlsx(IVI_all, "IVI_all_data3_by_landuse.xlsx")
write_xlsx(IVI_above_10, "TOP10IVI_by_landuse.xlsx")


###
library(dplyr)

# Si G n'est pas rempli, le calculer à partir du DHP moyen
data3 <- data3 %>%
  mutate(G = ifelse(is.na(G) & !is.na(Dhp_moy), pi * (Dhp_moy^2)/4, G))

calculate_IVI_site <- function(df) {
  
  # Définir la surface totale pour chaque relevé (ici, toutes les parcelles)
  # On suppose que tu as 33 relevés, et on prend Plot_area_m2 par relevé si nécessaire
  df <- df %>%
    mutate(Plot_area_m2 = case_when(
      Land_use == "AS" ~ 2500,
      Land_use %in% c("SS", "TS") ~ 1000,
      TRUE ~ NA_real_
    )) %>%
    mutate(Density_ha = Abond / Plot_area_m2 * 10000)
  
  # Résumé par espèce sur tout le site
  res <- df %>%
    group_by(Species) %>%
    summarise(
      Frequency = n_distinct(Plot),          # nb de relevés où l'espèce est présente
      Density = sum(Density_ha, na.rm = TRUE),
      Dominance = sum(G, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calcul des composantes relatives pour tout le site
    mutate(
      Frequency_rel = Frequency / sum(Frequency) * 100,
      Density_rel   = Density / sum(Density) * 100,
      Dominance_rel = Dominance / sum(Dominance) * 100,
      IVI          = Frequency_rel + Density_rel + Dominance_rel
    )
  
  return(res)
}
# Calcul IVI pour tout le site
IVI_site <- calculate_IVI_site(data3)
write_xlsx(IVI_site, "IVI_wholesite.xlsx")
# Extraire les espèces avec IVI > 10
IVI_site_above_10 <- IVI_site %>% filter(IVI > 10)
write_xlsx(IVI_site_above_10, "IVI_wholesite10.xlsx")

#############
library(dplyr)
library(writexl)

# Étape 1 : Calculer G si elle est manquante
data3 <- data3 %>%
  mutate(G = ifelse(is.na(G) & !is.na(Dbh), pi * (Dbh^2)/4, G))  # surface terrière en cm²

# Étape 2 : Définir la surface des placettes et densité par hectare
data3 <- data3 %>%
  mutate(Plot_area_m2 = case_when(
    Land_use == "AS" ~ 2500,
    Land_use %in% c("SS", "TS") ~ 1000,
    TRUE ~ NA_real_
  )) %>%
  mutate(Density_ha = Abond / Plot_area_m2 * 10000)

# Étape 3 : Calculer l’IVI par famille
calculate_IVI_family <- function(df) {
  
  res <- df %>%
    group_by(Famillies) %>%
    summarise(
      Frequency = n_distinct(Plot),          # nb de relevés où la famille est présente
      Density = sum(Density_ha, na.rm = TRUE),
      Dominance = sum(G, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calcul des composantes relatives et IVI
    mutate(
      Frequency_rel = Frequency / sum(Frequency) * 100,
      Density_rel   = Density / sum(Density) * 100,
      Dominance_rel = Dominance / sum(Dominance) * 100,
      IVI           = Frequency_rel + Density_rel + Dominance_rel
    ) %>%
    arrange(desc(IVI))  # Trier les familles par IVI décroissant
    return(res)
}
# Étape 4 : Appliquer la fonction
IVI_family <- calculate_IVI_family(data3)
# Étape 5 : Extraire les familles avec IVI > 10
IVI_family_above_10 <- IVI_family %>% filter(IVI > 10)
# Étape 6 : Afficher les résultats
IVI_family
IVI_family_above_10
# Étape 7 : Exporter vers Excel
write_xlsx(IVI_family, "IVI_family_all.xlsx")
write_xlsx(IVI_family_above_10, "IVI_family_top10.xlsx")
# Sélectionner les 10 familles les plus importantes
library(ggplot2)
library(dplyr)
library(stringr)##pour ecrire en lettre

# Harmoniser les noms des familles
 # chaque mot commence par une majuscule
IVI_family <- IVI_family %>%
  mutate(Famillies = str_to_sentence(Famillies))

# Trier toutes les familles par IVI décroissant
all_families_plot <- IVI_family %>%
  arrange(IVI)  # on arrange pour coord_flip() (les plus grandes en haut)

# Bar plot pour toutes les familles
ggplot(all_families_plot, aes(x = reorder(Famillies, IVI), y = IVI, fill = IVI)) +
  geom_bar(stat = "identity") +
  coord_flip() +  # barres horizontales
  scale_fill_gradient(low = "blue", high = "green") +
  labs(
    title = "",
    x = "Families",
    y = "Importance value Index (%)"
  ) +
  theme_classic(base_size = 14) +
  theme(legend.position = "none")
#####


##Parametre dendro

library(dplyr)
library(ggplot2)
library(ggpubr)
library(patchwork)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(patchwork)
library(readxl)

# --- 1️⃣ Définir la surface des placettes (m²) selon Land_use ---
data3 <- data3 %>%
  mutate(Plot_area_m2 = case_when(
    Land_use == "AS" ~ 2500,
    Land_use %in% c("SS", "TS") ~ 1000,
    TRUE ~ NA_real_
  ))

# --- 2️⃣ Calculer G si manquant (en cm², puis convertir plus tard) ---
data3 <- data3 %>%
  mutate(G = ifelse(is.na(G) & !is.na(Dbh), pi * (Dbh^2) / 4, G))

# --- 3️⃣ Agréger par placette ---
plot_level <- data3 %>%
  group_by(Plot, Land_use, Plot_area_m2) %>%
  summarise(
    N_plot = sum(Abond, na.rm = TRUE),  # nombre d'individus
    Density_ha_plot = sum(Abond, na.rm = TRUE) / first(Plot_area_m2) * 10000,
    Dbh_mean_plot = mean(Dbh, na.rm = TRUE),
    HL_mean_plot = mean(HL, na.rm = TRUE),
    G_plot = sum(G, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Basal_area_m2_ha = ifelse(!is.na(G_plot) & !is.na(Plot_area_m2),
                              (G_plot / 10000) * (10000 / Plot_area_m2),
                              NA_real_)
  )

# --- 4️⃣ Vérifier la présence de chaque type de Land_use ---
plot_level %>% group_by(Land_use) %>% summarise(n_plots = n(), N_missing = sum(is.na(N_plot)))

# --- 5️⃣ Harmoniser les labels de Land_use ---
plot_level$Land_use <- factor(plot_level$Land_use,
                              levels = c("AS", "SS", "TS"),
                              labels = c("Agroforesty system", "Shrub savanna", "Tree savanna"))

# --- 6️⃣ ANOVA ---
anova_density <- aov(Density_ha_plot ~ Land_use, data = plot_level)
anova_diameter <- aov(Dbh_mean_plot ~ Land_use, data = plot_level)
anova_height <- aov(HL_mean_plot ~ Land_use, data = plot_level)
anova_G <- aov(Basal_area_m2_ha ~ Land_use, data = plot_level)

summary(anova_density); TukeyHSD(anova_density)
summary(anova_diameter); TukeyHSD(anova_diameter)
summary(anova_height); TukeyHSD(anova_height)
summary(anova_G); TukeyHSD(anova_G)

# --- 7️⃣ Graphiques ---

custom_colors <- c("Agroforesty system" = "forestgreen",
                   "Shrub savanna" = "gold",
                   "Tree savanna" = "chocolate")

comparaisons <- list(c("Agroforesty system", "Shrub savanna"),
                     c("Agrosystems", "Tree savanna"),
                     c("Shrub savanna", "Tree savanna"))

# Densité
p1 <- ggplot(plot_level, aes(x = Land_use, y = Density_ha_plot, fill = Land_use)) +
  geom_boxplot() +
  stat_compare_means(method = "anova", label.y = max(plot_level$Density_ha_plot, na.rm = TRUE) * 1.1) +
  stat_compare_means(method = "t.test", label = "p.signif", comparisons = comparaisons) +
  labs(y = "Average density (trees/ha)", x = "", title = "a") +
  theme_bw() +
  scale_fill_manual(values = custom_colors) +
  theme(legend.position = "none")

# Diamètre moyen
p2 <- ggplot(plot_level, aes(x = Land_use, y = Dbh_mean_plot, fill = Land_use)) +
  geom_boxplot() +
  stat_compare_means(method = "anova", label.y = max(plot_level$Dbh_mean_plot, na.rm = TRUE) * 1.1) +
  stat_compare_means(method = "t.test", label = "p.signif", comparisons = comparaisons) +
  labs(y = "Average diameter (cm)", x = "", title = "b") +
  theme_bw() +
  scale_fill_manual(values = custom_colors) +
  theme(legend.position = "none")

# Hauteur de Lorey
p3 <- ggplot(plot_level, aes(x = Land_use, y = HL_mean_plot, fill = Land_use)) +
  geom_boxplot() +
  stat_compare_means(method = "anova", label.y = max(plot_level$HL_mean_plot, na.rm = TRUE) * 1.1) +
  stat_compare_means(method = "t.test", label = "p.signif", comparisons = comparaisons) +
  labs(y = "Lorey height (m)", x = "Land use type", title = "c") +
  theme_bw() +
  scale_fill_manual(values = custom_colors) +
  theme(legend.position = "none")

# Surface terrière
p4 <- ggplot(plot_level, aes(x = Land_use, y = Basal_area_m2_ha, fill = Land_use)) +
  geom_boxplot() +
  stat_compare_means(method = "anova", label.y = max(plot_level$Basal_area_m2_ha, na.rm = TRUE) * 1.1) +
  stat_compare_means(method = "t.test", label = "p.signif", comparisons = comparaisons) +
  labs(y = "Basal area (m²/ha)", x = "Land use type", title = "d") +
  theme_bw() +
  scale_fill_manual(values = custom_colors) +
  theme(legend.position = "right")

# Combinaison finale
(p1 | p2) / (p3 | p4) + plot_layout(guides = "collect") & theme(legend.position = "right")


names(data)
# Load necessary packages
library(tidyverse)
library(ggplot2)

# Créer le tableau directement en R
data <- tribble(
  ~Site, ~Healthy, ~Debarked, ~Parasit_attack, ~Cut,
   "Whole site", 1716, 3, 2, 2
)

# Mettre le tableau au format long
data_long <- data %>%
  pivot_longer(cols = Healthy:Cut, 
               names_to = "Health_status", 
               values_to = "Count") %>%
  filter(Count > 0)  # On supprime les zéros pour ne pas les afficher

# Définir des couleurs personnalisées
health_colors <- c(
  "Healthy" = "#90EE90",      # light green
  "Debarked" = "#FFD700",     # golden yellow
  "Parasit_attack" = "#FFA07A", # light salmon
  "Cut" = "#FF8C00"           # dark orange
)

# Diagramme en secteurs par site
ggplot(data_long, aes(x = "", y = Count, fill = Health_status)) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  facet_wrap(~Site) +
  scale_fill_manual(values = health_colors) +
  labs(title = "",
       fill = "Health status") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"
  )

