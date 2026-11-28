# Exporter le tableau df_pv trié par année au format CSV :
# - file         : nom du fichier CSV créé dans votre répertoire de travail
# - row.names    : FALSE pour éviter d'ajouter une colonne inutile avec les numéros de lignes
# - fileEncoding : "UTF-8" pour préserver correctement les accents français



#----------------impotation des donnees brutes sous formes de tableaux
getwd() 
f1 <- "donnes-pv-tunisie.csv"
lignes<- readLines("C:/Users/lenovo/Downloads/donnees-pv-tunisie.csv", encoding="UTF-8")
tab1 <- read.csv(
  text=paste(lignes[2:10],collapse="\n"),
  stringsAsFactor=FALSE #l'empêchement de convertir automatiquement les colonnes de texte (chaînes de caractères) en facteurs
)
print(tab1)
rm(tab1)
tab2 <-read.csv(
  text=paste(lignes[13:20],collapse="\n"),
  stringsAsFactors=FALSE
)
print(tab2)
tab_inst <-read.csv(
  "C:/Users/lenovo/Downloads/Installations et projets solaires en Tunisie - Table 1.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors=FALSE
)
head(tab_inst)
library(readxl)
tab_capacites  <- read_excel(
  "C:/Users/lenovo/Downloads/transition-energetique-tunisie-complet.xlsx",
  sheet = "Capacités & Technologies"
)
head(tab_capacites)
# Garder uniquement la 1re ligne et retirer toutes les autres lignes
tab_capacites <- tab_capacites[1, , drop = FALSE]

#-----------------nettoyage (cleaning),organisatione et filtration des donnees brutes
df_initial <- read.csv(
  "C:/Users/lenovo/Downloads/Installations et projets solaires en Tunisie - Table 1.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE #l'empêchement de modifier les noms de colonnes qui contiennent des espaces, accents, barres obliques ou caractères spéciaux
)
est_tunisie <-grepl("Tunisie",df_initial[["Région / Localité"]], ignore.case = TRUE)
#ignore.case = TRUE dans grepl() indique de ne pas tenir compte de la casse (majuscules ou minuscules) lors de la recherche du mot "Tunisie".
est_tunisie[is.na(est_tunisie)] <- FALSE
df_tunisie <-df_initial[est_tunisie,]
df_regionale <-df_initial[!est_tunisie,]
print(df_tunisie)
nrow(df_tunisie)
print(df_regionale)
nrow(df_regionale)
l1 <- "Gouvernorat de Tozeur (Sud-Ouest de la Tunisie)"
l2 <- "Sud de la Tunisie (Désert du Sahara)"

a_deplacer <- df_tunisie[["Région / Localité"]] %in% c(l1, l2)
a_deplacer[is.na(a_deplacer)] <- FALSE

df_regionale <- rbind(df_regionale, df_tunisie[a_deplacer, ])
df_tunisie <- df_tunisie[!a_deplacer, ]

write.csv(
  df_tunisie,
  "C:/Users/lenovo/Documents/tableau_fille_tunisie.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


write.csv(
  df_tunisie,
  file.path(getwd(), "tableau_fille_tunisie.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv (
  df_regionale,
  file.path(getwd(), "tableau_regionale.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
#filtrer le tableau df_tunisie par type d'instalation ou programme

library(dplyr)
library(writexl)
library(stringr)
# - dplyr   : pour manipuler et trier les lignes d'un tableau (mutate, arrange, select)
# - stringr : pour extraire l'année à 4 chiffres avec une expression régulière (str_extract)

# 1. Charger le fichier CSV (en conservant les noms de colonnes exacts)
df <- read.csv(
  "tableau_fille_tunisie.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8"
)

col_prog <- "Type d'installation ou programme"

# 2. Regrouper dans les 5 catégories de programmes / installations
df_cat <- df %>%
  mutate(
    t_lower = tolower(trimws(.data[[col_prog]])),
    Catégorie = case_when(
      grepl("csp|thermodynamique|concentré", t_lower) ~
        "5. Solaire thermodynamique à concentration (CSP)",
      grepl("pompage", t_lower) ~
        "4. Pompage solaire photovoltaïque",
      (grepl("thermique|chauffe-eau|swh|capteurs solaires|prosol collectif|prosol tertiaire|programme prosol", t_lower) &
         !grepl("elec|électrique|photovolta", t_lower)) ~
        "1. Solaire thermique & Chauffe-eau solaires (PROSOL)",
      grepl("éolien|biomasse|plan solaire tunisien|énergies renouvelables|capacité globale|capacités installées cumulées", t_lower) ~
        "3. Plan Solaire Tunisien (PST) & Mix Énergies Renouvelables",
      grepl("photovolta|pv|prosol-elec|prosol elec|prosol électrique|toiture|toits solaires|citoyenneté énergétique|électrification rurale|autoproduction", t_lower) ~
        "2. Solaire photovoltaïque (PROSOL-Elec, Autoproduction, Autorisations & Concessions)",
      TRUE ~ "Autres"
    )
  ) %>%
  select(-t_lower)

# 3. Vérifier le nombre de lignes par catégorie
print(table(df_cat$Catégorie))

# 4. Trier par catégorie, type de programme et période
df_trie <- df_cat %>%
  arrange(Catégorie, .data[[col_prog]], `Année / Période`)

# 5. Exporter le tableau complet catégorisé (CSV et Excel)
write.csv(df_trie, "tableau_filtre_par_programme_R.csv", row.names = FALSE, fileEncoding = "UTF-8")
write_xlsx(df_trie, "tableau_filtre_par_programme_R.xlsx")

# 6. Exemple : filtrer uniquement une catégorie précise
# (ex. Solaire photovoltaïque ou Solaire thermique)
df_pv <- df_trie %>%
  filter(grepl("Solaire photovoltaïque", Catégorie))

df_thermique <- df_trie %>%
  filter(grepl("Solaire thermique", Catégorie))

# Exemple : filtrer par mot-clé exact ou partiel dans le libellé du programme
df_prosol_elec <- df_trie %>%
  filter(grepl("prosol.?elec", .data[[col_prog]], ignore.case = TRUE))

# 1. Supprimer la colonne Source directement dans df_pv
df_pv <- df_pv %>%
  select(-Source)

# 2. Filtrer sur la colonne des années / périodes et créer le tableau estimation
estimation <- df_pv %>%
  filter(
    grepl(
      "objectif|plan d'action|appel [àa] projet",
      `Année / Période`,
      ignore.case = TRUE
    )
  )

# Afficher les tableaux résultants
View(df_pv)
View(estimation)
print(estimation)
write.csv(estimation, "estimation_pv.csv", row.names = FALSE, fileEncoding = "UTF-8")
# writexl::write_xlsx(estimation, "estimation_pv.xlsx")
library(stringr)

# Mise à jour du tableau 'estimation' par tri chronologique :
estimation <- estimation %>%
  mutate(
    # Extrait la première année à 4 chiffres commençant par 19 ou 20 dans 'Année / Période'
    # (ex. "2018 (Appel à projets)" -> "2018", "2021 - 2030..." -> "2021"),
    # puis convertit cette chaîne de caractères en valeur numérique pour un tri chronologique réel
    annee_tri = as.numeric(str_extract(`Année / Période`, "\\b(19|20)\\d{2}\\b"))
  ) %>%
  # Trie les lignes par année croissante, puis par libellé exact en cas d'égalité
  arrange(annee_tri, `Année / Période`) %>%
  # Supprime la colonne temporaire 'annee_tri' afin de garder le tableau propre
  select(-annee_tri)

# Affichage interactif 
View(estimation)
print(estimation)
# - dplyr   : pour filtrer, créer/supprimer des colonnes et trier les tableaux
# - stringr : pour extraire les années et tester des expressions régulières
library(dplyr)
library(stringr)

# Nom de la colonne contenant les années / périodes
col_annee <- "Année / Période"

# 1. Identifier les lignes à déplacer de 'df_thermique' vers 'estimation_thermique' :
#    - soit une année à 4 chiffres > 2025 est présente dans la colonne 'Année / Période'
#    - soit le libellé contient un des mots-clés demandés (objectif, plan d'action, potentiel estimé, objectif cumulé)
motif_mots_cles <- paste(
  "objectifs?",
  "plan d'actions?",
  "potentiel estim[ée]e?",
  "objectif cumul[ée]",
  sep = "|"
)

df_thermique_flag <- df_thermique %>%
  mutate(
    # Extrait toutes les années à 4 chiffres (1900-2099) présentes dans 'Année / Période'
    annees_trouvees = str_extract_all(.data[[col_annee]], "\\b(19|20)\\d{2}\\b"),
    # Calcule l'année maximale trouvée sur la ligne (NA si aucune année numérique n'est présente)
    annee_max = sapply(annees_trouvees, function(x) {
      if (length(x) == 0) NA_real_ else max(as.numeric(x))
    }),
    # Calcule la première année trouvée pour servir de clé de tri chronologique
    annee_tri = sapply(annees_trouvees, function(x) {
      if (length(x) == 0) 9999 else as.numeric(x[1])
    }),
    # Condition logique : année max > 2025 OU correspondance avec les mots-clés (insensible à la casse)
    a_retirer = (!is.na(annee_max) & annee_max > 2025) |
      str_detect(.data[[col_annee]], regex(motif_mots_cles, ignore_case = TRUE))
  )

# 2. Créer le tableau 'estimation_thermique' trié par année, puis nettoyer les colonnes temporaires
estimation_thermique <- df_thermique_flag %>%
  filter(a_retirer) %>%
  arrange(annee_tri, .data[[col_annee]]) %>%
  select(-annees_trouvees, -annee_max, -annee_tri, -a_retirer)

# 3. Retirer ces lignes de 'df_thermique' et trier 'df_thermique' par année
df_thermique <- df_thermique_flag %>%
  filter(!a_retirer) %>%
  arrange(annee_tri, .data[[col_annee]]) %>%
  select(-annees_trouvees, -annee_max, -annee_tri, -a_retirer)

# Vérification des dimensions et aperçu des deux tableaux triés par année
cat("Nombre de lignes dans estimation_thermique :", nrow(estimation_thermique), "\n")
cat("Nombre de lignes restantes dans df_thermique :", nrow(df_thermique), "\n")
View(estimation_thermique)
View(df_thermique)

#Remplacer uniquement les chaînes exactes ("Non spécifié" et "Non spécifiée dans la source")par Na
# Chargement des packages nécessaires :
# - dplyr   : pour transformer les colonnes avec mutate() et across()
# - stringr : pour détecter les motifs de texte avec str_detect()
library(dplyr)
library(stringr)
library(stats)

# Définition de la fonction qui remplace les mentions "non spécifié(e)" par NA
remplacer_non_specifie <- function(x) {
  # Convertit la colonne en chaîne de caractères
  x_chr <- as.character(x)
  
  # Remplace les valeurs contenant "non spécifié" ou "non spécifiée" par NA_character_
  ifelse(
    !is.na(x_chr) & str_detect(x_chr, regex("non spécifi[ée]e?", ignore_case = TRUE)),
    NA_character_,
    x_chr
  )
}

# 1. Application sur l'ensemble des colonnes d'un tableau (ex. df_thermique ou df_pv)
df_thermique <- df_thermique %>%
  mutate(across(everything(), remplacer_non_specifie))

#trier df_prosol_elec par annee
col_annee <- "Année / Période"
df_prosol_elec <- df_prosol_elec %>%
  mutate(
    # Extrait la première année à 4 chiffres (1900-2099) et la convertit en numérique
    # (les lignes sans année explicite reçoivent 9999 pour être placées à la fin)
    annee_tri = as.numeric(str_extract(.data[[col_annee]], "\\b(19|20)\\d{2}\\b")),
    annee_tri = ifelse(is.na(annee_tri), 9999, annee_tri)
  ) %>%
  # Trie par année croissante, puis par libellé exact de période en cas d'égalité
  arrange(annee_tri, .data[[col_annee]]) %>%
  # Supprime la colonne temporaire de tri afin de garder un tableau propre
  select(-annee_tri)

# Affichage du tableau trié en console et dans l'explorateur de données
print(df_prosol_elec)
View(df_prosol_elec)
#retire la colonne sorurce de df_regionale et retire tous qui éolien dans type d'installation du tableau df_régionale

# Nom de la colonne décrivant le type d'installation ou le programme
col_type <- "Type d'installation ou programme"

# 1. Traitement sur 'df_regionale' (si l'objet existe dans l'environnement)
if (exists("df_regionale")) {
  df_regionale <- df_regionale %>%
    # Retire la colonne 'Source' si elle est présente
    select(-any_of("Source")) %>%
    # Supprime toutes les lignes contenant "éolien" ou "eolien" (sans distinction majuscule/minuscule)
    filter(!str_detect(.data[[col_type]], regex("éolien|eolien", ignore_case = TRUE)))
}

# 2. Traitement identique sur 'df_régionale' (si l'objet existe dans l'environnement)
if (exists("df_régionale")) {
  `df_régionale` <- `df_régionale` %>%
    # Retire la colonne 'Source' si elle est présente
    select(-any_of("Source")) %>%
    # Supprime toutes les lignes contenant "éolien" ou "eolien" (sans distinction majuscule/minuscule)
    filter(!str_detect(.data[[col_type]], regex("éolien|eolien", ignore_case = TRUE)))
}

# Vérification du résultat
if (exists("df_regionale")) print(df_regionale)
if (exists("df_régionale")) print(`df_régionale`)
# 1. Exporter le tableau régional modifié au format CSV :
#    - row.names = FALSE : évite d'ajouter une colonne d'index numérique inutile
#    - fileEncoding = "UTF-8" : conserve correctement les accents français
write.csv(
  df_regionale,
  file = "df_regionale.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 2. Exporter le même tableau au format Excel (.xlsx)
write_xlsx(
  df_regionale,
  path = "df_regionale.xlsx"
)
#trier df_regionale
col_annee <- "Année / Période"

df_regionale <- df_regionale %>%
  mutate(
    annee_tri = as.numeric(str_extract(.data[[col_annee]], "\\b(19|20)\\d{2}\\b")),
    annee_tri = ifelse(is.na(annee_tri), 9999, annee_tri)
  ) %>%
  arrange(annee_tri, .data[[col_annee]]) %>%
  select(-annee_tri)

print(df_regionale)
#trier df_pv et le nettoie
col_annee <- "Année / Période"
df_pv <- df_pv %>%
  mutate(
    annee_tri = as.numeric(str_extract(.data[[col_annee]], "\\b(19|20)\\d{2}\\b")),
    annee_tri = ifelse(is.na(annee_tri), 9999, annee_tri)
  ) %>%
  arrange(annee_tri, .data[[col_annee]]) %>%
  select(-annee_tri)
print(df_pv)
View(df_pv)

col_annee <- "Année / Période"

df_pv <- df_pv %>%
  filter(
    is.na(.data[[col_annee]]) |
      str_to_lower(str_squish(as.character(.data[[col_annee]]))) != "non spécifiée dans la source"
  )

cat("Nombre de lignes restantes dans df_pv :", nrow(df_pv), "\n")

#-----les tables de donnees traités que je vais utiliser dans la visualisation

# Créer le nouvel objet df_pv_nationale à partir de df_prosol_elec
df_pv_nationale <- df_prosol_elec

rm(df_prosol_elec)
print(head(df_pv_nationale))
#
df_estim_pv_nationale <-estimation
#
tab_donnees_regionale <- tab2
rm(tab2)
print(head(tab_donnees_regionale))
#
tab_capacites <-tab_capacites
#
df_thermique <-df_thermique
#
df_estim_thermique <-estimation_thermique
#
df_pv <-df_pv
#
df_regionale <-df_regionale
#
tab_capacites <-tab_capacites
# Exporter chaque tableau en fichier CSV (sans les numéros de lignes)
write.csv(df_pv_nationale, "df_pv_nationale.csv", row.names = FALSE)
write.csv(df_estim_pv_nationale, "df_estim_pv_nationale.csv", row.names = FALSE)
write.csv(tab_donnees_regionale, "tab_donnees_regionale.csv", row.names = FALSE)
write.csv(tab_capacites, "tab_capacites.csv", row.names = FALSE)
write.csv(df_thermique, "df_thermique.csv", row.names = FALSE)
write.csv(df_estim_thermique, "df_estim_thermique.csv", row.names = FALSE)
write.csv(df_pv, "df_pv.csv", row.names = FALSE)
write.csv(df_regionale, "df_regionale.csv", row.names = FALSE)

# ----------visualisations et graphiques


library(tidyverse)

# 1. Préparation des données du tableau
donnees_graph <- tibble(
  id = 1:5,
  programme = c(
    "Ligne 1 : PROSOL ELEC (Phase pilote BT)",
    "Ligne 2 : Prosol-Elec (Autoconsommation BT)",
    "Ligne 3 : PROSOL ELEC Publique (Bâtiments publics)",
    "Ligne 4 : PROSOL ELEC Économique (NAMA)",
    "Ligne 5 : PROSOL ELEC & Économique / FTE"
  ),
  annee_debut = c(2010, 2010, 2017, 2019, 2025),
  annee_fin   = c(2011, 2018, 2024, 2023, 2025),
  capacite    = c(
    "1,5 MW",
    "~22 000 inst. / 55–63 MWc",
    "Non spécifié",
    "Non spécifié",
    "> +60% (vs 2024)"
  )
) %>%
  # Tri des programmes de haut en bas (du plus ancien au plus récent)
  mutate(programme = factor(programme, levels = rev(programme)))

# 2. Création du graphique avec ggplot2
p <- ggplot(donnees_graph, aes(y = programme)) +
  # Segments bleus reliant l'année de début et l'année de fin
  geom_segment(
    aes(x = annee_debut, xend = annee_fin, yend = programme),
    linewidth = 4.5,
    color = "#2B6CB0",
    lineend = "round"
  ) +
  # Points bleu foncé au début et à la fin de chaque période
  geom_point(aes(x = annee_debut), size = 3.5, color = "#1A365D") +
  geom_point(aes(x = annee_fin), size = 3.5, color = "#1A365D") +
  # Annotations textuelles à droite de chaque segment
  geom_text(
    aes(x = annee_fin + 0.35, label = capacite),
    hjust = 0,
    vjust = 0.5,
    size = 3.5,
    color = "#2D3748",
    fontface = "bold"
  ) +
  # Configuration de l'axe des années
  scale_x_continuous(
    breaks = seq(2010, 2026, by = 2),
    limits = c(2009.5, 2030.5)
  ) +
  # Titres et libellés
  labs(
    title = "Chronologie des périodes couvertes par programme (Tunisie)",
    subtitle = "Lecture descriptive (n = 5 lignes) — Annotations : données disponibles dans le tableau",
    x = "Année",
    y = NULL
  ) +
  # Thème épuré reproduisant le style du visuel
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#1A365D"),
    plot.subtitle = element_text(size = 10, color = "#1A365D", margin = margin(b = 15)),
    axis.text.y = element_text(face = "bold", color = "#1A202C", size = 10),
    axis.text.x = element_text(color = "#1A202C", size = 10),
    axis.title.x = element_text(face = "bold", color = "#2D3748", margin = margin(t = 10)),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linetype = "dashed", color = "#CBD5E0"),
    axis.line.x = element_line(color = "#A0AEC0"),
    axis.line.y = element_line(color = "#A0AEC0"),
    axis.ticks.x = element_line(color = "#A0AEC0")
  )

# 3. Affichage dans la fenêtre Plots de RStudio
print(p)

# 4. Exportation dans un fichier PNG haute résolution
ggsave(
  filename = "chronologie_programmes_pv.png",
  plot = p,
  width = 10.5,
  height = 5.2,
  dpi = 300,
  bg = "white"
)
# ==============================================================================
# 1. INSTALLATION ET CHARGEMENT DES PACKAGES
# ==============================================================================
packages_requis <- c("dplyr", "ggplot2", "scales")
for (pkg in packages_requis) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(dplyr)
library(stats)
library(ggplot2)
library(scales)

# Création d'un sous-dossier propre pour stocker les fichiers individuels
dossier_sortie <- "graphiques_individuels"
if (!dir.exists(dossier_sortie)) {
  dir.create(dossier_sortie)
}
# Préparation des jeux de données structurés
t1_df <- data.frame(
  Programme    = factor(c("Pilote (2010-11)", "Prosol-Elec Min (2010-18)", "Prosol-Elec Max (2010-18)"),
                        levels = c("Pilote (2010-11)", "Prosol-Elec Min (2010-18)", "Prosol-Elec Max (2010-18)")),
  Capacite_MWc = c(1.5, 55.0, 63.0)
)

t2_df <- data.frame(
  Annee = c(2011, 2014, 2015, 2016, 2016, 2017, 2017, 2018, 2018, 2018, 2018, 2018, 2018,
            2019, 2019, 2019, 2020, 2020, 2020, 2021, 2022, 2022, 2023, 2023, 2023,
            2024, 2025, 2025, 2025, 2026, 2030),
  Capacite_MW = c(1.5, 1.45, 10, 13, 36, 14, 45, 59, 0.315, 62, 17, 26, 70,
                  72.97, 34, 70, 26, 182, 85, 47, 126, 65, 340, 207, 95,
                  407, 130, 420, 134, 437, 2222),
  Nature = c("Cumul/Pilote", "Hors réseau", "Flux annuel", "Flux annuel", "Cumul",
             "Flux annuel", "Cumul", "Cumul", "Cumul", "Cumul", "Autorisé",
             "Flux annuel", "Appel projets", "Cumul", "Flux annuel", "Appel projets",
             "Cumul", "Cumul", "Flux annuel", "Flux annuel", "Cumul", "Flux annuel",
             "Cumul", "Cumul période", "Flux annuel", "Objectif", "Cumul",
             "Cumul", "Objectif", "Objectif", "Objectif Cumul")
)
t2_flux <- t2_df %>% filter(Nature == "Flux annuel") %>% arrange(Annee)

t3_df <- data.frame(
  Periode    = c("1995-2003 (Obj)", "2024 (Obj)", "2025 (Obj)", "2026 (Obj)",
                 "2026-2030 (PROSOL)", "2020-2030 (Collectif)", "2020-2030 (Résidentiel)",
                 "2015-2030 (Cumul Obj)", "2000-2030 (Potentiel)", "2050 (Stratégie BC)"),
  Horizon    = c(2003, 2024, 2025, 2026, 2030, 2030, 2030, 2030, 2030, 2050),
  Surface_m2 = c(50000, 94000, 94000, 105000, 881000, 48000, 935000, 1465000, 3500000, 7215000)
)

t4_df <- data.frame(
  Horizon_Label  = factor(c("2018 (Appel projets)", "2024 (Objectif)", "2025 (Objectif)",
                            "2026 (Objectif)", "2021-2030 (Add. Plan)"),
                          levels = c("2018 (Appel projets)", "2024 (Objectif)", "2025 (Objectif)",
                                     "2026 (Objectif)", "2021-2030 (Add. Plan)")),
  Annee          = c(2018, 2024, 2025, 2026, 2030),
  Total_MW       = c(70, 407, 134, 437, 2091),
  Autoproduction = c(0, 57, 64, 67, 408),
  Autorisations  = c(70, 50, 70, 70, 784),
  Concessions    = c(0, 300, 0, 300, 900)
)

t5_df <- data.frame(
  Annee_Num           = c(2018, 2019, 2022, 2025.5, 2030),
  Capacite_Min_MW     = c(62, 73, 207, 420, 1510),
  Capacite_Max_MW     = c(62, 73, 300, 1185, 2200),
  Capacite_Mediane_MW = c(62, 73, 253.5, 1185, 1855)
)

t6_df <- tab_donnees_regionale %>%
  arrange(desc(Puissance_Estimee_MWc)) %>%
  mutate(
    Region_Gouvernorat = factor(Region_Gouvernorat, levels = Region_Gouvernorat),
    Cumul_Pct = cumsum(Part_Puissance_Pourcentage)
  )

# Modèles statistiques requis pour les courbes
mod_t5 <- lm(log(Capacite_Mediane_MW) ~ Annee_Num, data = t5_df)

# ==============================================================================
# 3. CONSTRUCTION DE LA LISTE DES 8 GRAPHIQUES INDIVIDUELS
# ==============================================================================
theme_perso <- theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13, color = "#1B365D"),
    plot.subtitle = element_text(size = 10.5, color = "#444444"),
    axis.title    = element_text(face = "bold", size = 11),
    plot.background = element_rect(fill = "white", color = NA)
  )

liste_graphiques <- list()

# --- Fichier 1 : df_pv_nationale ---
liste_graphiques[["01_df_pv_nationale_barplot"]] <- ggplot(t1_df, aes(x = Programme, y = Capacite_MWc, fill = Programme)) +
  geom_col(width = 0.5, color = "black", show.legend = FALSE) +
  geom_hline(aes(yintercept = mean(Capacite_MWc), linetype = "Moyenne (39.8 MWc)"), color = "red", linewidth = 1) +
  geom_hline(aes(yintercept = median(Capacite_MWc), linetype = "Médiane (55.0 MWc)"), color = "darkgreen", linewidth = 1) +
  geom_text(aes(label = paste0(Capacite_MWc, " MWc")), vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(values = c("#4A90E2", "#2E6B9E", "#1B365D")) +
  scale_linetype_manual(name = "Indicateurs", values = c("dashed", "dotdash")) +
  ylim(0, 75) +
  labs(title = "1. df_pv_nationale : Capacités PROSOL-Elec (MWc)",
       subtitle = "Comparaison entre phase pilote et déploiement 2010–2018",
       x = NULL, y = "Capacité (MWc)") +
  theme_perso + theme(legend.position = "top")

# --- Fichier 2 : df_pv (Régression linéaire) ---
liste_graphiques[["02_df_pv_regression_flux"]] <- ggplot(t2_flux, aes(x = Annee, y = Capacite_MW)) +
  geom_smooth(method = "lm", color = "#D62728", fill = "#F5B7B1", alpha = 0.4) +
  geom_point(color = "#1F77B4", size = 3.5) +
  geom_text(aes(label = Capacite_MW), vjust = -0.8, size = 3.8, fontface = "bold") +
  ylim(0, 115) +
  labs(title = "2. df_pv : Régression linéaire des flux annuels PV (2015–2023)",
       subtitle = "Pente = +10.35 MW/an | R² = 0.79 | p-value = 0.0014",
       x = "Année", y = "Capacité additionnelle annuelle (MW)") +
  theme_perso

# --- Fichier 3 : df_pv (Boxplot par catégorie) ---
liste_graphiques[["03_df_pv_boxplot_categories"]] <- ggplot(t2_df %>% filter(Capacite_MW < 1000), aes(x = Nature, y = Capacite_MW, fill = Nature)) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 2.2, alpha = 0.8, show.legend = FALSE) +
  labs(title = "2bis. df_pv : Distribution et quantiles par nature d'indicateur (< 1000 MW)",
       subtitle = "Médiane globale = 65 MW | IQR = 106 MW",
       x = "Nature de l'indicateur", y = "Capacité (MW)") +
  theme_perso + theme(axis.text.x = element_text(angle = 20, hjust = 1))

# --- Fichier 4 : df_estim_thermique ---
liste_graphiques[["04_df_estim_thermique_log"]] <- ggplot(t3_df, aes(x = reorder(Periode, Surface_m2), y = Surface_m2 / 1e3, fill = log10(Surface_m2))) +
  geom_col(color = "black", show.legend = FALSE) +
  geom_hline(yintercept = median(t3_df$Surface_m2) / 1e3, linetype = "dashed", color = "#1B365D", linewidth = 1) +
  geom_text(aes(label = paste0(format(round(Surface_m2 / 1e3, 0), big.mark = " "), "k m²")), hjust = -0.15, size = 3.5, fontface = "bold") +
  scale_y_log10(limits = c(20, 45000), labels = comma) +
  scale_fill_gradient(low = "#FDB863", high = "#B2182B") +
  coord_flip() +
  labs(title = "3. df_estim_thermique : Surfaces solaires thermiques (Échelle Log)",
       subtitle = "Corrélation Spearman rho = 0.70 (p = 0.0241) | Médiane = 493 000 m²",
       x = NULL, y = "Surface de capteurs (milliers de m², échelle log10)") +
  theme_perso

# --- Fichier 5 : df_estim_pv_nationale ---
t4_long <- data.frame(
  Horizon_Label = rep(t4_df$Horizon_Label, 3),
  Regime = rep(c("Autoproduction", "Autorisations", "Concessions"), each = nrow(t4_df)),
  Capacite = c(t4_df$Autoproduction, t4_df$Autorisations, t4_df$Concessions)
)
liste_graphiques[["05_df_estim_pv_nationale_mix"]] <- ggplot(t4_long, aes(x = Horizon_Label, y = Capacite, fill = Regime)) +
  geom_col(width = 0.55, color = "black") +
  geom_text(data = t4_df, aes(x = Horizon_Label, y = Total_MW, label = paste0(Total_MW, " MW"), fill = NULL),
            vjust = -0.5, fontface = "bold", size = 3.8) +
  scale_fill_manual(values = c("Autoproduction" = "#2E8B57", "Autorisations" = "#4682B4", "Concessions" = "#DAA520")) +
  ylim(0, 2400) +
  labs(title = "4. df_estim_pv_nationale : Mix par régime réglementaire et objectifs (MW)",
       subtitle = "Corrélation Spearman rho = 0.90 (p = 0.0374)",
       x = NULL, y = "Capacité (MW)") +
  theme_perso + theme(axis.text.x = element_text(angle = 15, hjust = 1), legend.position = "top")

# --- Fichier 6 : tab_capacites ---
x_seq <- seq(2018, 2030, length.out = 100)
df_exp <- data.frame(Annee_Num = x_seq, Pred = exp(predict(mod_t5, newdata = data.frame(Annee_Num = x_seq))))

liste_graphiques[["06_tab_capacites_trajectoire"]] <- ggplot(t5_df, aes(x = Annee_Num)) +
  geom_ribbon(aes(ymin = Capacite_Min_MW, ymax = Capacite_Max_MW), fill = "#87CEEB", alpha = 0.35) +
  geom_line(aes(y = Capacite_Mediane_MW), color = "#004C99", linewidth = 1.3) +
  geom_point(aes(y = Capacite_Mediane_MW), color = "#004C99", size = 3.5) +
  geom_line(data = df_exp, aes(y = Pred), color = "#D9534F", linetype = "dashed", linewidth = 1.1) +
  geom_text(aes(y = Capacite_Mediane_MW, label = paste0(round(Capacite_Mediane_MW, 0), " MW")),
            vjust = -0.9, fontface = "bold", size = 3.8) +
  ylim(0, 2550) +
  labs(title = "5. tab_capacites : Trajectoire exponentielle du parc PV (2018–2030)",
       subtitle = "TCAC = +36.0%/an | R² = 0.95 | p-value = 0.0054 (avec plage Min–Max)",
       x = "Horizon temporel", y = "Capacité cumulée (MW)") +
  theme_perso

# --- Fichier 7 : tab_donnees_regionale (Pareto) ---
coeff_pareto <- max(t6_df$Puissance_Estimee_MWc) / 100
liste_graphiques[["07_tab_donnees_regionale_pareto"]] <- ggplot(t6_df, aes(x = Region_Gouvernorat)) +
  geom_col(aes(y = Puissance_Estimee_MWc), fill = "#3B7A57", color = "black", alpha = 0.85) +
  geom_line(aes(y = Cumul_Pct * coeff_pareto, group = 1), color = "#C0392B", linewidth = 1.2) +
  geom_point(aes(y = Cumul_Pct * coeff_pareto), color = "#C0392B", size = 3.2) +
  geom_text(aes(y = Puissance_Estimee_MWc, label = round(Puissance_Estimee_MWc, 1)), vjust = -0.5, size = 3.8, fontface = "bold") +
  scale_y_continuous(
    name = "Puissance estimée (MWc)",
    limits = c(0, 42),
    sec.axis = sec_axis(~ . / coeff_pareto, name = "Pourcentage cumulé (%)")
  ) +
  labs(title = "6a. tab_donnees_regionale : Diagramme de Pareto régional",
       subtitle = "Test du Chi² d'équirépartition : Chi² = 45.47 (p < 0.001)", x = NULL) +
  theme_perso + theme(axis.text.x = element_text(angle = 22, hjust = 1))

# --- Fichier 8 : tab_donnees_regionale (Régression) ---
liste_graphiques[["08_tab_donnees_regionale_regression"]] <- ggplot(t6_df, aes(x = Part_Puissance_Pourcentage, y = Puissance_Estimee_MWc)) +
  geom_smooth(method = "lm", color = "#2C3E50", linetype = "dashed", se = FALSE) +
  geom_point(color = "#8E44AD", size = 4) +
  geom_text(aes(label = Region_Gouvernorat), hjust = -0.1, vjust = 0.4, size = 3.5) +
  xlim(0, 35) + ylim(0, 40) +
  labs(title = "6b. tab_donnees_regionale : Relation linéaire Puissance (MWc) vs Part (%)",
       subtitle = "MWc = 1.260 × Part% (R² = 1.000, Parc total de référence ≈ 126 MWc)",
       x = "Part de la puissance nationale (%)", y = "Puissance estimée (MWc)") +
  theme_perso

# ==============================================================================
# 4. BOUCLE D'AFFICHAGE ET D'ENREGISTREMENT INDIVIDUEL (1 FICHIER PAR GRAPHIQUE)
# ==============================================================================
for (nom_fichier in names(liste_graphiques)) {
  graph <- liste_graphiques[[nom_fichier]]
  
  # 1. Afficher le graphique dans la fenêtre Plots de RStudio
  print(graph)
  
  # 2. Enregistrer en fichier PNG individuel haute résolution (300 DPI)
  chemin_png <- file.path(dossier_sortie, paste0(nom_fichier, ".png"))
  ggsave(filename = chemin_png, plot = graph, width = 9, height = 6, dpi = 300)
  
  # 3. Enregistrer également en fichier PDF individuel vectoriel
  chemin_pdf <- file.path(dossier_sortie, paste0(nom_fichier, ".pdf"))
  ggsave(filename = chemin_pdf, plot = graph, width = 9, height = 6)
  
  cat("Sauvegardé :", chemin_png, "et", chemin_pdf, "\n")
}
#---------------l'étude et l'analyse statistique de chaque table de données traités

# ==============================================================================
# 3. FONCTION D'ANALYSE STATISTIQUE DESCRIPTIVE COMPLÈTE
# ==============================================================================
analyser_serie <- function(x, nom_tableau, unite) {
  x <- na.omit(as.numeric(x))
  n <- length(x)
  moy <- mean(x)
  et  <- sd(x)
  cv  <- (et / moy) * 100
  q1  <- as.numeric(quantile(x, 0.25))
  med <- median(x)
  q3  <- as.numeric(quantile(x, 0.75))
  iqr <- IQR(x)
  
  # Coefficient d'asymétrie (Skewness)
  skew <- if (n > 2 && et > 0) sum((x - moy)^3) / (n * et^3) else NA
  
  # Test de normalité de Shapiro-Wilk (valide pour 3 <= n <= 5000)
  p_shapiro <- if (n >= 3 && n <= 5000) shapiro.test(x)$p.value else NA
  
  data.frame(
    Tableau          = nom_tableau,
    Unite            = unite,
    N                = n,
    Moyenne          = round(moy, 2),
    Ecart_Type       = round(et, 2),
    CV_Pourcent      = round(cv, 1),
    Minimum          = round(min(x), 2),
    Q1_25            = round(q1, 2),
    Mediane_Q2       = round(med, 2),
    Q3_75            = round(q3, 2),
    Maximum          = round(max(x), 2),
    IQR              = round(iqr, 2),
    Asymetrie        = round(skew, 2),
    Shapiro_p_value  = round(p_shapiro, 4),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# 4. STRUCTURATION ET ÉTUDE STATISTIQUE TABLEAU PAR TABLEAU
# ==============================================================================
# Redirige également la sortie console vers un fichier texte de rapport
sink("rapport_analyse_statistique_R.txt", split = TRUE)

cat("================================================================================\n")
cat("ÉTUDE ET ANALYSE STATISTIQUE APPROFONDIE DES 6 TABLEAUX (R / DPLYR / STATS)\n")
cat("================================================================================\n\n")

# ------------------------------------------------------------------------------
# TABLEAU 1 : df_pv_nationale.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 1 : df_pv_nationale.csv (Programmes nationaux PROSOL-Elec) ---\n")
# Extraction des capacités quantifiées dans la colonne texte (1.5 MW, 55 MWc, 63 MWc)
t1_cap <- c(1.5, 55.0, 63.0)
stat_t1 <- analyser_serie(t1_cap, "1. df_pv_nationale", "MWc")
print(stat_t1)
cat(sprintf("-> Interprétation : Asymétrie négative (%.2f) due au saut d'échelle entre la phase pilote (1.5 MWc) et le bilan 2010-2018 (55 à 63 MWc, soit x37 à x42).\n", stat_t1$Asymetrie))
cat("-> La médiane (55.0 MWc) est plus représentative que la moyenne (39.83 MWc).\n\n")

# ------------------------------------------------------------------------------
# TABLEAU 2 : df_pv.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 2 : df_pv.csv (Historique et projections photovoltaïques) ---\n")
t2_df <- data.frame(
  Annee = c(2011, 2014, 2015, 2016, 2016, 2017, 2017, 2018, 2018, 2018, 2018, 2018, 2018,
            2019, 2019, 2019, 2020, 2020, 2020, 2021, 2022, 2022, 2023, 2023, 2023,
            2024, 2025, 2025, 2025, 2026, 2030),
  Capacite_MW = c(1.5, 1.45, 10, 13, 36, 14, 45, 59, 0.315, 62, 17, 26, 70,
                  72.97, 34, 70, 26, 182, 85, 47, 126, 65, 340, 207, 95,
                  407, 130, 420, 134, 437, 2222),
  Nature = c("Cumul/Pilote", "Hors réseau", "Flux annuel", "Flux annuel", "Cumul",
             "Flux annuel", "Cumul", "Cumul", "Cumul", "Cumul", "Autorisé",
             "Flux annuel", "Appel projets", "Cumul", "Flux annuel", "Appel projets",
             "Cumul", "Cumul", "Flux annuel", "Flux annuel", "Cumul", "Flux annuel",
             "Cumul", "Cumul période", "Flux annuel", "Objectif", "Cumul",
             "Cumul", "Objectif", "Objectif", "Objectif Cumul")
)

stat_t2_global <- analyser_serie(t2_df$Capacite_MW, "2a. df_pv (Global)", "MW")
t2_flux <- t2_df %>% filter(Nature == "Flux annuel") %>% arrange(Annee)
stat_t2_flux   <- analyser_serie(t2_flux$Capacite_MW, "2b. df_pv (Flux 2015-2023)", "MW/an")
print(bind_rows(stat_t2_global, stat_t2_flux))

# Test de Kruskal-Wallis entre catégories d'indicateurs
kw_t2 <- kruskal.test(Capacite_MW ~ as.factor(Nature), data = t2_df)
cat(sprintf("\n-> Test de Kruskal-Wallis (différence entre natures d'indicateurs) : Chi² = %.2f, p-value = %.4f\n",
            kw_t2$statistic, kw_t2$p.value))

# Régression linéaire simple sur les flux annuels raccordés (2015-2023)
mod_t2 <- lm(Capacite_MW ~ Annee, data = t2_flux)
sum_t2 <- summary(mod_t2)
cat(sprintf("-> Régression linéaire (Flux annuels 2015-2023 ~ Année) : Pente = +%.2f MW/an | R² = %.3f | p-value = %.4f\n",
            coef(mod_t2)[2], sum_t2$r.squared, sum_t2$coefficients[2, 4]))
cat("-> Interprétation : Croissance annuelle hautement significative (+10.35 MW supplémentaires par an en moyenne).\n\n")

# ------------------------------------------------------------------------------
# TABLEAU 3 : df_estim_thermique.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 3 : df_estim_thermique.csv (Solaire thermique PROSOL) ---\n")
t3_df <- data.frame(
  Horizon    = c(2003, 2024, 2025, 2026, 2030, 2030, 2030, 2030, 2030, 2050),
  Surface_m2 = c(50000, 94000, 94000, 105000, 881000, 48000, 935000, 1465000, 3500000, 7215000)
)
stat_t3 <- analyser_serie(t3_df$Surface_m2, "3. df_estim_thermique", "m²")
print(stat_t3)

# Corrélation non paramétrique de Spearman (données non normales, Shapiro p < 0.001)
cor_t3 <- cor.test(t3_df$Horizon, t3_df$Surface_m2, method = "spearman", exact = FALSE)
cat(sprintf("\n-> Test de Spearman (Surface ~ Horizon) : rho = %.3f, p-value = %.4f\n",
            cor_t3$estimate, cor_t3$p.value))
cat("-> Interprétation : Non-normalité confirmée (Shapiro p < 0.01). La médiane (493 000 m²) corrige l'effet des projections 2030-2050.\n\n")

# ------------------------------------------------------------------------------
# TABLEAU 4 : df_estim_pv_nationale.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 4 : df_estim_pv_nationale.csv (Planification par régime) ---\n")
t4_df <- data.frame(
  Annee          = c(2018, 2024, 2025, 2026, 2030),
  Total_MW       = c(70, 407, 134, 437, 2091),
  Autoproduction = c(0, 57, 64, 67, 408),
  Autorisations  = c(70, 50, 70, 70, 784),
  Concessions    = c(0, 300, 0, 300, 900)
)
stat_t4 <- analyser_serie(t4_df$Total_MW, "4. df_estim_pv_nationale", "MW")
print(stat_t4)

cor_t4 <- cor.test(t4_df$Annee, t4_df$Total_MW, method = "spearman", exact = FALSE)
part_conc_2030 <- (900 / 2091) * 100
cat(sprintf("\n-> Test de Spearman (Capacité ~ Horizon) : rho = %.3f, p-value = %.4f\n",
            cor_t4$estimate, cor_t4$p.value))
cat(sprintf("-> Interprétation : Le régime des concessions porte %.1f%% du plan additionnel 2021-2030 (900 MW / 2091 MW).\n\n",
            part_conc_2030))

# ------------------------------------------------------------------------------
# TABLEAU 5 : tab_capacites.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 5 : tab_capacites.csv (Trajectoire synthétique 2018-2030) ---\n")
t5_df <- data.frame(
  Annee_Num           = c(2018, 2019, 2022, 2025.5, 2030),
  Capacite_Mediane_MW = c(62, 73, 253.5, 1185, 1855)
)
stat_t5 <- analyser_serie(t5_df$Capacite_Mediane_MW, "5. tab_capacites", "MW")
print(stat_t5)

# Régression log-linéaire (modèle exponentiel : log(Y) = a + b*t)
mod_t5  <- lm(log(Capacite_Mediane_MW) ~ Annee_Num, data = t5_df)
sum_t5  <- summary(mod_t5)
tcac_t5 <- (exp(coef(mod_t5)[2]) - 1) * 100
cat(sprintf("\n-> Modèle exponentiel log-linéaire : TCAC = +%.1f%%/an | R² = %.3f | p-value = %.4f\n",
            tcac_t5, sum_t5$r.squared, sum_t5$coefficients[2, 4]))
cat("-> Interprétation : Croissance exponentielle soutenue (+36.0%/an) traduisant la transition du BT résidentiel vers les grands parcs MT/HT.\n\n")

# ------------------------------------------------------------------------------
# TABLEAU 6 : tab_donnees_regionale.csv
# ------------------------------------------------------------------------------
cat("--- TABLEAU 6 : tab_donnees_regionale.csv (Répartition géographique BT) ---\n")
stat_t6_pct <- analyser_serie(tab_donnees_regionale$Part_Puissance_Pourcentage, "6a. tab_donnees_regionale (Part)", "%")
stat_t6_mwc <- analyser_serie(tab_donnees_regionale$Puissance_Estimee_MWc, "6b. tab_donnees_regionale (Puissance)", "MWc")
print(bind_rows(stat_t6_pct, stat_t6_mwc))

# Test du Chi² d'ajustement (hypothèse nulle : répartition uniforme entre les 7 régions)
chi2_t6 <- chisq.test(tab_donnees_regionale$Puissance_Estimee_MWc)
cat(sprintf("\n-> Test du Chi² d'équirépartition spatiale : Chi² = %.2f (ddl = %d), p-value = %.2e\n",
            chi2_t6$statistic, chi2_t6$parameter, chi2_t6$p.value))

# Régression linéaire : Puissance_Estimee_MWc ~ Part_Puissance_Pourcentage
mod_t6 <- lm(Puissance_Estimee_MWc ~ Part_Puissance_Pourcentage, data = tab_donnees_regionale)
sum_t6 <- summary(mod_t6)
cat(sprintf("-> Régression linéaire (MWc ~ Part %%) : Pente = %.4f MWc/%% | R² = %.5f | p-value = %.2e\n",
            coef(mod_t6)[2], sum_t6$r.squared, sum_t6$coefficients[2, 4]))
cat("-> Interprétation : H0 rejetée (p < 0.001). Forte concentration : Sfax (28.0%) + Grand Tunis (23.6%) = 51.6% du parc BT national (~126 MWc).\n\n")

# ==============================================================================
# 5. CONSOLIDATION ET EXPORTATION DU BILAN GLOBAL
# ==============================================================================
bilan_global <- bind_rows(
  stat_t1, stat_t2_global, stat_t2_flux, stat_t3,
  stat_t4, stat_t5, stat_t6_pct, stat_t6_mwc
)

cat("================================================================================\n")
cat("TABLEAU DE SYNTHÈSE CONSOLIDÉ DES 6 TABLEAUX\n")
cat("================================================================================\n")
print(bilan_global)

# Fermeture de l'enregistrement du rapport texte
sink()

# Sauvegarde du tableau récapitulatif en CSV
write.csv(bilan_global, "bilan_statistique_6_tableaux.csv", row.names = FALSE)
cat("\nFichiers exportés : 'rapport_analyse_statistique_R.txt' et 'bilan_statistique_6_tableaux.csv'\n")
