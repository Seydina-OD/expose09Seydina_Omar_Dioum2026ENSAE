# ==============================================================================
#  PROJET :  Thème 9  DÉTECTION DE FRAUDE DANS DES DONNÉES D'ENQUÊTE TERRAIN
#  Cours  : Traitement Statistique avec R — ISEP2 / 2025-2026
#  ENSAE Dakar — Étudiant : Seydina (GitHub : Seydina_OD)
# ==============================================================================
#
#  STRUCTURE DU SCRIPT :
#
#  SECTION 0 — Packages
#  SECTION 1 — Chargement et préparation des données
#  SECTION 2 — Exploration et statistiques descriptives
#  SECTION 3 — Visualisations exploratoires
#  SECTION 4 — Analyse des métadonnées (indicateurs 1, 3, 4, 5)
#  SECTION 5 — Détection de duplication (indicateur 7)
#  SECTION 6 — Tests statistiques (indicateurs 8, 9, 10) + correction BH
#  SECTION 7 — Score composite de suspicion
#  SECTION 8 — Impact de la fraude sur les estimations
#
# ==============================================================================


# ==============================================================================
# SECTION 0 — INSTALLATION ET CHARGEMENT DE TOUS LES PACKAGES
# ==============================================================================
# Convention : tous les packages sont déclarés ici, en tête de script.
# Cela permet à n'importe quel lecteur de savoir d'emblée quelles dépendances
# sont nécessaires, sans avoir à lire l'intégralité du code.

packages <- c(
  "dplyr",      # Manipulation des données (mutate, group_by, summarise...)
  "lubridate",  # Calculs sur les dates et heures (difftime, as.numeric...)
  "skimr",      # Résumé statistique enrichi : skim() remplace summary()
  "janitor",    # Tableaux de fréquences propres : tabyl()
  "ggplot2",    # Visualisations (densité, boxplot, lollipop, carte GPS...)
  "geosphere",  # Distance de Haversine entre coordonnées GPS
  "lsa",        # Similarité cosinus : cosine()
  "purrr",      # Programmation fonctionnelle : map_df()
  "tidyr",      # Mise en forme longue : pivot_longer()
  "car"         # Test de Levene sur l'homogénéité des variances
)

# Installation automatique des packages absents
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

# Chargement effectif dans la session
library(dplyr)
library(lubridate)
library(skimr)
library(janitor)
library(ggplot2)
library(geosphere)
library(lsa)
library(purrr)
library(tidyr)
library(car)


# ==============================================================================
# SECTION 1 — CHARGEMENT ET PRÉPARATION DES DONNÉES
# ==============================================================================

# ------------------------------------------------------------------------------
# 1.1 Chargement
# ------------------------------------------------------------------------------
# On charge le fichier .rds produit à l'Étape 0 de simulation.
#
# Pourquoi .rds plutôt que .csv ?
#   Le .rds conserve les types exacts définis lors de la simulation :
#     heure_debut / heure_fin → POSIXct  (date-heure)
#     enqueteur_id            → integer  (entier)
#   Avec un .csv, toutes les variables seraient lues comme character
#   et il faudrait les reconvertir manuellement.

enquete <- readRDS("data_enquete_simulee.rds")

# ------------------------------------------------------------------------------
# 1.2 Vérification immédiate après chargement
# ------------------------------------------------------------------------------

cat("Nombre de lignes   :", nrow(enquete), "\n")
cat("Nombre de colonnes :", ncol(enquete), "\n")
cat("\nNoms des variables :\n")
print(names(enquete))

# Inspection des types de variables (POSIXct, integer, numeric...)
glimpse(enquete)

# ------------------------------------------------------------------------------
# 1.3 Nettoyage
# ------------------------------------------------------------------------------

# fabricatr ajoute automatiquement une colonne "ID" lors de la simulation.
# On la supprime car questionnaire_id joue déjà ce rôle.
enquete <- enquete %>% select(-ID)
dim(enquete)  # → 4800 lignes × 14 colonnes

# ------------------------------------------------------------------------------
# 1.4 Calcul de la durée des interviews
# ------------------------------------------------------------------------------
# Dans une vraie enquête SurveyCTO, l'analyste calcule lui-même la durée
# à partir des horodatages enregistrés automatiquement par la tablette.
# difftime() calcule la différence entre deux dates en minutes.
# as.numeric() convertit le résultat difftime en nombre simple.

enquete <- enquete %>%
  mutate(duree_minutes = as.numeric(difftime(heure_fin, heure_debut, units = "mins")))

summary(enquete$duree_minutes)

# ------------------------------------------------------------------------------
# 1.5 Contrôles qualité de base
# ------------------------------------------------------------------------------

# Valeurs manquantes : aucune ne doit apparaître dans une base simulée propre
colSums(is.na(enquete))

# Doublons sur l'identifiant questionnaire
# Un doublon peut lui-même être un signal de fraude (Type 2 — copie)
sum(duplicated(enquete$questionnaire_id))

# ------------------------------------------------------------------------------
# 1.6 Sauvegarde de la base enrichie
# ------------------------------------------------------------------------------
# On sauvegarde sous un nouveau nom pour ne pas écraser les données brutes.

saveRDS(enquete, "data_enquete_v1.rds")


# ==============================================================================
# SECTION 2 — EXPLORATION ET STATISTIQUES DESCRIPTIVES
# ==============================================================================

# ------------------------------------------------------------------------------
# 2.1 Résumé global
# ------------------------------------------------------------------------------
# skim() produit un résumé complet : n, NA, min, max, moyenne, percentiles,
# histogramme inline. Il remplace avantageusement les summarise() variable par variable.
# Points clés à noter :
#   revenu_mensuel min → peut être négatif (queue de loi normale — bug simulation)
#   fraude_reelle mean → 0.0625 = 6.25% ✅

skim(enquete)

# ------------------------------------------------------------------------------
# 2.2 Variable type (pour les visualisations)
# ------------------------------------------------------------------------------
# On crée une variable lisible "Fraudeur" / "Honnête" à partir de fraude_reelle.
# Utilisée uniquement pour colorer les graphiques — jamais dans la détection.

enquete <- enquete %>%
  mutate(type = ifelse(fraude_reelle == 1, "Fraudeur", "Honnête"))

# ------------------------------------------------------------------------------
# 2.3 Durée des interviews par enquêteur
# ------------------------------------------------------------------------------
# Signal le plus discriminant : fraudeurs ~8 min vs honnêtes ~45 min.
# On trie par durée moyenne croissante → suspects apparaissent en tête.

duree_par_enqueteur <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    n         = n(),
    moy_duree = round(mean(duree_minutes), 1),
    sd_duree  = round(sd(duree_minutes), 1),
    min_duree = round(min(duree_minutes), 1),
    max_duree = round(max(duree_minutes), 1)
  ) %>%
  arrange(moy_duree)

print(duree_par_enqueteur)

# ------------------------------------------------------------------------------
# 2.4 Taux de "Ne Sait Pas" (NSP) par enquêteur
# ------------------------------------------------------------------------------
# Un fraudeur qui fabrique les réponses ne note presque jamais de NSP.
# pct_zero : proportion de questionnaires avec 0 NSP — très élevée chez les fraudeurs.

nsp_par_enqueteur <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    moy_nsp  = round(mean(nsp_count), 2),
    sd_nsp   = round(sd(nsp_count), 2),
    pct_zero = round(mean(nsp_count == 0) * 100, 1)
  ) %>%
  arrange(moy_nsp)

print(nsp_par_enqueteur)

# ------------------------------------------------------------------------------
# 2.5 Variance du revenu par enquêteur
# ------------------------------------------------------------------------------
# Un fraudeur copie un modèle mémorisé → revenus quasi identiques → σ ≈ 500 FCFA.
# Un honnête collecte de vraies données → σ ≈ 60 000 FCFA.

revenu_par_enqueteur <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    moy_revenu = round(mean(revenu_mensuel)),
    sd_revenu  = round(sd(revenu_mensuel))
  ) %>%
  arrange(sd_revenu)

print(revenu_par_enqueteur)

# ------------------------------------------------------------------------------
# 2.6 Dispersion GPS par enquêteur
# ------------------------------------------------------------------------------
# Un fraudeur ne se déplace pas → points GPS quasi fixes → sd très faible.
# Un honnête couvre plusieurs km → sd de latitude et longitude élevés.

gps_par_enqueteur <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    sd_latitude  = round(sd(latitude), 4),
    sd_longitude = round(sd(longitude), 4)
  ) %>%
  arrange(sd_latitude)

print(gps_par_enqueteur)


# ==============================================================================
# SECTION 3 — VISUALISATIONS EXPLORATOIRES
# ==============================================================================

# ------------------------------------------------------------------------------
# 3.1 Histogramme global des durées
# ------------------------------------------------------------------------------

ggplot(enquete, aes(x = duree_minutes)) +
  geom_histogram(binwidth = 5, fill = "steelblue", color = "white") +
  labs(
    title    = "Distribution des durées d'interview",
    subtitle = "Toute la base — 4 800 questionnaires",
    x        = "Durée (minutes)",
    y        = "Nombre de questionnaires"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 3.2 Courbe de densité des durées
# ------------------------------------------------------------------------------
# Préférée à l'histogramme : le pic fraudeurs (~8 min) serait noyé
# avec binwidth = 5. La densité le rend parfaitement visible.

ggplot(enquete, aes(x = duree_minutes)) +
  geom_density(fill = "steelblue", alpha = 0.6) +
  geom_vline(xintercept = 8,  color = "red",
             linetype = "dashed", linewidth = 0.8) +
  geom_vline(xintercept = 45, color = "darkgreen",
             linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = 8,  y = 0.02, label = "Fraudeurs\n~8 min",
           color = "red", hjust = -0.1) +
  annotate("text", x = 45, y = 0.02, label = "Honnêtes\n~45 min",
           color = "darkgreen", hjust = -0.1) +
  labs(
    title    = "Distribution des durées d'interview",
    subtitle = "Toute la base — 4 800 questionnaires",
    x        = "Durée (minutes)",
    y        = "Densité"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 3.3 Boxplot des durées par enquêteur
# ------------------------------------------------------------------------------
# On réordonne les enquêteurs par durée médiane croissante
# → fraudeurs automatiquement à gauche en rouge.

enquete <- enquete %>%
  mutate(enqueteur_id = reorder(as.factor(enqueteur_id),
                                duree_minutes,
                                FUN = median))

ggplot(enquete, aes(x = enqueteur_id, y = duree_minutes, fill = type)) +
  geom_boxplot(outlier.shape = 16, outlier.size = 0.8) +
  scale_fill_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "steelblue")) +
  labs(
    title    = "Durée des interviews par enquêteur",
    subtitle = "Classement par durée médiane croissante",
    x        = "Identifiant enquêteur",
    y        = "Durée (minutes)",
    fill     = "Type"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ------------------------------------------------------------------------------
# 3.4 Carte GPS — vue globale par zone
# ------------------------------------------------------------------------------
# Les fraudeurs forment une tache rouge minuscule dans chaque zone
# (GPS quasi fixe) facilement repérable sur la carte.

ggplot(enquete, aes(x = longitude, y = latitude, color = type)) +
  geom_point(alpha = 0.3, size = 0.8) +
  scale_color_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "steelblue")) +
  facet_wrap(~ zone, scales = "free") +
  labs(
    title    = "Points de collecte GPS par zone",
    subtitle = "Dispersion des enquêteurs sur le terrain",
    x        = "Longitude",
    y        = "Latitude",
    color    = "Type"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 3.5 Carte GPS — zoom sur les fraudeurs
# ------------------------------------------------------------------------------

enquete %>%
  filter(fraude_reelle == 1) %>%
  ggplot(aes(x = longitude, y = latitude, color = as.factor(enqueteur_id))) +
  geom_point(alpha = 0.6, size = 1.5) +
  facet_wrap(~ zone, scales = "free") +
  labs(
    title    = "GPS des enquêteurs fraudeurs uniquement",
    subtitle = "Zoom sur les points de collecte suspects",
    x        = "Longitude",
    y        = "Latitude",
    color    = "Enquêteur"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 3.6 NSP moyen par enquêteur
# ------------------------------------------------------------------------------

nsp_graph <- enquete %>%
  group_by(enqueteur_id, type) %>%
  summarise(moy_nsp = round(mean(nsp_count), 2), .groups = "drop") %>%
  arrange(moy_nsp)

ggplot(nsp_graph, aes(x = reorder(enqueteur_id, moy_nsp),
                      y = moy_nsp, fill = type)) +
  geom_col() +
  scale_fill_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "steelblue")) +
  coord_flip() +
  labs(
    title    = "Taux moyen de 'Ne Sait Pas' par enquêteur",
    subtitle = "Classement croissant — les fraudeurs attendus en bas",
    x        = "Enquêteur",
    y        = "Nombre moyen de NSP",
    fill     = "Type"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 3.7 Variance du revenu par enquêteur (échelle logarithmique)
# ------------------------------------------------------------------------------
# L'écart fraudeurs (~500) vs honnêtes (~60 000) est trop grand pour
# une échelle linéaire. L'échelle log rend les deux groupes visibles.

revenu_graph <- enquete %>%
  group_by(enqueteur_id, type) %>%
  summarise(sd_revenu = round(sd(revenu_mensuel)), .groups = "drop") %>%
  arrange(sd_revenu)

ggplot(revenu_graph, aes(x = reorder(enqueteur_id, sd_revenu),
                         y = sd_revenu, fill = type)) +
  geom_col() +
  scale_fill_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "steelblue")) +
  coord_flip() +
  scale_y_log10() +
  labs(
    title    = "Dispersion du revenu mensuel par enquêteur",
    subtitle = "Échelle logarithmique — classement croissant",
    x        = "Enquêteur",
    y        = "Écart-type du revenu (log)",
    fill     = "Type"
  ) +
  theme_minimal()


# ==============================================================================
# SECTION 4 — ANALYSE DES MÉTADONNÉES (INDICATEURS 1, 3, 4, 5)
# ==============================================================================
# Les métadonnées sont enregistrées automatiquement par la tablette.
# L'enquêteur ne peut pas les falsifier facilement → source très fiable.

# ------------------------------------------------------------------------------
# INDICATEUR 1 — Z-score de la durée moyenne par enquêteur
# ------------------------------------------------------------------------------
# Le z-score situe chaque enquêteur par rapport à l'ensemble du groupe.
# z = (moy_i - mean(moy)) / sd(moy)
# Un z < -2 signifie que la durée est anormalement courte (probabilité < 2.5%).

duree_enq <- enquete %>%
  group_by(enqueteur_id, type) %>%
  summarise(
    moy_duree = mean(duree_minutes),
    sd_duree  = sd(duree_minutes),
    .groups   = "drop"
  ) %>%
  mutate(z_duree = (moy_duree - mean(moy_duree)) / sd(moy_duree))

# ------------------------------------------------------------------------------
# INDICATEUR 3 — Proportion d'interviews courtes (< 15 min)
# ------------------------------------------------------------------------------
# En dessous de 15 min, aucune interview sérieuse n'est possible.
# Seuil inspiré des recommandations IPA (Innovations for Poverty Action).

prop_courtes <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    prop_courtes = mean(duree_minutes < 15),
    .groups      = "drop"
  )

# Fusion des indicateurs de durée
indicateurs_duree <- duree_enq %>%
  left_join(prop_courtes, by = "enqueteur_id") %>%
  arrange(z_duree)

print(indicateurs_duree, n = 32)

# Visualisation — lollipop des z-scores
ggplot(indicateurs_duree,
       aes(x = reorder(enqueteur_id, z_duree), y = z_duree, color = type)) +
  geom_segment(aes(xend = reorder(enqueteur_id, z_duree), yend = 0),
               linewidth = 0.5) +
  geom_point(size = 3) +
  geom_hline(yintercept = -2, linetype = "dashed", color = "gray40") +
  annotate("text", x = 2, y = -1.8,
           label = "Seuil de suspicion (z = -2)",
           color = "gray40", size = 3) +
  scale_color_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "steelblue")) +
  coord_flip() +
  labs(
    title = "Z-score des durées moyennes par enquêteur",
    x     = "Enquêteur",
    y     = "Z-score",
    color = "Type"
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 7))

# ------------------------------------------------------------------------------
# INDICATEUR 4 — Dispersion GPS (écart-type combiné D_i)
# ------------------------------------------------------------------------------
# D_i = sqrt(sd_lat² + sd_lon²)
# Combine les écarts-types de latitude et longitude en une mesure unique.
# D_i faible → l'enquêteur ne s'est pas déplacé → suspect.

gps_dispersion <- enquete %>%
  group_by(enqueteur_id, type) %>%
  summarise(
    sd_lat  = sd(latitude),
    sd_lon  = sd(longitude),
    D_i     = sqrt(sd_lat^2 + sd_lon^2),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# INDICATEUR 5 — Distance maximale entre deux points GPS (Haversine)
# ------------------------------------------------------------------------------
# On cherche les deux points les plus éloignés pour chaque enquêteur.
# La formule de Haversine tient compte de la courbure de la Terre.
# Un honnête couvre plusieurs km → grande distance maximale.
# Un fraudeur reste fixe → distance maximale quasi nulle.

distance_max_haversine <- function(lat, lon) {
  coords <- cbind(lon, lat)           # longitude EN PREMIER pour geosphere
  mat    <- distm(coords, fun = distHaversine)
  return(max(mat) / 1000)             # mètres → km
}

gps_distance_max <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    dist_max_km = distance_max_haversine(latitude, longitude),
    .groups     = "drop"
  )

# Fusion des indicateurs GPS
indicateurs_gps <- gps_dispersion %>%
  left_join(gps_distance_max, by = "enqueteur_id") %>%
  arrange(D_i)

print(indicateurs_gps, n = 32)

# Tableau de synthèse des indicateurs de l'étape 4
indicateurs_etape2 <- indicateurs_duree %>%
  select(enqueteur_id, type, z_duree, prop_courtes) %>%
  left_join(
    indicateurs_gps %>% select(enqueteur_id, D_i, dist_max_km),
    by = "enqueteur_id"
  ) %>%
  arrange(z_duree)

print(indicateurs_etape2, n = 32)


# ==============================================================================
# SECTION 5 — DÉTECTION DE DUPLICATION PAR SIMILARITÉ COSINUS (INDICATEUR 7)
# ==============================================================================
# Principe : un fraudeur qui copie un modèle mémorisé produit des questionnaires
# très similaires entre eux. La similarité cosinus mesure l'angle entre
# deux vecteurs de réponses — proche de 1 = réponses quasi identiques.

# ------------------------------------------------------------------------------
# 5.1 Préparation des données
# ------------------------------------------------------------------------------
# On encode niveau_edu_chef en numérique (0-3) car cosine() ne traite pas le texte.
# On standardise toutes les variables avec scale() : (x - mean) / sd
# → chaque variable a moyenne 0 et écart-type 1
# → elles contribuent toutes de manière égale au calcul de similarité.

enquete <- enquete %>%
  mutate(
    edu_num = case_when(
      niveau_edu_chef == "Aucun"      ~ 0,
      niveau_edu_chef == "Primaire"   ~ 1,
      niveau_edu_chef == "Secondaire" ~ 2,
      niveau_edu_chef == "Superieur"  ~ 3
    )
  )

vars_reponse <- enquete %>%
  select(questionnaire_id, enqueteur_id, type,
         taille_menage, acces_eau, acces_electricite,
         revenu_mensuel, edu_num, nsp_count) %>%
  mutate(across(c(taille_menage, acces_eau, acces_electricite,
                  revenu_mensuel, edu_num, nsp_count),
                scale))

cat("Dimensions :", nrow(vars_reponse), "×", ncol(vars_reponse), "\n")
cat("Moyennes après standardisation :\n")
vars_reponse %>%
  summarise(across(c(taille_menage, revenu_mensuel), mean)) %>%
  print()

# ------------------------------------------------------------------------------
# 5.2 Calcul de la similarité cosinus moyenne intra-enquêteur
# ------------------------------------------------------------------------------
# Pour chaque enquêteur :
#   1. On extrait sa matrice de réponses (n_questionnaires × 6 variables)
#   2. cosine(t(mat)) calcule toutes les paires de similarité → matrice n×n
#   3. On prend la moyenne du triangle supérieur (paires uniques, sans diagonale)

calculer_similarite <- function(id_enqueteur) {
  idx <- which(vars_reponse$enqueteur_id == id_enqueteur)
  if (length(idx) < 2) {
    return(tibble(enqueteur_id = id_enqueteur, similarite_moyenne = NA_real_))
  }
  mat         <- vars_reponse[idx, ] %>%
    select(taille_menage, acces_eau, acces_electricite,
           revenu_mensuel, edu_num, nsp_count) %>%
    as.matrix()
  mat_cos     <- cosine(t(mat))
  sim_moyenne <- mean(mat_cos[upper.tri(mat_cos)], na.rm = TRUE)
  return(tibble(enqueteur_id = id_enqueteur, similarite_moyenne = sim_moyenne))
}

similarite_enqueteurs <- map_df(unique(vars_reponse$enqueteur_id), calculer_similarite)

similarite_enqueteurs <- similarite_enqueteurs %>%
  left_join(enquete %>% select(enqueteur_id, type) %>% distinct(),
            by = "enqueteur_id") %>%
  arrange(desc(similarite_moyenne))

cat("\n========== INDICATEUR 7 : SIMILARITÉ COSINUS MOYENNE ==========\n")
cat("(Plus c'est proche de 1, plus les réponses sont dupliquées)\n\n")
print(similarite_enqueteurs, n = 32)

cat("\n----- TOP 5 DES SUSPECTS (DUPLICATION) -----\n")
similarite_enqueteurs %>% head(5) %>% print()

# Visualisation — lollipop de la similarité cosinus
ggplot(similarite_enqueteurs,
       aes(x = reorder(factor(enqueteur_id), similarite_moyenne),
           y = similarite_moyenne)) +
  geom_segment(aes(xend = reorder(factor(enqueteur_id), similarite_moyenne),
                   yend = 0), color = "grey60") +
  geom_point(aes(color = type), size = 3.5) +
  geom_hline(yintercept = 0.1, linetype = "dashed",
             color = "red", linewidth = 0.8) +
  annotate("text", x = 5, y = 0.15,
           label = "Seuil de détection (0.1)",
           color = "red", size = 3.5, hjust = 0) +
  scale_color_manual(values = c("Fraudeur" = "red", "Honnête" = "steelblue"),
                     name = "Type réel") +
  labs(
    title    = "Similarité cosinus moyenne intra-enquêteur",
    subtitle = "Indicateur 7 — Détection de duplication des réponses",
    x        = "Enquêteur ID",
    y        = "Similarité cosinus moyenne",
    caption  = paste0(
      "Fraudeurs : ",
      round(similarite_enqueteurs$similarite_moyenne[similarite_enqueteurs$type == "Fraudeur"][1], 3),
      " et ",
      round(similarite_enqueteurs$similarite_moyenne[similarite_enqueteurs$type == "Fraudeur"][2], 3),
      " | Honnêtes max : ",
      round(max(similarite_enqueteurs$similarite_moyenne[similarite_enqueteurs$type == "Honnête"]), 4)
    )
  ) +
  coord_flip() +
  theme_minimal() +
  theme(
    plot.title      = element_text(face = "bold", size = 14),
    plot.subtitle   = element_text(size = 11, color = "grey40"),
    legend.position = "bottom"
  )


# ==============================================================================
# SECTION 6 — TESTS STATISTIQUES (INDICATEURS 8, 9, 10) + CORRECTION BH
# ==============================================================================
# Les tests confirment statistiquement les signaux visuels observés.
# On applique la correction de Benjamini-Hochberg (BH) pour contrôler
# le taux de faux positifs lors de tests multiples (32 enquêteurs × 3 tests).

# ------------------------------------------------------------------------------
# INDICATEUR 8 — Test de Wilcoxon sur les durées
# ------------------------------------------------------------------------------
# Question : les durées de l'enquêteur i sont-elles significativement
# inférieures à celles des autres ?
# Wilcoxon est non-paramétrique → pas besoin d'hypothèse de normalité.
# Test unilatéral "less" : on cherche une durée anormalement courte.

wilcoxon_enqueteurs <- enquete %>%
  select(enqueteur_id, duree_minutes, type) %>%
  group_by(enqueteur_id) %>%
  summarise(
    n_questionnaires = n(),
    durees_test      = list(duree_minutes),
    .groups          = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    durees_autres   = list(enquete$duree_minutes[enquete$enqueteur_id != enqueteur_id]),
    test_wilcox     = list(wilcox.test(
      x           = durees_test,
      y           = durees_autres,
      alternative = "less",
      exact       = FALSE
    )),
    p_valeur_wilcox = test_wilcox$p.value,
    stat_wilcox     = test_wilcox$statistic
  ) %>%
  ungroup() %>%
  select(enqueteur_id, n_questionnaires, p_valeur_wilcox) %>%
  left_join(enquete %>% select(enqueteur_id, type) %>% distinct(),
            by = "enqueteur_id") %>%
  arrange(p_valeur_wilcox)

cat("\n========== INDICATEUR 8 : P-VALEUR WILCOXON ==========\n")
cat("(Plus la p-valeur est petite, plus l'enquêteur est anormalement rapide)\n\n")
print(wilcoxon_enqueteurs, n = 32)

cat("\n----- TOP 5 SUSPECTS (WILCOXON) -----\n")
wilcoxon_enqueteurs %>% head(5) %>% print()

# ------------------------------------------------------------------------------
# INDICATEUR 9 — Test de Levene sur la variance du revenu
# ------------------------------------------------------------------------------
# Question : la variance du revenu de l'enquêteur i est-elle anormalement
# différente de celle du reste ?
# center = median : version robuste de Levene (Brown-Forsythe),
# recommandée pour les distributions asymétriques comme le revenu.

levene_enqueteurs <- map_df(unique(enquete$enqueteur_id), function(id) {
  temp  <- enquete %>%
    mutate(groupe_test = ifelse(enqueteur_id == id, "Enqueteur", "Autres"))
  test  <- leveneTest(revenu_mensuel ~ groupe_test, data = temp, center = median)
  p_val <- test$`Pr(>F)`[1]
  return(tibble(enqueteur_id = id, p_valeur_levene = p_val))
}) %>%
  left_join(enquete %>% select(enqueteur_id, type) %>% distinct(),
            by = "enqueteur_id") %>%
  arrange(p_valeur_levene)

cat("\n========== INDICATEUR 9 : P-VALEUR LEVENE (REVENU) ==========\n")
cat("(Plus la p-valeur est petite, plus la variance du revenu est anormale)\n\n")
print(levene_enqueteurs, n = 32)

cat("\n----- TOP 5 SUSPECTS (LEVENE) -----\n")
levene_enqueteurs %>% head(5) %>% print()

# ------------------------------------------------------------------------------
# INDICATEUR 10 — Test Binomial sur le taux de NSP
# ------------------------------------------------------------------------------
# Question : le nombre de "Ne Sait Pas" de l'enquêteur i est-il anormalement
# bas par rapport à ce qu'on attendrait d'un enquêteur honnête ?
# Probabilité de référence : taux moyen de NSP chez les honnêtes.
# Test unilatéral "less" : suspect si moins de NSP que prévu.

p_nsp_reference <- enquete %>%
  filter(type == "Honnête") %>%
  summarise(p = mean(nsp_count) / 10) %>%
  pull(p)

cat("Probabilité de référence NSP (honnêtes) :", round(p_nsp_reference, 4), "\n")

binomial_enqueteurs <- enquete %>%
  group_by(enqueteur_id) %>%
  summarise(
    n_questionnaires = n(),
    total_questions  = n() * 10,
    total_nsp        = sum(nsp_count),
    p_nsp_observe    = total_nsp / total_questions,
    .groups          = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    test_binom        = list(binom.test(
      x           = total_nsp,
      n           = total_questions,
      p           = p_nsp_reference,
      alternative = "less"
    )),
    p_valeur_binomial = test_binom$p.value
  ) %>%
  ungroup() %>%
  select(enqueteur_id, total_questions, total_nsp,
         p_nsp_observe, p_valeur_binomial) %>%
  left_join(enquete %>% select(enqueteur_id, type) %>% distinct(),
            by = "enqueteur_id") %>%
  arrange(p_valeur_binomial)

cat("\n========== INDICATEUR 10 : P-VALEUR BINOMIAL (NSP) ==========\n")
cat("(Plus la p-valeur est petite, moins l'enquêteur a noté de 'Ne sait pas')\n\n")
print(binomial_enqueteurs, n = 32)

cat("\n----- TOP 5 SUSPECTS (BINOMIAL NSP) -----\n")
binomial_enqueteurs %>% head(5) %>% print()

# ------------------------------------------------------------------------------
# Correction de Benjamini-Hochberg (BH)
# ------------------------------------------------------------------------------
# Sans correction, sur 32 tests à α = 0.05, on s'attend à ~1.6 faux positifs
# par hasard. BH contrôle le taux de faux positifs parmi les détectés (FDR).
# On applique BH séparément sur chaque famille de tests (3 familles indépendantes).

p_valeurs_combinees <- wilcoxon_enqueteurs %>%
  select(enqueteur_id, type, p_valeur_wilcox) %>%
  left_join(levene_enqueteurs %>% select(enqueteur_id, p_valeur_levene),
            by = "enqueteur_id") %>%
  left_join(binomial_enqueteurs %>% select(enqueteur_id, p_valeur_binomial),
            by = "enqueteur_id") %>%
  mutate(
    p_ajustee_wilcox   = p.adjust(p_valeur_wilcox,   method = "BH"),
    p_ajustee_levene   = p.adjust(p_valeur_levene,   method = "BH"),
    p_ajustee_binomial = p.adjust(p_valeur_binomial, method = "BH")
  ) %>%
  mutate(
    signal_wilcox   = p_ajustee_wilcox   < 0.05,
    signal_levene   = p_ajustee_levene   < 0.05,
    signal_binomial = p_ajustee_binomial < 0.05,
    nb_signaux      = signal_wilcox + signal_levene + signal_binomial
  ) %>%
  arrange(desc(nb_signaux), p_ajustee_wilcox)

cat("\n========== P-VALEURS AJUSTÉES (BENJAMINI-HOCHBERG) ==========\n")
cat("Seuil de significativité après correction : 0.05\n\n")
print(p_valeurs_combinees, n = 32)

cat("\n----- RÉSUMÉ DES SIGNAUX PAR ENQUÊTEUR -----\n")
p_valeurs_combinees %>%
  filter(nb_signaux > 0) %>%
  select(enqueteur_id, type, nb_signaux,
         signal_wilcox, signal_levene, signal_binomial) %>%
  print()


# ==============================================================================
# SECTION 7 — SCORE COMPOSITE DE SUSPICION (8 INDICATEURS)
# ==============================================================================
# Le score agrège les 8 indicateurs en une note unique entre 0 et 1.
# Pipeline : inversion → normalisation min-max → moyenne pondérée → seuil.
#
# Indicateurs retenus :
#   n1  : z_duree        (durée, signal fort)
#   n3  : prop_courtes   (durée, signal direct)
#   n4  : D_i            (GPS, dispersion)
#   n5  : dist_max_km    (GPS, distance Haversine)
#   n7  : similarite     (cosinus, duplication)
#   n8  : p Wilcoxon     (test durée)
#   n9  : p Levene       (test revenu)
#   n10 : p Binomial     (test NSP)

# ------------------------------------------------------------------------------
# 7.1 Fonction de normalisation min-max
# ------------------------------------------------------------------------------
# Transforme n'importe quelle variable en valeur ∈ [0, 1].
# Valeur minimale → 0 (le moins suspect), maximale → 1 (le plus suspect).

normaliser_minmax <- function(x) {
  if (max(x, na.rm = TRUE) == min(x, na.rm = TRUE)) return(rep(0, length(x)))
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

# ------------------------------------------------------------------------------
# 7.2 Rassemblement des 8 indicateurs
# ------------------------------------------------------------------------------

score_brut <- indicateurs_duree %>%
  select(enqueteur_id, type, z_duree, prop_courtes) %>%
  left_join(indicateurs_gps %>% select(enqueteur_id, D_i, dist_max_km),
            by = "enqueteur_id") %>%
  left_join(similarite_enqueteurs %>% select(enqueteur_id, similarite_moyenne),
            by = "enqueteur_id") %>%
  left_join(p_valeurs_combinees %>% select(enqueteur_id, p_ajustee_wilcox,
                                           p_ajustee_levene, p_ajustee_binomial),
            by = "enqueteur_id") %>%
  left_join(
    enquete %>%
      select(enqueteur_id, fraude_reelle) %>%
      group_by(enqueteur_id) %>%
      summarise(fraude_reelle = max(fraude_reelle), .groups = "drop"),
    by = "enqueteur_id"
  )

cat("Dimensions :", nrow(score_brut), "×", ncol(score_brut), "\n")
cat("NA :", sum(is.na(score_brut)), "\n")

# ------------------------------------------------------------------------------
# 7.3 Inversion — grand = suspect dans tous les cas
# ------------------------------------------------------------------------------
# Certains indicateurs signalent la fraude par une petite valeur.
# On les multiplie par -1 → la règle devient universelle : grand = suspect.

score_oriente <- score_brut %>%
  mutate(
    ind1  = -z_duree,            # z très négatif → suspect
    ind3  =  prop_courtes,       # % élevé → suspect (déjà dans le bon sens)
    ind4  = -D_i,                # dispersion faible → suspect
    ind5  = -dist_max_km,        # distance faible → suspect
    ind7  =  similarite_moyenne, # similarité élevée → suspect (déjà dans le bon sens)
    ind8  = -p_ajustee_wilcox,   # p faible → suspect
    ind9  = -p_ajustee_levene,   # p faible → suspect
    ind10 = -p_ajustee_binomial  # p faible → suspect
  )

# ------------------------------------------------------------------------------
# 7.4 Normalisation min-max
# ------------------------------------------------------------------------------

score_normalise <- score_oriente %>%
  mutate(
    n1  = normaliser_minmax(ind1),
    n3  = normaliser_minmax(ind3),
    n4  = normaliser_minmax(ind4),
    n5  = normaliser_minmax(ind5),
    n7  = normaliser_minmax(ind7),
    n8  = normaliser_minmax(ind8),
    n9  = normaliser_minmax(ind9),
    n10 = normaliser_minmax(ind10)
  )

cat("\nMin/Max des indicateurs normalisés (tous doivent être entre 0 et 1) :\n")
score_normalise %>%
  select(n1, n3, n4, n5, n7, n8, n9, n10) %>%
  summarise(across(everything(), list(min = min, max = max))) %>%
  print()

# ------------------------------------------------------------------------------
# 7.5 Moyenne pondérée → score final
# ------------------------------------------------------------------------------
# Justification des poids :
#   n1, n3 (durée)  : signal le plus fort et le plus direct     → poids 2
#   n7 (cosinus)    : signal fort et indépendant des autres     → poids 2
#   n4, n5 (GPS)    : fort mais peut bugger (panne tablette)    → poids 1.5
#   n9 (Levene)     : signal indépendant (revenu)               → poids 1.5
#   n10 (Binomial)  : signal indépendant (NSP)                  → poids 1.5
#   n8 (Wilcoxon)   : redondant avec n1 (même variable durée)   → poids 1
#
# Somme des poids = 2+2+1.5+1.5+2+1+1.5+1.5 = 13

poids <- c(n1=2, n3=2, n4=1.5, n5=1.5, n7=2, n8=1, n9=1.5, n10=1.5)
somme_poids <- sum(poids)  # = 13

score_final <- score_normalise %>%
  mutate(
    score_composite = (
      poids["n1"]  * n1  +
        poids["n3"]  * n3  +
        poids["n4"]  * n4  +
        poids["n5"]  * n5  +
        poids["n7"]  * n7  +
        poids["n8"]  * n8  +
        poids["n9"]  * n9  +
        poids["n10"] * n10
    ) / somme_poids,
    # Seuil 0.7 : un enquêteur doit être suspect sur plusieurs dimensions
    # simultanément pour être signalé — cohérent avec l'impératif éthique
    suspect = score_composite > 0.7
  ) %>%
  select(enqueteur_id, type, fraude_reelle,
         score_composite, suspect,
         n1, n3, n4, n5, n7, n8, n9, n10) %>%
  arrange(desc(score_composite))

cat("\n========== SCORES COMPOSITES FINAUX ==========\n")
print(score_final %>% select(enqueteur_id, type, score_composite, suspect), n = 32)

# ------------------------------------------------------------------------------
# 7.6 Évaluation des performances
# ------------------------------------------------------------------------------
# Matrice de confusion : VP (vrai positif), FP (faux positif),
#                        FN (faux négatif), VN (vrai négatif)

confusion <- score_final %>%
  mutate(
    VP = suspect == TRUE  & fraude_reelle == 1,
    FP = suspect == TRUE  & fraude_reelle == 0,
    FN = suspect == FALSE & fraude_reelle == 1,
    VN = suspect == FALSE & fraude_reelle == 0
  ) %>%
  summarise(VP = sum(VP), FP = sum(FP), FN = sum(FN), VN = sum(VN))

VP <- confusion$VP ; FP <- confusion$FP
FN <- confusion$FN ; VN <- confusion$VN

sensibilite <- VP / (VP + FN)
precision   <- VP / (VP + FP)
specificite <- VN / (VN + FP)
f1_score    <- 2 * precision * sensibilite / (precision + sensibilite)

cat("\n========== MATRICE DE CONFUSION ==========\n")
cat(sprintf("  VP : %d  |  FP : %d\n", VP, FP))
cat(sprintf("  FN : %d  |  VN : %d\n", FN, VN))
cat("\n========== MÉTRIQUES ==========\n")
cat(sprintf("  Sensibilité : %.1f%%\n", sensibilite * 100))
cat(sprintf("  Précision   : %.1f%%\n", precision   * 100))
cat(sprintf("  Spécificité : %.1f%%\n", specificite * 100))
cat(sprintf("  F1-score    : %.3f\n",   f1_score))

# ------------------------------------------------------------------------------
# 7.7 Visualisation — lollipop du score composite
# ------------------------------------------------------------------------------

p_score <- score_final %>%
  mutate(enqueteur_id = factor(enqueteur_id)) %>%
  ggplot(aes(x = reorder(enqueteur_id, score_composite),
             y = score_composite, color = type)) +
  geom_segment(aes(xend = reorder(enqueteur_id, score_composite), yend = 0),
               linewidth = 0.7) +
  geom_point(size = 3.5) +
  geom_hline(yintercept = 0.7, linetype = "dashed",
             color = "black", linewidth = 0.8) +
  annotate("text", x = 3, y = 0.73, label = "Seuil = 0.7", size = 3.5) +
  scale_color_manual(values = c("Fraudeur" = "#e74c3c", "Honnête" = "#2ecc71")) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title    = "Score composite de suspicion par enquêteur",
    subtitle = "8 indicateurs normalisés — seuil de suspicion = 0.7",
    x        = "Enquêteur",
    y        = "Score de suspicion (0 à 1)",
    color    = "Profil"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(size = 7))

print(p_score)


# ==============================================================================
# SECTION 8 — IMPACT DE LA FRAUDE SUR LES ESTIMATIONS
# ==============================================================================
# On compare deux scénarios :
#   E1 : analyste sans détection → travaille sur les 4 800 questionnaires
#   E2 : notre système → on retire les suspects → 4 500 questionnaires
#
# La différence E1 - E2 mesure le biais introduit par la fraude non détectée.
# Note méthodologique : E2 = vérité terrain dans notre cas car F1 = 100%,
# conséquence de la simulation caricaturale des fraudeurs.
# Dans un projet réel, les fraudeurs étant plus subtils, E2 et la vérité
# terrain différeraient légèrement.

# ------------------------------------------------------------------------------
# 8.1 Construction des deux échantillons
# ------------------------------------------------------------------------------

echantillon_E1 <- enquete  # tous les questionnaires (4800)

enqueteurs_suspects <- score_final %>%
  filter(suspect == TRUE) %>%
  pull(enqueteur_id)

cat("Enquêteurs retirés :", enqueteurs_suspects, "\n")

echantillon_E2 <- enquete %>%
  filter(!enqueteur_id %in% enqueteurs_suspects)

cat("\nTaille E1 (sans détection) :", nrow(echantillon_E1), "questionnaires\n")
cat("Taille E2 (avec détection) :", nrow(echantillon_E2), "questionnaires\n")
cat("Questionnaires retirés     :", nrow(echantillon_E1) - nrow(echantillon_E2), "\n")

# ------------------------------------------------------------------------------
# 8.2 Calcul des estimations
# ------------------------------------------------------------------------------

calculer_estimations <- function(data, label) {
  data %>%
    summarise(
      revenu_moyen          = mean(revenu_mensuel),
      taux_acces_eau        = mean(acces_eau)         * 100,
      taux_acces_elec       = mean(acces_electricite) * 100,
      taille_menage_moyenne = mean(taille_menage)
    ) %>%
    mutate(scenario = label)
}

estimations_E1 <- calculer_estimations(echantillon_E1, "E1 — Sans détection (4800 Q)")
estimations_E2 <- calculer_estimations(echantillon_E2, "E2 — Avec détection (4500 Q)")
estimations    <- bind_rows(estimations_E1, estimations_E2)

cat("\n========== ESTIMATIONS PAR SCÉNARIO ==========\n")
print(estimations)

# ------------------------------------------------------------------------------
# 8.3 Tableau de comparaison avec calcul du biais
# ------------------------------------------------------------------------------

biais <- tibble(
  Variable = c("Revenu mensuel moyen (FCFA)",
               "Taux accès eau (%)",
               "Taux accès électricité (%)",
               "Taille ménage moyenne"),
  E1_sans_detection = c(estimations_E1$revenu_moyen,
                        estimations_E1$taux_acces_eau,
                        estimations_E1$taux_acces_elec,
                        estimations_E1$taille_menage_moyenne),
  E2_avec_detection = c(estimations_E2$revenu_moyen,
                        estimations_E2$taux_acces_eau,
                        estimations_E2$taux_acces_elec,
                        estimations_E2$taille_menage_moyenne)
) %>%
  mutate(
    Biais_absolu  = E1_sans_detection - E2_avec_detection,
    Biais_relatif = round((Biais_absolu / E2_avec_detection) * 100, 2)
  )

cat("\n========== BIAIS INTRODUIT PAR LA FRAUDE NON DÉTECTÉE ==========\n")
print(biais)

# ------------------------------------------------------------------------------
# 8.4 Visualisation 1 — Barplot comparatif par variable
# ------------------------------------------------------------------------------

estimations_long <- estimations %>%
  pivot_longer(
    cols      = c(revenu_moyen, taux_acces_eau,
                  taux_acces_elec, taille_menage_moyenne),
    names_to  = "variable",
    values_to = "valeur"
  ) %>%
  mutate(
    variable = case_when(
      variable == "revenu_moyen"          ~ "Revenu moyen (FCFA)",
      variable == "taux_acces_eau"        ~ "Accès eau (%)",
      variable == "taux_acces_elec"       ~ "Accès électricité (%)",
      variable == "taille_menage_moyenne" ~ "Taille ménage"
    )
  )

p_comparaison <- ggplot(estimations_long,
                        aes(x = scenario, y = valeur, fill = scenario)) +
  geom_col(width = 0.5) +
  facet_wrap(~ variable, scales = "free_y") +
  scale_fill_manual(values = c(
    "E1 — Sans détection (4800 Q)" = "#e74c3c",
    "E2 — Avec détection (4500 Q)" = "#2ecc71"
  )) +
  labs(
    title    = "Impact de la fraude sur les estimations",
    subtitle = "E1 : sans détection (4 800 Q)  vs  E2 : après détection (4 500 Q)",
    x        = NULL,
    y        = "Valeur estimée",
    fill     = "Scénario"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_blank(), legend.position = "bottom")

print(p_comparaison)

# ------------------------------------------------------------------------------
# 8.5 Visualisation 2 — Biais relatif (graphique synthétique)
# ------------------------------------------------------------------------------

p_biais <- biais %>%
  ggplot(aes(x = reorder(Variable, abs(Biais_relatif)),
             y = Biais_relatif,
             fill = Biais_relatif > 0)) +
  geom_col(width = 0.5) +
  geom_hline(yintercept = 0, linewidth = 0.8) +
  geom_text(aes(label = paste0(round(Biais_relatif, 2), "%")),
            hjust = ifelse(biais$Biais_relatif > 0, -0.2, 1.2),
            size  = 3.5) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#e74c3c", "FALSE" = "#3498db"),
                    labels = c("TRUE"  = "Surestimation sans détection",
                               "FALSE" = "Sous-estimation sans détection")) +
  labs(
    title = "Biais relatif introduit par la fraude non détectée",
    x     = NULL,
    y     = "Biais relatif (%)",
    fill  = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

print(p_biais)

# ------------------------------------------------------------------------------
# 8.6 Interprétation chiffrée (pour le rapport)
# ------------------------------------------------------------------------------

cat("\n========== INTERPRÉTATION ==========\n")
for (i in 1:nrow(biais)) {
  direction <- ifelse(biais$Biais_relatif[i] > 0, "surestimée", "sous-estimée")
  cat(sprintf(
    "- %s : %s de %.2f%% si la fraude n'est pas détectée\n",
    biais$Variable[i],
    direction,
    abs(biais$Biais_relatif[i])
  ))
}

# ==============================================================================
# FIN DU SCRIPT
# ==============================================================================