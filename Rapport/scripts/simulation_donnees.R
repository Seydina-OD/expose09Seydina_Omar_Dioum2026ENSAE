# ==============================================================================
#  PROJET  : Détection de fraude et d'anomalies dans des données d'enquête terrain
#  COURS   : Traitement Statistique avec R — ISEP2 / 2025-2026
#  FICHIER : etape0_simulation.R
#  OBJET   : Simuler un jeu de données fictif mais réaliste de 4 800 questionnaires
#             collectés par 32 enquêteurs au Sénégal, dont 2 enquêteurs fraudeurs

# ------------------------------------------------------------------------------
# POURQUOI SIMULER ?
# ------------------------------------------------------------------------------
# Dans un projet de détection de fraude, on ne peut évaluer notre système
# que si on connaît la "vérité terrain" (ground truth), c'est-à-dire les
# questionnaires réellement frauduleux.
# Avec des données réelles, cette information n'existe pas — on suspecte
# mais on ne sait pas avec certitude.
# La simulation nous permet d'injecter la fraude nous-mêmes à des endroits
# précis, pour mesurer exactement si notre détection fonctionne.
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# LOGIQUE DES HORODATAGES — CHOIX DE CONCEPTION IMPORTANT
# ------------------------------------------------------------------------------
# Dans une vraie enquête terrain utilisant SurveyCTO ou KoboCollect,
# la tablette enregistre automatiquement deux horodatages :
#   → heure_debut : quand l'enquêteur démarre le questionnaire
#   → heure_fin   : quand il soumet le questionnaire
#
# La durée de l'interview N'EST PAS une variable brute dans les données —
# c'est une variable CALCULÉE par l'analyste à partir de ces deux timestamps.
#
# On respecte cette réalité dans notre simulation :
#   • heure_debut est simulée directement
#   • heure_fin   est simulée directement (= heure_debut + durée cachée)
#   • duree_minutes N'EXISTE PAS dans la base simulée
#   • duree_minutes sera CALCULÉE à l'Étape 1 lors de l'analyse
#
# La "durée cachée" est un paramètre interne de simulation qui ne figure
# jamais dans le jeu de données final — exactement comme dans la réalité.
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# NOTE SUR LES FICHIERS PRODUITS
# ------------------------------------------------------------------------------
# Ce script produit UN SEUL jeu de données sauvegardé en 2 formats :
#   → data_enquete_simulee.rds : format natif R  (à utiliser dans RStudio)
#   → data_enquete_simulee.csv : format universel (pour vérifier dans Excel)
# Les deux fichiers contiennent exactement les mêmes données.
# Dans la suite du projet, on travaillera uniquement avec le .rds.
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# NOTE SUR LES COORDONNÉES GPS
# ------------------------------------------------------------------------------
# Les coordonnées GPS sont en deux colonnes séparées :
#   → latitude  : coordonnée nord-sud  (ex : 14.693)
#   → longitude : coordonnée est-ouest (ex : -17.447)
# C'est le standard universel de tous les outils géographiques.
# Les regrouper en une seule colonne texte empêcherait tout calcul
# de distance ou d'analyse de mobilité GPS dans les étapes suivantes.
# ------------------------------------------------------------------------------


# ==============================================================================
# SECTION 1 — CHARGEMENT DES PACKAGES
# ==============================================================================

packages <- c("fabricatr",   # Simulation de données d'enquête réalistes
              "lubridate",   # Manipulation des dates et heures (timestamps)
              "dplyr",       # Manipulation de tableaux de données
              "tibble")      # Format moderne de dataframe

# Installation automatique si un package est absent
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(fabricatr)   # fabricate() : génère des variables selon des règles
library(lubridate)   # days(), hours(), minutes(), as.duration()
library(dplyr)       # bind_rows(), mutate(), group_by(), summarise()
library(tibble)      # tibble() : créer des tableaux structurés


# ==============================================================================
# SECTION 2 — PARAMÈTRES GÉNÉRAUX
# ==============================================================================

# set.seed() garantit la reproductibilité : tout le monde qui exécute
# ce script obtient exactement les mêmes données.
set.seed(2026)

N_enqueteurs     <- 32    # 30 honnêtes + 2 fraudeurs
N_questionnaires <- 4800  # total de questionnaires
N_par_enqueteur  <- round(N_questionnaires / N_enqueteurs)  # ≈ 150 par enquêteur

# Les enquêteurs 31 et 32 sont les fraudeurs
id_fraudeurs <- c(31, 32)


# ==============================================================================
# SECTION 3 — ZONES GÉOGRAPHIQUES
# ==============================================================================

# 4 zones de collecte au Sénégal avec leurs coordonnées GPS réelles
zones <- tibble(
  zone_id  = 1:4,
  zone_nom = c("Dakar", "Thiès", "Saint-Louis", "Ziguinchor"),
  lat_base = c(14.693,  14.791,  16.018,         12.560),
  lon_base = c(-17.447, -16.926, -16.490,        -16.271)
)


# ==============================================================================
# SECTION 4 — FONCTION : SIMULER UN ENQUÊTEUR HONNÊTE
# ==============================================================================
# Génère les questionnaires d'un enquêteur qui travaille honnêtement.
#
# LOGIQUE DE SIMULATION DES HORODATAGES :
#   1. On simule heure_debut (aléatoire entre 8h et 16h)
#   2. On génère une durée_cachee en interne (jamais dans la base finale)
#      Cette durée suit une loi normale N(45, 10) minutes — réaliste
#   3. On calcule heure_fin = heure_debut + durée_cachee
#   4. Seules heure_debut et heure_fin entrent dans la base
#   → La durée sera recalculée par l'analyste à l'Étape 1
#
# CORRECTION TECHNIQUE :
#   Dans fabricate(), créer une variable "zone" écrase le paramètre "zone"
#   du même nom dans l'environnement local. Pour éviter l'erreur
#   "$ operator is invalid for atomic vectors", on extrait toutes les
#   valeurs nécessaires AVANT d'entrer dans fabricate().
# ------------------------------------------------------------------------------

simuler_honnete <- function(enqueteur_id, n_questionnaires, zone) {
  
  # --- EXTRACTION AVANT fabricate() ---
  # On sauvegarde les valeurs dans des variables simples avant d'entrer
  # dans fabricate(), pour éviter le conflit de noms avec "zone".
  lat_centre <- zone$lat_base
  lon_centre <- zone$lon_base
  nom_zone   <- zone$zone_nom
  
  # --- DURÉE CACHÉE ---
  # Cette variable est générée ICI, en dehors de fabricate(),
  # pour pouvoir l'utiliser dans le calcul de heure_fin
  # sans qu'elle apparaisse dans le jeu de données final.
  # N(mean=45, sd=10) : durée réaliste d'une interview honnête
  duree_cachee <- round(rnorm(n_questionnaires, mean = 45, sd = 10))
  
  # On s'assure que la durée est toujours positive (minimum 15 minutes)
  # pmax() retourne le maximum entre chaque valeur et 15
  duree_cachee <- pmax(duree_cachee, 15)
  
  fabricate(
    N = n_questionnaires,
    
    # ── IDENTIFIANTS ──────────────────────────────────────────────────────────
    
    # Code unique du questionnaire : Q0001 à Q4800
    questionnaire_id = paste0("Q", sprintf("%04d",
                                           (enqueteur_id - 1) * n_questionnaires + (1:N))),
    enqueteur_id     = enqueteur_id,
    zone             = nom_zone,
    
    # ── HORODATAGES ───────────────────────────────────────────────────────────
    
    # Heure de début : entre 8h00 et 16h00, sur 90 jours de collecte
    # Un enquêteur honnête commence ses interviews en journée
    heure_debut = as.POSIXct("2025-01-06 08:00:00") +
      days(sample(0:89,  N, replace = TRUE)) +
      hours(sample(0:8,  N, replace = TRUE)) +
      minutes(sample(0:59, N, replace = TRUE)),
    
    # Heure de fin : heure_debut + durée cachée (simulée avant fabricate)
    # duree_cachee[1:N] garantit qu'on prend exactement N valeurs
    # minutes() convertit les entiers en durée compatible avec POSIXct
    heure_fin = heure_debut + minutes(duree_cachee[1:N]),
    
    # ── COORDONNÉES GPS ───────────────────────────────────────────────────────
    # Un honnête se déplace → coordonnées variées d'un ménage à l'autre
    # sd = 0.05° ≈ 5 km de rayon (zone de travail réaliste)
    latitude  = lat_centre + rnorm(N, mean = 0, sd = 0.05),
    longitude = lon_centre + rnorm(N, mean = 0, sd = 0.05),
    
    # ── RÉPONSES SOCIO-ÉCONOMIQUES ────────────────────────────────────────────
    
    # Taille du ménage : distribution réaliste (source : EHCVM Sénégal)
    taille_menage = sample(1:12, N, replace = TRUE,
                           prob = c(0.05, 0.08, 0.12, 0.15, 0.15,
                                    0.13, 0.10, 0.08, 0.06, 0.04, 0.02, 0.02)),
    
    # Accès à l'eau potable : 65% des ménages (source : EHCVM Sénégal)
    acces_eau         = rbinom(N, 1, prob = 0.65),
    
    # Accès à l'électricité : 55% des ménages
    acces_electricite = rbinom(N, 1, prob = 0.55),
    
    # Revenu mensuel en FCFA : forte dispersion réelle
    revenu_mensuel    = round(rnorm(N, mean = 150000, sd = 60000)),
    
    # Niveau d'éducation du chef de ménage (proportions nationales)
    niveau_edu_chef = sample(
      c("Aucun", "Primaire", "Secondaire", "Superieur"),
      N, replace = TRUE,
      prob = c(0.35, 0.30, 0.25, 0.10)
    ),
    
    # Nombre de "Ne Sait Pas" sur 10 questions sensibles
    # ~8% par question : normal pour des questions sur les revenus
    nsp_count = rbinom(N, 10, prob = 0.08)
  )
}


# ==============================================================================
# SECTION 5 — FONCTION : SIMULER UN ENQUÊTEUR FRAUDEUR
# ==============================================================================
# Génère les questionnaires d'un enquêteur qui ne se déplace pas
# et invente les réponses en copiant un questionnaire modèle mémorisé.
#
# LOGIQUE DES HORODATAGES FRAUDULEUX :
#   1. heure_debut est suspecte : tôt le matin (0h-5h), intervalles courts
#   2. durée_cachee très courte ~N(8, 2) minutes — jamais dans la base
#   3. heure_fin = heure_debut + durée_cachee (~8 min après)
#   → L'analyste calculera la durée à l'Étape 1 et découvrira l'anomalie
#
# Patterns de fraude (documentés par IPA et World Bank DIME) :
#   1. heure_debut suspecte (nuit, intervalles trop courts)
#   2. heure_fin très proche de heure_debut (~8 min d'écart)
#   3. GPS quasi-fixe : sd = 0.002° ≈ 200m
#   4. Réponses quasi-identiques (copie du modèle)
#   5. nsp_count quasi nul
# ------------------------------------------------------------------------------

simuler_fraudeur <- function(enqueteur_id, n_questionnaires, zone) {
  
  # --- EXTRACTION AVANT fabricate() ---
  lat_centre <- zone$lat_base
  lon_centre <- zone$lon_base
  nom_zone   <- zone$zone_nom
  
  # --- DURÉE CACHÉE DU FRAUDEUR ---
  # Très courte (~8 min) et très uniforme (sd = 2 min)
  # Jamais dans la base finale — l'analyste la découvrira en calculant
  # la différence heure_fin - heure_debut à l'Étape 1
  duree_cachee <- round(rnorm(n_questionnaires, mean = 8, sd = 2))
  
  # On s'assure que la durée est toujours positive (minimum 3 minutes)
  duree_cachee <- pmax(duree_cachee, 3)
  
  # --- QUESTIONNAIRE MODÈLE MÉMORISÉ ---
  modele <- list(
    taille_menage     = 5,
    acces_eau         = 1,
    acces_electricite = 0,
    revenu_mensuel    = 145000,
    niveau_edu_chef   = "Primaire"
  )
  
  fabricate(
    N = n_questionnaires,
    
    # ── IDENTIFIANTS ──────────────────────────────────────────────────────────
    questionnaire_id = paste0("Q", sprintf("%04d",
                                           (enqueteur_id - 1) * n_questionnaires + (1:N))),
    enqueteur_id     = enqueteur_id,
    zone             = nom_zone,
    
    # ── HORODATAGES SUSPECTS ──────────────────────────────────────────────────
    
    # Heure de début suspecte : entre 0h et 5h (nuit / très tôt le matin)
    # Intervalles courts entre questionnaires (0 à 15 min)
    # car le fraudeur n'a pas besoin de se déplacer entre chaque
    heure_debut = as.POSIXct("2025-01-06 08:00:00") +
      days(sample(0:89,  N, replace = TRUE)) +
      hours(sample(0:5,  N, replace = TRUE)) +
      minutes(sample(0:15, N, replace = TRUE)),
    
    # Heure de fin : seulement ~8 minutes après le début
    # L'analyste découvrira cette anomalie en calculant heure_fin - heure_debut
    heure_fin = heure_debut + minutes(duree_cachee[1:N]),
    
    # ── COORDONNÉES GPS QUASI-FIXES ───────────────────────────────────────────
    # Le fraudeur ne se déplace pas → points GPS presque superposés
    # sd = 0.002° ≈ 200 mètres (contre 5 km pour un honnête)
    latitude  = lat_centre + rnorm(N, mean = 0, sd = 0.002),
    longitude = lon_centre + rnorm(N, mean = 0, sd = 0.002),
    
    # ── RÉPONSES COPIÉES DU MODÈLE ────────────────────────────────────────────
    
    # Taille du ménage : varie de ±1 seulement autour du modèle
    taille_menage     = modele$taille_menage + sample(-1:1, N, replace = TRUE),
    
    # Eau et électricité : quasi-constants (copie fidèle du modèle)
    acces_eau         = rbinom(N, 1, prob = 0.95),
    acces_electricite = rbinom(N, 1, prob = 0.05),
    
    # Revenu : varie de ±500 FCFA seulement (contre ±60 000 chez un honnête)
    revenu_mensuel    = round(rnorm(N, mean = modele$revenu_mensuel, sd = 500)),
    
    # Niveau d'éducation : seulement 2 modalités (le fraudeur simplifie)
    niveau_edu_chef   = sample(c("Aucun", "Primaire"), N, replace = TRUE,
                               prob = c(0.10, 0.90)),
    
    # NSP quasi nul : le fraudeur invente plutôt que d'avouer ne pas savoir
    nsp_count = rbinom(N, 10, prob = 0.01)
  )
}


# ==============================================================================
# SECTION 6 — GÉNÉRATION DU JEU DE DONNÉES COMPLET
# ==============================================================================

# Attribution cyclique des zones aux enquêteurs :
# 1→Dakar, 2→Thiès, 3→Saint-Louis, 4→Ziguinchor, 5→Dakar, etc.
zones_assignees <- zones[rep(1:4, length.out = N_enqueteurs), ]

liste_questionnaires <- list()

cat("Génération des données en cours...\n")

for (i in 1:N_enqueteurs) {
  
  zone_i <- zones_assignees[i, ]
  
  if (i %in% id_fraudeurs) {
    df_i <- simuler_fraudeur(i, N_par_enqueteur, zone_i)
    cat("  Enquêteur", i, "→ FRAUDEUR\n")
  } else {
    df_i <- simuler_honnete(i, N_par_enqueteur, zone_i)
  }
  
  liste_questionnaires[[i]] <- df_i
}

# Assemblage de tous les tableaux en un seul dataframe
enquete <- bind_rows(liste_questionnaires)

cat("Génération terminée !\n")


# ==============================================================================
# SECTION 7 — AJOUT DE LA VÉRITÉ TERRAIN
# ==============================================================================
# fraude_reelle = 1 si l'enquêteur est fraudeur, 0 sinon.
# Cette variable ne sera utilisée QU'À LA FIN pour évaluer notre système,
# jamais pendant la détection elle-même.

enquete <- enquete %>%
  mutate(fraude_reelle = ifelse(enqueteur_id %in% id_fraudeurs, 1, 0))


# ==============================================================================
# SECTION 8 — VÉRIFICATION
# ==============================================================================

cat("\n====================================================\n")
cat("  VÉRIFICATION DES DONNÉES SIMULÉES\n")
cat("====================================================\n")

cat("Questionnaires total      :", nrow(enquete), "\n")
cat("Variables dans la base    :", ncol(enquete), "\n")
cat("Enquêteurs uniques        :", n_distinct(enquete$enqueteur_id), "\n")
cat("Questionnaires frauduleux :", sum(enquete$fraude_reelle), "\n")
cat("Taux de fraude            :", round(mean(enquete$fraude_reelle)*100, 1), "%\n")

# Vérification des horodatages : on calcule la durée temporairement
# pour confirmer que la simulation a bien produit les patterns attendus.
# Cette variable temporaire ne sera PAS dans la base finale.
cat("\n--- Vérification des durées implicites (heure_fin - heure_debut) ---\n")
enquete %>%
  mutate(duree_verif = as.numeric(difftime(heure_fin, heure_debut, units = "mins"))) %>%
  group_by(type = ifelse(fraude_reelle == 1, "Fraudeur", "Honnête")) %>%
  summarise(
    n          = n(),
    duree_moy  = round(mean(duree_verif), 1),   # attendu : ~8 vs ~45
    duree_sd   = round(sd(duree_verif), 1),      # attendu : ~2 vs ~10
    duree_min  = round(min(duree_verif), 1),
    duree_max  = round(max(duree_verif), 1),
    .groups    = "drop"
  ) %>%
  print()

cat("\n--- Vérification du GPS (dispersion) ---\n")
enquete %>%
  group_by(type = ifelse(fraude_reelle == 1, "Fraudeur", "Honnête")) %>%
  summarise(
    sd_latitude  = round(sd(latitude), 4),    # attendu : ~0.002 vs ~0.05
    sd_longitude = round(sd(longitude), 4),
    .groups = "drop"
  ) %>%
  print()

cat("\n--- Variables dans le jeu de données final ---\n")
print(names(enquete))

cat("\n--- Aperçu des 6 premières lignes ---\n")
print(head(enquete))


# ==============================================================================
# SECTION 9 — SAUVEGARDE
# ==============================================================================
# Un seul jeu de données, deux formats :
#   .rds → à utiliser dans RStudio pour toute la suite du projet
#   .csv → pour vérifier dans Excel ou partager avec d'autres

saveRDS(enquete, "data_enquete_simulee.rds")
write.csv(enquete, "data_enquete_simulee.csv", row.names = FALSE)

cat("\n Fichiers sauvegardés dans :", getwd(), "\n")
cat("   → data_enquete_simulee.rds  (utiliser dans RStudio)\n")
cat("   → data_enquete_simulee.csv  (vérifier dans Excel)\n")