# Détection de fraude et d'anomalies dans des données d'enquête terrain

> **Thème 9 — Traitement Statistique avec R | ISEP2 2025-2026**  
> École Nationale de la Statistique et de l'Analyse Économique Pierre Ndiaye (ENSAE)  
> Agence Nationale de la Statistique et de la Démographie (ANSD)

---

## Présentation

Ce projet propose un système de **détection automatique de fraude et d'anomalies** dans des données d'enquête terrain, inspiré des méthodes de *High Frequency Checks* (HFC) utilisées par IPA et la Banque Mondiale. Il est entièrement développé en R et repose sur un jeu de données simulé de **4 800 questionnaires** issus de 32 enquêteurs, dont 2 fraudeurs injectés de manière contrôlée.

**Auteur :** Seydina Omar DIOUM  
**Encadrant :** M. Hady DIALLO, ISE  
**Date :** Juin 2026  
**GitHub :** [@Seydina-OD](https://github.com/Seydina-OD)

---

## Objectifs

1. **Construire** 8 indicateurs de détection couvrant la durée des interviews, les données GPS et le contenu des réponses
2. **Agréger** ces indicateurs en un score composite pondéré $S_i \in [0,1]$
3. **Évaluer** rigoureusement le système grâce à la vérité terrain simulée (F1-score)
4. **Quantifier** le biais introduit par une fraude non corrigée sur les estimations socio-économiques

---

## Structure du projet

```
EXPOSE_R_SOD/
├── Beamer/                  # Présentation R Markdown (.Rmd → PDF Beamer)
│   └── beamer.Rmd
├── data/                    # Données simulées
│   └── enquete_sim.rds
├── scripts/                 # Scripts R modulaires
│   ├── 00_simulation.R      # Étape 0 : simulation avec fabricatr
│   ├── 01_indicateurs.R     # Étapes 1–3 : indicateurs de durée
│   ├── 02_gps.R             # Étapes 4–5 : indicateurs GPS (geosphere)
│   ├── 03_contenu.R         # Étapes 6–7 : similarité cosinus & NSP
│   ├── 04_tests.R           # Étape 8 : tests inférentiels + correction BH
│   ├── 05_score.R           # Étape 9 : normalisation min-max & score composite
│   └── 06_biais.R           # Étape 10 : quantification du biais
├── Logo/                    # Logos institutionnels (ANSD, ENSAE, Sénégal)
├── output/                  # Sorties générées (graphiques, tableaux)
├── bib/                     # Bibliographie
│   ├── references.bib
│   └── chicago-author-date.csl
├── .gitignore
└── EXPOSE_R_SOD.Rproj
```

---

## Méthodologie

### Simulation des données (`fabricatr`)
- 4 800 questionnaires, 32 enquêteurs, 4 zones géographiques (Dakar, Thiès, Saint-Louis, Ziguinchor)
- 2 enquêteurs fraudeurs (n°31 et 32) — taux de fraude : 6,25 %
- Graine aléatoire : `set.seed(2026)`

### Les 8 indicateurs construits

| # | Indicateur | Famille | Poids |
|---|-----------|---------|-------|
| 1 | Z-score durée moyenne | Durée | 2,0 |
| 3 | Proportion interviews < 15 min | Durée | 2,0 |
| 4 | Dispersion GPS (Haversine moyenne) | GPS | 1,5 |
| 5 | Distance Haversine maximale | GPS | 1,5 |
| 7 | Similarité cosinus intra-enquêteur | Contenu | 2,0 |
| 8 | Taux de NSP | Contenu | 1,0 |
| 9 | Test de Benford (p-valeur BH) | Tests | 1,5 |
| 10 | Test de Kruskal-Wallis (p-valeur BH) | Tests | 1,5 |

### Score composite

$$S_i = \frac{2\tilde{n}_{i1} + 2\tilde{n}_{i3} + 1{,}5\tilde{n}_{i4} + 1{,}5\tilde{n}_{i5} + 2\tilde{n}_{i7} + \tilde{n}_{i8} + 1{,}5\tilde{n}_{i9} + 1{,}5\tilde{n}_{i10}}{13} \in [0,1]$$

- Seuil de détection : $S_i \geq 0{,}70$
- Correction des p-valeurs : méthode Benjamini-Hochberg (contrôle du FDR, $\alpha = 0{,}05$)

### Résultats

| Métrique | Valeur |
|---------|--------|
| Précision | 1,000 |
| Rappel | 1,000 |
| **F1-score** | **1,000** |
| Biais max (accès électricité) | −5,7 % |

> Le F1 = 1,000 est un plafond théorique propre au cadre simulé (fraudeurs caricaturaux). Sur données réelles, des valeurs inférieures sont attendues.

---

## Prérequis

**R ≥ 4.2** et les packages suivants :

```r
install.packages(c(
  "fabricatr",    # simulation de données
  "geosphere",    # distances GPS (Haversine)
  "dplyr",        # manipulation de données
  "tidyr",
  "ggplot2",      # visualisation
  "knitr",        # rendu R Markdown
  "kableExtra",   # tableaux LaTeX
  "lsa",          # similarité cosinus
  "BenfordTests"  # test de Benford
))
```

**LaTeX :** XeLaTeX via TinyTeX ou TeX Live 2024+

---

## Compilation de la présentation

Ouvrir `EXPOSE_R_SOD.Rproj` dans RStudio, puis :

```r
rmarkdown::render("Beamer/beamer.Rmd")
```

Le PDF Beamer est généré dans `Beamer/`.

---

## Références

- **IPA** — *High Frequency Checks: A Practical Guide*, 2021
- **World Bank DIME** — *Fraud Detection in Household Surveys*, 2022
- **Benjamini & Hochberg** (1995) — Controlling the False Discovery Rate, *JRSS-B*, 57(1), 289–300
- **Grais et al.** (2007) — Assessing the quality of data, *Emerging Themes in Epidemiology*

---

## Licence

Projet académique — ENSAE Dakar, ISEP2 2025-2026. Tous droits réservés.
