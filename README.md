<div align="center">

# Dette extérieure et croissance dans l'UEMOA

### Une analyse économétrique par données de panel (2000–2023)

*Projet réalisé dans le cadre du cours d'économétrie appliquée — Master 2 Modélisation et Calcul Scientifique*
*Université Numérique Cheikh Hamidou Kane (UNCHK), Sénégal*

[![R](https://img.shields.io/badge/R-4.3-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![LaTeX](https://img.shields.io/badge/LaTeX-elsarticle-008080?logo=latex&logoColor=white)](https://www.latex-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![Status](https://img.shields.io/badge/statut-terminé-brightgreen)]()

**Auteur : Yaya Touré**
[![LinkedIn](https://img.shields.io/badge/LinkedIn-yaya--toure-0A66C2?logo=linkedin&logoColor=white)](https://www.linkedin.com/in/yaya-toure-8251a4280/)
[![Email](https://img.shields.io/badge/Email-yaya.toure%40unchk.edu.sn-D14836?logo=gmail&logoColor=white)](mailto:yaya.toure@unchk.edu.sn)

</div>

---

## Aperçu

Depuis février 2025, le Sénégal traverse une crise des finances publiques majeure : une dette publique largement sous-estimée par l'ancienne administration a été révélée, portant le ratio dette/PIB à 132 % fin 2024. Ce projet évalue, par une approche économétrique rigoureuse, si la dette extérieure a réellement pesé sur la croissance économique — non seulement au Sénégal, mais dans l'ensemble de l'Union économique et monétaire ouest-africaine (UEMOA).

**Modèle** : régression sur données de panel à effets fixes (MCO / LSDV), avec écarts-types clusterisés par pays et test de poolabilité.
**Données réelles** : Banque mondiale (World Development Indicators, International Debt Statistics), via Our World in Data — 7 pays UEMOA × 24 ans = **168 observations**.

---

## Résultat principal

| Modèle | Coefficient (dette) | Écart-type | p-value | R² |
|---|---|---|---|---|
| (1) MCO poolé (sans effets fixes) | −0,0146 | 0,0052 (classique) | **0,0055** \*\* | 0,046 |
| (2) Effets fixes pays | −0,0134 | 0,0061 (classique) | 0,029 \* | 0,069 |
| (2 bis) Effets fixes pays | −0,0134 | **0,0121 (clusterisée)** | **0,308** (n.s.) | 0,069 |
| (3) Effets fixes pays + année | −0,0077 | 0,0067 (classique) | 0,255 (n.s.) | 0,288 |

Une régression naïve sur les données empilées suggère un effet négatif et **significatif** de la dette sur la croissance. Mais dès que la structure de panel est correctement prise en compte (effets fixes pays, écarts-types clusterisés), cet effet **perd sa significativité statistique** — une illustration concrète de pourquoi ignorer la structure de panel peut faire croire à un résultat qui n'est pas robuste.

Le Sénégal termine néanmoins la période comme **le pays le plus endetté (extérieurement) du panel**, ce qui confirme, sans en établir la causalité directe, la fragilité budgétaire dont la crise de 2025 est la manifestation la plus visible.

---

## Figures

### Croissance et dette extérieure dans l'UEMOA

<img src="figures/fig1_nuage_panel_anim.gif" width="620">

*Révélation progressive des observations, année par année (2000–2023). La droite en pointillés est la régression MCO sur l'échantillon complet.*

### Trajectoires de la dette extérieure par pays

<img src="figures/fig2_trajectoires_dette_anim.gif" width="620">

*Le Sénégal (en orange) part du niveau le plus bas de la région en 2006 et termine la période comme le pays le plus endetté du panel.*

### Diagnostics du modèle à effets fixes

<img src="figures/fig3_diagnostics_anim.gif" width="620">

*Chaque pays est mis en évidence tour à tour dans les deux graphiques de diagnostic (résidus vs valeurs ajustées, QQ-plot), pour explorer visuellement si un pays s'écarte du profil général.*

---

## Structure du dépôt

```
.
├── rapport_papier.pdf         # Rapport final (article scientifique, 2 colonnes)
├── rapport_papier.tex         # Source LaTeX du rapport (elsarticle)
├── code_R.Rmd                 # Code R complet : régressions, tests, figures statiques
├── generate_animations.R      # Script dédié à la génération des GIF animés
├── panel_uemoa.csv            # Données réelles (panel 7 pays UEMOA, 2000-2023)
└── figures/
    ├── fig1_nuage_panel.png / _anim.gif
    ├── fig2_trajectoires_dette.png / _anim.gif
    ├── fig3_diagnostics.png / _anim.gif
    ├── fig3a_residus_anim.gif      # Panneau 1 de la fig. 3, seul
    ├── fig3b_qqplot_anim.gif       # Panneau 2 de la fig. 3, seul
    ├── Logo_UNCHK.png
    └── schema_uemoa.png
```

---

## Reproduire les résultats

### 1. Analyse statistique et figures statiques

```r
install.packages(c("rmarkdown", "knitr", "ggplot2", "ggrepel", "patchwork"))
rmarkdown::render("code_R.Rmd")
```

### 2. Figures animées (GIF)

```r
install.packages(c("ggplot2", "gifski"))  # gifski recommandé pour l'assemblage GIF
```
```bash
Rscript generate_animations.R
```
Sans `gifski`, le script se rabat automatiquement sur ImageMagick puis gifsicle pour l'optimisation (`sudo apt-get install imagemagick gifsicle`).

### 3. Rapport LaTeX

```bash
sudo apt-get install texlive-publishers texlive-lang-french texlive-fonts-extra
pdflatex rapport_papier.tex && pdflatex rapport_papier.tex && pdflatex rapport_papier.tex
```

---

## Sources des données

| Variable | Indicateur | Source |
|---|---|---|
| Croissance du PIB | `NY.GDP.MKTP.KD.ZG` | [World Development Indicators](https://data.worldbank.org/indicator/NY.GDP.MKTP.KD.ZG) |
| Dette extérieure | `DT.DOD.DECT.GN.ZS` | [International Debt Statistics](https://data.worldbank.org/indicator/DT.DOD.DECT.GN.ZS) |

## Références

- Bertrand, Duflo & Mullainathan (2004), *How Much Should We Trust Differences-in-Differences Estimates?*, QJE. [DOI](https://doi.org/10.1162/003355304772839588)
- Reinhart & Rogoff (2010), *Growth in a Time of Debt*, AER. [DOI](https://doi.org/10.1257/aer.100.2.573)
- FMI, [communiqué de mission Sénégal, 6 novembre 2025](https://www.imf.org/en/news/articles/2025/11/06/pr-25360-senegal-imf-concludes-visit)

---

<div align="center">

**Yaya Touré** · Master 2 Modélisation et Calcul Scientifique · UNCHK

[LinkedIn](https://www.linkedin.com/in/yaya-toure-8251a4280/) · [yaya.toure@unchk.edu.sn](mailto:yaya.toure@unchk.edu.sn)

*Rapport soumis dans le cadre du cours d'économétrie appliquée — contact enseignant : faye.mbaye@esp.sn*

</div>
