# Dashboard de suivi — Programme de développement en RDC

Analyse complète en R d'un programme de développement en République Démocratique du
Congo (11 000 projets, 2,8 Mds USD engagés, 55,8 M bénéficiaires cumulés), du fichier
brut jusqu'au dashboard interactif déployé en production.

🔗 **Dashboard en ligne** : https://sedrickbosomi-data-analyst.shinyapps.io/Dashboard_Developpement_RDC/

## Contexte

Le programme suit 11 000 projets terrain répartis sur 10 provinces, 6 secteurs
d'intervention et 6 bailleurs internationaux. L'objectif : construire une analyse
fiable permettant de distinguer un vrai problème de performance (ex. une province ou
un partenaire local sous-performant) d'une simple fluctuation statistique, avant toute
décision de réallocation de ressources.

## Workflow

1. **Import & exploration** — comprendre la structure et les distributions
2. **Nettoyage** — audit qualité complet (doublons, valeurs manquantes, formats,
   casse, valeurs aberrantes par méthode IQR, cohérence inter-colonnes)
3. **Transformation** — 16 variables dérivées (taux de couverture, coût par
   bénéficiaire, catégories de risque, périodes)
4. **Analyse business** — réponses à 12 questions métier
5. **Visualisation** — ggplot2, palette accessible (daltonisme)
6. **Statistiques descriptives & tests d'hypothèse** — ANOVA, Chi² pour vérifier si
   les écarts observés sont réellement significatifs
7. **Dashboard interactif** — Shiny, filtres dynamiques, KPI temps réel
8. **Reporting** — synthèse HTML avec recommandations

## Résultat clé

Les tests statistiques (ANOVA, Chi²) ont confirmé qu'aucun écart de performance
n'était significatif entre provinces, secteurs ou bailleurs (p-values de 0,62 à
0,91) — une conclusion qui a directement évité une recommandation de réallocation
budgétaire basée sur du simple bruit d'échantillonnage. L'analyse a en revanche
identifié 10 partenaires locaux avec un taux de projets à risque sensiblement plus
élevé que la moyenne, signalés pour vérification approfondie.

## Structure du dépôt

| Fichier | Rôle |
|---|---|
| `Dataset_Developpement_RDC.csv` | Données brutes |
| `clean_check.R` | Audit qualité approfondi |
| `transform.R` → `Dataset_Clean.csv` | Feature engineering |
| `business_analysis.R` | Analyse business (12 questions) |
| `visualisations.R` → `figures/` | Graphiques ggplot2 |
| `descriptive_stats.R` | Statistiques descriptives et tests d'hypothèse |
| `app.R` | Dashboard Shiny |
| `deploy.R` | Script de déploiement shinyapps.io |
| `rapport.html` | Rapport de synthèse avec recommandations |
| `fiche_projet_portfolio.md` | Fiche de présentation du projet (portfolio) |

## Outils

R · tidyverse · ggplot2 · Shiny · DT · ANOVA/Chi² · shinyapps.io

## Auteur

Sedrick Bosomi — Data Analyst
📧 sedrickbosomi@gmail.com
