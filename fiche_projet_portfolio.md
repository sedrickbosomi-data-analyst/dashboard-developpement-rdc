Projet : Audit et dashboard de suivi d'un programme de développement — RDC (11 000 projets, 2,8 Mds USD)

Problème
Un programme de développement en République Démocratique du Congo suivait 11 000 projets terrain répartis sur 10 provinces, 6 secteurs d'intervention (santé, éducation, agriculture, nutrition, protection, eau) et 6 bailleurs internationaux (UNICEF, PNUD, PAM, OMS, Banque mondiale, Union européenne), pour un budget cumulé de 2,8 milliards USD et 55,8 millions de bénéficiaires. Les données existaient mais restaient éclatées dans un fichier plat, sans contrôle qualité formel, sans dashboard de suivi, et sans méthode pour distinguer un vrai problème de performance (ex. une province ou une ONG partenaire sous-performante) d'une simple fluctuation statistique — un risque réel de réallocation de ressources sur de mauvaises bases.

Méthode
J'ai mené l'analyse complète en R, du fichier brut au dashboard en production :
Audit qualité approfondi sur les 11 000 lignes x 17 colonnes (doublons, valeurs manquantes, formats de date, casse/espaces, valeurs aberrantes par méthode IQR, cohérence inter-colonnes) ;
Feature engineering : 16 variables dérivées (taux de couverture des ménages, coût par bénéficiaire, catégories de performance, indicateur composite "projet à risque") ;
Analyse business structurée autour de 12 questions métier (performance comparée par province/secteur/bailleur, classement des partenaires locaux à risque, évolution temporelle du budget) ;
Visualisation avec ggplot2 selon une charte graphique cohérente et accessible (palette validée pour la vision des couleurs) ;
Vérification statistique formelle (ANOVA, tests du Chi²) de chaque écart apparent entre groupes, plutôt qu'une simple lecture visuelle des graphiques ;
Dashboard interactif Shiny (filtres dynamiques par province/secteur/bailleur/statut/période, KPI en temps réel, tableau de données coloré) ;
Déploiement en production sur shinyapps.io pour un accès continu à l'équipe.
Difficulté rencontrée : l'énoncé initial du cas décrivait un jeu de données volontairement "sale" (valeurs manquantes, doublons, incohérences) — l'audit qualité a révélé que ce n'était pas le cas ici. Plutôt que de m'arrêter au premier contrôle rapide, j'ai creusé avec des vérifications supplémentaires (formats, casse, bornes IQR) pour m'assurer que cette conclusion était solide avant de construire la suite de l'analyse dessus.

Résultat
Les tests statistiques ont montré que les écarts de performance observés entre provinces, secteurs et bailleurs n'étaient pas significatifs (p-values de 0,62 à 0,91) — une conclusion qui a directement orienté la recommandation finale : ne pas réallouer de budget sur la base de ces écarts, qui relevaient du bruit d'échantillonnage plutôt que d'un vrai problème de performance. L'analyse a en revanche mis en évidence 10 partenaires locaux avec un taux de projets à risque sensiblement plus élevé que la moyenne du programme (55-60 % contre 47 %), signalés pour vérification approfondie avant toute décision. Le dashboard déployé donne désormais une vision en temps réel des KPI du programme (budget, taux d'exécution, couverture des ménages, incidents) sans reconstruction manuelle à chaque demande de suivi.

Outils : R (tidyverse, ggplot2, Shiny, DT), tests statistiques (ANOVA, Chi²), shinyapps.io (déploiement), HTML/CSS (rapport), Claude Code (structuration du workflow et du code)
