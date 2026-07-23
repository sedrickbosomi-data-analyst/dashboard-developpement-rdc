suppressMessages({
  library(tidyverse)
})

df <- read_csv("Dataset_Clean.csv", show_col_types = FALSE)

skewness <- function(x) {
  n <- length(x); m <- mean(x); s <- sd(x)
  (sum((x-m)^3)/n) / s^3
}
kurtosis <- function(x) {
  n <- length(x); m <- mean(x); s <- sd(x)
  (sum((x-m)^4)/n) / s^4 - 3
}

num_vars <- c("budget_usd","beneficiaires","taux_execution","agents_terrain",
              "menages_cibles","menages_assistes","score_satisfaction","incidents",
              "cout_par_beneficiaire","taux_couverture_pct")

cat("===== STATISTIQUES DESCRIPTIVES COMPLETES =====\n\n")
stats_tbl <- map_dfr(num_vars, function(v) {
  x <- df[[v]]
  tibble(
    variable = v,
    moyenne = mean(x), mediane = median(x), ecart_type = sd(x),
    variance = var(x), cv_pct = sd(x)/mean(x)*100,
    q1 = quantile(x,0.25), q3 = quantile(x,0.75), iqr = IQR(x),
    asymetrie = skewness(x), aplatissement = kurtosis(x),
    min = min(x), max = max(x)
  )
})
print(stats_tbl |> mutate(across(where(is.numeric), ~round(.,2))), width=Inf)

cat("\n===== INTERPRETATION ASYMETRIE / APLATISSEMENT =====\n")
cat("Asymetrie proche de 0 = distribution symetrique. >0 = etalee a droite. <0 = etalee a gauche.\n")
cat("Aplatissement proche de 0 = comparable a une loi normale (mesokurtique).\n")
cat("Aplatissement negatif = distribution plus 'plate' qu'une normale (platykurtique).\n\n")

cat("\n===== TESTS STATISTIQUES : y a-t-il de vraies differences entre groupes ? =====\n")

cat("\n--- ANOVA : Taux_execution ~ Province ---\n")
a1 <- aov(taux_execution ~ province, data = df)
print(summary(a1))

cat("\n--- ANOVA : Taux_execution ~ Secteur ---\n")
a2 <- aov(taux_execution ~ secteur, data = df)
print(summary(a2))

cat("\n--- ANOVA : Taux_execution ~ Bailleur ---\n")
a3 <- aov(taux_execution ~ bailleur, data = df)
print(summary(a3))

cat("\n--- ANOVA : Score_satisfaction ~ Secteur ---\n")
a4 <- aov(score_satisfaction ~ secteur, data = df)
print(summary(a4))

cat("\n--- ANOVA : Cout_par_beneficiaire ~ Secteur ---\n")
a5 <- aov(cout_par_beneficiaire ~ secteur, data = df)
print(summary(a5))

cat("\n--- Test du Chi2 : Statut x Secteur (independance) ---\n")
tab1 <- table(df$statut, df$secteur)
print(chisq.test(tab1))

cat("\n--- Test du Chi2 : Statut x Bailleur (independance) ---\n")
tab2 <- table(df$statut, df$bailleur)
print(chisq.test(tab2))

cat("\n===== MATRICE DE CORRELATION (Pearson) avec p-values =====\n")
cor_vars <- df |> select(budget_usd, beneficiaires, taux_execution, agents_terrain,
                          menages_cibles, menages_assistes, score_satisfaction, incidents)
cor_mat <- cor(cor_vars)
print(round(cor_mat, 3))

cat("\n\n===== CONCLUSION STATISTIQUE =====\n")
cat("Si tous les p-values ANOVA/Chi2 sont > 0.05, cela confirme statistiquement\n")
cat("qu'il n'y a PAS de difference significative entre provinces/secteurs/bailleurs :\n")
cat("les ecarts observes dans l'analyse business sont du bruit d'echantillonnage,\n")
cat("pas de vrais effets. Ceci est coherent avec un jeu de donnees simule/aleatoire.\n")
