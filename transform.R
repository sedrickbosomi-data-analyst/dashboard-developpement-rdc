suppressMessages({
  library(tidyverse)
  library(janitor)
  library(lubridate)
})

df <- read_csv("Dataset_Developpement_RDC.csv", locale = locale(encoding = "UTF-8"), show_col_types = FALSE) |>
  clean_names()

mois_fr <- c("Jan","Fev","Mar","Avr","Mai","Jun","Jul","Aou","Sep","Oct","Nov","Dec")
jour_fr <- c("Dim","Lun","Mar","Mer","Jeu","Ven","Sam")

df_clean <- df |>
  mutate(
    annee            = year(date_activite),
    mois             = month(date_activite),
    mois_label       = factor(mois_fr[mois], levels = mois_fr),
    trimestre        = quarter(date_activite),
    jour_semaine     = factor(jour_fr[wday(date_activite)], levels = jour_fr),

    taux_femmes_pct       = round(femmes / beneficiaires * 100, 1),
    taux_couverture_pct   = round(menages_assistes / menages_cibles * 100, 1),
    cout_par_beneficiaire = round(budget_usd / beneficiaires, 2),
    cout_par_menage       = round(budget_usd / menages_assistes, 2),
    beneficiaires_par_agent = round(beneficiaires / agents_terrain, 1),
    incidents_par_agent     = round(incidents / agents_terrain, 2),

    categorie_execution = case_when(
      taux_execution < 50 ~ "Faible",
      taux_execution < 75 ~ "Moyenne",
      TRUE ~ "Bonne"
    ) |> factor(levels = c("Faible","Moyenne","Bonne")),

    categorie_satisfaction = case_when(
      score_satisfaction < 3 ~ "Faible",
      score_satisfaction < 4 ~ "Moyenne",
      TRUE ~ "Bonne"
    ) |> factor(levels = c("Faible","Moyenne","Bonne")),

    niveau_incidents = case_when(
      incidents == 0 ~ "Aucun",
      incidents <= 5 ~ "Faible",
      incidents <= 10 ~ "Modere",
      TRUE ~ "Eleve"
    ) |> factor(levels = c("Aucun","Faible","Modere","Eleve")),

    projet_termine = statut == "Acheve",
    projet_a_risque = incidents > 10 | taux_execution < 50
  )

cat("===== APERCU DES NOUVELLES VARIABLES =====\n")
glimpse(df_clean |> select(annee, mois_label, trimestre, jour_semaine,
                             taux_femmes_pct, taux_couverture_pct,
                             cout_par_beneficiaire, cout_par_menage,
                             beneficiaires_par_agent, incidents_par_agent,
                             categorie_execution, categorie_satisfaction,
                             niveau_incidents, projet_termine, projet_a_risque))

cat("\n===== VERIFICATION DES NOUVELLES VARIABLES =====\n")
cat("Taux_couverture_pct > 100 (devrait etre impossible):", sum(df_clean$taux_couverture_pct > 100), "\n")
cat("Cout_par_beneficiaire - resume:\n")
print(summary(df_clean$cout_par_beneficiaire))
cat("\nRepartition categorie_execution:\n")
print(table(df_clean$categorie_execution))
cat("\nRepartition categorie_satisfaction:\n")
print(table(df_clean$categorie_satisfaction))
cat("\nRepartition niveau_incidents:\n")
print(table(df_clean$niveau_incidents))
cat("\nProjets a risque:", sum(df_clean$projet_a_risque), "/", nrow(df_clean),
    sprintf("(%.1f%%)\n", mean(df_clean$projet_a_risque)*100))

write_csv(df_clean, "Dataset_Clean.csv")
cat("\n===== FICHIER ENREGISTRE: Dataset_Clean.csv =====\n")
cat("Dimensions:", dim(df_clean)[1], "lignes x", dim(df_clean)[2], "colonnes\n")
