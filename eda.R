suppressMessages({
  library(tidyverse)
  library(janitor)
  library(skimr)
})

df <- read_csv("Dataset_Developpement_RDC.csv", locale = locale(encoding = "UTF-8"), show_col_types = FALSE) |>
  clean_names()

cat("\n===== DIMENSIONS =====\n")
print(dim(df))

cat("\n===== STRUCTURE =====\n")
glimpse(df)

cat("\n===== VALEURS MANQUANTES =====\n")
print(colSums(is.na(df)))

cat("\n===== DOUBLONS (ID_Projet) =====\n")
cat("Doublons ID_Projet:", sum(duplicated(df$id_projet)), "\n")
cat("Lignes totalement dupliquees:", sum(duplicated(df)), "\n")

cat("\n===== SUMMARY NUMERIQUE =====\n")
print(summary(select(df, where(is.numeric))))

cat("\n===== COHERENCE Femmes+Hommes vs Beneficiaires =====\n")
incoherent <- df |> filter(femmes + hommes != beneficiaires)
cat("Lignes incoherentes:", nrow(incoherent), "sur", nrow(df), "\n")

cat("\n===== COHERENCE Menages_Assistes <= Menages_Cibles =====\n")
incoherent2 <- df |> filter(menages_assistes > menages_cibles)
cat("Lignes ou assistes > cibles:", nrow(incoherent2), "\n")

cat("\n===== VALEURS ABERRANTES POTENTIELLES =====\n")
cat("Budget_USD range:", range(df$budget_usd), "\n")
cat("Taux_Execution range:", range(df$taux_execution), "\n")
cat("Score_Satisfaction range:", range(df$score_satisfaction), "\n")
cat("Incidents range:", range(df$incidents), "\n")

cat("\n===== BUDGET PAR PROVINCE =====\n")
df |> group_by(province) |>
  summarise(n=n(), budget_total=sum(budget_usd), budget_moy=mean(budget_usd), beneficiaires=sum(beneficiaires)) |>
  arrange(desc(budget_total)) |> print(n=20)

cat("\n===== BUDGET PAR SECTEUR =====\n")
df |> group_by(secteur) |>
  summarise(n=n(), budget_total=sum(budget_usd), budget_moy=mean(budget_usd), taux_exec_moy=mean(taux_execution), satisfaction_moy=mean(score_satisfaction)) |>
  arrange(desc(budget_total)) |> print(n=20)

cat("\n===== BUDGET PAR BAILLEUR =====\n")
df |> group_by(bailleur) |>
  summarise(n=n(), budget_total=sum(budget_usd), budget_moy=mean(budget_usd), taux_exec_moy=mean(taux_execution)) |>
  arrange(desc(budget_total)) |> print(n=20)

cat("\n===== STATUT x TAUX EXECUTION =====\n")
df |> group_by(statut) |>
  summarise(n=n(), taux_exec_moy=mean(taux_execution), satisfaction_moy=mean(score_satisfaction), incidents_moy=mean(incidents)) |>
  print(n=20)

cat("\n===== EVOLUTION TEMPORELLE (par mois) =====\n")
df |> mutate(mois = floor_date(date_activite, "month")) |>
  group_by(mois) |>
  summarise(n=n(), budget_total=sum(budget_usd)) |>
  arrange(mois) |> print(n=40)

cat("\n===== CORRELATIONS (variables numeriques cles) =====\n")
num_df <- df |> select(budget_usd, beneficiaires, taux_execution, agents_terrain, menages_cibles, menages_assistes, score_satisfaction, incidents)
print(round(cor(num_df, use="complete.obs"), 2))

cat("\n===== TOP 10 PARTENAIRES LOCAUX (par nb projets) =====\n")
df |> count(partenaire_local, sort=TRUE) |> head(10) |> print()

cat("\n===== RATIO FEMMES/BENEFICIAIRES GLOBAL =====\n")
cat("Part femmes:", round(sum(df$femmes)/sum(df$beneficiaires)*100,1), "%\n")

cat("\n===== INCIDENTS =====\n")
print(table(df$incidents))
