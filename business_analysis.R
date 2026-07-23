suppressMessages({
  library(tidyverse)
})

df <- read_csv("Dataset_Clean.csv", show_col_types = FALSE)

sep <- function(titre) cat("\n\n========== ", titre, " ==========\n")

sep("Q1. Quelle province a la meilleure performance globale ?")
df |> group_by(province) |>
  summarise(n_projets=n(), taux_exec_moy=round(mean(taux_execution),1),
            satisfaction_moy=round(mean(score_satisfaction),2),
            couverture_moy=round(mean(taux_couverture_pct),1),
            pct_a_risque=round(mean(projet_a_risque)*100,1)) |>
  arrange(desc(taux_exec_moy)) |> print(n=20)

sep("Q2. Quel secteur est le plus efficient (cout par beneficiaire) ?")
df |> group_by(secteur) |>
  summarise(n=n(), budget_total=sum(budget_usd),
            cout_par_benef_moy=round(mean(cout_par_beneficiaire),1),
            couverture_moy=round(mean(taux_couverture_pct),1)) |>
  arrange(cout_par_benef_moy) |> print(n=20)

sep("Q3. Quel bailleur a le meilleur taux d'execution et le moins d'incidents ?")
df |> group_by(bailleur) |>
  summarise(n=n(), taux_exec_moy=round(mean(taux_execution),1),
            incidents_moy=round(mean(incidents),1),
            pct_a_risque=round(mean(projet_a_risque)*100,1)) |>
  arrange(desc(taux_exec_moy)) |> print(n=20)

sep("Q4. Quels sont les 10 partenaires locaux (ONG) les plus a risque ?")
df |> group_by(partenaire_local) |>
  summarise(n=n(), pct_a_risque=round(mean(projet_a_risque)*100,1),
            incidents_moy=round(mean(incidents),1)) |>
  filter(n>=30) |>
  arrange(desc(pct_a_risque)) |> head(10) |> print()

sep("Q5. Evolution annuelle : budget, beneficiaires, taux d'execution")
df |> group_by(annee) |>
  summarise(n=n(), budget_total=sum(budget_usd), beneficiaires_total=sum(beneficiaires),
            taux_exec_moy=round(mean(taux_execution),1)) |> print()

sep("Q6. Repartition des statuts par secteur (ou sont bloques/suspendus les projets ?)")
df |> count(secteur, statut) |>
  pivot_wider(names_from=statut, values_from=n, values_fill=0) |> print()

sep("Q7. Part des projets a risque par province (priorisation terrain)")
df |> group_by(province) |>
  summarise(n=n(), n_a_risque=sum(projet_a_risque), pct_a_risque=round(mean(projet_a_risque)*100,1)) |>
  arrange(desc(pct_a_risque)) |> print(n=20)

sep("Q8. Relation Agents_Terrain vs Incidents (plus d'agents = moins d'incidents ?)")
df |> mutate(tranche_agents = cut(agents_terrain, breaks=c(0,15,30,45,60), labels=c("1-15","16-30","31-45","46-60"))) |>
  group_by(tranche_agents) |>
  summarise(n=n(), incidents_moy=round(mean(incidents),2), taux_exec_moy=round(mean(taux_execution),1)) |>
  print()

sep("Q9. Couverture des menages cibles par bailleur (efficacite operationnelle)")
df |> group_by(bailleur) |>
  summarise(n=n(), menages_cibles_total=sum(menages_cibles), menages_assistes_total=sum(menages_assistes),
            couverture_moy=round(mean(taux_couverture_pct),1)) |>
  arrange(desc(couverture_moy)) |> print()

sep("Q10. Satisfaction par statut de projet (les projets 'Acheve' sont-ils mieux notes ?)")
df |> group_by(statut) |>
  summarise(n=n(), satisfaction_moy=round(mean(score_satisfaction),2),
            taux_femmes_moy=round(mean(taux_femmes_pct),1)) |>
  print()

sep("Q11. Cout par beneficiaire : les 5 combinaisons province x secteur les plus couteuses")
df |> group_by(province, secteur) |>
  summarise(n=n(), cout_par_benef_moy=round(mean(cout_par_beneficiaire),1), .groups="drop") |>
  arrange(desc(cout_par_benef_moy)) |> head(5) |> print()

sep("Q12. Synthese globale (KPI clefs)")
cat("Budget total programme:", scales::dollar(sum(df$budget_usd)), "\n")
cat("Beneficiaires total (cumule, non-dedupliques):", format(sum(df$beneficiaires), big.mark=" "), "\n")
cat("Taux d'execution moyen global:", round(mean(df$taux_execution),1), "%\n")
cat("Satisfaction moyenne globale:", round(mean(df$score_satisfaction),2), "/5\n")
cat("Part de projets a risque:", round(mean(df$projet_a_risque)*100,1), "%\n")
cat("Couverture moyenne des menages cibles:", round(mean(df$taux_couverture_pct),1), "%\n")
cat("Cout moyen par beneficiaire:", round(mean(df$cout_par_beneficiaire),1), "USD\n")
