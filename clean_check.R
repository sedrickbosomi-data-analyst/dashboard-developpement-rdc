suppressMessages({
  library(tidyverse)
  library(janitor)
})

df_raw <- read_csv("Dataset_Developpement_RDC.csv", locale = locale(encoding = "UTF-8"),
                    show_col_types = FALSE, col_types = cols(.default = "c"))

cat("===== TYPES BRUTS (avant parsing) =====\n")
print(names(df_raw))

cat("\n===== ID_Projet : format et unicite =====\n")
cat("Format attendu PRJ##### - non conformes:\n")
print(df_raw$ID_Projet[!grepl("^PRJ\\d{5}$", df_raw$ID_Projet)])
cat("Nb valeurs uniques:", n_distinct(df_raw$ID_Projet), "/", nrow(df_raw), "\n")

cat("\n===== ESPACES INDESIRABLES (trim) dans colonnes texte =====\n")
text_cols <- c("Province","Secteur","Bailleur","Statut","Partenaire_Local")
for (col in text_cols) {
  vals <- df_raw[[col]]
  n_untrimmed <- sum(vals != trimws(vals))
  cat(col, "- valeurs avec espaces en trop:", n_untrimmed, "\n")
}

cat("\n===== VALEURS UNIQUES EXACTES (recherche de fautes de frappe / casse) =====\n")
for (col in text_cols) {
  cat("\n--", col, "--\n")
  print(sort(unique(df_raw[[col]])))
}

cat("\n===== FORMAT DATES : valeurs non ISO ou non parsables =====\n")
bad_dates <- df_raw$Date_Activite[is.na(suppressWarnings(as.Date(df_raw$Date_Activite, format="%Y-%m-%d")))]
cat("Dates non conformes au format YYYY-MM-DD:", length(bad_dates), "\n")
print(head(unique(df_raw$Date_Activite), 5))
cat("Longueur de chaine des dates (verif format uniforme):\n")
print(table(nchar(df_raw$Date_Activite)))

cat("\n===== VALEURS NUMERIQUES : parsing strict =====\n")
num_cols <- c("Budget_USD","Beneficiaires","Femmes","Hommes","Taux_Execution",
              "Agents_Terrain","Menages_Cibles","Menages_Assistes","Score_Satisfaction","Incidents")
for (col in num_cols) {
  vals <- df_raw[[col]]
  na_after_num <- sum(is.na(suppressWarnings(as.numeric(vals))))
  cat(col, "- non convertibles en numerique:", na_after_num, "\n")
}

cat("\n===== VALEURS NEGATIVES =====\n")
df_num <- df_raw |> mutate(across(all_of(num_cols), as.numeric))
for (col in num_cols) {
  n_neg <- sum(df_num[[col]] < 0, na.rm=TRUE)
  if (n_neg > 0) cat(col, "- valeurs negatives:", n_neg, "\n")
}
cat("(rien affiche = aucune valeur negative detectee)\n")

cat("\n===== CHAINES VIDES OU 'NA' TEXTUELLES =====\n")
for (col in names(df_raw)) {
  n_empty <- sum(df_raw[[col]] %in% c("", "NA", "N/A", "na", "null", "NULL", "?", "-"))
  if (n_empty > 0) cat(col, "- chaines vides/NA textuelles:", n_empty, "\n")
}
cat("(rien affiche = aucune trouvee)\n")

cat("\n===== DOUBLONS APRES NORMALISATION (trim+lower) =====\n")
df_norm <- df_raw |> mutate(across(all_of(text_cols), ~str_trim(str_to_lower(.))))
cat("Doublons lignes completes apres normalisation:", sum(duplicated(df_norm)), "\n")

cat("\n===== BOXPLOT STATS (detection outliers IQR) =====\n")
for (col in num_cols) {
  x <- df_num[[col]]
  q <- quantile(x, c(.25,.75), na.rm=TRUE)
  iqr <- q[2]-q[1]
  lower <- q[1]-1.5*iqr; upper <- q[2]+1.5*iqr
  n_out <- sum(x < lower | x > upper, na.rm=TRUE)
  cat(sprintf("%-20s outliers IQR: %d (bornes: %.1f - %.1f)\n", col, n_out, lower, upper))
}
