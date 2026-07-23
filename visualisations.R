suppressMessages({
  library(tidyverse)
  library(scales)
})

df <- read_csv("Dataset_Clean.csv", show_col_types = FALSE)
dir.create("figures", showWarnings = FALSE)

# ---- palette & theme ----
col_blue    <- "#2a78d6"
col_orange  <- "#eb6834"
col_aqua    <- "#1baf7a"
col_yellow  <- "#eda100"
col_critical<- "#d03b3b"
col_good    <- "#0ca30c"

surface   <- "#fcfcfb"
ink       <- "#0b0b0b"
ink2      <- "#52514e"
muted     <- "#898781"
grid_col  <- "#e1e0d9"
base_col  <- "#c3c2b7"

theme_report <- theme_minimal(base_size = 13) +
  theme(
    plot.background  = element_rect(fill = surface, color = NA),
    panel.background = element_rect(fill = surface, color = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = grid_col, linewidth = 0.4),
    axis.line.x = element_line(color = base_col, linewidth = 0.5),
    axis.ticks = element_blank(),
    axis.text  = element_text(color = muted),
    axis.title = element_text(color = ink2),
    plot.title = element_text(color = ink, face = "bold", size = 15),
    plot.subtitle = element_text(color = ink2, size = 11),
    plot.caption = element_text(color = muted, size = 9, hjust = 0),
    legend.title = element_blank(),
    legend.text = element_text(color = ink2)
  )
theme_set(theme_report)

# ---- 1. Evolution mensuelle du budget ----
evo <- df |>
  mutate(mois_date = as.Date(paste(annee, mois, "01", sep="-"))) |>
  group_by(mois_date) |>
  summarise(budget_total = sum(budget_usd), n = n())

p1 <- ggplot(evo, aes(mois_date, budget_total)) +
  geom_line(color = col_blue, linewidth = 1) +
  geom_point(color = col_blue, size = 1.8) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(title = "Evolution mensuelle du budget engage",
       subtitle = "Total des budgets projets par mois, 2023-2025",
       x = NULL, y = "Budget (USD)",
       caption = "Source : Dataset_Clean.csv") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figures/01_evolution_budget.png", p1, width = 10, height = 5.5, dpi = 150, bg = surface)

# ---- 2. Budget total par secteur ----
sect <- df |> group_by(secteur) |> summarise(budget_total = sum(budget_usd)) |>
  arrange(budget_total) |> mutate(secteur = factor(secteur, levels = secteur))

p2 <- ggplot(sect, aes(budget_total, secteur)) +
  geom_col(fill = col_blue, width = 0.65) +
  geom_text(aes(label = label_dollar(scale = 1e-6, suffix = "M")(budget_total)),
            hjust = -0.15, color = ink2, size = 3.6) +
  scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"),
                      expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Budget total par secteur",
       subtitle = "Cumul 2023-2025",
       x = "Budget (USD)", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = grid_col, linewidth = 0.4))
ggsave("figures/02_budget_secteur.png", p2, width = 9, height = 5, dpi = 150, bg = surface)

# ---- 3. Taux d'execution moyen par bailleur ----
bail <- df |> group_by(bailleur) |> summarise(taux = mean(taux_execution)) |>
  arrange(taux) |> mutate(bailleur = factor(bailleur, levels = bailleur))

p3 <- ggplot(bail, aes(taux, bailleur)) +
  geom_col(fill = col_blue, width = 0.65) +
  geom_text(aes(label = paste0(round(taux,1), "%")), hjust = -0.2, color = ink2, size = 3.6) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15)), limits = c(0, 80)) +
  labs(title = "Taux d'execution moyen par bailleur",
       subtitle = "Toutes provinces et secteurs confondus",
       x = "Taux d'execution moyen (%)", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = grid_col, linewidth = 0.4))
ggsave("figures/03_execution_bailleur.png", p3, width = 9, height = 5, dpi = 150, bg = surface)

# ---- 4. Repartition des statuts par secteur (categoriel, 4 series) ----
statuts <- df |> count(secteur, statut) |>
  mutate(statut = factor(statut, levels = c("Planifie","En cours","Suspendu","Acheve")))

p4 <- ggplot(statuts, aes(secteur, n, fill = statut)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.68) +
  scale_fill_manual(values = c("Planifie" = col_blue, "En cours" = col_orange,
                                "Suspendu" = col_critical, "Acheve" = col_good)) +
  labs(title = "Repartition des statuts de projet par secteur",
       x = NULL, y = "Nombre de projets") +
  theme(axis.text.x = element_text(angle = 20, hjust = 1),
        legend.position = "top")
ggsave("figures/04_statuts_secteur.png", p4, width = 10, height = 5.5, dpi = 150, bg = surface)

# ---- 5. Top 10 ONG les plus a risque ----
risk_avg <- mean(df$projet_a_risque) * 100
top_ong <- df |> group_by(partenaire_local) |> summarise(n=n(), pct_risque = mean(projet_a_risque)*100) |>
  filter(n >= 30) |> arrange(desc(pct_risque)) |> head(10) |>
  mutate(partenaire_local = factor(partenaire_local, levels = rev(partenaire_local)))

p5 <- ggplot(top_ong, aes(pct_risque, partenaire_local)) +
  geom_col(fill = col_critical, width = 0.65) +
  geom_vline(xintercept = risk_avg, color = muted, linetype = "dashed", linewidth = 0.5) +
  geom_text(aes(label = paste0(round(pct_risque,1), "%")), hjust = -0.2, color = ink2, size = 3.6) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15)), limits = c(0, 70)) +
  labs(title = "Top 10 des partenaires locaux les plus a risque",
       subtitle = paste0("% de projets a risque (incidents>10 ou taux d'execution<50%), min. 30 projets. ",
                          "Ligne pointillee = moyenne programme (", round(risk_avg,1), "%)"),
       x = "% de projets a risque", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = grid_col, linewidth = 0.4))
ggsave("figures/05_top_ong_risque.png", p5, width = 9.5, height = 5.5, dpi = 150, bg = surface)

# ---- 6. Distribution du score de satisfaction ----
p6 <- ggplot(df, aes(score_satisfaction)) +
  geom_histogram(binwidth = 0.2, fill = col_blue, color = surface, linewidth = 0.2, boundary = 0) +
  geom_vline(xintercept = mean(df$score_satisfaction), color = col_critical, linetype = "dashed", linewidth = 0.6) +
  annotate("text", x = mean(df$score_satisfaction) + 0.1, y = Inf, vjust = 1.5,
           label = paste0("Moyenne: ", round(mean(df$score_satisfaction),2)), color = col_critical, size = 3.6, hjust = 0) +
  labs(title = "Distribution du score de satisfaction",
       x = "Score de satisfaction (/5)", y = "Nombre de projets")
ggsave("figures/06_distribution_satisfaction.png", p6, width = 9, height = 5, dpi = 150, bg = surface)

cat("6 graphiques enregistres dans le dossier figures/\n")
print(list.files("figures"))
