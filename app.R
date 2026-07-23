suppressMessages({
  library(shiny)
  library(shinydashboard)
  library(tidyverse)
  library(DT)
  library(scales)
})

df <- read_csv("Dataset_Clean.csv", show_col_types = FALSE)

col_blue     <- "#2a78d6"
col_orange   <- "#eb6834"
col_aqua     <- "#1baf7a"
col_yellow   <- "#eda100"
col_critical <- "#d03b3b"
col_good     <- "#0ca30c"

# couleur fixe par bailleur (ordre categoriel constant, jamais recycle)
bailleur_colors <- c(
  "Banque mondiale"  = "blue",
  "OMS"              = "orange",
  "PAM"              = "aqua",
  "PNUD"             = "yellow",
  "UNICEF"           = "green",
  "Union europeenne" = "fuchsia"
)

ui <- dashboardPage(
  dashboardHeader(title = "Suivi Programme Developpement RDC"),
  dashboardSidebar(
    selectInput("province", "Province", choices = c("Toutes", sort(unique(df$province))), selected = "Toutes"),
    selectInput("secteur", "Secteur", choices = c("Tous", sort(unique(df$secteur))), selected = "Tous"),
    selectInput("bailleur", "Bailleur", choices = c("Tous", sort(unique(df$bailleur))), selected = "Tous"),
    selectInput("statut", "Etat d'avancement", choices = c("Tous", sort(unique(df$statut))), selected = "Tous"),
    dateRangeInput("dates", "Periode", start = min(df$date_activite), end = max(df$date_activite),
                   min = min(df$date_activite), max = max(df$date_activite))
  ),
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #f9f9f7; }
      .box { border-top-color: #2a78d6; }
      .section-label { color: #52514e; font-size: 13px; font-weight: 600;
                       text-transform: uppercase; letter-spacing: .04em;
                       margin: 4px 0 10px 15px; }
      table.dataTable thead th { background-color: #2a78d6 !important; color: #fff !important; }
      table.dataTable.stripe tbody tr.odd, table.dataTable.hover tbody tr:hover {
        background-color: #eef4fc !important; }
      div.dataTables_wrapper { background-color: #fcfcfb; padding: 10px; border-radius: 6px; }
    "))),
    fluidRow(
      valueBoxOutput("kpi_budget", width = 2),
      valueBoxOutput("kpi_beneficiaires", width = 2),
      valueBoxOutput("kpi_execution", width = 2),
      valueBoxOutput("kpi_satisfaction", width = 2),
      valueBoxOutput("kpi_couverture", width = 2),
      valueBoxOutput("kpi_risque", width = 2)
    ),
    div(class = "section-label", "Budget engage par bailleur (independant du filtre Bailleur)"),
    uiOutput("bailleur_kpis"),
    fluidRow(
      box(plotOutput("plot_evolution_budget", height = 260), width = 6,
          title = "Evolution mensuelle du budget", status = "primary"),
      box(plotOutput("plot_evolution_projets", height = 260), width = 6,
          title = "Evolution mensuelle du nombre de projets", status = "primary")
    ),
    fluidRow(
      box(plotOutput("plot_secteur", height = 320), width = 6, title = "Budget total par secteur", status = "primary"),
      box(plotOutput("plot_bailleur", height = 320), width = 6, title = "Taux d'execution moyen par bailleur", status = "primary")
    ),
    fluidRow(
      box(plotOutput("plot_statut", height = 320), width = 6, title = "Etat d'avancement par secteur", status = "primary"),
      box(plotOutput("plot_risk_ong", height = 320), width = 6, title = "Top 10 partenaires locaux les plus a risque", status = "primary")
    ),
    fluidRow(
      box(DTOutput("table"), width = 12, title = "Donnees detaillees (filtrees)", status = "primary")
    )
  )
)

server <- function(input, output, session) {

  filtered <- reactive({
    d <- df
    if (input$province != "Toutes") d <- d |> filter(province == input$province)
    if (input$secteur  != "Tous")   d <- d |> filter(secteur == input$secteur)
    if (input$bailleur != "Tous")   d <- d |> filter(bailleur == input$bailleur)
    if (input$statut   != "Tous")   d <- d |> filter(statut == input$statut)
    d <- d |> filter(date_activite >= input$dates[1], date_activite <= input$dates[2])
    d
  })

  # memes filtres que `filtered()`, sauf le filtre Bailleur : permet de comparer
  # les 6 bailleurs entre eux meme quand un bailleur precis est selectionne ailleurs
  filtered_no_bailleur <- reactive({
    d <- df
    if (input$province != "Toutes") d <- d |> filter(province == input$province)
    if (input$secteur  != "Tous")   d <- d |> filter(secteur == input$secteur)
    if (input$statut   != "Tous")   d <- d |> filter(statut == input$statut)
    d <- d |> filter(date_activite >= input$dates[1], date_activite <= input$dates[2])
    d
  })

  output$kpi_budget <- renderValueBox({
    valueBox(label_dollar(scale = 1e-6, suffix = "M")(sum(filtered()$budget_usd)),
             "Budget total", icon = icon("dollar-sign"), color = "blue")
  })
  output$kpi_beneficiaires <- renderValueBox({
    valueBox(label_number(scale = 1e-6, suffix = "M", accuracy = 0.1)(sum(filtered()$beneficiaires)),
             "Beneficiaires", icon = icon("users"), color = "aqua")
  })
  output$kpi_execution <- renderValueBox({
    valueBox(paste0(round(mean(filtered()$taux_execution), 1), "%"),
             "Taux d'execution moyen", icon = icon("gauge"), color = "light-blue")
  })
  output$kpi_satisfaction <- renderValueBox({
    valueBox(paste0(round(mean(filtered()$score_satisfaction), 2), "/5"),
             "Satisfaction moyenne", icon = icon("star"), color = "yellow")
  })
  output$kpi_couverture <- renderValueBox({
    valueBox(paste0(round(mean(filtered()$taux_couverture_pct), 1), "%"),
             "Couverture menages", icon = icon("house"), color = "green")
  })
  output$kpi_risque <- renderValueBox({
    valueBox(paste0(round(mean(filtered()$projet_a_risque) * 100, 1), "%"),
             "Projets a risque", icon = icon("triangle-exclamation"), color = "red")
  })

  output$bailleur_kpis <- renderUI({
    d <- filtered_no_bailleur() |>
      group_by(bailleur) |>
      summarise(budget_total = sum(budget_usd), .groups = "drop") |>
      arrange(desc(budget_total))

    if (nrow(d) == 0) return(fluidRow(box(width = 12, "Aucune donnee pour ces filtres.")))

    boxes <- lapply(seq_len(nrow(d)), function(i) {
      b <- d$bailleur[i]
      valueBoxOutput(paste0("bailleur_box_", i), width = 2)
    })
    do.call(fluidRow, boxes)
  })

  observe({
    d <- filtered_no_bailleur() |>
      group_by(bailleur) |>
      summarise(budget_total = sum(budget_usd), .groups = "drop") |>
      arrange(desc(budget_total))

    for (i in seq_len(nrow(d))) {
      local({
        ii <- i
        b <- d$bailleur[ii]
        val <- d$budget_total[ii]
        output[[paste0("bailleur_box_", ii)]] <- renderValueBox({
          valueBox(label_dollar(scale = 1e-6, suffix = "M")(val), b,
                   icon = icon("hand-holding-dollar"),
                   color = unname(bailleur_colors[b]))
        })
      })
    }
  })

  output$plot_evolution_budget <- renderPlot({
    d <- filtered() |> mutate(mois_date = as.Date(paste(annee, mois, "01", sep = "-"))) |>
      group_by(mois_date) |> summarise(budget_total = sum(budget_usd))
    ggplot(d, aes(mois_date, budget_total)) +
      geom_area(fill = alpha(col_blue, 0.15), color = NA) +
      geom_line(color = col_blue, linewidth = 1) +
      geom_point(color = col_blue, size = 1.4) +
      scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
      labs(x = NULL, y = "Budget (USD)") +
      theme_minimal(base_size = 11) +
      theme(panel.grid.minor = element_blank(),
            axis.text.x = element_text(angle = 30, hjust = 1))
  })

  output$plot_evolution_projets <- renderPlot({
    d <- filtered() |> mutate(mois_date = as.Date(paste(annee, mois, "01", sep = "-"))) |>
      group_by(mois_date) |> summarise(n = n())
    ggplot(d, aes(mois_date, n)) +
      geom_col(fill = col_aqua, width = 20) +
      labs(x = NULL, y = "Nombre de projets") +
      theme_minimal(base_size = 11) +
      theme(panel.grid.minor = element_blank(),
            axis.text.x = element_text(angle = 30, hjust = 1))
  })

  output$plot_secteur <- renderPlot({
    d <- filtered() |> group_by(secteur) |> summarise(budget_total = sum(budget_usd)) |>
      arrange(budget_total) |> mutate(secteur = factor(secteur, levels = secteur))
    ggplot(d, aes(budget_total, secteur)) +
      geom_col(fill = col_blue, width = 0.65) +
      scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"), expand = expansion(mult = c(0, 0.12))) +
      labs(x = "Budget (USD)", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())
  })

  output$plot_bailleur <- renderPlot({
    d <- filtered() |> group_by(bailleur) |> summarise(taux = mean(taux_execution)) |>
      arrange(taux) |> mutate(bailleur = factor(bailleur, levels = bailleur))
    ggplot(d, aes(taux, bailleur)) +
      geom_col(fill = col_blue, width = 0.65) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = "Taux d'execution moyen (%)", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())
  })

  output$plot_statut <- renderPlot({
    d <- filtered() |> count(secteur, statut) |>
      mutate(statut = factor(statut, levels = c("Planifie","En cours","Suspendu","Acheve")))
    ggplot(d, aes(secteur, n, fill = statut)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.68) +
      scale_fill_manual(values = c("Planifie" = col_blue, "En cours" = col_orange,
                                    "Suspendu" = col_critical, "Acheve" = col_good)) +
      labs(x = NULL, y = "Nombre de projets", fill = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 20, hjust = 1),
            legend.position = "top")
  })

  output$plot_risk_ong <- renderPlot({
    risk_avg <- mean(filtered()$projet_a_risque) * 100
    d <- filtered() |> group_by(partenaire_local) |> summarise(n = n(), pct_risque = mean(projet_a_risque) * 100) |>
      filter(n >= 10) |> arrange(desc(pct_risque)) |> head(10) |>
      mutate(partenaire_local = factor(partenaire_local, levels = rev(partenaire_local)))
    ggplot(d, aes(pct_risque, partenaire_local)) +
      geom_col(fill = col_critical, width = 0.65) +
      geom_vline(xintercept = risk_avg, color = "#898781", linetype = "dashed", linewidth = 0.5) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = "% de projets a risque", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())
  })

  output$table <- renderDT({
    d <- filtered() |>
      select(id_projet, date_activite, province, secteur, bailleur, statut,
             budget_usd, beneficiaires, taux_execution, score_satisfaction,
             incidents, partenaire_local)

    datatable(
      d,
      class = "stripe hover compact",
      rownames = FALSE,
      colnames = c("ID Projet", "Date", "Province", "Secteur", "Bailleur",
                   "Etat d'avancement", "Budget (USD)", "Beneficiaires",
                   "Execution (%)", "Satisfaction", "Incidents", "Partenaire local"),
      options = list(pageLength = 10, scrollX = TRUE)
    ) |>
      formatStyle(
        "statut",
        backgroundColor = styleEqual(
          c("Planifie", "En cours", "Suspendu", "Acheve"),
          c("#dcebfa", "#fbe4d5", "#f9d6d5", "#d9f0d9")
        ),
        fontWeight = "600"
      ) |>
      formatStyle(
        "budget_usd",
        background = styleColorBar(range(d$budget_usd), "#bcd7f5"),
        backgroundSize = "90% 70%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "left"
      ) |>
      formatStyle(
        "incidents",
        background = styleColorBar(c(0, 15), "#f6c6c5"),
        backgroundSize = "90% 70%",
        backgroundRepeat = "no-repeat",
        backgroundPosition = "left"
      ) |>
      formatCurrency("budget_usd", currency = "$", interval = 3, mark = ",", digits = 0) |>
      formatRound("taux_execution", 1) |>
      formatRound("score_satisfaction", 2)
  })
}

shinyApp(ui, server)
