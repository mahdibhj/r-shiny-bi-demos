# ----------------------------------------------------------
# app.R
# ----------------------------------------------------------

library(shiny)
library(DBI)
library(odbc)
library(dplyr)
library(ggplot2)
library(DT)
library(shinycssloaders)
library(scales)  # pour label_number() si nécessaire

ui <- navbarPage(
  title = "Application Qualité de l'Air",
  
  tabPanel("Page d'accueil",
           fluidPage(
             titlePanel("Page d'accueil"),
             fluidRow(
               column(
                 width = 12,
                 h3("Bienvenue dans l'application..."),
                 p("Cette application se connecte..."),
                 
                 selectizeInput(
                   "filter_codelieu",
                   label = "Filtrer par CODELIEU :",
                   choices = NULL,
                   multiple = TRUE,
                   options = list(placeholder = "Choisir un ou plusieurs CODELIEU")
                 ),
                 selectizeInput(
                   "filter_substance",
                   label = "Filtrer par substance :",
                   choices = c("CO", "CO2", "HRE", "TPT"),
                   multiple = TRUE,
                   options = list(placeholder = "Choisir une ou plusieurs substances")
                 ),
                 
                 downloadButton("downloadData", "Exporter en CSV"),
                 
                 h4("Exemple de données (extrait) :"),
                 withSpinner(
                   dataTableOutput("sampleDataDT"),
                   type = 6
                 )
               )
             )
           )
  ),
  
  tabPanel("Visualisation",
           fluidPage(
             titlePanel("Visualisation des mesures"),
             sidebarLayout(
               sidebarPanel(
                 selectInput("selectedCodelieu", "Sélectionnez un logement (CODELIEU) :", choices = NULL),
                 selectInput("selectedSubstance", "Sélectionnez la substance mesurée :", 
                             choices = c("CO", "CO2", "HRE", "TPT"),
                             selected = "CO2")
               ),
               mainPanel(
                 # On utilise uiOutput() au lieu de plotOutput() pour gérer la hauteur dynamiquement
                 uiOutput("plotUI")
               )
             )
           )
  )
)

server <- function(input, output, session) {
  
  # Paramètres de connexion (à adapter si besoin)
  # Connection settings come from environment variables (see README)
  dsn <- Sys.getenv("AQ_ODBC_DSN", "LocalVirtuoso")
  user <- Sys.getenv("AQ_DB_USER")
  password <- Sys.getenv("AQ_DB_PASSWORD")
  
  # Connexion réactive stockée dans conn()
  conn <- reactiveVal(NULL)
  
  # Établir la connexion à l'ouverture de l'application
  observe({
    tryCatch({
      con <- dbConnect(
        odbc::odbc(),
        dsn = dsn,
        UID = user,
        PWD = password,
        Charset = "UTF8"
      )
      conn(con)
      showNotification("Connecté à Virtuoso avec succès.", type = "message")
      message("Connecté à Virtuoso database.")
      
    }, error = function(e) {
      showNotification(paste("Erreur de connexion :", e$message), type = "error")
      message("Erreur de connexion :", e$message)
      conn(NULL)
    })
  })
  
  # Récupération de toutes les données (tous CODELIEU, toutes substances)
  sampleQuery <- reactive({
    req(conn())
    df <- dbGetQuery(
      conn(),
      "SELECT TOP 250000 CODELIEU, IDN_PIECE, DATE_HEURE, VALEUR, 'CO2' AS SUBSTANCE
       FROM CNL1_SERIE_CO2
       UNION ALL
       SELECT TOP 250000 CODELIEU, IDN_PIECE, DATE_HEURE, VALEUR, 'CO' AS SUBSTANCE
       FROM CNL1_SERIE_CO
       UNION ALL
       SELECT TOP 250000 CODELIEU, IDN_PIECE, DATE_HEURE, VALEUR, 'HRE' AS SUBSTANCE
       FROM CNL1_SERIE_HRE
       UNION ALL
       SELECT TOP 250000 CODELIEU, IDN_PIECE, DATE_HEURE, VALEUR, 'TPT' AS SUBSTANCE
       FROM CNL1_SERIE_TPT"
    )
    
    # Conversion en numérique pour éviter l'erreur "argument non numérique..."
    df$VALEUR <- as.numeric(df$VALEUR)
    
    df
  })
  
  # Mettre à jour le choix "filter_codelieu" quand les données sont prêtes
  observeEvent(sampleQuery(), {
    df <- sampleQuery()
    all_codelieu <- sort(unique(df$CODELIEU))
    
    updateSelectizeInput(
      session,
      "filter_codelieu",
      choices = all_codelieu,
      server = TRUE
    )
  })
  
  # Filtrage des données pour la "Page d'accueil"
  filteredDataHome <- reactive({
    withProgress(message = "Filtrage des données en cours...", value = 0, {
      incProgress(0.2)
      df <- sampleQuery()
      
      # Filtrer par CODELIEU
      if (!is.null(input$filter_codelieu) && length(input$filter_codelieu) > 0) {
        df <- df %>% filter(CODELIEU %in% input$filter_codelieu)
      }
      incProgress(0.5)
      
      # Filtrer par SUBSTANCE
      if (!is.null(input$filter_substance) && length(input$filter_substance) > 0) {
        df <- df %>% filter(SUBSTANCE %in% input$filter_substance)
      }
      incProgress(0.8)
      
      incProgress(1)
      df
    })
  })
  
  # Afficher l'extrait de données dans l'onglet "Page d'accueil"
  output$sampleDataDT <- renderDataTable({
    filteredDataHome()
  }, options = list(
    pageLength = 20, 
    lengthMenu = c(20, 50, 100, 200)
  ))
  
  # Export CSV
  output$downloadData <- downloadHandler(
    filename = function() {
      paste0("export_", Sys.Date(), ".csv")
    },
    content = function(file) {
      dataToExport <- filteredDataHome()
      write.csv(dataToExport, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  # Mettre à jour la liste de choix de CODELIEU pour l'onglet "Visualisation"
  observeEvent(conn(), {
    req(conn())
    queryCodes <- dbGetQuery(conn(), "
      SELECT DISTINCT CODELIEU FROM CNL1_SERIE_CO2
      UNION 
      SELECT DISTINCT CODELIEU FROM CNL1_SERIE_CO
      UNION
      SELECT DISTINCT CODELIEU FROM CNL1_SERIE_HRE
      UNION
      SELECT DISTINCT CODELIEU FROM CNL1_SERIE_TPT
    ")
    
    updateSelectInput(session,
                      "selectedCodelieu",
                      choices = sort(queryCodes$CODELIEU),
                      selected = ifelse(nrow(queryCodes) > 0,
                                        queryCodes$CODELIEU[1],
                                        "")
    )
  })
  
  # Déterminer la table à interroger en fonction de la substance choisie
  substanceTable <- reactive({
    req(input$selectedSubstance)
    table_name <- switch(input$selectedSubstance,
                         "CO"  = "CNL1_SERIE_CO",
                         "CO2" = "CNL1_SERIE_CO2",
                         "HRE" = "CNL1_SERIE_HRE",
                         "TPT" = "CNL1_SERIE_TPT",
                         "CNL1_SERIE_CO2") # par défaut
    table_name
  })
  
  # Données filtrées pour l'onglet "Visualisation"
  dataFiltered <- reactive({
    req(conn(), input$selectedCodelieu, substanceTable())
    
    query <- paste0("
      SELECT CODELIEU, IDN_PIECE, DATE_HEURE, VALEUR
      FROM ", substanceTable(), "
      WHERE CODELIEU = '", input$selectedCodelieu, "'
      ORDER BY DATE_HEURE
    ")
    
    df <- dbGetQuery(conn(), query)
    
    # Conversion en numérique pour éviter l'erreur sur l'axe y
    df$VALEUR <- as.numeric(df$VALEUR)
    # Conversion de la date
    df$DATE_HEURE <- as.POSIXct(df$DATE_HEURE, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
    
    df
  })
  
  # UI dynamique pour le plot (gère la hauteur en fonction de l'intervalle de valeurs)
  output$plotUI <- renderUI({
    df <- dataFiltered()
    req(nrow(df) > 0)
    
    # On regarde l'intervalle min-max
    range_val <- range(df$VALEUR, na.rm = TRUE)
    diff_val  <- diff(range_val)
    
    # Exemple : 400px de base + 0.1px par unité
    dynamic_height <- 400 + 0.1 * diff_val
    
    # On borne la hauteur pour éviter un excès
    dynamic_height <- max(400, min(dynamic_height, 1500))
    
    plotOutput("timeSeriesPlot", height = paste0(dynamic_height, "px"))
  })
  
  # Graphique dans l'onglet "Visualisation"
  output$timeSeriesPlot <- renderPlot({
    df <- dataFiltered()
    req(nrow(df) > 0)
    
    p <- ggplot(df, aes(x = DATE_HEURE, y = VALEUR, 
                        color = factor(IDN_PIECE), group = IDN_PIECE)) +
      geom_line() +
      labs(
        title = paste("Évolution de", input$selectedSubstance, 
                      "pour le logement", input$selectedCodelieu),
        x = "Date/Heure",
        y = paste0("Valeur ", input$selectedSubstance),
        color = "Pièce"
      ) +
      theme_minimal(base_size = 14)  # taille de police plus grande pour améliorer la lisibilité
    
    # Personnalisation de l'axe y selon la substance
    if (input$selectedSubstance %in% c("HRE", "TPT")) {
      p <- p + scale_y_continuous(labels = label_number(accuracy = 1))
      
    } else if (input$selectedSubstance == "CO2") {
      range_val <- range(df$VALEUR, na.rm = TRUE)
      min_val   <- floor(range_val[1] / 50) * 50
      max_val   <- ceiling(range_val[2] / 50) * 50
      
      p <- p + scale_y_continuous(
        breaks = seq(min_val, max_val, by = 50),
        labels = label_number(accuracy = 1)
      )
    }
    # Pour CO ou autre, comportement par défaut
    
    p
  })
  
  # Fermeture propre de la connexion lors de l'arrêt de l'application
  onStop(function() {
    if (!is.null(conn())) {
      dbDisconnect(conn())
    }
  })
}

# Lancement de l'application Shiny
shinyApp(ui = ui, server = server)
