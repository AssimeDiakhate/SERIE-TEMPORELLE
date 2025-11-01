# ui.R
library(shiny)
library(shinydashboard)
library(forecast)
library(ggplot2)
library(readxl)
library(DT) # Ajout pour les tables de données

# Définir l'interface utilisateur
ui <- dashboardPage(
  dashboardHeader(title = "Analyse de Séries Temporelles"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Accueil", tabName = "accueil", icon = icon("home")),
      menuItem("Analyse de la série", tabName = "analyse", icon = icon("chart-line")),
      menuItem("Prévisions", tabName = "previsions", icon = icon("magic")),
      menuItem("Base de Données", tabName = "donnees", icon = icon("database"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "accueil",
              h2("Projet de Séries Temporelles"),
              fluidRow(
                box(
                  title = "Présentation", status = "primary", solidHeader = TRUE, width = 12,
                  p("Cette application interactive a pour but de visualiser et d'analyser la production électrique mensuelle d'un pays de 1985 à 2018. Elle inclut la décomposition de la série, la modélisation de la tendance, de la saisonnalité et des prévisions à l'aide des modèles ARIMA et de Lissage Exponentiel.")
                )
              )
      ),
      tabItem(tabName = "analyse",
              h2("Analyse de la Série Temporelle"),
              fluidRow(
                box(
                  title = "Série Originale et Décomposition", status = "success", solidHeader = TRUE, width = 6,
                  plotOutput("plot_original")
                ),
                box(
                  title = "Modélisation de la Tendance", status = "success", solidHeader = TRUE, width = 6,
                  plotOutput("plot_tendance")
                )
              ),
              fluidRow(
                box(
                  title = "Analyse de la Saisonnalité", status = "success", solidHeader = TRUE, width = 6,
                  plotOutput("plot_saisonnier")
                ),
                box(
                  title = "ACF et PACF", status = "success", solidHeader = TRUE, width = 6,
                  plotOutput("plot_acf_pacf")
                )
              )
      ),
      tabItem(tabName = "previsions",
              h2("Prévisions"),
              fluidRow(
                box(
                  title = "Sélection de la Période de Prévision (en années)", status = "info", solidHeader = TRUE, width = 12,
                  sliderInput("h_prevision", "Horizon de Prévision", min = 1, max = 5, value = 1, step = 1)
                )
              ),
              fluidRow(
                box(
                  title = "Prévision ARIMA", status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("plot_arima_prevision"),
                  downloadButton("download_arima", "Télécharger les prévisions ARIMA")
                ),
                box(
                  title = "Comparaison ARIMA vs Lissage", status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("plot_comparaison")
                )
              )
      ),
      tabItem(tabName = "donnees",
              h2("Base de Données"),
              fluidRow(
                box(
                  title = "Données de la Production Électrique", status = "info", solidHeader = TRUE, width = 12,
                  DTOutput("table_donnees")
                )
              )
      )
    )
  )
)

# server.R
server <- function(input, output) {
  # Fonction pour charger les données et créer la série temporelle
  load_data <- reactive({
    # NOTE IMPORTANTE : Assurez-vous que le fichier 'Base_Production_Electrique.xlsx'
    # se trouve dans le même répertoire que ce script RShiny pour que l'application fonctionne.
    donnees <- read_excel("Base_Production_Electrique.xlsx")
    donnees$PRODUCTION <- gsub(",", ".", donnees$PRODUCTION)
    donnees$PRODUCTION <- as.numeric(donnees$PRODUCTION)
    donnees$DATE <- as.Date(donnees$DATE, format = "%Y-%m-%d")
    ts(donnees$PRODUCTION, start = c(1985, 1), frequency = 12)
  })
  
  # Calcul des modèles
  models <- reactive({
    serie_temporelle <- load_data()
    # Modèle ARIMA
    modele_arima <- auto.arima(serie_temporelle)
    # Modèle de lissage exponentiel
    modele_lissage <- HoltWinters(serie_temporelle)
    list(
      arima = modele_arima,
      lissage = modele_lissage
    )
  })
  
  # Affichage de la base de données
  output$table_donnees <- renderDT({
    # Assurez-vous d'avoir une version non-ts des données pour l'affichage de la table
    donnees_df <- read_excel("Base_Production_Electrique.xlsx")
    datatable(donnees_df, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Plot : Série Originale et Décomposition
  output$plot_original <- renderPlot({
    serie_temporelle <- load_data()
    decomp <- stl(serie_temporelle, s.window = "periodic")
    plot(decomp, main = "Décomposition de la production électrique")
  })
  
  # Plot : Tendance
  output$plot_tendance <- renderPlot({
    serie_temporelle <- load_data()
    temps <- 1:length(serie_temporelle)
    modele_simple <- lm(serie_temporelle ~ temps)
    temps_carre <- temps^2
    modele_multiple <- lm(serie_temporelle ~ temps + temps_carre)
    
    plot(serie_temporelle, main = "Tendance de la série temporelle", ylab = "Production", xlab = "Année")
    lines(ts(fitted(modele_simple), start = c(1985, 1), frequency = 12), col = "red", lwd = 2, lty = 2)
    lines(ts(fitted(modele_multiple), start = c(1985, 1), frequency = 12), col = "blue", lwd = 2, lty = 3)
    legend("topleft", legend = c("Série originale", "Tendance simple", "Tendance multiple"),
           col = c("black", "red", "blue"), lwd = 2, lty = c(1, 2, 3))
  })
  
  # Plot : Saisonnalité
  output$plot_saisonnier <- renderPlot({
    serie_temporelle <- load_data()
    ggseasonplot(serie_temporelle, main = "Seasonal Plot de la production électrique")
  })
  
  # Plot : ACF et PACF
  output$plot_acf_pacf <- renderPlot({
    serie_temporelle <- load_data()
    par(mfrow = c(2, 1))
    acf(serie_temporelle, main = "ACF de la série temporelle")
    pacf(serie_temporelle, main = "PACF de la série temporelle")
    par(mfrow = c(1, 1))
  })
  
  # Prévisions ARIMA (stockées dans un objet réactif)
  arima_previsions <- reactive({
    modele_arima <- models()$arima
    forecast(modele_arima, h = input$h_prevision * 12)
  })
  
  # Plot : Prévisions ARIMA
  output$plot_arima_prevision <- renderPlot({
    serie_temporelle <- load_data()
    plot(arima_previsions(), main = paste("Prévision ARIMA pour", input$h_prevision, "an(s)"),
         xlab = "Année", ylab = "Production")
    lines(serie_temporelle)
  })
  
  # Fonction pour le téléchargement des prévisions ARIMA
  output$download_arima <- downloadHandler(
    filename = function() {
      paste("previsions_ARIMA-", input$h_prevision, "ans-", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      previsions_data <- as.data.frame(arima_previsions())
      write.csv(previsions_data, file, row.names = FALSE)
    }
  )
  
  # Plot : Comparaison des prévisions
  output$plot_comparaison <- renderPlot({
    serie_temporelle <- load_data()
    modele_lissage <- models()$lissage
    
    prevision_lissage <- forecast(modele_lissage, h = input$h_prevision * 12)
    
    plot(arima_previsions(), main = paste("Comparaison des prévisions pour", input$h_prevision, "an(s)"),
         xlab = "Année", ylab = "Production")
    lines(prevision_lissage$mean, col = "red", lty = 2)
    legend("topleft", legend = c("ARIMA", "Lissage exponentiel"),
           col = c("blue", "red"), lty = c(1, 2))
  })
}

# Lancer l'application
shinyApp(ui = ui, server = server)
