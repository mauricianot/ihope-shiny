library(shiny)
library(ggplot2)
library(palmerpenguins)
library(dplyr)
library(plotly)
library(survey)
library(jsonlite)
library(decomp)

# =========================
# APPLICATION LANGUAGES
# =========================

# Default application languages
country <- c("french", "english")

# load database initial indicator
source("./script/init_db.R", local = TRUE)

server <- function(input, output, session) {
  
  # Variable globale de l'application I-HOPE
  vals <- reactiveValues(count=0, year=list(NULL))
  
  # Information shiny sur le démmarage de shiny
  write(r.console(paste0("Démmarage de la sesion de l'application : ", session$token)), stderr())
  
  # =========================
  # TRANSLATION SYSTEM
  # =========================
  
  translator <- Translator$new(
    translation_json_path = file.path(
      "./data",
      "translation",
      "translation.json"
    )
  )
  
  # Reactive translation object
  i18n <- reactive({
    
    selected <- input$selected_language
    
    if (
      !is.null(selected) &&
      length(selected) > 0 &&
      selected %in% translator$get_languages()
    ) {
      
      translator$set_translation_language(selected)
      
    }
    
    translator
    
  })
  
  # Translation shortcut
  tr <- reactive({
    
    i18n()$t
    
  })
  
  # =========================
  # TEXT ABOUT PAGE
  # =========================
  
  output$uiTextPageAbout <- renderText({
    paste(i18n()$t("Apropos"))
  })
  
  output$uiTextTitlePageAbout <- renderText({
    paste(i18n()$t("Tableau de bord I-HOPE"))
  })
  
  output$uiAboutIHope <- renderUI({
    # Put this near the top of your server.R function
    source("./script/about.R", local = TRUE)
  })
  
  # =========================
  # TEXT VISUALIATION PAGE
  # =========================
  
  output$uiTextPageVisualisation <- renderText({
    paste(i18n()$t("Visualisation d’indicateurs cohorte"))
  })
  
  # Mettez cette initialisation dans un bloc observe pour écouter la session de manière réactive
  observe({
    vals$year[session$token] <- 2020
  })
  
  source("./script/visualisation.R", local = TRUE)
  
  
  # Render the reactive plot based on user selection
  output$penguin_plot <- renderPlot({
    req(input$variable)
    
    ggplot(penguins, aes(x = .data[[input$variable]], fill = species)) +
      geom_density(alpha = 0.5, color = "white") +
      theme_minimal() +
      labs(y = "Density", x = input$variable, fill = "Species")
  })
  
  # Render the reactive summary data table
  output$penguin_table <- renderTable({
    req(input$variable)
    
    # Calculate summary metrics safely
    stats <- aggregate(
      as.formula(paste(input$variable, "~ species")), 
      data = penguins, 
      FUN = function(x) c(mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))
    )
    
    # Flatten the matrix column into separate standard data columns
    df <- data.frame(
      Species = stats$species,
      Mean = stats[[input$variable]][, 1],
      SD = stats[[input$variable]][, 2]
    )
    
    return(df)
  }, digits = 2)
}
