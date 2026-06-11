library(shiny)
library(bslib)
library(shiny.i18n)
library(shinyjs)
library(shinydashboard)
library(shinycssloaders)
library(htmlwidgets)

ui <- page_navbar(
  
  # ShinyJS
  useShinyjs(),
  
  # Browser language detection
  tags$script(
    HTML("
      $(document).on('shiny:connected', function() {

        var language =
          window.navigator.userLanguage ||
          window.navigator.language;

        if(language.substring(0,2) == 'fr'){
          language = 'french';
        } else {
          language = 'english';
        }

        Shiny.setInputValue(
          'selected_language',
          language,
          {priority: 'event'}
        );

        console.log(language);
      });
    ")
  ),
  
  # No text title — only the clean compact logo container
  title = tags$img(
    src = "logoPivotScience.png", 
    height = "40px", 
    style = "object-fit: contain; vertical-align: middle;"
  ),
  
  # Pushes all navigation panels to the right side of the navbar
  nav_spacer(),
  
  # Page 1: About page (No sidebar)
  nav_panel(
    title = textOutput(outputId = "uiTextPageAbout"), 
    card(
      card_header(
        #style = "display: flex; justify-content: center; width: 100%;",
        h4(
          textOutput(outputId = "uiTextTitlePageAbout"), 
          style = "margin: 0;")
        ),
      uiOutput("uiAboutIHope")
    )
  ),
  
  # Page 2: Analytics page (With localized sidebar)
  nav_panel(
    title = textOutput(outputId = "uiTextPageVisualisation"),
    layout_sidebar(
      # Sidebar localized ONLY to Page 2
      sidebar = sidebar(
        width = 350,
        uiOutput("uiSelectVisualisationIhope")
      ),
      
      # Main content area for Page 2
      card(
        uiOutput("uiVisualiationIHope")
      )
    )
  )
)
