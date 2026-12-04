
## SETUP ##

# import libraries
library(shiny)
library(shinyWidgets)
library(shinyjs)
library(rjson)
library(plotly)
library(bslib)
library(thematic)
library(DT)
library(openxlsx)
library(ggiraph)
library(systemfonts)
library(glue)
library(patchwork)
library(tidyverse)

# Load global.R when running via Docker (Rscript app.R).
# On shinyapps.io, Shiny auto-sources global.R in globalenv() before app.R runs.
if (!exists("sectionList")) source("global.R")

# Specify the application port
options(shiny.host = "0.0.0.0")
options(shiny.port = 8180)

# Load SMTP credentials from environment variables
SMTP_SERVER <- Sys.getenv("SMTP_SERVER")
SMTP_PORT <- Sys.getenv("SMTP_PORT")
SMTP_USERNAME <- Sys.getenv("SMTP_USERNAME")
SMTP_PASSWORD <- Sys.getenv("SMTP_PASSWORD")
SENDER_EMAIL <- Sys.getenv("SENDER_EMAIL")
RECIPIENT_EMAIL <- Sys.getenv("RECIPIENT_EMAIL")

# Check if email sending is configured
EMAIL_ENABLED <- (SMTP_SERVER != "" && SMTP_USERNAME != "" && SMTP_PASSWORD != "" && SENDER_EMAIL != "" && RECIPIENT_EMAIL != "")

# Add resource directory to server
shiny::addResourcePath(prefix = 'www', directoryPath = './www') ## R

# Set the app files directory
#appFilesDirectory = "/home/shiny-app/files"

## For layout --> see help at https://shiny.posit.co/r/articles/build/layout-guide/
## JAMRAI logo colors: #0fdbd5, #008aab, #26cad3

# Create custom theme based on Bootstrap
custom_theme <- bs_theme(
  version = 5,
  #bg = "#ffffff",
  #fg = "#000000",
  primary = "#008aab",
  secondary = "#0fdbd5",
  base_font = "Helvetica Neue,Helvetica,Arial,sans-serif"
  #"navbar-bg" = "rgba(0, 0, 0, 0)"
)

# Graph layout theme with Thematic
thematic_shiny(
  bg = "auto",
  fg = "auto",
  accent = "auto",
  font = NA,
  sequential = sequential_gradient(),
  qualitative = okabe_ito(),
  inherit = FALSE,
  session = shiny::getDefaultReactiveDomain()
)



## USER INTERFACE ##

# user interface
ui <- shinyUI(fluidPage(
  
  # set theme
  theme = custom_theme,
  
  # enable shinyjs
  useShinyjs(),
  
  # import CSS
  includeCSS(file.path("www/css/style.css")),
  
  # import JS
  includeScript("www/js/script.js"),
  
  # add favicon
  tags$head(tags$link(rel="shortcut icon", href=file.path("www/favicons/jamrai_favicon_32x32.png"))),

  # main landing page - popup shown over the app when it opens (R/mod_main_landing.R)
  main_landing_ui(),
  
  # Layout type
  sidebarLayout(
    
    position = "left",
    
    # side bar (filters)
    sidebarPanel(
      class = "sidebar-panel",
      width = 2,
      
      # logo
      # logo - clicking it reopens the main landing page (www/js/script.js)
      tags$div(
        class = "sidebar-logo-wrapper open-main-landing",
        role = "button", tabindex = "0",
        title = "Back to the welcome page",
        tags$img(
          src = "www/logos/Jamreye_primary-Colour-RGB.svg",
          class = "sidebar-logo",
          alt = "JAMREYE Logo"
        )
      ),
      
      tags$span(
        class = "reset-filters-wrapper",
        actionButton("showInstructions", "Help", class = "btn btn-outline-info", icon = icon("circle-question"))
      ),

      # Toggle between Dashboard and Insight views
      tags$div(
        class = "outer-toggle-wrapper",
        radioGroupButtons(
          inputId = "outerToggle",
          label = NULL,
          choiceNames = list(
            HTML('<i class="fa fa-chart-bar"></i><span class="btn-text"> Survey results</span>'),
            HTML('<i class="fa fa-lightbulb"></i><span class="btn-text"> Survey insights</span>')
          ),
          choiceValues = c("dashboard", "insight"),
          selected = "dashboard",
          individual = FALSE,
          checkIcon = list(),
          status = "primary"
        )
      ),
      tags$hr(class = "outer-toggle-divider"),

      # Dashboard-only controls
      conditionalPanel(
        condition = "input.outerToggle == 'dashboard'",

        # Toggle between Graphics and Table views
        tags$div(
          class = "view-toggle-wrapper",
          radioGroupButtons(
            inputId = "viewToggle",
            label = NULL,
            choiceNames = list(
              HTML('<i class="fa fa-globe"></i><span class="btn-text"> Graphics</span>'),
              HTML('<i class="fa fa-table"></i><span class="btn-text"> Table</span>')
            ),
            choiceValues = c("graphics", "table"),
            selected = "graphics",
            individual = FALSE,
            checkIcon = list(),
            status = "primary"
          )
        ),

        mod_filters_ui("filters")
      ),

      # Insight-only controls
      conditionalPanel(
        condition = "input.outerToggle == 'insight'",
        tags$div(
          class = "view-toggle-wrapper",
          radioGroupButtons(
            inputId = "insightTabToggle",
            label = NULL,
            choiceNames = list(
              HTML('<i class="fa fa-ranking-star"></i><span class="btn-text">Mandatory surveillance of AMR priority pathogens</span>'),
              HTML('<i class="fa fa-map-location-dot"></i><span class="btn-text">Expansion of European surveillance beyond invasive infections</span>'),
              HTML('<i class="fa fa-book"></i><span class="btn-text">Use of surveillance data for national treatment guidance</span>')
            ),
            choiceValues = c("tab1", "tab2", "tab3"),
            selected = "tab1",
            individual = FALSE,
            checkIcon = list(),
            status = "primary"
          )
        ),

        mod_insight_filters_ui("insight_filters")
      ),
      
      # Bottom buttons: Info, Legal, Contact
      tags$div(
        class = "sidebar-bottom-buttons",
        actionButton("showInfoModal", "Info", class = "btn btn-outline-secondary btn-sm", icon = icon("info-circle")),
        actionButton("showLegalModalSidebar", "Legal", class = "btn btn-outline-secondary btn-sm", icon = icon("scale-balanced")),
        actionButton("showContactModal", "Contact", class = "btn btn-outline-secondary btn-sm", icon = icon("envelope"))
      ),
      
      tags$div(
        class = "sidebar-filler"
      )
    ),
    
    # main panel
    mainPanel(
      width = 10,
      
      # tabs
      tabsetPanel(
        id = "outerTabs",
        
        # dashboard tab (contains graphics + table)
        tabPanel(
          "",
          value = "dashboard",
          tabsetPanel(
            id = "mainTabs",

            # map and bar chart
            tabPanel(
              "",
              value = "graphics",
              mod_dashboard_graphics_ui("graphics")
            ),

            # survey results (table)
            tabPanel(
              "",
              value = "table",
              mod_dashboard_table_ui("table")
            ),
            
            # map - Joint results tab (commented out for beta release)
            # tabPanel(
            #     tags$span(
            #         bsicons::bs_icon("speedometer2"),
            #         tags$span(class = "tab-text", "Joint results")
            #     ),
            #     mod_dashboard_joint_results_ui("joint_results")
            # ),
          ) # /mainTabs
        ), # /dashboard tabPanel
        
        # insight tab
        tabPanel(
          "",
          value = "insight",
          mod_insight_ui("insight")
        )
        
      ), # /outerTabs
    )
  ),
))


## SERVER ##

server <- function(input, output, session) {

  thematic::thematic_shiny(bg = "white", fg = "#333333", accent = "#008aab")

  ## OBSERVE ##

  ## Modals ----
  setup_modals(input, output, session, email_config = list(
    enabled         = EMAIL_ENABLED,
    smtp_server     = SMTP_SERVER,
    smtp_port       = SMTP_PORT,
    smtp_username   = SMTP_USERNAME,
    smtp_password   = SMTP_PASSWORD,
    sender_email    = SENDER_EMAIL,
    recipient_email = RECIPIENT_EMAIL
  ))

  ## Filters module ----
  filters_mod <- mod_filters_server("filters")
  filters     <- filters_mod$filters
  filters_ns  <- NS("filters")

  ## Insight filters module ----
  insight_filters_mod <- mod_insight_filters_server("insight_filters")
  insight_filters     <- insight_filters_mod$filters

  # Insight tab selection - defaults to Insight 1, updated by the sidebar's #1/#2/#3
  # buttons or the main landing page's insight cards
  insightSelectedTab <- reactiveVal("tab1")
  observeEvent(input$insightTabToggle, {
    insightSelectedTab(input$insightTabToggle)
  })
  setInsightSelectedTab <- function(tab) {
    insightSelectedTab(tab)
    updateRadioGroupButtons(session, "insightTabToggle", selected = tab)
  }

  # Outer toggle - switch between Dashboard and Insight tabs
  observeEvent(input$outerToggle, {
    updateTabsetPanel(session, "outerTabs", selected = input$outerToggle)
  })

  # Main landing page (popup) - opens the Dashboard view/section or the insight
  # picked there (see R/mod_main_landing.R)
  observeEvent(input$mainLanding, {
    choice <- input$mainLanding
    if (identical(choice$page, "dashboard")) {
      section <- sectionList[as.integer(choice$section)]
      view    <- if (identical(choice$view, "table")) "table" else "graphics"
      filters_mod$update_section(section)
      updateRadioGroupButtons(session, "viewToggle", selected = view)
      updateTabsetPanel(session, "mainTabs", selected = view)
      updateRadioGroupButtons(session, "outerToggle", selected = "dashboard")
      updateTabsetPanel(session, "outerTabs", selected = "dashboard")
    } else if (identical(choice$page, "insight") && choice$tab %in% c("tab1", "tab2", "tab3")) {
      setInsightSelectedTab(choice$tab)
      updateRadioGroupButtons(session, "outerToggle", selected = "insight")
      updateTabsetPanel(session, "outerTabs", selected = "insight")
    }
  })
  
  # View toggle - switch between Graphics and Table tabs
  observeEvent(input$viewToggle, {
    if (input$viewToggle == "graphics") {
      updateTabsetPanel(session, "mainTabs", selected = "graphics")
    } else if (input$viewToggle == "table") {
      updateTabsetPanel(session, "mainTabs", selected = "table")
    }
  })
  
  
  ## Dashboard modules ----
  activeQuestions <- reactive({ getActiveQuestions() })

  mod_dashboard_graphics_server("graphics", filters = filters, active_questions = activeQuestions)
  mod_dashboard_table_server("table",    filters = filters, active_questions = activeQuestions)
  
  # Remove country from selection when cross button is clicked
  observeEvent(input$remove_country, {
    countryToRemove <- input$remove_country$country
    if (!is.null(countryToRemove) && countryToRemove %in% filters()$countries) {
      updatedSelection <- setdiff(filters()$countries, countryToRemove)
      filters_mod$update_countries(updatedSelection)
    }
  })
  
  ## FUNCTIONS ##

  # getCountryScores, createResultsTable, getSingleQuestionReplies moved to their respective modules.
  # getActiveQuestions stays here: consumed by the activeQuestions reactive which is passed to both modules.

  getActiveQuestions <- function() {
    
    # used to filter the question selection list
    
    # Helper function to get badge color (only for sections)
    getBadgeColor <- function(tag) {
      # Sections - use specific colors
      if (tag == "National surveillance") return("#2a9d8f")
      if (tag == "National genomic surveillance") return("#d4a843")
      if (tag == "National guidance") return("#cc8888")
      # All other filters - gray
      return("#888888")
    }
    
    # Helper function to get badge icon
    getBadgeIcon <- function(tag) {
      # Sections
      if (tag %in% sectionList) return("")
      # Culture material
      if (tag %in% cultureMaterialList) return('<i class="fa fa-flask"></i> ')
      # Pathogens
      if (tag %in% pathogenList) return('<i class="fa fa-bacteria"></i> ')
      # Resistances
      if (tag %in% resistanceList) return('<i class="fa fa-triangle-exclamation"></i> ')
      # Default
      return("")
    }
    
    formatShortTitleWithBadges <- function(shortTitle, tagsString) {
      tagsList <- strsplit(tagsString, ", ")[[1]]
      # Remove "Section 0" and "Not ... related" tags (don't display these)
      tagsList <- tagsList[tagsList != "Section 0"]
      tagsList <- tagsList[!grepl("^Not .* related$", tagsList)]
      
      if (length(tagsList) == 0) {
        return(shortTitle)
      }
      
      badgesHtml <- paste(
        sapply(tagsList, function(tag) {
          color <- getBadgeColor(tag)
          icon <- getBadgeIcon(tag)
          paste0('<span style="display: inline-block; background-color: ', color,
                 '; color: white; padding: 1px 6px; margin-right: 4px; border-radius: 3px; font-size: 0.7em; font-weight: 500;">',
                 icon, tag, '</span>')
        }),
        collapse = ""
      )
      
      return(paste0(badgesHtml, '<br/>', shortTitle))
    }
    
    activeQuestionTitles <- c()
    activeQuestionShortTitles <- c()
    activeQuestionShortTitlesWithBadges <- c()
    activeQuestionPositions <- c()
    
    for (question in surveyData) {
      
      # skip section 0
      if ("Section 0" %in% question$tags) next
      
      # skip sections that are not selected
      if (length(intersect(filters()$sections, question$tags)) == 0) next
      
      # skip free text questions
      if (question$type == "FreeText") next
      
      # check if question tags and active filters do match
      if (length(intersect(filters()$pathogens, question$tags)) == 0) next
      
      if (length(intersect(filters()$resistances, question$tags)) == 0) next
      
      if (length(intersect(filters()$culture_materials, question$tags)) == 0) next
      
      # question has to be taken -> append titles to vectors
      activeQuestionTitles <- c(activeQuestionTitles, question[["title"]])
      activeQuestionShortTitles <- c(activeQuestionShortTitles, question[["short_title"]])
      
      # Add short title with badges
      formattedShortTitle <- formatShortTitleWithBadges(question[["short_title"]], toString(question$tags))
      activeQuestionShortTitlesWithBadges <- c(activeQuestionShortTitlesWithBadges, formattedShortTitle)
      
      # Add position
      activeQuestionPositions <- c(activeQuestionPositions, ifelse(is.null(question[["position"]]), 9999, question[["position"]]))
      
    }
    
    # Sort by position
    if (length(activeQuestionPositions) > 0) {
      sortOrder <- order(activeQuestionPositions)
      activeQuestionTitles <- activeQuestionTitles[sortOrder]
      activeQuestionShortTitles <- activeQuestionShortTitles[sortOrder]
      activeQuestionShortTitlesWithBadges <- activeQuestionShortTitlesWithBadges[sortOrder]
    }
    
    return(list(activeQuestionTitles, activeQuestionShortTitles, activeQuestionShortTitlesWithBadges))
    
  }
  
  
  ## Insight ----
  mod_insight_server("insight",
    it1 = it1, it2 = it2, it2_2 = it2_2, it3 = it3,
    it3_ast = it3_ast, it3_wgt = it3_wgt,
    selected_tab = insightSelectedTab,
    insight_filters = insight_filters,
    sync_activation = insight_filters_mod$syncActivation
  )

}

# run
shinyApp(ui = ui, server = server)
