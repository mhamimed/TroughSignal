#--- app.R -------------------------------------------------------------------
#--- TroughSignal - version 1.0.4
#--- Early Cycle-1 trough concentration of anti-PD-(L)1 antibodies as a
#--- predictor of progression in advanced NSCLC (PIONeeR).
#--- Shiny auto-sources every file in ./R  (fct_*, mod_*, utils_*).
#--- This file only wires the shell together: theme, rail, pages, shared store.

library(shiny)
library(bslib)
library(ggplot2)
library(scales)
library(jsonlite)

#--- Task: JS that keeps the active class on the rail -----------------------
RAIL_JS <- "
Shiny.addCustomMessageHandler('setActive', function(id){
  document.querySelectorAll('.nav-item').forEach(function(a){
    a.classList.toggle('active', a.id === id);
  });
});"

#--- Task: model bundle (coefficients + covariances, no patient data) ---------
BUNDLE <- load_bundle()

#--- UI ----------------------------------------------------------------------
ui <- tagList(
  tags$head(
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
    tags$script(HTML(RAIL_JS)),
    tags$title("TroughSignal")
  ),
  bslib::page(
    theme = app_theme(),
    uiOutput("dynamic_css"),          #--- rail colour chosen in Settings
    div(class = "app-shell",

      #--- left rail (navigation) ------------------------------------------
      app_sidebar(),

      #--- main content: one hidden tab per page ---------------------------
      div(class = "content",
        tabsetPanel(id = "main_tabs", type = "hidden",
          tabPanelBody("page_calc",     mod_calc_ui("calc", BUNDLE)),
          tabPanelBody("page_exposure", mod_exposure_ui("expo")),
          tabPanelBody("page_model",    mod_model_ui("mdl")),
          tabPanelBody("page_settings", mod_settings_ui("sett"))
        )
      )
    )
  )
)

#--- SERVER ------------------------------------------------------------------
server <- function(input, output, session) {

  #--- Task: shared store, written by the modules --------------------------
  rv <- reactiveValues(
    patient  = NULL,                  #--- current patient (drug, conc, quartile)
    settings = settings_load()        #--- from ~/.troughsignal_settings.R
  )

  #--- Task: mount the pages ------------------------------------------------
  mod_calc_server("calc",     rv, BUNDLE)
  mod_exposure_server("expo", rv, BUNDLE)
  mod_model_server("mdl",     BUNDLE)
  mod_settings_server("sett", rv)

  #--- Task: apply the rail colour chosen in Settings ----------------------
  output$dynamic_css <- renderUI({
    col <- rv$settings$rail_color %||% "#1E2430"
    tags$style(HTML(sprintf(":root{--rail-bg:%s;--rail-bg-2:%s;}", col, darken_hex(col, 0.72))))
  })

  #--- Task: navigation from the rail ---------------------------------------
  observeEvent(input$nav_page, {
    updateTabsetPanel(session, "main_tabs", selected = input$nav_page)
    session$sendCustomMessage("setActive", input$nav_page)
  })
}

shinyApp(ui, server)
