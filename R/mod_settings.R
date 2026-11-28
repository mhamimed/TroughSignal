#--- mod_settings.R ----------------------------------------------------------
#--- Page 4: user preferences. Written into rv$settings and, on request,
#--- persisted to ~/.troughsignal_settings.R so they survive a restart.

RAIL_PRESETS <- c(
  "Slate"    = "#1E2430",
  "Midnight" = "#0F172A",
  "Charcoal" = "#22262B",
  "Navy"     = "#152B4A",
  "Teal"     = "#123B3A",
  "Plum"     = "#2B1F3A"
)

mod_settings_ui <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("Settings",
                "Preferences applied to the whole application.",
                right = div(class = "head-actions",
                            actionButton(ns("save"), "Save as default", class = "btn btn-primary btn-sm"),
                            actionButton(ns("reset"), "Reset", class = "btn btn-outline-secondary btn-sm"))),
    fluidRow(
      column(6,
        div(class = "panel",
          div(class = "panel-title", "Tool defaults"),
          div(class = "panel-sub", "Starting values of the Risk-stratification tool."),
          checkboxInput(ns("impute"), "Impute missing covariates with the study median", TRUE),
          checkboxGroupInput(ns("horizons"), "PFS probability shown at (months since treatment start)",
                             choices = c(6, 12, 18, 24), selected = c(6, 12), inline = TRUE),
          div(class = "hint", style = "margin:-4px 0 12px 0;",
              "One result card and one column of the quartile table per time point selected."),
          sliderInput(ns("curve_months"), "Length of the predicted PFS curve (months)",
                      min = 12, max = 60, value = 36, step = 6, width = "100%")
        )
      ),
      column(6,
        div(class = "panel",
          div(class = "panel-title", "Appearance"),
          div(class = "panel-sub", "Colour of the navigation rail."),
          uiOutput(ns("swatches")),
          div(class = "settings-row",
            textInput(ns("rail_hex"), "Custom colour (hex)", value = "#1E2430", width = "160px"),
            div(class = "rail-preview"))
        ),
        div(class = "panel",
          div(class = "panel-title", "Stored preferences"),
          div(class = "hint", "Saved to:"),
          div(class = "path-box", SETTINGS_FILE),
          uiOutput(ns("save_msg")))
      )
    )
  )
}

mod_settings_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {

    #--- Task: push the current settings into the widgets (once) ------------
    observeEvent(TRUE, once = TRUE, {
      s <- rv$settings
      updateCheckboxInput(session, "impute", value = s$impute)
      updateCheckboxGroupInput(session, "horizons", selected = s$horizons)
      updateSliderInput(session, "curve_months", value = s$curve_months)
      updateTextInput(session, "rail_hex", value = s$rail_color)
    })

    #--- Task: every widget writes straight into the shared settings --------
    observeEvent(input$impute,       rv$settings$impute       <- input$impute)
    observeEvent(input$curve_months, rv$settings$curve_months <- input$curve_months)
    observeEvent(input$horizons, {
      rv$settings$horizons <- if (length(input$horizons)) as.numeric(input$horizons) else 12
    }, ignoreNULL = FALSE)

    observeEvent(input$rail_hex, {
      hx <- trimws(input$rail_hex)
      if (grepl("^#?[0-9A-Fa-f]{6}$", hx)) {
        if (!startsWith(hx, "#")) hx <- paste0("#", hx)
        rv$settings$rail_color <- toupper(hx)
      }
    })

    output$swatches <- renderUI({
      div(class = "swatch-row",
        lapply(names(RAIL_PRESETS), function(nm) {
          col <- RAIL_PRESETS[[nm]]
          tags$button(type = "button", class = "swatch", title = nm,
            style = sprintf("background:%s", col),
            onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'});", session$ns("swatch"), col))
        }))
    })
    observeEvent(input$swatch, {
      rv$settings$rail_color <- input$swatch
      updateTextInput(session, "rail_hex", value = input$swatch)
    })

    observeEvent(input$save, {
      ok <- settings_save(rv$settings)
      output$save_msg <- renderUI(
        div(class = if (ok) "note note-ok" else "note note-warn",
            if (ok) paste("Saved", format(Sys.time(), "%H:%M:%S"))
            else "Could not write the settings file (permission?)."))
    })

    observeEvent(input$reset, {
      d <- default_settings()
      for (k in names(d)) rv$settings[[k]] <- d[[k]]
      updateCheckboxInput(session, "impute", value = d$impute)
      updateCheckboxGroupInput(session, "horizons", selected = d$horizons)
      updateSliderInput(session, "curve_months", value = d$curve_months)
      updateTextInput(session, "rail_hex", value = d$rail_color)
      output$save_msg <- renderUI(div(class = "note", "Back to factory defaults (not yet saved)."))
    })
  })
}
