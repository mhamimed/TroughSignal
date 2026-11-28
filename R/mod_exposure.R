#--- mod_exposure.R ----------------------------------------------------------
#--- Page 2: where does a Ctrough,C1 fall? One band per molecule, split at the
#--- quartile cut-offs, with the current patient (from the risk-stratification tool) marked.
#--- Answers the clinician question "is my patient Q1, Q2, Q3 or Q4?".

mod_exposure_ui <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("Exposure map",
                "Cycle-1 trough concentration quartiles by molecule (within-molecule, equal-frequency cut). The current patient from the risk-stratification tool is marked."),
    uiOutput(ns("patient")),
    div(class = "big-title", "Observed numbers summarized from the PIONeeR study"),
    div(class = "big-sub", "Quartile bands and patient counts below describe the PIONeeR cohort; they are not model predictions."),
    div(class = "panel",
        div(class = "panel-title", "Quartile bands"),
        div(class = "panel-sub", "Coloured bands span the observed Ctrough,C1 range of each quartile in PIONeeR."),
        plotOutput(ns("map"), height = "380px")),
    div(class = "panel",
        div(class = "panel-title", "Quartile cut-offs and observed ranges (mg/L) from PIONeeR study"),
        uiOutput(ns("table")),
        div(class = "note", "Pembrolizumab includes patients on pembrolizumab alone and with chemotherapy. Nivolumab and atezolizumab quartiles contain 9-10 patients each: read them as indicative.")
    )
  )
}

mod_exposure_server <- function(id, rv, b) {
  moduleServer(id, function(input, output, session) {

    #--- Task: current patient banner ---------------------------------------
    output$patient <- renderUI({
      p <- rv$patient
      if (is.null(p))
        return(div(class = "note", "No patient yet - enter a molecule and a Ctrough,C1 in the Risk-stratification tool to see where it falls."))
      cu <- b$cutoffs[[p$drug]]
      nxt <- if (p$q < 4) sprintf("Next quartile starts at %s mg/L.", cu[p$q]) else "Highest quartile reached."
      div(class = "q-tile",
          div(class = "q-badge", style = sprintf("background:%s", QUART_COLORS[p$q]), QUART_SHORT[p$q]),
          div(div(class = "q-title", sprintf("%s - %.1f mg/L - %s", p$drug, p$conc, QUART_LABELS[p$q])),
              div(class = "q-sub", nxt)))
    })

    #--- Task: band chart ---------------------------------------------------------
    output$map <- renderPlot({
      rows <- list()
      for (d in names(b$cutoffs)) {
        o  <- b$quartile_obs[[d]]; cu <- b$cutoffs[[d]]
        edges <- c(min(o$min), cu, max(o$max))
        rows[[d]] <- data.frame(drug = d, q = 1:4, xmin = edges[1:4], xmax = edges[2:5], n = o$n,
                                stringsAsFactors = FALSE)
      }
      df <- do.call(rbind, rows)
      df$drug <- factor(df$drug, levels = names(b$cutoffs))
      df$qlab <- factor(QUART_SHORT[df$q], levels = QUART_SHORT)
      df$xmid <- (df$xmin + df$xmax) / 2
      g <- ggplot2::ggplot(df) +
        ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = qlab),
                           colour = "white", linewidth = 1, alpha = 0.9) +
        ggplot2::geom_text(ggplot2::aes(x = xmid, y = 0.5, label = qlab), colour = "white", fontface = "bold", size = 4.2) +
        ggplot2::facet_wrap(~drug, ncol = 1, scales = "free_x") +
        ggplot2::scale_fill_manual(values = stats::setNames(QUART_COLORS, QUART_SHORT), name = "Quartile") +
        ggplot2::scale_y_continuous(NULL, breaks = NULL, expand = c(0, 0), limits = c(0, 1.25)) +
        ggplot2::labs(x = "Ctrough, C1 (mg/L)") +
        theme_ts() + ggplot2::theme(panel.grid = ggplot2::element_blank())

      p <- rv$patient
      if (!is.null(p)) {
        pd <- data.frame(drug = factor(p$drug, levels = names(b$cutoffs)), x = p$conc)
        g <- g +
          ggplot2::geom_vline(data = pd, ggplot2::aes(xintercept = x), colour = "#101828", linewidth = 0.9) +
          ggplot2::geom_point(data = pd, ggplot2::aes(x = x, y = 1.12), shape = 25, size = 4, fill = "#101828", colour = "#101828") +
          ggplot2::geom_text(data = pd, ggplot2::aes(x = x, y = 1.2, label = sprintf("%.1f", x)), size = 3.6, vjust = 0)
      }
      g
    }, res = 110)

    #--- Task: cut-off table ---------------------------------------------------------
    output$table <- renderUI({
      rows <- lapply(names(b$cutoffs), function(d) {
        cu <- b$cutoffs[[d]]; o <- b$quartile_obs[[d]]
        data.frame(
          Molecule = d,
          `Q1 (lowest)` = sprintf("< %s", cu[1]),
          Q2 = sprintf("%s - <%s", cu[1], cu[2]),
          Q3 = sprintf("%s - <%s", cu[2], cu[3]),
          `Q4 (reference)` = sprintf("\u2265 %s", cu[3]),
          `Observed range` = sprintf("%.1f - %.1f", min(o$min), max(o$max)),
          N = sum(o$n), check.names = FALSE, stringsAsFactors = FALSE)
      })
      df <- do.call(rbind, rows)
      html_table(df, highlight = if (!is.null(rv$patient)) match(rv$patient$drug, df$Molecule))
    })
  })
}
