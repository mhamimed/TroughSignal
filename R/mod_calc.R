#--- mod_calc.R --------------------------------------------------------------
#--- Page 1: risk-stratification tool (v1.0.4: input checks, values capped to the PIONeeR range, early progression labelled exploratory).
#--- Inputs  : molecule + Ctrough,C1 (required) and 7 baseline covariates.
#--- Outputs : exposure quartile, predicted PFS (median, probabilities, curve),
#---           early-progression risk, and a "what if" table for Q1-Q4.
#--- Missing covariates can be imputed with the study median (mode for
#--- categorical variables) - switch in the Patient panel.
#--- Writes the current patient into rv$patient (read by the Exposure map).

PDL1_CHOICES  <- c("Not provided" = "", "\u22651%" = "\u22651%", "<1%" = "<1%")
LINE_CHOICES  <- c("Not provided" = "", "1st line" = "1st line", "2nd line or higher" = "2nd line or higher")
ECOG_CHOICES  <- c("Not provided" = "", "0" = "0", "1" = "1")

#--- Task: label with the covariate name, unit and the models that use it ----
cov_label <- function(v) {
  info <- VAR_INFO[[v]]
  lab  <- if (nzchar(info$unit)) sprintf("%s (%s)", info$label, info$unit) else info$label
  tagList(lab, src_tag(info$used))
}

mod_calc_ui <- function(id, b) {
  ns <- NS(id)
  drugs <- names(b$cutoffs)
  tagList(
    page_header("Risk-stratification tool",
                "Estimated risk of early progression and progression-free survival for patients with these characteristics, from the Cycle-1 trough of an anti-PD-(L)1 antibody in advanced NSCLC.",
                right = actionButton(ns("example"), "Load example", class = "btn btn-outline-primary btn-sm")),

    div(class = "calc-grid",

      #--- row 1: exposure box + patient covariates side by side ----------------
      div(class = "calc-inputs",
        div(class = "panel panel-exposure",
          div(class = "panel-title", span(class = "step-no", "1"), "Exposure"),
          div(class = "panel-sub", "Required: molecule and Cycle-1 trough."),
          selectInput(ns("drug"), "Molecule",
                      choices = c("Select a molecule" = "", drugs), width = "100%"),
          numericInput(ns("conc"), "Ctrough, C1 (mg/L)", value = NA, min = 0, max = HARD_LIMITS$CONC[2], step = 0.1, width = "100%"),
          uiOutput(ns("conc_hint"))
        ),
        div(class = "panel panel-cov",
          div(class = "panel-title", span(class = "step-no", "2"), "Patient covariates"),
          div(class = "panel-sub", "Important: line of treatment, PD-L1 expression and albumin are strong prognostic factors. Please enter them to get an appropriate prediction. Any field left empty will be imputed."),
          div(class = "cov-grid",
            selectInput(ns("line"),  cov_label("LINE"),  choices = LINE_CHOICES, width = "100%"),
            selectInput(ns("pdl1"),  cov_label("PDL1S"), choices = PDL1_CHOICES, width = "100%"),
            numericInput(ns("albu"), cov_label("ALBU"),  value = NA, min = HARD_LIMITS$ALBU[1], max = HARD_LIMITS$ALBU[2], step = 0.1, width = "100%"),
            selectInput(ns("ecog"),  cov_label("ECOG"),  choices = ECOG_CHOICES, width = "100%"),
            numericInput(ns("nlr"),  cov_label("NLR"),   value = NA, min = HARD_LIMITS$NLR[1], max = HARD_LIMITS$NLR[2], step = 0.1, width = "100%"),
            numericInput(ns("asat"), cov_label("ASAT"),  value = NA, min = HARD_LIMITS$ASAT[1], max = HARD_LIMITS$ASAT[2], step = 1, width = "100%"),
            numericInput(ns("alat"), cov_label("ALAT"),  value = NA, min = HARD_LIMITS$ALAT[1], max = HARD_LIMITS$ALAT[2], step = 1, width = "100%")
          ),
          div(class = "cov-foot",
            checkboxInput(ns("impute"),
                          "Impute missing covariates with the study median (mode for categorical)", TRUE),
            actionButton(ns("clear"), "Clear", class = "btn btn-outline-secondary btn-sm")),
          uiOutput(ns("impute_note"))
        )
      ),

      #--- rows 2-4: rings, plots, tables (see output$results) -------------------
      div(class = "calc-results", uiOutput(ns("results")))
    )
  )
}

mod_calc_server <- function(id, rv, b) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #--- Task: start from the saved defaults ---------------------------------
    observeEvent(TRUE, once = TRUE, {
      updateCheckboxInput(session, "impute", value = isTRUE(rv$settings$impute))
    })

    #--- Task: clear every input ---------------------------------------------
    observeEvent(input$clear, {
      updateSelectInput(session, "drug", selected = "")
      updateNumericInput(session, "conc", value = NA)
      for (k in c("line", "pdl1", "ecog")) updateSelectInput(session, k, selected = "")
      for (k in c("albu", "nlr", "asat", "alat")) updateNumericInput(session, k, value = NA)
    })

    #--- Task: example patient (v1.0.4: with covariates, all inside the PIONeeR range) ----------
    observeEvent(input$example, {
      updateSelectInput(session, "drug", selected = names(b$cutoffs)[1])
      updateNumericInput(session, "conc", value = 9.5)
      updateSelectInput(session, "line", selected = "2nd line or higher")
      updateSelectInput(session, "pdl1", selected = "<1%")
      updateNumericInput(session, "albu", value = 35)
      updateSelectInput(session, "ecog", selected = "1")
      updateNumericInput(session, "nlr",  value = 5)
      updateNumericInput(session, "asat", value = 25)
      updateNumericInput(session, "alat", value = 20)
    })

    #--- Task: hint under Ctrough (cut-offs of the chosen molecule) -----------
    output$conc_hint <- renderUI({
      if (!is_str(input$drug)) return(div(class = "hint", "Choose a molecule to see its quartile cut-offs."))
      cu <- b$cutoffs[[input$drug]]
      div(class = "hint",
          sprintf("Quartile cut-offs for %s: %s mg/L.", input$drug,
                  paste(format(cu), collapse = " / ")))
    })

    output$impute_note <- renderUI({
      if (isTRUE(input$impute))
        div(class = "note", "Blank covariates are replaced by the study median / most frequent level and flagged as imputed in the results.")
      else
        div(class = "note note-warn", "Imputation is off: a prediction needs every covariate of its model.")
    })

    #--- Task: patient is usable when molecule and Ctrough are given -----------
    valid <- reactive(is_str(input$drug) && is_num(input$conc))

    #--- Task: typed values as a list, and the check of impossible values (no prediction if any)
    raw_inputs <- reactive(list(LINE = input$line, PDL1S = input$pdl1, ALBU = input$albu,
                                ECOG = input$ecog, NLR = input$nlr, ASAT = input$asat, ALAT = input$alat))
    errs <- reactive(input_errors(raw_inputs(), input$conc))
    usable <- reactive(valid() && !length(errs()))

    #--- PFS probability horizons come from Settings
    horizons <- reactive({
      h <- sort(as.numeric(rv$settings$horizons))
      if (!length(h)) 12 else h
    })

    #--- Task: everything computed for the current patient ----------------------
    calc <- reactive({
      req(usable())
      q   <- assign_quartile(input$drug, input$conc, b$cutoffs)
      rs  <- resolve_inputs(raw_inputs(), isTRUE(input$impute), b)

      tmax  <- rv$settings$curve_months %||% 36
      tgrid <- seq(0.25, tmax, length.out = 120)
      th    <- pfs_draws(b, 1000)

      pfs <- if (!length(rs$missing_pfs))
        lapply(1:4, function(k) pfs_predict(b, rs$values, k, th, horizons(), tgrid)) else NULL
      ep  <- if (!length(rs$missing_ep))
        do.call(rbind, lapply(1:4, function(k) ep_predict(b, rs$values, k))) else NULL

      list(drug = input$drug, conc = input$conc, q = q, rs = rs, pfs = pfs, ep = ep, tmax = tmax)
    })

    #--- Task: share the patient with the Exposure map --------------------------
    observe({
      if (!usable()) { rv$patient <- NULL; return() }
      rv$patient <- list(drug = input$drug, conc = input$conc,
                         q = assign_quartile(input$drug, input$conc, b$cutoffs))
    })

    #--- Task: warnings (out of range, small groups, missing) ---------------------
    notes <- reactive({
      cc <- calc(); out <- list()
      rg <- quartile_range(b, cc$drug, 1); hi <- quartile_range(b, cc$drug, 4)
      lo_all <- rg[1]; hi_all <- hi[2]
      if (cc$conc < lo_all || cc$conc > hi_all)
        out <- c(out, list(sprintf("Ctrough,C1 (%.1f mg/L) is outside the range observed for %s in PIONeeR (%.1f - %.1f mg/L): the quartile is extrapolated.",
                                   cc$conc, cc$drug, lo_all, hi_all)))
      for (v in names(cc$rs$capped)) {
        r <- b$ranges[[v]]
        out <- c(out, list(sprintf("%s = %s is outside the range seen in PIONeeR (%s - %s). The prediction uses %s, the nearest limit of that range.",
                                   VAR_INFO[[v]]$label, format(signif(cc$rs$capped[[v]], 4)), format(signif(r[1], 4)), format(signif(r[2], 4)),
                                   format(signif(cc$rs$values[[v]], 4)))))
      }
      if (length(cc$rs$missing_pfs))
        out <- c(out, list(paste("PFS not computed - missing:", paste(vapply(VAR_INFO[cc$rs$missing_pfs], function(z) z$label, ""), collapse = ", "))))
      if (length(cc$rs$missing_ep))
        out <- c(out, list(paste("Early progression not computed - missing:", paste(vapply(VAR_INFO[cc$rs$missing_ep], function(z) z$label, ""), collapse = ", "))))
      out
    })

    #--- Task: results page ---------------------------------------------------------
    output$results <- renderUI({
      if (valid() && length(errs()))
        return(div(class = "note note-error",
                   div(style = "font-weight:600;margin-bottom:4px;", "No prediction: please correct the value(s) below."),
                   lapply(errs(), function(e) div(e))))
      if (!valid())
        return(div(class = "empty-state",
          div(class = "empty-ico", HTML(ICONS$calc)),
          h3("Start with a molecule and a Ctrough,C1"),
          p("The exposure quartile, the predicted PFS and the early-progression risk appear here as soon as both are filled in. Other covariates are optional. Use Load example to see how it looks.")))

      cc <- calc(); q <- cc$q
      rg <- quartile_range(b, cc$drug, q)
      cu <- b$cutoffs[[cc$drug]]
      band_txt <- if (q == 1) sprintf("< %s mg/L", cu[1]) else if (q == 4) sprintf("\u2265 %s mg/L", cu[3]) else
        sprintf("%s - %s mg/L", cu[q - 1], cu[q])

      tagList(
        #--- exposure tile ----------------------------------------------------
        div(class = "q-tile",
          div(class = "q-badge", style = sprintf("background:%s", QUART_COLORS[q]), QUART_SHORT[q]),
          div(div(class = "q-title", sprintf("%s exposure - %s", QUART_LABELS[q], cc$drug)),
              div(class = "q-sub", sprintf("Ctrough,C1 %.1f mg/L  |  quartile range %s  |  %s", cc$conc, band_txt,
                                           c("lowest exposure, highest observed risk", "below-median exposure",
                                             "above-median exposure", "highest exposure, reference group")[q])))),

        #--- stat cards --------------------------------------------------------
        uiOutput(ns("cards")),

        #--- plots ---------------------------------------------------------------
        if (!is.null(cc$pfs) || !is.null(cc$ep))
          div(class = "plot-grid",
            div(class = "panel", div(class = "panel-title", "Predicted progression-free survival"),
                div(class = "panel-sub", "Solid line and band: this exposure group (95% interval). Thin lines: same covariates in the other groups."),
                plotOutput(ns("pfs_plot"), height = "360px")),
            div(class = "panel", div(class = "panel-title", "Early progression risk by quartile (exploratory)"),
                div(class = "panel-sub", "Progression within 16 weeks, same covariates, 95% interval. Exploratory: this model was not validated in an independent cohort."),
                plotOutput(ns("ep_plot"), height = "360px"))),

        #--- scenario table ---------------------------------------------------------
        if (!is.null(cc$pfs) || !is.null(cc$ep))
          div(class = "panel", div(class = "panel-title", "Same covariates, other exposure group"),
              div(class = "panel-sub", "Only the exposure quartile changes; all other covariates stay as below. This shows an association, not the effect of changing the dose."),
              uiOutput(ns("scen_table"))),

        #--- covariates used --------------------------------------------------------------
        div(class = "panel", div(class = "panel-title", "Covariates used"),
            uiOutput(ns("cov_table"))),

        if (length(notes()))
          div(class = "note note-warn", lapply(notes(), function(n) div(n))),

        div(class = "disclaimer",
            "Research tool - not validated for clinical decision-making. Estimates describe patients with these characteristics, not what will happen to one individual. Models were fitted on the PIONeeR cohort (n = ",
            b$ep_q$n, " with Ctrough,C1). In an independent cohort of ", EXT_VAL$n, " pembrolizumab-treated patients the PFS model reached a C-index of ",
            sprintf("%.2f (95%% CI %.2f-%.2f)", EXT_VAL$c_index, EXT_VAL$c_lo, EXT_VAL$c_hi),
            " (moderate discrimination). The early-progression model could not be validated (AUC ", sprintf("%.2f", EXT_VAL$ep_auc), ", only ", EXT_VAL$ep_events,
            " events): treat it as exploratory. Exposure is an integrative marker of disease severity, not a target for dose adjustment.")
      )
    })

    #--- Task: key message + percentage rings + median PFS ---------------------------
    output$cards <- renderUI({
      cc <- calc(); q <- cc$q; col <- QUART_COLORS[q]
      rings <- list(); msg <- character()
      if (!is.null(cc$ep)) {
        e <- cc$ep[q, ]
        rings <- c(rings, list(ring_pct(e$p, col, "Early progression (exploratory)",
                     sprintf("within 16 weeks | 95%% CI %s - %s", fmt_pct(e$lo), fmt_pct(e$hi)))))
        msg <- c(msg, sprintf("about %s risk of early progression (exploratory)", fmt_pct(e$p)))
      }
      med <- NULL
      if (!is.null(cc$pfs)) {
        p <- cc$pfs[[q]]
        for (i in seq_len(nrow(p$at_times)))
          rings <- c(rings, list(ring_pct(p$at_times$est[i], col,
                       sprintf("Progression-free at %g months", p$at_times$month[i]),
                       sprintf("95%% CI %s - %s", fmt_pct(p$at_times$lo[i]), fmt_pct(p$at_times$hi[i])))))
        med <- div(class = "ring-card median-card",
                   div(class = "median-v", fmt_months(p$median)),
                   div(class = "ring-label", "Median PFS (months)"),
                   div(class = "ring-sub", sprintf("95%% CI %s - %s", fmt_months(p$median_ci[1]), fmt_months(p$median_ci[2]))))
        msg <- c(msg, sprintf("median PFS of %s months", fmt_months(p$median)))
      }
      if (!length(rings)) return(NULL)
      tagList(
        div(class = "key-msg", style = sprintf("border-left-color:%s;", col),
            span(class = "key-q", style = sprintf("background:%s;", col), QUART_SHORT[q]),
            span(sprintf("For patients with these characteristics and %s exposure: %s.",
                         tolower(QUART_LABELS[q]), paste(msg, collapse = ", ")))),
        div(class = "ring-row", rings, med))
    })

    #--- Task: PFS curve -----------------------------------------------------------------------
    output$pfs_plot <- renderPlot({
      cc <- calc(); req(cc$pfs); q <- cc$q
      cur <- do.call(rbind, lapply(cc$pfs, function(p) p$curve))
      cur$qlab <- factor(QUART_SHORT[cur$q], levels = QUART_SHORT)
      me  <- cc$pfs[[q]]$curve
      pts <- cc$pfs[[q]]$at_times
      ggplot2::ggplot() +
        ggplot2::geom_hline(yintercept = 0.5, linetype = "dashed", colour = "#98A2B3") +
        ggplot2::geom_line(data = cur[cur$q != q, ], ggplot2::aes(t, S, colour = qlab), linewidth = 0.6, alpha = 0.55) +
        ggplot2::geom_ribbon(data = me, ggplot2::aes(t, ymin = lo, ymax = hi), fill = QUART_COLORS[q], alpha = 0.18) +
        ggplot2::geom_line(data = me, ggplot2::aes(t, S), colour = QUART_COLORS[q], linewidth = 1.4) +
        ggplot2::geom_point(data = pts, ggplot2::aes(month, est), colour = QUART_COLORS[q], size = 3) +
        ggplot2::scale_colour_manual(values = stats::setNames(QUART_COLORS, QUART_SHORT), name = "Quartile") +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
        ggplot2::scale_x_continuous(breaks = seq(0, cc$tmax, by = 6)) +
        ggplot2::labs(x = "Time since treatment start (months)", y = "Progression-free survival") +
        theme_ts()
    }, res = 110)

    #--- Task: early progression by quartile --------------------------------------------------------
    output$ep_plot <- renderPlot({
      cc <- calc(); req(cc$ep); q <- cc$q
      d <- cc$ep; d$qlab <- factor(QUART_SHORT, levels = QUART_SHORT); d$cur <- d$q == q
      ggplot2::ggplot(d, ggplot2::aes(qlab, p, colour = qlab, alpha = cur)) +
        ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.18, linewidth = 0.9) +
        ggplot2::geom_point(size = 4) +
        ggplot2::geom_text(ggplot2::aes(label = fmt_pct(p)), nudge_x = 0.28, size = 3.6, show.legend = FALSE) +
        ggplot2::scale_colour_manual(values = stats::setNames(QUART_COLORS, QUART_SHORT), guide = "none") +
        ggplot2::scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.4), guide = "none") +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
        ggplot2::labs(x = "Ctrough,C1 quartile (within molecule)", y = "Probability of early progression") +
        theme_ts()
    }, res = 110)

    #--- Task: "what if" table ----------------------------------------------------------------------------
    output$scen_table <- renderUI({
      cc <- calc(); hz <- horizons()
      df <- data.frame(Quartile = c("Q1 (lowest)", "Q2", "Q3", "Q4 (reference)"),
                       stringsAsFactors = FALSE)
      if (!is.null(cc$pfs)) {
        df$`Median PFS (mo)` <- vapply(cc$pfs, function(p) fmt_months(p$median), "")
        for (i in seq_along(hz))
          df[[sprintf("PFS %g mo", hz[i])]] <- vapply(cc$pfs, function(p) fmt_pct(p$at_times$est[i]), "")
      }
      if (!is.null(cc$ep)) df$`Early progression (exploratory)` <- fmt_pct(cc$ep$p)
      html_table(df, highlight = cc$q)
    })

    #--- Task: covariates used (entered vs imputed) ------------------------------------------------------------
    output$cov_table <- renderUI({
      cc <- calc()
      df <- cc$rs$table
      df <- rbind(data.frame(Covariate = "Molecule / Ctrough,C1", Value = sprintf("%s / %.1f", cc$drug, cc$conc),
                             Unit = "mg/L", Source = "Entered", stringsAsFactors = FALSE), df)
      df$Used <- c("PFS, EP", vapply(names(VAR_INFO), function(v) paste(VAR_INFO[[v]]$used, collapse = ", "), ""))
      html_table(df, highlight = which(grepl("^Imputed|capped", df$Source)))
    })
  })
}
