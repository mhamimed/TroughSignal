#--- mod_model.R -------------------------------------------------------------
#--- Page 3: what is inside the app - model specification, coefficients and
#--- APPARENT performance (fitted and evaluated on the same patients, not
#--- cross-validated).

mod_model_ui <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("Model & performance",
                "Final models behind the risk-stratification tool, as fitted on the PIONeeR cohort."),
    uiOutput(ns("meta")),
    tabsetPanel(id = ns("tabs"), type = "tabs",
      tabPanel("PFS (time to event)",
        div(style = "height:14px;"),
        div(class = "panel",
          div(class = "panel-title", "Log-normal accelerated failure-time model"),
          div(class = "panel-sub", "Effect = time ratio on PFS (exp(coef)); below 1 means shorter PFS than the reference. Reference: Q4, 1st line, PD-L1 \u22651%."),
          uiOutput(ns("pfs_table")),
          div(class = "note", "S(t) = 1 - \u03A6((ln t - \u03BC) / \u03C3), with \u03BC the linear predictor (months) and \u03C3 the scale. Median PFS = exp(\u03BC).")
        )
      ),
      tabPanel("Early progression (binary)",
        div(style = "height:14px;"),
        fluidRow(
          column(7, div(class = "panel",
            div(class = "panel-title", "Logistic regression - progression within 16 weeks"),
            div(class = "panel-sub", "Effect = odds ratio; above 1 means a higher odds of early progression. Reference: Q4, 1st line, PD-L1 \u22651%, ECOG 0."),
            uiOutput(ns("ep_table")))),
          column(5, div(class = "panel",
            div(class = "panel-title", "Calibration (deciles of predicted risk)"),
            div(class = "panel-sub", "Apparent calibration, same data as the fit."),
            plotOutput(ns("calib"), height = "300px")))
        )
      ),
      tabPanel("External validation",
        div(style = "height:14px;"),
        div(class = "panel",
          div(class = "panel-title", "Independent cohort (AP-HM, pembrolizumab alone or with chemotherapy, n = 87)"),
          div(class = "panel-sub", "Models were applied without any refitting. Data lock 31 December 2025. Details are in the Supplementary Material of the article."),
          uiOutput(ns("ext_table")),
          div(class = "note", "Early progression: only 11 events in 86 patients, so the result is very imprecise. The early-progression model is not validated and is shown as exploratory. The PFS model separated the lowest exposure quartile (Q1) from the others: observed hazard ratio 2.29 (95% CI 1.33-3.93), inside the model-predicted interval 0.85-2.78.")
        )
      ),
      tabPanel("About & limitations",
        div(style = "height:14px;"),
        div(class = "panel",
          div(class = "panel-title", "How to read the predictions"),
          tags$ul(
            tags$li("Exposure is the Cycle-1 trough concentration (Ctrough,C1), expressed as a quartile within each molecule (pembrolizumab with or without chemotherapy, nivolumab, atezolizumab)."),
            tags$li("Low early exposure behaves as a marker of disease severity and fast antibody clearance, not as a dosing target."),
            tags$li("Models were fitted on a single real-world cohort. Performance on the other pages is apparent and probably optimistic. The PFS model was checked in an independent cohort (see the External validation tab): moderate discrimination, C-index 0.65. The early-progression model could not be validated and is exploratory."),
            tags$li("Nivolumab and atezolizumab contribute 37 and 38 patients: the pooled model assumes the same quartile effect for the three molecules."),
            tags$li("Missing covariates are replaced by the study median (mode for categorical variables) when imputation is on; this pulls predictions toward the cohort average."),
            tags$li("Not validated for clinical decision-making."),
            tags$li("Values outside the range seen in PIONeeR are not extrapolated: the prediction uses the nearest limit of that range and says so. Impossible values (for example a negative number) stop the prediction.")
          )
        ),
        div(class = "panel",
            div(class = "panel-title", "Credits"),
            p("This application was designed and coded by Mourad HAMIMED, supported by the Claude large language model (Anthropic).")
        )
      )
    )
  )
}



mod_model_server <- function(id, b) {
  moduleServer(id, function(input, output, session) {

    output$meta <- renderUI({
      div(class = "stat-row", style = "margin-bottom:6px;",
        stat_card("PFS model - patients", b$pfs$n, sprintf("%d progression / death events", b$pfs$events)),
        stat_card("PFS model - C-index", sprintf("%.2f", b$pfs$cindex), "apparent (development)"),
        stat_card("PFS model - external C-index", sprintf("%.2f", EXT_VAL$c_index), sprintf("n = %d, 95%% CI %.2f-%.2f", EXT_VAL$n, EXT_VAL$c_lo, EXT_VAL$c_hi)),
        stat_card("Early-progression model - patients", b$ep_q$n, sprintf("%d early progressors", b$ep_q$events)),
        stat_card("Early-progression model - AUC", sprintf("%.2f", b$ep_q$auc), "apparent (development)"),
        stat_card("Early-progression model - external AUC", sprintf("%.2f", EXT_VAL$ep_auc), sprintf("not validated (%d events)", EXT_VAL$ep_events)))
    })

    output$ext_table <- renderUI({
      df <- data.frame(
        Measure = c("PFS model: C-index", "PFS model: calibration slope (ideal 1)",
                    "PFS model: median PFS, Q1 (months)", "PFS model: median PFS, other quartiles (months)",
                    "PFS model: hazard ratio Q1 vs other",
                    "Early-progression model: AUC", "Early-progression model: mean predicted vs observed risk",
                    "Early-progression model: calibration slope (ideal 1)"),
        `Development (apparent)` = c(sprintf("%.2f", EXT_VAL$c_dev), "-", "-", "-", "-", sprintf("%.2f", EXT_VAL$ep_auc_dev), "-", "-"),
        `External cohort` = c(sprintf("%.2f (%.2f-%.2f)", EXT_VAL$c_index, EXT_VAL$c_lo, EXT_VAL$c_hi), EXT_VAL$slope,
                              "observed 6.4 (4.4-14.1) | predicted 8.7 (4.5-17.5)",
                              "observed 21.2 (13.3-not reached) | predicted 14.5 (9.2-24.2)",
                              "observed 2.29 (1.33-3.93) | predicted 1.48 (0.85-2.78)",
                              sprintf("%.2f (%.2f-%.2f), %d events", EXT_VAL$ep_auc, EXT_VAL$ep_lo, EXT_VAL$ep_hi, EXT_VAL$ep_events),
                              sprintf("%s predicted vs %s observed", EXT_VAL$ep_pred, EXT_VAL$ep_obs), EXT_VAL$ep_slope),
        check.names = FALSE, stringsAsFactors = FALSE)
      html_table(df)
    })

    output$pfs_table <- renderUI(html_table(coef_table(b$pfs, "Time ratio", with_scale = TRUE)))
    output$ep_table  <- renderUI(html_table(coef_table(b$ep_q, "Odds ratio")))

    output$calib <- renderPlot({
      cb <- b$ep_q$calib
      ggplot2::ggplot(cb, ggplot2::aes(pred, obs)) +
        ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#98A2B3") +
        ggplot2::geom_point(colour = "#2563EB", size = 3) +
        ggplot2::geom_line(colour = "#2563EB", alpha = 0.5) +
        ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
        ggplot2::labs(x = "Predicted probability", y = "Observed proportion") +
        theme_ts()
    }, res = 110)
  })
}
