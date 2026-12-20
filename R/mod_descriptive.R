#  Module Shiny : Analyses descriptives

mod_descriptive_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
              shiny::fluidRow(
                shinydashboard::box(title = shiny::tags$span(shiny::icon("chart-bar"), " Sélection des Variables"), 
                    status = "success", width = 4, solidHeader = TRUE,
                    shiny::uiOutput(ns("numVarSelect")),
                    shiny::checkboxInput(ns("selectAllNum"), 
                                  shiny::HTML("<span style='font-weight: 600;'><i class='fa fa-check-square'></i> Sélectionner toutes les variables numériques</span>"), 
                                  FALSE),
                    shiny::hr(style = "border-color: #ddd; margin: 20px 0;"),
                    shiny::tags$div(
                      style = "background-color: #f8f9fa; padding: 12px; border-radius: 6px; border-left: 4px solid #28a745;",
                      shiny::tags$h6(shiny::icon("calculator"), " Statistiques à calculer", 
                              style = "font-weight: bold; color: #155724; margin-bottom: 12px;"),
                      shiny::checkboxGroupInput(ns("descStats"), NULL,
                                         choices = list(
                                           "Moyenne" = "mean", 
                                           "Médiane" = "median", 
                                           "Écart-type" = "sd", 
                                           "Variance" = "var", 
                                           "CV (%)" = "cv", 
                                           "Minimum" = "min", 
                                           "Maximum" = "max", 
                                           "1er Quartile" = "q1", 
                                           "3ème Quartile" = "q3"
                                         ),
                                         selected = c("mean", "median", "sd", "cv")
                      )
                    ),
                    shiny::hr(style = "border-color: #ddd; margin: 20px 0;"),
                    shiny::uiOutput(ns("descFactorUI")),
                    shiny::hr(style = "border-color: #ddd; margin: 15px 0;"),
                    shiny::div(style = "background-color: #e8f4f8; border-left: 4px solid #17a2b8; padding: 10px; border-radius: 4px;",
                        shiny::fluidRow(
                          shiny::column(6,
                                 shiny::checkboxInput(ns("descRoundResults"), "Arrondir les résultats", value = FALSE)
                          ),
                          shiny::column(6,
                                 shiny::conditionalPanel(
              ns = ns,
                                   condition = "input.descRoundResults == true",
                                   shiny::numericInput(ns("descDecimals"), "Décimales :", value = 2, min = 0, max = 8, step = 1)
                                 )
                          )
                        )
                    ),
                    shiny::br(),
                    shiny::actionButton(ns("calcDesc"), 
                                 shiny::HTML("<i class='fa fa-calculator'></i> Calculer les statistiques"), 
                                 class = "btn-success btn-block btn-lg", 
                                 style = "font-weight: bold; box-shadow: 0 4px 6px rgba(0,0,0,0.1); transition: all 0.3s;"),
                    # Bouton de calcul sur le jeu COMPLET -- visible uniquement
                    # quand l'application est en mode hors-memoire (DuckDB)
                    shiny::conditionalPanel(
              ns = ns,
                      condition = "output.hstatBigData == true",
                      shiny::div(style = "margin-top:10px; padding:10px; background:#fff4e5; border:1px solid #ed6c02; border-radius:8px;",
                        shiny::tags$p(style = "margin:0 0 8px 0; font-size:12px; color:#7a4a1a;",
                          shiny::icon("database"),
                          shiny::HTML(" Les statistiques ci-dessus portent sur l'<b>échantillon</b>. Le bouton ci-dessous calcule les valeurs <b>exactes sur le jeu complet</b> (via DuckDB).")),
                        shiny::actionButton(ns("calcDescFull"),
                          shiny::HTML("<i class='fa fa-server'></i> Calculer sur le jeu complet"),
                          class = "btn-warning btn-block",
                          style = "font-weight:bold;"))
                    )
                ),
                shinydashboard::box(title = shiny::tags$span(shiny::icon("table"), " Résultats des Analyses Descriptives"), 
                    status = "success", width = 8, solidHeader = TRUE,
                    shiny::tags$div(
                      style = "background-color: #e8f5e9; padding: 12px; border-radius: 6px; margin-bottom: 15px; border-left: 4px solid #4caf50;",
                      shiny::tags$p(shiny::tagList(shiny::icon("info-circle"), " Les résultats s'afficheront ici après le calcul. Vous pouvez trier, filtrer et rechercher dans le tableau."),
                             style = "margin: 0; color: #2e7d32; font-size: 14px;")
                    ),
                    DT::DTOutput(ns("descResults")),
                    shiny::br(),
                    shiny::fluidRow(
                      shiny::column(6,
                             shiny::downloadButton(ns("downloadDesc"), 
                                            shiny::HTML("<i class='fa fa-file-csv'></i> Télécharger CSV"), 
                                            class = "btn-info btn-block", 
                                            style = "font-weight: 600; padding: 10px;")
                      ),
                      shiny::column(6,
                             shiny::downloadButton(ns("downloadDescExcel"), 
                                            shiny::HTML("<i class='fa fa-file-excel'></i> Télécharger Excel"), 
                                            class = "btn-success btn-block", 
                                            style = "font-weight: 600; padding: 10px;")
                      )
                    )
                )
              )
  )
}

mod_descriptive_server <- function(id, values) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

  # Analyse descriptives
  
  output$numVarSelect <- shiny::renderUI({
    shiny::req(values$filteredData)
    num_cols <- names(values$filteredData)[vapply(values$filteredData, is.numeric, logical(1))]
    if (length(num_cols) == 0) return(NULL)
    
    shiny::tagList(
      pickerInput(
        inputId = ns("numVars"),
        label = "Sélectionnez les variables numériques :", 
        choices = num_cols,
        multiple = TRUE,
        selected = num_cols[1:min(5, length(num_cols))],
        options = list(`actions-box` = TRUE, `live-search` = TRUE)
      ),
      shiny::div(style = "margin-top: 10px;",
          hstat_btn_tout(ns("selectAllNumVars"), 
                       class = "btn-sm", 
                       icon = shiny::icon("check-double")),
          hstat_btn_aucun(ns("deselectAllNumVars"), 
                       class = "btn-sm", 
                       icon = shiny::icon("times"),
                       style = "margin-left: 5px;")
      )
    )
  })
  
  shiny::observeEvent(input$selectAllNumVars, {
    num_cols <- names(values$filteredData)[vapply(values$filteredData, is.numeric, logical(1))]
    updatePickerInput(session, "numVars", selected = num_cols)
    shiny::showNotification("Toutes les variables sélectionnées", type = "message", duration = 2)
  })
  
  shiny::observeEvent(input$deselectAllNumVars, {
    updatePickerInput(session, "numVars", selected = character(0))
    shiny::showNotification("Toutes les variables désélectionnées", type = "message", duration = 2)
  })
  
  output$descFactorUI <- shiny::renderUI({
    shiny::req(values$filteredData)
    fac_cols <- get_all_factor_candidates(values$filteredData)
    shiny::tagList(
      pickerInput(ns("descFactors"), "Calcul par facteurs (optionnel)",
                  choices  = fac_cols,
                  multiple = TRUE,
                  options  = list(`actions-box` = TRUE, `live-search` = TRUE)),
      shiny::helpText(shiny::icon("info-circle"),
               " Tous types acceptés (facteur, texte, date, numérique <=30 niveaux).",
               " Laissez vide pour des descriptives globales.")
    )
  })
  
  shiny::observeEvent(input$selectAllNum, {
    shiny::req(values$filteredData)
    num_cols <- names(values$filteredData)[vapply(values$filteredData, is.numeric, logical(1))]
    if (input$selectAllNum) {
      updatePickerInput(session, "numVars", selected = num_cols)
    } else {
      updatePickerInput(session, "numVars", selected = character(0))
    }
  })
  
  shiny::observeEvent(input$calcDesc, {
    shiny::req(input$numVars)
    
    shiny::showNotification("Calcul en cours...", type = "message", duration = NULL, id = "calcProgress")
    
    tryCatch({
      stats_sel <- input$descStats
      
      make_summ_global <- function(df_in, num_vars, stats_sel) {
        summ_list <- lapply(num_vars, function(var) {
          x <- df_in[[var]]
          stats <- list()
          if ("mean" %in% stats_sel) stats$mean <- mean(x, na.rm = TRUE)
          if ("median" %in% stats_sel) stats$median <- stats::median(x, na.rm = TRUE)
          if ("sd" %in% stats_sel) stats$sd <- stats::sd(x, na.rm = TRUE)
          if ("var" %in% stats_sel) stats$var <- stats::var(x, na.rm = TRUE)
          if ("cv" %in% stats_sel) stats$cv <- calc_cv(x)
          if ("min" %in% stats_sel) stats$min <- min(x, na.rm = TRUE)
          if ("max" %in% stats_sel) stats$max <- max(x, na.rm = TRUE)
          if ("q1" %in% stats_sel) stats$q1 <- stats::quantile(x, 0.25, na.rm = TRUE)
          if ("q3" %in% stats_sel) stats$q3 <- stats::quantile(x, 0.75, na.rm = TRUE)
          
          data.frame(Facteurs = "Global", Variable = var, as.data.frame(stats), check.names = FALSE)
        })
        do.call(rbind, summ_list)
      }
      
      make_summ_grouped <- function(df_in, group_vars, num_vars, stats_sel) {
        results_list <- lapply(num_vars, function(var_name) {
          var_results <- df_in %>%
            dplyr::group_by(!!!ggplot2::syms(group_vars)) %>%
            dplyr::summarise(
              mean = if("mean" %in% stats_sel) mean(.data[[var_name]], na.rm = TRUE) else NA_real_,
              median = if("median" %in% stats_sel) stats::median(.data[[var_name]], na.rm = TRUE) else NA_real_,
              sd = if("sd" %in% stats_sel) stats::sd(.data[[var_name]], na.rm = TRUE) else NA_real_,
              var = if("var" %in% stats_sel) stats::var(.data[[var_name]], na.rm = TRUE) else NA_real_,
              cv = if("cv" %in% stats_sel) calc_cv(.data[[var_name]]) else NA_real_,
              min = if("min" %in% stats_sel) min(.data[[var_name]], na.rm = TRUE) else NA_real_,
              max = if("max" %in% stats_sel) max(.data[[var_name]], na.rm = TRUE) else NA_real_,
              q1 = if("q1" %in% stats_sel) stats::quantile(.data[[var_name]], 0.25, na.rm = TRUE) else NA_real_,
              q3 = if("q3" %in% stats_sel) stats::quantile(.data[[var_name]], 0.75, na.rm = TRUE) else NA_real_,
              .groups = "drop"
            ) %>%
            dplyr::mutate(Variable = var_name)
          
          return(var_results)
        })
        
        df_combined <- dplyr::bind_rows(results_list)
        
        selected_cols <- c(group_vars, "Variable", stats_sel)
        final_cols <- selected_cols[selected_cols %in% names(df_combined)]
        df_combined <- df_combined[, final_cols, drop = FALSE]
        
        return(df_combined)
      }
      
      if (!is.null(input$descFactors) && length(input$descFactors) > 0) {
        values$descStats <- make_summ_grouped(values$filteredData, input$descFactors, input$numVars, stats_sel)
      } else {
        values$descStats <- make_summ_global(values$filteredData, input$numVars, stats_sel)
      }
      
      shiny::removeNotification("calcProgress")
      shiny::showNotification("Statistiques calculées avec succès !", type = "message", duration = 3)
      
    }, error = function(e) {
      shiny::removeNotification("calcProgress")
      shiny::showNotification(hstat_err_fr(e, "Erreur"), type = "error", duration = 5)
    })
  })

  # NB : l'indicateur output$hstatBigData (mode hors-memoire) est defini une
  # seule fois, dans app_server.R.

  # Calcul des statistiques descriptives EXACTES sur le jeu complet (DuckDB)
  shiny::observeEvent(input$calcDescFull, {
    if (!identical(values$dataMode, "duckdb") || is.null(values$dbCon)) {
      shiny::showNotification("Le calcul sur jeu complet n'est disponible qu'en mode hors-mémoire.",
                       type = "warning")
      return(invisible(NULL))
    }
    if (is.null(input$numVars) || length(input$numVars) == 0) {
      shiny::showNotification("Sélectionnez au moins une variable numérique.", type = "warning")
      return(invisible(NULL))
    }
    stats_sel <- input$descStats
    if (is.null(stats_sel) || length(stats_sel) == 0) {
      shiny::showNotification("Sélectionnez au moins une statistique.", type = "warning")
      return(invisible(NULL))
    }
    tryCatch({
      shiny::withProgress(message = "Calcul exact sur le jeu complet (DuckDB)", value = 0.4, {
        if (!is.null(input$descFactors) && length(input$descFactors) > 0) {
          ck <- hstat_cache_key("desc_grouped", values$dbTable,
                                input$descFactors, input$numVars, stats_sel)
          values$descStats <- hstat_cache_get(ck, function()
            hstat_duckdb_describe_grouped(
              values$dbCon, values$dbTable, input$descFactors, input$numVars, stats_sel))
        } else {
          ck <- hstat_cache_key("desc_global", values$dbTable,
                                input$numVars, stats_sel)
          values$descStats <- hstat_cache_get(ck, function()
            hstat_duckdb_describe_global(
              values$dbCon, values$dbTable, input$numVars, stats_sel))
        }
        shiny::incProgress(1)
      })
      shiny::showNotification(
        trf("Statistiques exactes calculées sur le jeu complet (%s lignes).",
                format(values$fullNrow %||% 0, big.mark = " ")),
        type = "message", duration = 6)
    }, error = function(e) {
      shiny::showNotification(hstat_err_fr(e, "Calcul sur le jeu complet"),
                       type = "error", duration = 6)
    })
  })
  
  output$descResults <- DT::renderDT({
    shiny::req(values$descStats)
    
    use_round <- !is.null(input$descRoundResults) && input$descRoundResults
    dec <- if (use_round && !is.null(input$descDecimals)) input$descDecimals else 4
    
    DT::datatable(
      values$descStats, 
      options = list(
        scrollX = TRUE, 
        pageLength = 15,
        dom = 'Bfrtip',
        buttons = .hstat_dt_buttons("statistiques_descriptives"),
        language = list(
          search = "Rechercher :",
          lengthMenu = "Afficher _MENU_ lignes",
          info = "Affichage de _START_ à _END_ sur _TOTAL_ lignes",
          paginate = list(previous = "Précédent", `next` = "Suivant")
        )
      ),
      rownames = FALSE,
      class = 'cell-border stripe hover',
      filter = 'top'
    ) %>%
      DT::formatRound(columns = which(vapply(values$descStats, is.numeric, logical(1))), digits = dec, mark = " ")
  })
  
  output$downloadDesc <- shiny::downloadHandler(
    filename = function() {
      paste0("descriptives_", Sys.Date(), ".csv")
    },
    content = function(file) {
      hstat_ecrire_csv(values$descStats, file, row.names = FALSE)
      shiny::showNotification("Fichier CSV téléchargé !", type = "message", duration = 3)
    }
  )
  
  # L'ECRIVAIN COMMUN, pas une copie.
  output$downloadDescExcel <- hstat_classeur_handler(
    function() if (is.null(values$descStats)) NULL else
      list("Statistiques" = values$descStats),
    "descriptives")
  
  })
}
