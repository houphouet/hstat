# Module Shiny : Deep Learning, deux moteurs 100 % R (neuralnet, et torch en option).

mod_dl_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(id = ns("dlTabs"),
      # MLP (tabulaire)
      shiny::tabPanel(shiny::tagList(shiny::icon("brain"), " Réseau de neurones (MLP)"),
        shiny::div(style = "padding-top:12px;"),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("sliders"), " Configuration"), status = "primary",
              width = 4, solidHeader = TRUE, collapsible = TRUE,
              shiny::selectInput(ns("dlEngine"), "Moteur",
                choices = c("neuralnet (R natif, toujours disponible)" = "neuralnet",
                            "torch (profond, si installé)" = "torch")),
              shiny::uiOutput(ns("dlEngineNote")),
              shiny::uiOutput(ns("dlDoc")),
              shiny::selectInput(ns("dlTarget"), "Variable cible (à prédire)", choices = NULL),
              shiny::uiOutput(ns("dlTaskInfo")),
              shiny::selectizeInput(ns("dlPreds"), "Variables explicatives", choices = NULL,
                             multiple = TRUE),
              hstat_nn_ui(ns, "dl"),
              hstat_partition_ui(ns, "dl"),
              shiny::numericInput(ns("dlSeed"), "Graine aléatoire",
                                  value = 123, min = 1, step = 1),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'torch'", ns("dlEngine")),
                shiny::fluidRow(
                  shiny::column(4, shiny::numericInput(ns("dlEpochs"), "Époques",
                                         value = 100, min = 10, max = 2000, step = 10)),
                  shiny::column(4, shiny::numericInput(ns("dlLr"), "Taux d'apprentissage",
                                         value = 0.01, min = 0.0001, max = 1, step = 0.005)),
                  shiny::column(4, shiny::numericInput(ns("dlBatch"), "Taille de lot",
                                         value = 64, min = 8, max = 4096, step = 8)))),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'neuralnet'", ns("dlEngine")),
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput(ns("dlAct"), "Activation",
                           choices = c("Logistique" = "logistic", "Tangente hyp." = "tanh"))),
                  shiny::column(6, shiny::numericInput(ns("dlStepmax"), "Itérations max",
                                         value = 100000, min = 10000, max = 1e6, step = 10000)))),
              shiny::actionButton(ns("dlRun"), "Entraîner le réseau",
                           icon = shiny::icon("play"), class = "btn-primary"),
              shiny::tags$small(style = "color:#6b7280; display:block; margin-top:8px;",
                trf("Prédicteurs standardisés automatiquement (indispensable aux réseaux de neurones). Au-delà de %s lignes, entraînement sur échantillon (HSTAT_ML_MAX_N).",
                        format(HSTAT_ML_MAX_N, big.mark = " ")))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-area"), " Diagnostic du réseau"),
              status = "success", width = 8, solidHeader = TRUE,
              withSpinner(shiny::plotOutput(ns("dlPlot"), height = "420px")),
              shiny::tabsetPanel(
                shiny::tabPanel("Téléchargement", shiny::div(style = "padding-top:10px;",
                         hstat_export_plot_ui(ns, "dlPl", theme = FALSE))),
                shiny::tabPanel("Apparence", shiny::div(style = "padding-top:10px;",
                         hstat_plot_opts_ui(ns, "dlO")))))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("table"), " Métriques & interprétation"),
              status = "info", width = 6, solidHeader = TRUE,
              DT::dataTableOutput(ns("dlMetrics")),
              hstat_export_table_ui(ns, "dlMet"),
              shiny::uiOutput(ns("dlInterp"))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("diagram-project"), " Architecture & apprentissage"),
              status = "warning", width = 6, solidHeader = TRUE,
              shiny::uiOutput(ns("dlArch")),
              shiny::tableOutput(ns("dlEssais")),
              shiny::plotOutput(ns("dlLoss"), height = "260px"),
              hstat_export_plot_ui(ns, "dlLo", width = 9, height = 5, theme = FALSE))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("magic"), " Simulateur de prédictions"),
              status = "success", width = 12, solidHeader = TRUE,
              shiny::fluidRow(
                shiny::column(5,
                  shiny::h5(shiny::strong("1. Saisie manuelle d'un cas")),
                  shiny::fluidRow(shiny::uiOutput(ns("dlSimForm"))),
                  shiny::actionButton(ns("dlSimOne"), "Prédire ce cas",
                               icon = shiny::icon("bullseye"), class = "btn-success"),
                  shiny::uiOutput(ns("dlSimOneOut"))),
                shiny::column(7,
                  shiny::h5(shiny::strong("2. Import d'un fichier de nouveaux cas (CSV/Excel)")),
                  shiny::fileInput(ns("dlSimFile"), NULL, accept = c(".csv", ".xlsx")),
                  shiny::tags$small(style = "color:#6b7280;",
                    "Mêmes colonnes explicatives que le modèle ; la cible est inutile."),
                  DT::dataTableOutput(ns("dlSimBatch")),
                  hstat_export_table_ui(ns, "dlSimB"),
                  shiny::uiOutput(ns("dlSimBatchInterp"))))))),
      # LSTM (séquences)
      shiny::tabPanel(shiny::tagList(shiny::icon("wave-square"), " LSTM (séquences, torch)"),
        shiny::div(style = "padding-top:12px;"),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("sliders"), " Configuration"), status = "primary",
              width = 4, solidHeader = TRUE,
              shiny::uiOutput(ns("lstmAvail")),
              shiny::uiOutput(ns("lstmDoc")),
              shiny::selectInput(ns("lstmVar"), "Série à prévoir (numérique)", choices = NULL),
              shiny::fluidRow(
                shiny::column(6, shiny::numericInput(ns("lstmLook"), "Fenêtre (pas passés)",
                                       value = 12, min = 2, max = 200, step = 1)),
                shiny::column(6, shiny::numericInput(ns("lstmH"), "Horizon futur (h)",
                                       value = 12, min = 1, max = 500, step = 1))),
              shiny::fluidRow(
                shiny::column(6, shiny::numericInput(ns("lstmHidden"), "Neurones LSTM",
                                       value = 32, min = 4, max = 256, step = 4)),
                shiny::column(6, shiny::numericInput(ns("lstmEpochs"), "Époques",
                                       value = 80, min = 10, max = 1000, step = 10))),
              shiny::numericInput(ns("lstmLr"), "Taux d'apprentissage",
                                  value = 0.005, min = 0.0001, max = 0.5, step = 0.001),
              hstat_partition_ui(ns, "lstm", chrono = TRUE),
              shiny::actionButton(ns("lstmRun"), "Entraîner le LSTM",
                           icon = shiny::icon("play"), class = "btn-primary")),
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-line"), " Prévision LSTM"),
              status = "success", width = 8, solidHeader = TRUE,
              withSpinner(shiny::plotOutput(ns("lstmPlot"), height = "420px")),
              hstat_export_plot_ui(ns, "lstmPl", theme = FALSE))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("table"), " Métriques, prévisions & interprétation"),
              status = "info", width = 8, solidHeader = TRUE,
              DT::dataTableOutput(ns("lstmMetrics")),
              hstat_export_table_ui(ns, "lstmMet"),
              DT::dataTableOutput(ns("lstmFuture")),
              hstat_export_table_ui(ns, "lstmFut"),
              shiny::uiOutput(ns("lstmInterp"))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-area"), " Courbe d'apprentissage"),
              status = "warning", width = 4, solidHeader = TRUE,
              shiny::plotOutput(ns("lstmLoss"), height = "300px"),
              hstat_export_plot_ui(ns, "lstmLo", width = 8, height = 5, theme = FALSE)))))
  )
}

mod_dl_server <- function(id, values) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # Incremente apres une installation reussie du backend torch, pour
    # invalider les interfaces qui dependent de sa disponibilite.
    torch_tick <- shiny::reactiveVal(0)
    has_torch <- function() {
      requireNamespace("torch", quietly = TRUE) &&
        tryCatch(torch::torch_is_installed(), error = function(e) FALSE)
    }
    # Etat du backend : "ready", "package_missing" ou "backend_missing"
    torch_state <- function() {
      if (!requireNamespace("torch", quietly = TRUE)) return("package_missing")
      ok <- tryCatch(torch::torch_is_installed(), error = function(e) FALSE)
      if (isTRUE(ok)) "ready" else "backend_missing"
    }
    torch_install_ui <- function(btn_id) {
      st <- torch_state()
      if (st == "ready") return(NULL)
      if (st == "package_missing")
        return(shiny::div(class = "callout callout-warning", shiny::icon("exclamation-triangle"),
          " Le package torch n'est pas installé : exécutez install.packages(\"torch\") ",
          "puis relancez l'application. Les modèles neuralnet restent disponibles."))
      shiny::div(class = "callout callout-warning", shiny::icon("download"),
          shiny::strong(" Bibliothèques torch non installées. "),
          "Un téléchargement unique (~600 Mo) est nécessaire pour les modèles torch/LSTM. ",
          "Il n'est jamais lancé au démarrage pour ne pas bloquer l'application.",
          shiny::div(style = "margin-top:8px;",
              shiny::actionButton(ns(btn_id),
                           "Télécharger et installer les bibliothèques torch",
                           icon = shiny::icon("download"), class = "btn-warning")),
          shiny::tags$small(style = "color:#6b7280; display:block; margin-top:6px;",
            "Pendant le téléchargement, l'application reste ouverte mais cette ",
            "session est occupée ; les modèles neuralnet sont utilisables sans torch."))
    }
    do_torch_install <- function() {
      if (torch_state() != "backend_missing") return(invisible(NULL))
      ok <- FALSE
      shiny::withProgress(message = "Installation des bibliothèques torch",
                   detail = "Téléchargement (~600 Mo), une seule fois...",
                   value = 0.2, {
        ok <- tryCatch({ torch::install_torch(); TRUE },
                       error = function(e) {
                         shiny::showNotification(hstat_err_fr(e, "Échec de l'installation de torch"),
                                          type = "error", duration = 12)
                         FALSE
                       })
        shiny::incProgress(0.8)
      })
      if (ok) {
        usable <- tryCatch({ invisible(torch::torch_tensor(1)); TRUE },
                           error = function(e) FALSE)
        if (usable) shiny::showNotification("Bibliothèques torch installées : les moteurs torch et LSTM sont disponibles.",
                                     type = "message", duration = 8)
        else shiny::showNotification("torch est installé mais nécessite un redémarrage de R pour être utilisé (relancez run_hstat()).",
                              type = "warning", duration = 12)
        torch_tick(torch_tick() + 1)
      }
      invisible(NULL)
    }
    shiny::observeEvent(input$torchInstall,  do_torch_install())
    shiny::observeEvent(input$torchInstall2, do_torch_install())

    shiny::observe({
      df <- values$cleanData
      shiny::req(df)
      shiny::updateSelectInput(session, "dlTarget", choices = names(df))
      num <- names(df)[vapply(df, is.numeric, logical(1))]
      shiny::updateSelectInput(session, "lstmVar", choices = num,
                        selected = if (length(num)) num[1] else NULL)
    })
    shiny::observeEvent(input$dlTarget, {
      df <- values$cleanData; shiny::req(df, nzchar(input$dlTarget %||% ""))
      shiny::updateSelectizeInput(session, "dlPreds",
        choices = setdiff(names(df), input$dlTarget),
        selected = setdiff(names(df), input$dlTarget))
    })

    output$dlEngineNote <- shiny::renderUI({
      torch_tick()
      if (identical(input$dlEngine, "torch")) torch_install_ui("torchInstall")
    })
    output$lstmAvail <- shiny::renderUI({
      torch_tick()
      torch_install_ui("torchInstall2")
    })
    output$dlDoc <- shiny::renderUI(
      hstat_model_doc_ui(if (identical(input$dlEngine, "torch")) "dl_torch"
                         else "dl_neuralnet"))
    output$lstmDoc <- shiny::renderUI(hstat_model_doc_ui("lstm"))

    task_of <- function(x)
      if (is.numeric(x) && length(unique(x[!is.na(x)])) > 10) "regression" else "classification"

    output$dlTaskInfo <- shiny::renderUI({
      df <- values$cleanData; shiny::req(df, nzchar(input$dlTarget %||% ""))
      tk <- task_of(df[[input$dlTarget]])
      shiny::div(class = "callout callout-info", shiny::icon("circle-info"),
          if (tk == "regression") " Tâche de RÉGRESSION (prédire une valeur numérique)."
          else " Tâche de CLASSIFICATION (prédire une classe).")
    })

    # Partition entraînement / validation / test
    partition <- hstat_partition_serveur(input, output, session, "dl", function() {
      df <- values$cleanData
      if (is.null(df) || !nzchar(input$dlTarget %||% "")) return(NULL)
      cols <- intersect(c(input$dlTarget, input$dlPreds), names(df))
      min(sum(stats::complete.cases(df[, cols, drop = FALSE])), HSTAT_ML_MAX_N)
    })

    # Préparation : standardisation + encodage one-hot
    prepare_dl <- function() {
      df <- values$cleanData
      shiny::validate(shiny::need(!is.null(df), "Chargez d'abord des données."),
               shiny::need(nzchar(input$dlTarget %||% ""), "Choisissez la variable cible."),
               shiny::need(length(input$dlPreds %||% character(0)) > 0,
                    "Choisissez au moins une variable explicative."))
      target <- input$dlTarget
      preds  <- setdiff(input$dlPreds, target)
      d <- df[, c(target, preds), drop = FALSE]
      d <- d[stats::complete.cases(d), , drop = FALSE]
      shiny::validate(shiny::need(nrow(d) >= 30, "Au moins 30 lignes complètes sont requises."))
      d <- hstat_cap_df_rows(d, max_n = HSTAT_ML_MAX_N, what = "Deep learning")
      task <- task_of(d[[target]])
      if (task == "classification") {
        d[[target]] <- factor(d[[target]])
        shiny::validate(shiny::need(nlevels(d[[target]]) >= 2, "La cible doit avoir au moins 2 classes."),
                 shiny::need(min(table(d[[target]])) >= 2,
                      "Chaque classe doit compter au moins 2 observations."))
      } else d[[target]] <- as.numeric(d[[target]])
      for (v in preds) if (!is.numeric(d[[v]])) d[[v]] <- factor(d[[v]])
      # Matrice de design one-hot des prédicteurs, puis standardisation
      xlev <- lapply(d[preds], function(x) if (is.factor(x)) levels(x) else NULL)
      xlev <- xlev[!vapply(xlev, is.null, logical(1))]
      tt <- stats::terms(stats::as.formula(
        paste("~", paste(sprintf("`%s`", preds), collapse = "+"))))
      make_x <- function(nd) {
        mm <- stats::model.matrix(tt, data = nd, xlev = xlev)
        mm[, colnames(mm) != "(Intercept)", drop = FALSE]
      }
      x_all <- make_x(d)
      part <- partition()
      shiny::validate(shiny::need(isTRUE(part$ok), part$motif %||% ""))
      set.seed(hstat_graine(input$dlSeed))
      ix <- hstat_partition_indices(nrow(d), part$parts,
        strate = if (task == "classification") d[[target]] else NULL)
      idx <- ix$entrainement
      # Standardisation apprise sur l'entraînement seul : la validation et le
      # test ne doivent rien lui apprendre.
      ctr <- colMeans(x_all[idx, , drop = FALSE])
      scl <- apply(x_all[idx, , drop = FALSE], 2, stats::sd)
      scl[!is.finite(scl) | scl == 0] <- 1
      std <- function(m) sweep(sweep(m, 2, ctr, "-"), 2, scl, "/")
      # Cible : standardisée en régression (dé-standardisée à la prédiction)
      y_all <- d[[target]]
      y_ctr <- if (task == "regression") mean(y_all[idx]) else 0
      y_scl <- if (task == "regression") max(stats::sd(y_all[idx]), 1e-9) else 1
      list(d = d, task = task, target = target, preds = preds,
           make_x = function(nd) std(make_x(nd)),
           x_train = std(x_all[idx, , drop = FALSE]),
           x_val   = std(x_all[ix$validation, , drop = FALSE]),
           x_test  = std(x_all[ix$test, , drop = FALSE]),
           y_train = y_all[idx], y_val = y_all[ix$validation],
           y_test = y_all[ix$test], y_ctr = y_ctr, y_scl = y_scl,
           parts = part$parts, n_train = length(idx),
           n_val = length(ix$validation), n_test = length(ix$test))
    }

    # Entraînement neuralnet
    fit_neuralnet <- function(p, hidden)
      hstat_nn_neuralnet(p$x_train, p$y_train, hidden,
        act = input$dlAct %||% "logistic",
        stepmax = hstat_borne_client(input$dlStepmax, 1e5, 1e4, 1e6),
        y_ctr = p$y_ctr, y_scl = p$y_scl)

    # Entraînement torch (MLP)
    fit_torch <- function(p, hidden) {
      if (!has_torch())
        stop("Bibliothèques torch non installées : utilisez le bouton de téléchargement ci-dessus (ou basculez sur le moteur neuralnet).")
      cls <- p$task == "classification"
      lv  <- if (cls) levels(p$y_train) else NULL
      n_in  <- ncol(p$x_train)
      n_out <- if (cls) length(lv) else 1L
      torch::torch_manual_seed(hstat_graine(input$dlSeed))
      layers <- list()
      sizes <- c(n_in, hidden)
      for (i in seq_along(hidden)) {
        layers[[length(layers) + 1]] <- torch::nn_linear(sizes[i], sizes[i + 1])
        layers[[length(layers) + 1]] <- torch::nn_relu()
      }
      layers[[length(layers) + 1]] <- torch::nn_linear(sizes[length(sizes)], n_out)
      model <- do.call(torch::nn_sequential, layers)
      xt <- torch::torch_tensor(p$x_train, dtype = torch::torch_float())
      yt <- if (cls)
        torch::torch_tensor(as.integer(p$y_train), dtype = torch::torch_long())
      else torch::torch_tensor(matrix((p$y_train - p$y_ctr) / p$y_scl, ncol = 1),
                               dtype = torch::torch_float())
      opt <- torch::optim_adam(model$parameters, lr = hstat_finite(input$dlLr, 0.01))
      epochs <- as.integer(hstat_borne_client(input$dlEpochs, 100, 10, 2000))
      bs <- as.integer(max(8, hstat_finite(input$dlBatch, 64)))
      ntr <- nrow(p$x_train)
      losses <- numeric(epochs)
      # La perte de validation suit chaque époque ; le réseau rendu est celui
      # de l'époque où elle est la plus basse (arrêt précoce).
      xv <- torch::torch_tensor(p$x_val, dtype = torch::torch_float())
      yv <- if (cls)
        torch::torch_tensor(as.integer(p$y_val), dtype = torch::torch_long())
      else torch::torch_tensor(matrix((p$y_val - p$y_ctr) / p$y_scl, ncol = 1),
                               dtype = torch::torch_float())
      perte_val <- function() {
        model$eval()
        out <- torch::with_no_grad(model(xv))
        l <- if (cls) torch::nnf_cross_entropy(out, yv) else torch::nnf_mse_loss(out, yv)
        model$train()
        l$item()
      }
      losses_val <- numeric(epochs)
      meilleure <- list(epoque = 0L, perte = Inf, poids = NULL)
      shiny::withProgress(message = "Entraînement torch", value = 0, {
        for (e in seq_len(epochs)) {
          ord <- sample.int(ntr)
          tot <- 0; nb <- 0
          for (s in seq(1, ntr, by = bs)) {
            ix <- ord[s:min(s + bs - 1, ntr)]
            opt$zero_grad()
            out <- model(xt[ix, , drop = FALSE])
            l <- if (cls) torch::nnf_cross_entropy(out, yt[ix])
                 else torch::nnf_mse_loss(out, yt[ix, , drop = FALSE])
            l$backward(); opt$step()
            tot <- tot + l$item(); nb <- nb + 1
          }
          losses[e] <- tot / max(nb, 1)
          losses_val[e] <- perte_val()
          if (is.finite(losses_val[e]) && losses_val[e] < meilleure$perte)
            meilleure <- list(epoque = e, perte = losses_val[e],
              poids = lapply(model$state_dict(), function(w) w$clone()))
          shiny::incProgress(1 / epochs, detail = trf("époque %d — perte %.4f", e, losses[e]))
        }
      })
      if (!is.null(meilleure$poids)) model$load_state_dict(meilleure$poids)
      model$eval()
      pf <- function(nd_x) {
        xn <- torch::torch_tensor(as.matrix(nd_x), dtype = torch::torch_float())
        out <- torch::with_no_grad(model(xn))
        if (!cls) list(pred = as.numeric(out) * p$y_scl + p$y_ctr, prob = NULL)
        else {
          pm <- as.matrix(torch::nnf_softmax(out, dim = 2)); colnames(pm) <- lv
          list(pred = factor(lv[max.col(pm)], levels = lv), prob = pm)
        }
      }
      list(predict_fun = pf, losses = losses, losses_val = losses_val,
           meilleure_epoque = meilleure$epoque, final_err = utils::tail(losses, 1),
           n_params = sum(vapply(model$parameters, function(w) w$numel(), numeric(1))),
           engine = "torch")
    }

    dlfit <- shiny::eventReactive(input$dlRun, {
      p <- prepare_dl()
      cls <- p$task == "classification"
      n_sort <- if (cls) nlevels(p$y_train) else 1L
      archi <- hstat_nn_lire(input, "dl", n_entrees = ncol(p$x_train),
                             n_sorties = n_sort, n_obs = p$n_train)
      filtre <- hstat_nn_filtrer(archi$candidats, ncol(p$x_train), n_sort,
        neuralnet = identical(input$dlEngine, "torch") ||
                    requireNamespace("neuralnet", quietly = TRUE))
      shiny::validate(shiny::need(length(filtre$candidats),
        paste(c(tr("Aucune architecture de réseau ne peut être entraînée"), archi$notes,
                filtre$notes),
              collapse = " : ")))
      cand <- filtre$candidats
      graine <- hstat_graine(input$dlSeed)
      ajuste <- function(pp, hidden) {
        set.seed(graine)
        if (identical(input$dlEngine, "torch")) fit_torch(pp, hidden)
        else fit_neuralnet(pp, hidden)
      }
      # Plusieurs architectures se comparent sur un echantillon ; la retenue
      # est ensuite entrainee sur tout l'entrainement.
      # neuralnet ne s'entraine jamais sur plus de HSTAT_NN_ML_MAX_N lignes
      final_n <- NULL
      if (!identical(input$dlEngine, "torch") && p$n_train > HSTAT_NN_ML_MAX_N) {
        set.seed(graine)
        i <- sample.int(p$n_train, HSTAT_NN_ML_MAX_N)
        p$x_train <- p$x_train[i, , drop = FALSE]; p$y_train <- p$y_train[i]
        final_n <- p$n_train; p$n_train <- length(i)
      }
      pe <- p
      echant <- length(cand) > 1L && p$n_train > HSTAT_NN_ESSAI_N
      if (echant) {
        set.seed(graine)
        i <- sample.int(p$n_train, HSTAT_NN_ESSAI_N)
        pe$x_train <- p$x_train[i, , drop = FALSE]; pe$y_train <- p$y_train[i]
        pe$n_train <- length(i)
      }
      ess <- tryCatch(hstat_nn_essayer(cand, function(h) {
        r <- ajuste(pe, h)
        list(r = r, err = hstat_nn_erreur(p$y_val, r$predict_fun(p$x_val)$pred, cls))
      }), error = function(e) e)
      shiny::validate(shiny::need(!inherits(ess, "error"),
                                  if (inherits(ess, "error")) conditionMessage(ess) else ""))
      k <- ess$k
      r <- if (!echant) ess$essais[[k]]$r
           else tryCatch(ajuste(p, cand[[k]]), error = function(e) e)
      shiny::validate(shiny::need(!inherits(r, "error"),
                    if (inherits(r, "error")) conditionMessage(r) else ""))
      essais_tab <- if (length(cand) > 1L)
        hstat_nn_table(cand,
          vapply(ess$essais, function(e) if (inherits(e, "error")) NA_real_ else e$r$n_params,
                 numeric(1)),
          ess$erreurs, k, motifs = ess$motifs)
      metr <- function(x, y) {
        o <- r$predict_fun(x)
        list(o = o, m = if (cls) hstat_metrics_cls(y, o$pred, o$prob)
                        else hstat_metrics_reg(y, o$pred))
      }
      m_val <- metr(p$x_val, p$y_val)
      m_test <- metr(p$x_test, p$y_test)
      list(p = p, fit = r, pred = m_test$o$pred, prob = m_test$o$prob,
           metrics = m_test$m, metrics_val = m_val$m,
           hidden = cand[[k]], mode = archi$mode, essais = essais_tab,
           notes = c(archi$notes, filtre$notes, if (!is.null(final_n))
             trf("réseau entraîné sur %d lignes tirées des %d de l'entraînement",
                 p$n_train, final_n)),
           echantillon = if (echant) pe$n_train)
    })

    # Diagnostic principal
    dl_gg <- shiny::reactive({
      f <- dlfit(); shiny::req(f)
      col <- hstat_plot_opt(input, "dlO", "Col", "#8e44ad")
      if (f$p$task == "regression") {
        d <- data.frame(obs = f$p$y_test, pred = as.numeric(f$pred))
        g1 <- ggplot2::ggplot(d, ggplot2::aes(obs, pred)) +
          ggplot2::geom_point(color = col, alpha = 0.55, size = 1.6) +
          ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                               color = "#e74c3c") +
          ggplot2::labs(title = trf("MLP (%s) — observé vs prédit (test)", f$fit$engine),
                        x = "Valeur observée", y = "Valeur prédite")
        # Courbe de prédiction : valeurs observées et prédites le long du test
        dc <- rbind(data.frame(i = seq_len(nrow(d)), v = d$obs, quoi = "Observé"),
                    data.frame(i = seq_len(nrow(d)), v = d$pred, quoi = "Prédit"))
        g2 <- ggplot2::ggplot(dc, ggplot2::aes(i, v, color = quoi)) +
          ggplot2::geom_line(linewidth = 0.6, alpha = 0.9) +
          ggplot2::scale_color_manual(values = c("Observé" = "#37474f",
                                                 "Prédit" = col)) +
          ggplot2::labs(title = "Courbe de prédiction (jeu de test)",
                        x = "Observation (ordre du jeu de test)", y = "Valeur",
                        color = NULL) +
          ggplot2::theme(legend.position = "bottom")
        g1 <- hstat_apply_plot_opts(g1, input, "dlO")
        g2 <- hstat_apply_plot_opts(g2, input, "dlO") +
          ggplot2::theme(legend.position = "bottom")
        patchwork::wrap_plots(g1, g2, ncol = 2)
      } else {
        d <- as.data.frame(table(Observe = f$p$y_test, Predit = f$pred))
        tot <- stats::ave(d$Freq, d$Observe, FUN = sum)
        d$Pct <- ifelse(tot > 0, 100 * d$Freq / tot, 0)
        g <- ggplot2::ggplot(d, ggplot2::aes(Predit, Observe, fill = Freq)) +
          ggplot2::geom_tile() +
          ggplot2::geom_text(ggplot2::aes(label = sprintf("%d\n(%.0f %%)", Freq, Pct)),
                             color = "white", lineheight = 0.9) +
          ggplot2::scale_fill_gradient(low = "#90a4ae", high = col) +
          ggplot2::labs(title = trf("MLP (%s) — matrice de confusion (test)", f$fit$engine),
                        x = "Prédit", y = "Observé", fill = "Effectif",
                        caption = "Pourcentages par ligne : part de chaque classe observée. Diagonale = bien classés.")
        hstat_apply_plot_opts(g, input, "dlO")
      }
    })
    output$dlPlot <- shiny::renderPlot(dl_gg())
    output$dlPlDl <- hstat_export_plot_handler(input, "dlPl",
                       function() dl_gg(), "dl_diagnostic")

    # Métriques + interprétation
    output$dlMetrics <- DT::renderDataTable(
      DT::datatable(hstat_metriques_val_test(dlfit()$metrics_val, dlfit()$metrics),
                    rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
    hstat_export_table_handlers(output, "dlMet",
      function() hstat_metriques_val_test(dlfit()$metrics_val, dlfit()$metrics),
      "dl_metriques",
      details_fun = function() {
        f <- dlfit(); p <- f$p
        hstat_details_techniques(
          "Modele"                       = "Reseau de neurones",
          "Moteur"                       = input$dlEngine,
          "Tache"                        = if (identical(p$task, "classification"))
                                             "Classification" else "Regression",
          "Variable cible"               = p$target,
          "Nombre de predicteurs"        = length(p$preds),
          "Predicteurs"                  = p$preds,
          "Couches cachees"              = f$hidden,
          "Observations (apprentissage)" = NROW(p$x_train),
          "Observations (validation)"    = NROW(p$x_val),
          "Observations (test)"          = NROW(p$x_test),
          "Partition (%)"                = sprintf("%s / %s / %s",
                                             p$parts[["entrainement"]],
                                             p$parts[["validation"]], p$parts[["test"]]),
          "Meilleure epoque (validation)" = f$fit$meilleure_epoque,
          "Graine aleatoire"             = hstat_finite(input$dlSeed, 123),
          "Parametres du reseau"         = f$fit$n_params)
      })

    output$dlInterp <- shiny::renderUI({
      f <- dlfit()
      shiny::div(class = "callout callout-info", style = "margin-top:10px;",
          shiny::icon("lightbulb"), shiny::strong(" Interprétation : "),
          hstat_model_interpretation(
            f$p$task, f$metrics,
            trf("réseau de neurones %s (couches cachées : %s)",
                    f$fit$engine, paste(f$hidden, collapse = "-")),
            f$p$n_train, f$p$n_test, n_val = f$p$n_val,
            notes = c(
              if (identical(f$fit$engine, "torch") && isTRUE(f$fit$meilleure_epoque > 0))
                trf("Le réseau retenu est celui de l'époque %d, où la perte de validation est la plus basse (arrêt précoce).",
                    f$fit$meilleure_epoque),
              tr("Un écart important entre performance d'entraînement et de test signale du surapprentissage : réduire les couches, augmenter les données ou la régularisation."))))
    })

    # Architecture + courbe d'apprentissage
    output$dlArch <- shiny::renderUI({
      f <- dlfit()
      cls <- f$p$task == "classification"
      shiny::div(class = "callout callout-info",
          shiny::icon("diagram-project"), shiny::strong(" Architecture : "),
          trf("%d entrées → %s → %s ; %s paramètres entraînés (moteur %s).",
                  ncol(f$p$x_train), paste(f$hidden, collapse = " → "),
                  if (cls) trf("%d sorties (classes)", nlevels(f$p$y_train))
                  else tr("1 sortie (valeur)"),
                  format(round(f$fit$n_params), big.mark = " "), f$fit$engine),
          if (identical(f$mode, "auto"))
            shiny::tags$div(style = "margin-top:6px;",
              trf("Nombre de couches choisi automatiquement : %d (la plus simple des architectures dont l'erreur de validation reste à moins de %s %% de la meilleure).",
                  length(f$hidden), format(100 * HSTAT_NN_TOLERANCE))),
          if (!is.null(f$echantillon))
            shiny::tags$div(style = "margin-top:6px;",
              trf("Les architectures ont été comparées sur %d lignes tirées de l'entraînement ; la retenue a été entraînée sur tout l'entraînement.",
                  f$echantillon)),
          if (length(f$notes))
            shiny::tags$div(style = "margin-top:6px;", paste(f$notes, collapse = " ; ")))
    })
    output$dlEssais <- shiny::renderTable({
      f <- dlfit(); shiny::req(!is.null(f$essais))
      e <- f$essais
      if (all(!nzchar(e$Motif))) e$Motif <- NULL
      names(e) <- c(tr("Couches cachées"), tr("Neurones par couche"),
                    tr("Paramètres entraînés"),
                    if (f$p$task == "classification") tr("Taux d'erreur (validation)")
                    else tr("RMSE (validation)"), tr("Architecture retenue"),
                    if (!is.null(e$Motif)) tr("Motif de l'échec"))
      e
    }, digits = 4, striped = TRUE, spacing = "s")

    dl_loss_gg <- shiny::reactive({
      f <- dlfit()
      shiny::validate(shiny::need(!is.null(f$fit$losses),
        "Courbe d'apprentissage détaillée disponible avec le moteur torch (neuralnet ne renvoie que l'erreur finale)."))
      hstat_courbe_pertes(f$fit$losses, f$fit$losses_val, f$fit$meilleure_epoque %||% 0L,
                          col = hstat_plot_opt(input, "dlO", "Col", "#8e44ad"))
    })
    output$dlLoss <- shiny::renderPlot(dl_loss_gg())
    output$dlLoDl <- hstat_export_plot_handler(input, "dlLo",
                       function() dl_loss_gg(), "courbe_apprentissage")

    # Simulateur
    output$dlSimForm <- shiny::renderUI({
      f <- tryCatch(dlfit(), error = function(e) NULL)
      if (is.null(f)) return(shiny::tags$em("Entraînez d'abord le réseau."))
      hstat_sim_inputs_ui(ns, f$p$d, f$p$preds, "dlsv")
    })

    predict_original <- function(f, nd_original) {
      al <- hstat_align_newdata(nd_original, f$p$d, f$p$preds)
      if (is.null(al$data)) return(al)
      keep <- stats::complete.cases(al$data)
      if (!any(keep)) return(list(data = NULL, warn = "Aucune ligne complète exploitable."))
      out <- f$fit$predict_fun(f$p$make_x(al$data[keep, , drop = FALSE]))
      list(data = out, keep = keep, warn = al$warn)
    }

    shiny::observeEvent(input$dlSimOne, {
      output$dlSimOneOut <- shiny::renderUI({
        f <- dlfit()
        nd0 <- hstat_sim_collect(input, f$p$d, f$p$preds, "dlsv")
        r <- predict_original(f, nd0)
        shiny::validate(shiny::need(!is.null(r$data), r$warn %||% "Saisie invalide."))
        out <- r$data
        val <- if (f$p$task == "regression")
          format(round(as.numeric(out$pred)[1], 4), big.mark = " ")
          else as.character(out$pred[1])
        conf <- if (f$p$task == "classification" && !is.null(out$prob))
          sprintf(" (confiance : %.1f %%)", 100 * max(out$prob[1, ])) else ""
        shiny::div(class = "callout callout-info", style = "margin-top:10px;",
            shiny::icon("bullseye"),
            shiny::strong(trf(" Prédiction de « %s » : %s%s.", f$p$target, val, conf)))
      })
    })

    dl_sim_batch <- shiny::reactive({
      shiny::req(input$dlSimFile$datapath)
      f <- dlfit()
      nd0 <- tryCatch({
        if (grepl("\\.xlsx$", input$dlSimFile$name, ignore.case = TRUE))
          hstat_lire_excel(input$dlSimFile$datapath)
        else utils::read.csv(input$dlSimFile$datapath, check.names = FALSE)
      }, error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(nd0), "Fichier importé illisible."))
      r <- predict_original(f, nd0)
      shiny::validate(shiny::need(!is.null(r$data), r$warn %||% "Colonnes incompatibles."))
      if (!is.null(r$warn)) shiny::showNotification(r$warn, type = "warning", duration = 8)
      res <- nd0[r$keep, , drop = FALSE]
      res[[paste0("Prediction_", f$p$target)]] <-
        if (f$p$task == "regression") round(as.numeric(r$data$pred), 4)
        else as.character(r$data$pred)
      if (f$p$task == "classification" && !is.null(r$data$prob))
        res$Confiance <- round(apply(r$data$prob, 1, max), 4)
      res
    })
    output$dlSimBatch <- DT::renderDataTable(
      DT::datatable(dl_sim_batch(), rownames = FALSE,
                    options = list(pageLength = 8, scrollX = TRUE)))
    hstat_export_table_handlers(output, "dlSimB", function() dl_sim_batch(),
                                "dl_predictions_nouveaux_cas")
    output$dlSimBatchInterp <- shiny::renderUI({
      d <- tryCatch(dl_sim_batch(), error = function(e) NULL)
      if (is.null(d)) return(NULL)
      f <- dlfit()
      pc <- d[[paste0("Prediction_", f$p$target)]]
      shiny::div(class = "callout callout-info", style = "margin-top:8px;", shiny::icon("lightbulb"),
          if (f$p$task == "regression")
            trf(" %d cas prédits (moyenne = %s).", nrow(d),
                    format(round(mean(as.numeric(pc)), 3), big.mark = " "))
          else trf(" %d cas prédits ; classe majoritaire : « %s ».",
                       nrow(d), names(sort(table(pc), decreasing = TRUE))[1]))
    })

    # LSTM : la partition porte sur les fenêtres (fenêtre de L pas -> valeur
    # suivante), coupées dans l'ordre du temps.
    lstm_partition <- hstat_partition_serveur(input, output, session, "lstm",
      function() {
        df <- values$cleanData
        if (is.null(df) || !nzchar(input$lstmVar %||% "")) return(NULL)
        y <- suppressWarnings(as.numeric(df[[input$lstmVar]]))
        L <- as.integer(hstat_borne_client(input$lstmLook, 12, 2, 200))
        max(0L, sum(is.finite(y)) - L)
      }, chrono = TRUE)

    # LSTM
    lstm_res <- shiny::eventReactive(input$lstmRun, {
      shiny::validate(shiny::need(has_torch(),
        "Bibliothèques torch non installées : utilisez le bouton de téléchargement ci-dessus."))
      df <- values$cleanData
      shiny::validate(shiny::need(!is.null(df), "Chargez d'abord des données."),
               shiny::need(nzchar(input$lstmVar %||% ""), "Choisissez une série numérique."))
      y <- suppressWarnings(as.numeric(df[[input$lstmVar]]))
      y <- y[is.finite(y)]
      L <- as.integer(hstat_borne_client(input$lstmLook, 12, 2, 200))
      shiny::validate(shiny::need(length(y) >= L + 10,
        trf("Série trop courte : au moins %d observations requises.", L + 10)))
      part <- lstm_partition()
      shiny::validate(shiny::need(isTRUE(part$ok), part$motif %||% ""))
      n_seq <- length(y) - L
      ix <- hstat_partition_indices(n_seq, part$parts, chrono = TRUE)
      tr_ix <- ix$entrainement; va_ix <- ix$validation; te_ix <- ix$test
      n_test <- length(te_ix)
      # Centrage et échelle appris sur la partie de la série que voit l'entraînement.
      y_tr <- y[seq_len(L + length(tr_ix))]
      ctr <- mean(y_tr); scl <- max(stats::sd(y_tr), 1e-9)
      z <- (y - ctr) / scl
      # Séquences glissantes (fenêtre L -> valeur suivante)
      X <- t(vapply(seq_len(n_seq), function(i) z[i:(i + L - 1)], numeric(L)))
      Y <- z[(L + 1):length(z)]
      torch::torch_manual_seed(HSTAT_LSTM_SEED)
      H <- as.integer(hstat_borne_client(input$lstmHidden, 32, 4, 256))
      net <- torch::nn_module(
        initialize = function(L, H) {
          self$lstm <- torch::nn_lstm(input_size = 1, hidden_size = H, batch_first = TRUE)
          self$fc <- torch::nn_linear(H, 1)
        },
        forward = function(x) {
          o <- self$lstm(x)[[1]]
          self$fc(o[, dim(o)[2], ])
        })
      model <- net(L, H)
      xt <- torch::torch_tensor(array(X[tr_ix, , drop = FALSE],
                                      dim = c(length(tr_ix), L, 1)),
                                dtype = torch::torch_float())
      yt <- torch::torch_tensor(matrix(Y[tr_ix], ncol = 1),
                                dtype = torch::torch_float())
      xv <- torch::torch_tensor(array(X[va_ix, , drop = FALSE],
                                      dim = c(length(va_ix), L, 1)),
                                dtype = torch::torch_float())
      yv <- torch::torch_tensor(matrix(Y[va_ix], ncol = 1),
                                dtype = torch::torch_float())
      opt <- torch::optim_adam(model$parameters, lr = hstat_finite(input$lstmLr, 0.005))
      epochs <- as.integer(hstat_borne_client(input$lstmEpochs, 80, 10, 1000))
      losses <- numeric(epochs); losses_val <- numeric(epochs)
      meilleure <- list(epoque = 0L, perte = Inf, poids = NULL)
      shiny::withProgress(message = "Entraînement du LSTM", value = 0, {
        for (e in seq_len(epochs)) {
          model$train()
          opt$zero_grad()
          l <- torch::nnf_mse_loss(model(xt), yt)
          l$backward(); opt$step()
          losses[e] <- l$item()
          model$eval()
          losses_val[e] <- torch::with_no_grad(torch::nnf_mse_loss(model(xv), yv))$item()
          if (is.finite(losses_val[e]) && losses_val[e] < meilleure$perte)
            meilleure <- list(epoque = e, perte = losses_val[e],
              poids = lapply(model$state_dict(), function(w) w$clone()))
          shiny::incProgress(1 / epochs, detail = trf("époque %d — perte %.5f", e, losses[e]))
        }
      })
      if (!is.null(meilleure$poids)) model$load_state_dict(meilleure$poids)
      model$eval()
      pred1 <- function(win) { # une fenêtre -> valeur suivante (échelle z)
        xn <- torch::torch_tensor(array(win, dim = c(1, L, 1)),
                                  dtype = torch::torch_float())
        as.numeric(torch::with_no_grad(model(xn)))
      }
      # Validation et test : prédiction 1 pas sur les fenêtres réelles
      pred_z <- function(ii) vapply(ii, function(i) pred1(X[i, ]), numeric(1))
      pred_val <- pred_z(va_ix) * scl + ctr
      pred_test <- pred_z(te_ix) * scl + ctr
      obs_test  <- Y[te_ix] * scl + ctr
      # Futur : prévision récursive multi-pas
      h <- as.integer(hstat_borne_client(input$lstmH, 12, 1, 500))
      win <- utils::tail(z, L); fut_z <- numeric(h)
      for (i in seq_len(h)) {
        fut_z[i] <- pred1(win)
        win <- c(win[-1], fut_z[i])
      }
      list(y = y, obs_test = obs_test, pred_test = pred_test,
           future = fut_z * scl + ctr, losses = losses, losses_val = losses_val,
           meilleure_epoque = meilleure$epoque, L = L, H = H, h = h,
           metrics = hstat_metrics_reg(obs_test, pred_test),
           metrics_val = hstat_metrics_reg(Y[va_ix] * scl + ctr, pred_val),
           parts = part$parts, n_train = length(tr_ix), n_val = length(va_ix),
           n_test = n_test)
    })

    lstm_gg <- shiny::reactive({
      r <- lstm_res(); shiny::req(r)
      n <- length(r$y)
      d_hist <- data.frame(t = seq_len(n), y = r$y, quoi = "Série observée")
      d_test <- data.frame(t = (n - r$n_test + 1):n, y = r$pred_test,
                           quoi = "Prédiction (test)")
      d_fut  <- data.frame(t = n + seq_len(r$h), y = r$future,
                           quoi = "Prévision future")
      d <- rbind(d_hist, d_test, d_fut)
      ggplot2::ggplot(d, ggplot2::aes(t, y, color = quoi)) +
        ggplot2::geom_line(linewidth = 0.7) +
        ggplot2::scale_color_manual(values = c("Série observée" = "#37474f",
                                               "Prédiction (test)" = "#e67e22",
                                               "Prévision future" = "#8e44ad")) +
        ggplot2::labs(title = trf("LSTM (fenêtre %d, %d neurones) — test + futur",
                                      r$L, r$H),
                      x = "Temps", y = "Valeur", color = NULL) +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(legend.position = "bottom")
    })
    output$lstmPlot <- shiny::renderPlot(lstm_gg())
    output$lstmPlDl <- hstat_export_plot_handler(input, "lstmPl",
                         function() lstm_gg(), "lstm_prevision")

    output$lstmMetrics <- DT::renderDataTable(
      DT::datatable(hstat_metriques_val_test(lstm_res()$metrics_val, lstm_res()$metrics),
                    rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
    hstat_export_table_handlers(output, "lstmMet",
      function() hstat_metriques_val_test(lstm_res()$metrics_val, lstm_res()$metrics),
      "lstm_metriques",
      details_fun = function() {
        r <- lstm_res()
        hstat_details_techniques(
          "Modele"              = "LSTM",
          "Variable"            = input$lstmVar,
          "Longueur de serie"   = length(r$y),
          "Fenetres (apprentissage)" = r$n_train,
          "Fenetres (validation)" = r$n_val,
          "Observations (test)" = r$n_test,
          "Partition (%)"       = sprintf("%s / %s / %s", r$parts[["entrainement"]],
                                          r$parts[["validation"]], r$parts[["test"]]),
          "Meilleure epoque (validation)" = r$meilleure_epoque,
          "Horizon"             = as.integer(hstat_borne_client(input$lstmH, 12, 1, 500)),
          "Epoques"             = as.integer(hstat_borne_client(input$lstmEpochs, 80, 10, 1000)),
          "Taux d'apprentissage" = hstat_finite(input$lstmLr, 0.005),
          "Graine aleatoire (fixee)" = HSTAT_LSTM_SEED)
      })

    lstm_future_df <- shiny::reactive({
      r <- lstm_res()
      data.frame(Periode = seq_len(r$h), Prevision = round(r$future, 4))
    })
    output$lstmFuture <- DT::renderDataTable(
      DT::datatable(lstm_future_df(), rownames = FALSE,
                    options = list(pageLength = 8, dom = "tp")))
    hstat_export_table_handlers(output, "lstmFut",
      function() lstm_future_df(), "lstm_previsions_futures")

    lstm_loss_gg <- shiny::reactive({
      r <- lstm_res()
      hstat_courbe_pertes(r$losses, r$losses_val, r$meilleure_epoque,
                          titre = "Courbe d'apprentissage (LSTM)", y_lab = "Perte (MSE)")
    })
    output$lstmLoss <- shiny::renderPlot(lstm_loss_gg())
    output$lstmLoDl <- hstat_export_plot_handler(input, "lstmLo",
                         function() lstm_loss_gg(), "lstm_courbe_apprentissage")

    output$lstmInterp <- shiny::renderUI({
      r <- lstm_res()
      v <- function(m) { i <- match(m, r$metrics$Metrique)
                         if (is.na(i)) NA else r$metrics$Valeur[i] }
      converge <- length(r$losses) > 5 &&
        utils::tail(r$losses, 1) < r$losses[1] * 0.9
      shiny::div(class = "callout callout-info", style = "margin-top:10px;",
          shiny::icon("lightbulb"), shiny::strong(" Interprétation : "),
          trf("Le LSTM apprend à prédire chaque valeur à partir des %d précédentes. Sur le jeu de test, la MAPE vaut %s %% : %s ",
                  r$L, v("MAPE (%)"), .hstat_interp_mape(v("MAPE (%)"))),
          if (converge) "La courbe d'apprentissage décroît nettement : l'entraînement a convergé. "
          else "La perte décroît peu : augmenter les époques, le taux d'apprentissage ou la fenêtre. ",
          if (isTRUE(r$meilleure_epoque > 0))
            trf("Le réseau retenu est celui de l'époque %d, où la perte de validation est la plus basse (arrêt précoce). ",
                r$meilleure_epoque),
          "Les prévisions futures étant récursives (chaque prédiction nourrit la suivante), leur fiabilité décroît avec l'horizon : accorder plus de crédit aux premières périodes.")
    })
  })
}
