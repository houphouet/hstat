# Module Shiny : Machine Learning Supervisé (régression & classification,
# détection automatique de la tâche).

.ml_catalog <- function(task = NULL) {
  cat <- c(
    "Régression linéaire"                 = "lm",
    "Régression logistique"               = "logit",
    "Ridge (glmnet)"                      = "ridge",
    "Lasso (glmnet)"                      = "lasso",
    "Elastic-Net (glmnet)"                = "enet",
    "Arbre de décision (rpart)"           = "rpart",
    "Forêt aléatoire (randomForest)"      = "rf",
    "Gradient boosting (xgboost)"         = "xgb",
    "SVM (e1071)"                         = "svm",
    "k plus proches voisins (kknn)"       = "knn",
    "Naïve Bayes (e1071)"                 = "nb",
    "Réseau de neurones (nnet / neuralnet)" = "nnet")
  if (is.null(task)) return(cat)
  hors <- if (identical(task, "regression")) c("logit", "nb") else "lm"
  cat[!cat %in% hors]
}

.ml_label <- function(id) {
  cat <- .ml_catalog()
  vapply(names(cat)[match(id, cat)], tr, character(1), USE.NAMES = FALSE)
}

HSTAT_ML_DEFAUT <- list(regression = c("lm", "rpart", "rf"),
                        classification = c("logit", "rpart", "rf"))

.ml_paquets <- function(id, n_classes = 0L) switch(id,
  logit = if (n_classes > 2L) "nnet" else character(0),
  ridge = , lasso = , enet = "glmnet", rpart = "rpart", rf = "randomForest",
  xgb = "xgboost", svm = , nb = "e1071", knn = "kknn", nnet = "nnet",
  character(0))

# Raison pour laquelle un modele ne s'applique pas aux variables choisies, ou
# NULL. Un modele ecarte n'empeche pas les autres de s'executer.
.ml_inapplicable <- function(id, p) {
  cls <- identical(p$task, "classification")
  if (id == "lm" && cls)
    return(tr("prédit une valeur numérique, et la cible est catégorielle"))
  if (id %in% c("logit", "nb") && !cls)
    return(tr("prédit une classe, et la cible est numérique"))
  manq <- .ml_paquets(id, if (cls) nlevels(droplevels(p$train[[p$ti]])) else 0L)
  manq <- manq[!vapply(manq, requireNamespace, logical(1), quietly = TRUE)]
  if (length(manq)) return(trf("paquet %s non installé", paste(manq, collapse = ", ")))
  if (id == "rpart") {
    trop <- hstat_cart_niveaux_bloquants(p$train, p$ti, p$pi)
    if (length(trop))
      return(trf("cible à %d classes et variables à plus de %d modalités : %s",
                 nlevels(droplevels(p$train[[p$ti]])), HSTAT_CART_NIVEAUX_MAX,
                 paste(names(p$map)[match(names(trop), p$map)], collapse = ", ")))
  }
  if (id %in% c("ridge", "lasso", "enet") && sum(vapply(p$train[p$pi], function(v)
        if (is.factor(v)) nlevels(v) - 1L else 1L, integer(1))) < 2L)
    return(tr("demande au moins deux variables explicatives"))
  NULL
}

# Au-dela, un reseau a plusieurs couches s'entraine sur un echantillon
HSTAT_NN_ML_MAX_N <- 3000L
# SVM : lignes d'entrainement bornees ; C <= 100, le max du champ (~15 s sur 5 000 lignes)
HSTAT_SVM_MAX_N <- 5000L

# Selection gardee quand la tache change : le lineaire devient logistique et
# inversement, ce qui ne s'applique plus a la tache est retire.
.ml_selection_tache <- function(sel, task) {
  sel <- as.character(sel %||% character(0))
  if (identical(task, "classification")) sel[sel == "lm"] <- "logit"
  else sel[sel == "logit"] <- "lm"
  hstat_garder_choix(unique(sel), .ml_catalog(task), HSTAT_ML_DEFAUT[[task]])
}

# Rang de complexite d'une famille de modeles, du plus simple au plus complexe :
# a erreur equivalente, le choix automatique prefere le plus bas.
.ML_COMPLEXITE <- c(lm = 1, logit = 1, ridge = 2, lasso = 2, enet = 2, nb = 3, knn = 4,
                    rpart = 5, svm = 6, nnet = 7, rf = 8, xgb = 9)

# Une version ajustee : `rf` (variables stables, ou toutes sans selection) ou
# `rf@tout` (toutes, quand la selection en a ecarte).
.ml_cle <- function(id, tout) if (tout) paste0(id, "@tout") else id
.ml_id <- function(cle) sub("@tout$", "", cle)
.ml_version <- function(f, cle) {
  r <- f$res[[.ml_id(cle)]]
  if (endsWith(cle, "@tout")) list(r = r$tout, p = f$p_tout) else list(r = r, p = f$p)
}

# Reglages lus par chaque modele : en changer un ne reajuste que lui
.ML_REGLAGES <- list(enet = "hpAlpha", rpart = "hpCp", rf = "hpTrees",
                     xgb = c("hpRounds", "hpDepth", "hpEta"), svm = c("hpKernel", "hpCost"),
                     knn = "hpK", nnet = c("mlCouches", "mlNeurones"))

# xgboost : l'interface xgboost::xgboost() a change d'API (data -> x, label ->
# y, 'params' supprime, 'verbose' non reconnu).
.hstat_xgb_fit <- function(x, y, params, nrounds) {
  dm <- xgboost::xgb.DMatrix(as.matrix(x), label = as.numeric(y))
  suppressWarnings(xgboost::xgb.train(params = params, data = dm,
                                      nrounds = as.integer(nrounds),
                                      verbose = 0))
}

# Normalise la sortie de predict().
.hstat_xgb_predict <- function(model, x, n_class = 1L) {
  pr <- suppressWarnings(stats::predict(model, as.matrix(x)))
  if (n_class > 2L) {
    if (!is.matrix(pr)) pr <- matrix(pr, ncol = n_class, byrow = TRUE)
    return(pr)
  }
  as.numeric(pr)
}

mod_ml_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(id = ns("mlTabs"),
      # APPRENTISSAGE SUPERVISÉ
      shiny::tabPanel(shiny::tagList(shiny::icon("bullseye"), " Supervisé (prédiction)"),
        shiny::div(style = "padding-top:12px;"),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("sliders"), " Configuration"), status = "primary",
              width = 4, solidHeader = TRUE, collapsible = TRUE,
              shiny::selectInput(ns("mlTarget"), "Variable cible (à prédire)", choices = NULL),
              shiny::uiOutput(ns("mlTaskInfo")),
              shiny::selectizeInput(ns("mlPreds"), "Variables explicatives", choices = NULL,
                             multiple = TRUE),
              hstat_partition_ui(ns, "ml"),
              shiny::numericInput(ns("mlSeed"), "Graine aléatoire",
                                  value = 123, min = 1, step = 1),
              shiny::checkboxInput(ns("mlStab"),
                "Comparer aussi chaque modèle sur les seules variables stables, et proposer le plus stable", TRUE),
              shiny::conditionalPanel(
                condition = sprintf("input['%s']", ns("mlStab")),
                shiny::selectInput(ns("mlStabMeth"), "Méthode de sélection",
                                   choices = HSTAT_STAB_METHODES),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("mlStabSeuil"), "Seuil de stabilité (%)",
                                         value = 75, min = 50, max = 100, step = 5)),
                  shiny::column(6, shiny::numericInput(ns("mlStabB"), "Nombre de tirages",
                                         value = 100, min = 20, max = 500, step = 10))),
                shiny::tags$small(style = "color:#5f6b7a; display:block; margin-bottom:8px;",
                  "La sélection est refaite sur des moitiés tirées au hasard du jeu d'entraînement ; une variable est gardée si elle ressort dans au moins la part de tirages demandée. La validation et le test n'y participent pas. Chaque modèle est ajusté avec les variables stables et avec toutes les variables ; le modèle proposé est choisi automatiquement parmi tous.")),
              shiny::checkboxGroupInput(ns("mlModels"), "Modèles à comparer",
                choices = .ml_catalog(),
                selected = HSTAT_ML_DEFAUT$regression),
              shiny::tags$details(
                shiny::tags$summary(style = "cursor:pointer; font-weight:600;",
                             shiny::icon("gears"), " Hyperparamètres"),
                shiny::checkboxInput(ns("hpAuto"),
                  "Recherche automatique des hyperparamètres (grille + validation) — recommandé",
                  value = TRUE),
                shiny::tags$small(style = "color:#6b7280; display:block; margin-bottom:8px;",
                  "Pour chaque modèle, une grille de réglages est ajustée sur le jeu d'entraînement et évaluée sur le jeu de validation ; le meilleur réglage est retenu. Le jeu de test reste totalement à l'écart de cette recherche. Les valeurs ci-dessous ne servent que si la recherche automatique est décochée."),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("hpAlpha"), "Elastic-Net : alpha (entre 0 et 1)",
                                         value = 0.5, min = 0, max = 1, step = 0.1)),
                  shiny::column(6, shiny::numericInput(ns("hpCp"), "rpart : complexité (cp)",
                                         value = 0.01, min = 0, max = 0.2, step = 0.005))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("hpTrees"), "Forêt : nb d'arbres",
                                         value = 300, min = 50, max = 2000, step = 50)),
                  shiny::column(6, shiny::numericInput(ns("hpRounds"), "xgboost : itérations",
                                         value = 150, min = 20, max = 2000, step = 10))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("hpDepth"), "xgboost : profondeur",
                                         value = 4, min = 1, max = 12, step = 1)),
                  shiny::column(6, shiny::numericInput(ns("hpEta"), "xgboost : taux d'apprentissage",
                                         value = 0.1, min = 0.01, max = 1, step = 0.01))),
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput(ns("hpKernel"), "SVM : noyau",
                           choices = c("radial", "linear", "polynomial", "sigmoid"))),
                  shiny::column(6, shiny::numericInput(ns("hpCost"), "SVM : coût C",
                                         value = 1, min = 0.01, max = 100, step = 0.5))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("hpK"), "kNN : nombre de voisins k",
                                         value = 7, min = 1, max = 100, step = 2))),
                shiny::tags$h5(style = "font-weight:600; margin-top:10px;",
                               "Réseau de neurones"),
                hstat_nn_ui(ns, "ml")),
              shiny::actionButton(ns("mlRun"), "Entraîner et comparer",
                           icon = shiny::icon("play"), class = "btn-primary"),
              shiny::uiOutput(ns("mlRunUn")),
              shiny::tags$small(style = "color:#6b7280; display:block; margin-top:8px;",
                trf("Les lignes incomplètes sont écartées. Au-delà de %s lignes, l'entraînement porte sur un échantillon aléatoire (HSTAT_ML_MAX_N).",
                        format(HSTAT_ML_MAX_N, big.mark = " ")))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("trophy"), " Comparaison des modèles"),
              status = "success", width = 8, solidHeader = TRUE,
              withSpinner(DT::dataTableOutput(ns("mlCompare"))),
              hstat_export_table_ui(ns, "mlComp"),
              shiny::uiOutput(ns("mlBest")),
              shiny::tags$h5(style = "font-weight:600; margin-top:14px;",
                             shiny::icon("award"), " Choix automatique du modèle le plus stable"),
              DT::dataTableOutput(ns("mlChoix")),
              hstat_export_table_ui(ns, "mlCh"),
              shiny::uiOutput(ns("mlExclus")))),
        shiny::conditionalPanel(ns = ns, condition = "output.hasMlStab",
          shiny::fluidRow(
            shinydashboard::box(title = shiny::tagList(shiny::icon("filter"), " Stabilité des variables"),
                status = "primary", width = 12, solidHeader = TRUE, collapsible = TRUE,
                shiny::fluidRow(
                  shiny::column(7,
                    shiny::plotOutput(ns("mlStabPlot"), height = "380px"),
                    hstat_export_plot_ui(ns, "mlSt", width = 9, height = 6, theme = FALSE)),
                  shiny::column(5,
                    DT::dataTableOutput(ns("mlStabTable")),
                    hstat_export_table_ui(ns, "mlStab"),
                    shiny::uiOutput(ns("mlStabInterp"))))))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-area"), " Diagnostic du modèle sélectionné"),
              status = "primary", width = 8, solidHeader = TRUE,
              shiny::selectInput(ns("mlShow"), "Modèle affiché", choices = NULL),
              shiny::uiOutput(ns("mlDoc")),
              shiny::uiOutput(ns("mlHp")),
              withSpinner(shiny::plotOutput(ns("mlPlot"), height = "420px")),
              shiny::tabsetPanel(
                shiny::tabPanel("Téléchargement", shiny::div(style = "padding-top:10px;",
                         hstat_export_plot_ui(ns, "mlPl", theme = FALSE))),
                shiny::tabPanel("Apparence", shiny::div(style = "padding-top:10px;",
                         hstat_plot_opts_ui(ns, "mlO"))))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("table"), " Métriques & interprétation"),
              status = "info", width = 4, solidHeader = TRUE,
              DT::dataTableOutput(ns("mlMetrics")),
              hstat_export_table_ui(ns, "mlMet"),
              shiny::uiOutput(ns("mlInterp")))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("ranking-star"), " Importance des variables"),
              status = "warning", width = 6, solidHeader = TRUE,
              shiny::plotOutput(ns("mlImp"), height = "340px"),
              hstat_export_plot_ui(ns, "mlIm", width = 9, height = 6, theme = FALSE),
              shiny::uiOutput(ns("mlImpNote"))),
          shinydashboard::box(title = shiny::tagList(shiny::icon("border-all"), " Matrice de confusion / résidus"),
              status = "warning", width = 6, solidHeader = TRUE,
              shiny::plotOutput(ns("mlPlot2"), height = "340px"),
              hstat_export_plot_ui(ns, "mlP2", width = 9, height = 6, theme = FALSE))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("magic"), " Simulateur de prédictions"),
              status = "success", width = 12, solidHeader = TRUE,
              shiny::fluidRow(
                shiny::column(5,
                  shiny::h5(shiny::strong("1. Saisie manuelle d'un cas")),
                  shiny::fluidRow(shiny::uiOutput(ns("simForm"))),
                  shiny::actionButton(ns("simOne"), "Prédire ce cas",
                               icon = shiny::icon("bullseye"), class = "btn-success"),
                  shiny::uiOutput(ns("simOneOut"))),
                shiny::column(7,
                  shiny::h5(shiny::strong("2. Import d'un fichier de nouveaux cas (CSV/Excel)")),
                  shiny::fileInput(ns("simFile"), NULL, accept = c(".csv", ".xlsx")),
                  shiny::tags$small(style = "color:#6b7280;",
                    "Le fichier doit contenir les mêmes colonnes explicatives que ",
                    "le modèle ; la cible est inutile."),
                  DT::dataTableOutput(ns("simBatch")),
                  hstat_export_table_ui(ns, "simB"),
                  shiny::uiOutput(ns("simBatchInterp")))))))
      ,
      # NON SUPERVISÉ
      shiny::tabPanel(shiny::tagList(shiny::icon("object-group"), " Non supervisé (clustering)"),
        shiny::div(style = "padding-top:12px;"),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("sliders"), " Configuration"), status = "primary",
              width = 4, solidHeader = TRUE,
              shiny::selectizeInput(ns("clVars"), "Variables (numériques)",
                             choices = NULL, multiple = TRUE),
              shiny::selectInput(ns("clMethod"), "Méthode",
                choices = c("k-means" = "kmeans",
                            "Classification hiérarchique (CAH)" = "hclust",
                            "PAM (k-médoïdes)" = "pam",
                            "DBSCAN (densité)" = "dbscan",
                            "Mélanges gaussiens (mclust)" = "mclust")),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] != 'dbscan'", ns("clMethod")),
                shiny::numericInput(ns("clK"), "Nombre de groupes k",
                             value = 3, min = 2, max = 15, step = 1)),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'dbscan'", ns("clMethod")),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput(ns("clEps"), "eps (rayon)",
                                         value = 0.5, min = 0.01, step = 0.1)),
                  shiny::column(6, shiny::numericInput(ns("clMinPts"), "minPts",
                                         value = 5, min = 2, step = 1)))),
              shiny::checkboxInput(ns("clScale"), "Standardiser les variables", TRUE),
              shiny::uiOutput(ns("clDoc")),
              shiny::actionButton(ns("clRun"), "Lancer le clustering",
                           icon = shiny::icon("play"), class = "btn-primary")),
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-area"), " Visualisation des groupes"),
              status = "success", width = 8, solidHeader = TRUE,
              withSpinner(shiny::plotOutput(ns("clPlot"), height = "420px")),
              hstat_export_plot_ui(ns, "clPl", theme = FALSE))),
        shiny::fluidRow(
          shinydashboard::box(title = shiny::tagList(shiny::icon("chart-bar"), " Qualité : silhouette & coude"),
              status = "warning", width = 6, solidHeader = TRUE,
              shiny::plotOutput(ns("clQual"), height = "330px"),
              hstat_export_plot_ui(ns, "clQu", width = 9, height = 5, theme = FALSE)),
          shinydashboard::box(title = shiny::tagList(shiny::icon("table"), " Résultats & interprétation"),
              status = "info", width = 6, solidHeader = TRUE,
              DT::dataTableOutput(ns("clTable")),
              hstat_export_table_ui(ns, "clTab"),
              shiny::uiOutput(ns("clInterp"))))))
  )
}

mod_ml_server <- function(id, values) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observe({
      df <- values$cleanData
      shiny::req(df)
      shiny::updateSelectInput(session, "mlTarget", choices = names(df))
      num <- names(df)[vapply(df, is.numeric, logical(1))]
      shiny::updateSelectizeInput(session, "clVars", choices = num,
                           selected = utils::head(num, min(4, length(num))))
    })
    shiny::observeEvent(input$mlTarget, {
      df <- values$cleanData; shiny::req(df, nzchar(input$mlTarget %||% ""))
      shiny::updateSelectizeInput(session, "mlPreds",
        choices = setdiff(names(df), input$mlTarget),
        selected = setdiff(names(df), input$mlTarget))
    })

    task_of <- function(x)
      if (is.numeric(x) && length(unique(x[!is.na(x)])) > 10) "regression" else "classification"
    # La tache se lit sur les lignes completes, celles que l'entrainement verra
    tache <- shiny::reactive({
      df <- values$cleanData; cible <- input$mlTarget %||% ""
      shiny::req(df, nzchar(cible), cible %in% names(df))
      cols <- intersect(c(cible, input$mlPreds), names(df))
      task_of(df[[cible]][stats::complete.cases(df[, cols, drop = FALSE])])
    })
    tache_vue <- shiny::reactiveVal(NULL)
    shiny::observe({
      tk <- tache()
      if (identical(tk, shiny::isolate(tache_vue()))) return()
      tache_vue(tk)
      shiny::updateCheckboxGroupInput(session, "mlModels",
        choices = .ml_catalog(tk),
        selected = .ml_selection_tache(shiny::isolate(input$mlModels), tk))
      meth <- if (tk == "regression") HSTAT_STAB_METHODES
              else HSTAT_STAB_METHODES[HSTAT_STAB_METHODES != "backward"]
      shiny::updateSelectInput(session, "mlStabMeth", choices = meth,
        selected = hstat_garder_choix(shiny::isolate(input$mlStabMeth), meth, "enet"))
    })

    # Partition entraînement / validation / test
    partition <- hstat_partition_serveur(input, output, session, "ml", function() {
      df <- values$cleanData
      if (is.null(df) || !nzchar(input$mlTarget %||% "")) return(NULL)
      cols <- intersect(c(input$mlTarget, input$mlPreds), names(df))
      min(sum(stats::complete.cases(df[, cols, drop = FALSE])), HSTAT_ML_MAX_N)
    })

    output$mlTaskInfo <- shiny::renderUI({
      tk <- tache()
      shiny::div(class = "callout callout-info", shiny::icon("circle-info"),
          if (tk == "regression")
            " Cible numérique continue : tâche de RÉGRESSION (prédire une valeur)."
          else " Cible catégorielle (ou peu de valeurs distinctes) : tâche de CLASSIFICATION (prédire une classe).")
    })

    # Préparation commune
    prepare <- function() {
      df <- values$cleanData
      shiny::validate(shiny::need(!is.null(df), "Chargez d'abord des données."),
               shiny::need(nzchar(input$mlTarget %||% ""), "Choisissez la variable cible."),
               shiny::need(length(input$mlPreds %||% character(0)) > 0,
                    "Choisissez au moins une variable explicative."))
      target <- input$mlTarget
      preds  <- setdiff(input$mlPreds, target)
      d <- df[, c(target, preds), drop = FALSE]
      d <- d[stats::complete.cases(d), , drop = FALSE]
      shiny::validate(shiny::need(nrow(d) >= 20, "Au moins 20 lignes complètes sont requises."))
      task <- task_of(d[[target]])
      d <- hstat_cap_df_rows(d, max_n = HSTAT_ML_MAX_N, what = "Machine learning")
      if (task == "classification") {
        d[[target]] <- factor(d[[target]])
        shiny::validate(shiny::need(nlevels(d[[target]]) >= 2, "La cible doit avoir au moins 2 classes."),
                 shiny::need(min(table(d[[target]])) >= 2,
                      "Chaque classe doit compter au moins 2 observations."))
      } else d[[target]] <- as.numeric(d[[target]])
      for (v in preds) if (!is.numeric(d[[v]])) d[[v]] <- factor(d[[v]])
      # Noms internes sûrs pour les formules (accents/espaces)
      map <- stats::setNames(make.names(names(d), unique = TRUE), names(d))
      di <- d; names(di) <- unname(map)
      ti <- unname(map[target]); pi_ <- unname(map[preds])
      part <- partition()
      shiny::validate(shiny::need(isTRUE(part$ok), part$motif %||% ""))
      set.seed(hstat_graine(input$mlSeed))
      ix <- hstat_partition_indices(nrow(di), part$parts,
        strate = if (task == "classification") di[[ti]] else NULL)
      list(train = di[ix$entrainement, , drop = FALSE],
           val = di[ix$validation, , drop = FALSE],
           test = di[ix$test, , drop = FALSE], parts = part$parts,
           task = task, target = target, preds = preds, ti = ti, pi = pi_,
           map = map, ref = d,
           f = stats::as.formula(paste(ti, "~ .")))
    }

    # Matrice de design cohérente train/test/nouveaux cas
    mk_mm <- function(p, newdf) {
      tt <- stats::terms(stats::as.formula(paste("~", paste(p$pi, collapse = "+"))))
      xlev <- lapply(p$train[p$pi], function(x) if (is.factor(x)) levels(x) else NULL)
      xlev <- xlev[!vapply(xlev, is.null, logical(1))]
      mm <- stats::model.matrix(tt, data = newdf, xlev = xlev)
      mm[, colnames(mm) != "(Intercept)", drop = FALSE]
    }

    # Renomme un data.frame externe (noms d'origine -> noms internes) et le type
    to_internal <- function(p, nd_original) {
      al <- hstat_align_newdata(nd_original, p$ref, p$preds)
      if (is.null(al$data)) return(al)
      names(al$data) <- unname(p$map[p$preds])
      al
    }

    # Recherche d'hyperparamètres : ajustement sur l'entraînement, score sur la
    # validation. Le jeu de test n'est JAMAIS utilisé ici.
    tune_split <- function(p, cap = 20000) {
      borne <- function(d) if (nrow(d) > cap) d[sample.int(nrow(d), cap), , drop = FALSE] else d
      list(fit = borne(p$train), val = borne(p$val))
    }

    # Ajustement d'un modèle
    fit_ml <- function(idm, p) {
      tr <- p$train; te <- p$test; ti <- p$ti; cls <- p$task == "classification"
      need_pkg <- function(pkg) if (!requireNamespace(pkg, quietly = TRUE))
        stop(trf("Le package '%s' est requis (install.packages(\"%s\")).", pkg, pkg))
      pf <- NULL; imp <- NULL; label <- .ml_label(idm)
      auto <- isTRUE(input$hpAuto); hp <- if (auto) NULL else "réglages manuels"
      warn <- NULL   # diagnostic d'ajustement affiché sous les hyperparamètres

      if (idm == "lm") {
        if (cls) stop(tr("La régression linéaire prédit une valeur numérique : pour une cible catégorielle, choisissez la régression logistique."))
        if (auto) hp <- "aucun hyperparamètre à régler"
        m <- stats::lm(p$f, data = tr)
        pf <- function(nd) list(pred = as.numeric(stats::predict(m, nd)), prob = NULL)
        co <- summary(m)$coefficients
        imp <- data.frame(Variable = rownames(co)[-1],
                          Importance = abs(co[-1, "t value"]))
      } else if (idm == "logit") {
        if (!cls) stop(tr("La régression logistique prédit une classe : pour une cible numérique, choisissez la régression linéaire."))
        if (nlevels(tr[[ti]]) == 2) {
          if (auto) hp <- "aucun hyperparamètre à régler"
          gl <- hstat_glm_fit(p$f, data = tr, family = stats::binomial())
          m <- gl$fit; warn <- gl$note
          pf <- function(nd) { pr <- as.numeric(stats::predict(m, nd, type = "response"))
            list(pred = factor(levels(tr[[ti]])[1 + (pr > 0.5)], levels = levels(tr[[ti]])),
                 prob = pr) }
          co <- summary(m)$coefficients
          imp <- data.frame(Variable = rownames(co)[-1],
                            Importance = abs(co[-1, "z value"]))
        } else {
          need_pkg("nnet")
          hp <- trf("régression logistique multinomiale (%d classes)", nlevels(tr[[ti]]))
          m <- nnet::multinom(p$f, data = tr, trace = FALSE)
          pf <- function(nd) list(pred = stats::predict(m, nd),
                                  prob = stats::predict(m, nd, type = "probs"))
        }
      } else if (idm %in% c("ridge", "lasso", "enet")) {
        need_pkg("glmnet")
        x <- mk_mm(p, tr); y <- tr[[ti]]
        fam <- if (!cls) "gaussian" else if (nlevels(y) == 2) "binomial" else "multinomial"
        alpha <- switch(idm, ridge = 0, lasso = 1,
                        hstat_borne_client(input$hpAlpha, 0.5, 0, 1))
        if (idm == "enet" && auto) {
          grid <- c(0.1, 0.25, 0.5, 0.75, 0.9)
          xv <- mk_mm(p, p$val)
          sc <- vapply(grid, function(a) {
            mm <- glmnet::cv.glmnet(x, y, alpha = a, family = fam, nfolds = 5)
            pv <- if (!cls) as.numeric(stats::predict(mm, xv, s = "lambda.min"))
                  else as.character(stats::predict(mm, xv, s = "lambda.min", type = "class"))
            hstat_nn_erreur(p$val[[ti]], pv, cls)
          }, numeric(1))
          alpha <- grid[which.min(sc)]
        }
        m <- glmnet::cv.glmnet(x, y, alpha = alpha, family = fam)
        pf <- function(nd) {
          xn <- mk_mm(p, nd)
          if (!cls) list(pred = as.numeric(stats::predict(m, xn, s = "lambda.min")), prob = NULL)
          else {
            pr <- stats::predict(m, xn, s = "lambda.min", type = "response")
            cl <- stats::predict(m, xn, s = "lambda.min", type = "class")
            list(pred = factor(as.character(cl), levels = levels(y)),
                 prob = if (fam == "binomial") as.numeric(pr) else pr[, , 1])
          }
        }
        co <- stats::coef(m, s = "lambda.min")
        cof <- if (is.list(co)) lapply(co, as.matrix) else list(as.matrix(co))
        retenues <- Reduce(`|`, lapply(cof, function(k) k[-1, 1] != 0))
        lam <- format(signif(m$lambda.min, 3))
        hp <- if (idm == "ridge")
          trf("lambda = %s (validation croisée) ; Ridge garde toutes les variables, coefficients rétrécis", lam)
        else paste0(
          if (idm == "enet")
            if (auto) trf("alpha = %s (choisi sur la validation), ", format(round(alpha, 2)))
            else trf("alpha = %s (saisi), ", format(round(alpha, 2))),
          trf("lambda = %s (validation croisée) ; %d variable(s) retenue(s) sur %d", lam,
              sum(retenues), length(retenues)))
        if (fam != "multinomial")
          imp <- data.frame(Variable = rownames(cof[[1]])[-1],
                            Importance = abs(cof[[1]][-1, 1]))
      } else if (idm == "rpart") {
        need_pkg("rpart")
        trop <- hstat_cart_niveaux_bloquants(tr, ti, p$pi)
        if (length(trop)) {
          noms <- names(p$map)[match(names(trop), p$map)]
          stop(trf("Arbre CART non ajusté : avec une cible à %d classes, un prédicteur qualitatif à k modalités demande 2^(k-1) essais de coupure à chaque nœud. Trop de modalités (plus de %d) : %s. Regroupez ces modalités ou retirez ces variables.",
                   nlevels(droplevels(tr[[ti]])), HSTAT_CART_NIVEAUX_MAX,
                   paste(sprintf("%s (%d)", noms, trop), collapse = ", ")))
        }
        if (auto) {
          m0 <- rpart::rpart(p$f, data = tr, method = if (cls) "class" else "anova",
                             cp = 5e-4)
          cps <- unique(as.numeric(m0$cptable[, "CP"]))
          sc <- vapply(cps, function(cp) {
            mm <- rpart::prune(m0, cp = cp)
            pv <- if (cls) stats::predict(mm, p$val, type = "class")
                  else stats::predict(mm, p$val)
            hstat_nn_erreur(p$val[[ti]], pv, cls)
          }, numeric(1))
          cp_best <- cps[which.min(sc)]
          m <- rpart::prune(m0, cp = cp_best)
          hp <- trf("cp = %.4g (élagage au minimum d'erreur sur le jeu de validation, %d feuille(s))",
                        cp_best, sum(m$frame$var == "<leaf>"))
        } else
        m <- rpart::rpart(p$f, data = tr, method = if (cls) "class" else "anova",
                          cp = hstat_finite(input$hpCp, 0.01))
        pf <- function(nd) {
          if (!cls) list(pred = as.numeric(stats::predict(m, nd)), prob = NULL)
          else list(pred = stats::predict(m, nd, type = "class"),
                    prob = stats::predict(m, nd, type = "prob"))
        }
        if (length(m$variable.importance))
          imp <- data.frame(Variable = names(m$variable.importance),
                            Importance = as.numeric(m$variable.importance))
      } else if (idm == "rf") {
        need_pkg("randomForest")
        ntree <- hstat_borne_client(input$hpTrees, 300, 50, 2000)
        mtry_best <- NULL
        if (auto) {
          nv <- ncol(tr) - 1
          cands <- sort(unique(pmax(1, c(floor(sqrt(nv)), floor(nv / 3),
                                         floor(nv / 2)))))
          tsp <- tune_split(p)
          sc <- vapply(cands, function(mt) {
            mm <- randomForest::randomForest(p$f, data = tsp$fit,
                                             ntree = 150, mtry = mt)
            hstat_nn_erreur(tsp$val[[ti]], stats::predict(mm, tsp$val), cls)
          }, numeric(1))
          mtry_best <- cands[which.min(sc)]
          ntree <- max(ntree, 500)
          hp <- sprintf("mtry = %d (validation), ntree = %d", mtry_best, ntree)
        }
        m <- if (is.null(mtry_best))
          randomForest::randomForest(p$f, data = tr, ntree = ntree)
        else randomForest::randomForest(p$f, data = tr, ntree = ntree,
                                        mtry = mtry_best)
        pf <- function(nd) {
          if (!cls) list(pred = as.numeric(stats::predict(m, nd)), prob = NULL)
          else list(pred = stats::predict(m, nd),
                    prob = stats::predict(m, nd, type = "prob"))
        }
        iv <- randomForest::importance(m)
        imp <- data.frame(Variable = rownames(iv), Importance = as.numeric(iv[, 1]))
      } else if (idm == "xgb") {
        need_pkg("xgboost")
        x <- mk_mm(p, tr)
        obj <- if (!cls) "reg:squarederror"
               else if (nlevels(tr[[ti]]) == 2) "binary:logistic" else "multi:softprob"
        lab <- if (!cls) tr[[ti]] else as.numeric(tr[[ti]]) - 1
        depth <- as.integer(hstat_borne_client(input$hpDepth, 4, 1, 12))
        eta <- hstat_finite(input$hpEta, 0.1)
        nrounds <- as.integer(hstat_borne_client(input$hpRounds, 150, 20, 2000))
        if (auto) {
          tsp <- tune_split(p)
          xf <- mk_mm(p, tsp$fit); xv <- mk_mm(p, tsp$val)
          xv <- xv[, colnames(xf), drop = FALSE]
          lf <- if (!cls) tsp$fit[[ti]] else as.numeric(tsp$fit[[ti]]) - 1
          grid <- expand.grid(depth = c(3L, 5L, 7L), eta = c(0.05, 0.1, 0.3))
          nk <- nlevels(tr[[ti]])
          sc <- vapply(seq_len(nrow(grid)), function(i) {
            pi_ <- list(objective = obj, max_depth = grid$depth[i], eta = grid$eta[i])
            if (obj == "multi:softprob") pi_$num_class <- nk
            mm <- .hstat_xgb_fit(xf, lf, pi_, 150)
            pr <- .hstat_xgb_predict(mm, xv, if (cls) nk else 1L)
            pv <- if (!cls) pr
              else if (obj == "binary:logistic")
                levels(tr[[ti]])[1 + (pr > 0.5)]
              else levels(tr[[ti]])[max.col(pr)]
            hstat_nn_erreur(tsp$val[[ti]], pv, cls)
          }, numeric(1))
          b <- which.min(sc)
          depth <- grid$depth[b]; eta <- grid$eta[b]
          nrounds <- max(nrounds, 300L)
          hp <- trf("max_depth = %d, êta = %.2f (validation), nrounds = %d",
                        depth, eta, nrounds)
        }
        pars <- list(objective = obj, max_depth = depth, eta = eta)
        if (obj == "multi:softprob") pars$num_class <- nlevels(tr[[ti]])
        m <- .hstat_xgb_fit(x, lab, pars, nrounds)
        pf <- function(nd) {
          xn <- mk_mm(p, nd)
          miss <- setdiff(colnames(x), colnames(xn))
          if (length(miss)) { add <- matrix(0, nrow(xn), length(miss),
                                            dimnames = list(NULL, miss))
                              xn <- cbind(xn, add) }
          xn <- xn[, colnames(x), drop = FALSE]
          nk <- nlevels(tr[[ti]])
          pr <- .hstat_xgb_predict(m, xn, if (cls) nk else 1L)
          if (!cls) list(pred = as.numeric(pr), prob = NULL)
          else if (nk == 2)
            list(pred = factor(levels(tr[[ti]])[1 + (pr > 0.5)], levels = levels(tr[[ti]])),
                 prob = as.numeric(pr))
          else {
            pm <- pr
            colnames(pm) <- levels(tr[[ti]])
            list(pred = factor(colnames(pm)[max.col(pm)], levels = levels(tr[[ti]])),
                 prob = pm)
          }
        }
        iv <- xgboost::xgb.importance(model = m)
        if (nrow(iv)) imp <- data.frame(Variable = iv$Feature, Importance = iv$Gain)
      } else if (idm == "svm") {
        need_pkg("e1071")
        cost <- hstat_borne_client(input$hpCost, 1, 0.01, 100)
        kern <- input$hpKernel %||% "radial"
        if (auto) {
          tsp <- tune_split(p, cap = 4000)
          grid <- c(0.25, 1, 4, 16)
          sc <- vapply(grid, function(cc) {
            mm <- e1071::svm(p$f, data = tsp$fit, kernel = kern, cost = cc)
            hstat_nn_erreur(tsp$val[[ti]], stats::predict(mm, tsp$val), cls)
          }, numeric(1))
          cost <- grid[which.min(sc)]
          hp <- sprintf("noyau %s, C = %.2g (validation)", kern, cost)
        } else hp <- trf("noyau %s, C = %s (saisi)", kern, format(cost))
        # libsvm est superlineaire en n : l'ajustement final porte sur un echantillon
        trs <- if (nrow(tr) > HSTAT_SVM_MAX_N) tr[sample.int(nrow(tr), HSTAT_SVM_MAX_N), , drop = FALSE] else tr
        if (nrow(trs) < nrow(tr))
          hp <- paste0(hp,
                       trf(" ; entraîné sur %d lignes tirées de l'entraînement", nrow(trs)))
        m <- e1071::svm(p$f, data = trs, kernel = kern, cost = cost,
                        probability = cls)
        pf <- function(nd) {
          pr <- stats::predict(m, nd, probability = cls)
          if (!cls) list(pred = as.numeric(pr), prob = NULL)
          else {
            pm <- attr(pr, "probabilities")
            list(pred = pr,
                 prob = if (!is.null(pm)) pm[, levels(tr[[ti]]), drop = FALSE] else NULL)
          }
        }
      } else if (idm == "knn") {
        need_pkg("kknn")
        k <- as.integer(hstat_borne_client(input$hpK, 7, 1, 100))
        if (auto) {
          tsp <- tune_split(p, cap = 10000)
          grid <- c(3, 5, 7, 11, 15, 21, 31)
          grid <- grid[grid < nrow(tsp$fit)]
          sc <- vapply(grid, function(kk) {
            mm <- kknn::kknn(p$f, train = tsp$fit, test = tsp$val, k = kk)
            hstat_nn_erreur(tsp$val[[ti]], mm$fitted.values, cls)
          }, numeric(1))
          k <- grid[which.min(sc)]
          hp <- sprintf("k = %d voisins (validation)", k)
        }
        pf <- function(nd) {
          m <- kknn::kknn(p$f, train = tr, test = nd, k = k)
          if (!cls) list(pred = as.numeric(m$fitted.values), prob = NULL)
          else list(pred = m$fitted.values, prob = m$prob)
        }
      } else if (idm == "nb") {
        if (!cls) stop("Naïve Bayes ne s'applique qu'à la classification.")
        need_pkg("e1071")
        if (auto) hp <- "aucun hyperparamètre à régler"
        m <- e1071::naiveBayes(p$f, data = tr)
        pf <- function(nd) list(pred = stats::predict(m, nd),
                                prob = stats::predict(m, nd, type = "raw"))
      } else if (idm == "nnet") {
        need_pkg("nnet")
        num <- p$pi[vapply(tr[p$pi], is.numeric, logical(1))]
        ctr <- vapply(tr[num], mean, numeric(1))
        scl <- vapply(tr[num], stats::sd, numeric(1)); scl[!is.finite(scl) | scl == 0] <- 1
        sc <- function(d) { for (v in num) d[[v]] <- (d[[v]] - ctr[v]) / scl[v]; d }
        xm <- function(d) mk_mm(p, sc(d))
        n_in <- ncol(xm(utils::head(tr, 2)))
        n_out <- if (cls) nlevels(tr[[ti]]) else 1L
        n_sort <- if (cls && n_out == 2L) 1L else n_out
        archi <- hstat_nn_lire(input, "ml", n_entrees = n_in, n_sorties = n_sort,
                               n_obs = nrow(tr))
        # neuralnet porte une sortie par classe, meme a deux classes
        filtre <- hstat_nn_filtrer(archi$candidats, n_in, n_sort, n_sorties_profond = n_out)
        if (!length(filtre$candidats))
          stop(paste(c(tr("Aucune architecture de réseau ne peut être entraînée"),
                       archi$notes, filtre$notes), collapse = " : "))
        cand <- filtre$candidats
        y_ctr <- if (cls) 0 else mean(tr[[ti]])
        y_scl <- if (cls) 1 else max(stats::sd(tr[[ti]]), 1e-9)
        lv <- levels(tr[[ti]])
        pf_nnet <- function(m) function(nd) {
          nd <- sc(nd)
          if (!cls) return(list(pred = as.numeric(stats::predict(m, nd)), prob = NULL))
          pr <- stats::predict(m, nd)
          if (length(lv) == 2)
            list(pred = factor(lv[1 + (as.numeric(pr) > 0.5)], levels = lv),
                 prob = as.numeric(pr))
          else list(pred = factor(colnames(pr)[max.col(pr)], levels = lv), prob = pr)
        }
        fit_nnet <- function(d, h, dc, maxit)
          nnet::nnet(p$f, data = sc(d), size = h, decay = dc, maxit = maxit,
                     trace = FALSE, linout = !cls,
                     MaxNWts = 2 * hstat_nn_poids(n_in, h, n_sort) + 100)
        tsp <- tune_split(p, cap = HSTAT_NN_ESSAI_N)
        essai <- function(h) {
          if (length(h) == 1L) {
            decays <- if (auto) c(1e-4, 1e-3, 1e-2) else 5e-4
            ev <- vapply(decays, function(dc) {
              f <- pf_nnet(fit_nnet(tsp$fit, h, dc, 200))
              hstat_nn_erreur(tsp$val[[ti]], f(tsp$val)$pred, cls)
            }, numeric(1))
            list(err = min(ev), decay = decays[which.min(ev)])
          } else {
            nn <- hstat_nn_neuralnet(xm(tsp$fit), tsp$fit[[ti]], h, y_ctr = y_ctr,
                                     y_scl = y_scl, seuils = c(0.05, 0.1))
            list(err = hstat_nn_erreur(tsp$val[[ti]], nn$predict_fun(xm(tsp$val))$pred, cls),
                 decay = NA_real_, nn = nn)
          }
        }
        # Un seul candidat sans decay a regler : rien a comparer
        ess <- if (length(cand) == 1L && !(auto && length(cand[[1]]) == 1L))
          list(k = 1L, echec = FALSE, motifs = "",
               essais = list(list(decay = if (length(cand[[1]]) == 1L) 5e-4 else NA_real_)))
        else hstat_nn_essayer(cand, essai)
        k <- ess$k; echec <- ess$echec
        h <- cand[[k]]; decay <- ess$essais[[k]]$decay
        echantillon <- NULL
        if (length(h) == 1L) {
          m <- fit_nnet(tr, h, decay, 400)
          pf <- pf_nnet(m)
        } else {
          tra <- if (nrow(tr) > HSTAT_NN_ML_MAX_N)
            tr[sample.int(nrow(tr), HSTAT_NN_ML_MAX_N), , drop = FALSE] else tr
          nn <- ess$essais[[k]]$nn
          if (is.null(nn) || nrow(tsp$fit) != nrow(tra))
            nn <- hstat_nn_neuralnet(xm(tra), tra[[ti]], h, y_ctr = y_ctr, y_scl = y_scl,
                                     seuils = c(0.05, 0.1))
          pf <- function(nd) nn$predict_fun(xm(nd))
          if (nrow(tra) < nrow(tr)) echantillon <- nrow(tra)
        }
        archis <- function(l) paste(vapply(l, paste, character(1), collapse = "-"),
                                    collapse = " / ")
        notes <- c(archi$notes, filtre$notes,
          if (any(echec)) trf("architecture(s) %s non entraînée(s) : %s", archis(cand[echec]),
            paste(unique(ess$motifs[echec]), collapse = " ; ")))
        hp <- paste0(
          if (identical(archi$mode, "auto") && sum(!echec) == 1L && length(cand) == 1L)
            trf("%d couche(s) cachée(s) (automatique : l'effectif d'entraînement ne justifie pas un réseau plus profond)", length(h))
          else if (identical(archi$mode, "auto"))
            trf("%d couche(s) cachée(s) choisie(s) sur la validation parmi %d architecture(s) : %s",
                length(h), sum(!echec), archis(cand[!echec]))
          else trf("%d couche(s) cachée(s)", length(h)),
          trf(" ; neurones : %s", paste(h, collapse = " → ")),
          if (is.finite(decay)) trf(" ; decay = %s", format(signif(decay, 3))) else "",
          if (!is.null(echantillon))
            trf(" ; entraîné sur %d lignes tirées de l'entraînement", echantillon) else "")
        if (length(notes)) warn <- paste(notes, collapse = " ; ")
      } else stop("Modèle inconnu : ", idm)

      metr <- function(d) {
        o <- pf(d)
        list(o = o, m = if (cls) hstat_metrics_cls(d[[ti]], o$pred, o$prob)
                        else hstat_metrics_reg(d[[ti]], o$pred))
      }
      m_val <- metr(p$val)
      m_test <- metr(te)
      out <- m_test$o; mets <- m_test$m
      if (!is.null(imp)) imp <- imp[order(-imp$Importance), , drop = FALSE]
      list(ok = TRUE, label = label, predict_fun = pf, metrics = mets,
           metrics_val = m_val$m, pred_val = m_val$o$pred,
           pred = out$pred, prob = out$prob, imp = imp, hp = hp, auto = auto, warn = warn)
    }

    # Selection par stabilite, sur le seul entrainement. Changer le seuil relit
    # les frequences deja calculees au lieu de refaire les tirages.
    stab_vu <- NULL
    selectionner <- function(p) {
      meth <- input$mlStabMeth %||% "enet"
      B <- as.integer(hstat_borne_client(input$mlStabB, 100, 20, 500))
      seuil <- hstat_borne_client(input$mlStabSeuil, 75, 50, 100) / 100
      cle <- rlang::hash(list(p$train, p$pi, meth, B, input$mlSeed))
      if (!identical(stab_vu$cle, cle)) {
        set.seed(hstat_graine(input$mlSeed))
        s <- shiny::withProgress(message = "Sélection des variables stables", value = 0,
          hstat_stab_selection(p$train[p$pi], p$train[[p$ti]], meth, B,
                               avancer = function(i, n) shiny::incProgress(1 / n)))
        stab_vu <<- list(cle = cle, s = s)
      }
      s <- stab_vu$s
      nom <- function(v) p$preds[match(v, p$pi)]
      retenues <- hstat_stab_retenues(s$freq, seuil)
      s$retenues <- nom(retenues); s$internes <- p$pi[p$pi %in% retenues]
      s$freq$Variable <- nom(s$freq$Variable); s$constantes <- nom(s$constantes)
      s$paires$a <- nom(s$paires$a); s$paires$b <- nom(s$paires$b)
      c(s, list(seuil = seuil, graine = hstat_graine(input$mlSeed), methode = names(HSTAT_STAB_METHODES)[match(meth, HSTAT_STAB_METHODES)]))
    }
    restreindre <- function(p, internes) {
      p$preds <- p$preds[match(internes, p$pi)]; p$pi <- internes
      for (j in c("train", "val", "test")) p[[j]] <- p[[j]][, c(p$ti, internes), drop = FALSE]
      p
    }

    # Un modele deja ajuste sur les memes donnees et ses memes reglages est
    # garde ; le bouton d'un modele le reajuste toujours.
    etat <- shiny::reactiveVal(NULL)
    reglages <- function(id) rlang::hash(lapply(c("hpAuto", .ML_REGLAGES[[id]]),
                                                function(n) input[[n]]))
    lancer <- function(ids, seul) {
      p <- tryCatch(prepare(), error = function(e) e)
      if (inherits(p, "error")) return(etat(list(erreur = conditionMessage(p))))
      cat <- .ml_catalog()
      ids <- intersect(as.character(ids), cat)
      if (!length(ids)) return(etat(list(erreur = tr("Sélectionnez au moins un modèle."))))
      # La selection n'arrete jamais l'entrainement : faute de variables stables,
      # les modeles sont ajustes avec toutes les variables, et on le dit.
      # `p_tout` : le jeu complet, seulement si la selection a ecarte des variables.
      stab <- NULL; stab_note <- NULL; p_tout <- NULL
      sig_tout <- rlang::hash(list(p$train, p$val, p$test, p$task, p$target))
      if (isTRUE(input$mlStab)) {
        stab <- tryCatch(selectionner(p), error = function(e) e)
        if (inherits(stab, "error")) {
          stab_note <- trf("Sélection des variables stables impossible : %s Les modèles sont ajustés avec toutes les variables.",
                           conditionMessage(stab))
          stab <- NULL
        } else if (!length(stab$retenues))
          stab_note <- trf(
            "Aucune variable n'atteint le seuil de stabilité de %s %% : la plus fréquente, « %s », ressort dans %s %% des tirages. Les modèles sont ajustés avec toutes les variables.",
            format(100 * stab$seuil), stab$freq$Variable[1], format(round(100 * stab$freq$Frequence[1])))
        else if (length(stab$internes) == length(p$pi))
          stab_note <- tr("Toutes les variables sont stables : les modèles sont ajustés avec toutes les variables.")
        else {
          q <- restreindre(p, stab$internes)
          # Ridge, Lasso et Elastic-Net seuls, une seule variable stable
          sans <- function(p) all(vapply(union(ids, intersect(input$mlModels, cat)),
                                         function(i) !is.null(.ml_inapplicable(i, p)), logical(1)))
          if (sans(q) && !sans(p))
            stab_note <- trf("Aucun des modèles choisis ne s'applique aux seules variables stables (%s) : ils sont ajustés avec toutes les variables.",
                             paste(stab$retenues, collapse = ", "))
          else { p_tout <- p; p <- q }
        }
      }
      # Les variables ecartees comptent : la version « toutes les variables » en depend
      sig <- if (is.null(p_tout)) sig_tout else rlang::hash(list(sig_tout, p$pi))
      e0 <- shiny::isolate(etat())
      # Memes donnees : les modeles gardes et le nouveau partagent un seul exemplaire
      if (identical(e0$sig, sig)) { p <- e0$p; p_tout <- e0$p_tout }
      exclus <- unlist(lapply(stats::setNames(ids, ids), .ml_inapplicable, p = p))
      # Un modele lance seul ne fait pas oublier ceux deja ecartes et encore coches
      exclus_vus <- if (seul && identical(e0$sig, sig)) {
        anc <- setdiff(intersect(names(e0$exclus), input$mlModels), ids)
        c(e0$exclus[anc], exclus)
      } else exclus
      if (!length(setdiff(ids, names(exclus)))) {
        if (seul && identical(e0$sig, sig))
          return(etat(utils::modifyList(e0, list(exclus = exclus_vus, dernier = character(0)))))
        return(etat(list(stab = stab, erreur = trf("Aucun des modèles choisis ne s'applique aux variables choisies : %s",
          paste(sprintf("%s (%s)", .ml_label(names(exclus)), exclus), collapse = " ; ")))))
      }
      ids <- setdiff(ids, names(exclus))
      # Un echec se retente ; un resultat a d'autres reglages ne se compare pas.
      garde <- if (identical(e0$sig, sig)) e0$res else list()
      garde <- garde[vapply(names(garde), function(id) isTRUE(garde[[id]]$ok) &&
                              identical(garde[[id]]$sig_hp, reglages(id)), logical(1))]
      res <- garde[intersect(if (seul) union(input$mlModels, ids) else ids, names(garde))]
      a_faire <- if (seul) ids else setdiff(ids, names(res))
      # Graine propre au modele, tiree de son identifiant et non de son rang
      graine <- hstat_graine(input$mlSeed)
      graine_de <- function(id) hstat_graine(graine + strtoi(substr(rlang::hash(id), 1, 6), 16L))
      ajuster <- function(id, p) {
        set.seed(graine_de(id))
        tryCatch(fit_ml(id, p), error = function(e)
          list(ok = FALSE, err = conditionMessage(e), label = .ml_label(id)))
      }
      # La version « toutes les variables » ne depend pas des variables stables :
      # changer le seuil, la methode ou la case ne la reajuste pas.
      deja_tout <- function(id) {
        r <- e0$res[[id]]
        if (seul || !identical(e0$sig_tout, sig_tout) || !identical(r$sig_hp, reglages(id)))
          return(NULL)
        if (is.null(e0$p_tout)) r$tout <- NULL else r <- r$tout
        if (isTRUE(r$ok)) r
      }
      if (length(a_faire))
        shiny::withProgress(message = "Entraînement des modèles", value = 0, {
          for (id in a_faire) {
            shiny::incProgress(1 / length(a_faire), detail = .ml_label(id))
            if (is.null(p_tout)) r <- deja_tout(id) %||% ajuster(id, p)
            else {
              r <- ajuster(id, p)
              # Le meme modele avec toutes les variables, sur la meme validation
              if (isTRUE(r$ok)) r$tout <- deja_tout(id) %||% ajuster(id, p_tout)
            }
            r$sig_hp <- reglages(id); r$graine <- graine_de(id)
            res[[id]] <- r
          }
        })
      etat(list(res = res[intersect(cat, names(res))], p = p, sig = sig,
                sig_tout = sig_tout, p_tout = p_tout, stab_note = stab_note, graine = graine,
                dernier = if (seul) ids else a_faire, exclus = exclus_vus, stab = stab))
    }
    shiny::observeEvent(input$mlRun, lancer(input$mlModels %||% character(0), seul = FALSE))
    for (id_ml in .ml_catalog()) local({
      id <- id_ml
      shiny::observeEvent(input[[paste0("mlRun1_", id)]], lancer(id, seul = TRUE),
                          ignoreInit = TRUE)
    })
    fits <- shiny::reactive({
      e <- etat(); shiny::req(e)
      shiny::validate(shiny::need(is.null(e$erreur), e$erreur))
      e
    })

    output$mlRunUn <- shiny::renderUI({
      ids <- input$mlModels %||% character(0)
      if (!length(ids)) return(NULL)
      shiny::tags$div(style = "margin-top:10px;",
        shiny::tags$small(style = "color:#5f6b7a; display:block; margin-bottom:4px;",
          "Ou entraîner un seul modèle (les résultats des autres sont gardés) :"),
        lapply(ids, function(id)
          shiny::actionButton(ns(paste0("mlRun1_", id)), .ml_label(id),
                              icon = shiny::icon("play"), class = "btn-xs",
                              style = "margin:2px;",
                              `data-hstat-relance-cible` = ns("mlRun"))))
    })

    comp_df <- shiny::reactive({
      f <- fits(); shiny::req(f)
      cls <- f$p$task == "classification"
      # Le modèle se choisit sur la validation ; le test donne sa performance.
      rows <- lapply(f$res, function(r) {
        if (!isTRUE(r$ok))
          return(data.frame(Modele = r$label, V = NA, C1 = NA, C2 = NA, C3 = NA,
                            HP = "", Statut = trf("Échec : %s", r$err)))
        v <- function(m, d = r$metrics) .hstat_metrique(d, m)
        if (cls) data.frame(Modele = r$label,
                            V = v("Exactitude (accuracy)", r$metrics_val),
                            C1 = v("Exactitude (accuracy)"),
                            C2 = v("F1-score (macro)"), C3 = v("AUC (ROC)"),
                            HP = r$hp %||% "", Statut = "OK")
        else data.frame(Modele = r$label, V = v("RMSE", r$metrics_val),
                        C1 = v("RMSE"), C2 = v("MAE"),
                        C3 = v("R2"), HP = r$hp %||% "", Statut = "OK")
      })
      out <- do.call(rbind, rows)
      if (!is.null(f$p_tout))
        vt <- vapply(f$res, function(r) .hstat_metrique(r$tout$metrics_val,
          if (cls) "Exactitude (accuracy)" else "RMSE"), numeric(1))
      names(out) <- if (cls) c("Modèle", "Exactitude (validation)", "Exactitude (test)",
                               "F1 macro (test)", "AUC (test)",
                               "Hyperparamètres retenus", "Statut")
                    else c("Modèle", "RMSE (validation)", "RMSE (test)", "MAE (test)",
                           "R2 (test)", "Hyperparamètres retenus", "Statut")
      if (!is.null(f$p_tout))
        out <- cbind(out[1:5], stats::setNames(data.frame(vt), if (cls)
          "Exactitude (validation, toutes les variables)"
          else "RMSE (validation, toutes les variables)"), out[6:7])
      key <- if (cls) -out[[2]] else out[[2]]
      out[order(is.na(key), key), , drop = FALSE]
    })

    output$mlCompare <- DT::renderDataTable(
      DT::datatable(comp_df(), rownames = FALSE,
                    options = list(dom = "t", pageLength = 15, scrollX = TRUE)))
    hstat_export_table_handlers(output, "mlComp", function() comp_df(),
                                "ml_comparaison")

    # Choix automatique : chaque modele, avec les variables stables et avec
    # toutes, est evalue sur les memes tirages avec remise de la validation.
    choix_ml <- shiny::reactive({
      f <- fits(); cls <- f$p$task == "classification"
      cand <- list(); info <- NULL
      for (id in names(f$res)) for (tout in c(FALSE, if (!is.null(f$p_tout)) TRUE)) {
        cle <- .ml_cle(id, tout); w <- .ml_version(f, cle)
        if (!isTRUE(w$r$ok) || is.null(w$r$pred_val)) next
        cand[[cle]] <- w$r$pred_val
        info <- rbind(info, data.frame(cle = cle, label = w$r$label,
          vars = if (tout || is.null(f$p_tout)) "toutes" else "stables",
          nv = length(w$p$pi), rang = unname(.ML_COMPLEXITE[id]), stringsAsFactors = FALSE))
      }
      shiny::validate(shiny::need(length(cand), tr("Aucun modèle ajusté à comparer.")))
      set.seed(f$graine)
      err <- hstat_erreurs_bootstrap(f$p$val[[f$p$ti]], cand)
      ch <- hstat_choix_stable(err, list(info$nv, info$rang), bootstrap = TRUE)
      quoi <- ifelse(info$vars == "stables",
                     trf("Variables stables (%d)", info$nv), trf("Toutes les variables (%d)", info$nv))
      tab <- data.frame(info$label, unname(quoi), ch$Moyenne, ch$Ecart_type,
                        round(100 * ch$Part_meilleur, 1),
                        ifelse(ch$Retenu, tr("Oui"), tr("Non")), ch$Motif, stringsAsFactors = FALSE)
      names(tab) <- c(tr("Modèle"), tr("Variables"),
                      if (cls) tr("Taux d'erreur (validation, moyenne des tirages)")
                      else tr("RMSE (validation, moyenne des tirages)"),
                      tr("Écart-type"), tr("Part des tirages où il est le meilleur (%)"),
                      tr("Modèle retenu"), tr("Motif du choix"))
      o <- order(!ch$Retenu, ch$Moyenne)
      list(table = tab[o, , drop = FALSE], retenu = info$cle[ch$Retenu],
           info = info[ch$Retenu, ], meilleur = info$cle[which.min(ch$Moyenne)],
           # Le meme modele existe en deux versions : son nom seul ne dit pas laquelle
           meilleur_nom = local({
             i <- which.min(ch$Moyenne)
             if (is.null(f$p_tout)) info$label[i]
             else if (info$vars[i] == "stables") trf("%s — variables stables", info$label[i])
             else trf("%s — toutes les variables", info$label[i])
           }),
           cls = cls, B = nrow(err))
    })
    output$mlChoix <- DT::renderDataTable({
      dt <- DT::datatable(choix_ml()$table, rownames = FALSE,
                          options = list(dom = "t", pageLength = 30, scrollX = TRUE))
      DT::formatSignif(dt, 3:4, 4, mark = " ")
    })
    hstat_export_table_handlers(output, "mlCh", function() choix_ml()$table,
                                "ml_choix_modele_stable")

    output$mlBest <- shiny::renderUI({
      ch <- tryCatch(choix_ml(), error = function(e) NULL)
      f <- fits()
      note <- if (!is.null(f$stab_note))
        shiny::div(class = "callout callout-warning", style = "margin-top:10px;",
                   shiny::icon("triangle-exclamation"), " ", f$stab_note)
      if (is.null(ch)) return(note)
      r <- .ml_version(f, ch$retenu)$r
      v <- function(m) .hstat_metrique(r$metrics, m)
      quoi <- if (ch$info$vars == "stables") trf("variables stables, %d", ch$info$nv)
              else trf("toutes les variables, %d", ch$info$nv)
      shiny::tagList(
        shiny::div(class = "callout callout-info", style = "margin-top:10px;", shiny::icon("trophy"),
          shiny::strong(trf(" Modèle proposé : %s (%s). ", r$label, quoi)),
          if (ch$cls) trf("Exactitude en test : %s. ", format(round(v("Exactitude (accuracy)"), 3)))
          else trf("RMSE en test : %s. ", format(v("RMSE"), big.mark = " ")),
          trf("C'est le plus simple des modèles dont l'erreur de validation reste à moins d'une erreur-type de la plus faible, sur %d tirages avec remise du jeu de validation ; le jeu de test, resté à l'écart de l'entraînement et du choix, mesure sa performance.", ch$B),
          if (!identical(ch$meilleur, ch$retenu))
            trf(" L'erreur de validation la plus faible est celle de %s, mais l'écart tient dans une erreur-type et ce modèle est plus complexe.",
                ch$meilleur_nom)),
        note)
    })

    # Stabilite des variables : visible meme quand aucune n'atteint le seuil
    output$hasMlStab <- shiny::reactive(!is.null(etat()$stab))
    shiny::outputOptions(output, "hasMlStab", suspendWhenHidden = FALSE)
    stab_cur <- shiny::reactive({ s <- etat()$stab; shiny::req(s); s })
    stab_df <- shiny::reactive({
      s <- stab_cur()
      stats::setNames(data.frame(s$freq$Variable, round(100 * s$freq$Frequence, 1),
                                 ifelse(s$freq$Variable %in% s$retenues, tr("Oui"), tr("Non"))),
                      c("Variable", "Fréquence de sélection (%)", "Variable retenue"))
    })
    output$mlStabTable <- DT::renderDataTable(
      DT::datatable(stab_df(), rownames = FALSE,
                    options = list(dom = "tp", pageLength = 10, scrollX = TRUE)))
    hstat_export_table_handlers(output, "mlStab", function() stab_df(), "variables_stables",
      details_fun = function() {
        s <- stab_cur()
        hstat_details_techniques(
          "Methode de selection"   = s$methode,
          "Seuil de stabilite (%)" = 100 * s$seuil,
          "Tirages"                = s$B,
          "Lignes par tirage"      = s$lignes,
          "Graine aleatoire"       = s$graine)
      })
    stab_gg <- shiny::reactive({
      s <- stab_cur(); d <- utils::head(s$freq, 30)
      d$Statut <- ifelse(d$Variable %in% s$retenues, tr("Variable retenue"), tr("Variable écartée"))
      d$Variable <- factor(d$Variable, levels = rev(d$Variable))
      d$Frequence <- 100 * d$Frequence
      g <- ggplot2::ggplot(d, ggplot2::aes(Frequence, Variable, fill = Statut)) +
        ggplot2::geom_col() +
        ggplot2::geom_vline(xintercept = 100 * s$seuil, linetype = "dashed", color = "#e74c3c") +
        ggplot2::scale_fill_manual(values = stats::setNames(
          c(hstat_plot_opt(input, "mlO", "Col", "#2c7fb8"), "#b0bec5"),
          c(tr("Variable retenue"), tr("Variable écartée")))) +
        ggplot2::scale_x_continuous(limits = c(0, 100)) +
        ggplot2::labs(title = tr("Stabilité des variables"),
                      x = tr("Fréquence de sélection (%)"), y = NULL, fill = NULL)
      hstat_apply_plot_opts(g, input, "mlO")
    })
    output$mlStabPlot <- shiny::renderPlot(stab_gg())
    output$mlStDl <- hstat_export_plot_handler(input, "mlSt",
                       function() stab_gg(), "stabilite_variables")
    output$mlStabInterp <- shiny::renderUI({
      s <- stab_cur(); f <- s$freq
      limite <- f$Variable[f$Frequence >= 0.5 & !f$Variable %in% s$retenues]
      # Paire correlee gardee en entier : redondante ; sinon, selections partagees
      deux <- s$paires$a %in% s$retenues & s$paires$b %in% s$retenues
      pr <- s$paires[!deux, , drop = FALSE]
      paires <- function(d) paste(sprintf("%s / %s (r = %.2f)", d$a, d$b, d$r)[seq_len(min(5L, nrow(d)))],
                                  collapse = " ; ")
      shiny::tagList(
        shiny::div(class = "callout callout-info", style = "margin-top:10px;",
          shiny::icon("lightbulb"),
          trf(" %d variable(s) stable(s) sur %d, au seuil de %s %% sur %d tirages (%s) : %s.",
              length(s$retenues), nrow(f), format(100 * s$seuil), s$B, tr(s$methode),
              if (length(s$retenues)) paste(s$retenues, collapse = ", ") else tr("aucune variable")),
          if (length(limite))
            trf(" À la limite, retenue(s) dans la moitié des tirages au moins : %s.",
                paste(limite, collapse = ", "))),
        if (nrow(s$paires) || length(s$constantes) || s$echecs > 0 || s$interrompu)
          shiny::div(class = "callout callout-warning", style = "margin-top:4px;",
            shiny::icon("triangle-exclamation"),
            if (nrow(pr))
              trf(" Variables très corrélées, qui se partagent les sélections : %s. Une variable écartée peut être utile : gardez la plus facile à mesurer de chaque paire et relancez.",
                  paires(pr)),
            if (any(deux))
              trf(" Variables retenues mais redondantes, car très corrélées : %s. Une seule de chaque paire peut suffire : retirez l'autre et comparez.",
                  paires(s$paires[deux, , drop = FALSE])),
            if (length(s$constantes))
              trf(" Constante(s) sur l'entraînement, donc écartée(s) : %s.",
                  paste(s$constantes, collapse = ", ")),
            if (s$echecs > 0)
              trf(" %d tirage(s) en échec, non compté(s).", s$echecs),
            if (s$interrompu)
              trf(" Calcul arrêté au bout de %d secondes, avant tous les tirages demandés.",
                  as.integer(HSTAT_STAB_MAX_S))))
    })

    output$mlExclus <- shiny::renderUI({
      e <- etat(); ex <- e$exclus
      if (is.null(e) || !is.null(e$erreur) || !length(ex)) return(NULL)
      shiny::div(class = "callout callout-warning", style = "margin-top:10px;",
        shiny::icon("triangle-exclamation"),
        shiny::strong(" Non exécuté(s), les variables choisies ne s'y prêtent pas :"),
        shiny::tags$ul(style = "margin:4px 0 0 0;",
          lapply(names(ex), function(id)
            shiny::tags$li(sprintf("%s : %s", .ml_label(id), ex[[id]])))))
    })

    shiny::observeEvent(etat(), {
      f <- etat(); shiny::req(is.null(f$erreur))
      ok <- names(f$res)[vapply(f$res, function(r) isTRUE(r$ok), logical(1))]
      labs <- vapply(f$res[ok], function(r) r$label, character(1))
      # Avec les variables stables, chaque modele existe en deux versions
      if (!is.null(f$p_tout)) {
        tt <- ok[vapply(f$res[ok], function(r) isTRUE(r$tout$ok), logical(1))]
        labs <- c(trf("%s — variables stables", labs), trf("%s — toutes les variables", labs[tt]))
        ok <- c(ok, vapply(tt, .ml_cle, character(1), tout = TRUE, USE.NAMES = FALSE))
      }
      propose <- tryCatch(shiny::isolate(choix_ml())$retenu, error = function(e) NULL)
      sel <- if (length(f$dernier) == 1L && f$dernier %in% ok) f$dernier
             else if (length(propose) && propose %in% ok) propose
             else if (isTRUE(input$mlShow %in% ok)) input$mlShow
             else if (length(ok)) ok[1] else NULL
      shiny::updateSelectInput(session, "mlShow", choices = stats::setNames(ok, labs),
                        selected = sel)
    })

    output$mlDoc <- shiny::renderUI({
      shiny::req(nzchar(input$mlShow %||% ""))
      hstat_model_doc_ui(.ml_id(input$mlShow))
    })
    output$mlHp <- shiny::renderUI({
      c0 <- tryCatch(cur(), error = function(e) NULL)
      if (is.null(c0)) return(NULL)
      shiny::tagList(
        if (!is.null(c0$r$hp))
          shiny::div(class = "callout callout-success", style = "margin-top:4px;",
              shiny::icon("gears"), shiny::strong(" Hyperparamètres retenus : "), c0$r$hp,
              " — les métriques et graphiques ci-dessous sont calculés avec ces réglages."),
        # Diagnostic d'ajustement (ex. non-convergence / séparation d'un GLM) :
        # affiché ici plutôt que laissé en avertissement dans la console.
        if (!is.null(c0$r$warn))
          shiny::div(class = "callout callout-warning", style = "margin-top:4px;",
              shiny::icon("triangle-exclamation"), shiny::strong(" Diagnostic d'ajustement : "),
              c0$r$warn))
    })
    output$clDoc <- shiny::renderUI(hstat_model_doc_ui(input$clMethod %||% "kmeans"))

    cur <- shiny::reactive({
      f <- fits(); shiny::req(f, nzchar(input$mlShow %||% ""))
      w <- .ml_version(f, input$mlShow)
      shiny::validate(shiny::need(isTRUE(w$r$ok), "Ce modèle a échoué sur ces données."))
      w
    })

    # Graphique principal : obs vs préd / ROC
    main_gg <- shiny::reactive({
      c0 <- cur(); r <- c0$r; p <- c0$p
      col <- hstat_plot_opt(input, "mlO", "Col", "#2c7fb8")
      g <- if (p$task == "regression") {
        d <- data.frame(obs = p$test[[p$ti]], pred = as.numeric(r$pred))
        ggplot2::ggplot(d, ggplot2::aes(obs, pred)) +
          ggplot2::geom_point(color = col, alpha = 0.55, size = 1.6) +
          ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                               color = "#e74c3c") +
          ggplot2::labs(title = trf("%s — observé vs prédit (test)", r$label),
                        x = "Valeur observée", y = "Valeur prédite")
      } else if (nlevels(p$test[[p$ti]]) == 2 && !is.null(r$prob) &&
                 requireNamespace("pROC", quietly = TRUE)) {
        pr <- if (is.matrix(r$prob) || is.data.frame(r$prob))
                as.numeric(r$prob[, ncol(r$prob)]) else as.numeric(r$prob)
        ro <- pROC::roc(p$test[[p$ti]], pr, quiet = TRUE,
                        levels = levels(p$test[[p$ti]]), direction = "<")
        d <- data.frame(fpr = 1 - ro$specificities, tpr = ro$sensitivities)
        ggplot2::ggplot(d, ggplot2::aes(fpr, tpr)) +
          ggplot2::geom_line(color = col, linewidth = 1) +
          ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
          ggplot2::labs(title = sprintf("%s — courbe ROC (AUC = %.3f)",
                                        r$label, as.numeric(pROC::auc(ro))),
                        x = "Taux de faux positifs", y = "Taux de vrais positifs")
      } else {
        d <- as.data.frame(table(Observe = p$test[[p$ti]], Predit = r$pred))
        tot <- stats::ave(d$Freq, d$Observe, FUN = sum)
        d$Pct <- ifelse(tot > 0, 100 * d$Freq / tot, 0)
        ggplot2::ggplot(d, ggplot2::aes(Predit, Observe, fill = Freq)) +
          ggplot2::geom_tile() +
          ggplot2::geom_text(ggplot2::aes(label = sprintf("%d\n(%.0f %%)", Freq, Pct)),
                             color = "white", lineheight = 0.9) +
          ggplot2::scale_fill_gradient(low = "#90a4ae", high = col) +
          ggplot2::labs(title = trf("%s — matrice de confusion (test)", r$label),
                        caption = "Pourcentages par ligne : part de chaque classe observée. Diagonale = bien classés.")
      }
      hstat_apply_plot_opts(g, input, "mlO")
    })
    output$mlPlot <- shiny::renderPlot(main_gg())
    output$mlPlDl <- hstat_export_plot_handler(input, "mlPl",
                       function() main_gg(), "ml_diagnostic")

    # Graphique secondaire : confusion / résidus
    second_gg <- shiny::reactive({
      c0 <- cur(); r <- c0$r; p <- c0$p
      col <- hstat_plot_opt(input, "mlO", "Col", "#2c7fb8")
      g <- if (p$task == "regression") {
        d <- data.frame(res = p$test[[p$ti]] - as.numeric(r$pred))
        ggplot2::ggplot(d, ggplot2::aes(res)) +
          ggplot2::geom_histogram(bins = 30, fill = col, color = "white") +
          ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#e74c3c") +
          ggplot2::labs(title = "Distribution des erreurs (test)",
                        x = "Erreur (observé − prédit)", y = "Effectif")
      } else {
        d <- as.data.frame(table(Observe = p$test[[p$ti]], Predit = r$pred))
        tot <- stats::ave(d$Freq, d$Observe, FUN = sum)
        d$Pct <- ifelse(tot > 0, 100 * d$Freq / tot, 0)
        ggplot2::ggplot(d, ggplot2::aes(Predit, Observe, fill = Freq)) +
          ggplot2::geom_tile() +
          ggplot2::geom_text(ggplot2::aes(label = sprintf("%d\n(%.0f %%)", Freq, Pct)),
                             color = "white", lineheight = 0.9) +
          ggplot2::scale_fill_gradient(low = "#90a4ae", high = col) +
          ggplot2::labs(title = "Matrice de confusion (test)",
                        caption = "Pourcentages par ligne : part de chaque classe observée. Diagonale = bien classés.")
      }
      hstat_apply_plot_opts(g, input, "mlO")
    })
    output$mlPlot2 <- shiny::renderPlot(second_gg())
    output$mlP2Dl <- hstat_export_plot_handler(input, "mlP2",
                       function() second_gg(), "ml_confusion_ou_erreurs")

    # Importance des variables
    imp_gg <- shiny::reactive({
      c0 <- cur()
      shiny::validate(shiny::need(!is.null(c0$r$imp) && nrow(c0$r$imp) > 0,
        "Importance non disponible pour ce modèle (SVM, kNN, Naïve Bayes n'en fournissent pas nativement)."))
      d <- utils::head(c0$r$imp, 20)
      d$Variable <- factor(d$Variable, levels = rev(d$Variable))
      g <- ggplot2::ggplot(d, ggplot2::aes(Importance, Variable)) +
        ggplot2::geom_col(fill = hstat_plot_opt(input, "mlO", "Col", "#2c7fb8")) +
        ggplot2::labs(title = trf("Importance des variables — %s", c0$r$label),
                      y = NULL)
      hstat_apply_plot_opts(g, input, "mlO")
    })
    output$mlImp <- shiny::renderPlot(imp_gg())
    output$mlImDl <- hstat_export_plot_handler(input, "mlIm",
                       function() imp_gg(), "importance_variables")
    output$mlImpNote <- shiny::renderUI({
      c0 <- cur()
      if (is.null(c0$r$imp) || nrow(c0$r$imp) == 0) return(NULL)
      shiny::div(class = "callout callout-info", style = "margin-top:8px;", shiny::icon("lightbulb"),
          trf(" La variable la plus déterminante est « %s » : c'est elle que le modèle exploite le plus pour prédire « %s ». Les variables en bas de classement peuvent souvent être retirées sans perte de performance.",
                  c0$r$imp$Variable[1], c0$p$target))
    })

    # Métriques + interprétation
    output$mlMetrics <- DT::renderDataTable(
      DT::datatable(hstat_metriques_val_test(cur()$r$metrics_val, cur()$r$metrics),
                    rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
    hstat_export_table_handlers(output, "mlMet",
      function() hstat_metriques_val_test(cur()$r$metrics_val, cur()$r$metrics),
      "ml_metriques",
      # Un RMSE seul ne se rattache a aucune analyse : le classeur porte donc
      # en seconde feuille de quoi refaire exactement ce calcul.
      details_fun = function() {
        c0 <- cur(); p <- c0$p; r <- c0$r
        hstat_details_techniques(
          "Modele"                       = r$label,
          "Tache"                        = if (identical(p$task, "classification"))
                                             "Classification" else "Regression",
          "Variable cible"               = p$target,
          "Nombre de predicteurs"        = length(p$preds),
          "Predicteurs"                  = p$preds,
          "Selection par stabilite"      = if (!is.null(st <- fits()$stab) &&
                                                !is.null(fits()$p_tout) &&
                                                !endsWith(input$mlShow, "@tout"))
                                             sprintf("%s, seuil %s %%, %d tirages",
                                                     st$methode, format(100 * st$seuil), st$B),
          "Observations (apprentissage)" = nrow(p$train),
          "Observations (validation)"    = nrow(p$val),
          "Observations (test)"          = nrow(p$test),
          "Partition (%)"                = sprintf("%s / %s / %s",
                                             p$parts[["entrainement"]],
                                             p$parts[["validation"]], p$parts[["test"]]),
          "Graine aleatoire"             = r$graine %||% hstat_graine(input$mlSeed),
          "Hyperparametres"              = r$hp)
      })

    output$mlInterp <- shiny::renderUI({
      c0 <- cur()
      shiny::div(class = "callout callout-info", style = "margin-top:10px;",
          shiny::icon("lightbulb"), shiny::strong(" Interprétation : "),
          hstat_model_interpretation(c0$p$task, c0$r$metrics, c0$r$label,
                                     nrow(c0$p$train), nrow(c0$p$test),
            n_val = nrow(c0$p$val),
            notes = if (is.null(c0$r$hp) || identical(c0$r$hp, "réglages manuels")) NULL
              else if (isTRUE(c0$r$auto))
                trf("Hyperparamètres retenus par la recherche automatique : %s.", c0$r$hp)
              else trf("Réglages saisis : %s.", c0$r$hp)))
    })

    # Simulateur
    output$simForm <- shiny::renderUI({
      c0 <- tryCatch(cur(), error = function(e) NULL)
      if (is.null(c0)) return(shiny::tags$em("Entraînez d'abord un modèle."))
      hstat_sim_inputs_ui(ns, c0$p$ref, c0$p$preds, "simv")
    })

    shiny::observeEvent(input$simOne, {
      output$simOneOut <- shiny::renderUI({
        c0 <- cur()
        nd0 <- hstat_sim_collect(input, c0$p$ref, c0$p$preds, "simv")
        al <- to_internal(c0$p, nd0)
        shiny::validate(shiny::need(!is.null(al$data), al$warn %||% "Saisie invalide."))
        out <- tryCatch(c0$r$predict_fun(al$data), error = function(e) e)
        shiny::validate(shiny::need(!inherits(out, "error"),
                      if (inherits(out, "error")) conditionMessage(out) else ""))
        val <- if (c0$p$task == "regression")
          format(round(as.numeric(out$pred)[1], 4), big.mark = " ")
          else as.character(out$pred[1])
        conf <- if (c0$p$task == "classification" && !is.null(out$prob)) {
          pm <- if (is.matrix(out$prob) || is.data.frame(out$prob)) max(out$prob[1, ])
                else max(out$prob[1], 1 - out$prob[1])
          sprintf(" (confiance : %.1f %%)", 100 * pm)
        } else ""
        shiny::div(class = "callout callout-info", style = "margin-top:10px;",
            shiny::icon("bullseye"),
            shiny::strong(trf(" Prédiction de « %s » : %s%s. ", c0$p$target, val, conf)),
            if (c0$p$task == "regression")
              "Valeur estimée par le modèle pour le cas saisi ; sa fiabilité correspond aux métriques du jeu de test (voir RMSE/MAE)."
            else "Classe la plus probable selon le modèle pour le cas saisi.")
      })
    })

    sim_batch <- shiny::reactive({
      shiny::req(input$simFile$datapath)
      c0 <- cur()
      nd0 <- tryCatch({
        if (grepl("\\.xlsx$", input$simFile$name, ignore.case = TRUE))
          hstat_lire_excel(input$simFile$datapath)
        else utils::read.csv(input$simFile$datapath, check.names = FALSE)
      }, error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(nd0), "Fichier importé illisible."))
      al <- to_internal(c0$p, nd0)
      shiny::validate(shiny::need(!is.null(al$data), al$warn %||% "Colonnes incompatibles."))
      if (!is.null(al$warn))
        shiny::showNotification(al$warn, type = "warning", duration = 8)
      keep <- stats::complete.cases(al$data)
      shiny::validate(shiny::need(any(keep), "Aucune ligne complète exploitable dans le fichier."))
      out <- c0$r$predict_fun(al$data[keep, , drop = FALSE])
      res <- nd0[keep, , drop = FALSE]
      res[[paste0("Prediction_", c0$p$target)]] <-
        if (c0$p$task == "regression") round(as.numeric(out$pred), 4)
        else as.character(out$pred)
      if (c0$p$task == "classification" && !is.null(out$prob)) {
        pm <- if (is.matrix(out$prob) || is.data.frame(out$prob))
                apply(as.matrix(out$prob), 1, max)
              else pmax(as.numeric(out$prob), 1 - as.numeric(out$prob))
        res$Confiance <- round(pm, 4)
      }
      res
    })
    output$simBatch <- DT::renderDataTable(
      DT::datatable(sim_batch(), rownames = FALSE,
                    options = list(pageLength = 8, scrollX = TRUE)))
    hstat_export_table_handlers(output, "simB", function() sim_batch(),
                                "predictions_nouveaux_cas")
    output$simBatchInterp <- shiny::renderUI({
      d <- tryCatch(sim_batch(), error = function(e) NULL)
      if (is.null(d)) return(NULL)
      c0 <- cur()
      pc <- d[[paste0("Prediction_", c0$p$target)]]
      shiny::div(class = "callout callout-info", style = "margin-top:8px;", shiny::icon("lightbulb"),
          if (c0$p$task == "regression")
            trf(" %d cas prédits. Valeurs prédites : moyenne = %s, min = %s, max = %s.",
                    nrow(d), format(round(mean(as.numeric(pc)), 3), big.mark = " "),
                    format(round(min(as.numeric(pc)), 3), big.mark = " "),
                    format(round(max(as.numeric(pc)), 3), big.mark = " "))
          else trf(" %d cas prédits. Classe la plus fréquente : « %s » (%d cas).",
                       nrow(d), names(sort(table(pc), decreasing = TRUE))[1],
                       max(table(pc))))
    })

    # NON SUPERVISÉ
    clres <- shiny::eventReactive(input$clRun, {
      df <- values$cleanData
      shiny::validate(shiny::need(!is.null(df), "Chargez d'abord des données."),
               shiny::need(length(input$clVars %||% character(0)) >= 2,
                    "Choisissez au moins 2 variables numériques."))
      d0 <- df[, input$clVars, drop = FALSE]
      d0 <- d0[stats::complete.cases(d0), , drop = FALSE]
      shiny::validate(shiny::need(nrow(d0) >= 10, "Au moins 10 lignes complètes sont requises."))
      d0 <- hstat_cap_df_rows(d0, max_n = HSTAT_DIST_MAX_N, what = "Clustering")
      x <- as.matrix(d0)
      if (isTRUE(input$clScale)) x <- scale(x)
      k <- max(2, min(15, as.integer(hstat_finite(input$clK, 3))))
      meth <- input$clMethod %||% "kmeans"
      set.seed(123)
      # La matrice des distances sert a la CAH ET a la silhouette : une seule,
      # O(n^2) en temps et en memoire (100 Mo a 5000 lignes).
      dx <- NULL
      dist_x <- function() { if (is.null(dx)) dx <<- stats::dist(x); dx }
      cl <- switch(meth,
        kmeans = stats::kmeans(x, centers = k, nstart = 20)$cluster,
        hclust = stats::cutree(stats::hclust(dist_x(), method = "ward.D2"), k = k),
        pam    = { if (!requireNamespace("cluster", quietly = TRUE))
                     stop("Package 'cluster' requis.")
                   cluster::pam(x, k = k)$clustering },
        dbscan = { if (!requireNamespace("dbscan", quietly = TRUE))
                     stop("Package 'dbscan' requis (install.packages(\"dbscan\")).")
                   dbscan::dbscan(x, eps = hstat_finite(input$clEps, 0.5),
                                  minPts = as.integer(hstat_finite(input$clMinPts, 5)))$cluster },
        mclust = { if (!requireNamespace("mclust", quietly = TRUE))
                     stop("Package 'mclust' requis (install.packages(\"mclust\")).")
                   # Mclust() resout mclustBIC dans l'environnement appelant.
                   mclustBIC <- mclust::mclustBIC
                   mclust::Mclust(x, G = k, verbose = FALSE)$classification },
        stop("Méthode inconnue."))
      sil <- NA_real_
      if (length(unique(cl[cl > 0])) >= 2 &&
          requireNamespace("cluster", quietly = TRUE)) {
        keep <- cl > 0
        dk <- if (all(keep)) dist_x() else stats::dist(x[keep, , drop = FALSE])
        s <- cluster::silhouette(cl[keep], dk)
        sil <- mean(s[, 3])
      }
      list(x = x, cl = cl, d0 = d0, sil = sil, meth = meth, k = k)
    })

    cl_gg <- shiny::reactive({
      r <- clres(); shiny::req(r)
      pc <- stats::prcomp(r$x)
      d <- data.frame(PC1 = pc$x[, 1], PC2 = pc$x[, 2],
                      Groupe = factor(ifelse(r$cl == 0, "Bruit", r$cl)))
      pv <- 100 * summary(pc)$importance[2, 1:2]
      ggplot2::ggplot(d, ggplot2::aes(PC1, PC2, color = Groupe)) +
        ggplot2::geom_point(alpha = 0.6, size = 1.7) +
        ggplot2::stat_ellipse(data = subset(d, Groupe != "Bruit"), level = 0.9) +
        ggplot2::labs(title = trf("Groupes projetés sur le plan principal (%s)", r$meth),
                      x = sprintf("Dim 1 (%.1f %%)", pv[1]),
                      y = sprintf("Dim 2 (%.1f %%)", pv[2])) +
        ggplot2::theme_minimal(base_size = 13)
    })
    output$clPlot <- shiny::renderPlot(cl_gg())
    output$clPlDl <- hstat_export_plot_handler(input, "clPl",
                       function() cl_gg(), "clusters")

    cl_qual_gg <- shiny::reactive({
      r <- clres(); shiny::req(r)
      ks <- 2:min(10, nrow(r$x) - 1)
      wss <- vapply(ks, function(k)
        stats::kmeans(r$x, centers = k, nstart = 10)$tot.withinss, numeric(1))
      d <- data.frame(k = ks, wss = wss)
      ggplot2::ggplot(d, ggplot2::aes(k, wss)) +
        ggplot2::geom_line(color = "#2c7fb8") + ggplot2::geom_point(size = 2.5) +
        ggplot2::geom_vline(xintercept = r$k, linetype = "dashed", color = "#e74c3c") +
        ggplot2::labs(title = "Méthode du coude (inertie intra-groupe, k-means)",
                      x = "Nombre de groupes k", y = "Inertie intra-groupe") +
        ggplot2::theme_minimal(base_size = 13)
    })
    output$clQual <- shiny::renderPlot(cl_qual_gg())
    output$clQuDl <- hstat_export_plot_handler(input, "clQu",
                       function() cl_qual_gg(), "coude_clusters")

    cl_table <- shiny::reactive({
      r <- clres(); shiny::req(r)
      d <- r$d0; d$Groupe <- r$cl
      ag <- stats::aggregate(d[, setdiff(names(d), "Groupe"), drop = FALSE],
                             by = list(Groupe = d$Groupe), FUN = mean)
      ag$Effectif <- as.numeric(table(d$Groupe))
      cbind(ag[, c("Groupe", "Effectif")],
            round(ag[, setdiff(names(ag), c("Groupe", "Effectif")), drop = FALSE], 3))
    })
    output$clTable <- DT::renderDataTable(
      DT::datatable(cl_table(), rownames = FALSE,
                    options = list(dom = "t", pageLength = 15, scrollX = TRUE)))
    hstat_export_table_handlers(output, "clTab", function() {
      r <- clres(); d <- r$d0; d$Groupe <- r$cl; d
    }, "affectations_clusters")

    output$clInterp <- shiny::renderUI({
      r <- clres(); shiny::req(r)
      shiny::div(class = "callout callout-info", style = "margin-top:10px;",
          shiny::icon("lightbulb"), shiny::strong(" Interprétation : "),
          trf("La méthode %s a identifié %d groupe(s)%s. ", r$meth,
                  length(unique(r$cl[r$cl > 0])),
                  if (any(r$cl == 0)) trf(" (+ %d points de bruit)", sum(r$cl == 0)) else ""),
          if (is.finite(r$sil)) trf(
            "Silhouette moyenne = %.3f : %s Le tableau des moyennes par groupe (export CSV/Excel) sert de carte d'identité de chaque groupe : comparez les colonnes pour nommer les profils.",
            r$sil,
            if (r$sil >= 0.5) tr("structure de groupes nette et fiable.")
            else if (r$sil >= 0.25) tr("structure réelle mais frontières floues.")
            else tr("structure faible : les groupes se chevauchent, essayer un autre k ou une autre méthode."))
          else "Silhouette non calculable sur ce résultat.")
    })
  })
}
