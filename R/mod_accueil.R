# Accueil, logo, pastille du jeu charge et en-tetes de page.

# UNE ENTREE PAR ONGLET DU MENU : section, titre, icone et description.
# L'en-tete de chaque page, la grille des modules de l'accueil et la recherche
# en derivent ; un test confronte cette table aux entrees du menu.
HSTAT_PAGES <- list(
  load          = list(section = "1. Préparation des données", titre = "Chargement", icone = "upload",
                       desc = "Importez un fichier (CSV, Excel, SPSS, Stata, Parquet…) ou un jeu de données intégré à R."),
  explore       = list(section = "1. Préparation des données", titre = "Exploration", icone = "binoculars",
                       desc = "Repérez la structure, les valeurs manquantes et la distribution de chaque variable."),
  clean         = list(section = "1. Préparation des données", titre = "Nettoyage", icone = "broom",
                       desc = "Typez les colonnes, traitez les valeurs manquantes, aberrantes et les doublons."),
  filter        = list(section = "1. Préparation des données", titre = "Filtrage", icone = "filter",
                       desc = "Gardez les lignes et les colonnes utiles à l'analyse."),
  descriptive   = list(section = "2. Analyses descriptives", titre = "Statistiques descriptives", icone = "chart-bar",
                       desc = "Moyenne, dispersion et intervalles de confiance, par groupe si besoin."),
  visualization = list(section = "2. Analyses descriptives", titre = "Visualisation des données", icone = "chart-line",
                       desc = "Construisez la figure, réglez-la et exportez-la en haute résolution."),
  "corrélation" = list(section = "3. Analyses statistiques", titre = "Corrélations", icone = "link",
                       desc = "Mesurez la force et le sens des liens entre variables, et testez-les."),
  tests         = list(section = "3. Analyses statistiques", titre = "Tests statistiques", icone = "calculator",
                       desc = "Comparez des groupes ou une valeur de référence, conditions d'application vérifiées."),
  multiple      = list(section = "3. Analyses statistiques", titre = "Comparaisons post-hoc", icone = "sort-amount-down",
                       desc = "Situez les groupes qui diffèrent, avec leurs lettres et le test global."),
  multivariate  = list(section = "3. Analyses statistiques", titre = "Analyses multivariées", icone = "project-diagram",
                       desc = "ACP, AFC, ACM, AFDM, classification et analyses discriminantes."),
  genetique     = list(section = "3. Analyses statistiques", titre = "Sélection génétique", icone = "dna",
                       desc = "Héritabilité, aptitudes à la combinaison, AMMI, GGE et stabilité."),
  qualitative   = list(section = "3. Analyses statistiques", titre = "Analyses qualitatives", icone = "comments",
                       desc = "Tableaux croisés, échelles de Likert, textes et codage des réponses ouvertes."),
  yield         = list(section = "3. Analyses statistiques", titre = "Rendement/Gain de rendement", icone = "wheat-awn",
                       desc = "Rendement, gain et pertes de récolte par rapport au témoin."),
  threshold     = list(section = "3. Analyses statistiques", titre = "Seuils d'efficacité", icone = "gauge-high",
                       desc = "Efficacité d'Abbott de chaque modalité contre le témoin."),
  diversity     = list(section = "3. Analyses statistiques", titre = "Diversité écologique", icone = "leaf",
                       desc = "Indices de diversité alpha et bêta, richesse estimée et raréfaction."),
  epidemio      = list(section = "3. Analyses statistiques", titre = "Épidémiologie", icone = "virus-covid",
                       desc = "DLNM, taux d'incidence, survie, OR et RR, tests diagnostiques."),
  dl50          = list(section = "3. Analyses statistiques", titre = "DL50 / CL50", icone = "skull-crossbones",
                       desc = "Régression probit, doses létales et intervalles de Fieller."),
  timeseries    = list(section = "4. Modélisation & prédiction", titre = "Séries temporelles", icone = "clock",
                       desc = "Décomposition, ARIMA, ETS et prévision d'une série chronologique."),
  ml            = list(section = "4. Modélisation & prédiction", titre = "Machine Learning", icone = "robot",
                       desc = "Forêts aléatoires, XGBoost, SVM et validation croisée."),
  dl            = list(section = "4. Modélisation & prédiction", titre = "Deep Learning", icone = "brain",
                       desc = "Réseaux de neurones pour la régression et la classification."),
  design        = list(section = "5. Planification & outils", titre = "Plan & Puissance", icone = "flask",
                       desc = "Dispositifs expérimentaux, puissance et taille d'échantillon."),
  dosage        = list(section = "5. Planification & outils", titre = "Doses & dilutions", icone = "flask-vial",
                       desc = "Doses à l'hectare, solution mère et gammes de dilution."),
  cite          = list(section = "6. À propos", titre = "Citer HStat", icone = "quote-right",
                       desc = "La citation de HStat, dans le style de votre choix.")
)

# En-tete d'une page : section, titre (celui du menu) et description.
hstat_page_tete <- function(onglet) {
  pg <- HSTAT_PAGES[[onglet]]
  if (is.null(pg)) stop("Onglet sans en-tête déclaré : ", onglet)
  shiny::div(class = "hstat-page-tete",
    shiny::div(class = "hstat-surtitre", pg$section),
    shiny::h1(pg$titre),
    shiny::p(pg$desc))
}

# Un effectif s'ecrit en entier, jamais « 2e+06 ».
.hstat_entier <- function(n) formatC(as.numeric(n), format = "d", big.mark = " ")

# Logo du bandeau : le flacon, le nom et la version courte (majeur.mineur).
hstat_logo <- function() {
  v <- strsplit(hstat_version(), ".", fixed = TRUE)[[1]]
  court <- paste0("v", paste(utils::head(v, 2), collapse = "."))
  shiny::span(class = "hstat-logo",
    shiny::HTML(paste0(
      '<svg width="30" height="30" viewBox="0 0 64 64" aria-hidden="true" focusable="false">',
      '<rect width="64" height="64" rx="14" fill="#161a20"></rect>',
      '<path d="M26 10h12v3h-2v13.6l10.2 20.1A6 6 0 0 1 40.9 56H23.1a6 6 0 0 1-5.3-9.3l10.2-20.1V13h-2z" ',
      'fill="none" stroke="#7fb0ff" stroke-width="3.4" stroke-linejoin="round"></path>',
      '<path d="M21.5 43h21l3.2 6.3A4 4 0 0 1 42.9 55H21.1a4 4 0 0 1-2.8-5.7z" fill="#7fb0ff"></path></svg>')),
    shiny::span(class = "hstat-logo-nom", `data-hstat-notranslate` = NA, "HStat"),
    shiny::span(class = "hstat-logo-version", `data-hstat-notranslate` = NA, court))
}

# Pastille du bandeau : le jeu charge et ses dimensions, ou son absence.
hstat_jeu_pastille <- function(df, nom = NULL, n_total = NULL, p_total = NULL) {
  if (is.null(df)) {
    return(shiny::tags$a(href = "#", class = "hstat-jeu-pastille hstat-jeu-vide",
                         `data-hstat-aller` = "load",
                         shiny::icon("database"), shiny::span("Aucun jeu chargé")))
  }
  n <- if (length(n_total) && is.finite(n_total)) n_total else nrow(df)
  p <- if (length(p_total) && is.finite(p_total)) p_total else ncol(df)
  nom <- if (length(nom) && nzchar(nom)) nom else tr("Jeu de données")
  shiny::tags$a(href = "#", class = "hstat-jeu-pastille", `data-hstat-aller` = "load",
                title = nom,
                shiny::icon("database"),
                shiny::span(class = "hstat-jeu-nom", `data-hstat-notranslate` = NA, nom),
                shiny::span(class = "hstat-jeu-dim", `data-hstat-notranslate` = NA,
                            paste0(.hstat_entier(n), " × ", p)))
}

# PROFIL DU JEU DE DONNEES : un type par colonne, et ce qu'on en montre.
# Une chaine a peu de modalites est un facteur ; au-dela, du texte libre.
HSTAT_ACCUEIL_MODALITES_MAX <- 30L

hstat_accueil_type <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return("date")
  if (is.logical(x) || is.factor(x)) return("fac")
  if (is.numeric(x)) return("num")
  u <- length(unique(x[!is.na(x) & nzchar(as.character(x))]))
  if (u <= HSTAT_ACCUEIL_MODALITES_MAX) "fac" else "txt"
}

hstat_accueil_profil <- function(df) {
  if (is.null(df) || !ncol(df)) return(NULL)
  types <- vapply(df, hstat_accueil_type, character(1))
  detail <- vapply(seq_along(df), function(j) {
    x <- df[[j]]
    obs <- x[!is.na(x)]
    if (!length(obs)) return(tr("colonne vide"))
    switch(types[j],
      num = paste(format(signif(range(obs), 3), trim = TRUE), collapse = " – "),
      date = paste(format(range(obs)), collapse = " – "),
      fac = {
        niv <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(obs)))
        txt <- paste(utils::head(niv, 3), collapse = " · ")
        if (length(niv) > 3) txt <- paste0(txt, " · …")
        txt
      },
      trf("%s valeurs distinctes", length(unique(obs))))
  }, character(1))
  list(n = nrow(df), p = ncol(df), na = sum(is.na(df)),
       noms = names(df), types = unname(types), detail = detail,
       n_num = sum(types == "num"), n_fac = sum(types == "fac"),
       n_date = sum(types == "date"), n_txt = sum(types == "txt"))
}

# Accord du nombre : 0 et 1 au singulier, comme en francais.
.hstat_nb <- function(n, sing, plur) trf(if (n <= 1) sing else plur, .hstat_entier(n))

# ANALYSES SUGGEREES : deduites de la structure, jamais de valeurs inventees.
# La premiere est mise en avant ; les suivantes sont des tuiles.
hstat_accueil_suggestions <- function(pr) {
  if (is.null(pr)) return(list())
  num <- pr$noms[pr$types == "num"]
  fac <- pr$noms[pr$types == "fac"]
  s <- list()
  ajoute <- function(onglet, icone, titre, desc)
    s[[length(s) + 1L]] <<- list(onglet = onglet, icone = icone, titre = titre, desc = desc)
  if (length(num) && length(fac))
    ajoute("tests", "chart-column", tr("Comparer des groupes"),
           trf("Comparer %s entre les modalités de %s : ANOVA ou Kruskal-Wallis, conditions d'application vérifiées.",
               num[1], fac[1]))
  if (pr$na > 0)
    ajoute("clean", "broom", tr("Traiter les valeurs manquantes"),
           .hstat_nb(pr$na, "%s valeur manquante à examiner avant d'analyser.",
                     "%s valeurs manquantes à examiner avant d'analyser."))
  if (length(num) >= 2)
    ajoute("corrélation", "link", tr("Corrélations"),
           trf("Mesurer le lien entre les %s variables numériques.", length(num)))
  if (length(num) >= 3)
    ajoute("multivariate", "project-diagram", tr("Analyse en composantes principales"),
           trf("Résumer les %s variables numériques sur quelques axes.", length(num)))
  if (length(fac) >= 2)
    ajoute("qualitative", "table-cells", tr("Tableaux croisés"),
           trf("Croiser %s et %s, test du chi² à l'appui.", fac[1], fac[2]))
  if (pr$n_date >= 1 && length(num))
    ajoute("timeseries", "clock", tr("Séries temporelles"),
           trf("Suivre %s dans le temps et la prévoir.", num[1]))
  if (length(num))
    ajoute("descriptive", "chart-bar", tr("Statistiques descriptives"),
           .hstat_nb(length(num), "Moyenne, écart-type et intervalle de confiance de %s variable.",
                     "Moyenne, écart-type et intervalle de confiance de %s variables."))
  ajoute("visualization", "chart-line", tr("Visualisation des données"),
         tr("Une figure prête à publier, exportée en haute résolution."))
  s
}

# Les cinq etapes du parcours. Seul le chargement se constate : les autres
# restent des destinations, sans etat invente.
HSTAT_ACCUEIL_ETAPES <- list(
  list(onglet = "load", nom = "Charger les données"),
  list(onglet = "clean", nom = "Préparer les données"),
  list(onglet = "descriptive", nom = "Décrire les données"),
  list(onglet = "tests", nom = "Tester les hypothèses"),
  list(onglet = "visualization", nom = "Illustrer les résultats")
)

.hstat_accueil_etapes_ui <- function(charge) {
  courante <- if (charge) 2L else 1L
  shiny::tags$ol(class = "hstat-etapes", `aria-label` = "Parcours d'analyse",
    lapply(seq_along(HSTAT_ACCUEIL_ETAPES), function(i) {
      e <- HSTAT_ACCUEIL_ETAPES[[i]]
      cl <- if (charge && i == 1L) "hstat-fait" else if (i == courante) "hstat-courante" else NULL
      etat <- if (identical(cl, "hstat-fait")) tr("Étape faite")
              else if (identical(cl, "hstat-courante")) tr("Étape suivante")
              else trf("Étape %d", i)
      shiny::tags$li(class = cl,
        shiny::tags$a(href = "#", `data-hstat-aller` = e$onglet,
          `aria-current` = if (identical(cl, "hstat-courante")) "step" else NULL,
          shiny::span(class = "hstat-etape-etat", etat),
          shiny::span(class = "hstat-etape-nom", tr(e$nom))))
    }))
}

.hstat_accueil_modules_ui <- function() {
  ong <- setdiff(names(HSTAT_PAGES), c("load", "cite"))
  shiny::div(class = "hstat-modules",
    lapply(ong, function(o) {
      pg <- HSTAT_PAGES[[o]]
      shiny::tags$a(href = "#", class = "hstat-tuile", `data-hstat-aller` = o,
        shiny::tags$b(shiny::icon(pg$icone), shiny::span(pg$titre)),
        shiny::span(pg$desc))
    }))
}

.hstat_accueil_jeu_ui <- function(pr, nom) {
  max_v <- 6L
  k <- min(pr$p, max_v)
  libelles <- c(num = "NUM", fac = "FAC", date = "DATE", txt = "TXT")
  shiny::tags$section(class = "hstat-carte hstat-carte-jeu",
    shiny::div(class = "hstat-carte-tete",
      shiny::h2(if (length(nom) && nzchar(nom)) nom else tr("Jeu de données"),
                `data-hstat-notranslate` = if (length(nom) && nzchar(nom)) NA else NULL),
      shiny::tags$a(href = "#", `data-hstat-aller` = "explore", tr("Explorer le jeu"))),
    shiny::div(class = "hstat-chiffres",
      shiny::div(class = "hstat-chiffre",
        shiny::tags$b(.hstat_entier(pr$n)), shiny::span(tr("observations"))),
      shiny::div(class = "hstat-chiffre",
        shiny::tags$b(pr$p), shiny::span(tr("variables"))),
      shiny::div(class = if (pr$na > 0) "hstat-chiffre hstat-alerte" else "hstat-chiffre hstat-bon",
        shiny::tags$b(.hstat_entier(pr$na)), shiny::span(tr("valeurs manquantes")))),
    shiny::tags$ul(class = "hstat-variables",
      lapply(seq_len(k), function(j) {
        t <- pr$types[j]
        shiny::tags$li(
          shiny::span(class = paste0("hstat-type hstat-type-", t), `data-hstat-notranslate` = NA,
                      libelles[[t]]),
          shiny::span(class = "hstat-var-nom", `data-hstat-notranslate` = NA, pr$noms[j]),
          shiny::span(class = "hstat-var-detail", `data-hstat-notranslate` = NA, pr$detail[j]))
      }),
      if (pr$p > max_v)
        shiny::tags$li(class = "hstat-var-plus",
                       .hstat_nb(pr$p - max_v, "+ %s autre variable", "+ %s autres variables"))))
}

.hstat_accueil_suggestions_ui <- function(sug) {
  if (!length(sug)) return(NULL)
  une <- sug[[1]]
  autres <- utils::head(sug[-1], 4)
  shiny::tags$section(class = "hstat-suggestions",
    shiny::h2(tr("Analyses suggérées")),
    shiny::tags$a(href = "#", class = "hstat-suggestion-une", `data-hstat-aller` = une$onglet,
      shiny::span(class = "hstat-suggestion-icone", shiny::icon(une$icone)),
      shiny::span(class = "hstat-suggestion-texte",
        shiny::tags$b(une$titre), shiny::span(une$desc)),
      shiny::span(class = "hstat-suggestion-action", tr("Ouvrir l'analyse"))),
    if (length(autres))
      shiny::div(class = "hstat-grille-2",
        lapply(autres, function(s)
          shiny::tags$a(href = "#", class = "hstat-tuile", `data-hstat-aller` = s$onglet,
            shiny::tags$b(shiny::icon(s$icone), shiny::span(s$titre)),
            shiny::span(s$desc)))))
}

hstat_accueil_page <- function(df, nom = NULL) {
  pr <- hstat_accueil_profil(df)
  charge <- !is.null(pr)
  tete <- if (charge)
    shiny::div(class = "hstat-accueil-tete",
      shiny::div(class = "hstat-surtitre", tr("Données chargées")),
      shiny::h1(tr("Votre jeu de données est prêt à analyser")),
      shiny::p(trf("%s, %s et %s. Voici les analyses qui conviennent à cette structure.",
                   .hstat_nb(pr$n_num, "%s variable numérique", "%s variables numériques"),
                   .hstat_nb(pr$n_fac, "%s qualitative", "%s qualitatives"),
                   .hstat_nb(pr$n_date, "%s date", "%s dates"))))
  else
    shiny::div(class = "hstat-accueil-tete",
      shiny::div(class = "hstat-surtitre hstat-attente", tr("Bienvenue dans HStat")),
      shiny::h1(tr("L'analyse statistique, du fichier à la figure publiée")),
      shiny::p(tr("Chargez vos données : HStat propose ensuite les analyses adaptées à leur structure, en français ou en anglais.")))
  shiny::div(class = "hstat-accueil",
    tete,
    .hstat_accueil_etapes_ui(charge),
    if (charge)
      shiny::div(class = "hstat-accueil-rangee",
        .hstat_accueil_jeu_ui(pr, nom),
        .hstat_accueil_suggestions_ui(hstat_accueil_suggestions(pr)))
    else
      shiny::div(class = "hstat-accueil-depot",
        shiny::div(
          shiny::tags$b(tr("Commencer par vos données")),
          shiny::span(tr("CSV, Excel, SPSS, Stata, RDS, Parquet ou DuckDB, ou un jeu intégré à R comme iris ou PlantGrowth."))),
        shiny::tags$a(href = "#", `data-hstat-aller` = "load", tr("Charger des données"))),
    shiny::tags$section(style = "display:flex; flex-direction:column; gap:12px;",
      shiny::h2(tr("Tous les modules")),
      .hstat_accueil_modules_ui()))
}

mod_accueil_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("page"))
}

mod_accueil_server <- function(id, values) {
  shiny::moduleServer(id, function(input, output, session) {
    output$page <- shiny::renderUI({
      hstat_accueil_page(values$filteredData %||% values$data, values$sourceNom)
    })
  })
}
