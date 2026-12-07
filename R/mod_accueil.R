# Accueil, logo, pastille du jeu charge et en-tetes de page.

# UNE ENTREE PAR ONGLET DU MENU : section, titre, icone et description.
# L'en-tete de chaque page et la recherche en derivent ; un test confronte
# cette table aux entrees du menu.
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

# Accord du nombre : 0 et 1 au singulier, comme en francais.
.hstat_nb <- function(n, sing, plur) trf(if (n <= 1) sing else plur, .hstat_entier(n))

# L'ACCUEIL PRESENTE L'APPLICATION : il ne lance aucune analyse.
# Les domaines suivent les sections du menu ; leur nombre de modules en derive.
HSTAT_ACCUEIL_DOMAINES <- list(
  list(section = "1. Préparation des données", icone = "database",
       titre = "Préparation des données",
       desc = "Importer un fichier, l'explorer, le nettoyer et le filtrer avant de l'analyser."),
  list(section = "2. Analyses descriptives", icone = "chart-bar",
       titre = "Description et figures",
       desc = "Résumer chaque variable et construire des figures prêtes à publier."),
  list(section = "3. Analyses statistiques", icone = "calculator",
       titre = "Inférence et méthodes spécialisées",
       desc = "Tests, post-hoc, multivarié, génétique, épidémiologie, bioessais et écologie."),
  list(section = "4. Modélisation & prédiction", icone = "brain",
       titre = "Modélisation et prédiction",
       desc = "Séries temporelles, machine learning et réseaux de neurones."),
  list(section = "5. Planification & outils", icone = "flask",
       titre = "Planification de l'essai",
       desc = "Plans d'expérience, puissance, doses et dilutions.")
)

# Le deroule d'une analyse : une description, pas un etat.
HSTAT_ACCUEIL_ETAPES <- list(
  list(nom = "Charger les données", desc = "Un fichier ou un jeu de données intégré à R."),
  list(nom = "Préparer les données", desc = "Types, valeurs manquantes, aberrantes et doublons."),
  list(nom = "Décrire les données", desc = "Moyennes, dispersion et distributions."),
  list(nom = "Tester les hypothèses", desc = "Le test adapté, conditions d'application vérifiées."),
  list(nom = "Illustrer les résultats", desc = "Une figure réglée, exportée en haute résolution.")
)

# Les points forts : chacun decrit ce que l'application fait reellement.
HSTAT_ACCUEIL_ATOUTS <- list(
  list(icone = "check-double", titre = "Conditions d'application vérifiées",
       desc = "Normalité et homogénéité sont testées, et le test qui convient est proposé."),
  list(icone = "image", titre = "Figures de publication",
       desc = "Thème, tailles et couleurs réglables ; export en PNG, TIFF, PDF, SVG ou EPS."),
  list(icone = "language", titre = "Français et anglais",
       desc = "L'interface change de langue d'un clic, sans connexion à un service extérieur."),
  list(icone = "circle-info", titre = "Erreurs expliquées",
       desc = "Chaque erreur dit sa cause et le geste qui la corrige."),
  list(icone = "file-excel", titre = "Exports complets",
       desc = "Tableaux en Excel ou CSV, virgule ou point décimal au choix."),
  list(icone = "rotate", titre = "Session préservée",
       desc = "Après une mise en veille, la session reprend là où elle en était.")
)

# Modules d'analyse et d'outils : tout le menu, hors chargement et citation.
.hstat_accueil_modules <- function() setdiff(names(HSTAT_PAGES), c("load", "cite"))

.hstat_accueil_hero_ui <- function(charge, nom) {
  mods <- .hstat_accueil_modules()
  chiffres <- list(
    c(length(mods), "modules d'analyse"),
    c(length(HSTAT_ACCUEIL_DOMAINES), "domaines couverts"),
    c(length(HSTAT_FORMATS_IMG), "formats d'image"),
    c(.hstat_entier(HSTAT_DPI_MAX), "DPI au plus"))
  shiny::tags$section(class = "hstat-hero",
    shiny::div(class = "hstat-hero-texte",
      shiny::div(class = "hstat-surtitre", tr("Application Shiny d'analyse statistique")),
      shiny::h1(tr("L'analyse statistique, du fichier à la figure publiée")),
      shiny::p(tr("HStat réunit dans une seule interface la préparation des données, les tests, les analyses multivariées et spécialisées, et des figures prêtes à publier. Aucune ligne de code n'est nécessaire.")),
      shiny::div(class = "hstat-hero-actions",
        if (charge)
          shiny::tags$a(href = "#", class = "hstat-hero-principal", `data-hstat-aller` = "explore",
                        shiny::icon("binoculars"), shiny::span(tr("Explorer le jeu chargé")))
        else
          shiny::tags$a(href = "#", class = "hstat-hero-principal", `data-hstat-aller` = "load",
                        shiny::icon("upload"), shiny::span(tr("Charger des données"))),
        shiny::tags$a(href = "#", class = "hstat-hero-second", `data-hstat-aller` = "cite",
                      shiny::icon("quote-right"), shiny::span(tr("Citer HStat")))),
      shiny::div(class = "hstat-hero-meta",
        shiny::span(`data-hstat-notranslate` = NA, paste0("v", hstat_version())),
        shiny::span(tr("Licence GPL-3")),
        if (charge && length(nom) && nzchar(nom))
          shiny::span(class = "hstat-hero-jeu", shiny::icon("database"),
                      shiny::span(`data-hstat-notranslate` = NA, nom)))),
    shiny::tags$dl(class = "hstat-hero-chiffres",
      lapply(chiffres, function(ch)
        shiny::div(shiny::tags$dt(`data-hstat-notranslate` = NA, ch[1]),
                   shiny::tags$dd(tr(ch[2]))))))
}

.hstat_accueil_domaines_ui <- function() {
  sections <- vapply(HSTAT_PAGES, `[[`, "", "section")
  shiny::tags$section(class = "hstat-accueil-bloc",
    shiny::h2(tr("Ce que couvre HStat")),
    shiny::div(class = "hstat-domaines",
      lapply(seq_along(HSTAT_ACCUEIL_DOMAINES), function(i) {
        d <- HSTAT_ACCUEIL_DOMAINES[[i]]
        n <- sum(sections == d$section)
        shiny::div(class = paste0("hstat-domaine hstat-domaine-", i),
          shiny::span(class = "hstat-domaine-icone", shiny::icon(d$icone)),
          shiny::tags$b(tr(d$titre)),
          shiny::p(tr(d$desc)),
          shiny::span(class = "hstat-domaine-nb",
                      .hstat_nb(n, "%s module", "%s modules")))
      })))
}

.hstat_accueil_etapes_ui <- function() {
  shiny::tags$section(class = "hstat-accueil-bloc",
    shiny::h2(tr("Une analyse en cinq étapes")),
    shiny::tags$ol(class = "hstat-etapes",
      lapply(seq_along(HSTAT_ACCUEIL_ETAPES), function(i) {
        e <- HSTAT_ACCUEIL_ETAPES[[i]]
        shiny::tags$li(
          shiny::span(class = "hstat-etape-num", `aria-hidden` = "true", i),
          shiny::tags$b(tr(e$nom)),
          shiny::span(tr(e$desc)))
      })))
}

.hstat_accueil_atouts_ui <- function() {
  shiny::tags$section(class = "hstat-accueil-bloc",
    shiny::h2(tr("Pourquoi HStat")),
    shiny::div(class = "hstat-atouts",
      lapply(HSTAT_ACCUEIL_ATOUTS, function(a)
        shiny::div(class = "hstat-atout",
          shiny::span(class = "hstat-atout-icone", shiny::icon(a$icone)),
          shiny::div(shiny::tags$b(tr(a$titre)), shiny::span(tr(a$desc)))))))
}

hstat_accueil_page <- function(df, nom = NULL) {
  shiny::div(class = "hstat-accueil",
    .hstat_accueil_hero_ui(!is.null(df), nom),
    .hstat_accueil_domaines_ui(),
    .hstat_accueil_etapes_ui(),
    .hstat_accueil_atouts_ui())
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
