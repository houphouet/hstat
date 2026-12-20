#  Module Shiny : Seuils d'efficacite

# Moyennes comparees a une valeur seuil (ex. pH eau, reference 5,5).
HSTAT_SEUIL_SENS <- c(
  "La moyenne doit atteindre le seuil (≥)" = "superieur",
  "La moyenne doit rester sous le seuil (≤)" = "inferieur",
  "Sans sens imposé (au-dessus / au-dessous)" = "aucun")
HSTAT_SEUIL_DISPERSIONS <- c(
  "Erreur-type" = "es", "Écart-type" = "et",
  "Intervalle de confiance à 95 %" = "ic", "Aucune barre d'erreur" = "aucune")

# Une ligne par modalite : moyenne, dispersion, ecart au seuil, conformite et
# test t de la moyenne contre le seuil. La conformite se juge sur la moyenne ;
# la part d'observations conformes dit si la moyenne cache une dispersion.
hstat_moyenne_seuil <- function(d, var, groupe = NULL, seuil, sens = "superieur",
                                niveau = 0.95) {
  sens <- as.character(sens %||% "superieur")[1]
  if (!sens %in% HSTAT_SEUIL_SENS) sens <- "superieur"
  seuil <- suppressWarnings(as.numeric(seuil)[1])
  if (!is.finite(seuil)) stop(tr("Indiquez une valeur seuil numérique."), call. = FALSE)
  if (!is.data.frame(d) || !length(var) || !var %in% names(d))
    stop(trf("Variable absente des données : %s", paste(var, collapse = ", ")), call. = FALSE)
  y <- hstat_reponse_numerique(d[[var]])
  a_groupe <- length(groupe) == 1L && !is.na(groupe) && nzchar(groupe) &&
    groupe %in% names(d) && !identical(groupe, var)
  g <- if (a_groupe) .hstat_synth_niveaux(d[[groupe]])
       else factor(rep(tr("Toutes les observations"), length(y)))
  if (nlevels(droplevels(g[!is.na(g)])) > HSTAT_REF_MODALITES_MAX)
    stop(hstat_refus(trf("Le facteur compte %d modalités (plafond : %d) : c'est un identifiant plutôt qu'un facteur.",
                         nlevels(droplevels(g[!is.na(g)])), HSTAT_REF_MODALITES_MAX)))
  ok <- is.finite(y) & !is.na(g)
  ecartees <- sum(!ok)
  y <- y[ok]; g <- droplevels(g[ok])
  if (!length(y))
    stop(trf("Aucune valeur numérique exploitable dans « %s ».", var), call. = FALSE)
  q <- function(n) if (n >= 2) stats::qt(1 - (1 - niveau) / 2, n - 1) else NA_real_
  lignes <- lapply(levels(g), function(m) {
    v <- y[g == m]; n <- length(v); moy <- mean(v)
    et <- if (n >= 2) stats::sd(v) else NA_real_
    es <- et / sqrt(n)
    p <- if (n >= 2 && is.finite(et) && et > 0)
      tryCatch(stats::t.test(v, mu = seuil)$p.value, error = function(e) NA_real_)
      else NA_real_
    conf <- switch(sens, superieur = moy >= seuil, inferieur = moy <= seuil, NA)
    obs <- switch(sens, superieur = mean(v >= seuil), inferieur = mean(v <= seuil),
                  mean(v > seuil)) * 100
    pos <- if (moy > seuil) tr("Au-dessus du seuil")
           else if (moy < seuil) tr("Au-dessous du seuil") else tr("Égale au seuil")
    interp <- switch(hstat_p_verdict(p),
      significatif = trf("Moyenne significativement différente du seuil (p %s).", hstat_p_egal(p)),
      "non significatif" = trf("Moyenne non distincte du seuil (p %s).", hstat_p_egal(p)),
      tr("Test non calculable : moins de deux valeurs, ou valeurs toutes identiques."))
    data.frame(Modalite = m, N = n, Moyenne = moy, Ecart_type = et, Erreur_type = es,
               IC_inf = moy - q(n) * es, IC_sup = moy + q(n) * es,
               Ecart_au_seuil = moy - seuil,
               Ecart_relatif_pct = if (seuil != 0) 100 * (moy - seuil) / abs(seuil) else NA_real_,
               Position = pos,
               Conformite = if (is.na(conf)) NA_character_
                            else if (conf) tr("Moyenne conforme") else tr("Moyenne non conforme"),
               Obs_pct = obs, p_value = p, Interpretation = interp,
               stringsAsFactors = FALSE, check.names = FALSE)
  })
  res <- do.call(rbind, lignes)
  if (identical(sens, "aucun")) {
    res$Conformite <- NULL
    names(res)[names(res) == "Obs_pct"] <- "Obs_au_dessus_pct"
  } else names(res)[names(res) == "Obs_pct"] <- "Obs_conformes_pct"
  attr(res, "seuil") <- seuil; attr(res, "sens") <- sens
  attr(res, "variable") <- var; attr(res, "groupe") <- if (a_groupe) groupe
  if (ecartees)
    attr(res, "message") <- trf("%d ligne(s) sans valeur numérique ou sans modalité ont été écartées.",
                                ecartees)
  res
}

# Une couleur venue du navigateur : un code hexadecimal, sinon le defaut.
.hstat_couleur_hex <- function(x, defaut) {
  v <- as.character(x %||% "")[1]
  if (!is.na(v) && grepl("^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$", v)) v else defaut
}

# Figure : moyennes en barres ou en points, barres d'erreur, trait du seuil.
hstat_moyenne_seuil_figure <- function(res, type = "barres", dispersion = "es",
                                       couleurs = NULL, nom_seuil = NULL,
                                       valeurs = TRUE, decimales = 2,
                                       titre = NULL, xlab = NULL, ylab = NULL,
                                       theme = "minimal", base = 12) {
  seuil <- attr(res, "seuil"); sens <- attr(res, "sens") %||% "aucun"
  coul <- utils::modifyList(list(favorable = "#1b7a43", defavorable = "#b03a2e",
                                 dessus = "#1f6fb2", dessous = "#8a6200",
                                 seuil = "#b4500b"), as.list(couleurs %||% list()))
  d <- res
  d$Modalite <- factor(d$Modalite, levels = unique(d$Modalite))
  d$bas <- d$haut <- NA_real_
  if (dispersion == "es") { d$bas <- d$Moyenne - d$Erreur_type; d$haut <- d$Moyenne + d$Erreur_type }
  if (dispersion == "et") { d$bas <- d$Moyenne - d$Ecart_type;  d$haut <- d$Moyenne + d$Ecart_type }
  if (dispersion == "ic") { d$bas <- d$IC_inf; d$haut <- d$IC_sup }
  # Sur des barres, seule la moitie exterieure de la barre d'erreur est tracee :
  # vers le haut pour une moyenne positive, vers le bas pour une negative.
  barres <- !identical(type, "points")
  if (barres) {
    pos <- d$Moyenne >= 0
    d$bas  <- ifelse(pos, d$Moyenne, d$bas)
    d$haut <- ifelse(pos, d$haut, d$Moyenne)
  }
  if (identical(sens, "aucun")) {
    d$Classe <- factor(ifelse(d$Moyenne >= seuil, "dessus", "dessous"), levels = c("dessus", "dessous"))
    vals <- c(dessus = coul$dessus, dessous = coul$dessous)
    labs <- c(dessus = tr("Au-dessus du seuil"), dessous = tr("Au-dessous du seuil"))
    titre_leg <- tr("Position par rapport au seuil")
  } else {
    ok <- if (sens == "superieur") d$Moyenne >= seuil else d$Moyenne <= seuil
    d$Classe <- factor(ifelse(ok, "favorable", "defavorable"), levels = c("favorable", "defavorable"))
    vals <- c(favorable = coul$favorable, defavorable = coul$defavorable)
    labs <- c(favorable = tr("Moyenne conforme"), defavorable = tr("Moyenne non conforme"))
    titre_leg <- tr("Conformité au seuil")
  }
  sommet <- pmax(d$Moyenne, d$haut, na.rm = TRUE)
  d$.y <- sommet
  d$.lab <- formatC(d$Moyenne, format = "f", digits = decimales)
  etendue <- range(c(sommet, d$bas, seuil, if (barres) 0), na.rm = TRUE)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$Modalite, y = .data$Moyenne))
  if (!barres)
    p <- p + ggplot2::geom_point(ggplot2::aes(fill = .data$Classe), shape = 21,
                                 size = 3.5, colour = "white", stroke = 0.8)
  else
    p <- p + ggplot2::geom_col(ggplot2::aes(fill = .data$Classe), width = 0.65,
                               colour = "black", linewidth = 0.4) +
      ggplot2::expand_limits(y = 0)
  if (!identical(dispersion, "aucune") && any(is.finite(d$bas)))
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$bas, ymax = .data$haut),
                                    width = 0.18, linewidth = 0.45, na.rm = TRUE)
  if (isTRUE(valeurs))
    p <- p + ggplot2::geom_text(
      ggplot2::aes(y = .data$.y, label = .data$.lab), vjust = -0.6, size = 3.6)
  nom <- if (length(nom_seuil) && nzchar(nom_seuil)) nom_seuil else tr("Valeur seuil")
  etiquette <- sprintf("%s : %s", nom, format(seuil, digits = 10))
  n_ok <- sum(d$Classe %in% c("favorable", "dessus"))
  sous <- if (identical(sens, "aucun"))
    trf("%d modalité(s) sur %d au-dessus du seuil", n_ok, nrow(d))
    else trf("%d modalité(s) sur %d conformes au seuil", n_ok, nrow(d))
  p + ggplot2::geom_hline(yintercept = seuil, colour = coul$seuil, linetype = "dashed",
                          linewidth = 0.8) +
    do.call(ggplot2::annotate,
            c(list("label", x = Inf, y = seuil, label = etiquette, hjust = 1.05,
                   vjust = -0.3, colour = coul$seuil, fill = "white", size = 3.6),
              .hstat_label_sans_bord())) +
    ggplot2::expand_limits(y = etendue + c(0, 0.06 * diff(etendue))) +
    ggplot2::scale_fill_manual(values = vals, labels = labs, name = titre_leg, drop = FALSE) +
    ggplot2::labs(title = titre, subtitle = sous, x = xlab %||% (attr(res, "groupe") %||% ""),
                  y = ylab %||% trf("Moyenne de %s", attr(res, "variable")),
                  caption = switch(dispersion,
                    es = tr("Barres d'erreur : erreur-type"),
                    et = tr("Barres d'erreur : écart-type"),
                    ic = tr("Barres d'erreur : intervalle de confiance à 95 %"), NULL)) +
    viz_get_theme(theme, base_size = base) +
    ggplot2::theme(legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold"))
}

mod_threshold_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
              shiny::fluidRow(
                shiny::div(class = "callout callout-info", style = "margin-bottom:14px;",
                    shiny::icon("info-circle"), 
                    shiny::strong(" Mode mise à jour automatique : "),
                    "les modifications sont appliquées instantanément au graphique.")
              ),
              
              shiny::fluidRow(
                shinydashboard::box(title = shiny::tagList(shiny::icon("sliders"), " Configuration de l'analyse"), 
                    status = "primary", width = 4, solidHeader = TRUE, collapsible = TRUE,
                    shiny::tabsetPanel(
                      id = ns("thresholdConfigTabs"),
                      shiny::tabPanel(shiny::tagList(shiny::icon("database"), " Données & seuil"),
                        shiny::div(style = "padding-top:14px;",
                    
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h5(shiny::icon("database"), " Sélection des variables", 
                           style = "color:#2b2b2b; font-weight:600; margin:0; font-size:13px;")
                    ),
                    
                    # La source du graphique : le fichier charge, ou le tableau
                    # d'efficacites calcule dans l'onglet « Calcul depuis un
                    # temoin ».
                    shiny::radioButtons(ns("thresholdSource"),
                      shiny::tagList(shiny::icon("database"), " Source des données"),
                      choiceNames = list(
                        shiny::HTML("<b>Jeu de données chargé</b>"),
                        shiny::HTML("<b>Efficacités calculées</b> <small style='color:#5f6b7a;'>(onglet « Calcul depuis un témoin »)</small>")),
                      choiceValues = list("donnees", "calcul"),
                      selected = "donnees"),
                    shiny::uiOutput(ns("thresholdSourceNote")),

                    shiny::uiOutput(ns("thresholdXVarSelect")),
                    
                    shiny::h6(shiny::icon("chart-line"), " Variables Y (Efficacité)", 
                       style = "font-weight: bold; color: #2b6f99; margin-top: 15px;"),
                    shiny::checkboxInput(ns("thresholdMultipleY"), 
                                  shiny::tagList(shiny::icon("layer-group"), " Activer la sélection multiple de Y"), 
                                  value = FALSE),
                    shiny::uiOutput(ns("thresholdYVarSelect")),
                    
                    shiny::conditionalPanel(
              ns = ns,
                      condition = "input.thresholdMultipleY && input.thresholdYVar && input.thresholdYVar.length > 1",
                      shiny::div(style = "background-color: #e3f2fd; padding: 12px; border-radius: 8px; margin: 15px 0; border-left: 4px solid #2196F3;",
                          shiny::icon("palette", style = "color: #2196F3;"),
                          shiny::strong(" Info : "), 
                          "Les couleurs des variables Y multiples utilisent automatiquement la palette ggplot2 par défaut pour une meilleure distinction visuelle."
                      )
                    ),
                    
                    shiny::hr(style = "border-top: 2px solid #3c8dbc; margin: 20px 0;"),
                    
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h5(shiny::icon("bullseye"), " Paramètres du seuil", 
                           style = "color:#2b2b2b; font-weight:600; margin:0; font-size:13px;")
                    ),
                    
                    # AUCUNE BORNE.
                    shiny::numericInput(ns("thresholdValue"), 
                                 shiny::tagList(shiny::icon("percent"), " Valeur du seuil (%)"), 
                                 value = 80, step = 1),
                    
                    shiny::fluidRow(
                      shiny::column(6,
                             colourInput(ns("thresholdColor"), "Couleur de la ligne :", 
                                         value = "#e74c3c", showColour = "background")
                      ),
                      shiny::column(6,
                             shiny::numericInput(ns("thresholdLineWidth"), "Épaisseur :", 
                                          value = 1.5, min = 0.5, max = 5, step = 0.5)
                      )
                    ),
                    
                    shiny::selectInput(ns("thresholdLineType"), "Type de ligne :",
                                choices = c("Solide" = "solid",
                                            "Pointillé" = "dotted",
                                            "Tirets" = "dashed",
                                            "Tirets-points" = "dotdash",
                                            "Tirets longs" = "longdash",
                                            "Deux tirets" = "twodash"),
                                selected = "solid"),

                    # L'etiquette qui porte la valeur du seuil se regle LA OU
                    # la valeur se saisit.
                    shiny::div(style = "background:#fdeeec; border-left:4px solid #c0392b; border-radius:6px; padding:12px 14px; margin-bottom:14px;",
                        shiny::h6(shiny::icon("tag"), " Étiquette de la valeur sur le graphique",
                           style = "font-weight:700; color:#c0392b; margin:0 0 10px 0; text-transform:uppercase; letter-spacing:.4px; font-size:12px;"),
                        shiny::checkboxInput(ns("thresholdShowLabel"),
                                      shiny::tagList(shiny::icon("eye"), " Afficher « Seuil : x % » sur le graphique"),
                                      value = TRUE),
                        shiny::conditionalPanel(
                          ns = ns,
                          condition = "input.thresholdShowLabel",
                          shiny::sliderInput(ns("thresholdValueLabelSize"),
                                      shiny::tagList(shiny::icon("text-height"), " Taille de l'étiquette"),
                                      min = 2, max = 16, value = 4, step = 0.5),
                          shiny::fluidRow(
                            shiny::column(6, shiny::selectInput(ns("thresholdLabelPos"), "Position",
                                                  choices = c("À droite" = "droite",
                                                              "Au centre" = "centre",
                                                              "À gauche" = "gauche"),
                                                  selected = "droite")),
                            shiny::column(6, shiny::selectInput(ns("thresholdLabelStyle"), "Style",
                                                  choices = HSTAT_FONT_STYLES,
                                                  selected = "bold"))),
                          shiny::tags$small(style = "color:#5f6b7a;font-style:italic;",
                                     "L'étiquette reprend la couleur de la ligne de seuil."))),
                    
                    shiny::hr(style = "border-top: 2px solid #f39c12; margin: 20px 0;"),
                    
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h5(shiny::icon("filter"), " Filtrage des données", 
                           style = "color: #a04000; font-weight: bold; margin: 0;")
                    ),
                    
                    shiny::uiOutput(ns("thresholdFilterSelect")),
                    
                    shiny::hr(style = "border-top: 2px solid #27ae60; margin: 20px 0;"),
                    
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h5(shiny::icon("tag"), " Personnalisation des labels X", 
                           style = "color: #117864; font-weight: bold; margin: 0;")
                    ),
                    
                    shiny::div(style = "background-color: #fff9e6; padding: 10px; border-radius: 6px; margin-bottom: 10px; border-left: 4px solid #f39c12;",
                        shiny::icon("lightbulb", style = "color: #a95600;"),
                        shiny::em(" Astuce : Modifiez les étiquettes des traitements et appliquez des styles (gras/italique) pour une meilleure présentation.")
                    ),
                    
                    shiny::uiOutput(ns("thresholdLevelsEditor")),
                    
                    shiny::conditionalPanel(
              ns = ns,
                      condition = "input.thresholdMultipleY && input.thresholdYVar && input.thresholdYVar.length > 1",
                      shiny::hr(style = "border-top: 2px solid #9b59b6; margin: 20px 0;"),
                      
                      shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                          shiny::h5(shiny::icon("list-ul"), " Personnalisation des labels de légende", 
                             style = "color:#2b2b2b; font-weight:600; margin:0; font-size:13px;")
                      ),
                      
                      shiny::div(style = "background-color: #f3e5f5; padding: 10px; border-radius: 6px; margin-bottom: 10px; border-left: 4px solid #9b59b6;",
                          shiny::icon("info-circle", style = "color: #9b59b6;"),
                          shiny::em(" Info : Personnalisez les étiquettes affichées dans la légende pour les variables Y sélectionnées.")
                      ),
                      
                      shiny::uiOutput(ns("thresholdLegendEditor"))
                    ),
                        )
                      ),
                      shiny::tabPanel(shiny::tagList(shiny::icon("palette"), " Apparence & options"),
                        shiny::div(style = "padding-top:14px;",
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h5(shiny::icon("palette"), " Options graphiques avancées", 
                           style = "color:#2b2b2b; font-weight:600; margin:0; font-size:13px;")
                    ),
                    
                    shiny::div(style = "background-color: #f9f9f9; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #e0e0e0;",
                        shiny::h6(shiny::icon("heading"), " Titres et étiquettes", 
                           style = "font-weight: bold; color: #34495e; margin-bottom: 10px;"),
                        shiny::textInput(ns("thresholdPlotTitle"), "Titre du graphique :", 
                                  value = "Analyse des seuils d'efficacité"),
                        shiny::textInput(ns("thresholdXLabel"), "Label axe X :", 
                                  value = "", placeholder = "Par défaut: Traitements"),
                        shiny::textInput(ns("thresholdYLabel"), "Label axe Y :", 
                                  value = "", placeholder = "Par défaut: Seuil d'efficacité (%)"),
                        shiny::textInput(ns("thresholdSubtitle"), "Sous-titre :",
                                  value = "", placeholder = "Optionnel"),
                        shiny::fluidRow(
                          shiny::column(6, shiny::selectInput(ns("thresholdTitleStyle"), "Style du titre",
                                                choices = HSTAT_FONT_STYLES, selected = "bold")),
                          shiny::column(6, shiny::selectInput(ns("thresholdTitlePosition"), "Position du titre",
                                                choices = HSTAT_ALIGNEMENTS, selected = "0.5"))
                        ),
                        shiny::fluidRow(
                          shiny::column(6, shiny::selectInput(ns("thresholdSubtitleStyle"), "Style du sous-titre",
                                                choices = HSTAT_FONT_STYLES, selected = "italic")),
                          shiny::column(6, shiny::selectInput(ns("thresholdSubtitlePosition"), "Position du sous-titre",
                                                choices = HSTAT_ALIGNEMENTS, selected = "0.5"))
                        ),
                        shiny::selectInput(ns("thresholdTheme"), "Thème du graphique",
                                    choices = HSTAT_THEMES_GG, selected = "minimal")
                    ),
                    
                    shiny::div(style = "background-color: #fff8e1; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #ffd54f;",
                        shiny::h6(shiny::icon("font"), " Style des labels d'axes", 
                           style = "font-weight: bold; color: #f57f17; margin-bottom: 10px;"),
                        
                        shiny::div(style = "margin-bottom: 10px;",
                            shiny::strong("Label axe X :"),
                            shiny::div(style = "margin-left: 15px; margin-top: 5px; display: flex; gap: 15px;",
                                shiny::checkboxInput(ns("thresholdXLabelBold"), "Gras", value = FALSE),
                                shiny::checkboxInput(ns("thresholdXLabelItalic"), "Italique", value = FALSE)
                            )
                        ),
                        
                        shiny::div(
                          shiny::strong("Label axe Y :"),
                          shiny::div(style = "margin-left: 15px; margin-top: 5px; display: flex; gap: 15px;",
                              shiny::checkboxInput(ns("thresholdYLabelBold"), "Gras", value = FALSE),
                              shiny::checkboxInput(ns("thresholdYLabelItalic"), "Italique", value = FALSE)
                          )
                        ),
                        # Les GRADUATIONS sont une famille a part : les titres
                        # d'axes avaient leur style, les valeurs portees sur les
                        # axes n'en avaient aucun.
                        shiny::fluidRow(
                          shiny::column(6, shiny::selectInput(ns("thresholdAxisTextXStyle"), "Style graduations X",
                                                choices = HSTAT_FONT_STYLES, selected = "plain")),
                          shiny::column(6, shiny::selectInput(ns("thresholdAxisTextYStyle"), "Style graduations Y",
                                                choices = HSTAT_FONT_STYLES, selected = "plain"))
                        )
                    ),

                    # Valeurs portees sur les barres
                    .hstat_opt_section(
                      "Valeurs sur les barres", "hashtag", "#8e44ad", "#f7f0fb",
                      shiny::checkboxInput(ns("thresholdShowValues"),
                                    shiny::tagList(shiny::icon("eye"), " Afficher la valeur de chaque barre"),
                                    value = FALSE),
                      shiny::conditionalPanel(
                        ns = ns,
                        condition = "input.thresholdShowValues",
                        shiny::fluidRow(
                          shiny::column(6, shiny::numericInput(ns("thresholdValueDigits"), "Décimales",
                                                 value = 1, min = 0, max = 4, step = 1)),
                          shiny::column(6, shiny::sliderInput(ns("thresholdValueSize"), "Taille",
                                                min = 2, max = 12, value = 4, step = 0.5))
                        ),
                        shiny::fluidRow(
                          shiny::column(6, shiny::selectInput(ns("thresholdValueStyle"), "Style",
                                                choices = HSTAT_FONT_STYLES, selected = "plain")),
                          shiny::column(6, shiny::selectInput(ns("thresholdValuePosition"), "Position",
                                                choices = c("Au-dessus de la barre" = "dessus",
                                                            "Dans la barre, en haut" = "dedans",
                                                            "Au pied de la barre" = "pied"),
                                                selected = "dessus"))
                        ),
                        colourInput(ns("thresholdValueColor"), "Couleur", value = "#2c3e50"),
                        shiny::tags$small(style = "color:#5f6b7a;font-style:italic;",
                                   "Une efficacité négative se lit sous l'axe : la position « au pied » la garde visible.")
                      )
                    ),
                    
                    shiny::conditionalPanel(
              ns = ns,
                      condition = "!input.thresholdMultipleY || (input.thresholdYVar && input.thresholdYVar.length == 1)",
                      shiny::div(style = "background-color: #e3f2fd; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #90caf9;",
                          shiny::h6(shiny::icon("paint-brush"), " Couleurs des barres", 
                             style = "font-weight: bold; color: #495057; margin-bottom: 10px;"),
                          
                          shiny::checkboxInput(ns("thresholdUseColor"), 
                                        shiny::tagList(shiny::icon("palette"), " Personnaliser les couleurs"), 
                                        value = TRUE),
                          
                          shiny::conditionalPanel(
              ns = ns,
                            condition = "input.thresholdUseColor",
                            shiny::radioButtons(ns("thresholdBarColor"), "Type de coloration :",
                                         choices = c("ggplot2 (défaut)" = "ggplot",
                                                     "Palette prédéfinie" = "palette",
                                                     "Personnalisé par traitement" = "custom",
                                                     "Couleur unique" = "single",
                                                     "Noir (monochrome)" = "black"),
                                         selected = "ggplot"),
                            
                            shiny::conditionalPanel(
              ns = ns,
                              condition = "input.thresholdBarColor == 'palette'",
                              # La liste vient du catalogue commun.
                              shiny::selectInput(ns("thresholdPalette"), "Choisir une palette :",
                                          choices = hstat_palettes_choix(),
                                          selected = unname(HSTAT_PALETTE_GG))
                            ),
                            
                            shiny::conditionalPanel(
              ns = ns,
                              condition = "input.thresholdBarColor == 'custom'",
                              shiny::div(style = "max-height: 300px; overflow-y: auto; padding: 5px;",
                                  shiny::uiOutput(ns("thresholdColorPickers"))
                              )
                            ),
                            
                            shiny::conditionalPanel(
              ns = ns,
                              condition = "input.thresholdBarColor == 'single'",
                              colourInput(ns("thresholdSingleBarColor"), "Couleur des barres :", 
                                          value = "#3498db", showColour = "background")
                            )
                          )
                      )
                    ),
                    
                    shiny::div(style = "background-color: #f0f8ff; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #b3d9ff;",
                        shiny::h6(shiny::icon("arrows-alt-h"), " Dimensions et espacement des barres", 
                           style = "font-weight: bold; color: #1e3a8a; margin-bottom: 10px;"),
                        
                        shiny::sliderInput(ns("thresholdBarWidth"), "Largeur des barres :", 
                                    min = 0.1, max = 1, value = 0.8, step = 0.05),
                        shiny::sliderInput(ns("thresholdBarAlpha"), "Opacité des barres :",
                                    min = 0.2, max = 1, value = 0.8, step = 0.05),
                        shiny::checkboxInput(ns("thresholdBarBorder"),
                                      shiny::tagList(shiny::icon("border-style"), " Contour des barres"),
                                      value = FALSE),
                        shiny::conditionalPanel(
                          ns = ns,
                          condition = "input.thresholdBarBorder",
                          shiny::fluidRow(
                            shiny::column(6, colourInput(ns("thresholdBarBorderColor"), "Couleur du contour",
                                                  value = "#2c3e50")),
                            shiny::column(6, shiny::sliderInput(ns("thresholdBarBorderWidth"), "Épaisseur",
                                                  min = 0.1, max = 3, value = 0.5, step = 0.1))
                          )
                        ),
                        
                        shiny::conditionalPanel(
              ns = ns,
                          condition = "input.thresholdMultipleY && input.thresholdYVar && input.thresholdYVar.length > 1",
                          
                          shiny::sliderInput(ns("thresholdBarSpacing"), 
                                      shiny::tagList(shiny::icon("arrows-alt-h"), " Espacement entre barres :"), 
                                      min = 0, max = 0.5, value = 0.1, step = 0.05),
                          
                          shiny::div(style = "background-color: #e8f5e9; padding: 8px; border-radius: 4px; margin-top: 10px; border-left: 3px solid #4caf50;",
                              shiny::icon("info-circle", style = "color: #388e3c;"),
                              shiny::tags$small(" Plus l'espacement est élevé, plus les groupes de barres sont espacés.")
                          ),
                          
                          shiny::radioButtons(ns("thresholdBarPosition"), "Position des barres :",
                                       choices = c("Côte à côte" = "dodge",
                                                   "Empilées" = "stack"),
                                       selected = "dodge", inline = TRUE)
                        )
                    ),
                    
                    shiny::div(style = "background-color: #fff3e0; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #ffb74d;",
                        shiny::h6(shiny::icon("list"), " Configuration de la légende", 
                           style = "font-weight: bold; color: #e65100; margin-bottom: 10px;"),
                        
                        shiny::checkboxInput(ns("thresholdShowLegend"), 
                                      shiny::tagList(shiny::icon("eye"), " Afficher la légende"), 
                                      value = TRUE),
                        
                        shiny::conditionalPanel(
              ns = ns,
                          condition = "input.thresholdShowLegend",
                          shiny::textInput(ns("thresholdLegendTitle"), "Titre de la légende :", 
                                    value = "", placeholder = "Laisser vide pour défaut"),
                          
                          shiny::selectInput(ns("thresholdLegendPosition"), "Position :",
                                      choices = c("En bas" = "bottom",
                                                  "En haut" = "top",
                                                  "À gauche" = "left",
                                                  "À droite" = "right",
                                                  "Coin supérieur droit" = "top_right",
                                                  "Coin supérieur gauche" = "top_left",
                                                  "Coin inférieur droit" = "bottom_right",
                                                  "Coin inférieur gauche" = "bottom_left"),
                                      selected = "right"),
                          
                          shiny::div(style = "display: flex; gap: 15px; margin-top: 5px;",
                              shiny::checkboxInput(ns("thresholdLegendBold"), "Titre en gras", value = TRUE),
                              shiny::checkboxInput(ns("thresholdLegendItalic"), "Titre en italique", value = FALSE)
                          )
                        )
                    ),
                    
                    shiny::div(style = "background-color: #f5f5f5; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #cccccc;",
                        shiny::h6(shiny::icon("ruler"), " Apparence des axes", 
                           style = "font-weight: bold; color: #424242; margin-bottom: 10px;"),
                        
                        shiny::checkboxInput(ns("thresholdBlackAxes"), 
                                      shiny::tagList(shiny::icon("paint-roller"), " Axes en noir (sinon gris)"), 
                                      value = TRUE),
                        shiny::checkboxInput(ns("thresholdShowAxisLines"), 
                                      shiny::tagList(shiny::icon("minus"), " Afficher les lignes d'axes"), 
                                      value = TRUE),
                        shiny::checkboxInput(ns("thresholdShowTicks"), 
                                      shiny::tagList(shiny::icon("grip-lines"), " Afficher les graduations"), 
                                      value = TRUE),
                        shiny::checkboxInput(ns("thresholdShowGrid"), 
                                      shiny::tagList(shiny::icon("th"), " Afficher la grille"), 
                                      value = TRUE),
                        shiny::sliderInput(ns("thresholdLabelAngle"),
                                    shiny::tagList(shiny::icon("undo"), " Inclinaison des labels X (°)"),
                                    min = 0, max = 90, value = 45, step = 5)
                    ),

                    # Le module porte deja « Afficher les lignes d'axes » : il
                    # ne prend du kit que les trois familles qui lui manquaient.
                    hstat_plot_extras_ui(ns, "threshold",
                                         familles = c("police", "cles", "marges")),
                    
                    shiny::div(style = "background-color: #fce4ec; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #f48fb1;",
                        shiny::h6(shiny::icon("text-height"), " Tailles de texte", 
                           style = "font-weight: bold; color: #c2185b; margin-bottom: 10px;"),
                        
                        shiny::sliderInput(ns("thresholdTitleSize"), "Titre :", 
                                    min = 8, max = 28, value = 16, step = 1),
                        shiny::sliderInput(ns("thresholdAxisTitleSize"), "Titres des axes :", 
                                    min = 8, max = 24, value = 14, step = 1),
                        # Un titre plus long que son axe deborde et se fait
                        # rogner a l'export : il revient donc a la ligne, a la
                        # largeur REELLE de l'axe.
                        hstat_axe_titre_ui(ns, "threshold"),
                        shiny::sliderInput(ns("thresholdAxisTextSize"), "Texte des axes :", 
                                    min = 6, max = 20, value = 12, step = 1),
                        # Le titre de la legende et son texte partageaient un
                        # seul reglage : on ne pouvait pas grossir le titre sans
                        # grossir toutes les entrees.
                        shiny::sliderInput(ns("thresholdLegendSize"), "Titre de la légende :", 
                                    min = 6, max = 20, value = 10, step = 1),
                        shiny::sliderInput(ns("thresholdLegendTextSize"), "Texte de la légende :",
                                    min = 6, max = 20, value = 10, step = 1)
                    ),
                    
                    shiny::div(style = "background-color: #e8f5e9; padding: 12px; border-radius: 6px; margin-bottom: 12px; border: 1px solid #81c784;",
                        shiny::h6(shiny::icon("arrows-alt-v"), " Limites de l'axe Y", 
                           style = "font-weight: bold; color: #2e7d32; margin-bottom: 10px;"),
                        
                        # UNE EFFICACITE NEGATIVE EST UN RESULTAT -- la
                        # modalite fait moins bien que le temoin.
                        shiny::fluidRow(
                          shiny::column(6,
                                 shiny::numericInput(ns("thresholdYMin"), "Minimum (vide = auto) :",
                                              value = NULL)
                          ),
                          shiny::column(6,
                                 shiny::numericInput(ns("thresholdYMax"), "Maximum (vide = auto) :",
                                              value = NULL)
                          )
                        ),
                        shiny::checkboxInput(ns("thresholdZeroLine"),
                          "Ligne de référence à zéro (sépare gains et pertes)", TRUE),
                        shiny::numericInput(ns("thresholdYBreakStep"),
                                     shiny::tagList(shiny::icon("ruler-vertical"), " Pas des graduations Y"),
                                     value = NULL, min = 0.01, step = 5),
                        shiny::tags$small(style = "color:#5f6b7a;font-style:italic;",
                                   "Laisser vide pour laisser ggplot choisir.")
                    ),

                        )
                      ),

                      # Calcul de l'efficacite depuis un temoin
                      shiny::tabPanel(shiny::tagList(shiny::icon("calculator"), " Calcul depuis un témoin"),
                        shiny::div(style = "padding-top:14px;",

                          shiny::div(style = "background-color:#e8f5e9;padding:12px 14px;border-radius:6px;border-left:4px solid #27ae60;font-size:13px;",
                              shiny::icon("flask", style = "color:#1e8449;"),
                              shiny::strong(" Formule d'Abbott. "),
                              "L'efficacité de chaque modalité est calculée par rapport au témoin :",
                              shiny::tags$div(style = "text-align:center;margin:8px 0;font-family:monospace;font-size:14px;",
                                       "efficacité (%) = (témoin − traitement) × 100 / témoin"),
                              "Le témoin ne se compare pas à lui-même : son efficacité vaut ",
                              shiny::tags$b("0"), " par définition."),
                          shiny::br(),

                          shiny::uiOutput(ns("effFactorSelect")),
                          shiny::uiOutput(ns("effControlSelect")),
                          shiny::uiOutput(ns("effOtherLevels")),
                          shiny::uiOutput(ns("effResponseSelect")),

                          shiny::fluidRow(
                            shiny::column(6,
                              shiny::selectInput(ns("effAgg"), "Valeur résumée par modalité",
                                          choices = HSTAT_EFF_AGG, selected = "moyenne")),
                            shiny::column(6, shiny::uiOutput(ns("effGroupSelect")))),

                          shiny::radioButtons(ns("effMode"),
                            shiny::tagList(shiny::icon("layer-group"), " Traitement des répétitions"),
                            choiceNames = list(
                              shiny::HTML("<b>Mettre les répétitions en commun</b> <small style='color:#5f6b7a;'>(une efficacité par modalité — le chiffre que l'on publie)</small>"),
                              shiny::HTML("<b>Une efficacité par répétition</b> <small style='color:#5f6b7a;'>(autant de valeurs que de répétitions — analysable par ANOVA)</small>")),
                            choiceValues = list("cumul", "par_repetition"),
                            selected = "cumul"),

                          shiny::div(style = "background-color:#fff9e6;padding:10px 12px;border-radius:6px;border-left:4px solid #f39c12;font-size:12px;",
                              shiny::icon("lightbulb", style = "color:#a95600;"),
                              shiny::em(" Les deux modes ne répondent pas à la même question. ",
                                 "En commun, la moyenne (ou la somme) de la modalité porte sur ",
                                 "toutes ses répétitions : c'est le chiffre du rapport. ",
                                 "Par répétition, on obtient une variable analysable ensuite par ",
                                 "ANOVA ou comparaisons multiples.")),

                          shiny::div(style = "background-color:#fdedec;padding:10px 12px;border-radius:6px;border-left:4px solid #c0392b;font-size:12px;",
                              shiny::icon("triangle-exclamation", style = "color:#c0392b;"),
                              shiny::em(" La ", shiny::tags$b("somme"), " n'est comparable que si les répétitions ",
                                 "sont en nombre égal : la modalité la plus répétée accumule ",
                                 "mécaniquement davantage et ressort artificiellement moins efficace. ",
                                 "La moyenne n'en souffre pas. L'application le signale si le cas se ",
                                 "présente.")),
                          shiny::br(),

                          shiny::actionButton(ns("effCompute"),
                                       shiny::tagList(shiny::icon("calculator"), " Calculer les efficacités"),
                                       class = "btn-success btn-block"),
                          shiny::br(),
                          shiny::uiOutput(ns("effMessage"))
                        )
                      ),
                      # Moyenne d'une mesure par modalite contre une valeur de reference
                      shiny::tabPanel(shiny::tagList(shiny::icon("ruler-horizontal"), " Comparer à une valeur de référence"),
                        shiny::div(style = "padding-top:14px;",
                        shiny::uiOutput(ns("moyVarSelect")),
                        shiny::uiOutput(ns("moyGroupeSelect")),
                        shiny::fluidRow(
                          shiny::column(6, shiny::numericInput(ns("moySeuil"), "Valeur seuil",
                                                               value = 5.5, step = 0.1)),
                          shiny::column(6, shiny::textInput(ns("moySeuilNom"), "Nom du seuil (facultatif)",
                                                            placeholder = "ex. pH eau de référence"))),
                        shiny::selectInput(ns("moySens"), "Sens de la conformité",
                                           choices = HSTAT_SEUIL_SENS, selected = "superieur"),
                        shiny::fluidRow(
                          shiny::column(6, shiny::selectInput(ns("moyDispersion"), "Barres d'erreur",
                                                              choices = HSTAT_SEUIL_DISPERSIONS, selected = "es")),
                          shiny::column(6, shiny::radioButtons(ns("moyType"), "Représentation",
                                                               choices = c("Barres verticales" = "barres", "Points et barres d'erreur" = "points"),
                                                               selected = "barres", inline = TRUE))),
                        shiny::fluidRow(
                          shiny::column(6, shiny::checkboxInput(ns("moyValeurs"), "Écrire les moyennes sur la figure", value = TRUE)),
                          shiny::column(6, shiny::numericInput(ns("moyDec"), "Décimales", value = 2, min = 0, max = 6, step = 1))),
                        colourInput(ns("moyColFav"), "Couleur : conforme, ou au-dessus du seuil", value = "#1b7a43"),
                        colourInput(ns("moyColDef"), "Couleur : non conforme, ou au-dessous du seuil", value = "#b03a2e"),
                        colourInput(ns("moyColSeuil"), "Couleur du trait du seuil", value = "#b4500b"),
                        shiny::textInput(ns("moyTitre"), "Titre du graphique", value = ""),
                        shiny::fluidRow(
                          shiny::column(6, shiny::textInput(ns("moyXlab"), "Titre de l'axe X", value = "")),
                          shiny::column(6, shiny::textInput(ns("moyYlab"), "Titre de l'axe Y", value = "")))
                        )
                      )
                    )
                ),
                
                shinydashboard::box(title = shiny::tagList(shiny::icon("chart-bar"), " Graphique des seuils d'efficacité"), 
                    status = "primary", width = 8, solidHeader = TRUE, collapsible = TRUE,
                    
                    plotlyOutput(ns("thresholdPlot"), height = "600px"),
                    
                    shiny::br(),
                    shiny::hr(style = "border-top: 2px solid #3c8dbc;"),
                    
                    shiny::div(style = "background:#f4f4f4; border-left:3px solid #3c8dbc; padding:9px 12px; border-radius:0; margin-bottom:14px;",
                        shiny::h4(shiny::icon("download"), " Options d'exportation haute qualité", 
                           style = "color:#2b2b2b; font-weight:600; margin:0; font-size:13px;")
                    ),
                    
                    shiny::div(style = "background-color: #f5f5f5; padding: 15px; border-radius: 6px; margin-bottom: 15px;",
                        shiny::h6(shiny::icon("cogs"), " Paramètres personnalisés", 
                           style = "font-weight: bold; color: #424242; margin-bottom: 10px;"),
                        
                        shiny::fluidRow(
                          shiny::column(4,
                                 shiny::numericInput(ns("thresholdExportWidth"), 
                                              shiny::tagList(shiny::icon("arrows-alt-h"), " Largeur (pixels)"), 
                                              value = 1200, min = 400, max = 20000, step = 100)
                          ),
                          shiny::column(4,
                                 shiny::numericInput(ns("thresholdExportHeight"), 
                                              shiny::tagList(shiny::icon("arrows-alt-v"), " Hauteur (pixels)"), 
                                              value = 800, min = 400, max = 20000, step = 100)
                          ),
                          shiny::column(4,
                                 hstat_dpi_input(ns("thresholdExportDPI"),
                                               shiny::tagList(shiny::icon("crosshairs"), " Résolution (DPI)"))
                          )
                        ),
                        
                        shiny::div(style = "background-color: #e1f5fe; padding: 10px; border-radius: 5px; margin: 10px 0; border-left: 4px solid #0288d1;",
                            shiny::icon("info-circle", style = "color: #01579b;"),
                            shiny::strong(" Aperçu : "),
                            shiny::textOutput(ns("exportSizeEstimate"), inline = TRUE)
                        )
                    ),
                    
                    shiny::fluidRow(
                      shiny::column(12,
                             shiny::selectInput(ns("thresholdExportFormat"), 
                                         shiny::tagList(shiny::icon("file-image"), " Format d'export"),
                                         choices = list(
                                           "Formats raster (pixels)" = c("PNG (recommandé)" = "png",
                                                                         "JPEG (compressé)" = "jpeg",
                                                                         "TIFF (haute qualité)" = "tiff",
                                                                         "BMP (non compressé)" = "bmp"),
                                           "Formats vectoriels (résolution infinie)" = c("SVG (web, idéal)" = "svg",
                                                                                         "PDF (publication)" = "pdf",
                                                                                         "EPS (impression pro)" = "eps")
                                         ),
                                         selected = "png")
                      )
                    ),
                    
                    shiny::downloadButton(ns("downloadThresholdPlot"), 
                                   shiny::tagList(shiny::icon("download"), " Télécharger le graphique"), 
                                   class = "btn-success btn-lg btn-block", 
                                   style = "font-weight:600;")
                )
              ),
              
              # Comparer a une valeur de reference (pH eau : 5,5) : les reglages
              # vivent dans l'onglet du meme nom, l'habillage dans « Apparence & options ».
              shiny::fluidRow(
                shinydashboard::box(title = shiny::tagList(shiny::icon("ruler-horizontal"), " Comparer à une valeur de référence"),
                    status = "warning", width = 12, solidHeader = TRUE, collapsible = TRUE,
                        shiny::plotOutput(ns("moyPlot"), height = "480px"),
                        shiny::uiOutput(ns("moyNote")),
                        hstat_export_plot_ui(ns, "moyG", width = 9, height = 6, theme = FALSE),
                        shiny::hr(),
                        DT::DTOutput(ns("moyTable")),
                        shiny::div(style = "margin-top:8px;",
                          shiny::downloadButton(ns("moyTXlsx"), "Excel", class = "btn-success"),
                          shiny::downloadButton(ns("moyTCsv"), "CSV", class = "btn-info"))
                )
              ),

              shiny::fluidRow(
                shinydashboard::box(title = shiny::tagList(shiny::icon("calculator"), " Efficacités calculées depuis le témoin"),
                    status = "success", width = 12, solidHeader = TRUE,
                    collapsible = TRUE, collapsed = TRUE,

                    shiny::uiOutput(ns("effResume")),
                    # Deux lectures du meme calcul.
                    shiny::radioButtons(ns("effPresentation"),
                                 shiny::tagList(shiny::icon("table-columns"), " Présentation du tableau"),
                                 choiceNames = list(
                                   shiny::HTML("<b>Une colonne par variable mesurée</b> <small style='color:#5f6b7a;'>(une ligne par modalité)</small>"),
                                   shiny::HTML("<b>Détail</b> <small style='color:#5f6b7a;'>(une ligne par variable : effectif, témoin, valeur résumée)</small>")),
                                 choiceValues = list("large", "long"),
                                 selected = "large", inline = TRUE),
                    DT::DTOutput(ns("effTable")),
                    shiny::br(),
                    shiny::fluidRow(
                      shiny::column(4, shiny::downloadButton(ns("effDownloadCsv"),
                                               shiny::tagList(shiny::icon("file-csv"), " Télécharger (CSV)"),
                                               class = "btn-info btn-block")),
                      shiny::column(4, shiny::downloadButton(ns("effDownloadXlsx"),
                                               shiny::tagList(shiny::icon("file-excel"), " Télécharger (Excel)"),
                                               class = "btn-success btn-block")),
                      shiny::column(4, shiny::actionButton(ns("effUseAsData"),
                                             shiny::tagList(shiny::icon("right-left"), " Utiliser comme jeu de données"),
                                             class = "btn-warning btn-block"))),
                    shiny::br(),
                    shiny::div(style = "background-color:#fdedec;padding:10px 12px;border-radius:6px;border-left:4px solid #c0392b;font-size:12px;",
                        shiny::icon("triangle-exclamation", style = "color:#c0392b;"),
                        shiny::em(" « Utiliser comme jeu de données » REMPLACE le jeu de travail par ce ",
                           "tableau, pour l'analyser dans les autres onglets. Le fichier d'origine ",
                           "n'est pas modifié : rechargez-le pour revenir en arrière."))
                )
              ),

              shiny::fluidRow(
                shinydashboard::box(title = shiny::tagList(shiny::icon("table"), " Tableau des données utilisées"), 
                    status = "info", width = 12, solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
                    
                    shiny::div(style = "background-color: #fff9e6; padding: 12px; border-radius: 6px; margin-bottom: 15px; border-left: 4px solid #ffa726;",
                        shiny::icon("info-circle", style = "color: #f57c00;"),
                        shiny::strong(" Information : "),
                        "Ce tableau affiche les données filtrées et transformées utilisées pour générer le graphique. ",
                        "Vous pouvez copier, exporter en CSV ou Excel directement depuis le tableau."
                    ),
                    
                    DT::DTOutput(ns("thresholdDataTable")),
                    
                    shiny::br(),
                    
                    shiny::downloadButton(ns("downloadThresholdData"), 
                                   shiny::tagList(shiny::icon("file-excel"), " Télécharger données complètes (Excel)"), 
                                   class = "btn-info btn-lg",
                                   style = "font-size: 16px; font-weight: bold; padding: 12px 24px;")
                )
              )
  )
}

mod_threshold_server <- function(id, values) {

  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
  # Seuils d'efficacité
  
  threshold_values <- shiny::reactiveValues(
    plot_data = NULL,
    current_plot = NULL,
    label_mapping = NULL,
    label_styles = NULL,
    data_prepared = FALSE,
    selected_y_vars = NULL,
    y_colors = NULL,
    auto_update = TRUE,
    legend_label_mapping = NULL,
    legend_label_styles = NULL
  )

  # Reinitialisation globale : quand l'utilisateur clique sur "Réinitialiser" dans
  # l'en-tete de l'application, on remet ce module (Seuils d'efficacite) a zero :
  # etat interne efface et principaux controles visuels ramenes a leurs defauts.
  shiny::observeEvent(values$resetSignal, {
    if ((values$resetSignal %||% 0) == 0) return()
    threshold_values$plot_data <- NULL
    threshold_values$current_plot <- NULL
    threshold_values$label_mapping <- NULL
    threshold_values$label_styles <- NULL
    threshold_values$data_prepared <- FALSE
    threshold_values$selected_y_vars <- NULL
    threshold_values$y_colors <- NULL
    threshold_values$legend_label_mapping <- NULL
    threshold_values$legend_label_styles <- NULL
    # Le tableau d'efficacites calcule sur le fichier PRECEDENT : il alimente
    # `source_data()`, donc le graphique et les selecteurs.
    eff_res(NULL)
    shiny::updateNumericInput(session, "thresholdValue", value = 80)
    shiny::updateTextInput(session, "thresholdPlotTitle", value = "")
    shiny::updateTextInput(session, "thresholdXLabel", value = "")
    shiny::updateTextInput(session, "thresholdYLabel", value = "")
    shiny::updateTextInput(session, "thresholdLegendTitle", value = "")
    shiny::updateCheckboxInput(session, "thresholdMultipleY", value = FALSE)
    tryCatch(shinyjs::reset("thresholdValue"), error = function(e) NULL)
  }, ignoreInit = TRUE)

  # CALCUL DE L'EFFICACITE DEPUIS UN TEMOIN (formule d'Abbott)
  # Le module tracait des courbes a partir d'une variable d'efficacite DEJA
  # calculee ailleurs.
  eff_res <- shiny::reactiveVal(NULL)

  output$effFactorSelect <- shiny::renderUI({
    d <- values$filteredData
    shiny::validate(shiny::need(!is.null(d) && NROW(d), "Chargez d'abord un jeu de données."))
    cand <- names(d)[vapply(d, function(x)
      is.character(x) || is.factor(x) || length(unique(x[!is.na(x)])) <= 30,
      logical(1))]
    if (!length(cand)) cand <- names(d)
    shiny::selectInput(ns("effFactor"), shiny::tagList(shiny::icon("layer-group"), " Variable des traitements"),
                choices = cand, selected = hstat_garder_choix(shiny::isolate(input$effFactor), cand, cand[1]))
  })

  output$effControlSelect <- shiny::renderUI({
    d <- values$filteredData
    shiny::req(d, input$effFactor)
    m <- hstat_eff_modalites(d, input$effFactor)
    shiny::validate(shiny::need(length(m) >= 2,
      "Cette variable ne porte pas au moins deux modalités : le témoin ne pourrait être comparé à rien."))
    shiny::selectInput(ns("effControl"), shiny::tagList(shiny::icon("vial"), " Modalité témoin"),
                choices = m, selected = hstat_garder_choix(shiny::isolate(input$effControl), m, m[1]))
  })

  # « Une fois le temoin choisi, les autres modalites passent dans une
  # variable ».
  output$effOtherLevels <- shiny::renderUI({
    d <- values$filteredData
    shiny::req(d, input$effFactor, input$effControl)
    autres <- hstat_eff_modalites(d, input$effFactor, input$effControl)
    if (!length(autres))
      return(shiny::div(class = "alert alert-warning", style = "padding:8px;",
                 shiny::icon("triangle-exclamation"),
                 " Aucune autre modalité à comparer au témoin."))
    shiny::div(style = "background-color:#eef7fb;padding:9px 12px;border-radius:6px;border-left:4px solid #3c8dbc;font-size:12px;margin-bottom:12px;",
        shiny::icon("arrow-right-arrow-left", style = "color:#2b6f99;"),
        trf(" %d modalité(s) seront comparées au témoin : ", length(autres)),
        shiny::tags$b(paste(autres, collapse = ", ")))
  })

  output$effResponseSelect <- shiny::renderUI({
    d <- values$filteredData
    shiny::req(d)
    num <- names(d)[vapply(d, is.numeric, logical(1))]
    shiny::validate(shiny::need(length(num) > 0, "Aucune variable numérique à mesurer."))
    shiny::selectInput(ns("effResponse"), shiny::tagList(shiny::icon("ruler"), " Variable(s) mesurée(s)"),
                choices = num, selected = hstat_garder_choix(shiny::isolate(input$effResponse), num, num[1]),
                multiple = TRUE)
  })

  output$effGroupSelect <- shiny::renderUI({
    d <- values$filteredData
    shiny::req(d, input$effFactor)
    cand <- setdiff(names(d), input$effFactor)
    shiny::selectInput(ns("effGroup"), shiny::tagList(shiny::icon("object-group"), " Variable de répétition"),
                choices = c("(aucune répétition déclarée)" = "", cand),
                selected = hstat_garder_choix(shiny::isolate(input$effGroup), c("", cand), ""))
  })

  shiny::observeEvent(input$effCompute, {
    d <- values$filteredData
    if (is.null(d) || !NROW(d)) {
      shiny::showNotification("Chargez d'abord un jeu de données.", type = "warning")
      return()
    }
    r <- tryCatch(
      hstat_efficacite(d, input$effFactor, input$effResponse, input$effControl,
                       agg = input$effAgg %||% "moyenne",
                       var_repetition = input$effGroup,
                       mode = input$effMode %||% "cumul"),
      error = function(e) {
        shiny::showNotification(hstat_err_fr(e), type = "error", duration = 8)
        NULL
      })
    if (is.null(r)) return()
    eff_res(r)
    if (!NROW(r)) {
      shiny::showNotification(attr(r, "message") %||% "Calcul impossible.",
                       type = "warning", duration = 8)
      return()
    }
    shiny::showNotification(shiny::tagList(shiny::icon("check"), " ", attr(r, "message")),
                     type = "message", duration = 5)
  })

  output$effMessage <- shiny::renderUI({
    r <- eff_res()
    if (is.null(r))
      return(shiny::div(class = "callout callout-info", style = "padding:8px 12px;",
                 shiny::icon("circle-info"),
                 " Choisissez le témoin puis cliquez sur « Calculer ». Le tableau",
                 " apparaît en bas de page."))
    m <- attr(r, "message") %||% ""
    alerte <- grepl("^Attention", m)
    shiny::div(class = if (alerte) "callout callout-warning" else "callout callout-success",
        style = "padding:8px 12px;",
        shiny::icon(if (alerte) "triangle-exclamation" else "circle-check"), " ", m)
  })

  output$effResume <- shiny::renderUI({
    r <- eff_res()
    if (is.null(r) || !NROW(r))
      return(shiny::p(style = "color:#999;font-style:italic;",
               "Aucun calcul pour l'instant : rendez-vous dans « Calcul depuis un témoin »."))
    ind <- sum(!is.finite(r$Efficacite))
    shiny::tagList(
      shiny::p(shiny::tags$b(trf("%d ligne(s)", NROW(r))),
        trf(" — témoin « %s », valeur résumée : %s.",
            attr(r, "temoin") %||% "", attr(r, "agg") %||% "")),
      if (ind > 0)
        shiny::div(class = "alert alert-warning", style = "padding:8px;",
            shiny::icon("triangle-exclamation"),
            trf(" %d efficacité(s) non calculable(s) : le témoin y vaut zéro ou n'a aucune valeur mesurable.", ind))
      else NULL)
  })

  # Une colonne d'efficacite par variable mesuree.
  eff_large <- shiny::reactive({
    r <- eff_res()
    if (is.null(r) || !NROW(r)) return(NULL)
    hstat_eff_large(r)
  })

  # Tableau effectivement montre et telecharge : celui que l'utilisateur a sous
  # les yeux.
  eff_affiche <- shiny::reactive({
    if (identical(input$effPresentation %||% "large", "long")) eff_res()
    else eff_large()
  })

  output$effTable <- DT::renderDT({
    r <- eff_affiche()
    shiny::req(r, NROW(r) > 0)
    x <- as.data.frame(r)
    num <- names(x)[vapply(x, is.numeric, logical(1))]
    for (k in num) x[[k]] <- round(x[[k]], 2)
    DT::datatable(x, rownames = FALSE, extensions = "Buttons",
              options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip",
                             buttons = .hstat_dt_buttons("efficacites")),
              class = "cell-border stripe hover")
  })

  output$effDownloadCsv <- shiny::downloadHandler(
    filename = function() paste0("efficacites_", Sys.Date(), ".csv"),
    content = hstat_contenu_sur(function(file) {
      r <- eff_affiche(); shiny::req(r)
      hstat_ecrire_csv(as.data.frame(r), file, row.names = FALSE,
                       fileEncoding = "UTF-8")
    }))

  output$effDownloadXlsx <- shiny::downloadHandler(
    filename = function() paste0("efficacites_", Sys.Date(), ".xlsx"),
    content = hstat_contenu_sur(function(file) {
      r <- eff_affiche(); shiny::req(r)
      if (requireNamespace("openxlsx", quietly = TRUE)) {
        # Les deux lectures dans le meme classeur : le tableau large pour
        # travailler, le detail pour verifier d'ou vient chaque pourcentage.
        feuilles <- list(Efficacites = as.data.frame(r))
        det <- eff_res()
        if (!is.null(det) && !identical(NCOL(det), NCOL(r)))
          feuilles[["Détail"]] <- as.data.frame(det)
        openxlsx::write.xlsx(lapply(feuilles, hstat_decimale_classeur), file)
      } else
        hstat_ecrire_csv(as.data.frame(r), file, row.names = FALSE,
                         fileEncoding = "UTF-8")
    }))

  # « L'utilisateur doit pouvoir selectionner ce dataframe pour les autres
  # operations » : le tableau devient le jeu de travail.
  shiny::observeEvent(input$effUseAsData, {
    # Le tableau LARGE : c'est celui qui porte une variable par colonne, donc
    # le seul directement analysable par les autres onglets.
    r <- eff_large()
    if (is.null(r) || !NROW(r)) {
      shiny::showNotification("Calculez d'abord les efficacités.", type = "warning")
      return()
    }
    x <- as.data.frame(r)
    attributes(x) <- attributes(x)[c("names", "class", "row.names")]
    values$data <- x
    values$cleanData <- x
    values$filteredData <- x
    shiny::showNotification(
      shiny::tagList(shiny::icon("check"),
              trf(" Jeu de données remplacé par le tableau des efficacités (%d lignes, %d colonnes). Les autres onglets travaillent maintenant dessus.",
                  NROW(x), NCOL(x))),
      type = "message", duration = 8)
  })

  # Moyennes comparees a une valeur seuil
  output$moyVarSelect <- shiny::renderUI({
    d <- values$filteredData
    shiny::validate(shiny::need(!is.null(d) && NROW(d), "Chargez d'abord un jeu de données."))
    cand <- hstat_colonnes_mesurables(d)
    shiny::validate(shiny::need(length(cand), "Aucune variable numérique dans les données."))
    shiny::selectInput(ns("moyVar"), "Variable mesurée", choices = cand,
                       selected = hstat_garder_choix(shiny::isolate(input$moyVar), cand, cand[1]))
  })
  output$moyGroupeSelect <- shiny::renderUI({
    d <- values$filteredData; shiny::req(d)
    cand <- names(d)[vapply(d, function(x) is.character(x) || is.factor(x) ||
                              length(unique(x[!is.na(x)])) <= 30, logical(1))]
    cand <- setdiff(cand, input$moyVar)
    choix <- c(stats::setNames("", tr("(aucune : moyenne d'ensemble)")), cand)
    shiny::selectInput(ns("moyGroupe"), "Modalités comparées", choices = choix,
                       selected = hstat_garder_choix(shiny::isolate(input$moyGroupe), choix,
                                                     if (length(cand)) cand[1] else ""))
  })
  moy_res <- shiny::reactive({
    d <- values$filteredData
    shiny::req(d, input$moyVar)
    shiny::validate(shiny::need(input$moyVar %in% names(d), "Choisissez la variable mesurée."))
    r <- tryCatch(hstat_moyenne_seuil(d, input$moyVar, input$moyGroupe %||% "",
                                      input$moySeuil, input$moySens %||% "superieur"),
                  error = function(e) e)
    shiny::validate(shiny::need(!inherits(r, "error"),
                                if (inherits(r, "error")) hstat_err_fr(r) else ""))
    r
  })
  moy_figure <- shiny::reactive({
    r <- moy_res()
    texte <- function(id) { v <- hstat_texte_client(input[[id]]); if (nzchar(v)) v }
    fav <- .hstat_couleur_hex(input$moyColFav, "#1b7a43")
    def <- .hstat_couleur_hex(input$moyColDef, "#b03a2e")
    p <- hstat_moyenne_seuil_figure(r, type = input$moyType %||% "barres",
      dispersion = input$moyDispersion %||% "es",
      couleurs = list(favorable = fav, defavorable = def, dessus = fav, dessous = def,
                      seuil = .hstat_couleur_hex(input$moyColSeuil, "#b4500b")),
      nom_seuil = texte("moySeuilNom"), valeurs = isTRUE(input$moyValeurs),
      decimales = hstat_borne_client(input$moyDec, 2, 0, 6),
      titre = texte("moyTitre"), xlab = texte("moyXlab"), ylab = texte("moyYlab"))
    # Les reglages d'« Apparence & options » habillent aussi cette figure.
    extras <- hstat_plot_extras_lire(input, "threshold", familles = c("police", "cles", "marges"))
    leg <- seuil_legende()
    coin <- is.numeric(leg$position)
    p <- p + seuil_habillage(FALSE, extras) +
      do.call(ggplot2::theme, c(.hstat_legende_position(leg$position), list(
                     legend.justification = if (coin) leg$justification else NULL,
                     legend.background = if (coin)
                       ggplot2::element_rect(fill = "white", color = "grey80", linewidth = 0.5)
                       else ggplot2::element_blank())))
    p + hstat_plot_extras_theme(extras)
  })
  output$moyPlot <- shiny::renderPlot(moy_figure(), res = 96)
  output$moyNote <- shiny::renderUI({
    r <- moy_res()
    if (is.null(attr(r, "message"))) return(NULL)
    shiny::div(class = "callout callout-warning", style = "margin-top:6px;",
               shiny::icon("triangle-exclamation"), " ", attr(r, "message"))
  })
  output$moyTable <- DT::renderDT({
    r <- moy_res()
    hstat_dt_arrondi(DT::datatable(r, rownames = FALSE,
                       options = list(dom = "t", scrollX = TRUE, pageLength = 50)),
                     r, hstat_borne_client(input$moyDec, 2, 0, 6) + 2)
  })
  output$moyGDl <- hstat_export_plot_handler(input, "moyG", function() moy_figure(),
                                             fname = "moyennes_seuil")
  hstat_export_tables_handlers(output, "moyT", function() list(Moyennes_seuil = moy_res()),
                               "moyennes_seuil")

  # Source du graphique.
  source_data <- shiny::reactive({
    if (identical(input$thresholdSource %||% "donnees", "calcul")) {
      # Large : le selecteur « Variable Y » doit lister les variables mesurees,
      # pas une unique colonne « Efficacite » ou quinze series se superposent.
      r <- eff_large()
      shiny::validate(shiny::need(!is.null(r) && NROW(r) > 0,
        "Aucune efficacité calculée pour l'instant : passez par l'onglet « Calcul depuis un témoin »."))
      x <- as.data.frame(r)
      attributes(x) <- attributes(x)[c("names", "class", "row.names")]
      x
    } else {
      # `values$filteredData`, PAS `source_data()`.
      values$filteredData
    }
  })

  output$thresholdSourceNote <- shiny::renderUI({
    if (!identical(input$thresholdSource %||% "donnees", "calcul")) return(NULL)
    r <- eff_large()
    if (is.null(r) || !NROW(r))
      return(shiny::div(class = "alert alert-warning", style = "padding:8px;",
                 shiny::icon("triangle-exclamation"),
                 " Aucune efficacité calculée : rendez-vous dans l'onglet",
                 " « Calcul depuis un témoin »."))
    vars <- attr(r, "variables")
    shiny::div(class = "alert alert-success", style = "padding:8px;",
        shiny::icon("circle-check"),
        trf(" Le graphique trace les efficacités calculées (%d modalité(s)). Le jeu de données chargé n'est pas modifié.",
            NROW(r)),
        if (length(vars) > 1)
          shiny::tagList(shiny::tags$br(),
                  trf("Une colonne par variable mesurée (%d) : choisissez celle à représenter dans « Variable Y ».",
                      length(vars)))
        else NULL)
  })

  # Quand la source est le tableau d'efficacites, ses colonnes portent des noms
  # connus.
  .eff_defaut <- function(cols, souhait) {
    if (identical(input$thresholdSource %||% "donnees", "calcul")) {
      if (souhait %in% cols) return(souhait)
      # Plusieurs variables mesurees : les colonnes s'appellent «
      # Efficacite_<variable> ».
      eff <- cols[startsWith(cols, HSTAT_EFF_PREFIXE)]
      if (length(eff)) return(eff[1])
    }
    if (length(cols)) cols[1] else NULL
  }

  output$thresholdXVarSelect <- shiny::renderUI({
    shiny::req(source_data())
    all_cols <- names(source_data())
    shiny::selectInput(ns("thresholdXVar"), "Variable X (Traitements) :", 
                choices = all_cols,
                selected = .eff_defaut(all_cols, "Modalite"))
  })
  
  output$thresholdYVarSelect <- shiny::renderUI({
    shiny::req(source_data())
    num_cols <- names(source_data())[vapply(source_data(), is.numeric, logical(1))]
    
    if(input$thresholdMultipleY) {
      pickerInput(ns("thresholdYVar"), "Variables Y (efficacité) — sélection multiple :", 
                  choices = num_cols,
                  selected = .eff_defaut(num_cols, "Efficacite"),
                  multiple = TRUE,
                  options = list(`actions-box` = TRUE,
                                 `selected-text-format` = "count > 2",
                                 `count-selected-text` = "{0} variables sélectionnées"))
    } else {
      shiny::selectInput(ns("thresholdYVar"), "Variable Y (Efficacité) :", 
                  choices = num_cols,
                  selected = .eff_defaut(num_cols, "Efficacite"))
    }
  })
  
  output$thresholdFilterSelect <- shiny::renderUI({
    shiny::req(source_data(), input$thresholdXVar)
    
    if(is.null(input$thresholdXVar)) return(NULL)
    
    x_data <- source_data()[[input$thresholdXVar]]
    unique_vals <- if(is.factor(x_data)) {
      levels(x_data)
    } else {
      unique(as.character(x_data))
    }
    
    pickerInput(ns("thresholdFilter"), 
                "Exclure des traitements (optionnel) :",
                choices = unique_vals,
                multiple = TRUE,
                options = list(`actions-box` = TRUE))
  })
  
  # Éditeur de labels pour la variable X avec options de style
  output$thresholdLevelsEditor <- shiny::renderUI({
    shiny::req(source_data(), input$thresholdXVar)
    
    x_data <- source_data()[[input$thresholdXVar]]
    unique_vals <- if(is.factor(x_data)) {
      levels(droplevels(x_data))
    } else {
      sort(unique(as.character(x_data)))
    }
    
    if(length(unique_vals) == 0) {
      return(shiny::p("Aucune valeur trouvée", style = "color: #999;"))
    }
    
    shiny::div(
      shiny::actionButton(ns("resetThresholdLabels"), "Réinitialiser", 
                   class = "btn-default btn-sm", icon = shiny::icon("undo"),
                   style = "margin-bottom: 10px;"),
      
      shiny::div(style = if(length(unique_vals) > 10) "max-height: 400px; overflow-y: auto;" else "",
          lapply(seq_along(unique_vals), function(i) {
            lvl <- unique_vals[i]
            input_id <- paste0("thresholdLevel_", make.names(lvl))
            bold_id <- paste0("thresholdLevelBold_", make.names(lvl))
            italic_id <- paste0("thresholdLevelItalic_", make.names(lvl))
            
            shiny::div(style = "margin-bottom: 10px; padding: 10px; background-color: #f5f5f5; border-radius: 4px; border-left: 4px solid #3498db;",
                shiny::div(style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
                    shiny::span(paste0(i, "."), style = "color: #3498db; font-weight: bold; min-width: 25px; font-size: 14px;"),
                    shiny::div(style = "flex: 1;",
                        shiny::div(style = "font-size: 11px; color: #666; margin-bottom: 3px; font-style: italic;",
                            paste("Original :", lvl)),
                        shiny::textInput(
                          inputId = ns(input_id),
                          label = NULL,
                          value = lvl,
                          placeholder = "Nouvelle étiquette...",
                          width = "100%"
                        )
                    )
                ),
                shiny::div(style = "display: flex; gap: 15px; padding-left: 35px; align-items: center;",
                    shiny::div(style = "display: flex; align-items: center; gap: 5px;",
                        shiny::checkboxInput(ns(bold_id), NULL, value = FALSE, width = "20px"),
                        shiny::tags$label(`for` = ns(bold_id), style = "margin: 0; font-weight: bold; cursor: pointer;", "Gras")
                    ),
                    shiny::div(style = "display: flex; align-items: center; gap: 5px;",
                        shiny::checkboxInput(ns(italic_id), NULL, value = FALSE, width = "20px"),
                        shiny::tags$label(`for` = ns(italic_id), style = "margin: 0; font-style: italic; cursor: pointer;", "Italique")
                    )
                )
            )
          })
      )
    )
  })
  
  # Éditeur de labels pour la légende (Variables Y multiples)
  output$thresholdLegendEditor <- shiny::renderUI({
    shiny::req(source_data(), input$thresholdXVar, input$thresholdYVar)

    multiple_y <- isTRUE(input$thresholdMultipleY) && length(input$thresholdYVar) > 1

    if (multiple_y) {
      # Mode Y multiples : chaque variable Y est une entree de legende
      legend_items <- input$thresholdYVar
      id_prefix    <- "thresholdLegendLevel_"
      bold_prefix  <- "thresholdLegendLevelBold_"
      ital_prefix  <- "thresholdLegendLevelItalic_"
      note <- "Renommez les variables affichées dans la légende."
    } else {
      # Mode Y simple : la legende = les niveaux de X (traitements colores).
      colored <- isTRUE(input$thresholdUseColor) &&
                 (input$thresholdBarColor %||% "") %in% c("ggplot", "palette", "custom")
      if (!colored)
        return(shiny::div(style = "font-size:12px; color:#888; font-style:italic; padding:6px;",
                   shiny::icon("info-circle"),
                   " La légende n'apparaît que lorsque les barres sont colorées par traitement (voir « Couleurs des barres »)."))
      x_data <- source_data()[[input$thresholdXVar]]
      legend_items <- if (is.factor(x_data)) levels(droplevels(x_data))
                      else sort(unique(as.character(x_data)))
      if (!is.null(input$thresholdFilter) && length(input$thresholdFilter) > 0)
        legend_items <- legend_items[!legend_items %in% input$thresholdFilter]
      id_prefix    <- "thresholdLegendItem_"
      bold_prefix  <- "thresholdLegendItemBold_"
      ital_prefix  <- "thresholdLegendItemItalic_"
      note <- "Renommez les traitements affichés dans la légende (indépendamment de l'axe X)."
    }

    shiny::div(
      shiny::div(style = "font-size:12px; color:#666; font-style:italic; margin-bottom:8px;",
          shiny::icon("info-circle"), " ", note),
      shiny::actionButton(ns("resetThresholdLegendLabels"), "Réinitialiser", 
                   class = "btn-default btn-sm", icon = shiny::icon("undo"),
                   style = "margin-bottom: 10px;"),
      
      shiny::div(style = if(length(legend_items) > 10) "max-height: 400px; overflow-y: auto;" else "",
          lapply(seq_along(legend_items), function(i) {
            var_name <- legend_items[i]
            input_id <- paste0(id_prefix, make.names(var_name))
            bold_id <- paste0(bold_prefix, make.names(var_name))
            italic_id <- paste0(ital_prefix, make.names(var_name))
            
            shiny::div(style = "margin-bottom: 10px; padding: 10px; background-color: #f5f5f5; border-radius: 4px; border-left: 4px solid #9b59b6;",
                shiny::div(style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
                    shiny::span(paste0(i, "."), style = "color: #9b59b6; font-weight: bold; min-width: 25px; font-size: 14px;"),
                    shiny::div(style = "flex: 1;",
                        shiny::div(style = "font-size: 11px; color: #666; margin-bottom: 3px; font-style: italic;",
                            paste("Original :", var_name)),
                        shiny::textInput(
                          inputId = ns(input_id),
                          label = NULL,
                          value = var_name,
                          placeholder = "Nouvelle étiquette...",
                          width = "100%"
                        )
                    )
                ),
                shiny::div(style = "display: flex; gap: 15px; padding-left: 35px; align-items: center;",
                    shiny::div(style = "display: flex; align-items: center; gap: 5px;",
                        shiny::checkboxInput(ns(bold_id), NULL, value = FALSE, width = "20px"),
                        shiny::tags$label(`for` = ns(bold_id), style = "margin: 0; font-weight: bold; cursor: pointer;", "Gras")
                    ),
                    shiny::div(style = "display: flex; align-items: center; gap: 5px;",
                        shiny::checkboxInput(ns(italic_id), NULL, value = FALSE, width = "20px"),
                        shiny::tags$label(`for` = ns(italic_id), style = "margin: 0; font-style: italic; cursor: pointer;", "Italique")
                    )
                )
            )
          })
      )
    )
  })
  
  shiny::observeEvent(input$resetThresholdLabels, {
    shiny::req(source_data(), input$thresholdXVar)
    
    x_data <- source_data()[[input$thresholdXVar]]
    unique_vals <- if(is.factor(x_data)) {
      levels(droplevels(x_data))
    } else {
      sort(unique(as.character(x_data)))
    }
    
    for(lvl in unique_vals) {
      shiny::updateTextInput(session, paste0("thresholdLevel_", make.names(lvl)), value = lvl)
      shiny::updateCheckboxInput(session, paste0("thresholdLevelBold_", make.names(lvl)), value = FALSE)
      shiny::updateCheckboxInput(session, paste0("thresholdLevelItalic_", make.names(lvl)), value = FALSE)
    }
    
    shiny::showNotification("Étiquettes X réinitialisées", type = "message", duration = 2)
  })
  
  shiny::observeEvent(input$resetThresholdLegendLabels, {
    shiny::req(source_data(), input$thresholdXVar)
    multiple_y <- isTRUE(input$thresholdMultipleY) && length(input$thresholdYVar) > 1

    if (multiple_y) {
      for(var_name in input$thresholdYVar) {
        shiny::updateTextInput(session, paste0("thresholdLegendLevel_", make.names(var_name)), value = var_name)
        shiny::updateCheckboxInput(session, paste0("thresholdLegendLevelBold_", make.names(var_name)), value = FALSE)
        shiny::updateCheckboxInput(session, paste0("thresholdLegendLevelItalic_", make.names(var_name)), value = FALSE)
      }
    } else {
      x_data <- source_data()[[input$thresholdXVar]]
      items <- if (is.factor(x_data)) levels(droplevels(x_data))
               else sort(unique(as.character(x_data)))
      for(it in items) {
        shiny::updateTextInput(session, paste0("thresholdLegendItem_", make.names(it)), value = it)
        shiny::updateCheckboxInput(session, paste0("thresholdLegendItemBold_", make.names(it)), value = FALSE)
        shiny::updateCheckboxInput(session, paste0("thresholdLegendItemItalic_", make.names(it)), value = FALSE)
      }
    }
    
    shiny::showNotification("Étiquettes de légende réinitialisées", type = "message", duration = 2)
  })
  
  # Color pickers personnalisés pour les traitements (une seule variable Y)
  output$thresholdColorPickers <- shiny::renderUI({
    shiny::req(source_data(), input$thresholdXVar)
    shiny::req(!input$thresholdMultipleY || length(input$thresholdYVar) == 1)
    
    x_data <- source_data()[[input$thresholdXVar]]
    unique_vals <- if(is.factor(x_data)) {
      levels(droplevels(x_data))
    } else {
      sort(unique(as.character(x_data)))
    }
    
    if(!is.null(input$thresholdFilter) && length(input$thresholdFilter) > 0) {
      unique_vals <- unique_vals[!unique_vals %in% input$thresholdFilter]
    }
    
    default_colors <- scales::hue_pal()(length(unique_vals))
    
    shiny::div(
      lapply(seq_along(unique_vals), function(i) {
        colourInput(ns(paste0("thresholdCustomColor_", i)), 
                    paste("Couleur", unique_vals[i], ":"),
                    value = default_colors[i],
                    showColour = "background")
      })
    )
  })
  
  shiny::observe({
    shiny::req(source_data(), input$thresholdXVar, input$thresholdYVar)
    
    tryCatch({
      if(length(input$thresholdYVar) == 1) {
        plot_data <- source_data()[, c(input$thresholdXVar, input$thresholdYVar)]
        colnames(plot_data) <- c("Treatment", "Efficacy")
        plot_data <- stats::na.omit(plot_data)
        
        if(!is.null(input$thresholdFilter) && length(input$thresholdFilter) > 0) {
          plot_data <- plot_data[!plot_data$Treatment %in% input$thresholdFilter, ]
        }
        
      } else {
        plot_data <- source_data()[, c(input$thresholdXVar, input$thresholdYVar)]
        colnames(plot_data)[1] <- "Treatment"
        
        plot_data <- tidyr::pivot_longer(plot_data, 
                                         cols = -Treatment,
                                         names_to = "Variable",
                                         values_to = "Efficacy")
        plot_data <- stats::na.omit(plot_data)
        
        if(!is.null(input$thresholdFilter) && length(input$thresholdFilter) > 0) {
          plot_data <- plot_data[!plot_data$Treatment %in% input$thresholdFilter, ]
        }
        
        threshold_values$y_colors <- NULL
      }
      
      if(nrow(plot_data) == 0) {
        threshold_values$data_prepared <- FALSE
        return()
      }
      
      plot_data$Treatment <- as.character(plot_data$Treatment)
      
      unique_treatments <- sort(unique(plot_data$Treatment))
      label_mapping <- sapply(unique_treatments, function(lvl) {
        new_label <- input[[paste0("thresholdLevel_", make.names(lvl))]]
        if(is.null(new_label) || new_label == "") lvl else new_label
      })
      
      label_styles <- sapply(unique_treatments, function(lvl) {
        is_bold <- input[[paste0("thresholdLevelBold_", make.names(lvl))]]
        is_italic <- input[[paste0("thresholdLevelItalic_", make.names(lvl))]]
        
        if(is.null(is_bold)) is_bold <- FALSE
        if(is.null(is_italic)) is_italic <- FALSE
        
        if(is_bold && is_italic) "bolditalic"
        else if(is_bold) "bold"
        else if(is_italic) "italic"
        else "plain"
      })
      
      if(any(duplicated(label_mapping))) {
        threshold_values$data_prepared <- FALSE
        return()
      }
      
      plot_data$Treatment <- factor(plot_data$Treatment, 
                                    levels = unique_treatments,
                                    labels = label_mapping)
      
      # Appliquer les labels de légende personnalisés pour Y multiples
      if(length(input$thresholdYVar) > 1) {
        unique_vars <- unique(plot_data$Variable)
        
        legend_label_mapping <- sapply(unique_vars, function(var_name) {
          new_label <- input[[paste0("thresholdLegendLevel_", make.names(var_name))]]
          if(is.null(new_label) || new_label == "") var_name else new_label
        })
        
        legend_label_styles <- sapply(unique_vars, function(var_name) {
          is_bold <- input[[paste0("thresholdLegendLevelBold_", make.names(var_name))]]
          is_italic <- input[[paste0("thresholdLegendLevelItalic_", make.names(var_name))]]
          
          if(is.null(is_bold)) is_bold <- FALSE
          if(is.null(is_italic)) is_italic <- FALSE
          
          if(is_bold && is_italic) "bolditalic"
          else if(is_bold) "bold"
          else if(is_italic) "italic"
          else "plain"
        })
        
        plot_data$Variable <- factor(plot_data$Variable,
                                     levels = unique_vars,
                                     labels = legend_label_mapping)
        
        threshold_values$legend_label_mapping <- legend_label_mapping
        threshold_values$legend_label_styles <- legend_label_styles
      }
      
      threshold_values$plot_data <- plot_data
      threshold_values$label_mapping <- label_mapping
      threshold_values$label_styles <- label_styles
      threshold_values$selected_y_vars <- input$thresholdYVar
      threshold_values$data_prepared <- TRUE
      
    }, error = function(e) {
      threshold_values$data_prepared <- FALSE
    })
  })
  
  # Habillage commun aux deux figures du module (seuils d'efficacite, comparaison
  # a une valeur de reference) : un reglage d'« Apparence & options » agit sur les deux.
  seuil_face <- function(gras, italique) {
    if (isTRUE(gras) && isTRUE(italique)) "bold.italic"
    else if (isTRUE(gras)) "bold" else if (isTRUE(italique)) "italic" else "plain"
  }
  seuil_legende <- function() {
    pos <- input$thresholdLegendPosition %||% "right"
    coins <- list(top_right = c(1, 1), top_left = c(0, 1),
                  bottom_right = c(1, 0), bottom_left = c(0, 0))
    position <- if (!isTRUE(input$thresholdShowLegend)) "none"
                else if (pos %in% names(coins)) abs(coins[[pos]] - 0.05)
                else pos
    list(position = position,
         justification = if (pos %in% names(coins)) coins[[pos]] else "center")
  }
  seuil_habillage <- function(sous_titre = FALSE,
                              extras = hstat_plot_extras_lire(input, "threshold",
                                         familles = c("police", "cles", "marges"))) {
    hj <- function(x, defaut = 0.5) {
      v <- suppressWarnings(as.numeric(x %||% defaut)[1])
      if (isTRUE(is.finite(v))) v else defaut
    }
    couleur <- if (isTRUE(input$thresholdBlackAxes)) "black" else "grey50"
    trait <- function(montrer) if (isTRUE(montrer))
      ggplot2::element_line(color = couleur, linewidth = 0.5) else ggplot2::element_blank()
    ang <- input$thresholdLabelAngle %||% 45
    titre <- input$thresholdTitleSize %||% 16
    axes <- input$thresholdAxisTextSize %||% 12
    list(
      viz_get_theme(input$thresholdTheme %||% "minimal", base_size = extras$police),
      ggplot2::theme(
        plot.title = element_markdown(size = titre, hjust = hj(input$thresholdTitlePosition),
                                      face = input$thresholdTitleStyle %||% "bold"),
        plot.subtitle = if (isTRUE(sous_titre))
          element_markdown(size = max(6, titre - 4), hjust = hj(input$thresholdSubtitlePosition),
                           face = input$thresholdSubtitleStyle %||% "italic", colour = "gray30")
          else ggplot2::element_blank(),
        axis.title.x = hstat_axe_titre_lire(input, "threshold", input$thresholdAxisTitleSize %||% 14,
                                            seuil_face(input$thresholdXLabelBold, input$thresholdXLabelItalic),
                                            "x", colour = couleur),
        axis.title.y = hstat_axe_titre_lire(input, "threshold", input$thresholdAxisTitleSize %||% 14,
                                            seuil_face(input$thresholdYLabelBold, input$thresholdYLabelItalic),
                                            "y", colour = couleur),
        axis.text.y = ggplot2::element_text(size = axes, color = couleur,
                                            face = input$thresholdAxisTextYStyle %||% "plain"),
        axis.text.x = ggplot2::element_text(angle = ang, hjust = if (ang == 0) 0.5 else 1,
                                            vjust = 1, color = couleur,
                                            face = input$thresholdAxisTextXStyle %||% "plain",
                                            size = axes),
        axis.line = trait(input$thresholdShowAxisLines),
        axis.ticks = trait(input$thresholdShowTicks),
        legend.title = element_markdown(size = input$thresholdLegendSize %||% 10,
                                        face = seuil_face(input$thresholdLegendBold,
                                                          input$thresholdLegendItalic)),
        legend.text = ggplot2::element_text(size = input$thresholdLegendTextSize %||%
                                              input$thresholdLegendSize %||% 10),
        panel.grid.major = if (isTRUE(input$thresholdShowGrid))
          ggplot2::element_line(color = "grey90") else ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        panel.border = if (isTRUE(input$thresholdShowAxisLines))
          ggplot2::element_rect(color = couleur, fill = NA, linewidth = 0.5)
          else ggplot2::element_blank()
      )
    )
  }

  threshold_plot_reactive <- shiny::reactive({
    shiny::req(threshold_values$data_prepared)
    shiny::req(threshold_values$plot_data)
    
    input$thresholdValue
    input$thresholdColor
    input$thresholdLineWidth
    input$thresholdLineType
    input$thresholdPlotTitle
    input$thresholdXLabel
    input$thresholdYLabel
    input$thresholdUseColor
    input$thresholdBarColor
    input$thresholdPalette
    input$thresholdSingleBarColor
    input$thresholdXLabelBold
    input$thresholdXLabelItalic
    input$thresholdYLabelBold
    input$thresholdYLabelItalic
    input$thresholdBlackAxes
    input$thresholdShowAxisLines
    input$thresholdShowTicks
    input$thresholdShowGrid
    input$thresholdLabelAngle
    input$thresholdTitleSize
    input$thresholdAxisTitleSize
    input$thresholdTitreRetour
    input$thresholdTitreAlign
    input$thresholdAxisTextSize
    input$thresholdLegendSize
    input$thresholdYMin
    input$thresholdYMax
    input$thresholdZeroLine
    input$thresholdShowLegend
    input$thresholdLegendPosition
    input$thresholdLegendTitle
    input$thresholdLegendBold
    input$thresholdLegendItalic
    input$thresholdBarWidth
    input$thresholdBarSpacing
    input$thresholdBarPosition
    input$thresholdTheme
    input$thresholdSubtitle
    input$thresholdTitleStyle
    input$thresholdTitlePosition
    input$thresholdSubtitleStyle
    input$thresholdSubtitlePosition
    input$thresholdAxisTextXStyle
    input$thresholdAxisTextYStyle
    input$thresholdShowValues
    input$thresholdValueDigits
    input$thresholdValueSize
    input$thresholdValueStyle
    input$thresholdValuePosition
    input$thresholdValueColor
    input$thresholdBarAlpha
    input$thresholdBarBorder
    input$thresholdBarBorderColor
    input$thresholdBarBorderWidth
    input$thresholdLegendTextSize
    input$thresholdValueLabelSize
    input$thresholdYBreakStep
    input$thresholdShowLabel
    input$thresholdLabelPos
    input$thresholdLabelStyle
    
    lapply(names(threshold_values$label_mapping), function(lvl) {
      input[[paste0("thresholdLevel_", make.names(lvl))]]
      input[[paste0("thresholdLevelBold_", make.names(lvl))]]
      input[[paste0("thresholdLevelItalic_", make.names(lvl))]]
    })
    
    if(length(threshold_values$selected_y_vars) > 1) {
      lapply(threshold_values$selected_y_vars, function(var_name) {
        input[[paste0("thresholdLegendLevel_", make.names(var_name))]]
        input[[paste0("thresholdLegendLevelBold_", make.names(var_name))]]
        input[[paste0("thresholdLegendLevelItalic_", make.names(var_name))]]
      })
    }
    
    if(!is.null(input$thresholdBarColor) && input$thresholdBarColor == "custom") {
      lapply(seq_along(levels(threshold_values$plot_data$Treatment)), function(i) {
        input[[paste0("thresholdCustomColor_", i)]]
      })
    }
    
    plot_data <- threshold_values$plot_data
    label_styles <- threshold_values$label_styles
    is_multiple_y <- length(threshold_values$selected_y_vars) > 1
    
    tryCatch({
      if(is_multiple_y) {
        p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Treatment, y = Efficacy, fill = Variable))
        
        bar_width <- (input$thresholdBarWidth %||% 0.8)
        dodge_width <- bar_width + (input$thresholdBarSpacing %||% 0.1)
        
        position <- if(!is.null(input$thresholdBarPosition) && input$thresholdBarPosition == "stack") {
          "stack"
        } else {
          ggplot2::position_dodge(width = dodge_width)
        }
        
        p <- p + do.call(ggplot2::geom_col, c(list(position = position, width = bar_width, na.rm = TRUE),
                                     hstat_barre_style(input$thresholdBarAlpha,
                                                       input$thresholdBarBorder,
                                                       input$thresholdBarBorderColor,
                                                       input$thresholdBarBorderWidth)))
        
        p <- p + ggplot2::labs(fill = input$thresholdLegendTitle %||% "Variables")
        
      } else {
        p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Treatment, y = Efficacy))
        
        bar_width <- input$thresholdBarWidth %||% 0.8
        sty_barre <- hstat_barre_style(input$thresholdBarAlpha,
                                       input$thresholdBarBorder,
                                       input$thresholdBarBorderColor,
                                       input$thresholdBarBorderWidth)

        # Libelles de legende personnalises (mode Y simple) : la legende montre
        # les niveaux (traitements).
        legend_levels <- levels(plot_data$Treatment)
        legend_labels <- sapply(legend_levels, function(lbl) {
          custom <- input[[paste0("thresholdLegendItem_", make.names(lbl))]]
          if (is.null(custom) || custom == "") lbl else custom
        })
        names(legend_labels) <- legend_levels
        
        if(input$thresholdUseColor) {
          if(input$thresholdBarColor == "ggplot") {
            p <- p + do.call(ggplot2::geom_col, c(list(mapping = ggplot2::aes(fill = Treatment), width = bar_width, na.rm = TRUE), sty_barre)) +
              ggplot2::scale_fill_discrete(name = input$thresholdLegendTitle %||% "Traitements",
                                  labels = legend_labels)
          } else if(input$thresholdBarColor == "palette") {
            p <- p + do.call(ggplot2::geom_col, c(list(mapping = ggplot2::aes(fill = Treatment), width = bar_width, na.rm = TRUE), sty_barre))
            # `name` et `labels` voyagent jusqu'a l'echelle : c'est ce qui
            # permet a l'aide commune de servir un site qui renomme sa legende.
            for (sc in hstat_scales_palette(input$thresholdPalette %||% unname(HSTAT_PALETTE_GG),
                                            colour = FALSE,
                                            name = input$thresholdLegendTitle %||% "Traitements",
                                            labels = legend_labels))
              p <- p + sc
          } else if(input$thresholdBarColor == "custom") {
            custom_colors <- sapply(seq_along(levels(plot_data$Treatment)), function(i) {
              color_input <- input[[paste0("thresholdCustomColor_", i)]]
              if(is.null(color_input)) scales::hue_pal()(length(levels(plot_data$Treatment)))[i] else color_input
            })
            p <- p + do.call(ggplot2::geom_col, c(list(mapping = ggplot2::aes(fill = Treatment), width = bar_width, na.rm = TRUE), sty_barre)) +
              ggplot2::scale_fill_manual(values = custom_colors,
                                name = input$thresholdLegendTitle %||% "Traitements",
                                labels = legend_labels)
          } else if(input$thresholdBarColor == "black") {
            p <- p + do.call(ggplot2::geom_col, c(list(fill = "#000000", width = bar_width, na.rm = TRUE), sty_barre))
          } else if(input$thresholdBarColor == "single") {
            p <- p + do.call(ggplot2::geom_col, c(list(fill = input$thresholdSingleBarColor %||% "#3498db", na.rm = TRUE,
                                              width = bar_width), sty_barre))
          }
        } else {
          p <- p + do.call(ggplot2::geom_col, c(list(fill = "#3498db", width = bar_width, na.rm = TRUE), sty_barre))
        }
      }
      
      p <- p + ggplot2::geom_hline(yintercept = input$thresholdValue %||% 80, 
                          color = input$thresholdColor %||% "#e74c3c",
                          linewidth = input$thresholdLineWidth %||% 1.5,
                          linetype = input$thresholdLineType %||% "solid")
      
      if (isTRUE(input$thresholdShowLabel %||% TRUE)) {
        n_niv <- length(levels(plot_data$Treatment))
        x_lab <- switch(input$thresholdLabelPos %||% "droite",
                        "gauche" = max(1, n_niv * 0.15),
                        "centre" = (n_niv + 1) / 2,
                        n_niv * 0.9)
        p <- p + ggplot2::annotate("text",
                          x = x_lab,
                          y = (input$thresholdValue %||% 80) + 5,
                          label = paste("Seuil :", input$thresholdValue %||% 80, "%"),
                          color = input$thresholdColor %||% "#e74c3c",
                          fontface = input$thresholdLabelStyle %||% "bold",
                          size = input$thresholdValueLabelSize %||% 4)
      }

      # Valeur portee sur chaque barre
      if (isTRUE(input$thresholdShowValues)) {
        dec     <- max(0, .hstat_num1(input$thresholdValueDigits, 1))
        empile  <- is_multiple_y &&
                   identical(input$thresholdBarPosition %||% "dodge", "stack")
        # Barres empilees : une etiquette posee a la valeur de la serie
        # mentirait, puisque les segments s'additionnent.
        pos <- if (empile) list(y = plot_data$Efficacy, vjust = rep(0.5, NROW(plot_data)))
               else hstat_valeur_pos(plot_data$Efficacy,
                                     input$thresholdValuePosition %||% "dessus")
        etiq <- plot_data
        etiq$.y_lab <- pos$y
        etiq$.vj    <- pos$vjust
        etiq$.txt   <- ifelse(is.finite(plot_data$Efficacy),
                              formatC(plot_data$Efficacy, format = "f", digits = dec), "")
        map_lab <- if (is_multiple_y)
          ggplot2::aes(x = Treatment, y = .data$.y_lab, label = .data$.txt,
              vjust = .data$.vj, group = Variable)
        else
          ggplot2::aes(x = Treatment, y = .data$.y_lab, label = .data$.txt, vjust = .data$.vj)
        pos_lab <- if (empile) ggplot2::position_stack(vjust = 0.5)
                   else if (is_multiple_y)
                     ggplot2::position_dodge(width = (input$thresholdBarWidth %||% 0.8) +
                                            (input$thresholdBarSpacing %||% 0.1))
                   else "identity"
        p <- p + ggplot2::geom_text(data = etiq, mapping = map_lab, inherit.aes = FALSE,
                           size = .hstat_num1(input$thresholdValueSize, 4),
                           colour = input$thresholdValueColor %||% "#2c3e50",
                           fontface = input$thresholdValueStyle %||% "plain",
                           position = pos_lab, na.rm = TRUE)
      }
      
      plot_title <- if(!is.null(input$thresholdPlotTitle) && input$thresholdPlotTitle != "") {
        input$thresholdPlotTitle
      } else {
        "Analyse des seuils d'efficacité"
      }
      
      x_label <- if(!is.null(input$thresholdXLabel) && input$thresholdXLabel != "") {
        input$thresholdXLabel
      } else {
        "Traitements"
      }
      
      y_label <- if(!is.null(input$thresholdYLabel) && input$thresholdYLabel != "") {
        input$thresholdYLabel
      } else {
        "Seuil d'efficacité (%)"
      }
      
      leg <- seuil_legende()
      legend_position <- leg$position
      legend_justification <- leg$justification
      extras <- hstat_plot_extras_lire(input, "threshold",
                                       familles = c("police", "cles", "marges"))
      
      show_legend <- (is_multiple_y || (input$thresholdUseColor && 
                                          input$thresholdBarColor %in% c("ggplot", "custom", "palette"))) &&
        (!is.character(legend_position) || legend_position != "none")
      
      # Graduations de l'axe Y : un pas demande, sinon le choix de ggplot.
      pas_y <- suppressWarnings(as.numeric(input$thresholdYBreakStep %||% NA)[1])
      # `NA` sur une borne = « automatique » pour ggplot : ce cote suit alors
      # les donnees.
      num1 <- function(x) {
        v <- suppressWarnings(as.numeric(x %||% NA)[1])
        if (isTRUE(is.finite(v))) v else NA_real_
      }
      y_min <- num1(input$thresholdYMin)
      y_max <- num1(input$thresholdYMax)
      # Etendue REELLE de l'axe, bornes automatiques resolues : elle sert aux
      # graduations.
      obs <- plot_data$Efficacy[is.finite(plot_data$Efficacy)]
      # Le SEUIL entre dans l'etendue : c'est la ligne que ce module existe
      # pour montrer.
      etendue <- hstat_etendue_axe(obs, c(0, suppressWarnings(
        as.numeric(input$thresholdValue %||% NA)[1])))
      b_min <- if (is.na(y_min)) etendue[1] else y_min
      b_max <- if (is.na(y_max)) etendue[2] else y_max
      grad_y <- hstat_graduations(b_min, b_max, pas_y)
      ech_y <- if (!is.null(grad_y))
        ggplot2::scale_y_continuous(limits = c(y_min, y_max), breaks = grad_y)
      else ggplot2::scale_y_continuous(limits = c(y_min, y_max))

      # UNE EFFICACITE INDETERMINABLE NE TRACE AUCUNE BARRE, et rien ne le
      # disait.
      absentes <- !is.finite(plot_data$Efficacy)
      if (any(absentes)) {
        qui <- unique(as.character(plot_data$Treatment[absentes]))
        shiny::showNotification(
          trf("%d modalité(s) sans efficacité calculable : aucune barre n'est tracée pour %s. Vérifiez le témoin (une valeur nulle rend la formule indéfinie) et les valeurs manquantes.",
              length(qui), paste(utils::head(qui, 5), collapse = ", ")),
          type = "warning", duration = 10, id = session$ns("seuilSansValeur"))
      }

      # Une barre hors des limites de l'axe DISPARAIT, avec son etiquette.
      hors <- sum(is.finite(plot_data$Efficacy) &
                  ((!is.na(y_min) & plot_data$Efficacy < y_min) |
                   (!is.na(y_max) & plot_data$Efficacy > y_max)))
      if (hors > 0)
        shiny::showNotification(
          trf("%d valeur(s) hors des limites de l'axe Y (%s à %s) : elles n'apparaissent pas. Élargissez les limites, ou videz les champs pour laisser l'axe suivre les données.",
              hors, if (is.na(y_min)) tr("auto") else y_min,
              if (is.na(y_max)) tr("auto") else y_max),
          type = "warning", duration = 8, id = session$ns("seuilHorsAxe"))

      # LA LIGNE DE SEUIL AUSSI PEUT SORTIR DU CADRE, et son absence est plus
      # trompeuse encore qu'une barre manquante.
      seuil_v <- suppressWarnings(as.numeric(input$thresholdValue %||% NA)[1])
      if (isTRUE(is.finite(seuil_v)) &&
          ((!is.na(y_min) && seuil_v < y_min) || (!is.na(y_max) && seuil_v > y_max)))
        shiny::showNotification(
          trf("La ligne de seuil (%s) est hors des limites de l'axe Y : elle n'apparaît pas. Élargissez les limites, ou videz les champs.",
              seuil_v),
          type = "warning", duration = 8, id = session$ns("seuilLigneHorsAxe"))

      # Ligne de reference a zero : sans elle, une barre negative se lit comme
      # une barre courte vers le bas sans qu'on voie ou passe la frontiere.
      if (isTRUE(input$thresholdZeroLine %||% TRUE) && any(obs < 0))
        p <- p + ggplot2::geom_hline(yintercept = 0, linewidth = 0.4,
                                     colour = "#374151")

      sous_titre <- input$thresholdSubtitle %||% ""

      p <- p + ggplot2::labs(title = plot_title, x = x_label, y = y_label,
                    subtitle = if (nzchar(sous_titre)) sous_titre else NULL) +
        ech_y +
        seuil_habillage(nzchar(sous_titre), extras) +
        do.call(ggplot2::theme, c(
          .hstat_legende_position(if (show_legend) legend_position else "none"),
          list(legend.justification = if(show_legend && is.numeric(legend_position)) legend_justification else NULL,
               legend.background = if(show_legend && is.numeric(legend_position)) {
                 ggplot2::element_rect(fill = "white", color = "grey80", linewidth = 0.5)
               } else {
                 ggplot2::element_blank()
               })))

      # Legende : on l'organise en une seule colonne pour que les longues
      # etiquettes (noms de traitements complets) restent lisibles, qu'elle soit
      # a droite/gauche (colonne verticale) ou en bas/haut (empilement vertical
      # qui evite de recouvrir les labels X inclines).
      if (show_legend) {
        p <- p + ggplot2::guides(fill = ggplot2::guide_legend(ncol = 1, byrow = TRUE),
                        color = ggplot2::guide_legend(ncol = 1, byrow = TRUE))
      }
      
      # Mise en forme des etiquettes de l'axe X.
      threshold_values$x_label_levels <- NULL
      threshold_values$x_label_styles <- NULL
      if(!is.null(label_styles) && length(label_styles) > 0) {
        treatment_levels <- levels(plot_data$Treatment)
        
        styles_par_niveau <- vapply(seq_along(treatment_levels), function(i) {
          current_label <- as.character(treatment_levels[i])
          idx <- which(threshold_values$label_mapping == current_label)
          if(length(idx) > 0) as.character(label_styles[idx[1]]) else "plain"
        }, character(1))
        styles_par_niveau[is.na(styles_par_niveau)] <- "plain"
        
        styled_labels <- lapply(seq_along(treatment_levels), function(i) {
          current_label <- as.character(treatment_levels[i])
          switch(styles_par_niveau[i],
                 "bold"       = bquote(bold(.(current_label))),
                 "italic"     = bquote(italic(.(current_label))),
                 "bolditalic" = bquote(bolditalic(.(current_label))),
                 current_label)
        })
        
        threshold_values$x_label_levels <- treatment_levels
        threshold_values$x_label_styles <- styles_par_niveau
        p <- p + ggplot2::scale_x_discrete(labels = styled_labels)
      }
      
      # LE KIT SE POSE EN DERNIER : un theme complet remplace tout ce qui
      # precede, si bien que pose avant celui du module il serait efface.
      p <- p + hstat_plot_extras_theme(extras)

      threshold_values$current_plot <- p
      
      return(p)
      
    }, error = function(e) {
      shiny::showNotification(hstat_err_fr(e, "Erreur lors de la mise à jour"), type = "error", duration = 5)
      return(NULL)
    })
  })
  
  output$thresholdPlot <- renderPlotly({
    p <- threshold_plot_reactive()
    shiny::req(p)
    
    is_multiple_y <- length(threshold_values$selected_y_vars) > 1
    show_legend <- if(!is.null(input$thresholdShowLegend) && input$thresholdShowLegend) {
      is_multiple_y || (input$thresholdUseColor && input$thresholdBarColor %in% c("ggplot", "custom", "palette"))
    } else {
      FALSE
    }

    # Position de la legende choisie par l'utilisateur, traduite pour plotly.
    pos <- input$thresholdLegendPosition %||% "right"
    # plotly gere la legende independamment du graphique.
    leg <- switch(pos,
      "bottom"       = list(orientation = "h", x = 0.5, xanchor = "center",
                            y = -0.35, yanchor = "top"),
      "top"          = list(orientation = "h", x = 0.5, xanchor = "center",
                            y = 1.12,  yanchor = "bottom"),
      "left"         = list(orientation = "v", x = -0.25, xanchor = "right",
                            y = 0.5,   yanchor = "middle"),
      "right"        = list(orientation = "v", x = 1.02,  xanchor = "left",
                            y = 0.5,   yanchor = "middle"),
      "top_right"    = list(orientation = "v", x = 0.99,  xanchor = "right",
                            y = 0.99,  yanchor = "top",
                            bgcolor = "rgba(255,255,255,0.7)"),
      "top_left"     = list(orientation = "v", x = 0.01,  xanchor = "left",
                            y = 0.99,  yanchor = "top",
                            bgcolor = "rgba(255,255,255,0.7)"),
      "bottom_right" = list(orientation = "v", x = 0.99,  xanchor = "right",
                            y = 0.01,  yanchor = "bottom",
                            bgcolor = "rgba(255,255,255,0.7)"),
      "bottom_left"  = list(orientation = "v", x = 0.01,  xanchor = "left",
                            y = 0.01,  yanchor = "bottom",
                            bgcolor = "rgba(255,255,255,0.7)"),
      list(orientation = "v", x = 1.02, xanchor = "left", y = 0.5, yanchor = "middle"))

    # Marge basse genereuse pour laisser respirer les labels X inclines, et
    # marge droite suffisante quand la legende est a droite.
    mar <- list(l = 70, r = if (pos == "right") 60 else 30,
                b = 140, t = 60, pad = 4)

    gp <- ggplotly(p, tooltip = c("x", "y")) %>%
      layout(showlegend = show_legend,
             legend = leg,
             margin = mar,
             autosize = TRUE) %>%
      config(responsive = TRUE)

    # LE SOUS-TITRE NE SURVIT PAS A ggplotly : la conversion le laisse
    # simplement tomber.
    sous <- trimws(input$thresholdSubtitle %||% "")
    if (nzchar(sous)) {
      titre <- p$labels$title %||% ""
      hj <- suppressWarnings(as.numeric(input$thresholdTitlePosition %||% 0.5)[1])
      if (!isTRUE(is.finite(hj))) hj <- 0.5
      gp <- gp %>% layout(title = list(
        text = paste0("<b>", hstat_html_escape(titre), "</b><br><sup>",
                      hstat_html_escape(sous), "</sup>"),
        x = hj, xanchor = if (hj < 0.25) "left" else if (hj > 0.75) "right" else "center"))
    }

    # Gras et italique de l'axe X, en HTML : plotmath ne survit pas a la
    # conversion.
    lv <- threshold_values$x_label_levels
    st <- threshold_values$x_label_styles
    if (!is.null(lv) && length(lv) && length(st) == length(lv) &&
        any(st != "plain")) {
      gp <- gp %>% layout(xaxis = list(
        tickmode = "array",
        tickvals = seq_along(lv),
        ticktext = hstat_html_style_label(lv, st)))
    }
    gp
  })
  
  output$thresholdDataTable <- DT::renderDT({
    shiny::req(threshold_values$plot_data)
    
    DT::datatable(threshold_values$plot_data,
              options = list(
                pageLength = 10, 
                scrollX = TRUE,
                dom = 'Bfrtip',
                buttons = .hstat_dt_buttons("seuils_efficacite")
              ),
              rownames = FALSE,
              class = 'cell-border stripe hover',
              caption = shiny::tags$caption(
                style = 'caption-side: top; text-align: center; color: #2b6f99; font-size: 16px; font-weight: bold;',
                'Données utilisées pour le graphique'
              ))
  })
  
  output$downloadThresholdPlot <- shiny::downloadHandler(
    filename = function() {
      paste0("seuils_efficacite_", Sys.Date(), ".",
             hstat_img_fmt(input$thresholdExportFormat))
    },
    content = function(file) {
      # Les pixels saisis fixent la MISE EN PAGE (lue a 96 ppp, la reference de
      # l'ecran), le DPI la finesse du rendu.
      dims <- hstat_export_dims(input$thresholdExportWidth,
                                input$thresholdExportHeight,
                                input$thresholdExportDPI)
      if (!is.null(dims$note))
        shiny::showNotification(dims$note, type = "warning", duration = 8)

      # Un seul chemin d'ecriture, et il garantit un fichier VALIDE du format
      # demande.
      fmt <- hstat_img_fmt(input$thresholdExportFormat)
      ok  <- hstat_ecrire_image(file, threshold_values$current_plot, fmt,
                                dims$width_in, dims$height_in, dims$dpi)
      if (ok)
        shiny::showNotification(
          trf("Graphique exporté : %s, %s × %s pouces, %s DPI.",
              toupper(fmt), round(dims$width_in, 2), round(dims$height_in, 2),
              dims$dpi),
          type = "message", duration = 5)
      else
        shiny::showNotification(
          paste0("Export impossible : le fichier téléchargé porte le motif. ",
                 "Réduisez les dimensions ou le DPI, ou choisissez un format ",
                 "vectoriel (SVG, PDF)."),
          type = "error", duration = 10)
    }
  )

  # L'apercu annonce les DEUX tailles : la mise en page demandee et les pixels
  # reellement produits.
  output$exportSizeEstimate <- shiny::renderText({
    format <- input$thresholdExportFormat %||% "png"
    d <- hstat_export_dims(input$thresholdExportWidth,
                           input$thresholdExportHeight,
                           input$thresholdExportDPI)
    
    if (format %in% c("svg", "pdf", "eps"))
      return(trf("Mise en page %s × %s pouces. Format vectoriel : résolution illimitée, le DPI ne s'applique pas.",
                 round(d$width_in, 2), round(d$height_in, 2)))
    
    pixels <- d$width_out * d$height_out
    size_mb <- if(format == "jpeg") (pixels * 0.3) / (1024 * 1024)
               else (pixels * 3) / (1024 * 1024)
    
    paste0(trf("Mise en page %s × %s pouces → fichier de %s × %s pixels à %s DPI",
               round(d$width_in, 2), round(d$height_in, 2),
               d$width_out, d$height_out, d$dpi),
           " | ", trf("Taille estimée : %s Mo", round(size_mb, 2)))
  })
  
  output$downloadThresholdData <- shiny::downloadHandler(
    filename = function() {
      paste0("données_seuils_", Sys.Date(), ".xlsx")
    },
    content = hstat_contenu_sur(function(file) {
      shiny::req(threshold_values$plot_data)
      
      wb <- openxlsx::createWorkbook()
      
      openxlsx::addWorksheet(wb, "Données")
      openxlsx::writeData(wb, "Données", hstat_decimale_classeur(threshold_values$plot_data))
      
      headerStyle <- openxlsx::createStyle(
        fontSize = 12,
        fontColour = "#FFFFFF",
        halign = "center",
        fgFill = "#3c8dbc",
        border = "TopBottomLeftRight",
        borderColour = "#000000",
        textDecoration = "bold"
      )
      
      openxlsx::addStyle(wb, "Données", headerStyle, rows = 1, cols = seq_len(ncol(threshold_values$plot_data)), gridExpand = TRUE)
      
      y_vars_text <- if(length(threshold_values$selected_y_vars) > 1) {
        paste(threshold_values$selected_y_vars, collapse = ", ")
      } else {
        threshold_values$selected_y_vars
      }
      
      params <- data.frame(
        `Paramètre` = c("Seuil d'efficacité (%)", 
                      "Variable X", 
                      "Variable(s) Y",
                      "Date d'export",
                      "Nombre de traitements",
                      "Limites Y",
                      "Format d'export",
                      "Dimensions (pixels)",
                      "Résolution (DPI)",
                      "Largeur barres",
                      "Espacement barres"),
        Valeur = c(input$thresholdValue %||% 80, 
                   input$thresholdXVar, 
                   y_vars_text,
                   as.character(Sys.Date()),
                   length(unique(threshold_values$plot_data$Treatment)),
                   paste(input$thresholdYMin %||% 0, "-", input$thresholdYMax %||% 100),
                   input$thresholdExportFormat %||% "png",
                   paste(input$thresholdExportWidth %||% 1200, "x", input$thresholdExportHeight %||% 800),
                   input$thresholdExportDPI %||% 300,
                   input$thresholdBarWidth %||% 0.8,
                   input$thresholdBarSpacing %||% 0.1)
      )
      
      openxlsx::addWorksheet(wb, "Paramètres")
      openxlsx::writeData(wb, "Paramètres", hstat_decimale_classeur(params))
      openxlsx::addStyle(wb, "Paramètres", headerStyle, rows = 1, cols = 1:2, gridExpand = TRUE)
      
      if(!is.null(threshold_values$label_mapping)) {
        label_info <- data.frame(
          Label_Original = names(threshold_values$label_mapping),
          `Label_Personnalisé` = as.character(threshold_values$label_mapping),
          Style = if(!is.null(threshold_values$label_styles)) {
            threshold_values$label_styles
          } else {
            rep("plain", length(threshold_values$label_mapping))
          }
        )
        
        openxlsx::addWorksheet(wb, "Labels X")
        openxlsx::writeData(wb, "Labels X", hstat_decimale_classeur(label_info))
        openxlsx::addStyle(wb, "Labels X", headerStyle, rows = 1, cols = 1:3, gridExpand = TRUE)
      }
      
      # Ajouter le mapping des labels de légende (Y multiples)
      if(!is.null(threshold_values$legend_label_mapping)) {
        legend_info <- data.frame(
          Variable_Originale = names(threshold_values$legend_label_mapping),
          `Label_Légende` = as.character(threshold_values$legend_label_mapping),
          Style = if(!is.null(threshold_values$legend_label_styles)) {
            threshold_values$legend_label_styles
          } else {
            rep("plain", length(threshold_values$legend_label_mapping))
          }
        )
        
        openxlsx::addWorksheet(wb, "Labels Légende")
        openxlsx::writeData(wb, "Labels Légende", hstat_decimale_classeur(legend_info))
        openxlsx::addStyle(wb, "Labels Légende", headerStyle, rows = 1, cols = 1:3, gridExpand = TRUE)
      }
      
      openxlsx::setColWidths(wb, "Données", cols = seq_len(ncol(threshold_values$plot_data)), widths = "auto")
      openxlsx::setColWidths(wb, "Paramètres", cols = 1:2, widths = c(25, 30))
      if(!is.null(threshold_values$label_mapping)) {
        openxlsx::setColWidths(wb, "Labels X", cols = 1:3, widths = c(20, 25, 15))
      }
      if(!is.null(threshold_values$legend_label_mapping)) {
        openxlsx::setColWidths(wb, "Labels Légende", cols = 1:3, widths = c(20, 25, 15))
      }
      
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      
      shiny::showNotification("Données exportées avec succès !", type = "message", duration = 3)
    })
  )
  })
}
