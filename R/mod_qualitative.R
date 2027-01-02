# mod_qualitative.R -- Analyses de donnees qualitatives d'enquete

# Nom de fichier sûr (accents retirés, non-alphanumériques -> underscore)
.safe_name <- function(x) {
  x <- as.character(x)[1]
  x <- hstat_sans_accents(tolower(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) x <- "tableau"
  substr(x, 1, 60)
}

# Applique un style utilisateur (titres, tailles de police, gras/italique,
# rotation, grille, axes/graduations en noir) à un ggplot déjà construit.
hstat_q_apply_style <- function(p, opts = list()) {
  if (is.null(p) || !inherits(p, "ggplot")) return(p)
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(p)
  g <- function(k, d) { v <- opts[[k]]; if (is.null(v) || (is.character(v) && !nzchar(trimws(v)))) d else v }

  # Un diagramme retourne (coord_flip) porte l'esthetique y a l'horizontale : le
  # titre saisi va sur l'axe qu'on lit a l'ecran, comme les tailles et la rotation.
  if (inherits(p$coordinates, "CoordFlip"))
    opts[c("xlab", "ylab")] <- list(g("ylab", ""), g("xlab", ""))
  k <- g("echelle_textes", 1)

  # 1) Titres et étiquettes (uniquement si l'utilisateur les renseigne)
  labs_args <- list()
  if (nzchar(trimws(g("title", ""))))  labs_args$title  <- g("title", "")
  if (nzchar(trimws(g("xlab", ""))))   labs_args$x      <- g("xlab", "")
  if (nzchar(trimws(g("ylab", ""))))   labs_args$y      <- g("ylab", "")
  if (nzchar(trimws(g("legend", ""))))  { labs_args$fill <- g("legend", ""); labs_args$colour <- g("legend", "") }
  if (length(labs_args) > 0) p <- p + do.call(ggplot2::labs, labs_args)

  face <- hstat_face
  x_rot <- g("x_rotation", 45)
  x_hjust <- if (x_rot > 0) 1 else 0.5
  black_axes <- isTRUE(g("black_axes", FALSE))
  black_ticks <- isTRUE(g("black_ticks", FALSE))
  axis_text_color <- if (black_ticks) "black" else "grey30"
  face_axtext <- face(isTRUE(g("axis_text_bold", FALSE)), isTRUE(g("axis_text_italic", FALSE)))
  face_axtitle <- face(isTRUE(g("axis_title_bold", TRUE)), isTRUE(g("axis_title_italic", FALSE)))

  if (k != 1) p <- p + ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 12 * k))
  p + ggplot2::theme(
    plot.title = ggplot2::element_text(size = k * g("title_size", 16), hjust = 0.5, face = "bold"),
    axis.line = if (black_axes) ggplot2::element_line(color = "black", linewidth = 0.75) else ggplot2::element_blank(),
    axis.ticks = if (black_ticks) ggplot2::element_line(color = "black", linewidth = 0.5) else ggplot2::element_blank(),
    axis.ticks.length = if (black_ticks) grid::unit(0.2, "cm") else grid::unit(0, "cm"),
    axis.title.x = hstat_axe_titre(k * g("axis_label_size", 12), face_axtitle,
                                   g("axis_title_align", "0.5"), "x",
                                   retour = isTRUE(g("axis_title_wrap", TRUE))),
    axis.title.y = hstat_axe_titre(k * g("axis_label_size", 12), face_axtitle,
                                   g("axis_title_align", "0.5"), "y",
                                   retour = isTRUE(g("axis_title_wrap", TRUE))),
    axis.text.x = ggplot2::element_text(angle = x_rot, hjust = x_hjust,
                                        size = k * g("axis_text_size", 10),
                                        face = face_axtext, color = axis_text_color),
    axis.text.y = ggplot2::element_text(size = k * g("axis_text_size", 10),
                                        face = face_axtext, color = axis_text_color),
    legend.text = ggplot2::element_text(size = k * g("legend_text_size", 10)),
    legend.title = ggplot2::element_text(size = k * g("legend_text_size", 10), face = "bold"),
    panel.grid.major = if (isTRUE(g("show_grid", TRUE))) ggplot2::element_line(color = "gray90", linewidth = 0.4) else ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank())
}

# Champs de renommage proposes au plus par graphique.
HSTAT_Q_LIBELLES_MAX <- 60L

# Variable portee par une esthetique : colonne citee dans aes(), .data[["x"]] ou
# reorder(x, y) compris. C'est elle qui identifie une modalite d'un graphique a l'autre.
# Le suffixe « .bis » marque la meme variable portee par le second axe.
.hstat_q_var_aes <- function(p, aes) {
  m <- p$mapping[[aes]]
  if (is.null(m)) return(NA_character_)
  e <- if (rlang::is_quosure(m)) rlang::quo_get_expr(m) else m
  if (is.call(e) && identical(e[[1]], as.name("[[")) && identical(e[[2]], as.name(".data")))
    return(as.character(e[[3]])[1])
  sub("[.]bis$", "", intersect(all.vars(e), names(p$data))[1])
}

# Modalites affichees par un graphique, axe par axe puis legende. Une variable
# portee a la fois par un axe et par la couleur ne sort qu'une fois.
hstat_q_modalites <- function(p) {
  if (!inherits(p, "ggplot")) return(list())
  b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))),
                error = function(e) NULL)
  if (is.null(b)) return(list())
  retourne <- inherits(p$coordinates, "CoordFlip")
  ech <- list(x = b$layout$panel_scales_x[[1]], y = b$layout$panel_scales_y[[1]],
              fill = b$plot$scales$get_scales("fill"),
              colour = b$plot$scales$get_scales("colour"))
  out <- list()
  for (a in names(ech)) {
    sc <- ech[[a]]; v <- .hstat_q_var_aes(p, a)
    if (is.null(sc) || is.na(v) || !isTRUE(sc$is_discrete())) next
    niv <- as.character(sc$get_limits())
    niv <- niv[!is.na(niv) & nzchar(niv)]
    if (!length(niv)) next
    if (!is.null(out[[v]])) { out[[v]]$aes <- c(out[[v]]$aes, a); next }
    place <- if (!a %in% c("x", "y")) "legende"
             else if (xor(a == "x", retourne)) "horizontal" else "vertical"
    if (place == "vertical") niv <- rev(niv)   # de haut en bas, comme a l'ecran
    out[[v]] <- list(aes = a, niveaux = niv, place = place)
  }
  out
}

# Renomme les modalites affichees : par les libelles des echelles, jamais par les
# donnees. `ren` : une liste nommee par variable, de vecteurs ancien -> nouveau.
hstat_q_renommer <- function(p, ren = list()) {
  ren <- Filter(length, ren)
  if (!length(ren) || !inherits(p, "ggplot")) return(p)
  mods <- hstat_q_modalites(p)
  for (v in intersect(names(ren), names(mods))) for (a in mods[[v]]$aes) {
    sc <- if (a == "x") p$scales$get_scales("x") %||% ggplot2::scale_x_discrete()
          else if (a == "y") p$scales$get_scales("y") %||% ggplot2::scale_y_discrete()
          else ggplot2::ggplot_build(p)$plot$scales$get_scales(a)
    cl <- sc$clone()
    cl$labels <- .hstat_legende_libelles(sc$labels, ren[[v]])
    p <- suppressMessages(p + cl)
  }
  p
}

# Valeurs ecrites sur le graphique : affichage, taille relative et gras.
hstat_q_valeurs <- function(p, taille = 1, montrer = TRUE, gras = FALSE) {
  if (!inherits(p, "ggplot")) return(p)
  texte <- vapply(p$layers, function(l) inherits(l$geom, c("GeomText", "GeomLabel")), logical(1))
  if (!any(texte)) return(p)
  # Nuage de mots : les mots SONT le graphique, leur taille suit une echelle.
  if (!is.null(p$mapping$size)) {
    if (taille != 1)
      p <- suppressMessages(p + ggplot2::scale_size_continuous(range = c(3, 12) * taille))
  } else if (!montrer) {
    p$layers <- p$layers[!texte]
    return(p)
  }
  p$layers[texte] <- lapply(p$layers[texte], function(l) {
    ap <- l$aes_params
    if (is.null(p$mapping$size)) ap$size <- (ap$size %||% 3.88) * taille
    if (gras) ap$fontface <- "bold"
    ggplot2::ggproto(NULL, l, aes_params = ap)
  })
  # Une valeur agrandie se rogne au bord : la marge de l'axe grandit avec elle.
  if (taille > 1 && !inherits(p$coordinates, "CoordPolar") && is.null(p$mapping$size)) {
    b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))),
                  error = function(e) NULL)
    if (!is.null(b) && !isTRUE(b$layout$panel_scales_y[[1]]$is_discrete())) {
      sc <- p$scales$get_scales("y")
      cl <- if (is.null(sc)) ggplot2::scale_y_continuous() else sc$clone()
      e <- if (is.numeric(cl$expand)) rep_len(cl$expand, 4) else c(0.05, 0, 0.05, 0)
      cl$expand <- c(e[1:2], e[3] * taille, e[4])
      p <- suppressMessages(p + cl)
    }
  }
  p
}

# Applique une palette de couleurs choisie a un ggplot, quel que soit le
# graphique (barres, camembert, nuage de mots, thèmes...).
hstat_q_apply_palette <- function(p, palette = "default",
                                  col_low = "#aed6f1", col_high = "#1f618d") {
  if (is.null(p) || !inherits(p, "ggplot") || identical(palette, "default")) return(p)
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(p)

  # Un fill/color est-il continu (numerique) dans le mapping global ?
  is_continuous_aes <- function(p, aes_name) {
    m <- p$mapping[[aes_name]]
    if (is.null(m)) {
      for (l in p$layers) if (!is.null(l$mapping[[aes_name]])) { m <- l$mapping[[aes_name]]; break }
    }
    if (is.null(m)) return(NA)
    var <- tryCatch(rlang::eval_tidy(m, p$data), error = function(e) NULL)
    if (is.null(var)) return(NA)
    is.numeric(var)
  }

  # LE CATALOGUE COMMUN D'ABORD.
  if (hstat_palette_connue(palette)) {
    bornes <- hstat_palette_couleurs(palette, 9)[c(1, 9)]
    fc <- is_continuous_aes(p, "fill"); cc <- is_continuous_aes(p, "colour")
    suppressMessages({
      if (isTRUE(fc)) p <- p + ggplot2::scale_fill_gradient(low = bornes[1], high = bornes[2])
      else if (isFALSE(fc)) p <- p + hstat_scales_palette(palette, fill = TRUE, colour = FALSE)
      if (isTRUE(cc)) p <- p + ggplot2::scale_colour_gradient(low = bornes[1], high = bornes[2])
      else if (isFALSE(cc)) p <- p + hstat_scales_palette(palette, fill = FALSE, colour = TRUE)
    })
    return(p)
  }

  # Bornes de degrade + palette discrete (Brewer/viridis) pour chaque choix
  # Normalise un hex court (#abc -> #aabbcc) pour colorRampPalette
  norm_hex <- function(h) {
    if (is.character(h) && grepl("^#[0-9A-Fa-f]{3}$", h))
      paste0("#", paste0(rep(substring(h, 2:4, 2:4), each = 2), collapse = ""))
    else h
  }
  col_low <- norm_hex(col_low); col_high <- norm_hex(col_high)

  grad <- switch(palette,
    blues   = c("#deebf7", "#08519c"), greens  = c("#e5f5e0", "#00441b"),
    oranges = c("#fee6ce", "#7f2704"), purples = c("#efedf5", "#3f007d"),
    greys   = c("#f0f0f0", "#252525"), spectral = c("#3288bd", "#d53e4f"),
    viridis = NULL, custom = c(col_low, col_high),
    c(col_low, col_high))
  brew <- switch(palette,
    blues = "Blues", greens = "Greens", oranges = "Oranges",
    purples = "Purples", greys = "Greys", spectral = "Spectral", NULL)

  fc <- is_continuous_aes(p, "fill")
  cc <- is_continuous_aes(p, "colour")
  suppressMessages({
    if (isTRUE(fc)) {
      p <- p + if (identical(palette, "viridis"))
        ggplot2::scale_fill_viridis_c()
      else ggplot2::scale_fill_gradient(low = grad[1], high = grad[2])
    } else if (isFALSE(fc)) {
      p <- p + if (identical(palette, "viridis"))
        ggplot2::scale_fill_viridis_d()
      else if (!is.null(brew))
        ggplot2::scale_fill_brewer(palette = brew)
      else .hstat_echelle_discrete("fill", grDevices::colorRampPalette(grad))
    }
    if (isTRUE(cc)) {
      p <- p + if (identical(palette, "viridis"))
        ggplot2::scale_colour_viridis_c()
      else ggplot2::scale_colour_gradient(low = grad[1], high = grad[2])
    } else if (isFALSE(cc)) {
      p <- p + if (identical(palette, "viridis"))
        ggplot2::scale_colour_viridis_d()
      else if (!is.null(brew))
        ggplot2::scale_colour_brewer(palette = brew)
      else .hstat_echelle_discrete("colour", grDevices::colorRampPalette(grad))
    }
  })
  p
}

# Detection automatique du type d'une variable d'enquete
# Renvoie : "nominale", "ordinale", "textuelle", "numérique" ou "binaire".
hstat_q_detect_type <- function(x, ordinal_hint = NULL) {
  if (!is.null(ordinal_hint) && isTRUE(ordinal_hint)) return("ordinale")
  if (is.ordered(x)) return("ordinale")
  if (is.numeric(x)) {
    u <- length(unique(stats::na.omit(x)))
    if (u <= 2) return("binaire")
    if (u <= 10) return("ordinale")   # echelle de notation probable
    return("numérique")
  }
  xc <- as.character(x)
  xc <- xc[!is.na(xc) & nzchar(trimws(xc))]
  if (length(xc) == 0) return("nominale")
  # Texte libre : phrases longues, beaucoup de valeurs uniques, espaces
  n_words <- vapply(xc, function(s) length(strsplit(trimws(s), "\\s+")[[1]]), integer(1))
  mean_words <- mean(n_words)
  prop_unique <- length(unique(xc)) / length(xc)
  if (mean_words >= 4 && prop_unique > 0.6) return("textuelle")
  # Detection ordinale par mots-cles d'echelle Les libelles ET les motifs sont
  # deplies.
  lv <- hstat_sans_accents(tolower(unique(xc)))
  ord_patterns <- hstat_sans_accents(c(
                    "jamais", "rarement", "parfois", "souvent", "toujours",
                    "pas du tout", "peu", "moyennement", "beaucoup", "énormément",
                    "très insatisfait", "insatisfait", "neutre", "satisfait", "très satisfait",
                    "pas d'accord", "d'accord", "totalement",
                    "faible", "moyen", "élevé", "fort",
                    "bas", "haut", "mauvais", "passable", "bon", "excellent"))
  if (sum(vapply(ord_patterns, function(p) any(grepl(p, lv, fixed = TRUE)), logical(1))) >= 2)
    return("ordinale")
  "nominale"
}

# Ordre canonique des modalites ordinales courantes (pour ordonner les facteurs)
hstat_q_ordinal_levels <- function(x) {
  lv <- unique(as.character(stats::na.omit(x)))
  scales <- list(
    c("Jamais","Rarement","Parfois","Souvent","Toujours"),
    c("Pas du tout","Un peu","Moyennement","Beaucoup","Énormément"),
    c("Très insatisfait","Insatisfait","Neutre","Satisfait","Très satisfait"),
    c("Pas du tout d'accord","Plutôt pas d'accord","Neutre","Plutôt d'accord","Tout à fait d'accord"),
    c("Très faible","Faible","Moyen","Élevé","Très élevé"),
    c("Mauvais","Passable","Moyen","Bon","Excellent"))
  norm <- function(s) tolower(trimws(s))
  # Les libelles rendus sont ceux du fichier (« jamais »), jamais ceux de l'echelle
  # type (« Jamais ») : un facteur construit dessus serait vide.
  for (sc in scales)
    if (length(lv) && all(norm(lv) %in% norm(sc))) return(lv[order(match(norm(lv), norm(sc)))])
  # sinon, tri naturel
  suppressWarnings({
    nums <- as.numeric(lv)
    if (!any(is.na(nums))) return(lv[order(nums)])
  })
  sort(lv)
}

# ANALYSE NOMINALE -- une variable
hstat_q_nominal_univariate <- function(x, var_name = "Variable") {
  x <- as.character(x)
  n_total <- length(x)
  x_valid <- x[!is.na(x) & nzchar(trimws(x))]
  n_valid <- length(x_valid)
  if (n_valid == 0) return(list(ok = FALSE, notes = "Aucune donnée valide."))

  tab <- sort(table(x_valid), decreasing = TRUE)
  freq_df <- data.frame(
    Modalite = names(tab),
    Effectif = as.integer(tab),
    Pourcentage = round(100 * as.integer(tab) / n_valid, 2),
    Pourcentage_cumule = round(cumsum(100 * as.integer(tab) / n_valid), 2),
    stringsAsFactors = FALSE)

  k <- length(tab)
  props <- as.integer(tab) / n_valid
  # Indices de diversite / concentration
  shannon <- -sum(props * log(props))
  shannon_max <- log(k)
  evenness <- if (shannon_max > 0) shannon / shannon_max else NA_real_
  simpson <- 1 - sum(props^2)            # probabilite que 2 tirages different
  herfindahl <- sum(props^2)             # concentration (HHI)
  max_eff <- as.integer(tab)[1]
  mode_all <- names(tab)[as.integer(tab) == max_eff]
  n_modes <- length(mode_all)
  mode_mod <- if (n_modes == 1) mode_all else paste(mode_all, collapse = ", ")
  mode_pct <- round(100 * props[1], 1)
  mode_type <- if (n_modes == 1) "Unimodale" else if (n_modes == 2) "Bimodale" else "Multimodale"

  metrics <- data.frame(
    Metrique = c("Effectif total", "Effectif valide", "Valeurs manquantes",
                 "Nombre de modalités", "Mode(s)", "Nature de la distribution",
                 "Fréquence du mode (%)",
                 "Entropie de Shannon", "Équitabilité (Pielou)",
                 "Indice de Simpson (diversité)", "Indice de Herfindahl (concentration)"),
    Valeur = c(n_total, n_valid, n_total - n_valid,
               k, mode_mod, mode_type, mode_pct,
               round(shannon, 3), round(evenness, 3),
               round(simpson, 3), round(herfindahl, 3)),
    Interpretation = c(
      "Nombre total d'observations (valides + manquantes).",
      "Observations exploitables (hors valeurs manquantes).",
      trf("%s%% des observations sont manquantes.",
              round(100 * (n_total - n_valid) / max(n_total, 1), 1)),
      if (k <= 3) "Peu de modalités : variable simple à analyser."
        else if (k <= 10) "Nombre de modalités modéré." else "Nombreuses modalités : envisager un regroupement.",
      if (n_modes == 1) trf("Modalité la plus fréquente (%.1f %% des réponses).", mode_pct)
        else trf("%d modalités à égalité au sommet (%.1f %% chacune).", n_modes, mode_pct),
      trf("Distribution %s : %d mode(s) détecté(s).", tolower(mode_type), n_modes),
      if (mode_pct > 50) "Le mode domine (> 50 %) : distribution déséquilibrée."
        else "Aucune modalité ne domine nettement.",
      trf("Diversité de l'information (max possible = %.3f). Plus c'est élevé, plus c'est diversifié.", round(shannon_max, 3)),
      if (is.na(evenness)) "Non définie." else if (evenness > 0.85) "Réponses très équilibrées entre modalités."
        else if (evenness < 0.5) "Réponses concentrées sur peu de modalités." else "Répartition modérément équilibrée.",
      "Probabilité que deux tirages au hasard diffèrent (0 = uniforme, 1 = très divers).",
      if (herfindahl > 0.5) "Forte concentration sur peu de modalités." else "Faible concentration : réponses dispersées."),
    stringsAsFactors = FALSE)

  interp <- c(
    if (n_modes == 1)
      trf("La modalité la plus fréquente (mode) est \"%s\" (%.1f %% des réponses valides).", mode_mod, mode_pct)
    else
      trf("Distribution %s : %d modalités à égalité au sommet (%s), chacune à %.1f %%.",
              tolower(mode_type), n_modes, mode_mod, mode_pct),
    trf("La variable compte %d modalités distinctes sur %d réponses valides.", k, n_valid),
    if (!is.na(evenness)) {
      if (evenness > 0.85) "Les réponses sont très réparties (forte équitabilité) : aucune modalité n'écrase les autres."
      else if (evenness < 0.5) "Les réponses sont concentrées sur peu de modalités (faible équitabilité)."
      else "Les réponses sont modérément réparties entre les modalités."
    } else NULL,
    trf("Indice de Simpson = %.3f : probabilité que deux répondants au hasard donnent des réponses différentes.", simpson))

  # Graphiques
  plot_bar <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- freq_df
    d$Modalite <- factor(d$Modalite, levels = rev(d$Modalite))
    ggplot2::ggplot(d, ggplot2::aes(x = Modalite, y = Effectif, fill = Modalite)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d (%.1f%%)", Effectif, Pourcentage)),
                         hjust = -0.1, size = 3.4) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.18))) +
      ggplot2::labs(title = paste0("Distribution -- ", var_name),
                    x = NULL, y = "Effectif") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }
  plot_pie <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- freq_df
    d$Modalite <- factor(d$Modalite, levels = d$Modalite)
    ggplot2::ggplot(d, ggplot2::aes(x = "", y = Pourcentage, fill = Modalite)) +
      ggplot2::geom_col(width = 1, color = "white") +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f %%\n(n = %d)", Pourcentage, Effectif)),
                         position = ggplot2::position_stack(vjust = 0.5),
                         size = 3.8, fontface = "bold", color = "grey15") +
      ggplot2::coord_polar(theta = "y") +
      ggplot2::labs(title = trf("Répartition -- %s", var_name), x = NULL, y = NULL, fill = "Modalité") +
      ggplot2::theme_void(base_size = 12)
  }

  list(ok = TRUE,
       metrics = metrics,
       tables = list("Tableau de fréquences" = freq_df),
       plotfns = list("Diagramme en barres" = plot_bar, "Diagramme circulaire" = plot_pie),
       interpretation = interp,
       notes = trf("%d valeurs manquantes exclues.", n_total - n_valid))
}

# IC du V de Cramer par inversion du khi-deux non central (methode de Smithson,
# identique a DescTools::CramerV).
hstat_q_cramer_ci <- function(chi2, df, n, k_min, conf = 0.95) {
  if (any(!is.finite(c(chi2, df, n))) || k_min < 2 || n <= 0)
    return(c(NA_real_, NA_real_))
  alpha <- 1 - conf
  f <- function(ncp, target) suppressWarnings(stats::pchisq(chi2, df, ncp = ncp)) - target
  root <- function(target) {
    if (f(0, target) <= 0) return(0)
    tryCatch(stats::uniroot(f, interval = c(0, chi2 + 4 * sqrt(2 * chi2) + 100),
                            target = target, extendInt = "downX")$root,
             error = function(e) NA_real_)
  }
  lo <- root(1 - alpha / 2)
  hi <- root(alpha / 2)
  denom <- n * (k_min - 1)
  c(sqrt(max(lo + df, 0) / denom), sqrt(max(hi + df, 0) / denom))
}

# Bloc console "epitools" : $data (avec totaux), $measure (estimation + IC par
# modalite, 1re = reference), $p.value (fisher.exact, chi.square).
hstat_q_epitools_block <- function(tab2, kind = c("OR", "RR"), conf = 0.95) {
  kind <- match.arg(kind)
  z <- stats::qnorm(1 - (1 - conf) / 2)
  rn <- rownames(tab2)
  meas <- matrix(NA_real_, nrow = nrow(tab2), ncol = 3,
                 dimnames = list(rn, c("estimate", "lower", "upper")))
  meas[1, 1] <- 1
  pv <- matrix(NA_real_, nrow = nrow(tab2), ncol = 2,
               dimnames = list(rn, c("fisher.exact", "chi.square")))
  for (i in seq_len(nrow(tab2))[-1]) {
    a <- tab2[1, 1]; b <- tab2[1, 2]; cc <- tab2[i, 1]; dd <- tab2[i, 2]
    aa <- a; bb <- b; c2 <- cc; d2 <- dd
    if (any(c(aa, bb, c2, d2) == 0)) { aa <- aa + .5; bb <- bb + .5; c2 <- c2 + .5; d2 <- d2 + .5 }
    if (kind == "OR") {
      est <- (d2 / c2) / (bb / aa)
      se <- sqrt(1/aa + 1/bb + 1/c2 + 1/d2)
    } else {
      p1 <- d2 / (c2 + d2); p0 <- bb / (aa + bb)
      est <- p1 / p0
      se <- sqrt((1 - p1) / d2 + (1 - p0) / bb)
    }
    meas[i, ] <- c(est, exp(log(est) - z * se), exp(log(est) + z * se))
    sub <- rbind(tab2[1, ], tab2[i, ])
    pv[i, 1] <- tryCatch(stats::fisher.test(sub)$p.value,
                         error = function(e)
                           tryCatch(stats::fisher.test(sub, simulate.p.value = TRUE, B = 5000)$p.value,
                                    error = function(e2) NA_real_))
    pv[i, 2] <- tryCatch(suppressWarnings(stats::chisq.test(sub)$p.value),
                         error = function(e) NA_real_)
  }
  lab <- if (kind == "OR") "odds ratio" else "risk ratio"
  meth <- if (kind == "OR") "Wald (approximation normale) & IC log-normal"
          else "Wald (approximation normale) & IC log-normal"
  c("$data", utils::capture.output(print(stats::addmargins(tab2))), "",
    "$measure",
    sprintf("        %s with %.0f%% C.I.", lab, 100 * conf),
    utils::capture.output(print(round(meas, 7))), "",
    "$p.value", "        two-sided",
    utils::capture.output(print(signif(pv, 6))), "",
    sprintf('attr(,"method")'), sprintf('[1] "%s"', meth))
}

# KRUSKAL-WALLIS ENTRE LES MODALITES DE X, puis les groupes de Dunn.
# Y se lit par ses valeurs s'il est mesurable, sinon par le rang de ses
# modalites dans l'ordre declare (ou l'ordre canonique d'une echelle).
.hstat_q_scores <- function(y, ordre = NULL) {
  if (hstat_colonne_mesurable(y))
    return(list(v = hstat_reponse_numerique(y), nature = "valeurs",
                ordre = NULL, hors = 0L))
  ch <- trimws(as.character(y))
  ch[!is.na(ch) & !nzchar(ch)] <- NA
  ordre <- trimws(as.character(ordre))
  ordre <- unique(ordre[!is.na(ordre) & nzchar(ordre)])
  if (!length(ordre)) ordre <- hstat_q_ordinal_levels(ch[!is.na(ch)])
  v <- match(ch, ordre)
  list(v = as.numeric(v), nature = "rangs", ordre = ordre,
       hors = sum(!is.na(ch) & is.na(v)))
}

# Test de Dunn (1964) sur les rangs communs, correction des ex aequo : la
# statistique de PMCMRplus::kwAllPairsDunnTest, sans en dependre.
hstat_dunn <- function(y, g, adjust = "holm") {
  ok <- is.finite(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(factor(g[ok]))
  k <- nlevels(g)
  if (k < 2) return(NULL)
  N <- length(y)
  r <- rank(y)
  n <- as.numeric(table(g))
  rb <- as.numeric(tapply(r, g, mean))
  ti <- as.numeric(table(y))
  s2 <- N * (N + 1) / 12 - sum(ti^3 - ti) / (12 * (N - 1))
  cb <- utils::combn(k, 2)
  diff <- rb[cb[1, ]] - rb[cb[2, ]]
  z <- diff / sqrt(s2 * (1 / n[cb[1, ]] + 1 / n[cb[2, ]]))
  p <- 2 * stats::pnorm(-abs(z))
  if (!(adjust %in% stats::p.adjust.methods)) adjust <- "holm"
  data.frame(Modalite_1 = levels(g)[cb[1, ]], Modalite_2 = levels(g)[cb[2, ]],
             Difference_rangs_moyens = diff, z = z, p_value = p,
             p_ajustee = stats::p.adjust(p, adjust), Correction = adjust,
             stringsAsFactors = FALSE)
}

hstat_q_kw_strates <- function(y, x, yname = "Y", xname = "X", ordre = NULL,
                               adjust = "bonferroni", proteger = TRUE, alpha = 0.05) {
  sc <- .hstat_q_scores(y, ordre)
  g <- trimws(as.character(x))
  g[!is.na(g) & !nzchar(g)] <- NA
  ok <- is.finite(sc$v) & !is.na(g)
  v <- sc$v[ok]
  g <- droplevels(factor(g[ok], levels = hstat_q_ordinal_levels(g[ok])))
  if (nlevels(g) < 2 || length(v) < 3)
    return(list(ok = FALSE, motif = trf(
      "Kruskal-Wallis non calculable : il faut au moins deux modalités de « %s » portant des valeurs de « %s ».",
      xname, yname)))
  kw <- tryCatch(suppressWarnings(stats::kruskal.test(v ~ g)), error = function(e) NULL)
  H <- if (is.null(kw)) NA_real_ else unname(kw$statistic)
  p <- if (is.null(kw)) NA_real_ else unname(kw$p.value)
  ddl <- nlevels(g) - 1L
  verdict <- hstat_p_verdict(p, alpha)
  if (!(adjust %in% stats::p.adjust.methods)) adjust <- "bonferroni"

  paires <- if (is.finite(H)) hstat_dunn(v, g, adjust) else NULL
  niv <- levels(g)
  r <- rank(v)
  rb <- as.numeric(tapply(r, g, mean))
  med <- as.numeric(tapply(v, g, function(z) stats::quantile(z, 0.5, type = 1, names = FALSE)))
  pmat <- matrix(1, length(niv), length(niv), dimnames = list(niv, niv))
  if (!is.null(paires)) {
    pa <- ifelse(is.finite(paires$p_ajustee), paires$p_ajustee, 1)
    i1 <- match(paires$Modalite_1, niv); i2 <- match(paires$Modalite_2, niv)
    pmat[cbind(i1, i2)] <- pa; pmat[cbind(i2, i1)] <- pa
  }
  # Les rangs les plus eleves prennent « a ».
  ord <- order(-rb)
  lettres <- tryCatch({
    l <- multcompView::multcompLetters(pmat[ord, ord, drop = FALSE], threshold = alpha)$Letters
    l[niv]
  }, error = function(e) stats::setNames(rep(NA_character_, length(niv)), niv))
  note_protection <- NULL
  if (isTRUE(proteger) && verdict == "non significatif") {
    lettres[] <- "a"
    note_protection <- tr("Le test de Kruskal-Wallis n'est pas significatif : toutes les modalités prennent la même lettre (protection par le test global).")
  } else if (verdict == "indeterminable") {
    lettres[] <- NA_character_
  }

  groupes <- data.frame(Modalite = niv, n = as.integer(table(g)), Rang_moyen = rb,
                        stringsAsFactors = FALSE)
  if (sc$nature == "valeurs") {
    groupes$Valeur_mediane <- med
  } else {
    groupes$Modalite_mediane <- sc$ordre[med]
  }
  groupes$Groupe <- unname(lettres)
  groupes <- groupes[ord, , drop = FALSE]
  rownames(groupes) <- NULL
  names(groupes)[1] <- xname

  test <- data.frame(Test = "Kruskal-Wallis", Variable = yname, Facteur = xname,
                     H = H, ddl = ddl, p_value = p, N = length(v),
                     Conclusion = switch(verdict,
                       "significatif" = tr("Au moins une modalité diffère des autres"),
                       "non significatif" = tr("Aucune différence significative entre les modalités"),
                       tr("Non calculable")),
                     stringsAsFactors = FALSE)

  if (!is.null(paires)) {
    paires$Decision <- ifelse(!is.finite(paires$p_ajustee), tr("Non calculable"),
                              ifelse(paires$p_ajustee < alpha, tr("Différentes"),
                                     tr("Non différentes")))
  }

  # Interpretation : le verdict, les groupes, puis les paires qui different.
  noms_groupes <- paste(sprintf("« %s » (%s)", groupes[[1]], groupes$Groupe), collapse = ", ")
  interp <- switch(verdict,
    "significatif" = trf("Kruskal-Wallis : « %s » diffère significativement entre les modalités de « %s » (H = %.3f, ddl = %d, p %s).",
                         yname, xname, H, ddl, hstat_p_egal(p, alpha)),
    "non significatif" = trf("Kruskal-Wallis : aucune différence significative de « %s » entre les modalités de « %s » (H = %.3f, ddl = %d, p %s).",
                             yname, xname, H, ddl, hstat_p_egal(p, alpha)),
    trf("Kruskal-Wallis non calculable : « %s » ne varie pas entre les modalités de « %s ».", yname, xname))
  if (verdict != "indeterminable") {
    interp <- c(interp, trf("Groupes (test de Dunn, correction %s) : %s. Deux modalités qui ne partagent aucune lettre diffèrent significativement.",
                            adjust, noms_groupes))
    diff <- if (is.null(paires)) NULL else paires[paires$Decision == tr("Différentes"), , drop = FALSE]
    if (!is.null(note_protection)) {
      interp <- c(interp, note_protection)
    } else if (!is.null(diff) && nrow(diff)) {
      interp <- c(interp, trf("Modalités qui diffèrent effectivement : %s.",
                              paste(sprintf("« %s » ≠ « %s »", diff$Modalite_1, diff$Modalite_2),
                                    collapse = " ; ")))
    } else {
      interp <- c(interp, tr("Aucune paire de modalités ne diffère après correction des comparaisons multiples."))
    }
  }
  if (sc$nature == "rangs") {
    interp <- c(interp, trf("« %s » est lue par le rang de ses modalités, du plus bas au plus haut : %s.",
                            yname, paste(sc$ordre, collapse = " < ")))
    if (hstat_q_detect_type(y) == "nominale")
      interp <- c(interp, tr("Cette variable n'a pas d'ordre naturel : déclarez l'ordre des modalités pour que le test compare des positions qui ont un sens."))
  }
  if (sc$hors > 0)
    interp <- c(interp, trf("%d réponse(s) absente(s) de l'ordre déclaré ont été écartée(s).", sc$hors))

  plot_kw <- function() {
    dd <- groupes
    names(dd)[1] <- ".X"
    dd$.X <- factor(dd$.X, levels = dd$.X)
    ggplot2::ggplot(dd, ggplot2::aes(.X, Rang_moyen)) +
      ggplot2::geom_col(fill = "#4a7ab5", colour = "black", linewidth = 0.3, width = 0.7) +
      ggplot2::geom_text(ggplot2::aes(label = Groupe), vjust = -0.5, size = 4.5, fontface = "bold") +
      ggplot2::expand_limits(y = max(dd$Rang_moyen, na.rm = TRUE) * 1.1) +
      ggplot2::labs(title = trf("Rangs moyens de %s selon %s (Kruskal-Wallis)", yname, xname),
                    subtitle = if (is.finite(p)) trf("H = %.3f, ddl = %d, p %s", H, ddl, hstat_p_egal(p, alpha)),
                    x = xname, y = tr("Rang moyen")) +
      ggplot2::theme_minimal(base_size = 12)
  }

  console <- c(trf("=== Kruskal-Wallis : %s selon %s ===", yname, xname),
               if (!is.null(kw)) utils::capture.output(print(kw)) else tr("Non calculable"),
               "", tr("Groupes (Dunn) :"), utils::capture.output(print(groupes, row.names = FALSE)))
  if (!is.null(paires))
    console <- c(console, "", tr("Comparaisons deux à deux (Dunn) :"),
                 utils::capture.output(print(paires, row.names = FALSE)))

  list(ok = TRUE, test = test, groupes = groupes, paires = paires, lettres = lettres,
       p = p, verdict = verdict, nature = sc$nature, ordre = sc$ordre,
       interpretation = interp, console = console, plotfn = plot_kw)
}

# TEST CHI-DEUX D'AJUSTEMENT / MULTINOMIAL EXACT -- une variable nominale Teste
# si la distribution observée des modalités suit des proportions attendues
# (équiprobables par défaut, ou fournies par l'utilisateur).
# Version STRATIFIÉE du test d'adéquation.
hstat_q_gof_stratified <- function(y, x, yname = "Y", xname = "X",
                                   expected_props = NULL,
                                   method = "chisq", B = 10000,
                                   posthoc_adjust = "bonferroni",
                                   ordre = NULL, kw_proteger = TRUE) {
  n_x <- length(unique(stats::na.omit(as.character(x))))
  if (n_x > HSTAT_Q_MODALITES_MAX)
    return(list(ok = FALSE, notes = trf(
      "%d modalités de « %s » : trop pour une analyse stratifiée. Choisissez un facteur d'au plus %d modalités.",
      n_x, xname, HSTAT_Q_MODALITES_MAX)))
  # Kruskal-Wallis entre les modalites de X, sur Y tel qu'il est saisi.
  kw <- hstat_q_kw_strates(y, x, yname, xname, ordre = ordre,
                           adjust = posthoc_adjust, proteger = kw_proteger)
  y <- as.character(y); x <- as.character(x)
  keep <- !is.na(y) & nzchar(trimws(y)) & !is.na(x) & nzchar(trimws(x))
  y <- y[keep]; x <- x[keep]
  if (length(y) < 5) return(list(ok = FALSE, notes = "Trop peu d'observations complètes."))
  groups <- sort(unique(x))
  if (length(groups) < 2)
    return(hstat_q_gof_analysis(y, yname, expected_props, method, B, posthoc_adjust))

  # Test global (toutes modalités de Y confondues)
  glob <- hstat_q_gof_analysis(y, yname, expected_props, method, B, posthoc_adjust)
  if (!isTRUE(glob$ok)) {
    # Une mesure (trop de valeurs distinctes) n'a pas de test d'adequation, mais
    # Kruskal-Wallis la compare entre les groupes.
    if (!isTRUE(kw$ok) || length(unique(y)) <= HSTAT_Q_MODALITES_MAX) return(glob)
    return(list(ok = TRUE,
      metrics = data.frame(
        Metrique = c("Test utilisé (rangs)", "Statistique", "p-value", "Nombre de groupes", "Effectif total"),
        Valeur = c("Kruskal-Wallis", round(kw$test$H, 3), hstat_p_txt(kw$p), nrow(kw$groupes), kw$test$N),
        stringsAsFactors = FALSE),
      tables = c(list("Groupes des modalités de X (Kruskal-Wallis, Dunn)" = kw$groupes,
                      "Test de Kruskal-Wallis" = kw$test),
                 if (!is.null(kw$paires)) list("Comparaisons deux à deux (Dunn)" = kw$paires)),
      plotfns = list("Groupes des modalités de X (Kruskal-Wallis)" = kw$plotfn),
      interpretation = kw$interpretation, console = kw$console,
      notes = paste(trf("Analyse stratifiée : %d groupes de %s.", length(groups), xname), glob$notes)))
  }

  # Un test par groupe de X, toujours sur TOUTES les modalites de Y : une modalite
  # absente d'un groupe y compte zero, elle ne quitte pas l'hypothese testee.
  mod_y <- sort(unique(y))
  per_group <- lapply(groups, function(g) {
    r <- hstat_q_gof_analysis(y[x == g], sprintf("%s | %s = %s", yname, xname, g),
                              expected_props, method, B, posthoc_adjust, modalites = mod_y)
    list(group = g, res = r)
  })

  # Tableau de synthèse : p-value du test par groupe
  synth <- do.call(rbind, lapply(per_group, function(pg) {
    r <- pg$res
    if (!isTRUE(r$ok)) return(data.frame(
      Groupe = pg$group, n = NA, Khi2 = NA, ddl = NA, p_value = NA,
      Conclusion = r$notes %||% tr("non calculé"), stringsAsFactors = FALSE))
    m <- r$metrics
    getv <- function(lbl) m$Valeur[m$Metrique == lbl][1]
    pval <- suppressWarnings(as.numeric(gsub("[^0-9.eE-]", "", getv("p-value (Khi-deux)"))))
    data.frame(
      Groupe = pg$group,
      n = as.integer(getv("Effectif valide (n)")),
      Khi2 = as.numeric(getv("Khi-deux")),
      ddl = as.integer(getv("Degrés de liberté")),
      p_value = round(pval, 5),
      Conclusion = if (!is.na(pval) && pval < 0.05)
        "Distribution significativement différente de H0" else "Compatible avec H0",
      stringsAsFactors = FALSE)
  }))

  # Table de contingence X x Y (utile pour lecture croisée)
  ct <- table(factor(x, levels = groups), y)
  ct_df <- as.data.frame.matrix(ct)
  ct_df <- cbind(Groupe = rownames(ct_df), ct_df); rownames(ct_df) <- NULL
  names(ct_df)[1] <- xname

  tables <- list("Synthèse par groupe (X)" = synth,
                 "Table croisée X x Y" = ct_df,
                 "Test global (toutes modalités)" = glob$tables[["Observé vs attendu"]])

  # Interprétation stratifiée
  n_sig <- sum(synth$p_value < 0.05, na.rm = TRUE)
  interp <- c(
    trf("Analyse stratifiée : distribution de « %s » testée dans chacune des %d modalités de « %s ».",
            yname, length(groups), xname),
    trf("%d groupe(s) sur %d présentent une distribution significativement différente des proportions attendues.",
            n_sig, length(groups)),
    glob$interpretation[[1]])

  # Graphique : distribution de Y par groupe de X (barres groupées, ggplot défaut)
  plot_strat <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    dd <- as.data.frame(ct); names(dd) <- c(".X", "Modalite", "Effectif")
    ggplot2::ggplot(dd, ggplot2::aes(.X, Effectif, fill = Modalite)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
      ggplot2::labs(title = trf("Distribution de %s selon %s", yname, xname),
                    x = xname, y = "Effectif", fill = yname) +
      ggplot2::theme_minimal(base_size = 12)
  }

  if (isTRUE(kw$ok)) {
    tables <- c(list("Groupes des modalités de X (Kruskal-Wallis, Dunn)" = kw$groupes,
                     "Test de Kruskal-Wallis" = kw$test),
                if (!is.null(kw$paires)) list("Comparaisons deux à deux (Dunn)" = kw$paires),
                tables)
    interp <- c(kw$interpretation, interp)
  } else {
    interp <- c(kw$motif, interp)
  }

  console <- c(trf("=== Test d'adéquation stratifié : %s selon %s ===", yname, xname), "",
               "Synthèse par groupe :",
               utils::capture.output(print(synth, row.names = FALSE)), "",
               "--- Test global ---", glob$console,
               if (isTRUE(kw$ok)) c("", kw$console))

  list(ok = TRUE,
       metrics = glob$metrics,   # métriques du test global (interprétées)
       tables = c(tables, glob$tables[setdiff(names(glob$tables), "Observé vs attendu")]),
       plotfns = c(if (isTRUE(kw$ok)) list("Groupes des modalités de X (Kruskal-Wallis)" = kw$plotfn),
                   list("Distribution de Y selon X" = plot_strat), glob$plotfns),
       interpretation = interp, console = console,
       notes = trf("Analyse stratifiée : %d groupes de %s.", length(groups), xname))
}

# Au-dela, ni les paires de modalites ni les tirages ne tiennent dans un clic.
HSTAT_Q_MODALITES_MAX <- 100L
# EMT empile les compositions une a une : son cout suit aussi le carre de n.
HSTAT_Q_EXACT_MAX <- 1e5
HSTAT_Q_EXACT_N_MAX <- 5000L
HSTAT_Q_PAIRES_MAX <- 1000L

# `modalites` : l'ensemble teste, quand l'echantillon peut ne pas toutes les porter.
hstat_q_gof_analysis <- function(x, var_name = "Variable",
                                 expected_props = NULL,
                                 method = c("chisq", "multinomial"),
                                 B = 10000, posthoc_adjust = "bonferroni",
                                 modalites = NULL) {
  method <- match.arg(method)
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  n <- length(x)
  if (n < 5) return(list(ok = FALSE, notes = "Trop peu d'observations (n < 5)."))
  tab <- table(if (is.null(modalites)) x else factor(x, levels = modalites))
  k <- length(tab)
  if (k < 2) return(list(ok = FALSE, notes = "Une seule modalité : rien à tester."))
  if (k > HSTAT_Q_MODALITES_MAX)
    return(list(ok = FALSE, notes = trf("%d modalités distinctes : trop pour un test d'ajustement. Choisissez une variable catégorielle.", k)))

  # Proportions attendues : equiprobables ou fournies (recyclees/normalisees)
  if (is.null(expected_props) || length(expected_props) == 0 || anyNA(expected_props)) {
    p0 <- rep(1 / k, k)
    p0_lab <- tr("équiprobables")
  } else {
    if (length(expected_props) != k)
      return(list(ok = FALSE, notes = trf(
        "Le nombre de proportions attendues (%d) doit égaler le nombre de modalités (%d : %s).",
        length(expected_props), k, paste(names(tab), collapse = ", "))))
    if (any(expected_props <= 0))
      return(list(ok = FALSE, notes = "Les proportions attendues doivent être strictement positives."))
    p0 <- expected_props / sum(expected_props)
    p0_lab <- tr("personnalisées")
  }

  obs <- as.integer(tab)
  exp_eff <- n * p0
  chi <- suppressWarnings(stats::chisq.test(obs, p = p0))
  chi2 <- unname(chi$statistic); ddl <- unname(chi$parameter); p_chi <- chi$p.value
  resid_p <- (obs - exp_eff) / sqrt(exp_eff)
  contrib <- 100 * resid_p^2 / chi2
  expected_ok <- all(exp_eff >= 5)
  cohen_w <- sqrt(chi2 / n)
  v_gof <- sqrt(chi2 / (n * (k - 1)))

  # p Monte-Carlo du khi-deux (utile si attendus < 5)
  # Tirages par modalite : chisq.test(simulate.p.value = TRUE) tire n x B individus,
  # soit 2 Go des 20 000 lignes.
  ss <- colSums((stats::rmultinom(B, n, p0) - exp_eff)^2 / exp_eff)
  p_mc <- (1 + sum(ss >= chi2 * (1 - 64 * .Machine$double.eps))) / (B + 1)

  # Test multinomial exact
  p_multi <- NA_real_; multi_meth <- NULL
  if (method == "multinomial") {
    if (requireNamespace("EMT", quietly = TRUE) && n <= HSTAT_Q_EXACT_N_MAX &&
        choose(n + k - 1, k - 1) <= HSTAT_Q_EXACT_MAX) {
      em <- tryCatch(EMT::multinomial.test(obs, prob = p0, useChisq = FALSE),
                     error = function(e) NULL)
      if (!is.null(em)) { p_multi <- em$p.value; multi_meth <- "EMT (énumération exacte)" }
    }
    if (is.na(p_multi)) {
      # Monte-Carlo par ordre de probabilité : P(dmultinom(X) <= dmultinom(obs))
      d_obs <- stats::dmultinom(obs, prob = p0)
      sims <- stats::rmultinom(B, size = n, prob = p0)
      d_sim <- apply(sims, 2, function(s) stats::dmultinom(s, prob = p0))
      p_multi <- (sum(d_sim <= d_obs + 1e-12) + 1) / (B + 1)
      multi_meth <- sprintf("Monte-Carlo (%d tirages)", B)
    }
  }
  p_final <- if (method == "multinomial") p_multi else p_chi

  # Métriques INTERPRÉTÉES
  metrics <- data.frame(
    Metrique = c("Effectif valide (n)", "Nombre de modalités (k)",
                 "Proportions attendues", "Khi-deux", "Degrés de liberté",
                 "p-value (Khi-deux)", "p-value (Khi-deux Monte-Carlo)",
                 if (method == "multinomial") "p-value (Multinomial exact)" else NULL,
                 "Conditions (attendus >= 5)", "w de Cohen (taille d'effet)",
                 "V de Cramér (ajustement)"),
    Valeur = c(n, k, p0_lab, round(chi2, 3), as.integer(ddl),
               hstat_p_txt(p_chi),
               if (is.na(p_mc)) tr("non calculé") else hstat_p_txt(p_mc),
               if (method == "multinomial") hstat_p_txt(p_multi) else NULL,
               if (expected_ok) "Respectées" else "Non respectées",
               round(cohen_w, 3), round(v_gof, 3)),
    Interpretation = c(
      "Observations valides (valeurs manquantes exclues).",
      trf("Modalités comparées : %s.", paste(names(tab), collapse = ", ")),
      if (identical(p0_lab, "équiprobables"))
        trf("H0 : chaque modalité a la même probabilité (1/%d = %.1f %%).", k, 100 / k)
      else trf("H0 : les proportions valent %s.", paste(sprintf("%.1f%%", 100 * p0), collapse = ", ")),
      "Écart global entre effectifs observés et effectifs attendus sous H0.",
      sprintf("k - 1 = %d.", as.integer(ddl)),
      if (!is.na(p_chi) && p_chi < 0.05)
        "p < 0,05 : la distribution observée s'écarte significativement des proportions attendues."
      else "p >= 0,05 : pas d'écart significatif aux proportions attendues.",
      "Version par simulation, fiable même si des effectifs attendus sont < 5.",
      if (method == "multinomial")
        trf("Test exact (%s) : recommandé pour les petits effectifs.", multi_meth) else NULL,
      if (expected_ok) "Tous les effectifs attendus >= 5 : le Khi-deux asymptotique est fiable."
      else "Effectifs attendus < 5 : se fier au Monte-Carlo ou au multinomial exact.",
      # LA NUANCE EST PORTEE PAR LA PHRASE ENTIERE, pas par un mot isole.
      tr(if (cohen_w < 0.1)
           "Taille d'effet : négligeable (repères : 0,1 petite ; 0,3 moyenne ; 0,5 grande)."
         else if (cohen_w < 0.3)
           "Taille d'effet : petite (repères : 0,1 petite ; 0,3 moyenne ; 0,5 grande)."
         else if (cohen_w < 0.5)
           "Taille d'effet : moyenne (repères : 0,1 petite ; 0,3 moyenne ; 0,5 grande)."
         else
           "Taille d'effet : grande (repères : 0,1 petite ; 0,3 moyenne ; 0,5 grande)."),
      "Ampleur de l'écart, normalisée entre 0 (conformité parfaite) et 1."),
    stringsAsFactors = FALSE)

  # Tables
  gof_df <- data.frame(
    Modalite = names(tab), Observe = obs,
    Attendu = round(exp_eff, 2), Prop_attendue_pct = round(100 * p0, 2),
    Residu_Pearson = round(resid_p, 3),
    Contribution_chi2_pct = round(contrib, 1),
    stringsAsFactors = FALSE)

  # POST-HOC : comparaisons par paires de modalités + lettres de groupes.
  posthoc_df <- NULL; groups_letters <- NULL
  if (k >= 2) {
    # Les deux effectifs, rapportes a leur somme et a leurs proportions attendues :
    # « modalite contre reste » compare des cases qui ne sont pas independantes.
    cb <- utils::combn(k, 2); i <- cb[1, ]; j <- cb[2, ]
    comps <- paste0(names(tab)[i], " vs ", names(tab)[j])
    s <- obs[i] + obs[j]; q <- p0[i] / (p0[i] + p0[j])
    chi2_v <- ifelse(s > 0, (obs[i] - s * q)^2 / (s * q * (1 - q)), NA_real_)
    p_raw <- stats::pchisq(chi2_v, 1, lower.tail = FALSE)
    adj_m <- if (posthoc_adjust %in% c("holm","hochberg","hommel","bonferroni","BH","BY","fdr","none"))
      posthoc_adjust else "bonferroni"
    p_adj <- stats::p.adjust(p_raw, method = adj_m)
    posthoc_df <- data.frame(
      Comparaison = comps, Khi2 = round(chi2_v, 4),
      p_brute = round(p_raw, 6), p_ajustee = round(p_adj, 6),
      Significatif = ifelse(!is.na(p_adj) & p_adj < 0.05, "OUI *", "non"),
      Ajustement = adj_m, stringsAsFactors = FALSE)
    # Lettres de groupes homogènes (multcompView si dispo)
    if (requireNamespace("multcompView", quietly = TRUE)) {
      pm <- matrix(1, k, k, dimnames = list(names(tab), names(tab))); z <- 1
      for (i in 1:(k - 1)) for (j in (i + 1):k) {
        pv <- p_adj[z]; if (is.na(pv)) pv <- 1
        pm[i, j] <- pm[j, i] <- pv; z <- z + 1
      }
      diag(pm) <- 1
      groups_letters <- tryCatch(
        multcompView::multcompLetters(pm, threshold = 0.05)$Letters,
        error = function(e) NULL)
    }
    if (!is.null(groups_letters)) {
      gof_df$Groupe <- groups_letters[match(names(tab), names(groups_letters))]
    }
  }

  # Interprétation globale
  worst <- names(tab)[which.max(abs(resid_p))]
  interp <- c(
    trf("Test %s des proportions %s de \"%s\" : p %s -- %s.",
            if (method == "multinomial") "multinomial exact" else tr("du Khi-deux d'ajustement"),
            p0_lab, var_name, hstat_p_egal(p_final),
            if (!is.na(p_final) && p_final < 0.05)
              tr("la répartition observée diffère significativement de la répartition attendue")
            else tr("la répartition observée est compatible avec la répartition attendue")),
    trf("La modalité qui s'écarte le plus de l'attendu est \"%s\" (résidu = %.2f ; %.0f %% du Khi-deux).",
            worst, resid_p[which.max(abs(resid_p))], contrib[which.max(abs(resid_p))]),
    trf(if (cohen_w < 0.1) "Taille d'effet w de Cohen = %.3f : écart négligeable."
        else if (cohen_w < 0.3) "Taille d'effet w de Cohen = %.3f : écart petit."
        else if (cohen_w < 0.5) "Taille d'effet w de Cohen = %.3f : écart moyen."
        else "Taille d'effet w de Cohen = %.3f : écart grand.", cohen_w),
    if (!expected_ok)
      "Attention : des effectifs attendus sont < 5 ; privilégier la p-value Monte-Carlo ou le test multinomial exact." else NULL)

  # Graphiques (échelles par défaut de ggplot)
  plot_obs_att <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    dd <- rbind(data.frame(Modalite = names(tab), Type = "Observé", Effectif = obs),
                data.frame(Modalite = names(tab), Type = "Attendu", Effectif = exp_eff))
    ggplot2::ggplot(dd, ggplot2::aes(Modalite, Effectif, fill = Type)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.75) +
      ggplot2::geom_text(ggplot2::aes(label = round(Effectif, 1)),
                         position = ggplot2::position_dodge(width = 0.8),
                         vjust = -0.3, size = 3.2) +
      ggplot2::labs(title = trf("Observé vs attendu -- %s", var_name),
                    x = NULL, y = "Effectif", fill = NULL) +
      ggplot2::theme_minimal(base_size = 12)
  }
  plot_contrib <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    dd <- data.frame(Modalite = names(tab), Contribution = contrib,
                     Sens = ifelse(resid_p >= 0, "Sur-représentée", "Sous-représentée"))
    ggplot2::ggplot(dd, ggplot2::aes(stats::reorder(Modalite, Contribution), Contribution, fill = Sens)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Contribution de chaque modalité au Khi-deux",
                    x = NULL, y = "Contribution (%)", fill = NULL) +
      ggplot2::theme_minimal(base_size = 12)
  }

  # Sortie console R
  console <- c(
    utils::capture.output(print(chi)),
    "", "Effectifs attendus :",
    utils::capture.output(print(stats::setNames(round(exp_eff, 4), names(tab)))),
    "", "Résidus de Pearson :",
    utils::capture.output(print(stats::setNames(round(resid_p, 4), names(tab)))),
    if (!is.na(p_mc)) c("", trf("Khi-deux Monte-Carlo (B = %d) : p-value = %s", B,
                                    hstat_p_txt(p_mc))) else NULL,
    if (method == "multinomial") c("",
      trf("Test multinomial exact -- %s", multi_meth),
      sprintf("p-value = %s", hstat_p_txt(p_multi)),
      trf("Hypothèse nulle : proportions %s", p0_lab)) else NULL)

  gof_tables <- list("Observé vs attendu" = gof_df)
  if (!is.null(posthoc_df))
    gof_tables[["Post-hoc : comparaisons par paires"]] <- posthoc_df

  # Graphique observé/attendu enrichi des lettres de groupes homogènes
  plot_groups <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE) || is.null(groups_letters)) return(NULL)
    dd <- data.frame(Modalite = names(tab), Observe = obs,
                     Groupe = groups_letters[match(names(tab), names(groups_letters))])
    ggplot2::ggplot(dd, ggplot2::aes(stats::reorder(Modalite, -Observe), Observe, fill = Modalite)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d\n(%s)", Observe, Groupe)),
                         vjust = -0.2, size = 3.6, fontface = "bold") +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.18))) +
      ggplot2::labs(title = trf("Groupes homogènes -- %s", var_name),
                    subtitle = "Modalités partageant une lettre : non significativement différentes",
                    x = NULL, y = "Effectif observé") +
      ggplot2::theme_minimal(base_size = 12)
  }
  gof_plotfns <- list("Observé vs attendu" = plot_obs_att,
                      "Contributions au Khi-deux" = plot_contrib)
  if (!is.null(groups_letters)) gof_plotfns[["Groupes homogènes"]] <- plot_groups

  # Note d'interprétation sur les groupes
  if (!is.null(groups_letters)) {
    n_grp <- length(unique(groups_letters))
    interp <- c(interp,
      trf("Post-hoc (%d comparaisons par paires, ajustement %s) : %d groupe(s) homogène(s) de modalités identifié(s). Les modalités partageant une lettre ne diffèrent pas significativement.",
              nrow(posthoc_df), posthoc_df$Ajustement[1], n_grp))
  }
  if (!is.null(posthoc_df)) {
    console <- c(console, "", "Post-hoc -- comparaisons par paires (khi-deux de la paire) :",
                 utils::capture.output(print(posthoc_df, row.names = FALSE)),
                 if (!is.null(groups_letters)) c("", "Lettres de groupes homogènes :",
                   utils::capture.output(print(groups_letters))) else NULL)
  }

  list(ok = TRUE, metrics = metrics,
       tables = gof_tables,
       plotfns = gof_plotfns,
       interpretation = interp, console = console,
       notes = trf("%d observations, %d modalités, proportions %s.", n, k, p0_lab))
}

# ANALYSE NOMINALE -- deux variables (table de contingence + association)
# `poids` : une colonne d'effectifs facultative.
# Table croisee avec ses totaux de ligne et de colonne. Les totaux se calculent
# sur les effectifs, jamais sur des pourcentages deja arrondis.
.hstat_q_marges <- function(tab, type = c("effectif", "ligne", "colonne", "total")) {
  type <- match.arg(type)
  m <- unclass(tab); m <- matrix(as.numeric(m), nrow(m), dimnames = list(rownames(tab), colnames(tab)))
  m <- cbind(m, rowSums(m)); m <- rbind(m, colSums(m))
  k <- nrow(m); p <- ncol(m)
  m <- switch(type, effectif = m,
              ligne   = round(100 * m / m[, p], 1),
              colonne = round(100 * sweep(m, 2, m[k, ], "/"), 1),
              total   = round(100 * m / m[k, p], 1))
  # Une modalite du fichier peut deja s'appeler « Total »
  nom <- if ("Total" %in% c(rownames(tab), colnames(tab))) tr("Total général") else "Total"
  out <- data.frame(Modalite = c(rownames(tab), nom), m, check.names = FALSE, stringsAsFactors = FALSE)
  names(out) <- c("Modalite", colnames(tab), nom); rownames(out) <- NULL
  attr(out, "hstat_total") <- nom
  out
}

hstat_q_nominal_bivariate <- function(x, y, xname = "X", yname = "Y",
                                      poids = NULL, poids_nom = NULL) {
  w <- if (is.null(poids)) rep(1, length(x)) else suppressWarnings(as.numeric(poids))
  if (length(w) != length(x))
    return(list(ok = FALSE, notes = tr("La colonne d'effectifs n'a pas la longueur des données.")))
  d <- data.frame(x = as.character(x), y = as.character(y), w = w, stringsAsFactors = FALSE)
  d <- d[!is.na(d$x) & !is.na(d$y) & nzchar(trimws(d$x)) & nzchar(trimws(d$y)), , drop = FALSE]
  notes_poids <- character(0)
  if (!is.null(poids)) {
    neg <- sum(is.finite(d$w) & d$w < 0)
    vide <- sum(!is.finite(d$w))
    d <- d[is.finite(d$w) & d$w >= 0, , drop = FALSE]
    notes_poids <- trf("Effectifs lus dans la colonne « %s » : chaque ligne compte pour sa valeur, pas pour un individu.",
                       poids_nom %||% "?")
    if (neg) notes_poids <- c(notes_poids, trf("%d ligne(s) d'effectif négatif écartée(s).", neg))
    if (vide) notes_poids <- c(notes_poids, trf("%d ligne(s) sans effectif lisible écartée(s).", vide))
  }
  if (sum(d$w) < 3) return(list(ok = FALSE, notes = "Trop peu de données appariées."))
  tab <- if (is.null(poids)) table(d$x, d$y) else {
    m <- tapply(d$w, list(d$x, d$y), sum)
    m[is.na(m)] <- 0
    # Une modalite d'effectif nul n'a pas d'effectif attendu : le khi-deux serait NaN
    as.table(m[rowSums(m) > 0, colSums(m) > 0, drop = FALSE])
  }
  if (nrow(tab) < 2 || ncol(tab) < 2)
    return(list(ok = FALSE, notes = "Chaque variable doit avoir au moins 2 modalités."))
  if (length(tab) > HSTAT_Q_MODALITES_MAX^2)
    return(list(ok = FALSE, notes = trf(
      "Trop de modalités à croiser (%d x %d) : choisissez des variables catégorielles.", nrow(tab), ncol(tab))))

  n <- sum(tab)
  # Khi-deux
  supp_warn <- FALSE
  chi <- tryCatch(suppressWarnings(stats::chisq.test(tab, correct = FALSE)),
                  error = function(e) NULL)
  expected_ok <- if (!is.null(chi)) all(chi$expected >= 5) else NA
  # Test exact de Fisher si petits effectifs et table pas trop grande
  # Un seul calcul, exact quand il aboutit : la metrique et la console le lisent
  fisher_print <- tryCatch(suppressWarnings(stats::fisher.test(tab)), error = function(e)
    tryCatch(suppressWarnings(stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)),
             error = function(e2) NULL))
  fisher_p <- if (!isTRUE(expected_ok) && length(tab) <= 25 && !is.null(fisher_print))
    fisher_print$p.value else NA_real_
  # Mesures d'association
  chi2 <- if (!is.null(chi)) unname(chi$statistic) else NA_real_
  ddl <- if (!is.null(chi)) unname(chi$parameter) else NA_real_
  pval <- if (!is.null(chi)) chi$p.value else NA_real_
  phi <- if (!is.na(chi2)) sqrt(chi2 / n) else NA_real_
  cramer_v <- if (!is.na(chi2)) sqrt(chi2 / (n * (min(nrow(tab), ncol(tab)) - 1))) else NA_real_
  # Coefficient de contingence de Pearson
  contingency <- if (!is.na(chi2)) sqrt(chi2 / (chi2 + n)) else NA_real_
  # IC 95 % du V de Cramer (khi-deux non central, methode Smithson)
  v_ci <- if (!is.na(chi2)) hstat_q_cramer_ci(chi2, ddl, n, min(nrow(tab), ncol(tab)))
          else c(NA_real_, NA_real_)

  # Presentation "console R" (khi-deux, attendus, residus, Fisher, V)
  chi_print <- tryCatch(suppressWarnings(stats::chisq.test(tab)),  # Yates auto en 2x2
                        error = function(e) NULL)
  console <- c(
    if (!is.null(chi_print)) utils::capture.output(print(chi_print)),
    "", "Effectifs théoriques (attendus) :",
    if (!is.null(chi_print)) utils::capture.output(print(round(chi_print$expected, 4))),
    "", "Résidus de Pearson (obs - att) / sqrt(att) :",
    if (!is.null(chi_print)) utils::capture.output(print(round(chi_print$residuals, 6))),
    "", "Résidus standardisés (ajustés) :",
    if (!is.null(chi_print)) utils::capture.output(print(round(chi_print$stdres, 4))),
    "",
    if (!is.null(fisher_print)) utils::capture.output(print(fisher_print)),
    "",
    "V de Cramér (IC 95 % par khi-deux non central) :",
    utils::capture.output(print(round(c("Cramer V" = cramer_v,
                                        "lwr.ci" = v_ci[1],
                                        "upr.ci" = v_ci[2]), 7))))

  # Tableaux
  tab_df      <- .hstat_q_marges(tab)
  prop_row_df <- .hstat_q_marges(tab, "ligne")
  prop_col_df <- .hstat_q_marges(tab, "colonne")
  prop_tot_df <- .hstat_q_marges(tab, "total")
  resid_df <- NULL
  if (!is.null(chi)) {
    rs <- round(chi$stdres, 2)
    resid_df <- as.data.frame.matrix(rs); resid_df <- cbind(Modalite = rownames(resid_df), resid_df)
    rownames(resid_df) <- NULL
  }

  metrics <- data.frame(
    Metrique = c("Effectif total", "Khi-deux", "Degrés de liberté", "p-value (Khi-deux)",
                 "Conditions de Cochran (>=5)", "p-value (Fisher exact)",
                 "Coefficient phi", "V de Cramér", "IC95% du V de Cramér",
                 "Coefficient de contingence"),
    Valeur = c(n, round(chi2, 3), ddl, hstat_p_txt(pval),
               if (isTRUE(expected_ok)) "Respectées" else "Non respectées",
               if (is.na(fisher_p)) tr("non calculé") else hstat_p_txt(fisher_p),
               round(phi, 3), round(cramer_v, 3),
               if (anyNA(v_ci)) tr("non calculé") else sprintf("[%.3f ; %.3f]", v_ci[1], v_ci[2]),
               round(contingency, 3)),
    Interpretation = c(
      trf("%d observations appariées (paires complètes X, Y).", n),
      "Mesure l'écart global entre effectifs observés et attendus sous indépendance.",
      trf("(lignes-1) x (colonnes-1) = %d.", as.integer(ddl)),
      if (!is.na(pval) && pval < 0.05)
        "p < 0,05 : on rejette l'indépendance, les deux variables sont associées."
      else "p >= 0,05 : pas de preuve d'association au seuil de 5 %.",
      if (isTRUE(expected_ok)) "Tous les effectifs attendus >= 5 : le Khi-deux est fiable."
      else "Effectifs attendus < 5 : préférer le test exact de Fisher ci-dessous.",
      if (is.na(fisher_p)) "Non calculé (table trop grande)."
      else if (fisher_p < 0.05) "Test exact : association significative (recommandé si petits effectifs)."
      else "Test exact : pas d'association significative.",
      "Force de l'association pour un tableau 2x2 (équivaut au r de Pearson).",
      trf("Force de l'association : %s (0,1 faible ; 0,2 modérée ; 0,4 forte).",
              if (is.na(cramer_v)) tr("indéterminée") else if (cramer_v < 0.1) tr("négligeable")
              else if (cramer_v < 0.2) tr("faible") else if (cramer_v < 0.4) tr("modérée")
              else if (cramer_v < 0.6) tr("relativement forte") else tr("forte")),
      "Si l'IC exclut ~0, l'association est robuste ; s'il est large, l'estimation est incertaine.",
      "Variante normalisée entre 0 et ~0,71 (2x2) ; plus il est proche de 1, plus l'association est forte."),
    stringsAsFactors = FALSE)

  # Interpretation de la force d'association (V de Cramer) Ces qualificatifs
  # partent en ARGUMENTS de `trf()`, qui ne traduit jamais ses arguments de
  # lui-meme -- c'est ce qui protege les valeurs de l'utilisateur.
  force <- tr(if (is.na(cramer_v)) "indéterminée" else if (cramer_v < 0.1) "négligeable" else
    if (cramer_v < 0.2) "faible" else if (cramer_v < 0.4) "modérée" else
    if (cramer_v < 0.6) "relativement forte" else "forte")
  sig <- tr(if (!is.na(pval) && pval < 0.05) "significative" else "non significative")
  interp <- c(
    trf("Association %s entre %s et %s (Khi-deux = %.2f, ddl = %d, p %s).",
            sig, xname, yname, chi2, as.integer(ddl), hstat_p_egal(pval)),
    trf("Force de l'association (V de Cramér = %.3f) : %s.", cramer_v, force),
    if (!isTRUE(expected_ok))
      "Certains effectifs théoriques sont < 5 : le test exact de Fisher est plus fiable ici." else
      "Les conditions d'application du Khi-deux sont respectées.",
    "Les résidus standardisés > 2 (ou < -2) signalent les cases qui s'écartent le plus de l'indépendance.")

  plot_grouped <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    # Noms de colonnes internes fixes (.Xvar/.Yvar) : evite l'erreur
    # "duplicate columns" quand les deux variables croisées portent le même nom.
    dd <- as.data.frame(tab); names(dd) <- c(".Xvar", ".Yvar", "Effectif")
    ggplot2::ggplot(dd, ggplot2::aes(x = .data[[".Xvar"]], y = Effectif, fill = .data[[".Yvar"]])) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
      ggplot2::geom_text(ggplot2::aes(label = Effectif),
                         position = ggplot2::position_dodge(width = 0.85),
                         vjust = -0.3, size = 3.2) +
      ggplot2::labs(title = trf("Effectifs croisés : %s x %s", xname, yname),
                    x = xname, y = "Effectif", fill = yname) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }
  plot_mosaic <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    dd <- as.data.frame(tab); names(dd) <- c(".Xvar", ".Yvar", "Effectif")
    ggplot2::ggplot(dd, ggplot2::aes(x = .data[[".Xvar"]], y = Effectif, fill = .data[[".Yvar"]])) +
      ggplot2::geom_col(position = "fill") +
      ggplot2::scale_y_continuous(labels = function(z) paste0(z*100, "%")) +
      ggplot2::labs(title = trf("Profils de %s selon %s", yname, xname),
                    x = xname, y = "Proportion", fill = yname) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }
  # Graphique des PROPORTIONS : profils ligne en barres groupées (% par modalité de X)
  plot_prop <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    pr <- prop.table(tab, 1) * 100     # profils ligne (chaque ligne = 100 %)
    dd <- as.data.frame(pr); names(dd) <- c(".Xvar", ".Yvar", "Pourcentage")
    ggplot2::ggplot(dd, ggplot2::aes(x = .data[[".Xvar"]], y = Pourcentage, fill = .data[[".Yvar"]])) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", Pourcentage)),
                         position = ggplot2::position_dodge(width = 0.85),
                         vjust = -0.3, size = 3) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
      ggplot2::labs(title = trf("Proportions de %s selon %s", yname, xname),
                    subtitle = "Profils ligne : chaque modalité de X totalise 100 %",
                    x = xname, y = "Pourcentage (%)", fill = yname) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }
  plot_heat <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE) || is.null(chi)) return(NULL)
    rs <- chi$stdres
    dd <- as.data.frame(as.table(rs)); names(dd) <- c(".Xvar", ".Yvar", "Residu")
    ggplot2::ggplot(dd, ggplot2::aes(x = .data[[".Yvar"]], y = .data[[".Xvar"]], fill = Residu)) +
      ggplot2::geom_tile(color = "white") +
      ggplot2::geom_text(ggplot2::aes(label = round(Residu, 1)), size = 3.2) +
      ggplot2::scale_fill_gradient2(low = "#2980b9", mid = "white", high = "#c0392b", midpoint = 0) +
      ggplot2::labs(title = "Résidus standardisés (écart à l'indépendance)",
                    x = yname, y = xname, fill = "Résidu") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }

  # Tableau des seuils d'interprétation du V de Cramér
  seuils_cramer <- data.frame(
    Intervalle = c("V < 0,10", "0,10 <= V < 0,20", "0,20 <= V < 0,40",
                   "0,40 <= V < 0,60", "V >= 0,60"),
    Interpretation = c("Association négligeable", "Association faible",
                       "Association modérée", "Association relativement forte",
                       "Association forte"),
    stringsAsFactors = FALSE)

  expected_df <- NULL
  if (!is.null(chi)) {
    ex <- round(chi$expected, 2)
    expected_df <- as.data.frame.matrix(ex)
    expected_df <- cbind(Modalite = rownames(as.data.frame.matrix(ex)), expected_df)
    rownames(expected_df) <- NULL
  }
  tables <- list("Table de contingence" = tab_df,
                 "Profils ligne (%)" = prop_row_df,
                 "Profils colonne (%)" = prop_col_df,
                 "Pourcentages du total (%)" = prop_tot_df,
                 "Seuils du V de Cramér" = seuils_cramer)
  if (!is.null(expected_df)) tables[["Effectifs théoriques (attendus)"]] <- expected_df
  if (!is.null(resid_df)) tables[["Résidus standardisés"]] <- resid_df

  list(ok = TRUE, metrics = metrics, tables = tables,
       plotfns = list("Barres groupées (effectifs)" = plot_grouped,
                      "Proportions (% par groupe)" = plot_prop,
                      "Barres empilées (profils)" = plot_mosaic,
                      "Carte des résidus" = plot_heat),
       interpretation = interp,
       console = console,
       notes = paste(c(trf("%d observations appariées analysées.", n), notes_poids), collapse = " "))
}

# CHOIX MULTIPLES -- format binaire (plusieurs colonnes 0/1) ou separe ("A;B")
hstat_q_multiple_choice <- function(df, cols = NULL, sep_col = NULL,
                                     sep = "[;,/|]", var_name = "Choix multiples") {
  # Construit une matrice binaire reponses x options
  if (!is.null(sep_col)) {
    vals <- as.character(df[[sep_col]])
    vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
    split_list <- strsplit(vals, sep)
    split_list <- lapply(split_list, function(z) trimws(z[nzchar(trimws(z))]))
    options <- sort(unique(unlist(split_list)))
    bin <- matrix(as.integer(unlist(lapply(split_list, function(z) options %in% z))),
                  ncol = length(options), byrow = TRUE)
    colnames(bin) <- options
    n_resp <- nrow(bin)
  } else if (!is.null(cols)) {
    sub <- df[, cols, drop = FALSE]
    bin <- do.call(cbind, lapply(sub, function(z) {
      if (is.numeric(z)) as.integer(z > 0)
      else as.integer(!is.na(z) & nzchar(trimws(as.character(z))) &
                        !tolower(trimws(as.character(z))) %in% c("non","no","0","false","faux"))
    }))
    colnames(bin) <- cols
    keep <- rowSums(!is.na(bin)) > 0
    bin <- bin[keep, , drop = FALSE]
    n_resp <- nrow(bin)
  } else {
    return(list(ok = FALSE, notes = "Indiquez soit des colonnes binaires, soit une colonne à valeurs séparées."))
  }
  if (n_resp == 0 || ncol(bin) == 0)
    return(list(ok = FALSE, notes = "Aucune réponse exploitable."))

  counts <- colSums(bin, na.rm = TRUE)
  ord <- order(counts, decreasing = TRUE)
  counts <- counts[ord]
  freq_df <- data.frame(
    Option = names(counts),
    Effectif = as.integer(counts),
    Pct_repondants = round(100 * as.integer(counts) / n_resp, 1),     # % de repondants ayant choisi
    Pct_reponses = round(100 * as.integer(counts) / sum(counts), 1),
    stringsAsFactors = FALSE)

  mean_choices <- round(mean(rowSums(bin, na.rm = TRUE)), 2)
  metrics <- data.frame(
    Metrique = c("Répondants", "Nombre d'options", "Citations totales",
                 "Choix moyen par répondant", "Option la plus citée"),
    Valeur = c(n_resp, ncol(bin), sum(counts), mean_choices, names(counts)[1]),
    stringsAsFactors = FALSE)

  interp <- c(
    trf("L'option la plus citée est \"%s\" (%.1f %% des répondants).", names(counts)[1], freq_df$Pct_repondants[1]),
    trf("En moyenne, chaque répondant a coché %.2f options.", mean_choices),
    "Le %% répondants peut dépasser 100 %% au total car chacun peut choisir plusieurs options.")

  plot_bar <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- freq_df; d$Option <- factor(d$Option, levels = rev(d$Option))
    ggplot2::ggplot(d, ggplot2::aes(x = Option, y = Pct_repondants, fill = Option)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d (%.1f%%)", Effectif, Pct_repondants)), hjust = -0.1, size = 3.3) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.2))) +
      ggplot2::labs(title = paste0("Choix multiples -- ", var_name),
                    subtitle = "% de répondants ayant choisi chaque option",
                    x = NULL, y = "% répondants") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }
  # Co-occurrences entre options
  # Une case vide n'est pas une citation : laissee a NA, elle viderait sa ligne.
  cite <- bin; cite[is.na(cite)] <- 0L
  cooc <- t(cite) %*% cite
  cooc_df <- as.data.frame.matrix(cooc); cooc_df <- cbind(Option = rownames(cooc_df), cooc_df)
  rownames(cooc_df) <- NULL
  plot_cooc <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    cc <- cooc; diag(cc) <- NA
    dd <- as.data.frame(as.table(cc)); names(dd) <- c("Option", "Option.bis", "Cooccurrence")
    ggplot2::ggplot(dd, ggplot2::aes(Option, Option.bis, fill = Cooccurrence)) +
      ggplot2::geom_tile(color = "white") +
      ggplot2::geom_text(ggplot2::aes(label = Cooccurrence), size = 3, color = "grey70") +
      ggplot2::labs(title = "Co-occurrences entre options", x = NULL, y = NULL) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("Fréquences des options" = freq_df, "Matrice de co-occurrence" = cooc_df),
       plotfns = list("Barres (% répondants)" = plot_bar, "Co-occurrences" = plot_cooc),
       interpretation = interp,
       notes = trf("%d répondants, format %s.", n_resp,
                       if (!is.null(sep_col)) tr("valeurs séparées") else "colonnes binaires"))
}

# ANALYSE ORDINALE -- une variable (echelle de Likert / notation)
# Convertit une variable ordinale (facteur ordonne ou texte d'echelle) en rangs
# numeriques selon l'ordre canonique detecte, puis calcule les statistiques.
hstat_q_ordinal_univariate <- function(x, var_name = "Variable", levels_order = NULL) {
  if (is.null(levels_order)) {
    if (is.ordered(x)) levels_order <- levels(x)
    else if (is.numeric(x)) levels_order <- sort(unique(stats::na.omit(x)))
    else levels_order <- hstat_q_ordinal_levels(x)
  }
  levels_order <- unique(trimws(as.character(levels_order)))
  xc <- trimws(as.character(x))
  xf <- factor(xc, levels = levels_order, ordered = TRUE)
  xv <- xf[!is.na(xf)]
  hors <- sum(!is.na(xc) & nzchar(xc) & is.na(xf))
  n_valid <- length(xv)
  if (n_valid == 0) return(list(ok = FALSE, notes = "Aucune donnée ordinale valide."))
  ranks <- as.integer(xv)              # 1..k selon l'ordre
  k <- length(levels_order)

  # Statistiques de position (sur les rangs)
  # La mediane est une modalite : entre deux niveaux (effectif pair), le plus bas.
  med <- as.integer(stats::quantile(ranks, 0.5, type = 1, names = FALSE))
  q1 <- stats::quantile(ranks, 0.25, type = 1); q3 <- stats::quantile(ranks, 0.75, type = 1)
  mode_idx <- which.max(table(ranks)); mode_lab <- levels_order[as.integer(names(mode_idx))]
  med_lab <- levels_order[med]
  mean_score <- mean(ranks)

  freq <- table(factor(ranks, levels = seq_len(k)))
  freq_df <- data.frame(
    Niveau = seq_len(k),
    Modalite = as.character(levels_order),
    Effectif = as.integer(freq),
    Pourcentage = round(100 * as.integer(freq) / n_valid, 2),
    Pct_cumule = round(cumsum(100 * as.integer(freq) / n_valid), 2),
    stringsAsFactors = FALSE)

  # Dispersion ordinale
  iqr <- q3 - q1
  # Coefficient de variation ordinale / consensus (mesure de Tastle-Wierman approximee
  # par 1 - dispersion normalisee)
  p <- as.integer(freq) / n_valid
  d_levels <- abs(outer(seq_len(k), seq_len(k), "-"))
  dispersion <- if (k < 2) 0 else sum(outer(p, p) * d_levels) / (k - 1)  # 0 (consensus) a 1 (polarise)
  consensus <- 1 - dispersion

  metrics <- data.frame(
    Metrique = c("Effectif valide", "Nombre de niveaux", "Médiane", "1er quartile (Q1)",
                 "3e quartile (Q3)", "Écart interquartile", "Mode", "Score moyen (rang)",
                 "Dispersion ordinale", "Consensus"),
    Valeur = c(n_valid, k, sprintf("%s (niv. %d)", med_lab, med),
               as.integer(q1), as.integer(q3), as.integer(iqr),
               mode_lab, round(mean_score, 2),
               round(dispersion, 3), round(consensus, 3)),
    stringsAsFactors = FALSE)

  pct_top <- round(100 * sum(ranks >= ceiling((k+1)/2 + 0.5)) / n_valid, 1)
  interp <- c(
    trf("La réponse médiane est \"%s\" (niveau %d sur %d).", med_lab, med, k),
    trf("La moitie centrale des réponses se situe entre \"%s\" et \"%s\".",
            levels_order[as.integer(q1)], levels_order[as.integer(q3)]),
    if (consensus > 0.7) "Fort consensus entre les répondants (réponses peu dispersées)."
    else if (consensus < 0.45) "Réponses polarisées / dispersées : faible consensus."
    else "Consensus modéré entre les répondants.",
    trf("Score moyen = %.2f sur une échelle de 1 à %d.", mean_score, k))

  # Graphiques
  plot_bar <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- freq_df; d$Modalite <- factor(d$Modalite, levels = levels_order)
    ggplot2::ggplot(d, ggplot2::aes(x = Modalite, y = Effectif, fill = Modalite)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d\n%.1f%%", Effectif, Pourcentage)), vjust = -0.2, size = 3.1) +
      ggplot2::scale_fill_brewer(palette = "RdYlGn") +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
      ggplot2::labs(title = paste0("Distribution ordinale -- ", var_name), x = NULL, y = "Effectif") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1))
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("Distribution ordinale" = freq_df),
       plotfns = list("Barres ordonnées" = plot_bar),
       interpretation = interp,
       notes = paste(c(trf("Ordre des niveaux : %s.", paste(levels_order, collapse = " < ")),
                       if (hors) trf("%d réponse(s) absente(s) de l'ordre déclaré ont été écartée(s).", hors)),
                     collapse = " "),
       ranks = ranks, levels_order = levels_order)
}

# ANALYSE ORDINALE -- echelle de Likert multi-items (questionnaire)
# items_df : data.frame ou chaque colonne est un item de la meme echelle.
hstat_q_likert_scale <- function(items_df, levels_order = NULL, scale_name = NULL) {
  if (is.null(scale_name)) scale_name <- "Échelle"
  items_df <- as.data.frame(items_df)
  # Une seule echelle pour tous les items : un niveau jamais coche dans l'un d'eux
  # decalerait sinon ses rangs.
  items_txt <- lapply(items_df, function(z) trimws(as.character(z)))
  lo <- unique(trimws(as.character(levels_order %||%
    hstat_q_ordinal_levels(unlist(items_txt, use.names = FALSE)))))
  lo <- lo[nzchar(lo)]
  to_rank <- function(col) match(col, lo)
  M <- sapply(items_txt, to_rank)
  M <- as.matrix(M)
  keep <- rowSums(is.na(M)) == 0
  Mc <- M[keep, , drop = FALSE]
  n_resp <- nrow(Mc); n_items <- ncol(Mc)
  if (n_resp < 3 || n_items < 2)
    return(list(ok = FALSE, notes = "Au moins 2 items et 3 répondants complets requis."))

  # Alpha de Cronbach (psych si dispo, sinon formule base)
  alpha_val <- NA_real_
  item_stats <- NULL
  if (requireNamespace("psych", quietly = TRUE)) {
    a <- tryCatch(suppressWarnings(psych::alpha(Mc, warnings = FALSE, check.keys = FALSE)),
                  error = function(e) NULL)
    if (!is.null(a)) {
      alpha_val <- unname(a$total$raw_alpha)
      item_stats <- data.frame(
        Item = colnames(Mc),
        Moyenne = round(a$item.stats$mean, 2),
        Correlation_item_total = round(a$item.stats$r.drop, 3),
        Alpha_si_retire = round(a$alpha.drop$raw_alpha, 3),
        stringsAsFactors = FALSE)
    }
  }
  if (is.na(alpha_val)) {
    # formule de Cronbach en base R
    k <- n_items
    var_items <- apply(Mc, 2, stats::var)
    var_total <- stats::var(rowSums(Mc))
    alpha_val <- (k / (k - 1)) * (1 - sum(var_items) / var_total)
    item_stats <- data.frame(Item = colnames(Mc),
                             Moyenne = round(colMeans(Mc), 2),
                             stringsAsFactors = FALSE)
  }

  scores <- rowSums(Mc)
  metrics <- data.frame(
    Metrique = c("Répondants complets", "Nombre d'items", "Alpha de Cronbach",
                 "Score total moyen", "Écart-type du score", "Score min", "Score max"),
    Valeur = c(n_resp, n_items, round(alpha_val, 3),
               round(mean(scores), 2), round(stats::sd(scores), 2),
               min(scores), max(scores)),
    stringsAsFactors = FALSE)

  fiab <- if (is.na(alpha_val)) "indéterminée" else if (alpha_val >= 0.9) "excellente" else
    if (alpha_val >= 0.8) "bonne" else if (alpha_val >= 0.7) "acceptable" else
    if (alpha_val >= 0.6) "discutable" else "insuffisante"
  interp <- c(
    trf("Cohérence interne de l'échelle (alpha de Cronbach = %.3f) : %s.", alpha_val, fiab),
    if (is.na(alpha_val))
      "L'alpha n'est pas défini : les scores ne varient pas d'un répondant à l'autre."
    else if (alpha_val < 0.7)
      "Examinez la colonne \"Alpha si retiré\" : un item dont le retrait augmente nettement l'alpha peut être problématique." else
      "L'échelle peut être considérée comme mesurant un construit cohérent.",
    trf("Le score total moyen est de %.1f (somme de %d items).", mean(scores), n_items))

  # Graphique de Likert empile par item
  plot_likert <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    long <- do.call(rbind, lapply(seq_len(ncol(Mc)), function(j) {
      tb <- table(factor(Mc[, j], levels = seq_along(lo)))
      data.frame(Item = colnames(Mc)[j], Niveau = factor(lo, levels = lo),
                 Pct = 100 * as.integer(tb) / sum(tb), stringsAsFactors = FALSE)
    }))
    ggplot2::ggplot(long, ggplot2::aes(x = Item, y = Pct, fill = Niveau)) +
      ggplot2::geom_col() +
      ggplot2::scale_fill_brewer(palette = "RdYlGn") +
      ggplot2::coord_flip() +
      ggplot2::labs(title = trf("Profil de l'échelle -- %s", scale_name),
                    x = NULL, y = "Pourcentage", fill = "Niveau") +
      ggplot2::theme_minimal(base_size = 12)
  }
  plot_score <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    ggplot2::ggplot(data.frame(Score = scores), ggplot2::aes(Score)) +
      ggplot2::geom_histogram(bins = min(20, length(unique(scores))), fill = "#2980b9", color = "white") +
      ggplot2::labs(title = "Distribution des scores totaux", x = "Score total", y = "Effectif") +
      ggplot2::theme_minimal(base_size = 12)
  }

  tables <- list("Statistiques par item" = item_stats)
  list(ok = TRUE, metrics = metrics, tables = tables,
       plotfns = list("Profil Likert (empilé)" = plot_likert, "Scores totaux" = plot_score),
       interpretation = interp,
       notes = trf("%d répondants complets sur %d.", n_resp, nrow(M)))
}

# ANALYSE ORDINALE -- comparaisons de groupes & correlations
# Compare une variable ordinale (rangs) entre groupes ou la correle a une
# autre.
hstat_q_ordinal_compare <- function(ordinal_x, group_or_y, levels_order = NULL,
                                    xname = "Ordinale", gname = "Groupe",
                                    second_ordinal = FALSE, levels_order_y = NULL) {
  # L'ordre lu et les reponses qu'il ne porte pas se disent sous l'analyse
  avis <- character(0)
  to_rank <- function(v, lo) {
    # Un code numerique se lit par sa valeur, sauf ordre declare autre que celui des
    # nombres (echelle inversee, code « 9 = sans avis » retire).
    if (is.numeric(v)) {
      nat <- as.character(sort(unique(v)))
      dec <- unique(trimws(as.character(lo)))
      if (!length(dec) || identical(dec[dec %in% nat], nat)) return(as.numeric(v))
    }
    v <- trimws(as.character(v))
    lo <- unique(trimws(as.character(lo %||% hstat_q_ordinal_levels(v))))
    lo <- lo[nzchar(lo)]
    r <- match(v, lo)
    hors <- sum(!is.na(v) & nzchar(v) & is.na(r))
    avis <<- c(avis, trf("Ordre des niveaux : %s.", paste(lo, collapse = " < ")),
               if (hors) trf("%d réponse(s) absente(s) de l'ordre déclaré ont été écartée(s).", hors))
    r
  }
  rx <- to_rank(ordinal_x, levels_order)

  if (second_ordinal) {
    # Correlation ordinale entre deux variables
    ry <- to_rank(group_or_y, levels_order_y)
    ok_idx <- !is.na(rx) & !is.na(ry)
    rx <- rx[ok_idx]; ry <- ry[ok_idx]
    if (length(rx) < 4) return(list(ok = FALSE, notes = "Trop peu de paires."))
    sp <- suppressWarnings(stats::cor.test(rx, ry, method = "spearman"))
    kd <- suppressWarnings(hstat_kendall_test(rx, ry))
    metrics <- data.frame(
      Metrique = c("Paires valides", "Rhô de Spearman", "p-value (Spearman)",
                   "Tau de Kendall", "p-value (Kendall)"),
      Valeur = c(length(rx), round(unname(sp$estimate), 3), hstat_p_txt(sp$p.value),
                 round(unname(kd$estimate), 3), hstat_p_txt(kd$p.value)),
      stringsAsFactors = FALSE)
    if (!isTRUE(is.finite(sp$estimate)))
      return(list(ok = FALSE, notes = "Corrélation non calculable : l'une des deux variables ne prend qu'une seule valeur sur les paires complètes."))
    rho <- unname(sp$estimate); pval_sp <- sp$p.value; tau <- unname(kd$estimate)
    force <- tr(if (abs(rho) < 0.2) "très faible" else if (abs(rho) < 0.4) "faible" else
      if (abs(rho) < 0.6) "modérée" else if (abs(rho) < 0.8) "forte" else "très forte")
    sens <- tr(if (rho > 0) "positive (croissante)" else "négative (décroissante)")
    signif_sp <- !is.na(pval_sp) && pval_sp < 0.05
    # Interprétation de la p-value (seuils usuels)
    pval_interp <- if (is.na(pval_sp)) tr("p-value non calculable.")
      else if (pval_sp < 0.001) trf("p %s : association très hautement significative.", hstat_p_egal(pval_sp, 0.001))
      else if (pval_sp < 0.01)  trf("p %s : association hautement significative.", hstat_p_egal(pval_sp, 0.01))
      else if (pval_sp < 0.05)  trf("p %s : association significative.", hstat_p_egal(pval_sp))
      else if (pval_sp < 0.10)  trf("p %s : tendance non significative au seuil de 5 %% (marginale).", hstat_p_egal(pval_sp))
      else trf("p %s : association non significative.", hstat_p_egal(pval_sp))
    r2 <- round(100 * rho^2, 1)
    interp <- if (signif_sp) c(
      # Cas SIGNIFICATIF
      trf("Corrélation ordinale SIGNIFICATIVE entre « %s » et « %s » : rhô de Spearman = %.3f (%s, %s).",
              xname, gname, rho, force, sens),
      pval_interp,
      trf("On rejette l'hypothèse d'indépendance : lorsque « %s » augmente, « %s » tend à %s.",
              xname, gname, if (rho > 0) "augmenter" else "diminuer"),
      trf("Le rho² suggère qu'environ %.1f %% de la variation des rangs est partagée entre les deux variables.", r2),
      trf("Le tau de Kendall (%.3f, p %s) confirme la concordance des rangs ; il est plus robuste pour de petits échantillons.",
              tau, hstat_p_egal(kd$p.value)))
    else c(
      # Cas NON SIGNIFICATIF
      trf("Corrélation ordinale NON significative entre « %s » et « %s » : rhô de Spearman = %.3f (%s, %s).",
              xname, gname, rho, force, sens),
      pval_interp,
      trf("On ne peut pas conclure à une association monotone entre « %s » et « %s » : la relation observée (rhô = %.3f) est compatible avec le hasard.",
              xname, gname, rho),
      "Absence de significativité ne signifie pas absence de lien : un échantillon plus grand ou une relation non monotone pourraient changer la conclusion.",
      trf("Le tau de Kendall (%.3f, p %s) va dans le même sens.", tau, hstat_p_egal(kd$p.value)))
    console <- c(utils::capture.output(print(sp)), "",
                 utils::capture.output(print(kd)))
    plot_fn <- function() {
      if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
      ggplot2::ggplot(data.frame(x = rx, y = ry), ggplot2::aes(x, y)) +
        ggplot2::geom_jitter(data = function(d) hstat_sample_rows(d, notify = FALSE),
                             width = 0.15, height = 0.15, alpha = 0.5, color = "#2980b9") +
        ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#c0392b") +
        ggplot2::labs(title = trf("Relation ordinale : %s vs %s", xname, gname),
                      x = xname, y = gname) +
        ggplot2::theme_minimal(base_size = 12)
    }
    return(list(ok = TRUE, metrics = metrics, tables = list(),
                plotfns = list("Nuage de points (rangs)" = plot_fn),
                interpretation = interp, console = console,
                notes = paste(c(trf("%d paires analysées.", length(rx)), avis), collapse = " ")))
  }

  # Comparaison entre groupes
  g <- as.factor(as.character(group_or_y))
  ok_idx <- !is.na(rx) & !is.na(g)
  rx <- rx[ok_idx]; g <- droplevels(g[ok_idx])
  ng <- nlevels(g)
  if (ng < 2) return(list(ok = FALSE, notes = "Au moins 2 groupes requis."))

  med_by <- tapply(rx, g, stats::median)
  summary_df <- data.frame(
    Groupe = levels(g),
    Effectif = as.integer(table(g)),
    Mediane_rang = round(as.numeric(med_by), 2),
    Rang_moyen = round(as.numeric(tapply(rank(rx), g, mean)), 1),
    stringsAsFactors = FALSE)

  if (ng == 2) {
    w <- suppressWarnings(stats::wilcox.test(rx ~ g))
    test_name <- "Mann-Whitney (Wilcoxon)"
    stat_val <- unname(w$statistic); pval <- w$p.value
    console <- utils::capture.output(print(w))
  } else {
    kw <- suppressWarnings(stats::kruskal.test(rx ~ g))
    test_name <- "Kruskal-Wallis"
    stat_val <- unname(kw$statistic); pval <- kw$p.value
    console <- utils::capture.output(print(kw))
  }

  # Test de la MÉDIANE (Mood) : les groupes ont-ils la même médiane ?
  med_global <- stats::median(rx)
  above <- rx > med_global
  med_tab <- table(factor(ifelse(above, "> médiane", "<= médiane"),
                          levels = c("> médiane", "<= médiane")), g)
  mood <- tryCatch(suppressWarnings(stats::chisq.test(med_tab)), error = function(e) NULL)
  mood_p <- if (is.null(mood)) NA_real_ else mood$p.value
  console <- c(console, "", "Test de la médiane (Mood) :",
               if (!is.null(mood)) utils::capture.output(print(mood)) else "non calculable")
  metrics <- data.frame(
    Metrique = c("Test utilisé (rangs)", "Statistique", "p-value",
                 "Test de la médiane (Mood)", "p-value (médiane)",
                 "Médiane globale (rang)", "Nombre de groupes", "Effectif total"),
    Valeur = c(test_name, round(stat_val, 3), hstat_p_txt(pval),
               "Khi-deux d'homogénéité des médianes",
               if (is.na(mood_p)) tr("non calculé") else hstat_p_txt(mood_p),
               round(med_global, 2), ng, length(rx)),
    Interpretation = c(
      "Compare les rangs (positions) entre groupes -- adapté aux données ordinales.",
      "Plus la statistique est grande, plus les groupes diffèrent.",
      if (!is.na(pval) && pval < 0.05)
        "p < 0,05 : au moins un groupe diffère significativement (rangs)."
      else "p >= 0,05 : pas de différence significative des rangs.",
      "Compare la proportion d'observations au-dessus de la médiane globale.",
      if (!is.na(mood_p) && mood_p < 0.05)
        "p < 0,05 : les médianes des groupes diffèrent significativement."
      else "p >= 0,05 : médianes compatibles entre groupes.",
      "Valeur de référence pour le test de la médiane.",
      trf("%d groupes comparés.", ng),
      trf("%d observations valides.", length(rx))),
    stringsAsFactors = FALSE)
  sig <- if (!is.na(pval) && pval < 0.05) "significative" else "non significative"
  pval_txt <- if (is.na(pval)) "non calculable"
    else if (pval < 0.001) trf("p %s : différence très hautement significative.", hstat_p_egal(pval, 0.001))
    else if (pval < 0.01)  trf("p %s : différence hautement significative.", hstat_p_egal(pval, 0.01))
    else if (pval < 0.05)  trf("p %s : différence significative.", hstat_p_egal(pval))
    else trf("p %s : différence non significative.", hstat_p_egal(pval))
  # Groupe aux rangs les plus élevés / faibles
  hi_g <- summary_df$Groupe[which.max(summary_df$Rang_moyen)]
  lo_g <- summary_df$Groupe[which.min(summary_df$Rang_moyen)]
  interp <- c(
    trf("Différence %s de « %s » entre les %d groupes de « %s » (%s).",
            sig, xname, ng, gname, test_name),
    pval_txt,
    if (!is.na(pval) && pval < 0.05)
      trf("Le groupe « %s » présente les rangs les plus élevés, « %s » les plus faibles.", hi_g, lo_g)
    else "Les rangs médians et moyens sont proches d'un groupe à l'autre.",
    trf("Test de la médiane (Mood) : %s",
            if (is.na(mood_p)) tr("non calculé.")
            else if (mood_p < 0.05) tr("les médianes diffèrent aussi significativement.") else tr("les médianes ne diffèrent pas significativement.")),
    "Analyses fondées sur les rangs et les médianes : adaptées aux données ordinales (aucune hypothèse de normalité).",
    if (ng > 2 && !is.na(pval) && pval < 0.05)
      "Un test post-hoc (Dunn) permettrait d'identifier quelles paires de groupes diffèrent." else NULL)

  plot_box <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    ggplot2::ggplot(data.frame(rang = rx, groupe = g), ggplot2::aes(groupe, rang, fill = groupe)) +
      ggplot2::stat_boxplot(geom = "errorbar", width = 0.3, show.legend = FALSE) +
      ggplot2::geom_boxplot(show.legend = FALSE, alpha = 0.7) +
      ggplot2::labs(title = trf("%s selon %s", xname, gname), x = gname, y = "Rang ordinal") +
      ggplot2::theme_minimal(base_size = 12)
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("Médianes et rangs par groupe" = summary_df),
       plotfns = list("Boîtes à moustaches (rangs)" = plot_box),
       interpretation = interp,
       console = console,
       notes = paste(c(trf("Comparaison de %d groupes (rangs et médianes).", ng), avis), collapse = " "))
}

# ANALYSE TEXTUELLE -- questions ouvertes
# Liste de mots vides francais (stopwords) integree (pas de dependance reseau).
hstat_q_stopwords_fr <- function() {
  # Liste sans accents (le tokeniseur retire les accents avant comparaison).
  unique(c(
    # articles / determinants
    "le","la","les","un","une","des","du","de","d","l","au","aux","ce","ces",
    "cet","cette","son","sa","ses","mon","ma","mes","ton","ta","tes","notre",
    "nos","votre","vos","leur","leurs","aucun","aucune","chaque","plusieurs",
    "quelque","quelques","tel","telle","tels","telles","certain","certaine",
    "certains","certaines","meme","memes","autre","autres","tout","tous","toute",
    "toutes","nul","nulle",
    # pronoms
    "je","tu","il","elle","on","nous","vous","ils","elles","me","te","se","lui",
    "moi","toi","soi","eux","y","en","ceci","cela","ca","celui","celle","ceux",
    "celles","dont","lequel","laquelle","auquel","duquel","quiconque",
    # conjonctions / liaison
    "et","ou","mais","donc","or","ni","car","que","qui","quoi","comme","si",
    "quand","lorsque","puisque","quoique","tandis","afin","ainsi","alors",
    "aussi","cependant","toutefois","neanmoins","pourtant","enfin","ensuite",
    "puis","aussitot","surtout","notamment","egalement",
    # prepositions
    "a","dans","sur","sous","avec","sans","pour","par","entre","vers","chez",
    "depuis","pendant","avant","apres","jusque","jusqu","selon","malgre","hors",
    "parmi","contre","envers","outre","via","des","concernant",
    # verbes tres frequents (etre, avoir, faire, aller, pouvoir, falloir, dire)
    "est","sont","etre","ete","suis","es","sommes","etes","etait","etaient",
    "sera","seront","serai","serais","serait","soit","soient","fut","furent",
    "avoir","ai","as","a","avons","avez","ont","avais","avait","avaient","aura",
    "auront","eu","eue","aie","ait","ayant",
    "fait","faire","fais","font","faisait","faisais","ferai","ferait",
    "aller","vais","vas","va","allons","allez","vont","allait","ira","iront",
    "pouvoir","peux","peut","pouvons","pouvez","peuvent","pourra","pourrait",
    "pu","puisse","falloir","faut","fallait","faudra","faudrait","fallu",
    "dire","dis","dit","disons","dites","disent","disait","dirai",
    "vouloir","veux","veut","voulons","voulez","veulent","voulait","voudrait",
    "devoir","dois","doit","devons","devez","doivent","devait","devrait",
    "savoir","sais","sait","savons","savez","savent","savait","saurait",
    "voir","vois","voit","voyons","voyez","voient","voyait","verra","vu",
    "prendre","prend","prends","prenons","prennent","mettre","met","mets",
    # adverbes / quantifieurs vides
    "pas","ne","non","plus","moins","tres","trop","peu","bien","mal","assez",
    "beaucoup","tant","autant","aussi","encore","deja","toujours","jamais",
    "souvent","parfois","ici","la","ceans","partout","ailleurs","dehors",
    "dedans","dessus","dessous","devant","derriere","loin","pres","vite",
    "ainsi","comment","pourquoi","combien","oui","voici","voila",
    # divers mots outils courts frequents dans les enquetes
    "qu","c","n","s","j","m","t","car","etc","cad","http","https","www",
    # anglais residuel
    "the","and","of","to","in","is","it","for","an","this","that","with","on",
    "as","are","was","be","at","by","or","from"))
}

# Racinisation (stemming) francaise legere -- suffixes courants, base R, sans
# dependance.
hstat_q_stem_fr <- function(words) {
  # Chaque suffixe est associe a une longueur de racine MINIMALE : plus le
  # suffixe est ambigu, plus la racine exigee est longue.
  sufs <- list(
    c("issaient",4), c("issantes",4), c("issement",4), c("issements",4),
    c("issant",4), c("issante",4), c("issants",4), c("erions",4),
    c("eraient",4), c("assent",4), c("erent",4), c("aient",4), c("erait",4),
    c("erais",4), c("eront",4), c("ement",5), c("ements",5), c("ations",4),
    c("ation",4), c("atrice",4), c("ateur",4), c("ances",4), c("ance",4),
    c("ences",4), c("ence",4), c("ismes",4), c("isme",4), c("istes",4),
    c("iste",4), c("ables",4), c("able",4), c("ibles",4), c("ible",4),
    c("euses",4), c("euse",4), c("eurs",4), c("elles",5), c("eaux",4),
    c("aux",4), c("ales",4), c("ies",4), c("ees",4), c("ent",5), c("ont",5),
    c("ant",5), c("ait",5), c("ais",5), c("eur",4), c(" ee",4), c("ee",4),
    c("es",4), c("er",4), c("ir",4), c("s",4), c("x",4), c("e",5))
  vapply(words, function(w) {
    if (nchar(w) <= 4) return(w)
    for (sp in sufs) {
      suf <- sp[1]; min_root <- as.integer(sp[2])
      if (grepl(paste0(suf, "$"), w)) {
        root <- substr(w, 1, nchar(w) - nchar(suf))
        if (nchar(root) >= min_root) return(root)
      }
    }
    w
  }, character(1), USE.NAMES = FALSE)
}

# Nettoyage et tokenisation
hstat_q_tokenize <- function(texts, min_char = 3, stopwords = NULL,
                             lowercase = TRUE, remove_numbers = TRUE,
                             stem = FALSE, extra_stopwords = NULL) {
  if (is.null(stopwords)) stopwords <- hstat_q_stopwords_fr()
  if (!is.null(extra_stopwords)) {
    ex <- tolower(trimws(as.character(extra_stopwords)))
    ex <- hstat_sans_accents(ex)
    stopwords <- unique(c(stopwords, ex[nzchar(ex)]))
  }
  texts <- as.character(texts)
  texts <- texts[!is.na(texts) & nzchar(trimws(texts))]
  clean <- function(s) {
    if (lowercase) s <- tolower(s)
    # 1) Nettoyage : retrait des accents pour un matching robuste
    s <- hstat_sans_accents(s)
    # 2) Retrait ponctuation ; chiffres retires si demande
    s <- if (remove_numbers) gsub("[^a-z ]", " ", s) else gsub("[^a-z0-9 ]", " ", s)
    s <- gsub("\\s+", " ", trimws(s))
    s
  }
  toks <- lapply(texts, function(s) {
    # 3) Tokenisation
    w <- strsplit(clean(s), " ")[[1]]
    # 4) Suppression des stopwords + mots trop courts
    w <- w[nchar(w) >= min_char & !(w %in% stopwords)]
    # 5) Stemming optionnel (regroupe les formes flechies)
    if (stem && length(w) > 0) w <- hstat_q_stem_fr(w)
    w
  })
  toks
}

hstat_q_text_analysis <- function(texts, var_name = "Texte libre", min_char = 3,
                                  top_n = 25, n_gram = 2, n_topics = 3,
                                  stem = FALSE, remove_numbers = TRUE,
                                  extra_stopwords = NULL) {
  texts <- as.character(texts)
  texts <- texts[!is.na(texts) & nzchar(trimws(texts))]
  n_doc <- length(texts)
  if (n_doc < 2) return(list(ok = FALSE, notes = "Trop peu de réponses textuelles."))

  toks <- hstat_q_tokenize(texts, min_char = min_char, stem = stem,
                           remove_numbers = remove_numbers,
                           extra_stopwords = extra_stopwords)
  all_words <- unlist(toks)
  if (length(all_words) == 0) return(list(ok = FALSE, notes = "Aucun mot exploitable après nettoyage."))

  # Frequences de mots
  wf <- sort(table(all_words), decreasing = TRUE)
  freq_df <- data.frame(Mot = names(wf), Frequence = as.integer(wf),
                        Pct = round(100 * as.integer(wf) / length(all_words), 2),
                        stringsAsFactors = FALSE)
  top_words <- utils::head(freq_df, top_n)

  # Longueur des reponses
  lens <- vapply(toks, length, integer(1))
  char_lens <- nchar(texts)
  len_df <- data.frame(
    Metrique = c("Réponses", "Mots totaux", "Mots uniques", "Mots/réponse (moyenne)",
                 "Mots/réponse (médiane)", "Caractères/réponse (moyenne)", "Richesse lexicale (TTR)"),
    Valeur = c(n_doc, length(all_words), length(unique(all_words)),
               round(mean(lens), 1), stats::median(lens), round(mean(char_lens), 1),
               round(length(unique(all_words)) / length(all_words), 3)),
    stringsAsFactors = FALSE)

  # N-grammes
  ngram_df <- NULL
  if (n_gram >= 2) {
    ngrams <- unlist(lapply(toks, function(w) {
      if (length(w) < n_gram) return(character(0))
      vapply(seq_len(length(w) - n_gram + 1),
             function(i) paste(w[i:(i + n_gram - 1)], collapse = " "), character(1))
    }))
    if (length(ngrams) > 0) {
      ng <- sort(table(ngrams), decreasing = TRUE)
      ngram_df <- data.frame(Expression = names(utils::head(ng, top_n)),
                             Frequence = as.integer(utils::head(ng, top_n)), stringsAsFactors = FALSE)
    }
  }

  # Matrice terme-document + TF-IDF
  vocab <- names(wf)[wf >= max(2, ceiling(n_doc * 0.02))]   # termes pas trop rares
  vocab <- utils::head(vocab, 120)
  tdm <- sapply(toks, function(w) as.integer(vocab %in% w | vocab %in% unique(w)))
  # UN VOCABULAIRE VIDE N'EST PAS UN CAS EXOTIQUE.
  if (length(vocab) == 0L) tdm <- matrix(integer(0), nrow = 0L, ncol = n_doc)
  else if (is.null(dim(tdm))) tdm <- matrix(tdm, nrow = length(vocab))
  # comptage reel (frequence du terme dans le doc)
  tf <- sapply(toks, function(w) { tb <- table(w); as.integer(tb[vocab]) })
  tf[is.na(tf)] <- 0L
  if (length(vocab) == 0L) tf <- matrix(integer(0), nrow = 0L, ncol = n_doc)
  else if (is.null(dim(tf))) tf <- matrix(tf, nrow = length(vocab))
  rownames(tf) <- vocab
  df_count <- rowSums(tf > 0)
  idf <- log(n_doc / (1 + df_count))
  tfidf <- tf * idf
  tfidf_scores <- sort(rowMeans(tfidf), decreasing = TRUE)
  tfidf_df <- data.frame(Terme = names(utils::head(tfidf_scores, top_n)),
                         Score_TFIDF = round(as.numeric(utils::head(tfidf_scores, top_n)), 3),
                         stringsAsFactors = FALSE)

  # Co-occurrences (termes apparaissant ensemble)
  binm <- (tf > 0) * 1
  cooc <- binm %*% t(binm)
  diag(cooc) <- 0
  cooc_pairs <- which(upper.tri(cooc) & cooc > 0, arr.ind = TRUE)
  cooc_df <- NULL
  if (nrow(cooc_pairs) > 0) {
    cooc_df <- data.frame(
      Terme_A = vocab[cooc_pairs[, 1]], Terme_B = vocab[cooc_pairs[, 2]],
      Cooccurrences = cooc[cooc_pairs], stringsAsFactors = FALSE)
    cooc_df <- utils::head(cooc_df[order(-cooc_df$Cooccurrences), ], top_n)
  }

  # ANALYSE THEMATIQUE (LSA + clustering, base R, sans topicmodels)
  themes_df <- NULL; theme_assign <- NULL
  if (length(vocab) >= n_topics * 2 && n_doc >= n_topics * 2) {
    # ponderation TF-IDF, SVD (analyse semantique latente)
    m <- tfidf
    m <- m[rowSums(m) > 0, , drop = FALSE]
    if (nrow(m) >= n_topics && ncol(m) >= n_topics) {
      sv <- tryCatch(svd(m), error = function(e) NULL)
      if (!is.null(sv)) {
        kdim <- min(n_topics + 2, length(sv$d))
        # representation des termes dans l'espace latent
        term_space <- sv$u[, seq_len(kdim), drop = FALSE] * matrix(sv$d[seq_len(kdim)],
                          nrow = nrow(sv$u), ncol = kdim, byrow = TRUE)
        set.seed(123)
        km <- tryCatch(stats::kmeans(term_space, centers = n_topics, nstart = 5),
                       error = function(e) NULL)
        if (!is.null(km)) {
          terms_m <- rownames(m)
          theme_list <- lapply(seq_len(n_topics), function(t) {
            idx <- which(km$cluster == t)
            sc <- rowMeans(m)[idx]
            top <- names(sort(sc, decreasing = TRUE))[seq_len(min(6, length(idx)))]
            paste(top, collapse = ", ")
          })
          themes_df <- data.frame(
            Theme = paste("Thème", seq_len(n_topics)),
            Mots_cles = unlist(theme_list),
            Nb_termes = as.integer(table(factor(km$cluster, levels = seq_len(n_topics)))),
            stringsAsFactors = FALSE)
          # assignation des documents au theme dominant
          doc_space <- t(m) %*% sv$u[, seq_len(kdim), drop = FALSE]
          # score de chaque doc par theme = moyenne des termes du theme presents
          doc_theme <- sapply(seq_len(n_topics), function(t) {
            terms_t <- terms_m[km$cluster == t]
            colSums(m[terms_t, , drop = FALSE])
          })
          if (is.null(dim(doc_theme))) doc_theme <- matrix(doc_theme, ncol = n_topics)
          # Une reponse sans aucun terme retenu n'appartient a aucun theme
          theme_assign <- apply(doc_theme, 1, function(s) if (max(s) > 0) which.max(s) else NA_integer_)
        }
      }
    }
  }

  # SENTIMENT (lexique francais integre simple)
  pos_words <- c("bon","bien","excellent","super","genial","parfait","agreable",
                 "satisfait","content","heureux","rapide","efficace","competent",
                 "aimable","professionnel","qualite","recommande","apprecie","merci",
                 "formidable","top","ravi","plaisir","facile","clair","utile","fiable")
  neg_words <- c("mauvais","mal","nul","horrible","decevant","decu","lent","cher",
                 "probleme","difficile","complique","incompetent","desagreable",
                 "insatisfait","mecontent","retard","attente","echec","panne","bug",
                 "impossible","jamais","aucun","pire","catastrophe","arnaque","honte")
  # Le lexique suit la racinisation des mots, sinon il n'en rencontre plus aucun.
  if (stem) {
    pos_words <- hstat_q_stem_fr(pos_words); neg_words <- hstat_q_stem_fr(neg_words)
  }
  sent_scores <- vapply(toks, function(w) {
    sum(w %in% pos_words) - sum(w %in% neg_words)
  }, numeric(1))
  sentiment_label <- ifelse(sent_scores > 0, "Positif",
                     ifelse(sent_scores < 0, "Négatif", "Neutre"))
  sent_tab <- table(factor(sentiment_label, levels = c("Négatif","Neutre","Positif")))
  sentiment_df <- data.frame(
    Tonalite = names(sent_tab), Effectif = as.integer(sent_tab),
    Pourcentage = round(100 * as.integer(sent_tab) / n_doc, 1), stringsAsFactors = FALSE)

  # Metriques globales
  metrics <- len_df

  # Interpretation
  interp <- c(
    trf("Les mots les plus fréquents sont : %s.", paste(utils::head(freq_df$Mot, 5), collapse = ", ")),
    # Deux phrases entieres : `trf()` ne traduit pas ses arguments, un verdict
    # passe en `%s` resterait en francais dans une session anglaise.
    if (length(unique(all_words)) / length(all_words) > 0.6)
      trf("Richesse lexicale (TTR) = %.3f : vocabulaire varié.",
          length(unique(all_words)) / length(all_words))
    else trf("Richesse lexicale (TTR) = %.3f : vocabulaire répétitif / thèmes récurrents.",
             length(unique(all_words)) / length(all_words)),
    trf("Tonalité dominante : %s (%.0f %% positif, %.0f %% négatif).",
            names(which.max(sent_tab)),
            sentiment_df$Pourcentage[sentiment_df$Tonalite=="Positif"],
            sentiment_df$Pourcentage[sentiment_df$Tonalite=="Négatif"]),
    if (!is.null(themes_df)) c(
      trf("%d thèmes dégagés par analyse sémantique latente (SVD) puis regroupement k-means :", n_topics),
      trf("  - Thème %d : %s", seq_len(nrow(themes_df)), themes_df$Mots_cles))
      else "Trop peu de données pour une analyse thématique robuste (corpus insuffisant).")

  # Graphiques
  plot_freq <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- utils::head(top_words, 20); d$Mot <- factor(d$Mot, levels = rev(d$Mot))
    ggplot2::ggplot(d, ggplot2::aes(Mot, Frequence, fill = Frequence)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::coord_flip() +
      ggplot2::labs(title = trf("Mots les plus fréquents -- %s", var_name), x = NULL, y = "Fréquence") +
      ggplot2::theme_minimal(base_size = 12)
  }
  plot_wordcloud <- function() {
    # nuage de mots "maison" via ggplot (taille = frequence, positions aleatoires)
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- utils::head(freq_df, 60)
    set.seed(42)
    d$x <- stats::runif(nrow(d)); d$y <- stats::runif(nrow(d))
    ggplot2::ggplot(d, ggplot2::aes(x, y, label = Mot, size = Frequence, color = Frequence)) +
      ggplot2::geom_text(show.legend = FALSE) +
      ggplot2::scale_size_continuous(range = c(3, 12)) +
      ggplot2::labs(title = trf("Nuage de mots -- %s", var_name)) +
      ggplot2::theme_void(base_size = 12)
  }
  plot_sentiment <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- sentiment_df
    ggplot2::ggplot(d, ggplot2::aes(Tonalite, Pourcentage, fill = Tonalite)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d (%.0f%%)", Effectif, Pourcentage)), vjust = -0.3, size = 3.5) +
      ggplot2::labs(title = "Analyse des sentiments", x = NULL, y = "% des réponses") +
      ggplot2::theme_minimal(base_size = 12)
  }

  # Recapitulatif des etapes du pipeline NLP (tracabilite methodologique)
  pipeline_df <- data.frame(
    Etape = c("1. Tokenisation", "2. Nettoyage",
              "3. Suppression des stopwords", "4. Racinisation (stemming)",
              "5. Vectorisation (DTM / TF-IDF)", "6. Modélisation des thèmes",
              "7. Analyse de sentiment"),
    Detail = c(
      trf("Découpage en mots : %d occurrences sur %d réponses.", length(all_words), n_doc),
      trf("Minuscules, retrait des accents, de la ponctuation%s, mots < %d lettres.",
              if (remove_numbers) tr(" et des chiffres") else "", min_char),
      trf("%d mots vides français retirés (+ %d personnalisés).",
              length(hstat_q_stopwords_fr()),
              length(extra_stopwords %||% character(0))),
      if (stem) "Activée : formes fléchies regroupées à leur racine." else "Désactivée (mots conservés tels quels).",
      trf("Matrice document-terme : %d termes retenus ; pondération TF-IDF.", length(vocab)),
      if (!is.null(themes_df)) trf("Analyse sémantique latente (SVD) + k-means : %d thèmes.", n_topics)
        else "Non réalisée (corpus trop restreint).",
      "Lexique français intégré (mots positifs / négatifs)."),
    stringsAsFactors = FALSE)

  # Matrice Document-Terme (extrait : 15 premiers termes) pour consultation
  dtm_df <- NULL
  if (exists("tf") && !is.null(dim(tf))) {
    show_terms <- utils::head(vocab, 15)
    dtm_show <- t(tf[show_terms, , drop = FALSE])
    dtm_df <- as.data.frame(dtm_show)
    dtm_df <- cbind(Reponse = paste0("R", seq_len(nrow(dtm_df))), dtm_df)
    rownames(dtm_df) <- NULL
    dtm_df <- utils::head(dtm_df, 40)
  }

  # Table d'assignation des reponses aux thèmes
  theme_doc_df <- NULL
  if (!is.null(theme_assign)) {
    excerpt <- substr(texts, 1, 70)
    theme_doc_df <- data.frame(
      Reponse = paste0("R", seq_along(theme_assign)),
      Theme_dominant = ifelse(is.na(theme_assign), tr("Aucun thème retenu"), paste("Thème", theme_assign)),
      Extrait = ifelse(nchar(texts) > 70, paste0(excerpt, "..."), excerpt),
      stringsAsFactors = FALSE)
  }

  tables <- list("Fréquences des mots" = top_words,
                 "Statistiques textuelles" = len_df,
                 "Scores TF-IDF" = tfidf_df,
                 "Étapes du pipeline NLP" = pipeline_df,
                 "Répartition des sentiments" = sentiment_df)
  if (!is.null(ngram_df)) tables[[sprintf("Expressions (%d-grammes)", n_gram)]] <- ngram_df
  if (!is.null(cooc_df)) tables[["Co-occurrences de termes"]] <- cooc_df
  if (!is.null(dtm_df)) tables[["Matrice document-terme (extrait)"]] <- dtm_df
  if (!is.null(themes_df)) tables[["Thèmes (analyse thématique)"]] <- themes_df
  if (!is.null(theme_doc_df)) tables[["Réponses par thème"]] <- theme_doc_df

  plot_topics <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE) || is.null(themes_df)) return(NULL)
    d <- themes_df
    d$Theme <- factor(d$Theme, levels = rev(d$Theme))
    d$label <- d$Mots_cles
    ggplot2::ggplot(d, ggplot2::aes(Theme, Nb_termes, fill = Theme)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = label), hjust = 0, size = 3.3, y = 0.1) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.35))) +
      ggplot2::labs(title = trf("Thèmes identifiés -- %s", var_name),
                    subtitle = "Analyse sémantique latente (SVD) + regroupement k-means",
                    x = NULL, y = "Nombre de termes") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }

  plotfns <- list("Mots fréquents" = plot_freq, "Nuage de mots" = plot_wordcloud,
                  "Sentiments" = plot_sentiment)
  if (!is.null(themes_df)) plotfns[["Thèmes"]] <- plot_topics

  list(ok = TRUE, metrics = metrics, tables = tables, plotfns = plotfns,
       interpretation = interp,
       notes = trf("%d réponses textuelles analysées.", n_doc),
       themes = themes_df, theme_assignment = theme_assign)
}

# OUTILS SUPPLEMENTAIRES -- recodage, modalités, valeurs manquantes, OR/RR
# (Ajouts : analyse qualitative HStat)

# Table « ancienne = nouvelle », une par ligne -> vecteur nomme. Une modalite peut
# porter un « = » (« <=5 ») : la ligne se rapproche des modalites connues, la plus
# longue d'abord, elle ne se coupe pas au premier signe.
hstat_q_recode_lignes <- function(txt, lv) {
  out <- stats::setNames(lv, lv)
  # Telle quelle d'abord : « Jamais  » et « Jamais » sont deux modalites
  cle <- c(lv, trimws(lv))
  for (ln in trimws(strsplit(as.character(txt %||% "")[1], "\n", fixed = TRUE)[[1]])) {
    cand <- which(nzchar(cle) & startsWith(ln, cle))
    suite <- substring(ln, nchar(cle[cand]) + 1L)
    # Un signe aligne par des espaces ou une tabulation vient en dernier recours
    for (sep in c("^ =", "^=", "^\\s+=")) {
      ok <- which(grepl(sep, suite))
      if (!length(ok)) next
      j <- ok[which.max(nchar(cle[cand[ok]]))]
      out[[(cand[j] - 1L) %% length(lv) + 1L]] <- trimws(sub(sep, "", suite[j]))
      break
    }
  }
  out
}

# Liste des modalités de plusieurs variables (avec effectifs et pourcentages)
# Renvoie un tableau long : une ligne par couple (variable, modalité).
hstat_q_list_modalities <- function(df, vars = NULL, max_modalites = 200) {
  df <- as.data.frame(df)
  if (is.null(vars) || length(vars) == 0) vars <- names(df)
  vars <- vars[vars %in% names(df)]
  if (length(vars) == 0) return(list(ok = FALSE, notes = "Aucune variable valide sélectionnée."))

  rows <- list()
  per_var <- list()
  for (v in vars) {
    x <- df[[v]]
    xc <- as.character(x)
    valides <- xc[!is.na(xc) & nzchar(trimws(xc))]
    n_valide <- length(valides)
    tab <- sort(table(valides), decreasing = TRUE)
    k <- length(tab)
    type_detec <- tryCatch(hstat_q_detect_type(x), error = function(e) "inconnu")
    per_var[[v]] <- data.frame(
      Variable = v, Type = type_detec, Nb_modalites = k,
      Effectif_valide = n_valide, NA_count = sum(is.na(x) | !nzchar(trimws(xc))),
      stringsAsFactors = FALSE)
    if (k == 0) next
    showk <- min(k, max_modalites)
    rows[[v]] <- data.frame(
      Variable = v,
      Modalite = names(tab)[seq_len(showk)],
      Effectif = as.integer(tab)[seq_len(showk)],
      Pourcentage = round(100 * as.integer(tab)[seq_len(showk)] / max(n_valide, 1), 2),
      stringsAsFactors = FALSE)
  }
  modal_df <- if (length(rows)) do.call(rbind, rows) else
    data.frame(Variable = character(), Modalite = character(),
               Effectif = integer(), Pourcentage = numeric(), stringsAsFactors = FALSE)
  rownames(modal_df) <- NULL
  resume_df <- do.call(rbind, per_var); rownames(resume_df) <- NULL
  n_mod <- sum(resume_df$Nb_modalites)

  metrics <- data.frame(
    Metrique = c("Variables analysées", "Total de modalités distinctes",
                 "Modalités par variable (moyenne)"),
    Valeur = c(length(vars), n_mod,
               round(mean(resume_df$Nb_modalites), 1)),
    stringsAsFactors = FALSE)

  interp <- c(
    trf("%d variable(s) passée(s) en revue, totalisant %d modalités distinctes.",
            length(vars), n_mod),
    if (n_mod > nrow(modal_df))
      trf("Le tableau détaillé se limite aux %d modalités les plus fréquentes de chaque variable.", max_modalites),
    {
      vmax <- resume_df$Variable[which.max(resume_df$Nb_modalites)]
      trf("La variable la plus diversifiée est \"%s\" (%d modalités).",
              vmax, max(resume_df$Nb_modalites))
    },
    "Une variable à très nombreuses modalités est souvent du texte libre ou un identifiant : envisagez un recodage.")

  plot_fn <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- resume_df[order(resume_df$Nb_modalites, decreasing = TRUE), ]
    d$Variable <- factor(d$Variable, levels = rev(d$Variable))
    ggplot2::ggplot(d, ggplot2::aes(x = Variable, y = Nb_modalites, fill = Variable)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = Nb_modalites), hjust = -0.2, size = 3.4) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.18))) +
      ggplot2::labs(title = "Nombre de modalités par variable", x = NULL, y = "Modalités distinctes") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("Modalités détaillées" = modal_df, "Résumé par variable" = resume_df),
       plotfns = list("Modalités par variable" = plot_fn),
       interpretation = interp,
       notes = trf("%d variable(s) analysée(s).", length(vars)))
}

# Comptage des valeurs manquantes (NA) par variable
# Compte à la fois les NA "vrais" et les chaînes vides / blancs comme
# manquants.
hstat_q_missing_summary <- function(df, vars = NULL, treat_blank_as_na = TRUE) {
  df <- as.data.frame(df)
  if (is.null(vars) || length(vars) == 0) vars <- names(df)
  vars <- vars[vars %in% names(df)]
  if (length(vars) == 0) return(list(ok = FALSE, notes = "Aucune variable valide sélectionnée."))
  n <- nrow(df)

  rows <- lapply(vars, function(v) {
    x <- df[[v]]
    na_true <- sum(is.na(x))
    na_blank <- 0L
    if (treat_blank_as_na && !is.numeric(x)) {
      xc <- as.character(x)
      na_blank <- sum(!is.na(xc) & !nzchar(trimws(xc)))
    }
    na_tot <- na_true + na_blank
    data.frame(
      Variable = v,
      NA_reels = na_true,
      Vides_blancs = na_blank,
      Total_manquants = na_tot,
      Pct_manquant = round(100 * na_tot / max(n, 1), 2),
      Effectif_valide = n - na_tot,
      stringsAsFactors = FALSE)
  })
  miss_df <- do.call(rbind, rows); rownames(miss_df) <- NULL
  miss_df <- miss_df[order(miss_df$Total_manquants, decreasing = TRUE), ]

  tot_cells <- n * length(vars)
  tot_na <- sum(miss_df$Total_manquants)
  metrics <- data.frame(
    Metrique = c("Lignes (observations)", "Variables analysées",
                 "Cellules totales", "Cellules manquantes", "Taux global de manquants (%)",
                 "Variables sans aucun manquant", "Variable la plus incomplète"),
    Valeur = c(n, length(vars), tot_cells, tot_na,
               round(100 * tot_na / max(tot_cells, 1), 2),
               sum(miss_df$Total_manquants == 0),
               sprintf("%s (%.1f %%)", miss_df$Variable[1], miss_df$Pct_manquant[1])),
    stringsAsFactors = FALSE)

  pires <- miss_df[miss_df$Pct_manquant >= 20, ]
  interp <- c(
    trf("Le jeu de données contient %.2f %% de cellules manquantes au total.",
            100 * tot_na / max(tot_cells, 1)),
    if (nrow(pires) > 0)
      trf("%d variable(s) dépassent 20 %% de manquants : %s. Un recodage ou une imputation peut être nécessaire.",
              nrow(pires), paste(pires$Variable, collapse = ", "))
    else "Aucune variable ne dépasse 20 %% de manquants : la complétude est satisfaisante.",
    if (treat_blank_as_na)
      "Les chaînes vides et les blancs sont comptés comme manquants (colonne \"Vides_blancs\")."
    else "Seuls les NA stricts sont comptés.")

  plot_fn <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    d <- miss_df
    d$Variable <- factor(d$Variable, levels = rev(d$Variable))
    ggplot2::ggplot(d, ggplot2::aes(x = Variable, y = Pct_manquant, fill = Pct_manquant)) +
      ggplot2::geom_col(show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%d (%.1f%%)", Total_manquants, Pct_manquant)),
                         hjust = -0.1, size = 3.2) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.22))) +
      ggplot2::labs(title = "Valeurs manquantes par variable", x = NULL, y = "% manquant") +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("Manquants par variable" = miss_df),
       plotfns = list("Carte des manquants" = plot_fn),
       interpretation = interp,
       notes = trf("%d variable(s), %d ligne(s).", length(vars), n))
}

# Odds Ratio (OR) et Risque Relatif (RR) sur tableaux 2x2
# Pour une table 2x2 : Issue + Issue - Exposé + a b Exposé - c d OR =
# (a*d)/(b*c).
hstat_q_or_rr_2x2 <- function(a, b, c, d, conf = 0.95,
                              expo_pos = NULL, expo_neg = NULL,
                              issue_pos = "Issue +", issue_neg = "Issue -") {
  if (is.null(expo_pos)) expo_pos <- "Exposé +"
  if (is.null(expo_neg)) expo_neg <- "Exposé -"
  a <- as.numeric(a); b <- as.numeric(b); c <- as.numeric(c); d <- as.numeric(d)
  zero <- any(c(a, b, c, d) == 0)
  if (zero) { a <- a + 0.5; b <- b + 0.5; c <- c + 0.5; d <- d + 0.5 }
  z <- stats::qnorm(1 - (1 - conf) / 2)

  # Odds Ratio
  or <- (a * d) / (b * c)
  se_log_or <- sqrt(1/a + 1/b + 1/c + 1/d)
  or_lo <- exp(log(or) - z * se_log_or)
  or_hi <- exp(log(or) + z * se_log_or)

  # Risque Relatif
  r1 <- a / (a + b); r0 <- c / (c + d)
  rr <- r1 / r0
  se_log_rr <- sqrt((1 - r1) / (a) + (1 - r0) / (c))
  rr_lo <- exp(log(rr) - z * se_log_rr)
  rr_hi <- exp(log(rr) + z * se_log_rr)

  list(or = or, or_lo = or_lo, or_hi = or_hi,
       rr = rr, rr_lo = rr_lo, rr_hi = rr_hi,
       risk_expo = r1, risk_nonexpo = r0,
       corrected = zero, conf = conf,
       cells = c(a = a, b = b, c = c, d = d))
}

# Interprétation textuelle d'un OR ou d'un RR (sens + force + signification via
# IC) `conf` n'est pas cosmétique.
hstat_q_interpret_ratio <- function(value, lo, hi, kind = c("OR", "RR"),
                                   conf = 0.95) {
  kind <- match.arg(kind)
  signif <- !(lo <= 1 && hi >= 1)          # IC excluant 1 => association significative
  sens <- tr(if (value > 1) "augmente" else if (value < 1) "diminue" else "n'affecte pas")
  # Force (échelle indicative)
  vv <- if (value >= 1) value else 1 / value
  force <- tr(if (vv < 1.2) "négligeable" else if (vv < 1.5) "faible" else
    if (vv < 3) "modérée" else if (vv < 5) "forte" else "très forte")
  libelle <- tr(if (kind == "OR") "L'odds ratio" else "Le risque relatif")
  facteur <- tr(if (kind == "OR") "la cote (odds) de l'issue" else "le risque de l'issue")
  txt <- trf("%s = %.2f [IC%.0f%% : %.2f - %.2f] : l'exposition %s %s d'un facteur %.2f (association %s).",
                 libelle, value, 100 * conf, lo, hi, sens, facteur,
                 if (value >= 1) value else 1 / value, force)
  concl <- if (signif)
    "L'intervalle de confiance n'inclut pas 1 : l'association est statistiquement significative."
  else
    "L'intervalle de confiance inclut 1 : l'association n'est pas statistiquement significative."
  list(text = txt, conclusion = concl, significatif = signif, force = force)
}

# Construit, à partir de deux variables catégorielles, l'ensemble des tableaux 2x2
# par paires de modalités (exposition vs reste OU paire de modalités) et calcule OR/RR.
# mode_expo : "binaire" (chaque modalité de X vs les autres) attendu pour généralisation.
hstat_q_or_rr_analysis <- function(x, y, xname = "X", yname = "Y",
                                   x_expose = NULL, y_issue = NULL, conf = 0.95,
                                   all_pairs = FALSE) {
  d <- data.frame(x = as.character(x), y = as.character(y), stringsAsFactors = FALSE)
  d <- d[!is.na(d$x) & !is.na(d$y) & nzchar(trimws(d$x)) & nzchar(trimws(d$y)), ]
  if (nrow(d) < 4) return(list(ok = FALSE, notes = "Trop peu de données appariées pour OR/RR."))
  lx <- sort(unique(d$x)); ly <- sort(unique(d$y))
  if (length(lx) < 2 || length(ly) < 2)
    return(list(ok = FALSE, notes = "Chaque variable doit avoir au moins 2 modalités."))

  if (length(lx) * (if (all_pairs) length(ly) else 1) > HSTAT_Q_PAIRES_MAX)
    return(list(ok = FALSE, notes = trf(
      "Trop de modalités à croiser (%d x %d) : choisissez des variables catégorielles.", length(lx), length(ly))))

  # Cas strictement 2x2 : OR/RR direct
  est_2x2 <- (length(lx) == 2 && length(ly) == 2)

  # Détermine la modalité "exposé +" et "issue +"
  xp <- x_expose %||% lx[1]
  yp <- y_issue %||% ly[1]
  # Une modalite sans aucune paire complete donnerait un OR bati sur des cases vides
  absent <- if (!all_pairs) c(if (est_2x2) setdiff(xp, lx), setdiff(yp, ly))
  if (length(absent))
    return(list(ok = FALSE, notes = trf(
      "La modalité « %s » n'apparaît dans aucune paire complète : choisissez-en une autre.", absent[1])))

  rows <- list()
  build_one <- function(expo_lab, issue_lab) {
    expo <- d$x == expo_lab
    issue <- d$y == issue_lab
    a <- sum(expo & issue); b <- sum(expo & !issue)
    cc <- sum(!expo & issue); dd <- sum(!expo & !issue)
    rr <- hstat_q_or_rr_2x2(a, b, cc, dd, conf = conf)
    # Interpretation compacte, par ligne : sens + signification (IC vs 1)
    or_sig <- !(rr$or_lo <= 1 && rr$or_hi >= 1)
    sens <- if (rr$or > 1) "facteur de risque" else if (rr$or < 1) "facteur protecteur" else "sans effet"
    interp_line <- if (or_sig)
      trf("%s significatif (OR = %.2f) : être \"%s\" %s la cote de \"%s = %s\".",
              tools::toTitleCase(sens), rr$or, expo_lab,
              if (rr$or > 1) tr("augmente") else tr("diminue"), yname, issue_lab)
    else
      trf("Pas d'association significative (OR = %.2f, IC contient 1) entre \"%s\" et \"%s = %s\".",
              rr$or, expo_lab, yname, issue_lab)
    data.frame(
      Exposition = sprintf("%s = %s (vs reste)", xname, expo_lab),
      Issue = sprintf("%s = %s", yname, issue_lab),
      a = a, b = b, c = cc, d = dd,
      OR = rr$or, OR_IC_bas = rr$or_lo, OR_IC_haut = rr$or_hi,
      RR = rr$rr, RR_IC_bas = rr$rr_lo, RR_IC_haut = rr$rr_hi,
      Risque_expose = rr$risk_expo, Risque_non_expose = rr$risk_nonexpo,
      Correction = ifelse(rr$corrected, "Haldane (+0,5)", "-"),
      Interpretation = interp_line,
      stringsAsFactors = FALSE)
  }

  if (est_2x2 && !all_pairs) {
    rows[[1]] <- build_one(xp, yp)
    note <- "Tableau strictement 2x2."
  } else if (all_pairs) {
    # TOUTES les modalites : chaque modalite de X (vs reste) croisee avec
    # CHAQUE modalite de Y (vs reste).
    for (xl in lx) for (yl in ly) rows[[length(rows) + 1]] <- build_one(xl, yl)
    note <- trf("Toutes les modalités : %d exposition(s) x %d issue(s) = %d tableaux 2x2.",
                    length(lx), length(ly), length(lx) * length(ly))
  } else {
    # Une issue fixee : chaque modalite de X (exposé vs reste)
    for (xl in lx) rows[[length(rows) + 1]] <- build_one(xl, yp)
    note <- trf("Généralisation par paires : %d exposition(s) vs issue \"%s\".", length(lx), yp)
  }
  brut <- do.call(rbind, rows); rownames(brut) <- NULL
  # Le tableau est arrondi ; phrases, verdicts et figure lisent les valeurs completes
  res_df <- brut
  arr <- names(res_df)[match("OR", names(res_df)):match("Risque_non_expose", names(res_df))]
  res_df[arr] <- lapply(res_df[arr], round, 3)

  # Métriques + interprétation sur la (première) ligne de référence
  ref <- brut[1, ]
  int_or <- hstat_q_interpret_ratio(ref$OR, ref$OR_IC_bas, ref$OR_IC_haut, "OR", conf)
  int_rr <- hstat_q_interpret_ratio(ref$RR, ref$RR_IC_bas, ref$RR_IC_haut, "RR", conf)

  metrics <- data.frame(
    Metrique = c("Exposition de référence", "Issue de référence",
                 "Odds Ratio (OR)", trf("IC%.0f%% de l'OR", 100 * conf),
                 "Risque Relatif (RR)", trf("IC%.0f%% du RR", 100 * conf),
                 "Risque chez exposés", "Risque chez non-exposés",
                 "Réduction/augmentation du risque (%)"),
    Valeur = c(ref$Exposition, ref$Issue,
               sprintf("%.3f", ref$OR), sprintf("[%.3f ; %.3f]", ref$OR_IC_bas, ref$OR_IC_haut),
               sprintf("%.3f", ref$RR), sprintf("[%.3f ; %.3f]", ref$RR_IC_bas, ref$RR_IC_haut),
               sprintf("%.1f %%", 100 * ref$Risque_expose),
               sprintf("%.1f %%", 100 * ref$Risque_non_expose),
               sprintf("%+.1f %%", 100 * (ref$RR - 1))),
    stringsAsFactors = FALSE)

  seuils_df <- data.frame(
    Indicateur = c("OR / RR = 1", "OR / RR > 1", "OR / RR < 1",
                   "Rapport 1,0-1,2", "Rapport 1,2-1,5", "Rapport 1,5-3",
                   "Rapport 3-5", "Rapport > 5", "IC incluant 1"),
    Interpretation = c("Aucune association (référence)",
                       "Facteur de risque (l'exposition augmente l'issue)",
                       "Facteur protecteur (l'exposition diminue l'issue)",
                       "Association négligeable", "Association faible",
                       "Association modérée", "Association forte", "Association très forte",
                       "Association non significative"),
    stringsAsFactors = FALSE)

  # Comptage des associations significatives (IC de l'OR excluant 1)
  sig_mask <- !(brut$OR_IC_bas <= 1 & brut$OR_IC_haut >= 1)
  n_sig <- sum(sig_mask)
  interp <- c(
    if (nrow(res_df) > 1)
      trf("Analyse de %d combinaison(s) de modalités : %d présente(nt) une association significative (IC de l'OR excluant 1), %d non significative(s).",
              nrow(res_df), n_sig, nrow(res_df) - n_sig)
    else NULL,
    # Une puce par combinaison (limitee a 12 pour rester lisible)
    utils::head(sprintf("%s vs %s -- %s", res_df$Exposition, res_df$Issue,
                        res_df$Interpretation), 12),
    if (nrow(res_df) > 12)
      trf("... (%d autres combinaisons dans le tableau détaillé).", nrow(res_df) - 12)
    else NULL,
    int_or$text, int_or$conclusion, int_rr$text, int_rr$conclusion,
    "Le RR s'interprète directement en termes de risque (cohortes) ; l'OR est préféré pour les études cas-témoins.",
    if (any(res_df$Correction != "-"))
      "Une correction de Haldane-Anscombe (+0,5) a été appliquée aux tableaux comportant une case nulle." else NULL)

  # Presentation "console R" style epitools::oddsratio / riskratio
  # Table X x (non-issue, issue) : 1re modalite de X = reference.
  issues <- if (all_pairs) ly else yp
  # « Autres » est aussi une modalite courante : le reste ne prend pas son nom
  reste <- setdiff(c("Autres", "(reste)", "(hors issue)"), ly)[1]
  console <- unlist(lapply(issues, function(iss) {
    y_bin <- ifelse(d$y == iss, iss, if (length(ly) == 2) setdiff(ly, iss) else reste)
    y_lvl <- c(setdiff(unique(y_bin), iss), iss)      # issue en 2e colonne
    tab2 <- table(factor(d$x, levels = lx), factor(y_bin, levels = y_lvl))
    c(trf("== ODDS RATIO -- référence : %s = %s ; issue : %s = %s ==", xname, lx[1], yname, iss),
      "", hstat_q_epitools_block(tab2, "OR", conf), "",
      trf("== RISQUE RELATIF -- référence : %s = %s ; issue : %s = %s ==", xname, lx[1], yname, iss),
      "", hstat_q_epitools_block(tab2, "RR", conf), "", "")
  }))

  # Forest plot OR & RR
  plot_forest <- function() {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
    lab <- if (all_pairs) paste0(res_df$Exposition, "  |  ", res_df$Issue) else res_df$Exposition
    fd <- rbind(
      data.frame(Mesure = "OR", Groupe = lab, Issue = res_df$Issue,
                 est = brut$OR, lo = brut$OR_IC_bas, hi = brut$OR_IC_haut),
      data.frame(Mesure = "RR", Groupe = lab, Issue = res_df$Issue,
                 est = brut$RR, lo = brut$RR_IC_bas, hi = brut$RR_IC_haut))
    fd$Groupe <- factor(fd$Groupe, levels = rev(unique(lab)))
    g <- ggplot2::ggplot(fd, ggplot2::aes(x = est, y = Groupe, color = Mesure)) +
      ggplot2::geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
      ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.5), size = 2.6) +
      ggplot2::geom_errorbarh(ggplot2::aes(xmin = lo, xmax = hi),
                              position = ggplot2::position_dodge(width = 0.5), height = 0.2) +
      ggplot2::scale_x_log10() +
      ggplot2::labs(title = "Forest plot -- OR et RR (échelle log)",
                    subtitle = if (all_pairs) "Toutes les combinaisons de modalités"
                               else sprintf("Issue : %s = %s", yname, yp),
                    x = "Rapport (référence = 1)", y = NULL, color = NULL) +
      ggplot2::theme_minimal(base_size = 12)
    g
  }

  list(ok = TRUE, metrics = metrics,
       tables = list("OR / RR par paire" = res_df, "Seuils d'interprétation" = seuils_df),
       plotfns = list("Forest plot (OR & RR)" = plot_forest),
       interpretation = interp,
       console = console,
       notes = note)
}

# INTERFACE UTILISATEUR (UI)
mod_qualitative_ui <- function(id) {
  ns <- shiny::NS(id)
  shinydashboard::tabItem(
    tabName = "qualitative",
    hstat_page_tete("qualitative"),
    shiny::fluidRow(
      shinydashboard::box(width = 12, status = "warning", solidHeader = FALSE,
        # Le selecteur de famille vit dans le bandeau (et non dans la boite de
        # configuration).
        shiny::div(style = "max-width:560px;",
          shiny::selectInput(ns("family"), "Famille d'analyse",
            choices = c("Nominale (catégories)" = "nominal",
                        "Ordinale (échelles, Likert)" = "ordinal",
                        "Textuelle (questions ouvertes)" = "textual",
                        "Codage / thématisation (CAQDAS, façon MAXQDA)" = "coding",
                        "Outils (modalités, manquants, recodage, OR/RR)" = "tools"),
            selected = "nominal")))
    ),

    # Atelier de codage qualitatif (CAQDAS) : voir mod_coding.R
    shiny::conditionalPanel(sprintf("input['%s'] == 'coding'", ns("family")),
      mod_coding_ui(ns("coding"))),

    shiny::conditionalPanel(sprintf("input['%s'] != 'coding'", ns("family")),
    shiny::fluidRow(
      shiny::column(4,
        shinydashboard::box(width = 12, title = shiny::tagList(shiny::icon("sliders-h"), " Configuration"),
                   status = "warning", solidHeader = TRUE,

          # NOMINALE
          shiny::conditionalPanel(sprintf("input['%s'] == 'nominal'", ns("family")),
            shiny::radioButtons(ns("nom_mode"), "Type d'analyse",
              choices = c("Une variable" = "uni",
                          "Test Chi² / Multinomial (adéquation)" = "gof",
                          "Tableaux croisés (2 variables)" = "bi",
                          "Choix multiples" = "multi"),
              selected = "uni"),
            shiny::conditionalPanel(sprintf("input['%s'] != 'multi'", ns("nom_mode")),
              shiny::uiOutput(ns("nom_var1_ui"))),
            shiny::conditionalPanel(sprintf("input['%s'] == 'bi'", ns("nom_mode")),
              shiny::uiOutput(ns("nom_var2_ui")),
              shiny::uiOutput(ns("nom_poids_ui"))),
            shiny::conditionalPanel(sprintf("input['%s'] == 'gof'", ns("nom_mode")),
              shiny::div(style = "background:#eef7ee;border-left:3px solid #27ae60;padding:6px 10px;margin-bottom:8px;font-size:12px;",
                shiny::icon("info-circle"),
                " La variable ci-dessus est la variable analysée. Vous pouvez, en option, choisir un facteur X pour tester sa distribution séparément dans chaque groupe."),
              shiny::checkboxInput(ns("gof_use_x"),
                shiny::tagList(shiny::strong("Analyser selon un facteur X (analyse stratifiée)")), value = FALSE),
              shiny::conditionalPanel(sprintf("input['%s'] == true", ns("gof_use_x")),
                shiny::uiOutput(ns("gof_x_ui")),
                shiny::tags$small(style = "display:block;color:#5f6b7a;margin-bottom:6px;", shiny::icon("info-circle"),
                  " Le test de Kruskal-Wallis compare les modalités de X, puis le test de Dunn les range en groupes : deux modalités qui ne partagent aucune lettre diffèrent significativement."),
                shiny::textInput(ns("gof_ordre"),
                  "Ordre des modalités de Y pour Kruskal-Wallis (du plus bas au plus haut, séparées par ;)",
                  placeholder = "automatique"),
                shiny::checkboxInput(ns("gof_kw_protege"),
                  "Protéger les groupes par le test de Kruskal-Wallis", value = TRUE)),
              shiny::radioButtons(ns("gof_method"), "Méthode",
                choiceNames = list(
                  shiny::HTML("<b>Chi² d'ajustement</b> <small style='color:#5f6b7a;'>(chisq.test)</small>"),
                  shiny::HTML("<b>Multinomial exact</b> <small style='color:#5f6b7a;'>(petits effectifs)</small>")),
                choiceValues = list("chisq", "multinomial"),
                selected = "chisq"),
              shiny::radioButtons(ns("gof_props"), "Proportions attendues (H0)",
                choices = c("Équiprobables" = "equal",
                            "Personnalisées" = "custom"),
                selected = "equal"),
              shiny::conditionalPanel(sprintf("input['%s'] == 'custom'", ns("gof_props")),
                shiny::textInput(ns("gof_props_txt"),
                  "Proportions (une par modalité, ordre alphabétique, séparées par virgule)",
                  placeholder = "ex. 0.5, 0.3, 0.2"),
                shiny::uiOutput(ns("gof_levels_hint"))),
              shiny::selectInput(ns("gof_posthoc_adjust"),
                shiny::tagList(shiny::icon("code-branch"), " Post-hoc : ajustement des p-values (groupes homogènes)"),
                choices = c("Bonferroni" = "bonferroni", "Holm" = "holm",
                            "BH (FDR)" = "BH", "BY" = "BY", "Hochberg" = "hochberg",
                            "Hommel" = "hommel", "Aucun" = "none"),
                selected = "bonferroni"),
              shiny::tags$small(style = "color:#5f6b7a;", shiny::icon("info-circle"),
                " Compare chaque paire de modalités (khi-deux sur leurs deux effectifs, selon les proportions attendues) et regroupe en lettres : les modalités partageant une lettre ne diffèrent pas significativement.")),
            shiny::conditionalPanel(sprintf("input['%s'] == 'multi'", ns("nom_mode")),
              shiny::radioButtons(ns("multi_fmt"), "Format des choix multiples",
                choices = c("Colonnes binaires (0/1)" = "binary",
                            "Une colonne (valeurs séparées)" = "sep"),
                selected = "binary"),
              shiny::conditionalPanel(sprintf("input['%s'] == 'binary'", ns("multi_fmt")),
                shiny::uiOutput(ns("multi_cols_ui"))),
              shiny::conditionalPanel(sprintf("input['%s'] == 'sep'", ns("multi_fmt")),
                shiny::uiOutput(ns("multi_sepcol_ui")),
                shiny::textInput(ns("multi_sep"), "Séparateur (regex)", value = "[;,/|]")))),

          # ORDINALE
          shiny::conditionalPanel(sprintf("input['%s'] == 'ordinal'", ns("family")),
            shiny::radioButtons(ns("ord_mode"), "Type d'analyse",
              choices = c("Une variable" = "uni",
                          "Échelle de Likert (multi-items)" = "likert",
                          "Comparaison entre groupes" = "compare",
                          "Corrélation (2 ordinales)" = "corr"),
              selected = "uni"),
            shiny::conditionalPanel(sprintf("input['%s'] == 'uni' || input['%s'] == 'compare' || input['%s'] == 'corr'", ns("ord_mode"), ns("ord_mode"), ns("ord_mode")),
              shiny::uiOutput(ns("ord_var1_ui"))),
            shiny::conditionalPanel(sprintf("input['%s'] == 'compare'", ns("ord_mode")),
              shiny::uiOutput(ns("ord_group_ui"))),
            shiny::conditionalPanel(sprintf("input['%s'] == 'corr'", ns("ord_mode")),
              shiny::uiOutput(ns("ord_var2_ui"))),
            shiny::conditionalPanel(sprintf("input['%s'] == 'likert'", ns("ord_mode")),
              shiny::uiOutput(ns("ord_items_ui"))),
            shiny::uiOutput(ns("ord_levels_ui"))),

          # TEXTUELLE
          shiny::conditionalPanel(sprintf("input['%s'] == 'textual'", ns("family")),
            shiny::uiOutput(ns("txt_var_ui")),
            shiny::sliderInput(ns("txt_topn"), "Nombre d'éléments (top N)", min = 5, max = 50, value = 20, step = 5),
            shiny::sliderInput(ns("txt_ngram"), "Taille des n-grammes", min = 2, max = 4, value = 2, step = 1),
            shiny::sliderInput(ns("txt_topics"), "Nombre de thèmes", min = 2, max = 8, value = 3, step = 1),
            shiny::sliderInput(ns("txt_minchar"), "Longueur min. des mots", min = 2, max = 6, value = 3, step = 1),
            shiny::checkboxInput(ns("txt_stem"),
              shiny::tagList(shiny::strong("Racinisation (stemming)"),
                shiny::br(), shiny::tags$small(style = "color:#5f6b7a;",
                  "Regroupe les formes fléchies d'un même mot (ex. moustiquaire / moustiquaires).")),
              value = TRUE),
            shiny::checkboxInput(ns("txt_nonum"), "Ignorer les chiffres", value = TRUE),
            shiny::textAreaInput(ns("txt_stopwords"),
              "Mots à exclure (personnalisés, séparés par virgule ou espace)",
              value = "", rows = 2,
              placeholder = "ex. enquête, question, réponse")),

          # OUTILS (modalités, manquants, OR/RR)
          shiny::conditionalPanel(sprintf("input['%s'] == 'tools'", ns("family")),
            shiny::radioButtons(ns("tools_mode"), "Outil",
              choices = c("Lister les modalités" = "modal",
                          "Compter les valeurs manquantes (NA)" = "miss",
                          "Recoder les modalités" = "recode",
                          "Odds Ratio / Risque Relatif" = "orrr"),
              selected = "modal"),

            # Modalités / Manquants : sélection multi-variables
            shiny::conditionalPanel(
              sprintf("input['%s'] == 'modal' || input['%s'] == 'miss'", ns("tools_mode"), ns("tools_mode")),
              shiny::uiOutput(ns("tools_vars_ui")),
              shiny::conditionalPanel(sprintf("input['%s'] == 'miss'", ns("tools_mode")),
                shiny::checkboxInput(ns("miss_blank"), "Compter aussi les chaînes vides / blancs comme manquants", value = TRUE))),

            # RECODAGE DES MODALITES.
            shiny::conditionalPanel(sprintf("input['%s'] == 'recode'", ns("tools_mode")),
              shiny::uiOutput(ns("recode_var_ui")),
              shiny::uiOutput(ns("recode_interface_ui")),
              shiny::actionButton(ns("apply_recode"), "Appliquer le recodage",
                                  icon = shiny::icon("wand-magic-sparkles"),
                                  class = "btn-success btn-block"),
              shiny::br(),
              shiny::uiOutput(ns("recode_status"))),

            shiny::conditionalPanel(sprintf("input['%s'] == 'orrr'", ns("tools_mode")),
              shiny::uiOutput(ns("orrr_expo_ui")),
              shiny::uiOutput(ns("orrr_issue_ui")),
              shiny::uiOutput(ns("orrr_expo_lvl_ui")),
              shiny::uiOutput(ns("orrr_issue_lvl_ui")),
              shiny::checkboxInput(ns("orrr_all_pairs"),
                shiny::tagList(shiny::strong("Prendre en compte toutes les modalités"),
                  shiny::br(),
                  shiny::tags$small(style = "color:#5f6b7a;",
                    "Croise chaque modalité de X (vs reste) avec chaque modalité de Y (vs reste). Les choix « exposé + » / « issue + » ci-dessus sont alors ignorés.")),
                value = FALSE),
              shiny::sliderInput(ns("orrr_conf"), "Niveau de confiance", min = 0.80, max = 0.99, value = 0.95, step = 0.01))),

          shiny::hr(),
          shiny::actionButton(ns("run"), "Lancer l'analyse", icon = shiny::icon("play"),
                              class = "btn-warning btn-block"),
          shiny::br(),
          shiny::uiOutput(ns("type_hint"))
        )
      ),
      shiny::column(8,
        shinydashboard::box(width = 12, title = shiny::tagList(shiny::icon("chart-pie"), " Résultats"),
                   status = "warning", solidHeader = TRUE,
          shiny::uiOutput(ns("result_note")),
          shiny::tabsetPanel(id = ns("resultTabs"),
            shiny::tabPanel(shiny::tagList(shiny::icon("chart-bar"), " Graphiques"), shiny::br(),
              shiny::fluidRow(
                shiny::column(6, shiny::uiOutput(ns("graph_selector"))),
                shiny::column(6,
                  shiny::selectInput(ns("plot_palette"), "Palette de couleurs",
                    choices = c(list("Par défaut (du graphique)" = "default"),
                                hstat_palettes_choix(),
                                list("Personnalisée (2 couleurs)" = "custom")),
                    selected = "default"))),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'custom'", ns("plot_palette")),
                shiny::fluidRow(
                  shiny::column(3, colourInput(ns("plot_col_low"), "Couleur basse / 1re", value = "#aed6f1")),
                  shiny::column(3, colourInput(ns("plot_col_high"), "Couleur haute / 2e", value = "#1f618d")))),
              shiny::plotOutput(ns("main_plot"), height = "440px"),
              shiny::br(),
              # Mise en forme interactive du graphique (rapatriée des Tableaux croisés)
              shiny::tags$details(style = "background:#fbfbfd;border:1px solid #e0e0e0;border-radius:6px;padding:10px 14px;margin-bottom:10px;",
                shiny::tags$summary(style = "cursor:pointer;font-weight:bold;color:#8e44ad;",
                  shiny::icon("sliders-h"), " Personnaliser le graphique (mise à jour instantanée)"),
                shiny::br(),
                shiny::fluidRow(
                  shiny::column(3,
                    shiny::tags$strong(shiny::icon("heading"), " Titres"),
                    shiny::textInput(ns("sty_title"), "Titre", placeholder = "Automatique si vide"),
                    shiny::textInput(ns("sty_xlab"), "Titre de l'axe X (horizontal)", placeholder = "Automatique si vide"),
                    shiny::textInput(ns("sty_ylab"), "Titre de l'axe Y (vertical)", placeholder = "Automatique si vide"),
                    shiny::textInput(ns("sty_legend"), "Titre de la légende", placeholder = "Automatique si vide")),
                  shiny::column(3,
                    shiny::tags$strong(shiny::icon("font"), " Tailles (pt)"),
                    shiny::sliderInput(ns("sty_title_size"), "Titre", min = 8, max = 32, value = 16, step = 1),
                    shiny::sliderInput(ns("sty_axis_label_size"), "Titres des axes", min = 6, max = 24, value = 12, step = 1),
                    hstat_axe_titre_ui(ns, "sty_axis"),
                    shiny::sliderInput(ns("sty_axis_text_size"), "Graduations", min = 5, max = 20, value = 10, step = 1),
                    shiny::sliderInput(ns("sty_legend_text_size"), "Légende", min = 5, max = 20, value = 10, step = 1)),
                  shiny::column(3,
                    shiny::tags$strong(shiny::icon("bold"), " Style du texte"),
                    shiny::tags$small(shiny::tags$b(" Titres des axes")),
                    shiny::checkboxInput(ns("sty_axis_title_bold"), "Gras", value = TRUE),
                    shiny::checkboxInput(ns("sty_axis_title_italic"), "Italique", value = FALSE),
                    shiny::tags$small(shiny::tags$b(" Graduations")),
                    shiny::checkboxInput(ns("sty_axis_text_bold"), "Gras", value = FALSE),
                    shiny::checkboxInput(ns("sty_axis_text_italic"), "Italique", value = FALSE)),
                  shiny::column(3,
                    shiny::tags$strong(shiny::icon("adjust"), " Affichage"),
                    shiny::sliderInput(ns("sty_x_rotation"), "Rotation axe X (°)", min = 0, max = 90, value = 45, step = 5),
                    shiny::checkboxInput(ns("sty_show_grid"), "Grille de fond", value = TRUE),
                    shiny::checkboxInput(ns("sty_black_axes"), "Axes en noir", value = FALSE),
                    shiny::checkboxInput(ns("sty_black_ticks"), "Graduations en noir", value = FALSE))),
                shiny::hr(),
                shiny::fluidRow(
                  shiny::column(3,
                    shiny::tags$strong(shiny::icon("text-height"), " Agrandir ou réduire"),
                    shiny::sliderInput(ns("sty_textes_pct"), "Tous les textes (%)",
                                       min = 50, max = 250, value = 100, step = 10),
                    shiny::sliderInput(ns("sty_valeurs_pct"), "Valeurs sur le graphique (%)",
                                       min = 50, max = 300, value = 100, step = 10),
                    shiny::checkboxInput(ns("sty_valeurs"), "Afficher les valeurs", value = TRUE),
                    shiny::checkboxInput(ns("sty_valeurs_gras"), "Valeurs en gras", value = FALSE)),
                  shiny::column(9,
                    shiny::tags$strong(shiny::icon("tags"), " Renommer les modalités affichées"),
                    shiny::uiOutput(ns("sty_libelles")),
                    shiny::uiOutput(ns("sty_libelles_note"))))),
              # LA POLICE DE BASE RESTE HORS DU KIT ICI, et c'est un choix.
              hstat_plot_extras_ui(ns, "sty_",
                                   familles = c("axe", "cles", "marges")),
              # LE KIT D'EXPORT COMMUN : theme, format, taille, DPI, qualite JPEG
              # et compression TIFF, comme les autres graphiques.
              hstat_export_plot_ui(ns, "qDl", width = 9, height = 6)),

            shiny::tabPanel(shiny::tagList(shiny::icon("list-ol"), " Métriques"), shiny::br(),
              DT::DTOutput(ns("metrics_table")),
              shiny::br(),
              shiny::div(class = "callout callout-info",
                shiny::strong(shiny::icon("lightbulb"), " Interprétation"),
                shiny::uiOutput(ns("interpretation")))),
            shiny::tabPanel(shiny::tagList(shiny::icon("table"), " Détails (tableaux)"), shiny::br(),
              shiny::uiOutput(ns("tables_selector")),
              DT::DTOutput(ns("detail_table")),
              shiny::br(),
              shiny::div(style = "background:#eaf4fb;border-left:4px solid #2e86c1;padding:12px;border-radius:6px;",
                shiny::tags$strong(shiny::icon("file-export"), " Exportation des résultats"),
                shiny::br(), shiny::br(),
                shiny::fluidRow(
                  shiny::column(6, shiny::tags$small(shiny::tags$b("Tableau affiché :"))),
                  shiny::column(6, shiny::tags$small(shiny::tags$b("Tous les tableaux :")))),
                shiny::fluidRow(
                  shiny::column(3, shiny::downloadButton(ns("dl_table"), "CSV", class = "btn-info btn-sm btn-block", icon = shiny::icon("file-csv"))),
                  shiny::column(3, shiny::downloadButton(ns("dl_table_xlsx"), "Excel", class = "btn-success btn-sm btn-block", icon = shiny::icon("file-excel"))),
                  shiny::column(3, shiny::downloadButton(ns("dl_all_csv"), "CSV (ZIP)", class = "btn-info btn-sm btn-block", icon = shiny::icon("file-archive"))),
                  shiny::column(3, shiny::downloadButton(ns("dl_all_xlsx"), "Excel", class = "btn-success btn-sm btn-block", icon = shiny::icon("file-excel"))))
              )),
            shiny::tabPanel(shiny::tagList(shiny::icon("terminal"), " Tests (sortie R)"), shiny::br(),
              shiny::uiOutput(ns("console_note")),
              shiny::verbatimTextOutput(ns("console_out")),
              shiny::br(),
              shiny::downloadButton(ns("dl_console"), "Télécharger la sortie (TXT)",
                                    class = "btn-success btn-sm"))
          )
        )
      )
    ))
  )
}

# SERVEUR
mod_qualitative_server <- function(id, values) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Atelier de codage qualitatif (CAQDAS) : module autonome, affiche quand la
    # famille « Codage / thématisation » est selectionnee.
    mod_coding_server("coding", values)

    get_data <- shiny::reactive({
      # Le jeu de travail : nettoye et filtre, comme les autres analyses
      d <- values$filteredData %||% values$cleanData %||% values$data
      shiny::validate(shiny::need(!is.null(d) && nrow(d) > 0,
        "Chargez d'abord un jeu de données dans l'onglet Chargement."))
      as.data.frame(d)
    })
    col_names <- shiny::reactive(names(get_data()))

    # Selecteurs dynamiques de colonnes
    # Une liste reconstruite (autre type d'analyse, recodage) garde le choix fait
    garde <- function(id, choix = col_names())
      hstat_garder_choix(shiny::isolate(input[[id]]), choix)
    output$nom_var1_ui <- shiny::renderUI({
      lab <- if (identical(input$nom_mode, "gof")) "Variable analysée (Y)"
             else if (identical(input$nom_mode, "bi")) "Variable 1"
             else "Variable"
      shiny::selectInput(ns("nom_var1"), lab, choices = col_names(), selected = garde("nom_var1"))
    })
    output$gof_x_ui <- shiny::renderUI({
      ch <- setdiff(col_names(), input$nom_var1 %||% "")
      shiny::selectInput(ns("gof_x"), "Facteur étudié (X, groupes)", choices = ch, selected = garde("gof_x", ch))
    })
    output$nom_var2_ui <- shiny::renderUI(shiny::selectInput(ns("nom_var2"), "Variable 2 (croisement)", choices = col_names(), selected = garde("nom_var2")))
    # Colonne d'effectifs : proposée d'après son nom (Freq, effectif, n...),
    # jamais d'après ses valeurs.
    # Le choix survit a un recodage ou a un filtre, pas au chargement d'un fichier.
    poids_charge <- NULL
    output$nom_poids_ui <- shiny::renderUI({
      d <- get_data()
      num <- names(d)[vapply(d, is.numeric, logical(1))]
      charge <- shiny::isolate(values$resetSignal)
      courant <- if (identical(charge, poids_charge)) shiny::isolate(input$nom_poids)
      poids_charge <<- charge
      shiny::tagList(
        shiny::selectInput(ns("nom_poids"), "Colonne d'effectifs (facultatif)",
                           choices = c("(aucune : une ligne = un individu)" = "__aucun__", num),
                           selected = hstat_garder_choix(courant, c("__aucun__", num),
                                                         hstat_effectif_propose(d) %||% "__aucun__")),
        shiny::tags$small(style = "color:#5f6b7a;",
          "Avec une colonne d'effectifs, la table se construit comme xtabs(Freq ~ Variable1 + Variable2) : chaque ligne compte pour sa valeur."))
    })
    output$gof_levels_hint <- shiny::renderUI({
      d <- get_data(); v <- input$nom_var1
      if (is.null(v) || !(v %in% names(d))) return(NULL)
      lv <- sort(unique(as.character(stats::na.omit(d[[v]]))))
      shiny::tags$small(style = "color:#5f6b7a;",
        shiny::icon("info-circle"),
        trf(" Ordre des modalités : %s (%d proportions attendues).",
                paste(lv, collapse = ", "), length(lv)))
    })
    output$multi_cols_ui <- shiny::renderUI(shiny::selectInput(ns("multi_cols"), "Colonnes binaires des options",
                                                              choices = col_names(), selected = garde("multi_cols"), multiple = TRUE))
    output$multi_sepcol_ui <- shiny::renderUI(shiny::selectInput(ns("multi_sepcol"), "Colonne à valeurs séparées", choices = col_names(), selected = garde("multi_sepcol")))
    output$ord_var1_ui <- shiny::renderUI(shiny::selectInput(ns("ord_var1"), "Variable ordinale", choices = col_names(), selected = garde("ord_var1")))
    output$ord_var2_ui <- shiny::renderUI(shiny::selectInput(ns("ord_var2"), "Variable ordinale 2", choices = col_names(), selected = garde("ord_var2")))
    output$ord_group_ui <- shiny::renderUI(shiny::selectInput(ns("ord_group"), "Variable de groupe", choices = col_names(), selected = garde("ord_group")))
    output$ord_items_ui <- shiny::renderUI(shiny::selectInput(ns("ord_items"), "Items de l'échelle", choices = col_names(), selected = garde("ord_items"), multiple = TRUE))
    output$txt_var_ui <- shiny::renderUI(shiny::selectInput(ns("txt_var"), "Variable textuelle", choices = col_names(), selected = garde("txt_var")))

    # Sélecteurs OUTILS
    output$tools_vars_ui <- shiny::renderUI(
      shiny::selectInput(ns("tools_vars"), "Variables (laisser vide = toutes)",
                         choices = col_names(), selected = garde("tools_vars"), multiple = TRUE))
    output$recode_var_ui <- shiny::renderUI(
      shiny::selectInput(ns("recode_var"), "Variable à recoder", choices = col_names(), selected = garde("recode_var")))
    output$orrr_expo_ui <- shiny::renderUI(
      shiny::selectInput(ns("orrr_expo"), "Variable d'exposition (X)", choices = col_names(), selected = garde("orrr_expo")))
    output$orrr_issue_ui <- shiny::renderUI(
      shiny::selectInput(ns("orrr_issue"), "Variable d'issue (Y)", choices = col_names(), selected = garde("orrr_issue")))
    output$orrr_expo_lvl_ui <- shiny::renderUI({
      if (isTRUE(input$orrr_all_pairs)) return(NULL)
      d <- get_data(); v <- input$orrr_expo
      if (is.null(v) || !(v %in% names(d))) return(NULL)
      lv <- sort(unique(as.character(stats::na.omit(d[[v]]))))
      shiny::selectInput(ns("orrr_expo_lvl"), "Modalité « exposé + »", choices = lv, selected = garde("orrr_expo_lvl", lv))
    })
    output$orrr_issue_lvl_ui <- shiny::renderUI({
      if (isTRUE(input$orrr_all_pairs)) return(NULL)
      d <- get_data(); v <- input$orrr_issue
      if (is.null(v) || !(v %in% names(d))) return(NULL)
      lv <- sort(unique(as.character(stats::na.omit(d[[v]]))))
      shiny::selectInput(ns("orrr_issue_lvl"), "Modalité « issue + »", choices = lv, selected = garde("orrr_issue_lvl", lv))
    })

    # Application du recodage (écrit dans data, cleanData, filteredData)
    recode_msg <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$apply_recode, {
      d <- get_data(); v <- input$recode_var
      if (is.null(v) || !(v %in% names(d))) {
        recode_msg(list(ok = FALSE, msg = "Choisissez une variable à recoder.")); return()
      }
      lv <- recode_levels()
      mapping <- stats::setNames(lv, lv)   # ancienne -> nouvelle (identité par défaut)
      if (length(lv) > HSTAT_RECODE_THRESHOLD) {
        mapping <- hstat_q_recode_lignes(input$recode_table, lv)
      } else {
        for (i in seq_along(lv)) {
          val <- input[[paste0("recode_lvl_", i)]]
          if (!is.null(val) && nzchar(trimws(val))) mapping[[lv[i]]] <- trimws(val)
        }
      }
      apply_map <- function(col) {
        cc <- as.character(col)
        idx <- match(cc, names(mapping))
        out <- ifelse(is.na(idx), cc, mapping[idx])
        out
      }
      n_changed <- 0L
      for (slot in c("data", "cleanData", "filteredData")) {
        dd <- values[[slot]]
        if (!is.null(dd) && v %in% names(dd)) {
          before <- as.character(dd[[v]])
          dd[[v]] <- apply_map(dd[[v]])
          if (identical(slot, "data")) n_changed <- sum(before != as.character(dd[[v]]), na.rm = TRUE)
          values[[slot]] <- dd
        }
      }
      n_new <- length(unique(unname(mapping)))
      recode_msg(list(ok = TRUE,
        msg = trf("Recodage appliqué à « %s » : %d valeur(s) modifiée(s), %d modalité(s) après recodage.",
                      v, n_changed, n_new)))
    })
    output$recode_status <- shiny::renderUI({
      m <- recode_msg(); if (is.null(m)) return(NULL)
      cls <- if (isTRUE(m$ok)) "callout callout-success" else "callout callout-warning"
      ic <- if (isTRUE(m$ok)) "check-circle" else "exclamation-triangle"
      shiny::div(class = cls, style = "font-size:12px;", shiny::icon(ic), " ", m$msg)
    })

    HSTAT_RECODE_THRESHOLD <- 12L   # au-delà : tableau éditable ; sinon menus déroulants
    recode_levels <- shiny::reactive({
      d <- get_data(); v <- input$recode_var
      shiny::req(v %in% names(d))
      sort(unique(as.character(stats::na.omit(d[[v]]))))
    })
    output$recode_interface_ui <- shiny::renderUI({
      lv <- recode_levels()
      if (length(lv) == 0) return(shiny::helpText("Aucune modalité à recoder."))
      if (length(lv) > HSTAT_RECODE_THRESHOLD) {
        # Tableau éditable : une zone de texte "ancienne = nouvelle" par ligne
        default_txt <- paste(sprintf("%s = %s", lv, lv), collapse = "\n")
        shiny::tagList(
          shiny::tags$small(trf("%d modalités (mode tableau éditable). Format : ancienne = nouvelle, une par ligne.", length(lv))),
          shiny::textAreaInput(ns("recode_table"), NULL, value = default_txt,
                               rows = min(20, length(lv) + 1), width = "100%"))
      } else {
        # Menus déroulants : nouvelle valeur libre par modalité
        shiny::tagList(
          shiny::tags$small(trf("%d modalités (mode menus). Saisissez la nouvelle valeur de chaque modalité.", length(lv))),
          lapply(seq_along(lv), function(i) {
            shiny::textInput(ns(paste0("recode_lvl_", i)),
                             label = trf("« %s » devient :", lv[i]), value = lv[i])
          }))
      }
    })

    # Choix manuel de l'ordre des niveaux (ordinale)
    ordre_rendu <- list()
    output$ord_levels_ui <- shiny::renderUI({
      d <- get_data()
      v <- if ((input$ord_mode %||% "uni") == "likert") input$ord_items else input$ord_var1
      if (is.null(v) || length(v) == 0) return(NULL)
      v <- intersect(v, names(d))
      if (!length(v)) return(NULL)
      # Plusieurs items partagent une echelle : tous leurs niveaux y figurent
      niveaux <- function(cols) paste(hstat_q_ordinal_levels(
        trimws(unlist(lapply(cols, function(i) as.character(d[[i]])), use.names = FALSE))), collapse = " ; ")
      # Un ordre saisi reste tant qu'il porte les memes niveaux, ou une partie d'entre
      # eux si la variable n'a pas change : choisir l'autre variable n'y touche pas.
      ordre <- function(id, cols) {
        lu <- shiny::isolate(input[[id]]); lv <- niveaux(cols)
        coupe <- function(z) trimws(strsplit(as.character(z %||% "")[1], ";", fixed = TRUE)[[1]])
        o <- coupe(lu); cle <- list(cols, lv)
        garde_ordre <- setequal(o, coupe(lv)) ||
          (identical(ordre_rendu[[id]], cle) && any(nzchar(o)) && all(o %in% c(coupe(lv), "")))
        ordre_rendu[[id]] <<- cle
        if (garde_ordre) lu else lv
      }
      y <- if (identical(input$ord_mode, "corr")) intersect(input$ord_var2, names(d))
      shiny::tagList(
        shiny::textInput(ns("ord_levels"), "Ordre des niveaux (du plus bas au plus haut, séparés par ;)",
                         value = ordre("ord_levels", v)),
        if (length(y)) shiny::textInput(ns("ord_levels_y"),
          "Ordre des niveaux de la variable 2 (du plus bas au plus haut, séparés par ;)", value = ordre("ord_levels_y", y)))
    })

    # Indice de type detecte
    output$type_hint <- shiny::renderUI({
      d <- get_data()
      fam <- input$family %||% "nominal"
      v <- switch(fam, "nominal" = input$nom_var1, "ordinal" = input$ord_var1, "textual" = input$txt_var)
      if (is.null(v) || !(v %in% names(d))) return(NULL)
      tp <- hstat_q_detect_type(d[[v]])
      cols <- c(nominale = "#16a085", ordinale = "#8e44ad", textuelle = "#e67e22",
                numerique = "#2980b9", binaire = "#5f6b7a")
      shiny::div(style = sprintf("margin-top:8px;padding:8px 10px;border-radius:6px;background:%s;color:white;font-size:12px;",
                                 cols[hstat_sans_accents(tp)]),
        shiny::icon("magic"), trf(" Type détecté pour \"%s\" : %s", v, toupper(tp)))
    })

    # Calcul de l'analyse
    result <- shiny::eventReactive(input$run, {
      d <- get_data()
      fam <- input$family %||% "nominal"
      ordre_lu <- function(txt) {
        o <- unique(trimws(strsplit(as.character(txt %||% "")[1], ";", fixed = TRUE)[[1]]))
        o <- o[!is.na(o) & nzchar(o)]
        if (length(o)) o
      }
      lv_order <- ordre_lu(input$ord_levels)

      res <- tryCatch({
        if (fam == "nominal") {
          mode <- input$nom_mode %||% "uni"
          if (mode == "gof") {
            shiny::validate(shiny::need(input$nom_var1 %in% names(d), "Choisissez une variable."))
            props <- NULL
            if (identical(input$gof_props, "custom") && nzchar(trimws(input$gof_props_txt %||% ""))) {
              # Accepte "0.5, 0.3, 0.2", "0.5 0.3 0.2" ou "0,5 ; 0,3 ; 0,2"
              toks <- strsplit(trimws(input$gof_props_txt), "[;[:space:]]+")[[1]]
              if (length(toks) == 1) toks <- strsplit(toks, ",")[[1]]
              toks <- gsub("[,;]+$", "", toks)          # separateurs traines
              toks <- gsub(",", ".", toks, fixed = TRUE) # decimale francaise
              props <- suppressWarnings(as.numeric(toks[nzchar(toks)]))
              shiny::validate(shiny::need(length(props) > 0 && !anyNA(props),
                "Proportions attendues illisibles : nombres séparés par des virgules ou espaces (ex. 0.5, 0.3, 0.2)."))
            }
            if (isTRUE(input$gof_use_x) && !is.null(input$gof_x) &&
                input$gof_x %in% names(d) && !identical(input$gof_x, input$nom_var1)) {
              hstat_q_gof_stratified(d[[input$nom_var1]], d[[input$gof_x]],
                                     yname = input$nom_var1, xname = input$gof_x,
                                     expected_props = props,
                                     method = input$gof_method %||% "chisq",
                                     posthoc_adjust = input$gof_posthoc_adjust %||% "bonferroni",
                                     ordre = trimws(strsplit(hstat_texte_client(input$gof_ordre), ";", fixed = TRUE)[[1]]),
                                     kw_proteger = !isFALSE(input$gof_kw_protege))
            } else {
              hstat_q_gof_analysis(d[[input$nom_var1]], input$nom_var1,
                                   expected_props = props,
                                   method = input$gof_method %||% "chisq",
                                   posthoc_adjust = input$gof_posthoc_adjust %||% "bonferroni")
            }
          } else if (mode == "uni") {
            shiny::validate(shiny::need(input$nom_var1 %in% names(d), "Choisissez une variable."))
            hstat_q_nominal_univariate(d[[input$nom_var1]], input$nom_var1)
          } else if (mode == "bi") {
            shiny::validate(shiny::need(input$nom_var1 %in% names(d) && input$nom_var2 %in% names(d), "Choisissez 2 variables."))
            pw <- input$nom_poids
            pw <- if (is.null(pw) || identical(pw, "__aucun__") || !(pw %in% names(d))) NULL else pw
            hstat_q_nominal_bivariate(d[[input$nom_var1]], d[[input$nom_var2]], input$nom_var1, input$nom_var2,
                                      poids = if (is.null(pw)) NULL else d[[pw]], poids_nom = pw)
          } else {
            if ((input$multi_fmt %||% "binary") == "binary") {
              shiny::validate(shiny::need(length(input$multi_cols) >= 2, "Choisissez au moins 2 colonnes binaires."))
              hstat_q_multiple_choice(d, cols = input$multi_cols, var_name = "Choix multiples")
            } else {
              shiny::validate(shiny::need(input$multi_sepcol %in% names(d), "Choisissez la colonne."))
              hstat_q_multiple_choice(d, sep_col = input$multi_sepcol, sep = input$multi_sep %||% "[;,/|]")
            }
          }
        } else if (fam == "ordinal") {
          mode <- input$ord_mode %||% "uni"
          if (mode == "uni") {
            shiny::validate(shiny::need(input$ord_var1 %in% names(d), "Choisissez une variable."))
            hstat_q_ordinal_univariate(d[[input$ord_var1]], input$ord_var1, levels_order = lv_order)
          } else if (mode == "likert") {
            shiny::validate(shiny::need(length(input$ord_items) >= 2, "Choisissez au moins 2 items."))
            hstat_q_likert_scale(d[, input$ord_items, drop = FALSE], levels_order = lv_order)
          } else if (mode == "compare") {
            shiny::validate(shiny::need(input$ord_var1 %in% names(d) && input$ord_group %in% names(d), "Choisissez variable et groupe."))
            hstat_q_ordinal_compare(d[[input$ord_var1]], d[[input$ord_group]], levels_order = lv_order,
                                    xname = input$ord_var1, gname = input$ord_group)
          } else {
            shiny::validate(shiny::need(input$ord_var1 %in% names(d) && input$ord_var2 %in% names(d), "Choisissez 2 variables."))
            hstat_q_ordinal_compare(d[[input$ord_var1]], d[[input$ord_var2]], levels_order = lv_order,
                                    xname = input$ord_var1, gname = input$ord_var2, second_ordinal = TRUE,
                                    levels_order_y = ordre_lu(input$ord_levels_y))
          }
        } else if (fam == "textual") {
          shiny::validate(shiny::need(input$txt_var %in% names(d), "Choisissez une variable textuelle."))
          extra_sw <- if (nzchar(trimws(input$txt_stopwords %||% "")))
            strsplit(input$txt_stopwords, "[,;[:space:]]+")[[1]] else NULL
          hstat_q_text_analysis(d[[input$txt_var]], input$txt_var,
                                min_char = input$txt_minchar %||% 3,
                                top_n = input$txt_topn %||% 20,
                                n_gram = input$txt_ngram %||% 2,
                                n_topics = hstat_borne_client(input$txt_topics, 3, 2, 8),
                                stem = isTRUE(input$txt_stem),
                                remove_numbers = isTRUE(input$txt_nonum),
                                extra_stopwords = extra_sw)
        } else {
          tmode <- input$tools_mode %||% "modal"
          vars <- input$tools_vars
          if (is.null(vars) || length(vars) == 0) vars <- names(d)
          if (tmode == "modal") {
            hstat_q_list_modalities(d, vars = vars)
          } else if (tmode == "miss") {
            hstat_q_missing_summary(d, vars = vars,
                                    treat_blank_as_na = isTRUE(input$miss_blank))
          } else if (tmode == "orrr") {
            shiny::validate(shiny::need(input$orrr_expo %in% names(d) && input$orrr_issue %in% names(d),
                                        "Choisissez les variables d'exposition et d'issue."))
            hstat_q_or_rr_analysis(d[[input$orrr_expo]], d[[input$orrr_issue]],
                                   xname = input$orrr_expo, yname = input$orrr_issue,
                                   x_expose = input$orrr_expo_lvl, y_issue = input$orrr_issue_lvl,
                                   conf = hstat_borne_client(input$orrr_conf, 0.95, 0.80, 0.99),
                                   all_pairs = isTRUE(input$orrr_all_pairs))
          } else {
            list(ok = FALSE, notes = "Le recodage s'applique avec le bouton « Appliquer le recodage ».")
          }
        }
      }, error = function(e) list(ok = FALSE, notes = hstat_err_fr(e)))
      # Ce que l'analyse a lu : identifie les modalites renommees sur le graphique.
      # Seuls comptent les selecteurs du mode lance, jamais ceux d'un mode masque.
      lus <- switch(fam,
        nominal = switch(input$nom_mode %||% "uni",
          uni = "nom_var1", bi = c("nom_var1", "nom_var2"),
          gof = c("nom_var1", if (isTRUE(input$gof_use_x)) "gof_x"),
          if ((input$multi_fmt %||% "binary") == "binary") "multi_cols" else "multi_sepcol"),
        ordinal = switch(input$ord_mode %||% "uni",
          uni = "ord_var1", likert = "ord_items", compare = c("ord_var1", "ord_group"),
          c("ord_var1", "ord_var2")),
        textual = "txt_var",
        c("tools_mode", if (identical(input$tools_mode, "orrr")) c("orrr_expo", "orrr_issue")))
      res$variables <- list(values$resetSignal, fam, lapply(lus, function(i) input[[i]]))
      res
    })

    output$result_note <- shiny::renderUI({
      r <- result()
      if (is.null(r)) return(NULL)
      if (!isTRUE(r$ok))
        return(shiny::div(class = "callout callout-warning", shiny::icon("exclamation-triangle"), " ", r$notes %||% "Analyse impossible."))
      shiny::div(class = "callout callout-success", style = "font-size:12px;",
                 shiny::icon("check-circle"), " ", r$notes %||% "Analyse effectuée.")
    })

    # Graphiques
    output$graph_selector <- shiny::renderUI({
      r <- result(); if (is.null(r) || !isTRUE(r$ok) || length(r$plotfns) == 0) return(NULL)
      shiny::selectInput(ns("which_plot"), "Choisir un graphique", choices = names(r$plotfns), width = "350px")
    })
    plot_brut <- shiny::reactive({
      r <- result(); shiny::req(isTRUE(r$ok), length(r$plotfns) > 0)
      wp <- input$which_plot %||% names(r$plotfns)[1]
      fn <- r$plotfns[[wp]]; if (is.null(fn)) fn <- r$plotfns[[1]]
      fn()
    })
    # Renommage des modalites. L'identifiant d'un champ porte les variables
    # analysees, la variable et la modalite : le nom suit la modalite d'un graphique
    # a l'autre, et ne passe jamais a la modalite homonyme d'une autre variable.
    modalites <- shiny::reactive(hstat_q_modalites(plot_brut()))
    lib_remise <- shiny::reactiveVal(0)
    shiny::observeEvent(input$sty_lib_reset, lib_remise(lib_remise() + 1))
    lib_id <- function(v, niveau)
      paste0("sty_lib_", rlang::hash(list(result()$variables, lib_remise(), v, niveau)))
    renommage <- shiny::reactive({
      m <- modalites()
      lapply(stats::setNames(names(m), names(m)), function(v) {
        niv <- m[[v]]$niveaux
        et <- vapply(niv, function(n) trimws(hstat_texte_client(input[[lib_id(v, n)]])), character(1))
        r <- hstat_etiquettes_x(niv, et)
        structure(r[r != niv], collisions = attr(r, "collisions"))
      })
    })
    output$sty_libelles <- shiny::renderUI({
      r <- result()
      m <- if (!is.null(r) && isTRUE(r$ok) && length(r$plotfns)) modalites() else list()
      if (!length(m))
        return(shiny::tags$small(style = "color:#5f6b7a;",
          "Lancez une analyse : les modalités du graphique affiché se renomment ici."))
      titre <- c(horizontal = "Modalités de l'axe horizontal", vertical = "Modalités de l'axe vertical",
                 legende = "Éléments de la légende")
      reste <- HSTAT_Q_LIBELLES_MAX
      blocs <- lapply(names(m), function(v) {
        niv <- utils::head(m[[v]]$niveaux, reste)
        reste <<- reste - length(niv)
        if (!length(niv)) return(NULL)
        shiny::tagList(
          shiny::tags$small(shiny::tags$b(titre[[m[[v]]$place]])),
          shiny::fluidRow(lapply(niv, function(n) {
            id <- lib_id(v, n)
            shiny::column(4, shiny::textInput(ns(id),
              shiny::tags$span(`data-hstat-notranslate` = "1", n),
              value = shiny::isolate(input[[id]]) %||% "", placeholder = "Nouveau nom"))
          })))
      })
      shiny::tagList(
        shiny::tags$small(style = "color:#5f6b7a;",
          "Seul le graphique change : les données et les tableaux gardent les noms d'origine. Un champ vide garde le nom affiché."),
        shiny::br(), blocs,
        shiny::actionButton(ns("sty_lib_reset"), "Rétablir les noms d'origine",
                            icon = shiny::icon("undo"), class = "btn-sm"))
    })
    output$sty_libelles_note <- shiny::renderUI({
      r <- result(); shiny::req(isTRUE(r$ok), length(r$plotfns) > 0)
      col <- unique(unlist(lapply(renommage(), attr, "collisions")))
      trop <- sum(lengths(lapply(modalites(), `[[`, "niveaux"))) - HSTAT_Q_LIBELLES_MAX
      shiny::tagList(
        if (length(col)) shiny::div(class = "callout callout-warning",
          trf("Nom déjà porté par une autre modalité, laissé de côté : %s.", paste(col, collapse = ", "))),
        if (trop > 0) shiny::tags$small(trf("%d modalité(s) de plus ne sont pas listées ici.", trop)))
    })
    # Rendus meme caches : ouvrir le panneau replie ne previent pas Shiny.
    shiny::outputOptions(output, "sty_libelles", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "sty_libelles_note", suspendWhenHidden = FALSE)

    current_plot <- shiny::reactive({
      p <- plot_brut()
      p <- hstat_q_apply_palette(p, input$plot_palette %||% "default",
                                 input$plot_col_low %||% "#aed6f1",
                                 input$plot_col_high %||% "#1f618d")
      k_textes <- hstat_borne_client(input$sty_textes_pct, 100, 50, 250) / 100
      p <- hstat_q_renommer(p, renommage())
      p <- hstat_q_valeurs(p, k_textes * hstat_borne_client(input$sty_valeurs_pct, 100, 50, 300) / 100,
                           montrer = !isFALSE(input$sty_valeurs), gras = isTRUE(input$sty_valeurs_gras))
      # LE THEME DU KIT D'EXPORT.
      th <- input$qDlTheme %||% "minimal"
      if (inherits(p, "ggplot") && !identical(th, "minimal"))
        p <- p + viz_get_theme(th, base_size = 12)
      # Mise en forme interactive : lit tous les curseurs sty_* -> re-rendu live
      hstat_q_apply_style(p, list(
        title = hstat_texte_client(input$sty_title), xlab = hstat_texte_client(input$sty_xlab),
        ylab = hstat_texte_client(input$sty_ylab), legend = hstat_texte_client(input$sty_legend),
        echelle_textes = k_textes,
        title_size = input$sty_title_size %||% 16,
        axis_label_size = input$sty_axis_label_size %||% 12,
        axis_title_wrap = isTRUE(input$sty_axisTitreRetour %||% TRUE),
        axis_title_align = input$sty_axisTitreAlign %||% "0.5",
        axis_text_size = input$sty_axis_text_size %||% 10,
        legend_text_size = input$sty_legend_text_size %||% 10,
        axis_title_bold = input$sty_axis_title_bold %||% TRUE,
        axis_title_italic = input$sty_axis_title_italic %||% FALSE,
        axis_text_bold = input$sty_axis_text_bold %||% FALSE,
        axis_text_italic = input$sty_axis_text_italic %||% FALSE,
        x_rotation = input$sty_x_rotation %||% 45,
        show_grid = input$sty_show_grid %||% TRUE,
        black_axes = input$sty_black_axes %||% FALSE,
        black_ticks = input$sty_black_ticks %||% FALSE)) +
        # LE KIT SE POSE EN DERNIER : un theme complet remplace tout ce qui
        # precede.
        hstat_plot_extras_theme(
          hstat_plot_extras_lire(input, "sty_",
                                 familles = c("axe", "cles", "marges")))
    })
    output$main_plot <- shiny::renderPlot({
      p <- current_plot(); shiny::req(!is.null(p)); p
    })
    output$qDlDl <- hstat_export_plot_handler(input, "qDl",
                                              function() current_plot(),
                                              "graphique_qualitatif")

    # Metriques
    output$metrics_table <- DT::renderDT({
      r <- result(); shiny::req(isTRUE(r$ok), !is.null(r$metrics))
      DT::datatable(r$metrics, rownames = FALSE, options = list(dom = "t", pageLength = 50))
    })
    output$interpretation <- shiny::renderUI({
      r <- result(); if (is.null(r) || !isTRUE(r$ok)) return(NULL)
      shiny::tags$ul(lapply(r$interpretation, function(t) shiny::tags$li(t)))
    })

    # Sorties console R (tests statistiques au format classique)
    output$console_note <- shiny::renderUI({
      r <- result()
      if (is.null(r) || !isTRUE(r$ok) || is.null(r$console)) {
        shiny::div(class = "callout callout-info",
          shiny::icon("info-circle"),
          " Les sorties au format console R (khi-deux avec effectifs théoriques et résidus, test exact de Fisher, V de Cramér avec IC, OR/RR, corrélations de rangs) sont disponibles pour les analyses bivariées : croisement de deux variables, OR/RR et comparaisons ordinales.")
      } else {
        shiny::div(class = "callout callout-success",
          shiny::icon("terminal"),
          " Présentation identique à la console R : directement citable dans un rapport ou vérifiable dans R.")
      }
    })
    output$console_out <- shiny::renderText({
      r <- result(); shiny::req(isTRUE(r$ok), !is.null(r$console))
      paste(r$console, collapse = "\n")
    })
    output$dl_console <- shiny::downloadHandler(
      filename = function() paste0("tests_qualitatifs_", Sys.Date(), ".txt"),
      content = hstat_contenu_sur(function(file) {
        r <- result()
        writeLines(if (isTRUE(r$ok) && !is.null(r$console)) r$console else
                   "Aucune sortie console pour cette analyse.", file, useBytes = TRUE)
      }))

    # Tableaux detailles
    output$tables_selector <- shiny::renderUI({
      r <- result(); if (is.null(r) || !isTRUE(r$ok) || length(r$tables) == 0) return(NULL)
      shiny::selectInput(ns("which_table"), "Choisir un tableau", choices = names(r$tables), width = "350px")
    })
    current_table <- shiny::reactive({
      r <- result(); shiny::req(isTRUE(r$ok), length(r$tables) > 0)
      wt <- input$which_table %||% names(r$tables)[1]
      tb <- r$tables[[wt]]; if (is.null(tb)) tb <- r$tables[[1]]
      tb
    })
    output$detail_table <- DT::renderDT({
      tb <- current_table(); shiny::req(!is.null(tb))
      d <- DT::datatable(tb, rownames = FALSE, filter = "top",
                         options = list(pageLength = 15, scrollX = TRUE))
      nom <- attr(tb, "hstat_total")
      if (!is.null(nom))
        d <- DT::formatStyle(DT::formatStyle(d, ncol(tb), fontWeight = "bold"), 1, target = "row",
                             fontWeight = DT::styleEqual(nom, "bold"))
      d
    })
    output$dl_table <- shiny::downloadHandler(
      filename = function() paste0("tableau_", .safe_name(input$which_table %||% "resultat"),
                                   "_", Sys.Date(), ".csv"),
      content = hstat_contenu_sur(function(file)
        hstat_ecrire_csv(current_table(), file, row.names = FALSE, fileEncoding = "UTF-8")))

    output$dl_table_xlsx <- shiny::downloadHandler(
      filename = function() paste0("tableau_", .safe_name(input$which_table %||% "resultat"),
                                   "_", Sys.Date(), ".xlsx"),
      content = hstat_contenu_sur(function(file) {
        tb <- current_table(); shiny::req(!is.null(tb))
        hstat_ecrire_classeur(file, stats::setNames(list(tb), input$which_table %||% "Tableau"))
      }))

    output$dl_all_csv <- shiny::downloadHandler(
      filename = function() paste0("tableaux_qualitatifs_", Sys.Date(), ".zip"),
      content = hstat_contenu_sur(function(file) {
        r <- result(); shiny::req(isTRUE(r$ok), length(r$tables) > 0)
        tmp <- tempfile("qexport"); dir.create(tmp)
        paths <- character(0)
        for (nm in names(r$tables)) {
          f <- file.path(tmp, paste0(.safe_name(nm), ".csv"))
          hstat_ecrire_csv(r$tables[[nm]], f, row.names = FALSE, fileEncoding = "UTF-8")
          paths <- c(paths, f)
        }
        # métriques + interprétation jointes
        if (!is.null(r$metrics)) {
          fm <- file.path(tmp, "00_metriques_interpretees.csv")
          hstat_ecrire_csv(r$metrics, fm, row.names = FALSE, fileEncoding = "UTF-8")
          paths <- c(fm, paths)
        }
        # utils::zip exige un binaire zip externe, souvent absent sous Windows :
        # on privilegie le package 'zip' (autonome), avec repli sur utils::zip.
        if (requireNamespace("zip", quietly = TRUE)) {
          zip::zipr(file, paths)
        } else {
          utils::zip(file, paths, flags = "-j9X")
        }
      }))

    output$dl_all_xlsx <- shiny::downloadHandler(
      filename = function() paste0("resultats_qualitatifs_", Sys.Date(), ".xlsx"),
      content = hstat_contenu_sur(function(file) {
        r <- result(); shiny::req(isTRUE(r$ok))
        sheets <- list()
        if (!is.null(r$metrics)) sheets[["Métriques"]] <- r$metrics
        for (nm in names(r$tables)) sheets[[substr(nm, 1, 31)]] <- r$tables[[nm]]
        hstat_ecrire_classeur(file, sheets)
      }))
  })
}
