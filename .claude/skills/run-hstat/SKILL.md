---
name: run-hstat
description: Lancer, démarrer, piloter, tester ou prendre des captures d'écran de l'application Shiny HStat (run, start, launch, drive, screenshot, smoke test). À charger pour vérifier une modification dans l'application réelle — ouvrir des onglets, cliquer les boutons, lancer des analyses (ANOVA, ACP, DL50, ML…), basculer en thème sombre — ou pour installer R et ses paquets dans un conteneur sans accès à CRAN.
---

# Lancer et piloter HStat

HStat est une application Shiny (paquet R). On la lance **depuis les sources**
avec `serve.sh` (R en arrière-plan sur `127.0.0.1:4848`), puis on la pilote
avec `driver.js`, un script Playwright qui charge un jeu d'essai, ouvre les
onglets, clique, lance des analyses réelles, relève les erreurs et prend des
captures. Tous les chemins ci-dessous partent de la racine du dépôt.

## Prérequis (conteneur Ubuntu, CRAN injoignable)

```sh
bash .claude/skills/run-hstat/install-deps.sh
```

Il installe R 4.3 et ~90 paquets `r-cran-*` par apt, puis une trentaine de
paquets absents d'apt depuis le miroir CRAN de GitHub (`github.com/cran/<p>`),
dans l'ordre des dépendances. Relancé, il ne refait que ce qui manque
(27 s quand tout est déjà là) ; la durée sur une machine vierge n'a pas été
chronométrée, comptez plusieurs minutes. Restent absents, et c'est
connu : `duckdb`, `DescTools`, `rcompanion`, `xgboost`, `torch` (4 tests
sautés, chemins hors-mémoire et MLP torch non exercés).

Playwright et Chromium sont préinstallés dans l'environnement :
`require('playwright')` marche depuis n'importe quel dossier.

## Lancer (chemin agent)

```sh
bash .claude/skills/run-hstat/serve.sh start        # attend que la page réponde (16 à 32 s mesurés)
node .claude/skills/run-hstat/driver.js tour --tabs accueil,load,explore,tests --out /tmp/hstat-shots
bash .claude/skills/run-hstat/serve.sh stop
```

Journal du serveur : `/tmp/hstat-4848.log`. Un autre port : `serve.sh start 4949`
puis `--url http://127.0.0.1:4949/`.

### Commandes du pilote

| Commande | Ce qu'elle fait |
|---|---|
| `tour [--tabs a,b] [--click]` | charge `essai.csv`, ouvre chaque onglet, compte erreurs, tableaux et figures, capture `<out>/<onglet>.png`. `--click` clique chaque bouton d'action visible (sauf ceux qui effacent) et rapporte `boutons_cliqués`. |
| `analyses [--tabs tests,ml]` | analyses réelles : tests (normalité, ANOVA, Kruskal, Welch, ART), post-hoc, radar (Visualisation), ACP, régressions linéaire et logistique, DL50, ML, seuils, diversité, sélection génétique. Capture `<out>/analyse-<onglet>.png`. |
| `eval "<expr JS>"` | évalue une expression dans la page et l'imprime en JSON. |

Options : `--data <csv>` ou `--data none`, `--out <dossier>` (défaut
`/tmp/hstat-shots`), `--full` (page entière), `--dark` (thème sombre),
`--url`. Sortie : une ligne `ok` / `ÉCHEC` par onglet, `rapport.json` dans
`<out>`, code de sortie 1 si une sortie est en erreur, une notification
d'erreur apparaît, la session se perd ou la page lève une exception.

Onglets : `accueil load explore clean filter descriptive visualization
corrélation tests multiple multivariate genetique qualitative yield threshold
diversity epidemio dl50 timeseries ml dl design dosage cite`.

Durées mesurées : `tour` sur 7 onglets ≈ 1 min 25 ; `analyses` complet ≈ 3 min ;
`tour --tabs tests --click` (36 boutons) ≈ 2 min 35. **Regardez les captures** :
un `ok` dit seulement qu'aucune erreur n'a été relevée.

Exemple de vérification ciblée :

```sh
node .claude/skills/run-hstat/driver.js eval "({onglets: document.querySelectorAll('.sidebar-menu a[data-value]').length, connecte: Shiny.shinyapp.isConnected()})" --data none
```

## Appel direct (sans l'application)

Le calcul vit dans `R/utils.R` et les modules `R/mod_*.R` ; ils se chargent
seuls, sans Shiny :

```sh
Rscript -e 'e <- new.env(); sys.source("R/utils.R", e); print(e$hstat_p_txt(1e-20))'
Rscript -e 'e <- new.env(); for (f in c("R/utils.R", setdiff(list.files("R", "^mod_.*[.]R$", full.names = TRUE), "R/utils.R"))) sys.source(f, e); cat(length(ls(e)), "objets\n")'
```

## Tests

```sh
Rscript -e 'r <- as.data.frame(testthat::test_file("tests/testthat/test-hstat.R", desc = "Visualisation : la variable Y proposee est la premiere colonne numerique hors X", reporter = "silent")); print(r[, c("test","nb","failed","error")])'
Rscript -e 'r <- as.data.frame(testthat::test_dir("tests/testthat", reporter = "silent", stop_on_failure = FALSE)); cat(nrow(r), "tests,", sum(r$failed), "échecs\n")'
```

`desc =` doit être le titre exact du test. La suite complète prend plusieurs
minutes : lancez-la en arrière-plan. Les serveurs de module se testent par
`shiny::testServer()` dans la suite.

## Chemin humain

`Rscript -e 'shiny::runApp("inst/app/HStat.R", launch.browser = TRUE)'`, ou,
paquet installé, `HStat::run_hstat()`. Inutile sans écran.

## Pièges

- **La première session compile l'application** (préchauffage) : le port
  s'ouvre en 16 à 32 s, la page complète peut demander une minute de plus. Le
  pilote attend jusqu'à 180 s ; n'insérez pas de `sleep` fixe, attendez que
  `<html>` perde la classe `shiny-busy` (fonction `idle()`).
- **Les entrées du menu sont repliées par section** : `page.click` sur un lien
  du menu échoue (« not visible »). Le pilote passe par
  `jQuery(a).trigger('click')`.
- **Téléverser ne charge pas** : après `setInputFiles('#file', …)`, il faut
  cliquer `#loadData`.
- **Les listes sont selectize ou bootstrap-select** : le `<select>` d'origine
  est caché. Posez une valeur par `el.selectize.setValue()` ou
  `jQuery(el).selectpicker('val', …)` (fonction `poser()`).
- **Identifiants de module préfixés** (`tests-responseVar`, `ml-mlRun`,
  `dl50-colDose`) ; les analyses multivariées ne le sont pas (`pcaVars`,
  `pcaRun`) et n'affichent leur configuration qu'après
  `window.mvSelectMethod('<titre exact>', 'quanti')`.
- **Une fenêtre modale laissée ouverte** rend tous les clics suivants « non
  cliquables » : le pilote la referme après chaque clic.
- **`--click` saute les boutons d'un bloc replié** (`<details>` fermé : jeu
  intégré, fusion de fichiers) et clique sans attendre de navigation
  (`noWaitAfter`) : sans cela « Appliquer les Types » ressortait « non
  cliquable » alors que le clic passe. Épidémiologie rend un refus attendu
  (« Choisissez au moins une issue ») : aucune issue n'est choisie d'office.
- **`--click` ne clique que le sous-onglet visible** : un onglet dont les
  boutons sont dans d'autres sous-onglets (Doses & dilutions, Exploration)
  rapporte `boutons_cliqués=0` sans défaut.
- **Les avertissements sont attendus** sur `essai.csv` (valeurs manquantes
  voulues, colonne au nom hostile `Rdt <b>2023</b> & co`) : seules les
  notifications d'erreur font échouer.
- **Statistiques de diffusion** : la page charge GoatCounter, que le mandataire
  refuse (`ERR_TUNNEL_CONNECTION_FAILED` en console). Le pilote intercepte ces
  requêtes pour qu'aucun signal ne parte d'un essai automatique.
- **Thème sombre** : `window.hstatSetTheme('dark')`, mémorisé dans
  `localStorage` (chaque lancement du pilote repart d'un profil neuf).

## Dépannage

| Symptôme | Cause, remède |
|---|---|
| `E: Unable to locate package r-cran-algdesign` | absent d'apt : il vient du miroir GitHub (déjà dans `install-deps.sh`) |
| `dlnm`, `Deriv`, `treemapify` refusent de s'installer | la version courante de `dlnm` exige R ≥ 4.4, celle de `Deriv` R ≥ 4.5, celle de `ggfittext` (pour treemapify) ggplot2 ≥ 3.5 : versions épinglées `dlnm@2.4.7`, `Deriv@4.1.6`, `ggfittext@0.10.2` |
| `ÉCHEC` d'un paquet du miroir sur « gfortran: command not found » | `gfortran` est dans la ligne apt (PMCMRplus porte du Fortran) |
| `serve.sh` rend « R s'est arrêté » | lire `/tmp/hstat-4848.log` : le plus souvent un paquet absent ; relancer `install-deps.sh` |
| pilote : `Timeout … waiting for selector .sidebar-menu` | serveur pas lancé ou encore en compilation : `serve.sh status` doit rendre 200 |
| `ÉCHEC` avec seulement `ERR_TUNNEL_CONNECTION_FAILED` | une ressource externe refusée par le mandataire ; ajouter son hôte à `page.route` dans `driver.js` |
