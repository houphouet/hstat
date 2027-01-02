# HStat — conventions du dépôt

## Version : à faire évoluer à CHAQUE modification

Toute modification du code entraîne une montée de `Version:` dans `DESCRIPTION`,
dans le même commit que le changement. Jamais de commit de code sans bump.

Règle appliquée depuis le début du projet (cf. historique de `DESCRIPTION`) :

| Nature du changement | Incrément | Exemple |
|---|---|---|
| Nouvelle fonctionnalité, nouvelle analyse, nouveau module (`feat:`) | **mineur** | `0.6.0` → `0.7.0` |
| Correction, refactorisation, nettoyage, doc (`fix:`, `chore:`, `docs:`) | **correctif** | `0.5.1` → `0.5.2` |

### Le numéro n'est écrit qu'à un seul endroit

`DESCRIPTION` est la source unique de vérité. **Ne jamais recopier un numéro de
version ailleurs**, pas même en repli d'un `tryCatch` : un repli codé en dur ne
se met pas à jour et finit par mentir (la citation est restée bloquée sur
`0.2.3` alors que le paquet était en `0.7.1`).

Tout affichage de la version passe par `hstat_version()` (`Utils.R`), qui
résout dans cet ordre :

1. `utils::packageVersion("HStat")` — quand HStat est installé comme paquet ;
2. le champ `Version:` de `DESCRIPTION` lu sur disque — quand l'application
   tourne **depuis les sources** (`runApp("inst/app")`, déploiement du dossier
   sur shinyapps.io…), cas où `packageVersion()` échoue ;
3. `"0.0.0"` en dernier recours — volontairement invalide, pour qu'un numéro
   absent se voie au lieu de passer pour une vraie version.

`hstat_pkg_year()` suit la même logique pour l'année de citation.
Dans `inst/CITATION`, utiliser l'objet `meta` fourni par R (`meta$Version`).

**Seule exception : `README.md`.** C'est du markdown statique, il ne peut pas
lire `DESCRIPTION` : son bloc de citation porte donc le numéro en dur et doit
être mis à jour à la main à chaque montée de version. Un test échoue si les deux
divergent — le README était resté bloqué sur `0.6.0` alors que le paquet était
en `0.7.4`.

Même problème, même remède pour la section **« Project structure »** : rien ne
la met à jour quand un fichier arrive ou disparaît, et elle avait dérivé —
cinq fichiers réels manquants (le workflow de CI, `CLAUDE.md`,
`R/_disable_autoload.R`, `mod_report.R`, `hstat-session.js`) et un fichier
inexistant listé (`tests/test-hstat.R`). Une documentation qui **invente** un
fichier est pire qu'une documentation absente : on le cherche. Un test
reconstitue l'arbre du README et le compare à `git ls-files` dans les deux
sens ; il a été vérifié comme échouant sur chacune des deux dérives.

Note : `packageVersion()` lève une **erreur** quand le paquet est absent, mais
`packageDate()` un **avertissement** — il faut `suppressWarnings()` en plus du
`tryCatch()`, sinon l'onglet de citation pollue la console à chaque rendu.

### Les auteurs non plus ne s'écrivent qu'à un seul endroit

Signalé à l'écran, sur le message que `library(HStat)` affiche :

```
  KOUADIO, Houphouet (2026). HStat : Application Shiny interactive pour
  l'analyse statistique. Version 1.7.1.
```

`DESCRIPTION` en déclare pourtant **deux** (`Authors@R`). La liste vivait en
**trois exemplaires**, et elle avait dérivé — exactement comme la citation était
restée bloquée sur `0.2.3` :

| Site | Auteurs nommés |
|---|---|
| `DESCRIPTION` (`Authors@R`) | les deux |
| `inst/CITATION` | les deux |
| `README.md` | les deux |
| **`R/zzz.R`** (message de démarrage) | **un seul** |
| **`hstat_citation()`** (onglet « Citer HStat ») | **un seul, dans les six styles** |

Le second est le plus coûteux : c'est la phrase que l'utilisateur **recopie dans
sa publication** — texte, APA, Vancouver, Markdown, BibTeX, RIS. Rien ne l'y
contredit, et une citation incomplète ne se corrige plus une fois l'article paru.

`hstat_pkg_auteurs()` (`R/utils.R`) résout dans le même ordre que
`hstat_version()` : paquet installé, puis `DESCRIPTION` lu sur disque. **Aucun
repli codé en dur** — un nom écrit là serait exactement la copie qu'on retire.
Faute de `DESCRIPTION` lisible, la citation garde sa **forme** et porte
« Auteurs indisponibles », comme le `0.0.0` volontairement invalide de
`hstat_version()` : un champ d'auteurs vide se recopierait sans qu'on le remarque.

Cinq décisions, chacune testée :

1. **`Authors@R` est du code R, et on l'évalue comme R le fait lui-même** —
   `citation()` ne s'y prend pas autrement. L'évaluation se fait sous l'espace de
   noms de `utils`, où vivent `person()` et `c()` : par `globalenv()`, un objet de
   l'utilisateur nommé `person` masquerait la fonction. C'est l'inverse du choix
   fait pour `hstat_donnees_r()`, qui a *besoin* du chemin de recherche parce que
   `data()` y évalue des fichiers de données écrits en script.
2. **Un nom sans famille n'est pas un oubli.** `person("Claude Code")` range le
   nom d'un seul tenant dans `given`, et `family` vaut `character(0)`. Le prendre
   pour un prénom rendrait « Code, Claude » — un auteur qui n'existe pas, et
   parfaitement plausible dans une bibliographie.
3. **BibTeX réordonne ce qu'il croit composé.** « Claude Code » ressortirait
   « Code, C. » dans la bibliographie composée : un nom d'un seul tenant est donc
   **accoladé**, ce qui dit à BibTeX de le prendre tel quel.
4. **Le séparateur du dernier auteur n'est pas celui des autres**, et il change
   avec le style : « & » en texte, « , & » en APA, « , » en Vancouver, « and » en
   BibTeX. D'où deux arguments et non un.
5. **Le RIS porte une ligne `AU` par auteur.** Une seule ligne les rendrait comme
   un auteur unique au nom à rallonge — et c'est cette ligne-là que les
   gestionnaires de références recopient.

Les initiales se prennent sur **chaque** prénom, trait d'union compris :
« Jean-Pierre » donne « J.-P. » et non « J. ». Et APA termine sa liste d'auteurs
par un point : l'initiale le porte déjà (« KOUADIO, H. »), un nom d'un seul tenant
non — le poser sans condition doublerait le premier cas.

#### Ce que le message de démarrage recopiait en plus

Il résolvait **aussi** la version et l'année de son côté, avec ses propres
`tryCatch`, alors que `hstat_version()` et `hstat_pkg_year()` le font depuis
toujours. Il reprend désormais la phrase entière de `hstat_citation("text")` et
la replie par `strwrap()` : une coupe posée à la main tomberait au mauvais
endroit dès le troisième auteur.

`inst/CITATION`, lui, **ne peut pas appeler le socle** : `readCitationFile()` le
lit pendant l'installation, avant que l'espace de noms de HStat soit chargeable.
C'est donc la *mise en forme* qui y est réécrite, jamais les noms — et le repli
sur `meta$Author` couvre le cas où `Authors@R` manque. Sans auteur résolvable,
l'entrée est émise **sans** champ `author` plutôt qu'avec un nom inventé :
`@Manual` n'exige que son titre, et `citation("HStat")` ne tombe pas.

#### `parse(text = NULL)` lit stdin, et sous `R --file=` stdin c'est le script

Le défaut le plus coûteux de ce lot, et il ne ressemble pas à un défaut : le
travail « Suite testthat » de la CI a échoué avec **zéro test en échec**.

```
Error in df$passed : object of type 'closure' is not subsettable
Calls: cat -> sprintf
```

`df` résolvait vers `stats::df` — l'affectation `df <- as.data.frame(res)`, une
ligne plus haut dans le script du travail, **avait disparu**. Localement la même
suite rendait 6185 assertions, 0 échec.

La cause est dans le chemin dégradé du nouveau `inst/CITATION` :
`parse(text = meta[["Authors@R"]])` sur un champ **absent**. `parse(text = NULL)`
ne rend pas une expression vide — `text` étant nul, l'appel retombe sur son
`file = ""` par défaut, c'est-à-dire sur **`stdin()`**, qui sous `R --file=` *est*
le script en cours de lecture. Les lignes suivantes sont avalées.

Mesure minimale, stdin fermé sur `/dev/null` :

```r
x <- parse(text = NULL)
cat("APRES\n")            # ← cette ligne disparaît
cat("SUIVANTE\n")         # ← celle-ci s'affiche
```

Le champ est donc **vérifié avant d'être analysé** — caractère, longueur 1, non
`NA`, non vide — et le repli sur `meta$Author` l'est de même. Un paquet sans
`Authors@R` suffisait à l'atteindre.

**L'assertion tourne dans un sous-processus, et c'est la seule forme qui la rende
visible.** Dans la suite, l'avalement ne fait échouer aucun test : il emporte le
script qui les compte. Un marqueur posé *après* l'appel est présent ou absent, ce
qui distingue les deux codes — mutation vérifiée, deux échecs sans la garde,
aucun avec.

#### Deux fausses pistes, et toutes deux annoncées comme la cause

Il faut les écrire, parce que chacune paraissait établie :

1. **`capture.output(..., type = "message")`.** Le test du message de démarrage
   l'employait, et détourner le flux des messages au milieu d'une suite qui a son
   propre détournement est une vraie maladresse — corrigée en
   `withCallingHandlers`, qui lit le message à la source. Mais **ce n'était pas la
   cause** : le défaut s'est reproduit à l'identique après correction.
2. **Le double `close()` de `tools:::.parse_CITATION_file()`.** Sa branche
   multi-octets fait `con <- file(...)`, `on.exit(close(con))`, `parse(con)` —
   or `parse()` ferme déjà la connexion, si bien que le `close()` de sortie en
   referme une seconde, donc celle qui occupe désormais le même numéro. Le
   mécanisme existe bel et bien dans R ; il n'était **pas** à l'œuvre ici, et
   `readCitationFile()` marche parfaitement une fois la garde posée.

Ce qui a tranché n'est aucune relecture, c'est la **bissection** : `origin/main`
rend son résumé sur la forme exacte du script de la CI, la branche le perd ; puis
le filtre `desc =` de `test_file()` ramène le défaut à **un seul test** ; puis un
corps de test piloté par une variable d'environnement le ramène à **une seule
ligne**. Trois mesures, chacune en quelques secondes, là où deux hypothèses
plausibles avaient coûté deux cycles de CI.

#### L'assertion d'origine ne gardait rien

`expect_true(grepl("KOUADIO|houphouet", v, ignore.case = TRUE))` ne demandait
qu'**un** auteur : elle passait sur le défaut, et sur les six styles à la fois.
Les attentes sont désormais **lues dans `DESCRIPTION`** — les écrire dans le test
en ferait la quatrième copie — et le test exige d'abord qu'il y ait **plus d'un
auteur** : sur un paquet à auteur unique, une liste codée en dur passerait tout
autant. C'est la même règle que « une donnée d'essai doit rendre la différence
mesurable ».

Le message de démarrage se vérifie sur le **message rendu**, pas sur son source :
`.onAttach` est extrait de `R/zzz.R` et évalué seul — `utils::globalVariables()`
au premier niveau n'a de sens qu'à la construction du paquet, et c'est pour cela
que le pont écarte ce fichier. Chercher `hstat_citation(` dans le source ne
garderait rien : un appel dont la valeur serait jetée passerait, comme il l'a
fait pour `hstat_apply_plot_opts()`.

Enfin un balayage barre le retour d'une copie : aucun nom d'auteur de
`DESCRIPTION` ne doit apparaître dans le **code** des sources — commentaires
retirés par l'analyseur, sinon ceux qui documentent ce défaut se signaleraient
eux-mêmes. `README.md` reste la seule exception, la même que pour le numéro de
version, et le contrôle de cohérence de la CI — qui ne comparait que la version —
compare désormais les deux. Il porte sur le **bloc de citation** et non sur le
fichier entier : la section « Authors » nomme les auteurs elle aussi, si bien
qu'un auteur retiré de la citation y passerait inaperçu. Vérifié comme échouant
sur un README amputé de son second auteur.

Au passage, `hstat_citation()` affectait un `orcid` qu'**aucun** style ne lisait :
une variable morte, le critère du code mort de ce dépôt. Elle est retirée ;
l'ORCID voyage dans le `comment` d'`Authors@R`, à un appel de là si un style
vient à le demander.

## Structure

Le code vit dans `R/` — c'est le code du **paquet**. `inst/app/` ne garde que ce
qui **agit** au démarrage :

- `R/utils.R` — le socle : fonctions de calcul et utilitaires partagés
- `R/mod_*.R` — les **20 modules** Shiny (accueil, tests, visualisation, ML, DL,
  qualitatif, diversité écologique, etc.), UI et serveur
- `inst/app/Utils.R` — le pont : charge le socle, puis effets de bord de
  démarrage (locale, installation des paquets, aiguillages d'interface)
- `inst/app/UX.R` — définit `ui` (tous les onglets)
- `inst/app/app_server.R` — définit `server` ; contient les analyses multivariées
- `inst/app/HStat.R` — point d'entrée : le pont, `UX.R`, `app_server.R`, puis
  `shinyApp(ui, server)`

Corollaire : une fonction utilisée à la fois par l'UI et le serveur doit être
définie dans `R/utils.R`, pas dans le corps de `server`.

### L'ordre de `source()` n'existe plus, et c'était le but

`HStat.R` sourçait quinze modules **dans un ordre qui devait être tenu à la
main** : `mod_ai.R` avant ceux qui appellent `hstat_ai_*`, `mod_coding.R` avant
`mod_qualitative.R` (dont l'UI appelle `mod_coding_ui()`). Deux tests gardaient
ces rangs. Ils gardaient mal : rien n'empêchait un module ajouté plus tard de se
glisser au mauvais endroit, et l'erreur — « could not find function
mod_coding_ui » — serait tombée au démarrage, loin de sa cause.

Les modules étant dans `R/`, ce sont des **définitions** : toutes en place avant
qu'aucune ne soit appelée. Les deux tests gardent désormais l'inverse de ce
qu'ils gardaient — qu'aucune ligne `source("mod_*.R")` ne revienne dans
`HStat.R`. En réintroduire une remettrait la contrainte sans le garde-fou.

Le chargeur (`.hstat_charger_socle`) **balaie le dossier** : `utils.R` d'abord
par lisibilité, le reste par ordre alphabétique. Un module ajouté demain est
chargé sans qu'on y pense — et le banc de tests, qui balaie le même dossier, le
prend de même. Avant, il en nommait quatre ; un cinquième portant une fonction
de calcul serait resté invisible, et ses tests auraient échoué sur « could not
find function », loin de la cause.

### Qualifier les appels : quatre pièges, tous constatés

Le code du paquet appelle **toujours** `pkg::fn()`, ou passe par un
**aiguillage** de l'application. Sans cela, il dépend de ce que `library()` a
attaché — et un paquet installé mais **non attaché** le fait tomber (constaté en
intégration continue sur « could not find function updatePickerInput »).

La réécriture est mécanique, faite aux positions rendues par l'analyseur de R.
Elle a produit quatre défauts, chacun d'une famille différente, chacun gardé par
un test :

1. **Un nom de paquet peut recouvrir une fonction locale.**
   `hstat_ai_reglages_ui()` définit chez elle `id <- function(s) ns(...)`. Le
   balayage n'a vu qu'un appel inconnu, l'a trouvé exporté par dplyr, et a écrit
   `dplyr::id("url")`. Rien ne lève au chargement : le défaut n'apparaît qu'à
   **l'affichage de l'onglet**, sur « id() is defunct ». Deux autres du même
   genre (`VIM::prepare()`, `mclust::sim()`), tous deux des réactifs.
   Le critère est la **portée**, pas la coïncidence de nom : `httr::timeout(timeout)`
   est juste — la locale y porte une valeur, pas une fonction.

2. **Un nom de paquet de base peut être masqué par un paquet d'interface.**
   L'envers du précédent. `box` est dans `graphics` : tenu pour « connu », il
   reste non qualifié, et sans `library(shinydashboard)` attaché
   `box(title = ..., status = ...)` appelle `graphics::box` et lève « plot.new
   has not been called yet ». **Toute** l'interface cesse de se construire, pour
   un nom de trois lettres.

3. **Un nom exporté n'est pas qualifiable pour autant.** `.data` est bien
   exporté par ggplot2, mais c'est un **pronom**, remplacé par le masque de
   données à l'évaluation. Écrit `ggplot2::.data[[x]]`, il est évalué tout de
   suite et lève « Can't subset `.data` outside of a data mask context » — donc
   tout graphique bâti sur un nom de colonne variable, c'est-à-dire le cas
   général.

4. **Une fonction passée en argument n'est pas un appel.**
   `do.call(tagList, els)` porte un simple `SYMBOL` : la qualification des
   appels ne le voit pas, et le nom résout par le chemin de recherche. Même
   chose pour `tags$div(...)` — `tags` est un objet de shiny, pas une fonction.

Bénéfice mesurable : `UX.R` construit désormais `ui` avec **shiny seul**
attaché. Le test des identifiants dupliqués, qui se *skippait* depuis toujours
faute de pouvoir bâtir l'interface, s'exécute enfin — et un test sauté ressemble
à un test qui passe.

### Un paquet optionnel s'appelle par son aiguillage, jamais par son nom

`hstat_installer_replis_ui()` (`R/utils.R`) pose `withSpinner`, `plotlyOutput`,
`ggplotly`, `layout`, `config`, `renderPlotly`, `colourInput`, `pickerInput`,
`radioGroupButtons`, `updatePickerInput`, `rank_list` et `element_markdown` :
**toujours définis**, soit vers le paquet, soit vers un équivalent de base.

Treize appels écrivaient pourtant `shinycssloaders::withSpinner(...)`,
`colourpicker::colourInput(...)` ou `shinyWidgets::pickerInput(...)` en dur. Ces
paquets sont **optionnels** : absents, l'appel lève, l'UI du module ne se
construit pas, et `HStat.R` remplace **toute** l'application par sa page de
secours — pour un indicateur d'attente manquant. Le repli existait sous le même
nom, à un préfixe près. Un test balaie le dépôt ; `R/utils.R` en est exclu,
c'est lui qui **pose** les aiguillages.

#### `ggtext` : vingt-quatre appels, et un repli qui devait tenir l'ordre

Le douzième aiguillage est arrivé après les onze autres, et il frappait plus
tard : **vingt-quatre** appels écrivaient `ggtext::element_markdown(...)` en
dur, dans sept modules. Ceux-là ne touchent pas la construction de l'interface
mais le **tracé** — l'application démarre, et c'est le graphique qui tombe, un
onglet à la fois.

`hstat_axe_titre()` portait la même faute sous une forme plus retorse : sa garde
disait « si ggtext manque, se replier » et se repliait sur
`ggtext::element_markdown()`, c'est-à-dire sur le paquet qu'elle venait de
constater manquant.

**Le repli reprend l'ordre de `element_markdown`, il ne délègue pas à `...`.**
Les deux signatures divergent dès la troisième position :

```
element_markdown(family, face, size,   colour, …)
element_text    (family, face, colour, size,   …)
```

Un repli écrit `function(...) ggplot2::element_text(...)` échangerait donc
**taille et couleur** sur tout appel positionnel — sans lever, sans avertir :
un titre de 13 points ressortirait de la couleur « 13 ». Les appels du dépôt
nomment tous leurs arguments, mais un repli qui ne tient que par la discipline
des appelants n'en est pas un. Une mutation le vérifie.

Ce qui se perd sans ggtext, c'est le rendu markdown lui-même — le gras d'un
`**mot**` reste écrit avec ses étoiles. C'est précisément ce qu'aucun
équivalent de base ne peut rendre ; tout le reste (police, style, taille,
couleur, alignement, angle, interligne, marge) est porté à l'identique, et un
graphique complet se construit, se rend **et s'exporte** sans le paquet.

`ggtext` est nommé dans la liste de la CI : son absence ne fait plus tomber le
graphique, mais elle laisserait la branche markdown non testée — et un test qui
n'exerce plus rien ressemble à un test qui passe.

#### Le balayage des aiguillages passe par l'analyseur, pas par la ligne

Cherché dans le texte, il signalait `UX.R:461` — un commentaire **JavaScript**
dans une chaîne R, que `.hstat_code_lignes()` ne peut pas retirer puisque ce
n'est pas un commentaire R. Un balayage qui crie au loup finit désactivé.

Il y gagne au passage en portée : la version textuelle exigeait la parenthèse
ouvrante et manquait donc `sapply(x, plotly::ggplotly)`, où le nom est passé en
**valeur**. Un aiguillage contourné de cette façon serait tout aussi mort.

#### Les aiguillages se posent une fois, à l'amorce de la suite

Sept tests les posaient chacun de leur côté. Comme `hstat_installer_replis_ui()`
écrit dans `globalenv()`, le **premier** à s'exécuter servait tous les suivants :
un test dépendait donc de l'ordre des autres — exactement ce que l'amorce dit
d'éviter pour l'attachement de shiny. Ils sont posés au même endroit, et pour la
même raison.

### L'onglet « Interprétation & aide à la décision » a été retiré

Demandé, et fait en entier : l'entrée de menu portait **sept** onglets
(interprétation par un modèle de langue, analyse recommandée, profil des
variables, journal de reproductibilité, rapport automatique, diagnostic de
qualité des données, résultats captés). Les sept sont partis.

**Ce qui reste de `R/mod_ai.R`, c'est le moteur d'inférence seul** — la table
des fournisseurs, les trois protocoles, le diagnostic de disponibilité et le
panneau de réglages. Il n'est pas orphelin : `mod_coding.R` s'en sert pour
pré-remplir un livre de codes et pré-coder un corpus. Le fichier garde donc son
nom, mais plus qu'un rôle sur les deux qu'il portait.

**Et le registre de capture est parti avec.** C'est le point qui demandait le
plus d'attention, parce qu'il ne se voyait pas depuis l'onglet : vingt-deux
appels à `hstat_ai_capture()` déposaient dans `values$aiHistory`, réparti sur
dix-sept fichiers. L'onglet supprimé était son **seul lecteur** — le journal et
le rapport y puisaient, et ils sont partis avec lui. Les laisser en place aurait
laissé vingt-deux écritures vers un registre que plus personne ne relit,
c'est-à-dire exactement le code mort que ce dépôt traque : on le corrige en
croyant corriger une analyse. Le test du bandeau de guidage barre désormais leur
retour, au même titre que les `aihint_*`.

Quatre `observeEvent` sont partis entiers, et pas seulement leur appel :
`mod_filter`, `mod_clean` et `mod_explore` calculaient un diagnostic de qualité
qui n'alimentait que la capture ; `mod_design` mettait en forme son calcul de
puissance pour la même raison. Un observateur qui calcule et ne publie rien est
la même faute sous une autre forme.

Sont partis avec l'onglet, tous dans `R/mod_ai.R` : le registre
(`hstat_ai_capture`, `hstat_ai_as_table`, `hstat_ai_context_text`), le profil
(`hstat_data_profile`, `.hstat_reco_*`), la recommandation déterministe
(`hstat_reco_analyses`, `hstat_reco_verdict`), le diagnostic de qualité
(`hstat_data_quality*`, `HSTAT_QUALITE_*`), le journal (`hstat_rlog_*`),
l'interprétation (`hstat_ai_interpret_*`), les deux convertisseurs de rendu — et
`R/mod_report.R` en entier, dont `mod_ai_server` était l'unique appelant.
`aiContext` et `aiHistory` quittent `hstat_valeurs_initiales()`, qui est la
source unique de l'état de session.

`rmarkdown` ne servait qu'au rapport : il quitte les `Suggests`, la liste
d'installation au démarrage et celle de la CI. `knitr` et `base64enc` restent —
le second incorpore encore les images de l'onglet Visualisation.

**Ce que la suppression coûte, et il faut le savoir avant de la regretter :** il
n'y a plus de script R reconstituant la session, plus de rapport Word/PDF/HTML
assemblé depuis les analyses, et plus de recommandation d'analyse. Les analyses
elles-mêmes ne changent pas d'une virgule — rien de tout cela n'entrait dans un
calcul.

### Ne jamais brancher sur une statistique non calculable

Un test statistique rend `NA` ou `NaN` dès que ses données sont dégénérées
(variance nulle, matrice singulière, effectifs vides). `if (p < 0.05)` lève
alors « missing value where TRUE/FALSE needed » et fait tomber **toute** la
sortie, pas seulement la ligne concernée. Passer par `hstat_p_verdict()`
(`Utils.R`), qui rend trois états — `significatif` / `non significatif` /
`indeterminable` — et traiter le troisième explicitement. Un test barre la
route à toute nouvelle condition `if (... $p.value < ...)` non gardée.

### Un `tryCatch` autour d'une boucle emporte toute la sortie

Le principe est le même que pour les statistiques non calculables, mais la
portée est plus large. Dans `mod_tests.R`, le `tryCatch` de l'ANOVA enveloppe
**toute la boucle sur les variables** : une seule variable à résidus constants
faisait tomber l'ANOVA de *toutes* les autres.

Deux appels y étaient exposés — `shapiro.test()` lève « all 'x' values are
identical », et `car::leveneTest()` « contrasts can be applied only to factors
with 2 or more levels » quand les valeurs ajustées ne donnent qu'un niveau.
Chaque diagnostic est donc gardé séparément, comme le fait déjà l'onglet des
résidus (`sd(...) < 1e-10`) : l'ANOVA survit, seul le diagnostic manquant
disparaît.

Règle : quand un `tryCatch` couvre une boucle, tout ce qui peut lever à
l'intérieur doit être gardé au niveau de l'itération.

### FactoMineR : les coordonnées peuvent n'être qu'un vecteur

Dès qu'un résultat ne comporte qu'un seul axe, FactoMineR renvoie ses
coordonnées comme un **vecteur nu** et non une matrice : `ncol()` vaut `NULL`
et `coord[, 1:2]` échoue sur « incorrect number of dimensions ». Le cas est
courant, pas exotique : toute AFC croisant une variable **binaire** (sexe,
oui/non, avant/après) produit une table dont la plus petite dimension vaut 2,
donc un seul axe. Passer systématiquement par `hstat_coord_mat()` (`Utils.R`)
avant d'indexer. Un test le vérifie sur l'ensemble du dépôt.

### Un réglage déclaré mais masqué n'existe pas

Le panneau « Options du graphique » des comparaisons post-hoc portait **treize**
réglages dans un `div(style = "display:none;")` : largeur et hauteur d'export,
limites de l'axe X, taille et style du sous-titre et sa position, styles des
graduations X et Y, styles de la légende, taille des clés. Le serveur les
lisait, ils agissaient sur le graphique — et l'utilisateur ne pouvait pas les
atteindre. Un test échoue désormais sur tout `display:none` dans `mod_tests.R`,
et vérifie que chaque réglage lu par le serveur est bien déclaré dans
l'interface.

Un réglage était même déclaré **et** masqué **et** jamais lu (`legendKeySize`) :
il est maintenant branché sur `legend.key.height`.

Le panneau est organisé en cartes colorées (`.hstat_opt_section()`), une
couleur par famille. Ce n'est pas de la décoration : quarante contrôles gris
d'affilée ne se parcourent pas.

#### Et un réglage lu mais jamais utilisé n'existe pas non plus

C'est le cas le plus trompeur des trois, parce que le code *a l'air* branché.
`legendKeySize` était déclaré, masqué **et** jamais lu ; d'autres étaient lus et
inemployés. Le test exige donc **les trois** conditions pour chaque option :
déclarée `ns("x")` dans l'interface, lue `input$x` **dans le réactif du
graphique**, et la variable locale employée au moins une fois de plus que son
affectation.

#### La boîte des options est une boîte, pas un repli

Les options vivaient repliées **dans** l'onglet « Graphique », au bas de la
colonne de résultats : quarante réglages dans une colonne étroite, à déplier à
chaque fois. Elles occupent désormais une `box` de largeur 12 **sous** la
configuration de l'analyse — on les voit, on les atteint, et le graphique reste
visible au-dessus pendant qu'on les règle.

#### Un réglage se lit à côté de ce qu'il règle

Deux déplacements, tous deux demandés à l'écran, tous deux de la même famille
que « la taille de l'étiquette de seuil vivait deux onglets plus loin que la
valeur du seuil » :

- **« Valeurs portées sur le graphique » vit sous « Titres et libellés ».** Ce
  sont les mêmes textes — le titre, les libellés d'axes, les moyennes écrites
  sur les barres — et la carte des valeurs se trouvait deux colonnes plus loin,
  entre les tailles et les styles.
- **Le chi² d'adéquation vit sous « Tests paramétriques ».** Il occupait une
  **colonne à lui**, posée après la rangée des trois familles de tests : il
  retombait donc au bas de la *première* colonne (les réglages), à l'opposé des
  boutons de test. C'est désormais un `div` de la colonne du milieu, exactement
  comme « Comparaison à une norme » l'est de la colonne de droite.

Le test qui garde la seconde règle porte sur l'**arbre** de l'interface, pas sur
l'ordre des lignes du fichier : une colonne porte les tests paramétriques *et*
le chi², sans porter les non-paramétriques. Sans cette dernière condition, la
boîte entière — elle aussi une colonne, de largeur 12 — satisferait la première
quelle que soit la disposition.

#### Le style se choisit par niveau, et il voyage par deux chemins

Le panneau post-hoc réglait le style des **graduations** en bloc (« Graduations
X », « Graduations Y » : normal, gras, italique, gras + italique). Un essai
comporte pourtant une modalité qu'on veut distinguer des autres — le témoin, la
référence, la modalité retenue — et rien ne permettait de la mettre en gras
seule. L'éditeur de l'axe X, qui portait déjà l'ordre et les étiquettes, porte
donc aussi **un style par niveau**.

`hstat_etiquettes_x_style()` (`R/utils.R`) pose le style en **plotmath** —
`bold()`, `italic()`, `bolditalic()` —, seule forme que `ggsave` rende dans un
fichier. Deux pièges, tous deux constatés ailleurs dans le dépôt :

1. **« plain » reste une chaîne**, jamais `bquote(plain(.(lab)))`. Plotmath rend
   le texte dans sa police mathématique, où l'espace disparaît et la parenthèse
   se décale : un nom de traitement en ressortirait déformé alors que
   l'utilisateur n'a demandé **aucun** style.
2. **Le plotmath ne survit pas à `ggplotly`** — il le déparse, et l'axe
   afficherait `bold("T1")` en toutes lettres. Le rendu interactif rejoue donc
   les mêmes styles en HTML (`hstat_html_style_label()`), comme le fait déjà le
   module des seuils. Les niveaux et leurs styles voyagent **avec la figure**,
   en attributs : un détour par `values` ferait réinvalider le rendu à chaque
   tracé.

Le même style porte deux noms dans le dépôt : `bold.italic` (celui de ggplot2,
donc de `HSTAT_FONT_STYLES`) et `bolditalic` (celui du plotmath). Les deux
fonctions connaissent les deux — n'en connaître qu'un rendait le niveau en texte
nu à l'écran alors que l'export sortait bien en gras italique, soit **deux
images différentes pour un même réglage**.

Enfin, **l'étiquette et le style passent par une seule `scale_x_discrete()`**.
Deux appels ne s'ajoutent pas : le second **remplace** le premier en
avertissant, si bien que le gras effacerait les noms choisis — ou l'inverse,
selon l'ordre. Le libellé y est résolu **par rupture** (`match` sur le niveau)
et non par position : une échelle peut n'afficher qu'une partie des niveaux, et
un décalage donnerait le gras — ou le nom — de la modalité voisine.

#### Un trait d'axe se demande, il ne s'efface jamais

Les thèmes les plus employés ici (« minimal », « clair ») ne tracent **aucun**
trait d'axe : la figure flotte sur sa grille, ce qui passe mal à l'impression
d'un rapport. Le trait se demande donc, avec sa couleur (**noir** par défaut,
le réglage attendu d'une figure publiée) et son épaisseur — « gras » n'est pas
un oui/non, c'est un trait dont on choisit la force, jusqu'à 3.

Décoché, le réglage ne pose **rien**. Un `element_blank()` en repli effacerait
les axes d'un thème qui les trace de lui-même (« classique ») sans que personne
l'ait demandé : le réglage retirerait alors ce qu'il prétend ajouter.

#### L'inclinaison des libellés est un angle, pas un oui/non

La case « libellés X inclinés à 45° » ne laissait le choix qu'entre 0 et 45 :
onze noms de traitement se chevauchent encore à 45°, et une étiquette courte n'a
aucune raison d'être penchée. Deux curseurs couvrent **0 à 90°**, X et Y.

Piège : **l'inclinaison commande aussi l'alignement**. Une étiquette penchée doit
finir *sous* sa graduation (`hjust = 1`), une étiquette droite se centre. Les
choisir séparément décalait le texte d'un demi-libellé dès qu'on revenait à 0.

#### Dix-neuf valeurs figées devenues des réglages

Opacité (`0.7` en six endroits), contour des barres (`"black"`), couleur des
lettres CLD (`"red"`), taille des points (`4`), largeur et couleur des
moustaches (`0.2`, `"black"`), décimales des moyennes portées (`2`), position du
titre (`hjust = 0.5`), position de la légende (`"right"`), grilles majeure et
mineure. Le contour passe par `hstat_barre_style()`, la même aide que les seuils
d'efficacité : `colour = NA` **efface** le contour au lieu de l'omettre, et la
règle n'est écrite qu'à un endroit.

**Les listes de choix sont déclarées une fois** — `HSTAT_FONT_STYLES`,
`HSTAT_THEMES_GG`, `HSTAT_PALETTES_QUALI`, `HSTAT_PALETTES_DEGRADE`. La liste
des styles était recopiée treize fois. Deux tests gardent ces listes : un thème
absent du `switch` de `viz_get_theme()` retomberait en silence sur « minimal »,
et un nom de palette inconnu de RColorBrewer ferait tomber **tout** le
graphique — pour le seul utilisateur qui aurait choisi cette entrée.

Les palettes qualitatives viennent en premier et sont vérifiées comme telles
(`brewer.pal.info$category == "qual"`) : un dégradé sur des groupes sans ordre
naturel suggère une progression qui n'existe pas.

### Un téléchargement d'image ne renvoie jamais de HTML

Un `content =` de `downloadHandler` qui **lève**, ou qui se termine **sans
avoir écrit** le fichier, fait renvoyer à Shiny sa page d'erreur HTML. Le
navigateur l'enregistre sous le nom demandé : on croit tenir un PNG, on ouvre
du HTML. Signalé à l'écran.

Quatre causes réelles, toutes trouvées dans le dépôt :

1. **Une fonction hors de portée.** `mod_descriptive.R` appelait
   `calculate_dimensions_from_dpi()`, définie dans le corps de `server` — donc
   **jamais visible depuis un module**. Le téléchargement du graphique
   descriptif n'a jamais pu produire autre chose qu'une page d'erreur.
2. **Un `return()` avant d'écrire** (export multivarié générique, sans analyse
   lancée).
3. **Un `validate(need(...))` dans le `content`** (nuage de mots, carte
   conceptuelle) : il interrompt le contenu comme une erreur.
4. **Un handler qui n'écrit rien du tout** (« rapport complet » des post-hoc).

`hstat_ecrire_image()` (`Utils.R`) est le seul chemin d'écriture : elle ouvre
le périphérique du format demandé, trace, et **garantit qu'un fichier valide
existe au retour** — à défaut de graphique, une image portant le motif. Une
image qui explique vaut mieux qu'un fichier qu'aucun logiciel n'ouvre.

`hstat_img_fmt()` normalise le format (`jpg` → `jpeg`, `html` → `png`) et sert
aussi à composer le **nom** du fichier : c'est son extension que Shiny traduit
en type MIME. Ne pas fixer `contentType` à la main — il serait évalué à la
construction du handler, hors contexte réactif.

### Une ellipse de confiance suppose une covariance inversible

`stat_conf_ellipse()` (ggpubr, appelé par `fviz_*` avec
`ellipse.type = "confidence"`) s'arrête sur « valeur manquante là où
TRUE/FALSE est requis » — un facteur d'échelle `NA` — dans trois cas, et tous
se rencontrent : **moins de trois individus** dans le groupe, une **coordonnée
constante**, ou des points **parfaitement alignés**. Le message ne nomme ni le
groupe ni la cause.

`hstat_ellipse_ok()` vérifie **avant** de demander les ellipses et **nomme** les
groupes fautifs. Là où c'est possible (couche `stat_ellipse` maison), seuls les
groupes exploitables sont tracés au lieu de perdre la couche entière.

### Analyses multivariées : ggplot2 d'abord, puis les réglages

Les graphiques d'individus, de variables et les biplots imposaient leur propre
habillage — `ggtheme = theme_minimal()` en dur à chaque appel de `fviz_*`,
`theme_minimal(base_size = 12)` dans les graphiques maison, points à 2,4,
tracés à 0,7, texte à 12 — de sorte que **le rendu d'origine de ggplot2 était
inatteignable**. On devait défaire avant de faire.

Les valeurs de départ sont désormais celles de ggplot2 (`HSTAT_GG_POINT_SIZE`
1,5 ; `HSTAT_GG_LINEWIDTH` 0,5 ; `HSTAT_GG_BASE_SIZE` 11 ; `HSTAT_GG_LABEL_PT`
11), et le thème se choisit — `"gg"` par défaut, l'ancien habillage restant
disponible sous `"hstat"`. Corollaire : `HSTAT_LBL_PT_MIN` descend de 12 à 11,
sans quoi le défaut de ggplot2 serait hors du domaine du curseur.

#### Le cadre aussi est un réglage de ggplot2, et il valait 7 × 7 pouces

Le rendu d'origine, ce n'est pas seulement le thème et les tailles de texte :
c'est aussi **la forme du cadre**. Le périphérique que R ouvre par défaut —
celui pour lequel les valeurs par défaut de ggplot2 sont réglées, celui des
manuels — fait 7 × 7 pouces, et il est **carré** (mesuré : `dev.size()`).

Les dix graphiques multivariés étaient tous plus larges que hauts, chacun avec
sa propre valeur : 900 × 560 px pour l'ACP, 860 × 560 pour les quatorze
analyses du catalogue, 850 × 520 pour la HCPC et l'AFD, 320 px de haut pour les
diagnostics. Un nuage d'individus y sort **étiré horizontalement**, ce qui
déforme les distances — or c'est précisément ce qu'une ACP existe pour montrer.

`hstat_carre_ui()` déclare, `hstat_carre_hauteur()` calcule. Un onzième
graphique ajouté demain prend les deux en une ligne, et un test échoue sur tout
`plotOutput()` reposé à la main dans `UX.R`.

**La hauteur ne se code pas en dur, elle se calcule.** Figée à 840 px, elle
donnerait sur un téléphone — où la boîte tombe à 380 px de large — un cadre de
380 × 840 : deux fois plus haut que large, l'inverse du défaut qu'on corrige.
La hauteur suit donc la largeur *réellement accordée*
(`session$clientData[["output_<id>_width"]]`) : le cadre reste carré à toute
taille, et vaut 7 × 7 pouces dès que la place existe.

**`height = "auto"` sur le `plotOutput` est la seconde moitié du mécanisme, et
elle a été trouvée par la mesure.** Sans elle, le conteneur garde les 400 px du
défaut de Shiny pendant que l'image en fait 840 : l'image **déborde**, et tout
ce qui suit — séparateur, panneau de réglages — se dessine **par-dessus sa
moitié basse**. Rien ne le signale, et c'est exactement ce que la règle
responsive du dépôt interdit.

Mesuré au navigateur sur un banc à deux graphiques, l'un avec et l'autre sans :

| | conteneur | image | le `<hr>` qui suit |
|---|---|---|---|
| sans `height` | 840 × **400** | 840 × 840 | à 420 px, soit **au milieu de l'image** |
| `height = "auto"` | 840 × **840** | 840 × 840 | à 1301 px, dégagé |

Leçon de méthode, la même que pour `innerText` d'une cellule en édition :
j'avais d'abord relevé « 818 × 818, rapport 1,000 » et conclu que c'était bon.
Je mesurais l'**image**, qui était bien carrée — pendant qu'elle recouvrait tout
ce qui la suivait. **Une mesure qui ne porte pas sur ce qui peut casser ne dit
rien**, et elle ment dans le sens rassurant.

`force(id)` dans `hstat_carre_hauteur()` fige l'identifiant à la
**construction**, pour que l'aide ne dépende pas du moment où l'appelant évalue
sa propre variable. Sans lui, l'argument reste une promesse résolue au *premier
appel* de la fermeture : construite dans une boucle `for`, elle lirait la
**dernière** valeur de la variable partagée, et chaque graphique suivrait la
largeur d'un autre.

Et c'est **la boucle `for` qui le vérifie**, pas `lapply`. Ma première assertion
passait par `lapply`, qui crée une liaison *fraîche* à chaque appel : la
promesse y résout juste même sans la garde. Mesuré sur deux identifiants —
boucle `for` : `222 222` sans, `111 222` avec ; `lapply` : `111 222` dans les
deux cas. La mutation est passée, et c'est ainsi que le trou s'est vu. **Une
assertion qui ne distingue pas les deux codes ne garde rien** : c'est la même
famille que la donnée d'essai qui doit rendre les formules discernables.

### La résolution commande la taille, et il faut dire dans quel sens

Deux modèles cohabitent, et les confondre produit exactement le défaut que
chacun évite :

| Module | Les pixels saisis sont… | Effet du DPI |
|---|---|---|
| Seuils d'efficacité (`hstat_export_dims`) | une **mise en page**, lue à 96 ppp | multiplie la finesse, les champs ne bougent pas |
| Multivarié (`hstat_px_apres_dpi`) | les **pixels produits**, recalculés | recalcule les champs, taille physique constante |

Dans le second, `pouces = pixels / DPI` est **exact** — ce sont les pixels qui
dérivent de la taille physique, pas l'inverse. C'est la même formule qui était
fautive côté seuils, où l'utilisateur saisit les pixels à la main.

`calculate_dimensions_from_dpi()` a disparu : elle dérivait la taille du seul
DPI, par paliers, **ignorait** les champs de largeur/hauteur affichés à côté —
les régler ne faisait rien — et son palier « au-delà de 300 DPI » *réduisait*
la figure de 10 %.

L'observateur `mv_lier_dpi()` doit tourner avec `ignoreInit = FALSE` : le
premier passage sert à **retenir** la résolution de départ. Sans lui, le
premier changement n'a pas de « avant » à comparer et ne recalcule rien —
il fallait changer le DPI deux fois. Constaté à l'écran.

Les **23 exports** (14 analyses génériques, 9 historiques) sont déclarés dans
`MV_EXPORTS_DPI` ; un test échoue si l'un d'eux manque. L'export générique
sortait par ailleurs toujours **carré, neuf pouces de côté**, quels que soient
les champs.

Enfin, `createPlotDownloadHandler()` a été supprimée : jamais appelée, elle
portait un calcul de dimensions **différent** de celui réellement employé. Un
helper mort qu'on corrige en croyant corriger l'export est pire qu'absent.

### Seuils d'efficacité : la mise en forme, au complet

Le module traçait des barres avec un thème figé, une opacité figée à 0,8 en six
endroits, aucun sous-titre, aucun style de titre ni de graduations, et **aucune
valeur portée sur les barres** — sur un graphique en barres, c'est le premier
manque qu'on remarque.

Vingt-quatre réglages ont été ajoutés : thème (`viz_get_theme()`), sous-titre
avec son style et sa position, style et position du titre, styles des
graduations X et Y, valeurs sur les barres (affichage, décimales, taille,
style, couleur, position), opacité et contour des barres, pas des graduations
Y, étiquette de la ligne de seuil (affichage, position, style, taille), taille
du texte de légende **distincte** de celle du titre. Un test vérifie que chacun
est déclaré, lu, **et observé par le réactif du graphique** — un réglage que le
réactif n'observe pas se change sans que l'image bouge.

**L'étiquette d'une valeur dépend du signe.** Une efficacité négative — la
modalité fait moins bien que le témoin, c'est un résultat — descend sous l'axe :
un `vjust` figé écrirait son étiquette du mauvais côté de la barre.
`hstat_valeur_pos()` rend l'ordonnée **et** le calage ensemble, parce qu'ils ne
se choisissent pas séparément ; la position « au pied » ramène l'ordonnée à
zéro, seul endroit toujours visible.

**Un réglage se place là où vit ce qu'il règle.** La taille de l'étiquette
« Seuil : x % » vivait dans « Apparence & options », deux onglets plus loin que
la valeur du seuil qu'elle affiche : on la cherchait à côté de la valeur.
Affichage, taille, position et style de cette étiquette sont désormais dans
« Paramètres du seuil », avec la valeur, la couleur et le type de ligne.

**Une barre hors des limites de l'axe disparaît, avec son étiquette.** Le cas
est courant : le minimum vaut 0 par défaut. Le module compte désormais les
valeurs hors cadre et le dit, plutôt que de les escamoter.

**`colour = NA` n'est pas l'absence d'argument** : il *efface* le contour que
la géométrie dessinerait. `hstat_barre_style()` monte donc une **liste**
d'arguments à la demande, et n'y met la couleur que si un contour est demandé.

**Le sous-titre ne survit pas à `ggplotly`** — la conversion le laisse tomber.
Il est réinjecté en seconde ligne du titre plotly, échappé comme les étiquettes
d'axe. Même famille de piège que le plotmath : ce que ggplot sait rendre, la
conversion interactive ne le sait pas toujours.

### Une efficacité négative doit tenir dans le cadre

L'axe Y valait **0 à 100 par défaut**, et son champ « Minimum » portait
`min = 0`. Deux conséquences, dans le même sens :

1. toute efficacité négative — la modalité fait **moins bien** que le témoin,
   c'est un résultat — sortait du cadre et disparaissait, elle et son
   étiquette ;
2. l'utilisateur ne **pouvait pas** saisir la borne qui l'aurait ramenée.

Mesuré sur un essai à cinq modalités dont deux négatives : **2 barres sur 5
disparaissaient**, avec pour seule trace un « Removed 2 rows » dans la console.

Les deux bornes sont désormais **vides par défaut** = automatiques (`NA` sur
une borne, ggplot suit les données de ce côté), et le champ accepte le négatif.
Zéro est **toujours** inclus dans l'étendue : c'est la référence de la formule
d'Abbott, un cadre qui l'exclurait serait illisible.

`hstat_graduations(aligner = TRUE)` aligne les graduations sur le pas demandé : partir de la
borne brute donnait −37, −17, **3**, 23… et **zéro n'était pas gradué**, alors
que c'est la seule graduation qui compte quand des valeurs sont négatives.
Une ligne de référence à zéro s'ajoute quand des négatives existent.

Le décompte « hors des limites » ne porte plus que sur les bornes
**réellement fixées** : une borne automatique ne peut, par construction, rien
exclure.

### Efficacités : une colonne par variable mesurée

`hstat_efficacite()` empile les variables mesurées — quinze variables sur onze
modalités font 165 lignes portant toutes la même colonne `Efficacite`. Le
sélecteur « Variable Y » n'avait donc qu'un seul choix, et le graphique
superposait quinze séries sur les mêmes onze positions : on croyait lire une
variable, on en lisait quinze. Constaté à l'écran.

`hstat_eff_large()` donne **une colonne d'efficacité par variable mesurée**,
nommée d'après elle. C'est ce tableau qui alimente le graphique, le sélecteur Y
et « Utiliser comme jeu de données » ; le tableau détaillé reste accessible
(bouton de présentation, et deuxième feuille du classeur Excel).

Le préfixe `Efficacite_` est délibéré : une colonne nommée comme la variable
d'origine contiendrait des **pourcentages** et non la mesure, et se confondrait
avec elle dès qu'on relit le tableau ou qu'on le réinjecte dans l'application.

### Le thème se déclare au kit, comme le format et le DPI

Quatre graphiques — descriptif, plan expérimental, distribution, valeurs
manquantes — n'offraient **aucun** choix de thème, quand les treize autres en
avaient un. Le thème rejoint donc le format et le DPI dans
`hstat_export_plot_ui()` : un bloc d'export ajouté demain en hérite sans qu'on
y pense.

`theme = FALSE` reste légitime pour les modules qui portent déjà un sélecteur
global (`hstat_plot_opts_ui()` — ML, DL, séries temporelles) : deux sélecteurs
pour un même graphique, c'est un réglage qui en contredit un autre. Un test
vérifie que `theme = FALSE` n'apparaît que là.

Les constructeurs de `mod_design.R` vivent **hors** du `moduleServer` : `input`
n'y est pas visible, le thème leur est donc **passé en argument**
(`theme_gg`). Le lire depuis `input` y aurait été impossible, et l'appliquer
après coup aurait effacé leurs réglages fins — un thème complet remplace tout
ce qui précède.

#### Un seul choisisseur de thème

Le test qui garde cette règle a lui-même dû être corrigé, et l'erreur mérite
d'être notée : il comparait deux propriétés **choisies à la main**
(`panel.background`, `panel.grid.major`) pour décider si un thème « valait
minimal ». Il passait en local et **échouait en intégration continue** sur
« Sans décor » — selon la version de ggplot2, ces deux propriétés-là
coïncident avec celles de `theme_minimal()` sans que les thèmes soient pour
autant les mêmes.

Un test ne doit pas dépendre de **la propriété par laquelle** deux objets se
distinguent. La branche par défaut du `switch` rend exactement
`theme_minimal(base_size)` : c'est donc l'**objet complet** qu'on compare, et
un nom inconnu est vérifié comme retombant bien sur minimal.

`hstat_apply_plot_opts()` portait un **second** `switch` sur le nom du thème,
et il avait dérivé : cinq thèmes connus sur les huit du catalogue. « Gris »,
« Traits fins » et « Sans décor » retombaient **en silence** sur « Minimal » —
l'utilisateur changeait le réglage et l'image ne bougeait pas, sur treize blocs
d'export. Il passe désormais par `viz_get_theme()`, et un test échoue sur tout
nouveau `switch` dont les étiquettes sont des noms de thème.

### Un repère qu'on ne peut pas saisir est un repère qui n'existe pas

« Valeur du seuil (%) » portait `min = 0, max = 100`. On ne pouvait donc pas
poser de repère sur une efficacité **négative** — la modalité fait moins bien
que le témoin, c'est précisément le résultat qu'on cherche à lire — ni au-delà
de 100. Les bornes de l'axe portaient de même un `max` arbitraire (100 et 200).
Toutes ont sauté : un axe doit aller aussi loin dans le négatif que dans le
positif.

**L'étendue automatique inclut le seuil.** Avec des limites automatiques,
ggplot entraîne bien son échelle sur les couches — un `geom_hline` étend la
plage. Mais les **graduations** calculées à la main (`seq(min, max, pas)`)
s'arrêtent, elles, à l'étendue des *données* : la ligne était tracée et aucune
graduation ne disait à quelle hauteur elle passait. `hstat_etendue_axe()` prend
donc les données **et** les repères à faire tenir dans le cadre.

Et quand l'utilisateur fixe lui-même des limites qui excluent le seuil, on le
dit : une ligne de seuil absente est plus trompeuse qu'une barre manquante — on
croit lire un graphique sans seuil alors qu'on en a demandé un.

Un test balaie les champs de bornes d'axe et de valeur de repère
(`thresholdValue`, `thresholdYMin/Max`, `yAxisMin/Max`, `xAxisMin/Max`,
`refValue`) et échoue sur toute borne `min`. Vérifié au passage :
`refSigma` et `refMargin` gardent la leur, un écart-type et une marge
d'équivalence étant positifs par définition.

### Un titre d'axe plus long que son axe doit revenir à la ligne

`element_text()` et `element_markdown()` ne reviennent **jamais** à la ligne :
le titre sort du cadre et se fait rogner à l'export. Sur un intitulé explicite
— « Rendement moyen par parcelle en t/ha » — c'est le cas normal, pas le cas
rare.

`hstat_axe_titre()` passe par `ggtext::element_textbox_simple()`, qui enveloppe
le texte dans une boîte de la **largeur réelle de l'axe** : le retour à la
ligne se fait tout seul, et non à un nombre de caractères deviné. `halign` cale
les lignes **entre elles** — c'est ce que l'utilisateur appelle centrer ou
aligner ; le `hjust` d'`element_text()` ne fait pas la même chose, il déplace
un texte d'un seul tenant.

**Pas d'entrée « Justifié »** : gridtext ne sait pas répartir le texte entre
les marges. L'offrir donnerait un réglage que l'image ignore — le défaut même
que ce dépôt traque ailleurs. Trois calages, tous les trois réels.

Repli sur `element_markdown()` quand le retour à la ligne n'est pas demandé ou
que ggtext manque : le style (gras, italique, taille, couleur) survit dans les
deux cas.

#### Les deux réglages passent par un helper, jamais par recopie

`hstat_axe_titre_ui()` pose la case et le sélecteur, `hstat_axe_titre_lire()`
les relit. **Sept** modules les portent désormais — Descriptives, Exploration
(distribution et valeurs manquantes), Visualisation, Seuils d'efficacité,
comparaisons post-hoc, Qualitatif.

Les deux premiers modules équipés avaient leurs widgets **recopiés à la main**,
avec des identifiants propres (`axisTitleWrap`, `thresholdAxisTitleWrap`). Ils
sont passés au helper : deux copies d'un même réglage, c'est le point de départ
de la dérive qu'on vient de corriger sur les thèmes.

Dans `mod_explore.R`, le graphique est construit **ailleurs que là où `input`
existe** (chemin du téléchargement) : les deux réglages y voyagent en
paramètres, comme les tailles de police. Même contrainte que pour le thème de
`mod_design.R`.

### Export d'image : les pixels saisis sont une mise en page, pas la sortie

`ggsave` raisonne en **pouces** ; le fichier fait pouces × DPI. Diviser les
pixels demandés par le DPI (1200 / 300 = 4 pouces) rendait bien 1200 px de
large — mais sur une toile de **quatre pouces**, où onze étiquettes de
traitement s'écrasent et où le texte, dimensionné en points, occupe une place
énorme.

Le défaut s'aggravait dans le sens même où l'utilisateur cherchait à
l'éviter : 1200 px à 600 DPI font 2 pouces, donc **demander plus de qualité
rétrécissait la figure**. Signalé à l'écran.

`hstat_export_dims()` (`Utils.R`) lit les pixels saisis à la résolution de
référence de l'écran (**96 ppp**, la convention CSS) : ils fixent la mise en
page, celle que l'utilisateur voit. Le DPI multiplie ensuite la finesse.
1200 × 800 à 300 DPI donnent 12,5 × 8,33 pouces rendus en 3750 × 2500 px.

Au-delà de `HSTAT_EXPORT_MAX_PX` (20 000 px de côté), le DPI est abaissé **et
annoncé** : `ggsave` échouerait sur l'allocation du bitmap, et un export
silencieusement dégradé serait pire qu'un refus. Les tests lisent les pixels
**réellement produits** (en-tête IHDR du PNG), et vérifient l'invariant qui
manquait : monter le DPI ne change pas la mise en page et augmente les pixels.

Même conversion pour l'export des analyses multivariées (`app_server.R`), qui
portait le même calcul.

### La taille physique est l'état, les pixels n'en sont que l'affichage

Côté multivarié, les champs de largeur et de hauteur se recalculent quand la
résolution change. Ils le faisaient **en chaînant les pixels** :
`nouveaux = précédents × neuf / ancien`. C'est juste, et c'est fragile — il faut
deux états exacts en même temps : l'ancien DPI retenu par le serveur, et les
pixels **tels que le navigateur les a déjà renvoyés**. Un panneau d'analyse
reconstruit remet les champs à leur valeur d'origine sans que l'ancien DPI
bouge ; deux changements plus rapprochés que l'aller-retour font repartir le
calcul de pixels périmés. Dans les deux cas la taille cesse de suivre la
résolution — le défaut signalé, deux fois.

La taille physique, elle, ne dépend d'aucun des deux. `.mv_pouces` la retient
par bloc d'export ; `hstat_px_pour_dpi()` en déduit les pixels à chaque
changement. Trois conséquences, chacune testée :

1. **L'ancre est relevée sur l'interface, jamais codée en dur** : le premier
   passage lit les champs déclarés, si bien qu'un bloc dont les valeurs par
   défaut changeraient suit tout seul.
2. **Nos propres écritures ne la redéfinissent pas** (`.mv_ecrit`). Sans ce
   garde-fou, un écho arrivé en retard divise d'anciens pixels par la résolution
   *déjà* changée, et la figure rétrécit à chaque cran.
3. **L'export lit l'ancre, pas les champs** (`mv_pouces_export()`) : le fichier
   fait pouces × DPI même si l'affichage n'a pas suivi. Monter la résolution
   monte donc la finesse dans tous les cas, ce qui est la promesse faite.

Un champ de DPI **vidé en cours de saisie** ne recalcule rien. Retomber sur une
valeur par défaut redimensionnerait la figure sous les doigts de l'utilisateur.

Enfin le lien ne se voyait nulle part : il ne restait qu'à le croire. Une note
(`hstat_mv_dim_note_ui()`) écrit sous les trois champs ce que le fichier
contiendra — « 6000 × 4500 px, soit 25,4 × 19,0 cm à 600 DPI ». Les centimètres
sont l'invariant : ils ne bougent pas d'une résolution à l'autre, et c'est
précisément ce qu'il faut comprendre.

### Le DPI monte jusqu'à 20 000, et ne touche jamais à la taille

Une seule règle, pour toute l'application : **augmenter la résolution ne change
ni la largeur, ni la hauteur, ni la mise en page**. Deux exports faisaient
l'inverse — ils multipliaient les pouces par un facteur de réduction, si bien
que demander plus de finesse rendait l'image plus *petite* sur le papier.

`HSTAT_DPI_MAX` (20 000) est le plafond du **champ**, déclaré une fois : trente
et un champs de DPI existent dans l'application, neuf plafonnaient à 1200 ou
2000 et quatre à 600, sans raison. Quatre d'entre eux s'écrivent `DPI` en
majuscules (`distDPI`, `missingDPI`, `corrDPI`, `plotDPIVisible`) et échappaient
à toute recherche de `dpi` — c'est le décompte des champs **dans la page rendue**
qui les a trouvés, pas la lecture du code.

`HSTAT_RASTER_MAX_PX` (20 000 px de côté) est autre chose : la limite du
**format**. Au-delà, le périphérique graphique échoue sur l'allocation du bitmap
et l'utilisateur n'obtient aucun fichier. `hstat_dpi_effectif()` ramène alors la
**résolution** — jamais la taille — et l'annonce, parce qu'un export
silencieusement dégradé est pire qu'un refus.

Conséquence assumée : sur une figure de 12 pouces, la finesse cesse de progresser
vers 1666 DPI. C'est une limite physique du matriciel, pas un choix. **Les
formats vectoriels (PDF, SVG, EPS) ne sont donc pas plafonnés** : leur résolution
est infinie et le DPI n'y veut rien dire — c'est la vraie réponse à « je veux
20 000 DPI sans rien perdre ».

Le plafond vit chez `hstat_ecrire_image()`, l'écrivain commun : vingt exports en
héritent sans que chacun ait à y penser, et aucun ne peut l'oublier.

Deux invariants testés : la taille physique est **constante** quel que soit le
DPI, et le nombre de pixels ne **décroît jamais** quand on demande davantage.

### Onglet Visualisation : la résolution ne rétrécit pas la figure

Un escalier y réduisait la taille physique à mesure que le DPI montait — 12 × 8
pouces jusqu'à 600 DPI, mais **6 × 4 au-delà de 5000**. Demander plus de finesse
rendait donc l'image plus *petite* sur le papier : le défaut s'aggravait dans le
sens où l'utilisateur cherchait à l'éviter. Le même escalier avait déjà été
retiré des analyses multivariées (`calculate_dimensions_from_dpi`) ; il avait
survécu ici, dans l'onglet le plus utilisé pour les graphiques.

La taille physique est fixe, le DPI ne multiplie que la finesse. Mesuré sur les
pixels réellement produits : 3600 × 2400 à 300 DPI, 7200 × 4800 à 600,
14 400 × 9600 à 1200 — la mise en page ne bouge pas.

Seul `HSTAT_VIZ_MAX_PX` (16 000 px de côté) peut encore la réduire, là où
`ggsave` échouerait sur l'allocation du bitmap et où l'utilisateur n'obtiendrait
**aucun** fichier. Cela ne joue qu'au-delà de 1200 DPI, quand l'escalier agissait
dès 600.

**Le calcul vivait en deux exemplaires** : le téléchargement, et le panneau qui
*annonce* ce que le fichier contiendra. Corriger l'un sans l'autre aurait fait
annoncer 6 × 4 pouces pour un fichier de 12 × 8 — c'est un test qui l'a
rattrapé. `hstat_viz_export_dims()` est désormais la seule source, appelée des
deux côtés.

La **qualité JPEG** et la **compression TIFF** étaient déclarées dans l'interface
et lues nulle part : deux réglages que l'utilisateur déplaçait sans effet. Ils
sont branchés.

### Chercher du code mort : `nom(` ne suffit pas

Un balayage qui ne cherche que les *appels* croit mortes les fonctions passées
**en valeur** (`sapply(df, is_categorical)`, `mapply(interpret_manova_effect, …)`,
`breaks = .hstat_code_breaks3`) et celles utilisées comme **argument par défaut**
(`path = hstat_i18n_path()`, qui vit sur la ligne de définition d'une *autre*
fonction). Cinq modules ont été cassés ainsi avant que la vérification ne le
signale.

Le critère juste est celui du nom nu : une fonction est morte si son nom
n'apparaît **qu'une seule fois** dans tout le dépôt — sa propre définition. Douze
l'étaient, elles ont été retirées ; un test empêche leur retour **et** garde les
cinq fausses mortes.

Même critère pour les sorties : vingt sorties `chiSq*` et trois téléchargements
étaient calculés sans être affichés nulle part, alors que le chi-deux réellement
accessible vit ailleurs dans le même fichier. Le risque n'était pas le poids,
c'était de corriger la copie morte en croyant corriger l'analyse — la leçon déjà
tirée de `createPlotDownloadHandler`.

Attention au faux positif symétrique : une sortie **placée dynamiquement**
(`uiOutput(paste0("mv_", key, "_controls"))`) n'apparaît qu'une fois elle aussi.
Il faut vérifier que le module ne construit aucun identifiant — c'est le cas de
`mod_tests.R`, ce n'est pas celui de `UX.R`.

### Plotmath ne survit pas à `ggplotly`

Les étiquettes d'axe en gras passent par `bquote(bold(...))` : `ggsave` les
rend, `ggplotly` les **déparse**, et l'axe affichait `bold("2SP(0,5)&2PV")` en
toutes lettres. Le style est donc retenu à part (`x_label_styles`) et rejoué en
HTML sur l'objet plotly (`hstat_html_style_label()`), que plotly comprend. Le
texte est **échappé** avant d'entrer dans la balise — un « & » dans un nom de
traitement la casserait.

### Multi-courbes : les Y sont empilées, elles doivent partager un type

`pivot_longer` met toutes les Y dans **une** colonne. Choisir la variable d'axe
X aussi en Y — une date, sur un fichier de suivi — levait « Can't combine
`Semaine` <date> and `ch_Hel` <double> », erreur qui tombait dans
l'observateur et emportait **tout** le graphique.

`hstat_y_multi_valides()` écarte l'axe X (l'empiler comme mesure n'a pas de
sens) et, en cas de types mélangés, garde le quantitatif — c'est ce qu'une
courbe représente. Ce qui est écarté est **nommé** ; le pivot reste malgré tout
sous `tryCatch`, un type exotique devant rendre un message et non faire tomber
l'onglet.

### Un tableau à une colonne n'est plus un tableau après `df[cond, ]`

`plotData()` (`mod_viz.R`) ne garde que les colonnes utiles au graphique : il
n'en reste **qu'une** quand X et Y désignent la même variable, ou quand
l'agrégation a renommé Y. Le premier filtrage de lignes ramenait alors le
tableau à un vecteur — `[.data.frame` simplifie par défaut — et ggplot rendait
« `dim(data)` must return an `<integer>` of length 2 », message que personne ne
peut relier à son choix de variables.

Tout sous-ensemble de lignes du chemin graphique porte donc `drop = FALSE`, et
`createPlot()` nomme le cas restant (variable absente des données préparées)
plutôt que de laisser passer le message de ggplot. Un test balaie `mod_viz.R`.

### Ne jamais appeler une fonction de rendu à la main

`DT::renderDT(...)()`, `shiny::renderTable(...)()` depuis un `renderUI` échouent
avec « argument "name" is missing » : une fonction de rendu attend la session et
le nom de sortie que Shiny lui passe. Deux fois le piège dans ce dépôt. Il faut
soit une sortie dédiée (`DTOutput` + `renderDT`), soit un composant statique
(`.hstat_html_table()` dans `mod_ai.R`).

### Assistance IA : une table de fournisseurs, trois protocoles

`mod_ai.R` porte `HSTAT_AI_FOURNISSEURS` — **une ligne par service**. La liste
de choix, le diagnostic, l'aiguillage et l'interface en dérivent tous. Ajouter
un service, c'est ajouter une ligne ; et un service qui parle le protocole
d'OpenAI (la plupart) ne demande **aucun code**.

Trois protocoles seulement : `openai` (ChatGPT, DeepSeek, Kimi, GitHub Models,
serveur local), `anthropic` (Claude), `gemini` (Google, seul à ne parler ni
l'un ni l'autre). L'aiguillage se fait sur le **protocole**, jamais sur le nom
du service.

**Le défaut est `"auto"`**, la thématisation statistique : gratuite, hors ligne,
sans clé, et le seul moteur garanti disponible partout. Une fonctionnalité
facturée à l'usage ne doit jamais devenir le chemin par défaut d'un utilisateur
qui n'a rien demandé — un test garde l'ordre de la liste (le gratuit avant le
payant) et le défaut des deux fonctions.

**Ollama a été retiré.** Son protocole lui était propre (`/api/chat`, la route
des modèles installés, `format: "json"`) : il portait son constructeur de corps
et son lecteur de réponse. Un serveur local compatible OpenAI (llama.cpp,
LM Studio, vLLM, Jan) rend le même service par le chemin commun, et reste
proposé — il ne dépend pas d'Ollama, il ne coûte rien, et rien n'obligeait à le
supprimer avec lui.

#### Une clé n'est jamais ambiante

Chaque service lit **sa propre** variable d'environnement : une clé OpenAI ne
doit pas servir à appeler DeepSeek. Et surtout, aucune variable **courante** :
`GITHUB_TOKEN` existe sur quantité de postes et dans toutes les intégrations
continues. La lire d'office enverrait un jeton chez un tiers sans acte de
l'utilisateur — constaté à l'écran, le moteur GitHub Models s'annonçait
« disponible » tout seul, avec le jeton du conteneur. D'où
`GITHUB_MODELS_TOKEN`, que l'on ne pose que pour cela. Un test l'exige.

#### Adresses et modèles sont des valeurs par défaut, pas des constantes

Un service qui déménage ou renomme son modèle ne doit pas obliger à rouvrir le
code : les deux sont éditables dans l'interface, et la valeur saisie l'emporte
toujours.

#### Les corps de requête restent testables sans serveur

`.hstat_ai_body_openai()` et `.hstat_ai_body_gemini()` sont séparés de l'envoi
réseau : c'est la partie qui casse **en silence** quand un fournisseur renomme
un champ. Gemini range la consigne système dans `systemInstruction` et le texte
dans `contents[].parts[]` — rien de commun avec les deux autres, donc un
constructeur et un lecteur à lui.

`httr` et `jsonlite` restent en **Suggests** : sans eux, `"auto"` fonctionne
toujours.

### Modules imbriqués : la dépendance reste, la contrainte a disparu

`mod_qualitative_ui()` appelle `mod_coding_ui()` (l'atelier de codage CAQDAS
vit dans son propre fichier plutôt que d'alourdir les ~2900 lignes de
`mod_qualitative.R`). C'était la contrainte d'ordre la plus visible : `HStat.R`
devait sourcer `mod_coding.R` avant `mod_qualitative.R`, et un test le gardait.

Les deux fichiers étant dans `R/`, ce sont des définitions : l'appel n'a lieu
qu'au rendu de l'onglet, bien après. La dépendance existe toujours ; elle est
devenue **sans objet**.

### Atelier de codage : arbre de codes et mémos

`mod_coding.R` porte deux structures que MAXQDA a et qu'un livre de codes plat
ne peut pas remplacer.

**La hiérarchie** (`parent_id`, `""` à la racine). Sans elle, l'arborescence
finit encodée dans les libellés (« Prix - trop cher »), ce qui interdit toute
agrégation : `hstat_code_counts()` rend donc `n_seg` (le code seul) **et**
`n_seg_cumul` (toute la branche). Un total qui ignorerait les sous-codes
afficherait zéro sur un code parent pourtant abondamment documenté.

Trois invariants, chacun testé :

1. **Le même libellé est permis sous deux parents différents**, interdit deux
   fois sous le même. « Prix > Qualité » et « Service > Qualité » sont deux
   codes légitimes ; c'est même l'intérêt de la hiérarchie.
2. **Supprimer un code ne supprime pas le codage de ses enfants** : ils
   remontent d'un niveau, sauf `avec_descendants = TRUE`.
3. **Un code ne peut devenir son propre descendant.** `hstat_code_update()`
   refuse le déplacement — la branche se détacherait de l'arbre et
   disparaîtrait de l'affichage.

`hstat_code_migrate_codebook()` répare au chargement : colonne absente, parent
introuvable (remonté à la racine), et **cycle** (un fichier édité à la main peut
en contenir un ; `hstat_code_tree()` boucrerait indéfiniment).

### Les quatre analyses croisées : chacune a son piège

**`hstat_code_query()` — la portée change le sens, elle doit être annoncée.**
« Même document » (les deux thèmes coexistent chez la personne), « même
passage » (le même extrait porte les deux étiquettes) et « à proximité » (les
idées se suivent sans se superposer) donnent des effectifs très différents pour
la même question — 23, 16 et 3 sur le corpus d'essai. Le résultat porte donc la
portée employée en attribut, et l'interface l'affiche. `OU` ne croise rien : sa
portée vaut `NA`, l'afficher laisserait croire le contraire.

**`hstat_code_kwic()` — le motif de l'utilisateur est échappé par défaut.**
Taper « prix (cher) » ne doit ni lever « unmatched parenthesis » ni chercher un
groupe de capture. En mode `regex = TRUE`, une expression invalide rend zéro
ligne : elle lève tantôt une **erreur**, tantôt un simple **avertissement**, et
ne rattraper que l'erreur laissait passer le second dans la console.

**`hstat_code_codeline()` — la position est en pourcentage, pas en caractères.**
C'est tout l'intérêt : deux réponses de longueurs très différentes deviennent
comparables. Un document vide garde des positions finies au lieu de produire
des `Inf` silencieux par division par zéro.

**`hstat_code_accord()` — l'unité est le couple document × code.** Deux codeurs
ne découpent jamais aux mêmes bornes ; comparer des segments exigerait un seuil
de recouvrement arbitraire qui ferait varier le résultat plus que le désaccord
réel. Seuls les documents que **les deux** ont vus comptent — sinon l'absence
de codage d'un document jamais ouvert passerait pour un désaccord.

Kappa n'est **pas toujours défini** : si les deux codeurs posent (ou omettent)
tout partout, l'accord attendu par hasard vaut 1, le dénominateur s'annule et
kappa rend `NaN`. Brancher dessus lèverait « missing value where TRUE/FALSE
needed ». D'où le quatrième état `indeterminable`, et l'affichage du
pourcentage d'accord, lui toujours calculable.

### Le codeur fait partie de l'identité d'un segment

`hstat_seg_add()` refusait un doublon sur (document, code, bornes) **sans le
codeur**. Deux codeurs qui étiquettent le même passage à l'identique — c'est-à-
dire l'accord parfait, le cas le plus courant — voyaient le second codage
silencieusement écarté, et l'accord inter-codeurs portait sur un corpus amputé.
Le test de doublon inclut donc `source`, ce qui préserve l'intention d'origine :
un double-dépôt accidentel du **même** codeur ne gonfle toujours pas les
effectifs.

**Les mémos** (`hstat_memo_*`) portent sur un code, un document, un segment, ou
rien (mémo libre). C'est la pièce qui transforme un codage en analyse. Le mémo
de code existait déjà comme colonne du livre de codes : il y reste, et
`hstat_memo_sync_codes()` le reprend dans le registre — idempotent, pour qu'un
projet ancien ne perde rien et ne duplique rien.

Le texte d'un mémo est **échappé** avant affichage (`hstat_html_escape`) : c'est
de la saisie utilisateur, elle n'entre pas telle quelle dans le DOM.

## Intégration continue

`.github/workflows/tests.yml` — deux travaux : `syntaxe` (analyse de tous les
fichiers R **sans installer une seule dépendance**, plus la cohérence des
versions) puis `tests` (la suite testthat).

Les paquets sont installés depuis une **liste explicite**, jamais depuis les 107
`Imports` de `DESCRIPTION` : la suite ne source que quatre fichiers, et
installer tout ferait durer la CI plus d'une heure sans rien tester de plus.
**L'image du système fait partie de la clé du cache** (`OS_VERSION`, lu dans
`/etc/os-release`). Au passage des exécuteurs à Ubuntu 26.04, le cache restauré
par préfixe portait des binaires compilés pour l'Ubuntu précédent : `openxlsx`
s'installait, et `requireNamespace()` le disait absent — le check s'arrêtait
avant de commencer. Un Import qui ne se charge pas est en outre réinstallé avec
ses dépendances, une fois, avant d'abandonner.

La liste sépare l'indispensable (`testthat`, `shiny`, `shinydashboard` — sans
eux la suite ne démarre pas) du souhaitable (dont l'absence transforme des tests
réels en tests sautés, **en silence**). Un test qui exige un nouveau paquet doit
l'ajouter à cette liste.

## Gain de rendement : deux rendements, deux gains, et ce n'est pas une redondance

```
Rendement = masse récoltée / surface
Gain (%)  = (rendement du traitement − rendement du non traité)
            / rendement du non traité × 100
```

Le calcul vit dans `Utils.R` (`hstat_rendement()`, `hstat_rdt_table()`,
`hstat_rdt_gain()`, `hstat_rdt_complet()`) ; `mod_yield.R` ne fait que choisir,
afficher et mettre en forme. C'est la règle du dépôt : une statistique posée
dans un `observeEvent` n'est pas testable.

### Le rendement global n'est pas la moyenne des rendements

Le **global** rapporte la masse *totale* à la surface *totale* : il pondère
chaque répétition par sa surface. Le **moyen** traite chaque répétition à
égalité. Les deux coïncident à surfaces égales — un test le vérifie — et
divergent dès qu'elles diffèrent. Aucun n'est plus juste que l'autre : ils
répondent à deux questions, et le module donne les deux plutôt que d'en choisir
un à la place de l'utilisateur. La divergence est **annoncée** quand elle
apparaît, sinon elle passe pour une incohérence de calcul.

C'est le même partage que « en commun » / « par répétition » des efficacités, et
il porte le même piège : confondre les deux, c'est publier un artefact de plan.

### Les unités se convertissent par une base commune

Chaque unité porte son facteur vers le **kilogramme** ou le **mètre carré** ;
une conversion est une multiplication et une division. Un tableau deux à deux
aurait 49 cases pour sept unités de masse, dont 42 recopiées — et une faute de
frappe y fausserait un chemin sans toucher les autres.

**Le symbole se déclare, il ne se devine pas.** Le lire entre les parenthèses du
libellé marche pour « hectare (ha) » et rate tout le reste : la parenthèse y
porte la *définition*, pas l'abréviation, et l'axe s'intitulait « 1000 kg/ha »
au lieu de « t/ha ». D'où `HSTAT_RDT_MASSE_SYM` et `HSTAT_RDT_SURFACE_SYM`, dont
un test vérifie qu'ils suivent exactement les tables de facteurs.

### Deux divisions par zéro, deux refus

1. **Surface nulle, négative ou manquante** → le rendement serait `Inf` : une
   valeur d'apparence normale en tableau, une barre démesurée en graphique qui
   écraserait toutes les autres à l'échelle. La ligne est écartée **et comptée**.
2. **Programme non traité de rendement nul** → le gain serait `Inf`, qui
   passerait pour un gain colossal. Aucun gain n'est calculé, et on le dit.

Et le non traité vaut **zéro de gain par définition** : la formule le donne bien,
mais on l'écrit — cela protège des arrondis et dit ce qu'on affiche.

Un gain **négatif** est un résultat, pas une erreur : la modalité fait moins bien
que le non traité. Le borner à zéro masquerait précisément ce qu'il faut voir.
D'où la ligne de référence à 0 sur les graphiques de gain — sans elle, un gain
négatif se confond avec un petit gain positif — et `hstat_valeur_pos()`, qui rend
l'ordonnée **et** le calage ensemble parce qu'une étiquette de valeur négative
s'écrirait sinon du mauvais côté de la barre.

### Trois rendements, parce qu'il y a trois questions

| Mesure | Formule | Ce qu'elle répond |
|---|---|---|
| **global** | masse totale / surface totale | ce que la parcelle a produit, pondéré par la surface |
| **moyen** | moyenne des rendements par répétition | ce qu'une répétition produit en moyenne |
| **cumulé** | somme des rendements par répétition | ce que la modalité a produit en tout |

Les trois coïncident à surfaces et répétitions égales, et chacun a son gain.

**La somme n'est comparable qu'à nombre de lignes égal.** C'est le piège propre à
la troisième mesure, et il est massif : la modalité la plus répétée accumule
mécaniquement davantage et ressort *artificiellement* plus productive — un
artefact de plan pris pour un résultat. Sur un essai où T0 n'a qu'une répétition
contre trois :

| Gain de T1 | valeur |
|---|---|
| moyen | **77,8 %** (juste) |
| cumulé | **433,3 %** (artefact) |

L'application le signale plutôt que de laisser publier le second chiffre — et
précise que la moyenne et le global, eux, restent comparables. Même règle et même
avertissement que pour les efficacités.

### La conversion ajoute, elle ne remplace pas

Même règle que les dilutions, même raison : celui qui a demandé des kg/ha doit
continuer de les voir. La valeur convertie sert à comparer avec un barème ou une
publication, l'originale au contrôle — et l'une sans l'autre oblige à refaire le
calcul de tête. Chaque colonne convertie se pose **juste après** son originale, et
les deux unités deviennent des colonnes pour qu'un CSV exporté se lise sans le
tableau de bord qui l'a produit.

**Un gain ne se convertit pas** : c'est un pourcentage, donc sans dimension.
`HSTAT_RDT_COLS_CONV` ne liste que les colonnes qui portent une unité ; y ajouter
un gain serait une faute de catégorie — le même rapport rendrait des pourcentages
multipliés par mille. Un test échoue si un `Gain_*_conv` apparaît.

### Deux colonnes suffisent : le facteur et le rendement

Le cas signalé, et il est le plus courant : un fichier qui ne porte que le
facteur et le rendement — cinq modalités répétées dix fois, ni masse ni surface.
Le rendement moyen, la somme et leurs gains se calculaient déjà. Le **global**,
lui, disparaissait, parce qu'il pondère par la surface.

C'est juste dans le cas général, et faux dans le cas ordinaire. Deux chemins le
rendent calculable, et **aucun ne se devine** :

1. **Une colonne de surfaces** → le global est la moyenne des rendements
   *pondérée* par les surfaces, ce qui est exactement masse totale / surface
   totale : la masse d'une ligne vaut son rendement fois sa surface.
2. **Des surfaces déclarées égales** → la pondération est uniforme et le global
   vaut **exactement** la moyenne. On l'écrit quand même : c'est la question
   posée, et le message dit l'égalité *et* sa condition — sinon on croirait à
   deux calculs différents qui tombent juste.

Sans surface ni déclaration, la colonne reste **absente**. Poser la moyenne sous
une étiquette qui promet une pondération par la surface serait précisément le
défaut que ce module existe pour éviter — c'est le même partage que
« en commun » / « par répétition » des efficacités.

Le sélecteur « Mesure représentée » étant construit depuis les colonnes
réellement présentes, le graphique, les exports et le gain suivent sans une
ligne de plus.

**Le test croise les trois cas**, et il exige que la pondération soit
*discernable* : sur `(10, 20)` de surfaces `(1, 9)` le global vaut 19 et la
moyenne 15. Sans cela, l'assertion « global = moyenne à surfaces égales »
passerait aussi bien sur un code qui ignorerait complètement les surfaces.

#### `NULL` dans un `data.frame()` n'omet pas la colonne

Piège rencontré en posant ce calcul, et attrapé par la vérification du troisième
cas. Écrire `Rendement_global = if (!glob) NULL` dans l'appel à `data.frame()`
n'enlève pas la colonne : il y passe un argument de **longueur nulle**, et R
lève « arguments imply differing number of rows: 1, 0 » — sur le chemin qui
était justement le comportement d'avant. On pose `NA` puis on **retire la
colonne après coup**, ce que la fonction faisait déjà pour `Repetitions` deux
lignes plus bas.

### Un zéro n'est pas une absence

Le témoin a un gain de **0 par définition**. Sur un graphique en barres, une
hauteur nulle ne dessine rien : la référence de toute l'analyse disparaissait, ce
qui se lit « pas de résultat » et non « égal à la référence ». Les valeurs
exactement nulles reçoivent donc un repère visible, et le sous-titre nomme le
témoin.

Corollaire dans le code : c'est `any(is.finite(...))` qui décide qu'une colonne
est exploitable, **jamais** une comparaison à zéro. `which.max` sur des gains tous
nuls désigne bien une modalité.

**Le témoin ne se devine pas.** Prendre la première modalité par ordre
alphabétique donnerait un gain à toutes les autres sans que personne ait désigné
la référence : les chiffres seraient alors faux *et* vraisemblables. Le sélecteur
s'ouvre sur « (à choisir) » et le calcul refuse tant qu'on n'a pas choisi.

### Les valeurs négatives se représentent

Un gain négatif — la modalité fait moins bien que le non traité — est un
résultat. Il faut **deux** choses pour qu'il se lise : le trait de zéro, et un axe
qui *atteint* zéro. Sur un nuage de points dont toutes les valeurs sont négatives,
ggplot cadre sur les données : la base de comparaison sort du champ et l'ampleur
du recul devient invisible. D'où `expand_limits(y = 0)`, et un trait de zéro qui
n'est plus réservé aux gains.

### La ligne du zéro est une seule ligne, donc un seul réglage

Signalé à l'écran, capture à l'appui : le trait de l'axe X était au **bas du
cadre** pendant que les barres prenaient appui sur le zéro, une graduation et
demie plus haut. On lisait donc deux horizontales là où il n'y en a qu'une.

La cause n'est pas un défaut de dessin : ggplot2 trace le trait d'axe par le
**thème**, au bord du panneau, et rien ne le déplace à une ordonnée choisie. Le
trait posé sur le zéro est donc une **couche** (`geom_hline`), à la couleur et à
l'épaisseur du trait d'axe — un noir arbitraire en ferait un repère de plus à
côté d'un cadre d'une autre couleur, au lieu du même axe déplacé.

`hstat_axe_zero()` (`R/utils.R`) porte la règle, et **trois pièces sont
nécessaires** :

1. **La couche**, à zéro.
2. **L'effacement de `axis.line.x`**, sans quoi l'axe existe en deux
   exemplaires — un au bas du panneau, un à zéro — c'est-à-dire exactement
   l'image qu'on venait corriger. Seul l'axe X est effacé : **l'axe Y porte
   l'échelle** et doit couvrir toute la hauteur, part négative comprise. Les
   deux se rejoignent alors à l'origine, ce que la demande appelait « x = 0 et
   y = 0 » — sur un axe X discret il n'existe aucune abscisse zéro, le bord
   gauche du panneau *est* l'origine.
3. **L'expansion du bas disparaît quand rien n'est négatif.** Mesuré : sur trois
   barres de 10, 20 et 30, l'étendue du panneau va de **−1,5 à 31,5** — zéro est
   1,5 unité au-dessus du bas. Le trait posé à zéro y flotterait au-dessus des
   **graduations**, qui sont dessinées au bord du panneau : on aurait déplacé le
   défaut au lieu de le corriger. Sans l'expansion du bas (0 à 31,5, mesuré), le
   zéro *est* le bord. C'est l'assertion qui distingue les deux codes — la
   couche seule ne la satisfait pas.

Dès qu'une valeur est négative l'expansion se garde : le trait est de toute
façon à l'intérieur du cadre, et une barre collée au bord se lit mal.

**Et c'est un seul réglage, pas deux cases.** Le repère pointillé et l'axe posé
sur le zéro sont **le même trait** : deux commandes pourraient se contredire, et
c'est la seconde — invisible — qui finirait par mentir. `HSTAT_AXE_ZERO` déclare
les trois états une fois. Un mode inconnu retombe sur le repère, jamais sur
l'effacement : un nom de travers ne doit pas faire disparaître le trait d'axe
sans un mot.

L'expansion voyage **à part** des couches parce qu'elle appartient à l'échelle :
deux `scale_y_continuous()` ne s'ajoutent pas, le second remplace le premier en
avertissant. L'appelant compose donc **une** échelle avec ses propres
graduations.

### Pertes de récolte : la perte et le rendement relatif sont un même nombre

Demandé à l'écran, formules à l'appui. Un essai phytosanitaire publie quatre
indicateurs, et ils se déduisent tous du **même couple de formules** :

```
Perte (%)             = (référence − modalité) / référence × 100
Rendement relatif (%) =  modalité              / référence × 100
```

| Indicateur | Référence | Modalité |
|---|---|---|
| PR(PP) = (PP − NT) / PP × 100 | protection poussée | non traité |
| PR(PV) = (PV − NT) / PV × 100 | protection vulgarisée | non traité |
| PR(PV/PP) = (PP − PV) / PP × 100 | protection poussée | protection vulgarisée |
| RP(PV/PP) = PV / PP × 100 | protection poussée | protection vulgarisée |

Écrire trois fonctions pour trois de ces lignes ferait diverger trois copies
d'un même calcul : c'est la dérive que ce dépôt corrige partout ailleurs. Une
seule paire de fonctions, et **plusieurs références** — c'est ce qui rend les
quatre lignes calculables d'un seul geste.

**Les deux formules somment à 100, exactement, et c'est pourquoi les deux se
publient.** « 18 % de perte » et « 82 % du rendement de la référence » décrivent
le même essai ; les confondre **inverse** la lecture — la même règle que la
similarité et la dissimilarité du module de diversité.

**Chacune est calculée par sa propre formule, jamais l'une depuis l'autre.**
Déduire le relatif par `100 − perte` rendrait l'invariant vrai **par
construction**, et le test qui le vérifie ne garderait plus rien. Le test exige
donc en plus que les deux vecteurs soient *différents* l'un de l'autre.

**La référence ne se devine pas, et ce n'est pas le témoin.** Le gain se lit par
rapport au **non traité** (ce que le traitement apporte) ; la perte par rapport
à une **protection** (ce que l'on perd à ne pas l'appliquer). Les deux coexistent
dans le même essai et ne désignent pas la même modalité : un seul sélecteur pour
les deux rendrait des pourcentages justes sous le mauvais nom.

Quatre décisions, chacune testée :

1. **La référence vaut 0 % de perte et 100 % de rendement relatif**, écrit
   explicitement : la formule le donne, mais l'écrire protège des arrondis.
2. **Une référence de rendement nul rend `NA`**, jamais `Inf` — qui passerait
   pour une perte colossale. Et le test vérifie les **valeurs**, pas seulement le
   message : un `Inf` affiché à côté de son alerte est la forme la plus coûteuse,
   le tableau paraît sain parce que le motif est là.
3. **Une perte négative est un résultat** : la modalité fait mieux que sa
   référence. La borner à zéro masquerait précisément ce qu'il faut voir.
4. **Une référence absente des modalités est nommée**, pas retirée en silence :
   sinon la colonne demandée n'existe pas et rien ne le dit.

#### Deux façons de tenir compte des répétitions, deux questions

Demandé à l'écran. C'est le même partage que « en commun » / « par répétition »
des efficacités, et il porte le même piège : confondre les deux, c'est publier
un artefact de plan. Le vocabulaire est donc **repris à l'identique**
(`mode = c("cumul", "par_repetition")`) plutôt que réinventé.

- **« En commun »** — la perte est calculée sur le rendement **agrégé** de la
  modalité : une valeur par modalité. C'est le chiffre du rapport.
- **« Par répétition »** — la perte est calculée **dans** chaque bloc, contre la
  référence **de ce bloc** : autant de valeurs que de répétitions, donc une
  vraie variable, avec son écart-type et son erreur-type, analysable ensuite par
  ANOVA ou comparaisons multiples.

Le second n'est pas un raffinement : c'est ce que le **plan en blocs existe pour
permettre**. Comparer une modalité à sa référence dans le même bloc retire
l'effet du bloc ; comparer des moyennes de blocs ne le retire pas.

**La moyenne des pertes n'est pas la perte des moyennes, et l'écart n'est pas un
arrondi.** Une perte est un **rapport**, et la moyenne d'un rapport diffère du
rapport des moyennes dès que les rendements varient d'un bloc à l'autre. Mesuré
sur deux blocs — (PP 2000 / NT 1000) et (PP 1000 / NT 800) :

| | valeur |
|---|---|
| pertes par répétition | 50 % et 20 % → **moyenne 35 %** |
| perte des moyennes | (1500 − 900) / 1500 → **40 %** |

Aucune des deux n'est fausse ; elles répondent à deux questions. C'est le même
partage que « global » / « moyen » du rendement, et le module donne les deux
plutôt que d'en choisir une à la place de l'utilisateur — **mais il dit toujours
laquelle il montre**, parce que le tableau ne porte que l'une des deux.

**Le mode est un aiguillage, pas un ajout.** Poser les deux jeux de colonnes
côte à côte mettrait dans le même tableau la perte des moyennes et la moyenne
des pertes, sous des noms proches et avec des valeurs différentes : c'est
exactement la confusion que ce partage existe pour éviter.

Trois cas dégénérés, chacun testé :

1. **Un bloc qui ne porte pas la référence est écarté et nommé.** C'est un
   défaut de plan, pas de mesure — le retirer en silence ferait porter la
   moyenne sur moins de blocs que l'essai n'en compte.
2. **Sans variable de répétition déclarée, le mode refuse.** Toutes les lignes
   tomberaient dans le même groupe, et le calcul rendrait exactement le mode
   « en commun » **sous un autre nom**.
3. **Un écart-type sur une seule répétition vaut `NA`, jamais zéro.** Zéro se
   lirait « aucune variabilité », ce qui est un résultat — même règle que la
   silhouette d'un groupe unique.

#### Le détail par ligne voyage avec le tableau

`hstat_rdt_table()` et `hstat_rdt_table_prete()` attachent `attr(res, "detail")`
— modalité, répétition, rendement. Les pertes par répétition le lisent au lieu
de recalculer les rendements de leur côté : **deux copies du même calcul
finiraient par diverger**, et c'est la dérive que ce dépôt corrige partout
ailleurs. Le détail part aussi au classeur Excel, en seconde feuille — un résumé
seul obligerait à refaire le calcul pour le réanalyser.

**La référence d'un bloc est prise en moyenne** quand elle y est mesurée
plusieurs fois : c'est la seule valeur définie quand il y en a plusieurs.

#### Le suffixe de colonne et le mot du libellé voyagent ensemble

La colonne doit rester **stable** — `Perte_somme_vs_PP` est relue par l'export et
par le graphique — pendant que le libellé suit le vocabulaire du catalogue, qui
dit « cumulé » et non « somme ». Deux listes séparées finiraient par diverger.

Et le libellé est une **phrase entière**, pas un gabarit plus un adjectif :
`trf("Perte de rendement %s vs …", "moyen", ref)` ne traduirait jamais « moyen »
— `trf()` ne traduit pas ses arguments, c'est ce qui protège les données — et
mettre l'adjectif au dictionnaire est précisément ce que ce dépôt interdit,
« moyen » valant *medium* pour une taille d'effet et *mean* en statistique. Six
phrases complètes, donc.

Corollaire : ces gabarits vivent dans une **constante**, et le balayage de
couverture du dictionnaire ne relève que les chaînes **littérales** passées à
`tr()`/`trf()`. Il ne peut donc pas les voir. Un test dédié les garde — même cas
que `HSTAT_ERR_FR`, assemblé à l'exécution lui aussi.

#### Un nom de modalité ne peut pas entrer tel quel dans un nom de colonne

Il vient du fichier : accents, espaces, parenthèses. `.hstat_rdt_slug()` le
réduit, et **distingue les collisions** : « T 1 » et « T-1 » donnent tous deux
`T_1`, et sans `make.unique()` la seconde colonne **écraserait** la première —
l'essai perdrait une référence sans un mot.

#### Un rendement relatif se lit par rapport à 100, pas à zéro

`.hstat_rdt_est_gain()` est vrai pour une perte aussi — toutes deux se lisent
par rapport à zéro — d'où l'ordre des tests dans le module : poser « Gain (%) »
sur un axe de pertes annoncerait l'inverse de ce qu'il porte.

Le rendement relatif, lui, a **100 pour référence** : 100 % veut dire « aussi
productif que la référence ». Le repère y est posé **et l'étendue l'atteint** —
sur une série entièrement au-dessus de 100, ggplot cadre sur les données, la
base de comparaison sort du champ et l'ampleur de l'écart devient invisible.
C'est exactement le défaut déjà corrigé sur le zéro des gains négatifs.

**Un pourcentage est sans dimension** : `HSTAT_RDT_PREFIXES_PCT` déclare les
trois préfixes qui ne se convertissent jamais (`Gain_`, `Perte_`, `Relatif_`).
Un `Perte_*_conv` serait la même faute de catégorie qu'un `Gain_*_conv` — le
même rapport rendrait des pourcentages multipliés par mille.

### Masquer une modalité n'est pas la filtrer

Demandé à l'écran : pouvoir retirer de la figure les modalités qu'on ne veut pas
y voir. La distinction qui fait tout le réglage : **aucun chiffre ne change**.
Les rendements, les gains, l'écart-type et le tableau portent toujours toutes
les modalités ; seule la figure en montre moins. Un filtre, lui, recalculerait
les moyennes sur ce qui reste — et c'est l'assertion qui sépare les deux
comportements dans le test.

Trois points de construction :

1. **On retire avant d'ordonner.** Les niveaux du facteur sont alors ceux qui
   restent, et « valeur croissante » classe ce qui est tracé. Poser le facteur
   d'abord laisserait sur l'axe la **place vide** de chaque modalité retirée.
2. **La liste est construite sur les modalités qui existent**, et la sélection
   survit au recalcul — mais seulement pour ce qui existe encore. Sans
   `isolate()`, lire l'entrée dans son propre `renderUI` ferait boucler le rendu
   sur son écriture ; sans l'intersection, une modalité disparue du nouveau
   fichier resterait masquée sans figurer nulle part, réglage actif qu'aucune
   commande n'affiche.
3. **Une barre absente se nomme.** La note sous la figure liste les modalités
   masquées et rappelle que les calculs les gardent toutes. Une figure à
   laquelle il manque une modalité, sans rien qui le dise, se lit comme un essai
   qui n'en comptait pas davantage — et c'est cette figure-là qui part au
   rapport. Quand le **programme non traité** est masqué sur un graphique de
   gain, on le dit aussi : le sous-titre le cite toujours comme référence alors
   que sa barre de gain nul a quitté la figure.

Et le motif d'un graphique vide doit être le bon : « vérifiez les colonnes »
enverrait chercher un défaut de saisie là où l'utilisateur a simplement tout
masqué.

### L'ordre des modalités est un réglage lu par le réactif

Il était lu dans l'aide `ordonner()`, appelée depuis le réactif : la dépendance
existe bien à l'exécution, mais elle ne se voit pas à la lecture du réactif — et
c'est exactement ce qu'un balayage ne peut pas vérifier. Les réglages sont donc
lus **dans** le réactif et passés en argument. Le test exige les trois
conditions : déclaré dans l'interface, lu par le réactif du graphique, employé.

### La récolte se pèse avant d'être mise en fichier

Un essai de dix traitements sur trois blocs tient en trente lignes. Exiger un
CSV pour trente nombres oblige à ouvrir un tableur, à le nommer, à le relire —
pour un calcul de trois minutes. Le module offre donc les **deux** sources
(`yieldSource`), et la saisie manuelle reprend l'idiome de l'onglet DL50/CL50 :
tableau `DT` éditable, mise à jour par `dataTableProxy`, boutons « Ligne » et
« Vider », collage depuis un tableur.

**`isolate()` dans le `renderDT` n'est pas une précaution, c'est la condition.**
Relire `saisie()` dans le rendu reconstruit la table à chaque cellule modifiée :
la cellule en cours d'édition est détruite sous le curseur.

**La source est un choix, jamais une devinette.** Basculer tout seul sur la
saisie dès qu'un fichier manque — ou l'inverse — ferait changer les chiffres
sans que personne ait rien demandé. Un test lit le corps du réactif `donnees()`
lui-même : poser le choix ailleurs le laisserait sans effet, et l'assertion
passerait quand même si elle balayait tout le fichier (le bloc voisin lit la
même entrée).

**La modalité est du texte, la masse et la surface des nombres.** Passer toutes
les colonnes au même convertisseur numérique fait disparaître le nom du
traitement dès qu'il n'est pas un nombre — c'est-à-dire toujours.

#### L'en-tête se juge sur les colonnes qui doivent être numériques

La règle du collage des DL50 — « aucun nombre sur la ligne entière » — vaut pour
trois colonnes numériques. Ici la première ne l'est jamais : elle n'apprend rien
sur la nature de la ligne. Mais son **en-tête**, lui, peut parfaitement être un
nombre : une campagne (« 2024 »), un numéro d'essai, un code de parcelle. La
règle des DL50 refuserait alors d'y voir un en-tête, le titre des colonnes
partirait dans les données, et le refus parlerait d'une masse illisible sans
jamais dire qu'il s'agissait de l'en-tête.

Corollaire : la reconnaissance est une **heuristique**, donc la ligne écartée se
dit (`r$entete`). Une observation dont la masse serait illisible lui ressemble ;
la taire ferait disparaître une ligne sans cause visible.

Même règle que partout ailleurs pour la virgule : elle n'est un séparateur que
si la ligne ne porte **ni** tabulation **ni** point-virgule. « T0;12,5;0,25 »
sort d'un tableur français, la virgule y est la décimale.

#### Zéro ligne est une demande légitime

`hstat_rdt_saisie_vide(0L)` doit rendre **zéro** ligne : c'est la forme que rend
`hstat_rdt_saisie_propre()` quand rien n'est exploitable. Un plancher à une
ligne y glissait une ligne vide — donc une modalité « NA » parmi les
traitements, exactement ce que le tri devait écarter. Signalé par le test de
mutation, pas à l'écran.

### La palette par défaut de ggplot2 ne passe pas par Brewer

`HSTAT_PALETTE_GG` se pose par `scale_*_hue()`, jamais par `scale_*_brewer()` —
la passer au second la ferait retomber en silence sur une autre palette, et
l'utilisateur croirait avoir changé de couleurs. Elle ne doit surtout **pas**
rejoindre `HSTAT_PALETTES_QUALI` : un test vérifie que chaque entrée de cette
liste existe chez RColorBrewer, et un nom inconnu ferait tomber tout le
graphique de qui l'aurait choisi.

Ce qu'elle apporte : les palettes qualitatives de Brewer **plafonnent** (Set2,
Dark2 et Accent à 8 couleurs, Set1 et Pastel1 à 9, Paired et Set3 à 12).
Au-delà, ggplot avertit et rend les séries surnuméraires en **gris** — un essai
à quinze traitements n'a rien d'exotique en agronomie.

### Un nom de couleur seul est une valeur de données plausible

Les libellés des dégradés étaient « Bleus », « Verts », « Mauve ». Ces mots
peuvent être les modalités d'une colonne du fichier de l'utilisateur : entrés
seuls au dictionnaire, ils seraient traduits jusque **dans** ses données. Le
libellé porte donc ce qu'il est — « Dégradé de bleus » — ce qui le rend à la
fois non ambigu et plus clair à l'écran. Un test barre le retour des mots nus.

C'est la même famille de piège que la règle des cellules `<td>` : la protection
par la longueur est une heuristique, et le meilleur remède reste de ne pas
mettre au dictionnaire un mot qui peut être une donnée.

Au passage, **aucun** libellé de palette n'était traduit — ni les dégradés, ni
les qualitatives (« Set1 - vive », « Dark2 - soutenue »…). Le test vérifie
désormais les trois listes d'un coup : elles sont déclarées une seule fois, il
serait absurde de les couvrir une par une.

## La palette ne se pose qu'à un endroit

Six modules portaient **chacun** leur liste de palettes et leur `switch`, et ils
avaient divergé — la dérive que ce dépôt a déjà corrigée pour les formats
d'image, les champs de DPI et les thèmes.

Deux conséquences, toutes deux mesurées :

- Le post-hoc offrait la palette de ggplot2 sous le libellé **« Défaut
  (gris) »**, qui est **faux** : cette entrée n'ajoutait aucune échelle, si bien
  que ggplot posait la sienne — quinze teintes distinctes sur quinze modalités,
  pas du gris. La palette que l'utilisateur venait chercher était là, sous un nom
  qui la cachait.
- Les seuils d'efficacité ne l'offraient **pas du tout** : leur liste ne
  contenait que des noms RColorBrewer, tous plafonnés. Un essai à plus de huit
  modalités y perdait ses dernières barres en gris.

`hstat_palettes_choix()` déclare la liste, `hstat_scales_palette()` la pose.
`mod_tests`, `mod_threshold`, `mod_yield` et `mod_dl50` y passent tous ; un test
échoue sur tout `scale_*_brewer(palette = …)` reposé à la main dans ces fichiers.

**La palette de ggplot2 vient en tête du catalogue.** C'est la seule qui ne
plafonne pas : quand on ignore combien il y aura de modalités, c'est le seul
défaut sûr. Mesuré — quinze modalités : `ggplot2` rend quinze teintes et aucun
`NA`, `Set2` en rend huit et laisse sept séries en gris.

### Elle se pose, elle ne s'omet pas

Piège attrapé par mutation, et contre-intuitif. Ne **rien** rendre pour
« ggplot2 » donnerait exactement les mêmes couleurs — l'échelle par défaut de
ggplot *est* `hue` —, si bien que le défaut serait invisible sur la seule
teinte. Ce qui se perdrait, c'est tout ce que l'appelant passe à l'échelle : le
module des seuils y fait voyager le **titre de sa légende**, qui disparaîtrait
sans un mot. D'où le `...` de `hstat_scales_palette()`, et l'assertion qui
vérifie que le titre arrive bien jusqu'à l'échelle.

Corollaire symétrique : un nom **inconnu** ne pose rien, plutôt que de retomber
sur une palette Brewer. Lui appliquer `scale_*_brewer()` ferait avertir ggplot à
chaque tracé et rendrait un graphique gris ; ne rien poser laisse l'échelle par
défaut, qui est déjà la bonne.

## « Options du graphique » : un vocabulaire commun, pas douze copies

Demandé à l'écran : « les fonctionnalités de *Options du graphique* dans le
module Visualisation doivent toutes être présentes dans les autres ». La mesure
donne l'écart réel — douze familles de réglages chez `mod_viz`, et de zéro à
onze ailleurs, chaque module ayant recopié à la main celles dont il avait besoin
le jour où on l'a écrit :

| Famille | viz | tests | seuils | rendement | DL50 | explor. | descr. | design |
|---|---|---|---|---|---|---|---|---|
| Titres / libellés | ✓ | ✓ | ✓ | ✓ | — | ✓ | ✓ | ✓ |
| Tailles de texte | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | — | ✓ |
| Gras / italique | ✓ | ✓ | ✓ | ✓ | — | — | ✓ | ✓ |
| Thème | ✓ | ✓ | ✓ | ✓ | ✓ | — | — | — |
| Bornes et pas d'axe | ✓ | ✓ | ✓ | ✓ | — | — | — | — |
| Valeurs portées | ✓ | ✓ | — | ✓ | — | — | — | — |
| **Marges** | ✓ | — | — | — | — | — | — | — |
| **Clés de légende** | ✓ | ✓ | — | — | — | — | — | — |
| **Police de base** | ✓ | — | — | — | — | — | — | — |
| **Trait des axes** | ✓ | ✓ | ✓ | — | — | — | — | — |

**La réponse n'est pas de recopier une douzième fois.** C'est la dérive que ce
dépôt a déjà corrigée pour les formats d'image, les champs de DPI, les thèmes et
les palettes : une liste recopiée finit par diverger, et c'est la copie oubliée
qui ment. `hstat_plot_extras_ui()` déclare, `hstat_plot_extras_lire()` lit et
`hstat_plot_extras_theme()` **applique** — un module l'adopte en trois lignes, et
une correction faite ici profite à tous.

Ce que le kit porte est exactement ce qui manquait partout ailleurs (les quatre
lignes en gras) : la **police de base**, le **trait des axes**, la **taille des
clés de légende** et les **quatre marges**. Ce que chaque module garde en propre,
ce sont les réglages qui parlent de *ses* données — le type de graphique, la
palette, la géométrie, les valeurs portées.

Trois points de construction, chacun testé :

1. **La police de base ne passe pas par le kit de thème.** Elle appartient au
   thème lui-même (`viz_get_theme(..., base_size = o$police)`) : l'appliquer
   après coup ne toucherait que ce que le thème vient de fixer. C'est la seule
   des neuf entrées dont l'emploi ne se voit pas dans
   `hstat_plot_extras_theme()`, et le test l'exige **dans le module**.
2. **Le kit se pose en dernier.** Un thème complet remplace tout ce qui précède :
   posé avant le thème du module, il serait effacé sans un mot.
3. **Le trait d'axe décoché ne pose rien**, jamais un `element_blank()` — sinon
   le réglage *retirerait* les axes d'un thème qui les trace de lui-même
   (« classique »), c'est-à-dire l'inverse de ce qu'il annonce.

La lecture rend une **liste nommée**, jamais les entrées une par une : un module
qui en oublierait une la laisserait sans effet — « déclaré, lu, mais jamais
utilisé », le plus trompeur des trois défauts que ce dépôt traque. Et une saisie
vidée en cours de frappe (`NA`) retombe sur le défaut plutôt que de faire tomber
le graphique ou de redimensionner la figure sous les doigts de l'utilisateur.

Deux corrections à ce tableau, faites en le vérifiant plutôt qu'en le relisant.
La ligne « Marges » cochait `mod_tests` et `mod_design` : `refMargin` est une
**marge d'équivalence**, `svMargin` une **marge d'erreur** d'effectif — deux
paramètres statistiques, aucune marge de figure. Une documentation qui invente
une fonctionnalité est pire qu'une documentation absente : on la cherche.

### Le kit se prend par famille, jamais en bloc

C'est le point qui a décidé de la forme finale. Trois modules portaient **déjà**
une partie de ce vocabulaire, écrite à la main et gardée par des tests : les
comparaisons post-hoc ont le trait des axes et la taille des clés, les seuils
d'efficacité le trait des axes, la DL50 et le plan expérimental leur taille de
police. Leur poser le kit entier déclarerait **deux** réglages pour un même
trait — et c'est le second, invisible, qui finirait par mentir : l'utilisateur
en changerait un pendant que le graphique lirait l'autre.

`familles` voyage donc **avec** la lecture, et ce qui n'est pas déclaré n'est ni
lu ni appliqué. L'appliquer quand même serait le pire des deux mondes : le
réglage propre du module cesserait d'agir *sans un mot*, remplacé par la valeur
par défaut du kit.

Corollaire sur la déduction : on **ne devine pas** les familles d'après la
nullité des entrées. Un réglage déclaré vaut `NULL` tant que le navigateur n'a
pas répondu, et la première figure sortirait alors sans ses marges.

Corollaire sur le libellé : le titre de la carte ne nomme **aucune** famille.
« Cadre, marges et police » annoncerait deux réglages absents dans un module qui
ne prend que les marges — le défaut même que ce dépôt traque, un libellé qui
promet ce que la carte ne porte pas. Elle s'intitule « Mise en forme générale »,
vraie quel que soit le sous-ensemble.

### Adoption : terminée, et mesurée sur l'interface rendue

Les **douze** panneaux de mise en forme de l'application portent désormais les
quatre familles. Ce que chacun a pris est exactement ce qui lui manquait :

| Panneau | Prend du kit | Portait déjà |
|---|---|---|
| `mod_yield` | les quatre | — |
| `mod_posthoc` (tests) | police, marges | trait des axes, clés |
| `mod_threshold` | police, clés, marges | trait des axes |
| `mod_dl50` | trait, clés, marges | police (`gBaseSize`) |
| `mod_design` | trait, clés, marges | police (`dsgFontAxis`) |
| `mod_descriptive` | les quatre | — |
| `mod_explore` (×2) | les quatre, par graphique | — |
| `mod_qualitative` | trait, clés, marges | — (voir ci-dessous) |
| `mod_ml`, `mod_dl`, `mod_timeseries` | trait, clés, marges | police (`<préfixe>Base`) |

Les trois derniers n'ont **aucune ligne** à eux : ils passent par
`hstat_plot_opts_ui()` / `hstat_apply_plot_opts()`, et c'est ce kit-là qui a
adopté celui-ci. Une correction faite au socle leur arrive sans qu'ils y pensent
— c'est exactement ce que la mise en commun promettait.

`mod_design` est un cas à part : ses constructeurs vivent **hors** du
`moduleServer`, mais ses **trois** chemins de rendu du plan (facetté,
facetté par bloc, plan simple) repassent tous par une même aide interne. Le kit
s'y pose une seule fois, à ce point de passage — le poser sur chacun des trois
le recopierait, et c'est la copie oubliée qui ment. Il n'est jamais posé sur une
composition **patchwork** : elle empile plusieurs panneaux, et une marge posée
sur le dernier déplacerait un seul morceau de la figure.

**Une exception, motivée : la police de base de `mod_qualitative`.** Ses quinze
constructeurs posent chacun leur propre thème complet
(`theme_minimal(base_size = 12)`) ; un curseur posé après coup ne toucherait que
ce que ces thèmes ont laissé libre, c'est-à-dire presque rien. Offrir un réglage
que l'image ignore est précisément le défaut que ce dépôt traque — et les
tailles nommées (titre, axes, graduations, légende) y sont, elles, déjà
réglables. Le test porte l'exception et sa raison, plutôt que de la laisser
passer en silence.

### Le test mesure l'interface rendue, pas les appels

Un appel à `hstat_plot_extras_ui()` peut être placé hors du chemin de rendu :
chercher l'appel dans le source dirait « adopté » d'un module dont la page ne
porte rien. Le test **construit** les douze interfaces et relève les
identifiants qu'elles déclarent réellement.

Il compte aussi les **doublons**, et c'est l'autre moitié : deux réglages pour
un même trait, c'est un utilisateur qui en change un pendant que le graphique
lit l'autre. C'est cette assertion qui interdit de poser le kit entier sur un
module qui porte déjà une partie du vocabulaire.

Le compte attendu est le **nombre de panneaux**, pas 1 : `mod_explore` en porte
deux, un par graphique (distribution et valeurs manquantes), et ses deux jeux de
réglages sont légitimes — ils habillent deux figures différentes. C'est le test
qui l'a établi, pas une hypothèse : écrit à 1 partout, il a signalé `mod_explore`
sur les quatre familles.

Cinq mutations le gardent, toutes attrapées : le thème qui ignore `familles`,
l'interface qui les ignore, le kit retiré d'un module, la police redevenue une
constante, et le kit partagé qui perd le sien (neuf échecs, un par module servi).

Deux fonctionnalités de `mod_viz` restent hors du kit et demandent chacune leur
propre travail : l'**éditeur d'étiquettes par niveau** (déjà présent dans
`mod_tests` et `mod_threshold`) et le **rendu interactif**, qui touche au type de
sortie et non au thème. `mod_viz` garde par ailleurs ses propres widgets : c'est
l'implémentation de référence, celle d'où le vocabulaire a été relevé.

### Un thème mort se corrige en croyant corriger le graphique

Trouvé en mesurant les panneaux. `get_plot_theme()` (`mod_tests.R`) lisait
`input$plotTheme`, **qu'aucune interface ne déclare** : elle aurait rendu
« minimal » quoi que l'utilisateur choisisse. Et son nom n'apparaissait qu'une
seule fois dans tout le dépôt — sa propre définition, le critère du code mort.
Retirée.

## Le bac à sable des formules : la porte de demain, pas celle d'aujourd'hui

`hstat_safe_eval()` tient. Vingt-sept tentatives d'évasion ont été essayées une
par une — nom entre accents graves, `:::`, `$` et `[[` sur un environnement,
`match.fun`, `Recall`, `sapply`, `quote`, une formule, `structure`, `attr`, les
structures de contrôle — et **toutes** sont refusées.

Le risque n'est donc pas le code d'aujourd'hui, c'est **l'ajout de demain**. Le
bac à sable tient parce que `HSTAT_FORMULA_FUNS` ne contient que des fonctions
closes sur leurs arguments : y glisser une seule fonction d'ordre supérieur
(`sapply`, `do.call`, `Reduce`) ou une fonction qui résout un nom (`get`,
`match.fun`, `eval`) rouvrirait l'exécution de code arbitraire depuis un champ
de texte, et **rien ne le signalerait**. Un test épingle donc la liste des
portes interdites.

Second garde-fou, et c'est celui qui manquait : **l'évaluation reste close**.
`list2env(funs, parent = emptyenv())` est ce qui empêche un nom absent des
données et de la liste blanche d'être résolu par le chemin de recherche.
Remplacer `emptyenv()` par `baseenv()` ne faisait échouer **aucune** des neuf
assertions d'origine — le test le vérifie désormais sur `pi`, `T` et `letters`.

## Le rang, pas le déterminant — la deuxième fois

`box_m_test()` avait été corrigé sur ce point ; `detect_multivariate_outliers()`
portait **le même défaut**, non corrigé, dans la fonction voisine.

Le déterminant d'une matrice de covariance est homogène à la **p-ième
puissance** d'une unité. Cinq variables mesurées en microgrammes le font tomber
à 8 × 10⁻⁶⁰ alors que le rang reste **plein** : le seuil
`det < .Machine$double.eps` criait donc à la singularité sur des données
parfaitement inversibles, la détection d'outliers s'arrêtait, et le message
accusait les données.

La mesure rend le défaut indiscutable, parce que la distance de Mahalanobis est
**invariante par changement d'échelle** : les mêmes observations rendaient
« 1 outlier » à l'échelle usuelle et « matrice singulière » multipliées par
10⁻⁶. Le test vérifie les deux moitiés — l'égalité des `d2` aux deux échelles,
**et** le refus d'une vraie colinéarité (colonne dupliquée), sans quoi il
passerait aussi sur une fonction qui aurait simplement retiré le garde-fou.

## Un nom de colonne n'entre jamais tel quel dans du balisage

Deux notifications de `mod_tests.R` composaient leur texte avec des **noms de
colonnes venus du fichier** et le passaient à `shiny::HTML()`. Une colonne
« Rendement <2023> » — des chevrons dans un intitulé, c'est courant — voyait
« <2023> » lu comme une balise et **disparaître** : on annonçait à l'utilisateur
un nom qui n'était pas le sien. Le « & » d'un « Masse & surface » ressortait de
même corrompu.

C'est la règle déjà écrite pour les mémos de l'atelier de codage, appliquée aux
deux sites qui l'avaient manquée. Le bénéfice de sécurité (injection dans le
DOM) suit ; le défaut visible, lui, est un nom de variable affiché faux.

## Un déclencheur sans déclaration ne se déclenche jamais

**463 lignes étaient inatteignables.** Un `observeEvent(input$X)` dont aucune
interface ne déclare `X` ne s'exécute pas : le code se lit comme une
fonctionnalité vivante, et rien ne le signale. Neuf déclencheurs étaient dans ce
cas, sur cinq modules.

Le risque n'est pas le poids, c'est de **corriger la copie morte en croyant
corriger l'analyse** — la leçon déjà tirée de `createPlotDownloadHandler`.

### Ce qui manquait d'interface, et l'a reçue

| Fonctionnalité | Ce qui manquait |
|---|---|
| Chi² d'adéquation (analyse, post-hoc, graphique, exports) | tout : contrôles, boîte de résultats, rendus |
| Recodage des modalités (qualitatif) | sélecteur, éditeur, bouton, message — le serveur était complet |
| Personnalisation rapide (visualisation) | le bouton qui ouvre le modal |
| Test de connexion (atelier de codage) | le bouton |

### Ce qui était un doublon, et a été retiré

`testChiSq`, `testMultinomial` et `runChiSqPostHoc2` refaisaient ce que
`runChiSqTest` et `runChiSqPostHoc` font déjà — avec un **second jeu de
sélecteurs**. `runLMPostHoc` était le duplicata *verbatim* du post-hoc que
« Lancer les comparaisons multiples » exécute (mêmes appels, mêmes écritures).

Leur donner un bouton aurait offert deux chemins vers la même analyse, avec deux
listes de variables à tenir d'accord : exactement la dérive que ce dépôt corrige
partout ailleurs. **On ne construit pas l'interface d'un doublon.**

Le chemin retenu est celui qui réutilise les sélecteurs partagés
(`factorVar` / `responseVar`) : une seule façon de désigner les colonnes.

### Le JavaScript d'un module porte le préfixe du module

`Shiny.setInputValue('xLevelOrder', …)` posait l'entrée **sans préfixe**, alors
que le serveur écoute `input$xLevelOrder`, c'est-à-dire `visualization-xLevelOrder` :
le réordonnancement des catégories de l'axe X par glisser-déposer n'arrivait
**jamais**. Même cause pour `event.target.id === 'xOrderEditor'`, que le vrai
identifiant ne satisfait jamais — Sortable n'était plus ré-armé après un redessin.

Le script est donc un **gabarit** : les identifiants y entrent par `ns()`.

### Une sortie de module est toujours namespacée

Cinq panneaux d'interprétation ne s'affichaient jamais — diagnostic du modèle,
QQ-plot, normalité, homogénéité, autocorrélation des résidus. Le serveur les
calculait ; l'interface les posait sans `ns()`, demandant
« qqPlotInterpretation » quand le module publie « tests-qqPlotInterpretation ».
Rien ne lève, la place reste vide.

Un test balaie les UI de module et échoue sur toute sortie non namespacée.

### Le balayage lui-même avait deux angles morts

Écrit trop vite, il signalait trois boutons parfaitement déclarés :

1. **`.` ne franchit pas un retour à la ligne.** Un identifiant posé sur la
   ligne *suivant* `actionButton(` échappait au découpage `^.*\("`.
2. **Le renommage de colonne se déclare en guillemets simples**, depuis le
   JavaScript de DT (`nsId + 'renameColDirect'`). C'est une déclaration valide,
   elle ne ressemble simplement à aucune autre.

Un balayage qui crie au loup finit désactivé : les deux formes sont traitées, et
les trois déclencheurs construits par une aide (`id()` de `mod_ai`,
`torch_install_ui`) sont nommés comme exceptions plutôt que devinés.

## La boîte de résultats est partagée, donc elle dit ce qu'elle montre

Chaque test écrit dans le **même** `values$testResultsDF` : le tableau change
sous les yeux sans que rien ne nomme l'analyse qui vient de le remplir, et deux
tests successifs se ressemblent assez pour qu'on s'y trompe. Un bandeau porte
désormais la famille et le nom du dernier calcul.

Les **détails** propres à un test, eux, vivent dans une boîte qui n'existe à
l'écran que pour ce test — `output.hasRefTest` pour la comparaison à une norme,
`output.hasChiSqTest` pour le chi-deux. C'est `values$currentTestType` qui
tranche : sans lui, la boîte resterait après un autre test et afficherait un
tableau sans rapport avec ce qu'on vient de lancer.

Détail d'implémentation qui coûte cher : `HSTAT_TEST_FAMILLES[[type]]` lève
« subscript out of bounds » sur un nom inconnu — et le nom est **vide** tant
qu'aucun test n'a tourné. `[` rend `NA`, qu'on traite.

## Seuils d'efficacité : comparer chaque modalité au témoin

`hstat_efficacite()` applique la formule d'Abbott — celle de l'agronomie, de la
phytopharmacie et de l'entomologie :

```
efficacité (%) = (témoin − traitement) × 100 / témoin
```

Le module ne faisait que **tracer** des courbes à partir d'une variable
d'efficacité calculée ailleurs ; le calcul se fait désormais dans
l'application, en boucle sur toutes les modalités.

Quatre décisions, chacune testée :

1. **Le témoin vaut zéro par définition, et on l'écrit.** La formule le donne
   bien… sauf si sa valeur est nulle, où elle rend `NaN` (0/0). On pose donc 0
   explicitement : le témoin ne se compare pas à lui-même.
2. **Un témoin nul rend l'efficacité indéfinie pour tout le monde.** Diviser
   par zéro produirait des `Inf` silencieux, qui ressortiraient en graphique
   comme des barres démesurées. On rend `NA` **et on le dit**
   (`attr(res, "message")`).
3. **Une efficacité négative est un résultat, pas une erreur.** Elle signifie
   que la modalité fait moins bien que le témoin ; la borner à zéro masquerait
   précisément ce qu'il faut voir.
4. **Le groupement facultatif est ce qui rend la suite possible.** Sans lui, il
   n'y a qu'une ligne par modalité et plus rien à tester. En calculant
   l'efficacité **dans** chaque répétition (bloc, essai, site), on obtient une
   vraie variable, analysable ensuite par ANOVA ou comparaisons multiples.

Les colonnes `Groupe` et `Variable` **disparaissent** quand elles n'apportent
rien (pas de groupement, une seule variable mesurée) : une colonne vide fait
croire à une information absente.

Le tableau peut remplacer le jeu de travail (`values$data` / `cleanData` /
`filteredData`), ce qui le rend analysable par les autres onglets. Le geste est
annoncé sans détour : remplacer les données de quelqu'un sans le prévenir
serait le pire des services.

### Deux façons de tenir compte des répétitions, deux questions

- **« En commun »** (`mode = "cumul"`) — la moyenne ou la somme de la modalité
  porte sur **toutes ses répétitions** : une efficacité par modalité. C'est le
  chiffre du rapport.
- **« Par répétition »** (`mode = "par_repetition"`) — l'efficacité est calculée
  **dans** chaque répétition : autant de valeurs que de répétitions, donc une
  variable analysable par ANOVA ou comparaisons multiples.

La variable de répétition se déclare dans les deux cas ; c'est le `mode` qui dit
ce qu'on en fait. Le décompte réel apparaît en colonne `Repetitions`.

`var_groupe`, l'ancien argument, **garde son sens d'origine** (découpage par
groupe) : lui donner le nouveau ferait passer un appel existant de 12 lignes à
4, en silence.

### La somme n'est comparable qu'à répétitions égales

C'est le piège de ce module, et il est massif. Avec un nombre de répétitions
inégal, la modalité la plus répétée accumule mécaniquement davantage et
ressort **artificiellement moins efficace** — un artefact de plan pris pour un
résultat. Constaté à l'écran sur un essai où T1 n'a qu'une répétition contre
trois :

| Résumé | Efficacité de T1 |
|---|---|
| moyenne | **60 %** (juste) |
| somme | **86,7 %** (artefact) |

La moyenne n'en souffre pas : le rapport est invariant par changement
d'échelle, et à répétitions équilibrées les deux donnent exactement le même
chiffre — un test le vérifie. L'application signale le déséquilibre plutôt que
de laisser publier le second chiffre.

### Un groupe sans témoin est un défaut de plan, pas de mesure

« Témoin sans valeur mesurable » couvrait aussi le cas où le témoin est
simplement **absent** du groupe. Les deux causes sont différentes et appellent
des gestes différents ; le message nomme désormais le groupe fautif et renvoie
à la variable de groupement.

Constaté en groupant par une colonne qui compte une modalité par ligne — le cas
qu'un utilisateur produit sans y penser en choisissant la mauvaise colonne.

### `<-` ou `<<-` : le miroir du piège de `mod_tests.R`

Dans le **corps** d'une fonction, une boucle `for` ne crée pas de cadre : `<<-`
y écrit dans l'environnement **englobant** et saute la variable locale, qui
reste vide. C'est l'exact opposé du cas des gestionnaires d'erreur, où `<<-`
est indispensable.

Le balayage du dépôt ne couvre que les gestionnaires ; celui-ci s'est vu parce
que le message attendu ne sortait pas. Un test vérifie que la liste se remplit.

### Le graphique lit une source, pas `values$filteredData`

Tracer les efficacités calculées obligeait à **remplacer** le jeu de travail
puis à re-choisir X et Y — un détour qui fait perdre le fichier d'origine pour
un simple graphique. Le module passe donc par `source_data()`, qui rend soit le
fichier chargé, soit le tableau d'efficacités. Le bouton « Utiliser comme jeu
de données » reste, mais pour les **autres** onglets ; ici il n'est plus requis.

Quand la source est le tableau calculé, `Modalite` et `Efficacite` sont
présélectionnés : ses colonnes portent des noms connus, offrir la première
colonne venue serait gratuit.

### Un réactif ne s'appelle jamais lui-même

La bascule ci-dessus a été posée par substitution mécanique de
`values$filteredData` en `source_data()` — qui a touché **le corps de
`source_data` lui-même**. R s'arrête alors sur « C stack usage is too close to
the limit » et **l'application ne démarre plus du tout** : une panne totale
pour une ligne, invisible à l'analyse syntaxique puisque le code est
parfaitement valide.

Un test balaie les `X <- reactive({...})` et échoue si le corps appelle `X()`.
Il **retire les commentaires par l'analyseur de R**, pas par une heuristique :
il s'était signalé lui-même sur le commentaire documentant la correction, et un
faux positif permanent finit toujours par faire désactiver le test.

## Une boîte vide occupe la place des réglages

Six boîtes se construisaient **à chaque ouverture de l'onglet**, avant tout
calcul : « Analyse multivariée assistée », « Transformation des variables »,
« Résultats des tests », et les trois post-hoc (Régression/GLM, MANOVA/PERMANOVA,
Mesures répétées). Elles ne portaient rien, et elles poussaient hors de l'écran
la seule chose qu'on venait régler.

Elles passent par `conditionalPanel(ns = ns, condition = "output.hasXxx")` —
l'idiome déjà employé par `output.hasRefTest` et `output.hasChiSqTest`. Le
drapeau est un `reactive()` doublé de
`outputOptions(..., suspendWhenHidden = FALSE)` : **sans lui la boîte ne
réapparaîtrait jamais**, un output suspendu ne se recalculant pas.

Trois conséquences, chacune gardée par un test :

1. **Les panneaux « aucun résultat calculé » sont devenus inatteignables.** Ils
   vivaient *dans* la boîte, sous `!output.hasXxx` : la boîte étant maintenant
   absente tant qu'il n'y a rien, cette branche ne s'évalue plus jamais. Du code
   mort dans une branche morte est pire qu'absent — on le corrige en croyant
   corriger l'affichage.
2. **Un des boutons ainsi retirés ne pouvait que refuser.** Le second
   « Diagnostiquer mes données » (`runManovaDiagnostic2`) vivait dans la boîte
   d'attente multivariée, celle qui s'affichait tant que MANOVA n'était **pas**
   possible — or son gestionnaire exige deux variables réponses. Il refusait par
   construction. Un seul point d'entrée désormais.
3. **La transformation est un outil, pas un résultat.** Elle ne se déclenche par
   aucun calcul : elle se déplie sur une case à cocher
   (`input.showTransformTools`) posée juste au-dessus. « Sollicitée » a ici un
   sens littéral.

Piège d'édition rencontré deux fois, et il vaut pour toute suppression dans une
liste d'arguments : **la virgule de la fratrie précédente ne se retire que si
l'élément supprimé était le dernier**. Les trois panneaux post-hoc l'étaient, le
panneau multivarié non — le retirer en enlevant la virgule cassait l'analyse
syntaxique quarante lignes plus haut, à un endroit sans rapport visible.

### Renommer une modalité sur l'axe, sans toucher aux données

L'onglet des comparaisons post-hoc savait **réordonner** ses modalités, pas les
renommer : un code de traitement (« 2SP(0,5)&2PV ») restait tel quel sur la
figure publiée, alors que le **titre** de l'axe, lui, était déjà réglable
(`customXLabel` / `customYLabel`). Un champ par niveau, un bouton
« Appliquer les étiquettes », et `scale_x_discrete(labels = ...)`.

`hstat_etiquettes_x()` (`Utils.R`) porte la règle. La clé est le niveau
d'origine ; une étiquette vide ou absente laisse le niveau tel quel — on
n'invente rien.

**Le piège est la collision.** Deux modalités renommées pareil se lisent comme
une seule : ggplot les affiche sous le même nom, et les lettres de groupes
deviennent contradictoires — « a » et « b » sur ce qui paraît être une même
barre. Les niveaux fautifs gardent donc leur nom d'origine, et les étiquettes en
cause sont **nommées**. Y compris la collision avec un niveau qu'on n'a *pas*
renommé, cas que la seule détection de doublons parmi les saisies laisserait
passer.

Les étiquettes ne sont relues **qu'au clic** : les appliquer à la frappe
reconstruirait la figure à chaque lettre tapée.

### Deux boutons créés hors du namespace de leur module

Les flèches haut/bas de l'éditeur d'ordre post-hoc s'écrivaient
`actionButton(paste0("moveUp_", i), …)`, sans `ns()`. Créés au niveau supérieur,
`input$moveUp_1` — qui lit `<module>-moveUp_1` — ne les voyait **jamais** :
l'ordre des catégories ne bougeait pas, et rien ne le disait. Même famille que
le `Shiny.setInputValue('xLevelOrder', …)` non préfixé déjà corrigé dans
`mod_viz.R`, et même remède.

Le calcul des niveaux existait par ailleurs en **deux copies** ; il est passé
dans un réactif unique (`posthoc_x_niveaux()`), l'observateur des étiquettes en
étant le troisième lecteur.

## `invalidateLater()` dans un `observeEvent` est une boucle infinie

`observeEvent(input$xLevelOrder, { … invalidateLater(50) })` ne « retarde » rien :
l'observateur se **relance toutes les 50 ms, indéfiniment**, et réécrivait à
chaque passage un `plotUpdateTrigger` neuf — donc le graphique se reconstruisait
vingt fois par seconde jusqu'à la fin de la session. Le nouvel ordre des
catégories s'appliquait bien ; c'est l'écran qui ne se stabilisait plus, ce qui
se lit exactement comme « le changement ne s'applique pas ».

Vérifié avant de conclure, parce que le symptôme accusait le mauvais coupable :
`plotData()` applique l'ordre personnalisé sur **seize** combinaisons de
(colonne texte / facteur) × (type auto, texte, facteur, catégorielle) ×
(agrégation ou non), et le glisser-déposer délivre bien son ordre au serveur —
mesuré au navigateur. Le défaut n'était pas dans la logique d'ordre.

## Une agrégation numérique ne porte jamais sur une variable de texte

`aggregatedData()` le savait déjà — variable Y non numérique, on bascule en
comptage **et on le dit**. Les agrégations **automatiques** de l'onglet
Visualisation, celles qui se déclenchent quand plusieurs lignes partagent la
même abscisse sans que l'utilisateur ait coché l'agrégation, ne le savaient pas :
elles appelaient `mean()` sans regarder le type.

Sur une date de traitement notée « T1+13 », R rend `NA` en avertissant — **une
fois par groupe**. Onze groupes, onze avertissements dans la console, et une
courbe entièrement vide sans un mot à l'écran. Signalé à l'usage.

`hstat_y_agregeable()` (`Utils.R`) est la porte unique : numérique, booléen ou
date. Les deux agrégations automatiques la consultent, et à défaut tracent les
observations telles quelles en le disant.

Même famille pour le camembert, l'anneau et la carte de proportions : `sum()`
sur une colonne de texte **lève**, et fait tomber tout le graphique. Les parts
se pèsent donc par une colonne numérique, ou se **comptent** — ce qui est le cas
d'usage courant d'un camembert sur une variable qualitative.

## Le rendement est parfois déjà calculé

Beaucoup de fichiers d'essai portent une colonne « t/ha » sortie du logiciel de
pesée ou d'une campagne précédente, et leur propriétaire vient ici pour
**comparer**, pas pour recalculer. Exiger masse + surface était une friction
pure.

`hstat_rdt_table_prete()` rend un tableau de **même forme** que
`hstat_rdt_table()` — mêmes noms de colonnes, mêmes attributs, même discipline
de message — pour que les gains, les graphiques, les exports et la conversion
d'unités marchent sans une ligne de plus. `hstat_rdt_complet()` aiguille sur
`var_rendement`.

Trois décisions, chacune testée :

1. **`Rendement_global` est absent, et c'est voulu.** La masse totale rapportée
   à la surface totale n'est pas calculable sans les surfaces. La remplacer par
   la moyenne annoncerait une pondération par la surface qui n'a pas eu lieu —
   or c'est précisément la distinction que ce module existe pour tenir. La carte
   de résumé porte alors le rendement **moyen**, sous son propre libellé :
   afficher « — » sous un titre qui promet un global laisserait croire à un
   calcul raté.
2. **Une mesure incalculable ne s'offre pas.** Le sélecteur « Mesure
   représentée » est construit depuis les colonnes réellement présentes. La
   laisser dans la liste rendrait un graphique vide sans dire pourquoi — et
   laisser le choix s'y figer le rendrait vide **après** avoir marché, ce qui
   est pire.
3. **L'unité est déclarée, jamais devinée.** Sans masse ni surface,
   l'application ne peut pas l'inférer, et un axe de rendement sans unité n'est
   pas un résultat (même règle que la DL50). Déclarée, elle titre l'axe **et**
   rend la conversion possible — le chemin court ne perd donc rien.

Le chemin court donne **les mêmes nombres** que le chemin long sur le même essai
(moyenne, somme, écart-type, erreur-type, gains) : c'est ce qui autorise à
l'offrir, et un test le vérifie plutôt que de le supposer.

## Un widget hors du namespace de son module n'existe pour personne

C'est le défaut le plus silencieux du dépôt, et il s'est présenté **quatre
fois**. Un widget créé sans `ns()` porte l'identifiant `xLevel_Alpha` ; le
serveur du module lit `input[["xLevel_Alpha"]]`, c'est-à-dire
`visualization-xLevel_Alpha`. Les deux ne se rencontrent jamais. **Rien ne lève,
rien ne s'affiche de travers — le réglage ne fait simplement rien.**

Quatre fonctionnalités entières étaient mortes :

| Widget | Ce qui ne marchait pas |
|---|---|
| `xLevel_*` | Le **renommage des étiquettes de l'axe X**, et avec lui le préfixe, le suffixe, la casse et la remise à zéro, qui lisent les mêmes champs |
| `legendLevel_*` | Le renommage des **étiquettes de légende** |
| `curveColor_*` | Le **choix de couleur par courbe** : chaque courbe gardait sa couleur par défaut |
| `moveUp_` / `moveDown_` | Les flèches d'ordre des catégories post-hoc (déjà corrigé) |

Mesuré au navigateur avant correction : trois champs posés, **aucun** ne portait
le préfixe, et le clic sur « Appliquer » ne produisait **aucune** notification.
Après : `visualization-xLevel_Alpha`, « Labels appliqués : 3 niveaux mis à
jour. », et le nouveau libellé remonte jusque dans la liste d'ordre.

Un test balaie désormais **tous** les constructeurs de widgets des modules et
exige que le premier argument traverse `ns()`. Il regarde le premier argument
en entier, à n'importe quelle profondeur : `ns(paste0("x_", i))` et
`paste0(ns("x"), i)` sont tous deux acceptés.

**Un module peut se donner son propre raccourci**, et le test doit le savoir :
`mod_ai.R` définit `id <- function(s) ns(...)`. Le test relève donc les
fonctions du fichier dont le corps appelle `ns` et les accepte au même titre —
les compter pour fautives ferait échouer le test sur du code sain.

C'est ce test qui a trouvé la quatrième occurrence : je n'avais vu que trois.

## Un bouton déclaré est un bouton branché

« Actualiser le graphique » — pleine largeur, vert, `btn-lg`, le geste le plus
visible de l'onglet Visualisation — n'était relié à **aucun** observateur. Deux
autres étaient dans le même cas :

- « Aperçu » à côté du sélecteur de thème. Le thème est lu par le réactif du
  graphique, donc il s'applique déjà à la seconde où on le choisit : le bouton
  ne pouvait rien apporter. Il est **retiré** au profit d'une note — un bouton
  inerte à côté d'un réglage qui marche fait croire que le réglage attend un
  clic.
- « Afficher quand même », proposé au-delà de cinquante niveaux. Il **promettait
  une issue** que le clic ne donnait pas. Le plafond est désormais levable, et
  il se referme au changement de variable X : cinquante étiquettes acceptées sur
  une colonne ne disent rien de la suivante.

Un test balaie les `actionButton` / `actionLink` des modules et échoue sur tout
identifiant qu'aucun `input$` ne lit.

## La règle du `tryCatch` autour d'une boucle n'était pas appliquée aux modèles

Elle est écrite ici depuis `mod_tests.R` et l'ANOVA, et **trois** analyses ne la
suivaient pas : la régression linéaire, le GLM et le modèle mixte enveloppaient
d'un seul gestionnaire **toute la boucle sur les variables réponses**. Une
variable qui échoue emportait donc les résultats de toutes les autres.

Chaque itération porte désormais sa garde, et ce qui échoue devient une **ligne
nommée** (`hstat_err_fr()`) au lieu d'un vide. `<<-` est indispensable dans le
gestionnaire — la règle déjà écrite plus haut pour les six analyses de
`mod_tests.R`.

### Le cas dégénéré le plus ordinaire : une colonne constante

Ce n'est pas un cas exotique, c'est celui qu'un fichier d'essai produit tout
seul. Avec un prédicteur constant, R ne garde que l'ordonnée à l'origine, et
**deux** choses cassent d'un coup :

```
summary(lm(y ~ cst))$fstatistic   ->  NULL   puis round(NULL[1], 4)
                                          -> « non-numeric argument to mathematical function »
nrow(summary$coefficients) == 1   ->  2:1 vaut c(2, 1)
                                          -> « subscript out of bounds »
```

`2:n` s'inverse quand `n < 2` : c'est le même piège que `sample(x, n)` sur un
`x` de longueur 1, déjà documenté. On écrit **`seq_len(n)[-1]`**, qui rend le
vide quand il n'y a rien à parcourir.

Et le modèle sans pente n'est pas une erreur de l'utilisateur, c'est un
résultat : la ligne le dit — « tous les prédicteurs sont constants ou
colinéaires » — plutôt que de rendre un `NA` nu.

**Un prédicteur facteur constant, lui, fait lever `lm()` elle-même**
(« contrasts can be applied only to factors with 2 or more levels ») : c'est la
garde par itération qui le rattrape.

### Conséquence à ne pas manquer quand on pose une garde par itération

Le tableau peut désormais être **rempli de lignes d'échec alors qu'aucun modèle
n'a été ajusté**. `values$currentModel <- model` lisait alors une variable qui
n'existe pas, et `model_list[[length(model_list)]]` valait `[[0]]` — « subscript
out of bounds », c'est-à-dire la chute que la garde venait précisément
d'éviter. Les trois analyses vérifient donc `length(model_list)` avant
d'enregistrer un modèle.

### Un balayage qui colle les jetons avec un espace ne rencontre rien

Attrapé par mutation, pas par relecture. `getParseData()` rend les jetons un par
un — « 2 », « : », « nrow », « ( »… — et les joindre par un espace donne
`2 : nrow ( coef_table )`, qu'aucun motif écrit en R ne rencontre. La première
version de l'assertion sur `2:nrow(coef_table)` **ne pouvait donc pas échouer**.
Les jetons se collent sans séparateur.

C'est la troisième fois que l'outil de mesure ment dans le sens rassurant, après
le filtre du banc de mutation et les colonnes en octets de `getParseData()`.

## Une étiquette de comparaison ne se découpe pas sur son séparateur

Le défaut le plus coûteux trouvé jusqu'ici, parce qu'il est **muet** et qu'il
sort un chiffre publiable.

`TukeyHSD` nomme ses lignes « B-A », `FSA::dunnTest` « A - B ». Les quatre blocs
de lettres CLD découpaient l'étiquette sur le tiret. Cela marche tant qu'aucun
nom de traitement n'en contient — et « T-1 », « Rdt-2023 », « 2SP-0,5 » sont la
règle en agronomie, pas l'exception.

`strsplit("T-2-T-1", "-")` rend **quatre** morceaux ; la garde
`length(pair) == 2` écarte la paire, et sa p-value reste à la valeur
d'initialisation : **1**, c'est-à-dire « pas de différence ».

Mesuré : trois groupes à 10, 20 et 30, Tukey donne p = 4 × 10⁻¹⁴ sur chaque
paire, et les lettres sortaient **`a | a | a`**. Un résultat parfaitement
plausible, entièrement faux, recopié tel quel dans un rapport.

On ne découpe donc pas : **on rapproche des niveaux connus**.
`hstat_paire_niveaux()` essaie chaque position du séparateur et garde la coupe
dont les deux moitiés sont des niveaux du facteur.

Trois décisions, chacune testée :

1. **Zéro coupe valide** → `NULL` : l'étiquette ne parle pas de ces niveaux.
2. **Plusieurs coupes valides** → `NULL` aussi. Avec « A », « B », « A-B » *et*
   « B-A » au catalogue, « A-B-A » se lit des deux façons ; aucune méthode ne
   peut trancher, et deviner serait pire que s'abstenir. Une seule coupe valide
   suffit en revanche, même si un niveau porte un tiret.
3. **Ce qui n'a pas pu être rapproché est nommé** (`attr(pmat, "non_resolues")`).
   La case garde alors un 1, donc « pas de différence » : le taire ferait
   publier des lettres optimistes sans le moindre signe.

`hstat_pmat_comparaisons()` porte la matrice pour les quatre blocs, qui la
recopiaient. `build_pvalue_matrix()`, elle, recevait déjà `Niveau1` / `Niveau2`
en colonnes — c'est la bonne forme, et elle existait à côté sans être employée.

## Le coefficient de variation : deux divisions par zéro et un signe

`sd / mean` rendait **`Inf`** dès que la moyenne valait zéro — une valeur
d'apparence normale dans une cellule de tableau, une barre démesurée en
graphique — et un CV **négatif** sur des données de moyenne négative (un gain,
un écart à une norme, une anomalie de température).

Un coefficient de variation négatif n'existe pas : c'est une dispersion
*relative*, et la convention la prend en valeur absolue. Moyenne nulle ou
incalculable → `NA`, qui s'affiche « — » et ne trompe personne.

**Il en existait deux définitions** : celle du socle et une copie dans
`mod_tests.R`, qui divergeait — et qui levait « missing value where TRUE/FALSE
needed » sur une colonne entièrement vide, `sd(NA, na.rm = TRUE) == 0` valant
`NA`. Une statistique n'a qu'une définition ; la copie a été retirée.

## Une graine posée dans une boucle doit varier avec la boucle

`hstat_set_seed(input$globalSeed)` vivait **dans** la boucle de stabilité du
clustering : les trente sous-échantillons étaient trente copies du **même**
tirage. Mesuré : un seul tirage distinct sur cinq.

Trois conséquences, toutes muettes : l'écart-type des indices de Rand valait
**0** — donc « parfaitement reproductible » —, la moyenne portait sur un seul
échantillon, et le verdict affiché (« Excellente stabilité », « Faible
stabilité ») ne décrivait qu'un tirage. Un bootstrap dont les réplicats sont
identiques ne mesure plus rien.

Posée **avant** la boucle, la graine garde la reproductibilité — deux sessions
de même graine rendent la même suite — et les trente tirages redeviennent
différents entre eux, ce qui est tout l'objet de la méthode.

**La règle est « elle varie », pas « elle est absente ».** `mod_design.R` pose
légitimement `set.seed(base_seed + tt * 7919L)` dans une boucle : c'est ainsi
qu'une randomisation par bloc reste reproductible.

Et **c'est la boucle la plus intérieure qui compte**. Une première version du
balayage s'arrêtait à la première boucle englobante trouvée — l'extérieure — et
signalait `mod_design.R` à tort. Une graine qui varie avec la boucle du dessus
laisse malgré tout les réplicats de la boucle du dessous identiques.

Détail d'implémentation, attrapé par mutation : **la variable de boucle se lit
sur la ligne source, pas dans l'arbre**. R range le `b` de `for (b in ...)`
sous un nœud `forcond`, et non parmi les enfants directs de l'expression `for` ;
l'y chercher rendait `NA`, et l'assertion ne pouvait alors rien signaler.

## `safe_cor` sur un tableau sans colonne

`sapply()` sur un tableau vide rend `list()`, et `df[, list()]` lève
« invalid subscript type 'list' ». Le cas s'atteint dès que le filtrage a tout
retiré, et `safe_cor` alimente une sortie Shiny — où une erreur fait tomber le
panneau entier. `vapply(df, is.numeric, logical(1))` rend `logical(0)` et
traverse sans broncher.

## Un groupe d'une seule observation n'a pas de dispersion

`pairwise_permanova()` ne gardait qu'une borne sur l'effectif **total**
(`nrow(Yp) < 4`). Une paire de 12 contre 1 la franchissait donc, et `adonis2`
rendait un p parfaitement plausible — mesuré : **p = 0,08, « Non
significatif »**. Or un groupe d'une observation n'a pas de dispersion
interne : la non-significativité y est un artefact d'effectif, pas un résultat.

La garde porte désormais sur le **plus petit des deux groupes**, et les
colonnes `n1` / `n2` disent pourquoi la ligne vaut `NA`.

Bonne forme déjà en place, à ne pas défaire : la fonction rend `Niveau1` et
`Niveau2` en **colonnes séparées**, jamais concaténés dans une étiquette. C'est
exactement ce qui rend le tiret inoffensif ici, là où les lettres CLD s'y
cassaient.

## Une donnée d'essai doit rendre la différence mesurable

Troisième leçon de la même famille que « précision et rappel coïncident sur une
matrice équilibrée », et celle-ci s'est prise deux fois.

Le test du sens (`alternative`) des corrélations comparait un p unilatéral à la
moitié du bilatéral **sur une corrélation quasi parfaite** : p vaut ~1 × 10⁻¹²,
sa moitié en diffère de 7 × 10⁻¹³, soit *moins* que toute tolérance
raisonnable. L'assertion passait donc même en ignorant complètement
`alternative` — mutation non attrapée. Sur une corrélation **faible**
(p ≈ 0,3), la moitié se distingue.

Règle : quand une assertion porte sur un **rapport** entre deux quantités,
vérifier d'abord que les quantités sont d'un ordre de grandeur où la tolérance
mord.

## Un niveau écarté change la correction des p-values restantes

`manova_simple_effects()` et `permanova_simple_effects()` n'attachaient leur
motif que si **tous** les niveaux échouaient. Quand un seul tombait — réponses
colinéaires, sous-groupe trop petit — il disparaissait du tableau sans un mot,
et l'utilisateur lisait des effets simples pour deux niveaux sur trois en
croyant les avoir tous. La version non paramétrique ne collectait même pas les
niveaux écartés.

**Et le coût n'est pas seulement d'affichage.** La correction de Bonferroni
porte sur les tests **restants** : un niveau escamoté rend les p-values
survivantes *moins* corrigées, donc plus facilement significatives. Mesuré :
`p_adj` passe de 5,5 × 10⁻¹¹ à 2,8 × 10⁻¹¹ par la seule disparition d'un
niveau.

Les deux fonctions nomment donc les niveaux écartés et disent sur combien de
tests porte réellement la correction. **Et le module l'affiche** : une alerte
que personne ne lit ne vaut rien — c'est la moitié du travail que le dépôt a
déjà oubliée ailleurs (le message de repli de `hstat_report_render()`).

## Le test global d'abord : un post-hoc n'est pas un test indépendant

Signalé à l'usage. L'ANOVA rend p > 0,05 — « aucune différence » — et le
post-hoc classe pourtant les modalités en **a, ab, b, c, bc, d…** Les deux
affirmations se contredisent dans le même rapport.

**La cause dépend de la méthode, et il faut la nommer plutôt que tout aplatir :**

| Méthode | Contrôle du risque | Verdict |
|---|---|---|
| **LSD (Fisher)**, **Duncan** | aucun — protégées *par construction* | leur emploi sans F significatif gonfle le risque : c'est une faute |
| **REGW**, **Waller-Duncan** | propre procédure, mais qui **ne suit pas le F** | séparent sous une ANOVA non significative, mesuré |
| **Tukey**, **SNK**, **Bonferroni** | intégré | un désaccord avec le test global est **rare mais légitime** — deux tests différents, deux puissances |
| **Scheffé** | intégré | ne *peut pas* séparer quand F ne l'est pas |
| **Games-Howell** | intégré, mais sa référence est **Welch** | voir ci-dessous : le comparer à l'ANOVA classique efface un résultat réel |

Mesuré sur 300 jeux **sans effet réel** dont l'ANOVA est non significative : les
comparaisons non ajustées (le LSD) séparent quand même dans **30 %** des cas,
Tukey dans **0 %**.

### La ligne REGW / Waller-Duncan a d'abord été écrite fausse

J'avais rangé REGW parmi les méthodes à contrôle intégré dont le désaccord est
rare. `agricolae` n'étant installable ni depuis CRAN (bloqué par le mandataire)
ni depuis apt, la ligne reposait sur ce que je croyais savoir de la méthode, pas
sur une mesure — et personne ne pouvait la vérifier.

Le paquet installé, la mesure la contredit. Sur un essai à six modalités,
ANOVA p = 0,1207, `agricolae` 1.3-7 :

| sépare quand même | ne sépare pas |
|---|---|
| **LSD**, **Duncan**, **REGW**, **Waller-Duncan** | Tukey, SNK, Scheffé, Bonferroni |

**Quatre méthodes sur sept**, pas deux. La protection ne couvre donc pas un cas
marginal, et l'encadré de l'interface qui annonçait le contraire a été refait.

Côté non paramétrique, même essai, Kruskal-Wallis p = 0,2534 : Dunn, Conover et
Nemenyi (PMCMRplus) rendent **une seule lettre** ; `agricolae::kruskal` en rend
**trois**.

### Games-Howell se juge sur Welch, jamais sur l'ANOVA classique

C'est le défaut que la mesure a trouvé **en plus** de celui qu'elle venait
confirmer, et il va dans le sens le plus coûteux : la protection *efface* un
résultat vrai.

Games-Howell ne suppose pas les variances égales — c'est sa raison d'être. Son
test global n'est donc pas l'ANOVA de Fisher mais l'**ANOVA de Welch**. Sur cinq
groupes à σ = 1 et un à σ = 20 :

| | p |
|---|---|
| ANOVA classique | **0,2452** (non significative) |
| ANOVA de Welch | **0,0001** (significative) |

Protéger les lettres de Games-Howell avec l'ANOVA classique les aplatit toutes
sur « a » alors que son propre test global est franchement significatif. On
n'affiche pas un résultat douteux : on en **supprime** un bon, et sans un mot —
c'est le mode de défaillance que ce dépôt traque partout ailleurs.

`hstat_omnibus()` prend donc un argument `variances`, et
`HSTAT_POSTHOC_WELCH` / `hstat_omnibus_variances()` déclarent la règle **une
seule fois** : les deux sites de post-hoc (comparaisons multiples et effets
simples) la lisent, ils ne peuvent pas diverger. Le test exige que les deux
références soient **discernables sur le jeu d'essai** — sans quoi l'assertion
passerait avec ou sans le correctif.

### Les effets simples n'étaient pas protégés

`perform_simple_effect_posthoc()` — le post-hoc du facteur 1 *à l'intérieur*
d'un niveau du facteur 2 — construisait ses lettres sans regarder aucun test
global. La protection posée sur les comparaisons multiples ne l'atteignait pas :
c'est une autre fonction, un autre chemin. Elle y est désormais, avec le test
global de **l'effet simple** — calculé sur le sous-tableau, pas sur le tableau
entier : c'est ce sous-groupe-là qui est comparé.

### `summary(aov)` remplit ses noms de ligne d'espaces

Trouvé **par** le test précédent, et c'est tout l'intérêt de la méthode : je
cherchais à protéger les effets simples, et il n'y en avait aucun à protéger.

La décomposition bidirectionnelle ne se déclenche que si l'interaction est
significative, et la p-value se lisait ainsi :

```r
interaction_row <- paste(fvar1, fvar2, sep = ":")     # « F1:F2 »
if (interaction_row %in% rownames(anova_res)) ...     # TOUJOURS FAUX
```

`summary(aov)` rend `"F1:F2      "` — le nom est **rempli d'espaces** pour
aligner la colonne. La comparaison exacte ne colle donc jamais,
`interaction_pvalue` restait `NA`, et l'onglet « Effets simples » restait vide
**même sur une interaction à p = 1,4 × 10⁻⁶**. Aucune erreur, aucun message :
la fonctionnalité était là, entière, et inatteignable.

`trimws()` sur les noms de ligne, et `match()` plutôt que `%in%` pour tenir la
position. Le test épingle le piège **et** le remède (`expect_false` sur la forme
exacte, `expect_true` sur la forme élaguée) : le remède seul ne dirait pas
pourquoi il existe.

### Les paquets se prennent au miroir CRAN de GitHub

`agricolae` et `PMCMRplus` ne sont ni sur apt (~1130 `r-cran-*`, aucun des deux)
ni joignables sur CRAN depuis ce conteneur. `github.com/cran/<paquet>`, lui,
répond :

```sh
git clone --depth 1 https://github.com/cran/agricolae.git && R CMD INSTALL agricolae
```

Chaîne réelle : `AlgDesign` pour agricolae ; pour PMCMRplus, `gmp`, `Rmpfr`,
`SuppDists`, `kSamples` viennent d'apt (`r-cran-*`), `BWStest` du miroir, et il
faut **`gfortran`** — le paquet porte du Fortran, et son absence sort en
« gfortran: command not found » au milieu de la compilation.

`FSA` n'a pas été installé : sa chaîne (`dunn.test` → `scrutiny` → `corrr` →
`seriation`) n'a pas de fin visible, et le module appelle Dunn par PMCMRplus.

**Et la CI les nomme désormais.** Ils y arrivaient comme dépendances
transitives — donc par chance : une reconstruction du cache les ferait
disparaître, et les trois tests qui gardent la protection des lettres se
sauteraient **en silence**. C'est la règle déjà écrite pour l'intégration
continue, et elle vaut aussi pour un paquet qu'on n'a pas eu à installer
soi-même : ce qui n'est pas déclaré n'est pas garanti.

D'où le choix : la protection est le **défaut** — c'est la convention
agronomique, et c'est ce que l'utilisateur attend en lisant ses lettres — mais
elle **se décoche**, parce qu'un désaccord Tukey/ANOVA est un fait, pas un
défaut.

**Et dans les deux cas le test global est affiché à côté des lettres**
(colonnes `Test_global` et `p_global`). Le lire dans un autre onglet est
précisément ce qui rendait la contradiction invisible : on publiait des lettres
sans savoir si l'analyse d'ensemble les autorisait.

`NA` n'est **pas** traité comme « non significatif » : un test global
incalculable ne prouve rien, ni dans un sens ni dans l'autre. On laisse alors
les lettres, et on le dit — la règle du dépôt, ne jamais brancher sur une
statistique non calculable.

### La synthèse post-hoc se lit comme un tableau d'article

Demandé à l'écran, croquis à l'appui : une ligne par modalité, une colonne par
variable, « moyenne ± dispersion groupe » dans chaque case, puis sous chaque
colonne le **test global** — ddl, statistique, N, P. Deux synthèses, l'une à
l'écart-type, l'autre à l'erreur-type, affichées sous le tableau des effets
principaux et écrites au classeur : une feuille par dispersion
(`Moyenne_ET_groupe`, `Moyenne_ES_groupe`), où plusieurs tables s'empilent,
chacune sous son intitulé.

`hstat_posthoc_synthese()` (`R/utils.R`) compose ; le module ne fait que lire.
La statistique et ses ddl voyagent désormais avec chaque ligne de résultat
(`Statistique_globale`, `ddl_global`), comme le test et sa p-value.

Trois décisions, chacune testée :

1. **Le symbole suit le test** (`HSTAT_POSTHOC_SYMBOLES`) : F pour l'ANOVA de
   Fisher, W pour celle de Welch, H pour Kruskal-Wallis. Quand deux colonnes ne
   portent pas le même test, l'étiquette les nomme tous et chaque case dit le
   sien — « F » sous un Kruskal-Wallis serait un chiffre juste sous un nom faux.
2. **Les effets simples ont leur table**, après les effets principaux : un effet
   simple a son propre test global (le facteur testé à l'intérieur d'un niveau
   du facteur fixé, calculé sur ce sous-tableau), donc sa propre table,
   intitulée « Facteur testé | Facteur fixé=niveau ». Dans le classeur, toutes
   les tables d'une dispersion tiennent dans **une** feuille, chacune sous son
   intitulé ; les colonnes gardent le nom exact des variables.
3. **La précision est celle de l'affichage** (`hstat_dec_affichage()`), la même
   que le tableau voisin ; un groupe absent laisse la case sans « NA ».

#### Et les tests sans post-hoc : deux modalités, une norme, deux mesures appariées

La même synthèse sous la boîte « Résultats des tests », et au classeur. Trois
constructeurs (`hstat_synthese_groupes()`, `hstat_synthese_reference()`,
`hstat_synthese_apparie()`) rendent un bloc **au format des résultats
post-hoc** : `hstat_posthoc_synthese()` le lit sans savoir d'où il vient.

| Test | Lignes | Symbole |
|---|---|---|
| t de Student, t de Welch | les deux modalités | t |
| Wilcoxon-Mann-Whitney | les deux modalités | U (R l'appelle W, qui désigne ici Welch) |
| ANOVA (un ou plusieurs facteurs) | une table par facteur | F |
| ANOVA de Welch, Kruskal-Wallis | les modalités | W, H |
| à une norme (t, z, Wilcoxon signé, signe, TOST) | échantillon, valeur de référence | t, z, V, S, t |
| apparié (t, Wilcoxon, signe) | les deux mesures | t, V, S |

Quatre décisions, chacune testée :

1. **Sans post-hoc, la lettre vient du test** : « a / b » s'il est
   significatif (la plus grande valeur prend « a »), « a » partout sinon, rien
   s'il n'est pas calculable. Seulement à **deux** lignes : au-delà, c'est le
   post-hoc qui les donne. Seulement pour un test sur la **moyenne** (t, z) :
   le Wilcoxon signé et le test du signe portent sur la médiane, et une lettre
   tirée de la moyenne pourrait dire l'inverse du test sur un échantillon
   asymétrique. Ni pour le TOST (un p petit y conclut à
   l'équivalence), ni pour la conformité d'une variance, qui n'a pas de
   synthèse (sa référence est une variance, pas une moyenne).
2. **N est l'effectif du test** : des paires comptent une fois, et l'ANOVA à
   plusieurs facteurs ne compte que les lignes où tous les facteurs sont
   renseignés (`cas_complets`), celles que le modèle a vues.
3. **La synthèse est posée avec le tableau qu'elle résume** (`pour`). Un test
   qui n'en produit pas — régression, normalité — laisse l'ancienne en
   mémoire, et c'est la comparaison au tableau courant qui la masque.
4. **Un libellé de ligne n'est pas un mot seul** : « Échantillon observé »,
   « Valeur de référence », « Mesure appariée » — « Échantillon » ou « Mesure »
   seuls seraient des modalités plausibles d'un fichier.

#### Le coefficient de variation de l'essai, juste avant le ddl

Demandé à l'écran. Chaque colonne porte une ligne **CV (%)** entre les
modalités et le ddl :

```
CV (%) = √( Σ (nᵢ − 1) sᵢ² / Σ (nᵢ − 1) ) / |moyenne générale| × 100
```

C'est √CMe / moyenne de l'ANOVA à un facteur — le CV que publie un essai, et
celui de `agricolae::cv.model`, retrouvé au chiffre près. Ce n'est **ni** la
moyenne des CV par modalité **ni** l'écart-type de toutes les valeurs : ce
dernier compte l'effet du traitement comme de la variabilité.

Trois décisions, chacune testée :

1. **Il est le même sous l'écart-type et sous l'erreur-type** : il décrit les
   données, pas la dispersion affichée. Sans écart-type dans le résultat, il se
   reconstitue par ES × √n.
2. **La moyenne générale est pondérée par les effectifs.** Le test pose des
   effectifs inégaux, seul cas où la variance mise en commun et la moyenne
   pondérée se distinguent de leurs versions naïves — sans quoi l'assertion
   passerait aussi sur une formule fausse.
3. **Une ligne sans dispersion n'y entre pas** (la valeur de référence d'un
   test à une norme : le CV est alors celui de l'échantillon), et une moyenne
   générale nulle laisse la case vide plutôt que d'écrire l'infini.

#### Quatre défauts relevés à la revue, chacun testé

1. **Un nom de facteur non syntaxique.** `summary(aov)` écrit « `` `Type sol` `` »,
   accents graves compris : le rapprochement avec le facteur ne collait jamais,
   et la synthèse de l'ANOVA disparaissait sans un mot. L'effet est désormais
   nommé comme la colonne — dans le tableau de résultats aussi.
2. **Un facteur nommé comme une colonne interne** (« Type », « Variable »,
   « N »…) était écrasé par elle, et la synthèse affichait « main » à la place
   des modalités. Elles voyagent dans `hstat_modalite`, copiée **avant** les
   colonnes internes, et retirée des exports.
3. **Un facteur numérique** (doses, années) garde l'ordre des nombres : en
   texte, « 10 » passait avant « 2 ».
4. **Les lettres ne viennent que d'un test sur la moyenne** (voir plus haut).

### Le chi² d'adéquation a ses comparaisons multiples et sa synthèse

Demandé à l'écran : comparer plus de deux modalités et produire les tableaux de
synthèse, comme dans les comparaisons post-hoc. Le bouton « Comparaisons deux à
deux » lisait deux colonnes absentes du tableau (`Observes`, `Categorie`) : il
annonçait « Trop peu de catégories » à chaque clic, et les lettres affichées
venaient d'un regroupement glouton, faux dès qu'il n'est pas transitif.

Le calcul passe au socle (`R/utils.R`) :

| Fonction | Rôle |
|---|---|
| `hstat_chi2_adequation()` | effectifs sommés par modalité (ou lignes comptées sans variable réponse), chi² de Pearson ou test multinomial exact |
| `hstat_chi2_comparaisons()` | toutes les paires, correction au choix, lettres par `multcompLetters` |
| `hstat_chi2_synthese()` | une table par facteur, une colonne par variable, « n (p %) groupe », puis ddl, χ², N, P |

Le module boucle sur **toutes** les variables réponse et **tous** les facteurs
sélectionnés, comme le post-hoc ; « Analyse affichée » choisit celle que
montrent les onglets de détail. L'onglet « Synthèse » et la feuille du même nom
du classeur portent l'ensemble.

Quatre décisions, chacune testée :

1. **Une paire se juge sur ses deux effectifs, rapportés à leur somme** :
   binomial exact de n_i sur n_i + n_j contre p_i / (p_i + p_j), ou le chi² de
   la paire. Le tableau 2 × 2 « modalité contre reste » d'avant comparait des
   cases qui ne sont pas indépendantes.
2. **La plus représentée prend « a »** : les lettres sont posées sur les
   modalités rangées par effectif décroissant, quel que soit l'ordre du fichier.
3. **Les lettres sont protégées par le test global**, réglage décochable : un
   chi² global non significatif donne une seule lettre, et la note le dit.
4. **La synthèse n'a pas de ligne CV** : elle porte quatre lignes de test
   (`attr(tab, "n_stat")`), que `hstat_synthese_html()` lit pour savoir où
   s'arrêtent les cases colorées.

Le test multinomial exact énumère choose(N + k − 1, k − 1) compositions ; au-delà
de `HSTAT_CHI2_EXACT_MAX` (10⁶), la p est estimée par Monte-Carlo, et on le dit.

### Les deux tests de Welch, et l'application en exécutait un sous un faux nom

`stats::t.test()` est **Welch par défaut** (`var.equal = FALSE`). Le bouton
s'appelait « Test t de Student ». L'application exécutait donc Welch sous le nom
de Student — et Student, le vrai, n'était offert **nulle part**.

C'est la même famille que les lettres CLD sous une étiquette qui ment : le
chiffre est bon, le nom est faux, et c'est le nom qu'on recopie dans un rapport.

Les deux sont désormais proposés, et le nom rendu dit lequel a tourné. Aucun
comportement existant ne change : le bouton `testT` garde son calcul, il change
d'étiquette.

**La liste est close.** Il n'existe que **deux** tests paramétriques de Welch :
le t à deux échantillons (1947) et l'ANOVA à un facteur (1951). Pas de « t de
Welch à un échantillon » — sans second groupe il n'y a rien à mettre en commun,
donc rien à ne pas mettre en commun. `HSTAT_TESTS_WELCH` le déclare, et le dire
évite qu'on cherche un troisième test qui n'existe pas.

**Le degré de liberté est fractionnaire, et c'est la signature de la méthode.**
Welch-Satterthwaite ne rend pas un entier. `round(ddl, 2)` l'écrivait « 22.00 »
là où Student rend 22 : `hstat_ddl_fmt()` garde la fraction quand il y en a une
et l'entier quand il n'y en a pas. Un ddl arrondi ferait passer un Welch pour un
Student, c'est-à-dire pour ce qu'il n'est précisément pas.

**L'ANOVA de Welch est un test à UN facteur.** Elle ne décompose pas
d'interaction. Accepter un second facteur donnerait un réglage que le calcul
ignore — le défaut que ce dépôt traque ailleurs : le module prend le premier et
le dit.

#### L'hypothèse de variance voyage avec le résultat

`values$currentTestVariances` est écrit par les quatre tests paramétriques. Le
post-hoc le lit et **présélectionne Games-Howell** après un test de Welch : c'est
le seul post-hoc qui ne suppose pas les variances égales, et sa référence est
l'ANOVA de Welch (voir plus haut). Laisser Tukey sélectionné ferait comparer des
lettres à un test global que l'utilisateur n'a pas lancé.

C'est une **présélection, pas un verrou**, et elle est annoncée : le choix de la
méthode engage l'interprétation, il reste à l'analyste. Un test vérifie que les
quatre déclarent leur hypothèse — l'ANOVA de Fisher comprise, sans quoi le
post-hoc lirait celle du test précédent.

### Le modèle linéaire mixte est un bouton, pas une combinaison à deviner

Le LMM existait déjà : « Modèle (généralisé) mixte » avec la famille
**gaussienne** *est* un modèle linéaire mixte, et le module l'étiquetait
d'ailleurs déjà « LMM ». Encore fallait-il **savoir** que la famille par défaut
le donnait — et un sélecteur laissé sur « Poisson » par une analyse précédente
rendait alors autre chose sous le nom qu'on venait de demander.

Un bouton propre le pose donc : **« Modèle linéaire mixte (LMM) »**, qui impose
la réponse gaussienne à lien identité et **ne lit ni la famille ni le lien**. Un
LMM à lien logarithmique n'existe pas ; laisser le sélecteur agir donnerait un
modèle qui ne serait plus celui que le bouton nomme.

**Un seul ajustement, deux portes.** `.run_mixed(lineaire)` porte les deux
boutons, exactement comme `.run_ttest(var_equal)` porte les deux tests t : deux
copies du même ajustement divergeraient à la première correction. Ce que le
drapeau change tient en deux lignes — la famille et le lien —, tout le reste
(moteur, effets aléatoires, garde par variable réponse, extraction des
coefficients) est commun.

Ce qui ne change pas : `lmerTest::lmer()` reste le chemin gaussien sous lme4,
et c'est lui qui fournit les **ddl de Satterthwaite** et donc les p-values. Sans
lui, une ligne de LMM sortirait sans p-value — un tableau de résultats qui ne se
lit pas. Le test le vérifie sur les **valeurs** du modèle ajusté (famille,
lien, formule), jamais sur la colonne `Test` : un modèle de Poisson étiqueté
« LMM » passerait un contrôle qui ne lirait que le libellé.

### Une demi-matrice de PMCMRplus ne porte pas toutes les modalités

Trouvé en validant la présélection de Games-Howell au navigateur, et c'est le
défaut le plus large de cette série : il touchait **les quatre** post-hoc de
PMCMRplus à la fois — Games-Howell, Dunn, Conover, Nemenyi.

`gamesHowellTest`, `kwAllPairsDunnTest`, `kwAllPairsConoverTest` et
`kwAllPairsNemenyiTest` rendent une matrice **(k−1) × (k−1)** : ses *lignes* sont
les niveaux 2..k, ses *colonnes* les niveaux 1..(k−1). Le **premier niveau
n'apparaît jamais en ligne**, le dernier jamais en colonne.

L'idiome employé travaillait sur cette forme sans jamais la compléter :

```r
pmat <- as.matrix(mc$p.value)
pmat[is.na(pmat)] <- t(pmat)[is.na(pmat)]   # dimensions concordantes, rien ne lève
diag(pmat) <- 1
```

`multcompLetters` ne voyait donc que k−1 niveaux. Mesuré sur six traitements :
**« NA a b c d abcd »** — la première modalité sans lettre, et les autres
**fausses** (T2 sortait « a », il vaut « ab »). Pas une erreur, pas un vide : un
tableau complet et faux, la forme la plus coûteuse.

`hstat_pmat_demi()` reconstruit la matrice **pleine sur les niveaux connus**,
exactement comme `hstat_pmat_comparaisons()` le fait pour les étiquettes de
contraste : on ne fait pas confiance à la forme rendue par le paquet, on la
rapproche des niveaux du facteur. Une paire absente garde 1 — « pas de
différence » —, le repli prudent : il regroupe au lieu de séparer à tort. Un
niveau que le facteur ne connaît pas est **nommé**, pas absorbé.

Neuf sites y passent. Le neuvième était le **Bonferroni des effets simples**,
resté sur la forme vecteur que le chemin principal avait déjà quittée.

#### Un ddl fractionnaire qui s'affiche « 11.00 » se lit comme un entier

Trou trouvé par mutation, et il est instructif : mon assertion vérifiait
`grepl("[.]", …)` — la présence d'un **point décimal**. Or l'ANOVA de Welch rend
ici ddl₂ = 11,00449737, qui arrondi à deux décimales s'écrit « 11.00 » : le point
est là, l'assertion passait, et le nombre se lisait comme le 11 entier de Fisher.
**Le décor était contrôlé, pas la valeur** — le défaut même que ce dépôt
documente pour les métriques de modélisation.

`hstat_ddl_fmt()` ajoute donc des décimales jusqu'à ce que la fraction se voie,
et jamais plus qu'il n'en faut : 22 reste « 22 », 11,72 reste « 11.72 »,
11,00449737 devient « 11.004 ». Le test compare désormais la **chaîne rendue**.

### Le post-hoc Bonferroni n'avait jamais fonctionné

Trouvé en reproduisant le défaut ci-dessus **au navigateur** : l'application
affichait « L'analyse a échoué […] Names required for ».

`summary(pairs(emm))$p.value` est un **vecteur** — une p-value par contraste —,
pas une matrice. `as.matrix()` en faisait un tableau *n* × 1 sans noms, si bien
que :

- la garde `is.null(dim(pmat))` ne se déclenchait **jamais** ;
- `diag(pmat) <- 1` écrasait la première case ;
- `multcompLetters` levait « Names required for pmat ».

La matrice se construit donc depuis les **étiquettes de contraste**
(« T1 - T2 ») rapprochées des niveaux connus, par `hstat_pmat_comparaisons()` —
la même porte que les lettres CLD, donc immunisée contre les noms à tiret. Ce
qui n'a pas pu être rattaché est nommé à l'écran.

## Doses et dilutions : chaque résultat porte sa formule

`mod_dosage.R` refait les trois calculs qu'un essai phytosanitaire pose sur un
coin de table à chaque campagne. Ils reposent sur deux égalités, et sur rien
d'autre :

```
grammage = dose × concentration              (conservation de la matière)
Vi × Ci  = Vf × Cf                           (conservation du soluté)
```

Règle de conduite du fichier : **chaque résultat est accompagné de la formule
qui l'a produit**, à l'écran comme dans le fichier exporté. Un chiffre de dose
qu'on ne peut pas refaire à la main ne sera pas appliqué au champ — il sera
recalculé, et c'est le recalcul qui fera foi. `HSTAT_DOSE_FORMULES` les écrit
une seule fois : affichage et export lisent la même chaîne, elles ne peuvent
donc pas diverger.

### Une unité inconnue ne vaut jamais 1

`.hstat_dose_facteur()` rend `NA`, jamais 1. C'est la faute la plus coûteuse
que ce module puisse commettre : un facteur muet rendrait un résultat mille
fois trop grand **sans le moindre signe**, et la dose serait appliquée telle
quelle. Les deux sens (dose → grammage et grammage → dose) sont vérifiés comme
exactement réciproques.

### Le prélèvement se fait toujours dans la solution mère

La gamme reste géométrique — `C_n = C_(n-1) / k`, donc `C_n = C_mère / k^n` —
mais **Vi se lit sur la mère**, pas sur la fille précédente :

```
Vi_n × C_mère = Vf × C_n     d'où     Vi_n = Vf / k^n
```

Confondre les deux donne des volumes justes au premier étage et faux partout
ensuite, ce qui ne se voit pas. Le volume final `Vf` est celui que
l'utilisateur déclare, pour **chaque** fille ; l'eau à ajouter en est la
différence, `Vf − Vi`, à chaque fois.

Conséquence assumée : le prélèvement est divisé par `k` à chaque étage et
devient vite impipetable — 100 mL au 1/10 demandent 0,001 mL au cinquième
étage. Le module **le signale** (`attr(res, "avertissement")`) au lieu de
rendre un nombre que personne ne peut mesurer, et il calcule quand même :
c'est un plan de gamme à refaire, pas une erreur de calcul.

### Ce qui appartient au produit ne se répète pas sur ses matières actives

L'unité de saisie est le couple (produit, matière active) : c'est ce qui permet
de détailler la concentration fille de **chaque** matière active tout en
donnant la concentration totale de la solution. Mais le coefficient, le nombre
de filles et le volume final décrivent la **préparation** : deux valeurs
différentes sous le même nom de produit décrivent deux préparations, et le
module le refuse en nommant le produit plutôt que d'en retenir une au hasard.

De même, le volume à prélever, l'eau à ajouter et la concentration totale ne
figurent que sur la **première ligne** du couple (produit, rang) : les répéter
sur chaque matière active ferait croire qu'il faut prélever autant de fois.

Les concentrations sont ramenées à g/L avant d'être sommées : additionner des
pour-cent et des mg/L donnerait un total qui ne veut rien dire.

## DL50 / CL50 : reproduire WIN DL, au chiffre près

`mod_dl50.R` refait ce que faisait **WIN DL** (CIRAD — Giner & Joly 1993 pour
la version DOS, MABIS et le Programme Coton pour la version Windows) :
régression probit dose-mortalité, doses létales, intervalles, comparaison
d'essais.

Le modèle est celui de Finney (1971), et rien d'autre :

```
P'(d) = c + (1 − c) · F(a + b · log10(d))        DLp = 10^((F⁻¹(p) − a) / b)
```

**La conformité numérique est vérifiée contre le logiciel lui-même**, pas
contre une réimplémentation. Le fichier de résultats `CL94AC1.PRN` (7 doses,
25 insectes, témoin 25/0) est reproduit à 5 ou 6 chiffres significatifs sur
`a`, `b`, `c`, les deux log-vraisemblances, le Chi-2, les six termes de
variance et les DL10/50/90 avec leurs bornes. Ces valeurs sont **inscrites en
dur dans la suite de tests** : elles ne dépendent d'aucun fichier extérieur,
sans quoi le test qui garde le noyau ne tournerait pas en intégration
continue.

### L'inverse normale de WIN DL est celle de Hastings, pas celle de R

C'est la troisième convention, et la plus coûteuse à ignorer. Le manuel l'écrit
— « algorithme d'approximation polynomiale de la distribution normale inverse de
HASTINGS » — et les chiffres publiés le confirment. C'est la formule 26.2.23
d'Abramowitz & Stegun, dont l'erreur absolue est bornée par **4,5 × 10⁻⁴** :

```
F⁻¹(p) ≈ t − (c₀ + c₁t + c₂t²) / (1 + d₁t + d₂t² + d₃t³),   t = √(ln(1/q²))
```

Cette erreur **est visible à la précision d'impression du logiciel**. Sur l'essai
de référence, la DL90 en log-dose :

| normale exacte | Hastings | WIN DL imprime |
|---|---|---|
| −0,9412818 | **−0,9410997** | −9,41099e-01 |

L'écart passe de 1,8 × 10⁻⁴ à 7 × 10⁻⁷. C'est ce qui obligeait la suite de tests
à tolérer 1 % sur des bornes que le logiciel imprime à six chiffres.

**Le prix est nul, et il a été mesuré** : 1,8 × 10⁻⁴ en probit fait 0,04 % sur la
dose — quatre ordres de grandeur sous l'intervalle de confiance de la DL50
elle-même, qui couvre un facteur 20 sur cet essai. On ne perd aucune précision
utile, et on gagne la comparabilité chiffre pour chiffre, qui est la promesse du
module.

**La réciproque n'est pas reprise.** L'approximation de Hastings pour `F` a une
erreur de 7,5 × 10⁻⁸, invisible à la précision d'impression : l'employer
dégraderait la vraisemblance sans rien rapprocher. Le **quantile de confiance**
non plus — les bornes publiées de la DL50 donnent t = 1,95999, contre 1,959964
pour la normale exacte et 1,960395 pour Hastings. C'est la première qui colle.
La frontière est mesurée, pas choisie.

Corollaire pour le journal de reproductibilité : le script émet **la fonction de
Hastings**, pas `qnorm()`. Un script qui rendrait des doses létales différentes
dès le quatrième chiffre cesserait de refaire ce que l'application a calculé.

#### Les valeurs extrêmes sont affectées, pas calculées

Le manuel pose « **6 pour 100 % de mortalité et −6 pour 0 %** ». Une mortalité
corrigée de 0 ou de 1 n'a pas de probit ; la borne à `1e-12` employée jusqu'ici
rendait ±7,0345, un nombre qui ne dépendait que d'elle.

### Le bilan de la confrontation

Sur le fichier de résultats du logiciel (`CL94AC1.PRN`, méthode EM) :
**27 grandeurs, écart relatif maximal 2,5 × 10⁻⁴** — et cette valeur-là est le
Chi-2, que WIN DL n'imprime qu'à trois décimales. Sur les vingt-six autres :
**5,3 × 10⁻⁵**.

Les six essais livrés avec le logiciel portent en fin de fichier les résultats
qu'il a calculés. Ils couvrent deux cas que le fichier de référence ne couvre
pas : un essai dont une dose **tue tout** (CL94AEN) et un essai dont le **témoin
compte des morts** (CL97CY03), donc la correction d'Abbott. Terme constant,
pente et DL50 sont retrouvés à 10⁻⁶–2 × 10⁻⁴ près.

**Ces résultats-là datent du moteur MS-DOS** : leurs bornes sont symétriques en
log, donc issues de la delta-méthode seule — Fieller n'est arrivé qu'avec la
version Windows, et le manuel le décrit. On confronte donc les estimations
ponctuelles et l'**erreur-type**, qui n'en dépendent pas.

Et c'est cette erreur-type qui tranche la question laissée ouverte plus haut :
sous Abbott, elle vaut celle du logiciel **à 0,1 % près** avec l'inversion à deux
paramètres, et s'en écarte d'un facteur 5 avec celle à trois. Le manuel le disait
déjà en toutes lettres — l'estimation par EM « permet de prendre en compte
l'incertitude sur l'estimation de cette mortalité, **ce que la formule d'ABBOTT
ne fait pas** » — les chiffres du logiciel le confirment.

### Saisie en pourcentage : l'arrondi est le sujet, pas la conversion

Beaucoup d'opérateurs notent « 40 % » plutôt que « 12 sur 30 ». La conversion
est triviale ; ce qui ne l'est pas, c'est que le modèle binomial a besoin d'un
**entier**. Trois pièges, tous silencieux, tous testés :

1. **L'arrondi change le pourcentage, et il faut le dire.** 40 % de 7 individus
   font 2,8 : on enregistre 3, soit 42,86 %. Rendre la valeur sans le signaler
   laisse croire que l'essai porte le chiffre saisi.
2. **Deux pourcentages différents donnent le même effectif.** Sur n = 7, 40 % et
   43 % rendent tous deux 3 morts. Une saisie plus fine que l'essai ne
   l'autorise n'ajoute pas d'information, elle en promet une qui n'existe pas.
3. **`round()` arrondit au pair en R** : `round(2.5)` vaut 2, pas 3. « 50 % de 5
   individus » rendrait donc 2, ce que personne n'attend — et le défaut ne se
   verrait que sur les effectifs impairs. On arrondit moitiés vers le haut.

**C'est l'effectif qui est conservé**, le pourcentage n'en est qu'une lecture :
garder le pourcentage comme source obligerait à reconvertir à chaque calcul,
donc à arrondir plusieurs fois, ce qui ne rend pas toujours le même nombre.

Piège d'implémentation attrapé par le test : **les opérateurs vectoriels
recyclent, l'indexation non.** `n[ok]` sur un effectif de longueur 1 et un
masque de longueur 4 rend `20 NA NA NA` — trois lignes sur quatre ressortaient
vides, et seulement quand un seul effectif sert à plusieurs doses, c'est-à-dire
dans le cas le plus courant. D'où le `rep_len()` explicite.

### `innerText` d'une cellule en édition ment, et j'ai construit dessus

J'ai cru **deux fois** qu'une cellule fraîchement modifiée s'affichait **vide**,
et que la note d'arrondi restait sur l'état précédent. Les deux constats étaient
faux, et j'ai fini par bâtir un contournement — sauter la mise à jour du proxy
quand le changement naissait dans la table — pour un défaut qui n'existe pas.

**La mesure était fausse, pas l'affichage.** `innerText` d'une cellule en cours
d'édition rend la chaîne vide, parce que DT y a placé son éditeur
`<input type="number">` et que le texte d'un champ de saisie n'est pas du texte
de nœud. Le pilote Playwright pressait Entrée sans quitter la cellule ; dès que
le focus en sort, elle montre sa valeur. Même chose pour la note : elle se
rafraîchit, on la lisait pendant que l'éditeur tenait encore le focus.

Vérifié en lisant l'`innerHTML` : avant `"3"`, pendant
`"<input type=\"number\">"`, après le blur `"5"`.

**Et le contournement apportait, lui, une vraie régression.** En pourcentage, la
cellule aurait gardé le chiffre **tapé** (« 50 ») alors que l'arrondi range 4
morts sur 7, soit 57,14 % : l'écran aurait cessé de dire la vérité pour éviter
un défaut inexistant. Un test barre désormais la route au retour du drapeau.

Leçon générale, qui vaut au-delà de DT : **quand une mesure automatisée dit
qu'un affichage est vide, vérifier le DOM avant de conclure.** Un champ de
saisie, un `<svg>`, un pseudo-élément CSS ne rendent rien à `innerText` et sont
pourtant parfaitement visibles.

### Le chemin de convergence de l'EM est un choix, et il a été mesuré

HStat part de la mortalité du témoin. Quand celle-ci vaut **zéro** — le cas de
l'essai de référence — l'étape [E] rend des poids nuls et `c` ne bouge plus :
l'ajustement converge en **trois** boucles, sur la vraisemblance la plus haute.

WIN DL, lui, en annonce **75**. La cause est identifiée : son `c` de départ
n'est pas nul, l'EM rampe alors vers la borne, et **il s'arrête avant le
maximum** — sa log-vraisemblance imprimée (−105,63592) est plus basse que celle
que HStat atteint (−105,63582).

Reproduire ce chemin **rapproche** de WIN DL. Sur les 26 grandeurs publiées il
gagne sur **18**, divise l'écart médian par **3,2** (1,3 × 10⁻⁵ → 4,1 × 10⁻⁶),
et `a` sort à 2,19760 comme le logiciel l'imprime au lieu de 2,19759.

Mais il **coûte** : sur un essai à réponse plate, il ne converge plus en cent
itérations là où le départ nul aboutit en trois. C'est pourquoi il est
**proposé, et non imposé** — le défaut reste le chemin rapide, qui atteint un
optimum meilleur sur tous les essais essayés. Le réglage « Chemin de
convergence » ouvre l'autre — affiché « Chemin lent » — à qui veut comparer
chiffre pour chiffre.

Les deux restent d'ailleurs dans l'enveloppe de conformité : l'écart porte sur
le sixième chiffre, pas sur un résultat.

### Le plafond d'itérations est un réglage, pas une constante

Il valait 500 sans que personne puisse le voir ni le changer. Il vaut désormais
**100 par défaut** et se règle à l'écran — l'essai de référence converge en trois
boucles, et un plafond qu'on peut lever est ce qu'il faut le jour où un essai
difficile n'aboutit pas. Un garde-fou le borne à 5 000, et toute saisie aberrante
(vide, zéro, négative, texte) retombe sur le défaut.

Le plafond de **Newton-Raphson emboîté** dans l'EM reste à **50**, la valeur du
manuel : c'est une convention du logiciel, pas un réglage de confort. Quand
Newton-Raphson est l'ajustement lui-même — Abbott, mortalité nulle — c'est le
plafond choisi par l'utilisateur qui s'applique.

### Les chiffres significatifs sont un réglage d'affichage, et rien de plus

Ils valaient 5 ou 6 selon les tables, en dur. Un seul réglage les gouverne
désormais toutes, borné entre 1 et 15. **Les exports Excel et CSV gardent la
précision complète** : arrondir une donnée exportée la ferait diverger du calcul
dont elle sort.

### Relire des assertions ne suffit pas : il faut les faire mordre

Une assertion peut figer un mauvais comportement au lieu de garder un bon — le
repli sur le premier essai en était un — et cela ne se voit pas à la lecture,
parce qu'une assertion qui fige une tolérance ressemble **exactement** à une
assertion qui garde une règle.

La méthode qui le voit est la **mutation** : on abîme le code d'une régression
plausible, et on regarde si la suite s'en aperçoit. **Une mutation qui passe est
un trou.** `tools/mutation.R` est le banc ; il prend un filtre sur les noms de
tests, ce qui ramène une passe à une vingtaine de secondes au lieu de trois
minutes — c'est ce qui rend la méthode praticable, puisqu'il en faut une par
mutation.

Le banc **source la vraie suite**, il ne réimplémente rien. Une première version
qui refaisait le chargement rapportait 24 échecs sur du code sain : un banc de
mesure qui ment est pire que pas de banc.

Trois pièges de la méthode, tous rencontrés :

1. **Un filtre trop étroit fabrique de faux trous.** Des mutations sont
   ressorties « non attrapées » parce que le filtre excluait les tests qui les
   gardaient. Le banc annonce donc `TESTS: n / total` : un `n` plus petit que
   prévu se voit **avant** d'être lu comme un résultat, et un filtre qui ne
   retient **rien** lève désormais une erreur au lieu de rendre « 0 échec » —
   une faute de frappe dans le motif se lit sinon exactement comme une mutation
   non détectée.
2. **Un mutant équivalent n'est pas un trou** — mais il faut le prouver. Retirer
   la garde de `hstat_coord_mat()` laisse `as.matrix()` rendre la même matrice…
   à une différence près : la colonne perd son nom. Là, c'était bien un trou.
3. **Une mutation peut interrompre le chargement** et faire chuter le nombre
   d'assertions jouées. Un décompte anormalement bas se vérifie avant d'être lu
   comme un succès.

#### Le banc se gardait mal lui-même, et il mentait dans le sens rassurant

Le piège 1 avait une **cause**, pas seulement des manifestations.
`testthat::test_that()` évalue le corps du test **dans le cadre de son
appelant** — ici le filtre du banc, dont l'environnement englobant était
`globalenv()`. Le banc y rangeait son motif sous le nom `motif` ; le balayage
des p-values écrit `motif <- "if\\s*\\([^)]*\\$p\\.value…"` dans son corps,
et **l'écrasait en cours de passe**. Le filtre comparait alors les descriptions
suivantes à une expression régulière de code R, qui ne colle à aucune : tous les
tests d'après étaient **sautés en silence**.

Une passe filtrée pouvait donc rendre « 0 échec » sans avoir joué le test qui
gardait la règle — le résultat exact d'une mutation non détectée. Le banc
annonçait un trou dans les assertions là où il n'y avait qu'un trou dans le
banc, et c'est arrivé trois fois avant d'être compris. **Une erreur d'outil de
mesure va toujours dans ce sens** : un test non joué ne peut pas échouer.

L'état du banc vit désormais dans `.banc`, un environnement que le code testé ne
peut pas nommer. Un test le garde — il fait tourner le banc sur une suite
**miniature** dont le premier test écrit une variable nommée `motif`, et exige
que le second soit quand même joué. Vérifié comme échouant sur les trois
assertions contre la version d'avant correction.

#### Ce que la méthode a trouvé

**Le refus de pente négative portait sur la mauvaise valeur.** Il existait en
double — valeur de départ et valeur ajustée — et aucun test ne les distinguait,
si bien qu'en retirer un laissait l'autre attraper le cas d'essai. Le contrôle
sur la valeur de départ **refusait à tort** : elle vient d'une régression *non
pondérée* sur les seules doses de mortalité intermédiaire, et sur un essai
bruité elle sort négative alors que l'ajustement rend une pente franchement
positive. Mesuré sur quatre mille essais tirés au sort, **23 étaient refusés à
tort** — l'un d'eux passait de −0,36 au départ à **+2,49** ajusté, avec un
message qui accusait l'utilisateur d'avoir inversé ses colonnes.

**Un témoin nul rendait `−Inf`, et rien ne le voyait.** La règle est écrite ici
même — « on rend `NA` et on le dit » — et le **message** était bien vérifié.
Les **valeurs** ne l'étaient pas : retirer le garde-fou ne faisait échouer
aucune assertion des 987 de la suite, et les efficacités sortaient à `−Inf`
avec l'alerte affichée à côté. C'est la forme la plus coûteuse : le tableau
paraît sain parce que le message est là.

**La colonne d'une coordonnée réduite à un vecteur perdait son nom.** La
branche « matrice » du test vérifiait `colnames`, la branche « vecteur » l'avait
oublié — or c'est ce nom qui étiquette l'axe du graphique.

Vingt-trois mutations passées en tout, sur le module DL50 et sur le socle.
Vingt étaient attrapées ; les trois ci-dessus ne l'étaient pas, et toutes le
sont désormais.

#### La méthode appliquée aux modules

Quinze mutations de plus, sur `mod_coding.R`, `mod_report.R`,
`mod_qualitative.R` et `mod_tests.R`. `mod_report.R` les a **toutes** attrapées.
Les autres ont livré cinq trous, et un défaut.

**Le défaut : le niveau de confiance annoncé n'était pas celui qui était
calculé.** Le curseur d'OR/RR va de 0,80 à 0,99 ; la phrase d'interprétation
écrivait `100 * 0.95` en dur. À 99 %, le tableau des mesures affichait
« IC99% » et la phrase juste en dessous « IC95% » — **sur les mêmes bornes**.
C'est la phrase faite pour être recopiée dans un rapport.

**Les échelles accentuées perdaient leur ordre.** Les motifs de détection
étaient dépliés d'accents, pas les modalités : « Élevé / Énormément » — le
français correct — ne rencontrait aucun motif et la variable passait pour
**nominale**, donc sans médiane, sans quartiles et sans test de tendance. Rien
ne signale un type qui aurait pu être meilleur. Le seuil de **deux** mots-clés
est ce qui rend l'inverse sûr : le dépliage rapproche « Élève » (l'écolier) de
« eleve » (le niveau), et une colonne de professions rencontre donc un motif —
un seul. À un seul, l'application ordonnerait des métiers.

**Une case nulle sans correction de Haldane** donnait un OR de 0 et une borne
haute `NaN` — et `corrected` annonçait quand même la correction.

**Un document vide donnait 100 %.** L'assertion existante vérifiait que les
positions restent **finies** ; `100 / 0` vaut `Inf`, que `pmin(100, .)` ramène
à 100. Le segment ressortait donc comme occupant tout le document : fini, et
faux. « Fini » ne suffisait pas.

**Et trois balayages ne lisaient plus aucun module.** Ceux des p-values non
gardées, des coordonnées FactoMineR et des messages R bruts étaient restés
pointés sur `inst/app/` après le déménagement des vingt et un modules dans
`R/` : **cinq fichiers balayés au lieu de vingt-trois**. Les trois défauts
glissés ensemble dans `R/mod_tests.R` passaient tous les trois. Ils passent
désormais par `.hstat_sources_app()`, qui est traversé par tous — et les
modules se sont révélés propres sur les trois comptes, l'élargissement n'est
donc que du gain.

`mod_tests.R` n'a **pas** de fonction de calcul au premier niveau : tout y vit
dans les serveurs. Le banc ne peut donc pas le muter directement, et ce sont ses
balayages qui le gardent. C'est une raison de plus de placer la logique dans
`R/utils.R`.

`mod_viz.R`, `mod_clean.R` et `mod_explore.R` sont dans le même cas — **aucune**
fonction de calcul au premier niveau. La surface réellement mutable de
l'application, c'est `R/utils.R`.

#### Les métriques de modélisation : les noms étaient gardés, pas les nombres

Neuf mutations sur `hstat_metrics_reg()`, `hstat_metrics_cls()` et
`hstat_pair_agreement()`. **Six passaient.** C'est le plus gros gisement trouvé
jusqu'ici, et toujours la même forme : le tableau garde ses lignes, ses libellés
et ses interprétations non vides, et affiche un chiffre faux sous le bon nom.

L'assertion existante vérifiait `expect_setequal(m$Metrique, c("RMSE", "MAE",
"MAPE (%)", "R2"))`, le R² au-dessus d'un seuil, et
`all(nzchar(m$Interpretation))`. Rien sur les trois autres valeurs. Donc :

| Mutation | Ce qui sortait |
|---|---|
| `rmse <- mean(abs(err))` | RMSE = MAE, sous l'étiquette RMSE |
| précision ↔ rappel | les deux échangés, invisible sur matrice équilibrée |
| F1 en moyenne **arithmétique** | 0,657 au lieu de 0,642 — plausible |
| garde de kappa retirée | `NaN` là où `NA` était rendu |
| seuils de `.hstat_interp_r2` déplacés | une phrase française plausible, et fausse |
| seuils de `.hstat_interp_mape` déplacés | idem |

Trois règles en sont sorties :

1. **Vérifier la valeur, jamais seulement le nom.** C'est le même défaut que le
   témoin nul qui rendait `−Inf` avec son alerte affichée à côté : ce qui est
   contrôlé est le décor, pas le chiffre.
2. **La donnée d'essai doit rendre les formules discernables.** Précision et
   rappel coïncident sur une matrice équilibrée : l'échange y est invisible. Le
   test pose donc une matrice **asymétrique**, et vérifie en plus que les deux
   diffèrent — sinon l'assertion se viderait de son sens au premier
   réajustement des données.
3. **Un seuil se teste des deux côtés de sa frontière.** Un palier déplacé
   laisse une phrase parfaitement lisible ; seule la paire (juste avant / juste
   après) le voit.

`hstat_pair_agreement()` — l'indice de Rand qui porte le chiffre de stabilité
par bootstrap de la CAH — n'était appelé par **aucun** test. Sa propriété
essentielle est l'invariance au **renommage des classes** : un k-means relancé
rend les mêmes groupes sous d'autres numéros, et c'est précisément pourquoi on
compare des paires plutôt que des étiquettes. Elle est désormais testée comme
telle.

#### Deux mutants équivalents, et pourquoi ils le sont

Le piège 2 s'est présenté deux fois, et dans les deux cas la garde s'est révélée
**redondante**, non pas mal testée :

- `if (is.logical(x)) next` dans `hstat_vars_zero()` — une colonne booléenne est
  de toute façon écartée en aval, `as.numeric("FALSE")` valant `NA` ;
- `if (n < min_n)` en tête de `hstat_ellipse_ok()` — le contrôle par groupe
  couvre déjà le cas, et le message du mutant **nomme** le groupe trop petit là
  où la garde rend « Aucun groupe exploitable ».

Les deux gardes restent : elles disent l'intention. Mais aucun test n'a été
écrit pour elles — figer un comportement qu'aucune règle n'exige, c'est
exactement l'assertion-tolérance que la méthode cherche à éviter.

Sur 116 des 211 fonctions de `R/utils.R`, **aucun test n'appelle la fonction
directement**. Beaucoup sont des aides d'interface, mais pas toutes :
`multivariate_normality_mardia`, `box_m_test`, `permdisp_test`,
`hstat_silhouette_mean`, `hstat_cophenetic_corr` portent de vraies statistiques.

#### Une taille d'effet de 1,00 tirée d'un degré de liberté nul

Première prise dans ce gisement. `manova_effect_sizes()` calcule
`eta² = 1 - Wilks^(1/s)` avec `s = min(p, ddl_num)`, sans garde sur `s`. À
`s = 0`, `Wilks^(1/0)` vaut `Wilks^Inf`, donc **0**, donc `eta² = 1` — la taille
d'effet **maximale**, que `interpret_manova_effect()` qualifie d'« important ».
`Pillai / 0` sort en `Inf` dans la même ligne.

Le cas n'est **pas atteignable** par le chemin de l'application :
`manova_format_all_stats()` écarte la ligne « Residuals » et ne rend que des
effets à `ddl >= 1`. Le défaut est donc latent — et corrigé quand même, parce
que le mode de défaillance est le pire qui soit : pas une erreur, pas un vide,
mais **le chiffre le plus péremptoire possible**. C'est la même famille que le
témoin nul à `−Inf` et que le kappa à `NaN` ; la règle « ne jamais brancher sur
une statistique non calculable » vaut aussi pour ce qu'on affiche.

#### Les garde-fous des tests multivariés

`box_m_test()`, `permdisp_test()`, `multivariate_normality_mardia()` et
`hstat_silhouette_mean()` portent **onze** sorties anticipées, et aucune
n'était testée. Elles protègent les appels à `heplots`, `vegan`, `psych` et
`cluster`, qui lèvent ou rendent des `NaN` sur données dégénérées — et
l'onglet tombe avec eux. Toutes rendent `NA` **et une phrase** : « Test
impossible » se lit, un `NA` nu ne se lit pas.

Deux détails qui valaient d'être figés :

- **Le message de Box's M nomme les deux nombres** (`min n=2 < p+1=4`). Sans
  eux, l'utilisateur sait que c'est refusé mais pas de combien il manque.
- **Le rang, pas le déterminant.** La décision est écrite dans le corps de la
  fonction ; elle se vérifie. À l'échelle `1e-6`, le déterminant de la
  covariance vaut ~2e-37 — tout seuil sur le déterminant crierait à la
  singularité — alors que le rang reste plein. Des variables mesurées en
  microgrammes ne sont pas colinéaires pour autant.

Et la silhouette d'un groupe unique rend `NA`, **pas zéro** : zéro se lirait
comme « partition indifférente », ce qui est un résultat.

Ces tests ne demandent **aucun** paquet optionnel : chaque garde retourne avant
l'appel au paquet. C'est ce qui les rend réels en CI plutôt que sautés.

#### Le filtre du banc : sous-inclure fabrique de faux trous

Deux fautes du même genre dans le pilote, toutes deux découvertes en lisant un
« aucun test ne l'appelle » invraisemblable :

1. `\b` ne colle pas devant un point — `.hstat_interp_r2` ressortait sans
   couverture ;
2. exiger la parenthèse ouvrante rate `do.call(permdisp_test, cas)`.

Le risque est **asymétrique** : un filtre trop large ne fait que jouer des
tests en trop, un filtre trop étroit annonce un trou qui n'existe pas. Le choix
se fait de ce côté-là.

#### Un nom de colonne préfixe d'un autre cassait la formule

`auto_quote_colnames()` cite entre accents graves les noms portant un caractère
spécial. Le tri par longueur devait suffire — il ne suffit pas. Quand un nom est
le **préfixe** d'un autre et que les deux demandent des accents graves, le court
se réinsère **dans** les accents du long :

```
"A-1-bis + A-1"  →  ``A-1`-bis` + `A-1`
```

R refuse de l'analyser : « attempt to use zero-length variable name ». Le
garde-fou existant cherchait la forme citée **exacte** — `` `A-1` `` ne figure
pas dans `` `A-1-bis` ``, il ne se déclenchait donc jamais.

Le cas n'a rien d'exotique : `Rdt-2023` et `Rdt-2023-corrigé` suffisent, et le
calculateur de variables tombait alors sur un message que personne ne peut
relier à ses colonnes.

Règle : **ce qui est cité sort du jeu.** La fonction masque par un jeton ce que
l'utilisateur a déjà cité *et* chaque citation qu'elle vient de poser, puis
restitue en fin de passe. La réécriture `mean()` → `rowMeans()` opère sur la
chaîne masquée, donc les deux passes se composent sans se gêner.

#### Les transformations : l'aller-retour est l'invariant fort

`apply_variable_transformation()` et `back_transform_values()` n'étaient
appelées par aucun test, alors que les comparaisons post-hoc **affichent des
moyennes rétro-transformées** : une inverse fausse ne lève pas, elle rend des
nombres dans la bonne unité et du mauvais ordre de grandeur.

Sept méthodes, sept allers-retours vérifiés à 1e-10 — plus quelques valeurs
posées, pour que la propriété ne puisse pas être satisfaite par deux fonctions
fausses qui s'annulent. La racine cubique doit accepter les négatifs (c'est sa
raison d'être, et le message d'erreur de `sqrt` y renvoie) : `x^(1/3)` nu rendrait
`NaN`.

Second invariant, entre deux fonctions : **le contrôle de faisabilité doit dire
exactement ce que l'application fera.** Les deux listes de conditions vivent
dans des `switch()` distincts et peuvent donc diverger — une dérive laisserait
soit un bouton actif qui fait tomber la sortie, soit un refus incompréhensible
sur des données valides. Le test croise cinq jeux de données et sept méthodes.

### Trois défauts trouvés par l'audit, tous du même genre

Aucun ne lève, aucun ne laisse un vide : tous les trois rendent un résultat
**plausible et faux**, ce qui est la forme la plus coûteuse.

1. **Un seuil de dose létale hors de `]0 ; 100[`** rendait une ligne de `NaN`.
   Une dose létale à 0 % ou à 100 % n'existe pas — l'inverse normale y vaut
   l'infini — et au-delà de 100 % c'est une faute de frappe. Les seuils écartés
   sont maintenant **nommés** sous le tableau.
2. **Une liste de seuils vide levait** « invalid argument to unary operator » :
   le champ qu'on efface pour le retaper faisait tomber tout le tableau.
   L'interface filtrait avant d'appeler — mais elle n'est pas le seul appelant,
   et c'est justement ce filtre qui empêchait de nommer ce qui était écarté. Le
   filtre est descendu dans la fonction, où il appartient.
3. **Un essai de référence hors bornes retombait sur le premier.** Demander le
   rapport de puissance par rapport à l'essai 99 sur un jeu qui en compte deux
   rendait le tableau du premier, sa colonne « Référence » cochée sur lui.
   C'est le défaut le plus difficile à voir : rien n'est vide, rien ne lève.
   Un test **exigeait** ce repli — je l'avais écrit ainsi, et c'était un mauvais
   choix ; il exige désormais le refus.

Plus une gêne : une **palette inconnue** de RColorBrewer faisait avertir ggplot
à chaque tracé et rendait un graphique gris. L'interface n'offre que des noms
valides, mais la fonction est publique et un avertissement par tracé s'accumule
dans la console d'un serveur partagé.

### Audit complet : convergence, bornes et entrées du navigateur

Mené en **mesurant** plutôt qu'en relisant : 1 500 essais tirés au sort
confrontés à une optimisation indépendante, des messages forgés rejoués sous
`testServer()`, 800 fichiers WIN DL aléatoires ou mutés, et des chronométrages.
Aucun des défauts ci-dessous ne levait ; tous rendaient un résultat plausible,
ou figeaient le processus R qui sert **toutes** les sessions.

#### Newton-Raphson bouclait en cycle à deux temps

Le scoring de Fisher n'est pas monotone : sur un essai à doses nombreuses il
franchit l'optimum à chaque pas. La pente alternait 2,73 / 3,21 autour d'un
optimum à 2,99, **indéfiniment** ; le critère d'arrêt compare deux
vraisemblances qui alternent elles aussi, et relever le plafond d'itérations —
le seul geste que l'interface propose — n'y change rien. **23 ajustements
Abbott sur 1 102** (2,1 %) s'arrêtaient ainsi sur la dernière itération.

Un pas qui fait **baisser** la vraisemblance se réduit de moitié. Sur un chemin
qui monte déjà — celui de l'essai de référence de WIN DL — la réduction ne se
déclenche jamais : les vingt-sept valeurs confrontées au logiciel ne bougent
pas. Après correction : **0 sur 1 116**.

#### `c = 0` est un point fixe de l'EM, pas un optimum

Ce qui était écrit ici — « le chemin rapide atteint un optimum meilleur sur
tous les essais essayés » — était **faux hors de l'essai de référence**. Avec
un témoin sans mort, l'EM part de `c = 0`, l'étape [E] rend des poids nuls, et
`c` ne bouge plus jamais : le module rendait l'ajustement à mortalité **nulle**
sous le nom d'EM, avec « convergence atteinte ». **66 essais sur 1 085**, à plus
de 0,1 unité de log-vraisemblance de l'optimum ; la DL50 s'en écartait jusqu'à
un facteur 1,9.

La borne est l'optimum si et seulement si la vraisemblance y **décroît** en `c`
— c'est le signe de la dérivée qui tranche. Positive, on repart du départ
lissé. EM « convergé mais loin » : **67 → 1** ; 99ᵉ centile de l'erreur sur le
log₁₀ de la DL50 : 0,28 → 0,06. L'essai de référence, dont l'optimum est bien
sur la borne, garde ses trois boucles.

Douze essais en marche d'escalier (quelques morts puis 100 %) passent alors
d'un résultat faux à un refus : à l'optimum de l'EM, la pente y tend vers
l'infini. Le motif le dit désormais et oriente vers Abbott.

#### Le risque α n'était borné que par l'interface

Les quatre fonctions publiques (`ajuste`, `comparaison`, `puissance`,
`fusion`) le prenaient tel quel. `alpha = 1` déclarait **significatif** un test
d'identité à p = 0,997 ; une chaîne faisait comparer la p-value à du texte —
`0.997 < "x"` vaut VRAI, donc « significatif » encore ; `alpha = 0` rendait des
intervalles infinis étiquetés « delta ». `.hstat_dl50_alpha()` borne une fois
pour les quatre.

#### Trois portes d'engorgement du processus partagé

| Entrée | Mesure avant | Remède |
|---|---|---|
| seuils de DL saisis (champ texte) | 10 000 → 9,6 s ; 100 000 → **88 s** | `HSTAT_DL50_DEMANDES_MAX` (50), dédoublonnage, coupe annoncée |
| fichier de liste de 200 000 termes | lu en 0,8 s, puis l'ajout **ne rend jamais la main** (boucle quadratique) | `duplicated()` en une passe ; `HSTAT_DL50_LISTE_MAX` |
| fichier natif | lu **entier** en mémoire, sous un plafond d'envoi de 100 Go | `HSTAT_DL50_FICHIER_MAX` (1 Mo), refus nommé |

Le collage et le tableau de saisie ont aussi leur borne
(`HSTAT_DL50_SAISIE_MAX`, 1 000 lignes) : le tableau voyage entier vers le
navigateur à chaque modification. Et un envoi de mille fichiers WIN DL n'en lit
que six — la mémoire n'en garde pas davantage.

#### Un message d'édition de cellule vient de n'importe qui

`input$saisie_cell_edit` n'était pas borné. Rejoué sous `testServer()` :
`row = 2e6` faisait passer le tableau à **deux millions de lignes** (46 Mo,
renvoyées au navigateur — `2e8` suffirait à faire tuer le processus) ;
`row = -1` **écrasait toutes les lignes sauf la première**, sans un mot ; un
vecteur de lignes écrivait plusieurs cellules d'un coup.
`.hstat_dl50_indice()` n'accepte qu'**un** entier dans les bornes. Même règle
pour le nom de liste : hors catalogue, il retombe sur « auteur » au lieu de
créer une liste qu'aucun écran n'affiche.

#### Ce qui se retire se nomme

`hstat_dl50_dose_pour()` et `hstat_dl50_mortalite()` écartaient en silence une
mortalité hors d'atteinte ou une dose nulle : « 5, 50 » sur un essai à 10 % de
mortalité naturelle rendait la seule ligne de 50 %. Les deux tableaux portent
désormais une note sous eux, comme celui des doses létales. Et des effectifs
ou des morts **non entiers** — presque toujours des moyennes de répétitions là
où il fallait des sommes — se signalent dans le verdict, sans refus.

#### Ce que l'audit a écarté, et pourquoi

- **Injection de balisage** par le titre ou les champs d'un fichier : aucun
  `HTML()` n'y touche, les notifications et les listes échappent (vérifié :
  `<img onerror>` rendu en `&lt;img…`).
- **800 fichiers aléatoires ou mutés** : zéro erreur levée, tout refus est
  motivé.
- **Pire cas de calcul** : 100 doses × plafond de 5 000 itérations = 0,4 s ;
  comparaison de six essais = 3,3 s. Borné par les limites de WIN DL.
- **Injection de formule** dans les exports : même décision que pour le reste
  de l'application.

#### Les tests de l'audit

Huit tests, chacun **vérifié comme échouant** sur le code d'avant — celui de la
liste en ne rendant jamais la main. La référence est une optimisation
indépendante partie de **plusieurs** points : partie du seul (0, 1), elle
s'égarait sur un point bas (ll = −44,7 contre −39,2) et accusait un code juste.
Une référence se vérifie comme le code qu'elle juge : ici, c'est HStat qui
avait raison.

### Le mode guidé, et les limites héritées

La **fiche de l'essai** est repliée par défaut : vingt champs d'identification
s'ouvraient au-dessus du tableau de doses alors qu'aucun ne change un calcul, et
poussaient hors de l'écran la seule chose qu'il faut vraiment saisir. Un encart
dit désormais le minimum — doses, effectifs, morts, témoin, et **trois doses au
moins** de mortalité corrigée intermédiaire — avant la saisie plutôt qu'en refus
après coup.

Les deux limites venaient de WIN DL (**6 essais**, **100 doses**). La première
est passée à **10 essais** à la demande ; la seconde reste celle du logiciel.
Elles étaient appliquées en silence : on les rencontrait sous forme de refus.
Elles sont maintenant écrites sous la liste des essais — sans leur origine,
voir plus bas.

### Trois boîtes repliées, et l'import .TXT retiré de l'interface

Demandé à l'écran. « Doses et mortalités », « Coller depuis un tableur » (devenu
une boîte imbriquée) et « Essais en mémoire » s'ouvrent repliées. La troisième
se **déplie d'elle-même** au passage de vide à non vide (observateur sur
`length(essais())`, `shinyjs::runjs` sur `ns("boiteEssais")`) : un essai
enregistré doit se voir sans chercher où il est passé. Elle ne se redéplie pas
ensuite : la replier reste un choix de l'utilisateur.

La source « Fichier d'essai (.TXT) » est retirée, avec son observateur — un
`observeEvent` dont l'entrée n'est plus déclarée ne se déclenche jamais. Le
lecteur `hstat_dl50_lire_windl()` reste au socle : l'export « Essai (.TXT) »
écrit ce format, et les tests vérifient l'aller-retour.

### L'interface ne nomme pas WIN DL

Demandé à l'écran : aucun libellé, aide, bouton, notification ni message de
refus ne cite le logiciel. La source de données s'appelle « Fichier d'essai
(.TXT) », les exports « Rapport (.PRN) » et « Essai (.TXT) », le second chemin
de convergence « Chemin lent ». Ce que la référence justifiait se dit sans elle
(« rapproche des chiffres de référence publiés »), sinon une option ne se
présenterait plus que par ses défauts.

Le nom reste là où l'utilisateur ne le lit pas : commentaires du code, noms de
tests, identifiants internes (`windl`, `hstat_dl50_lire_windl`) et cette
documentation, qui en a besoin pour expliquer les conventions reprises.

### Le compte d'itérations ne se compare pas

Les deux algorithmes atteignent le même optimum — a, b et c coïncident à six
chiffres — mais pas au même rythme : sur l'essai de référence, HStat converge en
**3 boucles EM** (6 itérations de Newton-Raphson cumulées) là où le logiciel en
annonce **75**.

La cause est mesurée : la mortalité naturelle y vaut exactement zéro, et HStat
part de la valeur du témoin — ici 0/25, donc zéro. L'étape [E] rend alors des
poids nuls et `c` ne bouge plus. WIN DL, lui, rampe vers cette borne.
Reproduire son compte demanderait de **ralentir délibérément** l'algorithme pour
une valeur d'affichage. Le rapport dit donc que le compte dépend de
l'algorithme, plutôt que de laisser croire à un désaccord.

### Les quatre tests de comparaison : confrontés au manuel, pas à des chiffres

Le manuel donne **H0 et H1 de chacun des quatre tests, sous chacun des trois
scénarios** — douze couples de modèles, écrits en toutes lettres. HStat les
reproduit exactement, et un test le vérifie en reconstruisant les douze couples
à la main puis en exigeant que le Chi-2 rendu vaille `2·(ll(H1) − ll(H0))` sur
ces couples-là.

C'est la seule confrontation possible : **aucun fichier de sortie livré avec le
logiciel n'exerce ces tests.** Elle porte donc sur la structure — quels modèles
sont opposés — et non sur des chiffres publiés. Une inversion de couple serait
invisible autrement : le test rendrait un Chi-2 parfaitement plausible, et faux.

Le point le plus délicat est le **troisième test**, dont l'hypothèse nulle change
avec le scénario : « c commun » contre « c libres » sous les deux premiers,
« c = 0 » contre « c libres » sous le troisième. Prendre le modèle de base dans
les trois cas comparerait un modèle à lui-même sous l'hétérogène — zéro degré de
liberté, un test qui ne teste rien.

Deux règles du manuel étaient déjà en place et se trouvent confirmées : le
scénario 3 n'est **pas effectué** si un essai a une mortalité observée dans son
témoin, et les quatre tests sont **indépendants** — deux non-significatifs pris
séparément ne concluent pas sur leur conjonction.

### Le Chi-2 est la déviance, et les fichiers d'exemple disent le contraire

Le choix se tranche sur le seul fichier de sortie du logiciel Windows, qui
imprime « Chi2 calculé : 0.672 ». La **déviance** vaut 0,67217 et s'arrondit à
0,672 ; le Chi-2 de **Pearson** vaut 0,66768 et s'arrondirait à 0,668. Le `.PRN`
décide.

Mais les six essais livrés stockent, eux, un **Pearson** — et c'est la même
explication que pour leurs bornes sans Fieller : ces valeurs viennent du moteur
MS-DOS. La différence crève les yeux sur l'essai dont une dose tue **tout** :

| CL94AEN | déviance | Pearson | stocké |
|---|---|---|---|
| Chi-2 | 1,579 | **1,212** | 1,20967 |

Aligner HStat sur ces fichiers-là le désalignerait du logiciel Windows, qui est
celui auquel on se compare. Un test épingle les deux valeurs pour que le choix
ne se reprenne pas par inadvertance.

### La limite de cent doses vaut aussi pour le total

Le manuel l'écrit à part de la limite par essai : « dans le module de
comparaison, le regroupement de doses ne peut pas excéder 100 au total ». Six
essais de quatre-vingts doses passaient donc un à un et dépassaient ensemble
sans un mot — la comparaison partait, et elle n'aurait eu aucun équivalent dans
le logiciel.

### Ce que le manuel confirme sans qu'il y ait rien à changer

- La **fusion** exige neuf champs strictement identiques (espèce, stade, durée,
  température, matières actives 1 et 2, ratio, méthode, unité), bloque sur un
  test significatif ou une estimation impossible, et **retombe sur `c = 0`**
  quand l'estimation échoue et que la mortalité naturelle globale est nulle.
  Les quatre règles étaient déjà en place.
- Le **degré de liberté** vaut le nombre de doses moins deux, le facteur
  d'hétérogénéité est `Chi2/ddl`, et le quantile devient celui de Student.
- La méthode par défaut à l'ouverture d'un fichier est **EM**.
- Le refus sous trois doses de mortalité corrigée intermédiaire est bien celui
  du logiciel.

### « Mortalité nulle » n'est pas une méthode de WIN DL

Le logiciel n'en propose que **deux** pour un essai isolé : Newton-Raphson avec
Abbott, et EM. La mortalité naturelle fixée à zéro n'y existe que comme l'un des
trois **scénarios de comparaison** entre essais. C'est donc un ajout de HStat,
utile — il donne l'ajustement probit nu, celui que `glm(binomial(probit))`
produit — mais il n'y a rien à comparer côté WIN DL. Le dire évite qu'on cherche
un désaccord là où il n'y a pas de vis-à-vis.

### Deux conventions du logiciel, qu'il a fallu retrouver

Aucune des deux ne se devine, et chacune se voit sur les nombres publiés.

1. **La log-vraisemblance est écrite sans les coefficients binomiaux.** WIN DL
   rend −105,636 là où R rend −12,559 : l'écart vaut exactement
   `sum(log(choose(n, x)))`. Il ne dépend pas des paramètres, donc tout
   *rapport* de vraisemblance est identique — mais la valeur affichée, elle,
   ne l'est pas, et c'est elle que les rapports de bioessai recopient.
2. **La matrice d'information de Fisher est assemblée sur les doses seules.**
   Le lot témoin apporte pourtant de l'information sur `c` — mais sa
   contribution vaut `n0/(c(1−c))`, donc **infinie dès que c vaut 0**, ce qui
   rendrait un écart-type nul sur la mortalité naturelle. WIN DL affiche
   ET(c) = 0,4387 sur un essai où `c` vaut exactement zéro : le témoin n'y est
   pas. C'est aussi le choix prudent — l'incertitude sur `c` y est plus grande,
   jamais plus petite.

Même remarque pour le **degré de liberté** du test d'ajustement : le manuel
écrit `nombre de doses − 2`, et le fichier de référence le confirme (7 doses,
ddl = 5) **y compris quand `c` est estimée**, où la théorie voudrait retirer un
paramètre de plus. C'est ce ddl qui fixe le seuil au-delà duquel le facteur
d'hétérogénéité s'applique : le changer déplacerait ce seuil.

### Ce qui est estimé et ce qui est déclaré ne se comptent pas pareil

Deux défauts silencieux, de la même famille, et tous deux découverts en
comparant HStat à `glm()` plutôt qu'en relisant le code.

**La matrice à inverser est celle des paramètres réellement estimés.** Sous
« Abbott » et « mortalité nulle », `c` est **déclarée** — lue sur le témoin, ou
posée à zéro — et pourtant la matrice d'information à trois lignes était
inversée comme si elle avait été estimée. Le bloc (a, b) payait alors une
incertitude sur `c` que l'hypothèse exclut :

| Essai de référence, `c` fixée à zéro | var(a) | var(b) | ET(DL50) |
|---|---|---|---|
| inversion 3×3 (faux) | 0,5893 | 0,3554 | **0,6716** |
| bloc 2×2 (juste) | 0,1841 | 0,0329 | **0,1032** |

Soit une erreur-type **6,5 fois trop grande**, des intervalles absurdement
larges, et un `g = t²·var(b)/b²` gonflé au point de franchir 1 — ce qui faisait
abandonner Fieller pour la delta-méthode sans raison.

L'incohérence était **interne** : `npar` vaut déjà 2 pour ces deux méthodes,
c'est lui qui décide si le Chi-2 garde un degré de liberté résiduel. Le même
ajustement comptait donc deux paramètres pour le test d'ajustement et trois
pour les variances.

La vérification qui tranche : à `c = 0`, le modèle de Finney **est** un GLM
binomial à lien probit sur le log10 de la dose. `glm()` et `MASS::dose.p()`
sont la référence universelle, et les deux coïncident désormais à 1e-7 — pas
« approchent ». `c` n'étant pas estimée, son écart-type et ses covariances
valent `NA` : zéro dirait « connue exactement », ce qui n'est pas la question
posée.

**Le témoin informe `c`, il n'est pas une dose.** Quand `c` est estimée (EM), le
témoin entre dans la vraisemblance — c'est ce chemin que WIN DL reproduit au
chiffre près. Quand `c` est déclarée, il n'informe plus rien : le modèle est
fixé avant qu'on le regarde, et l'ajustement se juge sur la série de doses
seule. C'est déjà la convention du degré de liberté (doses − 2) et celle de la
matrice d'information ; l'y ranger rend les trois cohérentes.

Ce n'est pas une question de doctrine. Sous « mortalité nulle » avec un témoin
qui compte des morts, le modèle affirme `p = 0` là où l'on a observé des décès :
la vraisemblance vaut moins l'infini. `hstat_dl50_logvrais()` borne la
probabilité à 1e-12 pour ne pas rendre l'infini, et le Chi-2 ressortait **fini
mais entièrement déterminé par cette borne** :

| epsilon | 1e-10 | 1e-12 | 1e-15 | 1e-20 |
|---|---|---|---|---|
| Chi-2 | 119,8 | 147,4 | 188,9 | 258,0 |

Un nombre qui change avec une constante d'implémentation n'est pas une
statistique de test. Il pilotait pourtant le facteur d'hétérogénéité, donc la
largeur de **tous** les intervalles publiés. Sur l'essai d'exemple, il valait
148 et multipliait les intervalles par 5,4.

La contradiction, elle, se dit maintenant par son nom : déclarer une mortalité
naturelle nulle devant un témoin qui compte des morts est un défaut de saisie,
pas un résultat.

**L'essai de référence de WIN DL n'est touché par aucun des deux** : il est
ajusté par EM, où `c` est estimée, et son témoin est 25/0 — le terme valait déjà
zéro des deux côtés. Les vingt valeurs vérifiées ne bougent pas d'un chiffre.

#### Deux vraisemblances ne se soustraient que sur les mêmes données

Onde de choc du point précédent, et attrapée avant de partir. Le test
Abbott/EM calculait `2·(em$ll0 − ab$ll0)` : depuis que le témoin sort de la
vraisemblance quand `c` est déclarée, celui d'EM le contient et celui d'Abbott
non. La différence chargeait le terme du témoin, ressortait **négative**, et le
`max(0, ·)` la ramenait à zéro — p = 1, « les deux estimations concordent »,
**quelles que soient les données**.

Or le témoin est précisément la donnée qui sépare les deux modèles : c'est lui
qui dit où est la mortalité naturelle. Il entre donc des deux côtés, Abbott
étant EM contraint à `c = x0/n0`. La différence est alors positive par
construction — EM maximise exactement cet objectif. Mesuré : 0,002 (p = 0,96)
sur un essai concordant, 28,3 (p = 1e-7) sur un essai où le témoin contredit
les doses.

### Fieller cède la place à la delta-méthode, et cela se voit

L'intervalle d'une dose létale est un rapport, `(F⁻¹(p) − a) / b`. Le théorème
de Fieller le donne exactement tant que

```
g = t² · var(b) / b²  <  1
```

Au-delà, l'ensemble des valeurs compatibles n'est plus borné. **Ce n'est pas un
détail d'implémentation** : l'essai de référence est à g = 1,44, et WIN DL y
publie bien des bornes *symétriques* en log-dose, celles de la delta-méthode
(Morgan, 1992).

Piège corrigé, à ne pas réintroduire : une écriture approchée du terme sous la
racine — `v(1−g) + g(...)` au lieu de `b²v − g(V_aa − V_ab²/V_bb)` — rendait
des bornes qui **n'encadraient même pas l'estimation** (DL50 = 0,0176 pour un
intervalle [0,00055 ; 0,0071]). Le test compare désormais le résultat aux
**racines du polynôme** qui définit Fieller, à 1e-8 ; et il vérifie la limite
qui trahit la faute : quand `g` tend vers 0, la demi-largeur doit tendre vers
`t · ET(m)`, celle de la delta-méthode.

### `doses_letales()` trie ses lignes — n'y recollez rien dans l'ordre de saisie

La fonction rend ses seuils par ordre **décroissant**. `hstat_dl50_dose_pour()`
y recollait la mortalité demandée dans l'ordre de saisie : toutes les colonnes
se décalaient, et l'on lisait la dose de la DL25 sur la ligne de la DL95 — un
tableau parfaitement plausible, entièrement faux. Le calcul se fait donc **une
ligne à la fois**.

### La table de saisie passe par un proxy DT

Relire `saisie()` dans `renderDT` reconstruit la table à **chaque cellule
modifiée** : celle qu'on est en train d'éditer est détruite sous le curseur, et
deux saisies rapprochées se perdent l'une l'autre. La table n'est donc
construite qu'une fois (`isolate()`), puis mise à jour par
`DT::replaceData()` sur son proxy. C'est l'idiome prévu par DT, et le seul qui
rende la saisie utilisable.

### La dose zéro est le témoin, elle n'est pas écartée

Son logarithme n'existe pas : elle ne peut pas entrer dans la régression. Mais
l'écarter en silence perdrait la **mortalité naturelle** de l'essai — celle qui
change toute la courbe de réponse. `hstat_dl50_depuis_donnees()` l'extrait et
en fait le témoin.

### Le rapport de puissance n'existe qu'à pente commune

C'est le chiffre que publie la surveillance des résistances : combien de fois
faut-il plus de produit pour tuer la souche étudiée que la souche de référence.

```
R = DL50(essai) / DL50(référence) = 10^((a_réf − a_essai) / b)
```

**Et c'est tout le sujet : ce rapport n'a de sens que si les droites sont
parallèles.** Sinon il change avec le niveau de mortalité — il vaut 3 à la DL50
et 12 à la DL90 — et publier « R = 3 » revient à choisir un chiffre parmi
d'autres sans le dire. Le test de parallélisme est donc calculé **avant** et
rendu **avec** : pas en option, pas plus bas dans la page. Quand il est rejeté,
`hstat_dl50_puissance()` renvoie l'avertissement qui dit de comparer les doses
létales seuil par seuil plutôt que par un rapport unique.

Le numérateur et le dénominateur viennent du **même** ajustement à pente
commune, d'où leur covariance — qu'un calcul essai par essai ignorerait. C'est
encore un rapport de deux estimateurs normaux : l'intervalle passe par Fieller,
avec le même repli sur la delta-méthode quand `g ≥ 1`.

La matrice de variances vient du **hessien** rendu par `optim(hessian = TRUE)` :
`nll` étant l'opposé de la log-vraisemblance, son hessien est directement
l'information observée. La demander coûte une évaluation de plus et évite de
réécrire l'information de Fisher pour le cas multi-essais.

Deux vérifications que le test porte, parce qu'elles attrapent des fautes
plausibles :

1. **Sur deux droites parallèles simulées de rapport connu 5**, l'estimation
   rend 5,09 avec un intervalle qui contient 5, et la pente commune retrouve la
   pente simulée.
2. **Inverser la référence inverse le rapport.** C'est la vérification qui
   attrape un signe pris à l'envers dans `(a_réf − a_i) / b` — une erreur qui
   rendrait un ratio de résistance parfaitement plausible, et faux.

### Les quatre silences du bioessai

Un audit du module a trouvé quatre situations où il rendait un chiffre faux ou
trompeur **sans un mot**. Chacune est maintenant refusée ou nommée ; aucune ne
se devine à la lecture des résultats.

1. **Une pente négative n'est pas un ajustement, c'est une saisie à l'envers.**
   Deux colonnes inversées, et le module ajustait, convergeait et rendait un
   rapport complet — équation, intervalles, graphique — où la DL10 valait mille
   fois la DL90. C'est le résultat faux le plus facile à publier de bonne foi.
   Le refus porte sur la valeur **initiale** (pour ne pas itérer en vain) et
   sur la valeur **finale** (si l'algorithme y arrive en route).

2. **Une dose létale extrapolée n'est pas une dose létale mesurée.** La droite
   de Henry se prolonge à l'infini, la population testée non. Sur l'essai de
   référence lui-même, *deux des trois* doses létales publiées tombent hors de
   l'étendue testée — la DL90 vaut près de quatre fois la dose la plus forte
   appliquée. La colonne `Position` les nomme, et l'avertissement porte le
   `DL` de chaque seuil : la liste brute « DL90, 10 » se lisait comme une dose
   de 10.

3. **Un Chi-2 sans degré de liberté résiduel ne teste rien.** Avec autant de
   doses que de paramètres estimés, le modèle passe exactement par les points
   et le Chi-2 vaut zéro par construction. Le plancher `max(1L, …)` — qui
   existe pour éviter une division par zéro — le transformait en « p = 1,0000,
   ajustement probit légitime ». `informatif` distingue les deux, et le facteur
   d'hétérogénéité ne s'applique plus à un test qui n'a pas eu lieu.

4. **Un modèle contraint ne peut pas dépasser le modèle libre.** `optim()`
   rendait `ok = TRUE` sans qu'on lise son code de convergence. Si le modèle
   emboîté ressortait au-dessus, le Chi-2 négatif était écrasé à zéro par
   `max(0, …)` et le test concluait « non significatif » : **l'échec se
   présentait comme une absence de différence**, la conclusion inverse.

Cinquième point, moins grave et de même nature : au-delà de
`HSTAT_DL50_TEMOIN_MAX` (20 %) de mortalité dans le témoin, la correction
d'Abbott devient peu fiable. C'est un défaut de conduite d'essai, pas de
saisie — on le dit, on ne bloque pas.

### On ouvre un module de DL50 pour lire une DL50

Le bloc de résumé annonçait l'équation, la mortalité naturelle, le test
d'ajustement et le nombre d'itérations. **Pas la dose létale.** Elle vivait au
bas d'un tableau de dix colonnes, et **sans son unité** — pourtant demandée
dans la fiche d'essai, donc connue. Une dose sans unité n'est pas un résultat.

`hstat_dl50_verdict()` rend la phrase qu'on vient chercher, et
`hstat_dl50_unite()` est la porte unique de l'unité : elle suit la dose dans
les tableaux, sur l'axe du graphique et dans les exports. Le titre d'axe reste
réglable — mais son **défaut** porte l'unité, plutôt que d'obliger à la retaper
là où elle figure déjà.

### La virgule a un seul rôle, et c'est le collage qui le décide

`hstat_dl50_coller()` accepte trois colonnes venues d'un tableur — les
comptages y existent déjà, les retaper cellule par cellule est la friction la
plus quotidienne du module.

Le piège est le même que dans le module de nettoyage, mais il se tranche
autrement : un tableur français copie `0,00063` séparé par des **tabulations**
(la virgule est une décimale) ; un CSV anglais copie `0.00063,25,5` (la virgule
sépare). On ne peut pas lui donner les deux rôles, alors **le texte décide** :
s'il existe un séparateur non ambigu — tabulation ou point-virgule — la virgule
est une décimale ; sinon seulement, elle sépare. Le rôle retenu est annoncé
après le collage.

Une ligne d'en-tête se reconnaît à ce qu'elle **ne porte aucun nombre**. La
jeter en silence vaut mieux que de rendre une première dose absurde ; demander
« votre collage a-t-il un en-tête ? » serait poser une question dont le texte
porte déjà la réponse.

### Regrouper par une colonne de mesure n'a jamais de sens

Signalé à l'écran, capture à l'appui : onglet DL50, source « Jeu de données
chargé », colonnes bien remplies — et « Aucun essai en mémoire », aucune analyse
possible. Le champ **« Colonne de regroupement (facultatif) »** portait
`Concentration`, c'est-à-dire **la colonne des doses**.

Regrouper par la dose met **une dose dans chaque essai**. Il n'y a alors plus de
droite à ajuster : il en faut trois. Le module s'en apercevait, mais trop tard
et par le mauvais bout.

| Nombre de doses | Ce que l'utilisateur voyait |
|---|---|
| 7 et plus | « **7 essais** dans la colonne de regroupement : la limite est de 6. » |
| 6 et moins | « **5 essai(s) importé(s)** » — puis chaque ajustement refuse |

**La seconde ligne est la plus coûteuse, et c'est celle qu'on ne voit pas.**
Mesuré sur six doses : cinq essais d'**une** dose traversent
`.hstat_dl50_valide()` — une dose n'est ni « aucune dose », ni « trop de
doses », ni une dose négative — le module annonce un **succès**, et le refus ne
tombe qu'à l'ajustement, sur « moins de 3 doses donnent une mortalité
intermédiaire ». Un message qui accuse les doses de l'utilisateur alors que ses
doses n'ont rien. C'est le mode de défaillance que ce dépôt traque partout : un
résultat plausible, et faux.

`hstat_dl50_depuis_donnees()` refuse donc un regroupement posé sur l'une des
**trois colonnes de mesure** — doses, effectifs testés, morts — et **nomme la
colonne fautive** : un refus qui ne la cite pas oblige à essayer les quatre
sélecteurs un par un.

**Trois phrases entières, pas un gabarit et un fragment.** `trf()` ne traduit
jamais ses arguments — c'est ce qui protège les données — et « des doses »
n'entrerait au dictionnaire que comme un bout de phrase. Même règle que les six
libellés de perte de rendement.

**Et la liste ne l'offre plus.** `.hstat_dl50_choix_regroupement()` retire les
trois mesures des choix ; une sélection devenue une mesure retombe sur
« (aucune) », la garder laisserait un réglage actif qu'aucune liste n'affiche.
Le refus dans la fonction reste le garde-fou — elle est publique, l'interface
n'est pas son seul appelant — mais mieux vaut ne pas laisser choisir ce qui ne
peut jamais marcher.

La règle vit **hors de l'observateur**, et c'est la convention du dépôt : ce qui
est posé dans un `observe()` n'est pas testable. `testServer()` n'expose pas ici
le message d'`updateSelectInput` ; une assertion écrite dessus n'aurait rien
gardé.

**L'observateur est à part, et il LIT les trois sélecteurs plutôt que de les
isoler.** Posé dans celui qui les remplit, il n'aurait dépendu que des données :
changer la colonne des doses après coup aurait laissé la liste sur son exclusion
périmée. Seul `colEssai` s'y isole — lire sa propre valeur en dépendance ferait
boucler le rendu sur son écriture, le piège déjà documenté pour les modalités
masquées du rendement.

**Le test porte sur six doses, pas sept.** Avec sept, la limite de six essais se
déclenche et masque le défaut : l'assertion passerait **avant** correction. Une
assertion qui ne distingue pas les deux codes ne garde rien — c'est la sixième
fois que ce dépôt le réapprend. Quatre mutations le gardent, toutes attrapées.

#### Une colonne de survivants prise pour celle des morts

Même capture, second défaut : la colonne des morts portait **« Vivants_48h »**.
La ligne à la dose zéro devient alors un témoin **mort en totalité**, et le
refus disait :

> Le témoin est mort en totalité : la mortalité naturelle vaut 100 %, aucune
> dose ne peut être évaluée.

Exact, et sans rapport avec le geste à faire. Le dépôt possédait pourtant déjà
la phrase juste — `.hstat_dl50_msg_pente()`, écrite pour la pente négative —
mais elle n'est jamais atteinte : la garde du témoin se déclenche avant elle.

`.hstat_dl50_decroissante()` mesure le **sens** de la mortalité, pas sa force :
le signe de la covariance entre le log de la dose et la mortalité observée.
Deux doses ne disent rien d'une tendance, et des mortalités toutes égales non
plus — dans les deux cas on s'abstient plutôt que de nommer une cause qu'on n'a
pas établie.

**La cause s'ajoute, elle ne remplace pas.** Un témoin à 100 % est un vrai
défaut d'essai ; la colonne inversée en est un autre, et c'est le plus fréquent.
Les deux peuvent tenir. C'est l'assertion qui distingue « ajouter la cause » de
« changer de message » : sur un essai à mortalité **croissante** dont le témoin
est mort en entier, l'inversion n'est pas nommée.

##### Le motif nommait l'inversion, mais pas la bonne paire de colonnes

Trouvé **au navigateur**, et par rien d'autre : la phrase reprise telle quelle
de la pente négative disait

> Vérifiez que les colonnes « effectif testé » et « morts » ne sont pas
> inversées.

C'est une hypothèse juste, et ce n'est **pas** la faute mesurée ici : la colonne
des morts portait les **survivants**. Un motif qui envoie vérifier la mauvaise
paire coûte une recherche entière — on compare l'effectif et les morts, on les
trouve cohérents, et on conclut que l'application se trompe.

Le motif nomme désormais les **deux** confusions, celle des survivants d'abord :
c'est la colonne que l'utilisateur a réellement choisie, et la seule des deux
qui rende la mortalité décroissante de bout en bout. Les deux assertions le
gardent — « survivants » présent, « effectif testé » toujours présent : n'en
garder qu'une laisserait revenir l'autre moitié.

Leçon de méthode, la même que pour le kit de mise en forme : **le parcours au
navigateur n'est pas une formalité de fin de lot.** Les deux tests passaient, et
ils passaient sur la mauvaise phrase — ils vérifiaient qu'une cause était
nommée, pas que c'était la bonne.

##### Trois mesures de la sonde, et les trois premières mentaient

La sonde elle-même a demandé quatre corrections, toutes dans le sens rassurant
ou bruyant, et chacune vaut d'être écrite :

| Mesure | Ce qu'elle rendait | Pourquoi elle mentait |
|---|---|---|
| `page.selectOption('#dl50-colDose', …)` | expiration au bout de 30 s | le `<select>` est **selectizé**, donc caché ; Playwright l'attend visible indéfiniment. On passe par `el.selectize.setValue()`, seule chose que Shiny écoute |
| `[...el.options].map(o => o.text)` | `[""]` pour **toute** liste | `updateSelectInput` réécrit les options de l'**instance** selectize, pas les `<option>` natifs |
| téléversement seul, sans clic sur « Charger » | « Aucune donnée chargée » aux trois étapes | le téléversement ne charge pas — il reste un bouton à cliquer. La sonde tournait sur une session **vide** |
| clic d'onglet posé par `page.evaluate()` | `messageFit` et `verdict` **vides** | un clic synthétique ne déclenche pas l'onglet Bootstrap : les sorties restent suspendues, et `uiOutput` caché ne rend rien |

Et un cinquième, propre au module : `.ajouter()` **empile** les essais.
Réimporter dans la même session laissait la sélection sur l'essai précédent, et
la sonde relisait donc son verdict — **identique à l'octet près pour les trois
scénarios**, ce qui ressemble exactement à « le réglage ne fait rien ». D'où une
**session neuve par scénario**.

#### Un refus ne nomme que ce qu'il a établi

Signalé à l'écran, capture à l'appui : colonnes correctement choisies —
`Concentration`, `Effectif testé`, `Morts_48h` — et le module répondait

> La mortalité décroît quand la dose augmente […] **La colonne des morts doit
> porter les morts et non les survivants.**

Les colonnes étaient **justes**. La cause réelle n'était nommée nulle part.

Reproduit : témoin **34/40, soit 85 %**, six doses tuant 92,5 à 100 %.

| | valeurs |
|---|---|
| mortalité observée | 0,975 · 0,975 · 1 · 0,95 · 0,925 · 0,975 |
| après Abbott | 0,833 · 0,833 · **1** · 0,667 · **0,5** · 0,833 |

**La correction d'Abbott divise par 1 − c.** À 85 %, elle divise par 0,15 : un
écart de un point sur la mortalité observée en fait **6,7** sur la mortalité
corrigée. Ce qui reste n'est plus une courbe, c'est du bruit amplifié — la
pente ajustée sort négative, et le refus tombe. Le **même essai** avec un
témoin propre (2/40) s'ajuste sans une alerte : **DL50 = 0,3305
[0,2323 ; 0,4375]**.

Le message accusait donc l'utilisateur d'une faute de saisie qui n'existait
pas, pendant qu'un défaut de conduite d'essai — quatre fois le seuil
`HSTAT_DL50_TEMOIN_MAX` — passait inaperçu. C'est la règle du dépôt appliquée à
l'envers : « une erreur non reconnue n'est pas maquillée » vaut aussi pour une
cause qu'on n'a pas établie.

`.hstat_dl50_causes()` rend les causes **mesurées**, et les deux refus (pente
négative, « moins de trois doses intermédiaires ») composent désormais le
**fait** puis ces causes. Quatre sont établissables, chacune avec son chiffre
et son geste, et chacune testée :

| Cause | Ce qui l'établit | Le geste |
|---|---|---|
| témoin trop chargé | `c > HSTAT_DL50_TEMOIN_MAX` | refaire l'essai, ou passer en « mortalité naturelle nulle » |
| plafond | les doses tuent ≥ 90 % **après** Abbott | des doses plus **faibles** |
| plancher | les doses ne tuent pas plus que le témoin | des doses plus **fortes** |
| inversion | voir ci-dessous | la colonne des morts porte les survivants |

Deux gestes opposés sous un seul motif enverraient la moitié des utilisateurs
dans la mauvaise direction : le test l'exige (`plus fortes` présent, `plus
faibles` absent, et l'inverse).

Quatre mutations le gardent, toutes attrapées : l'inversion revenue au signe
seul (**deux** assertions), le motif qui accuse les colonnes sans condition,
le plafond et le plancher réduits à un seul geste, et l'essai qui ne compte
plus ce qu'il a regroupé.

**Et le geste générique ne se dit que si aucune cause n'est établie.**
« Ajoutez des doses intermédiaires » posé juste après « il faut des doses plus
fortes » se contredit à demi-mot.

##### Un motif ne promet pas une issue

Le renvoi vers « mortalité naturelle nulle » disait d'abord « pour voir
l'ajustement brut ». Mesuré sur l'essai signalé, cette méthode **refuse aussi**
— et pour l'autre moitié de la vérité :

| méthode | verdict |
|---|---|
| EM, Abbott | *La mortalité du témoin vaut 85 %…* |
| mortalité nulle | *5 doses sur 5 tuent déjà 90 % ou plus…* |

Les deux refus sont **complémentaires** : le témoin est perdu **et** les doses
sont toutes au plafond. C'est exactement ce que l'utilisateur doit apprendre,
et c'est pourquoi les causes se calculent sur l'essai plutôt que de se déduire
de la méthode. Mais « pour voir l'ajustement brut » **promettait une issue que
le clic ne donne pas** — le défaut déjà corrigé sur le bouton « Afficher quand
même ». Le motif décrit désormais ce que la méthode fait (« elle ignore le
témoin et juge les doses seules »), il n'annonce plus de résultat.

##### L'amplitude, pas le signe

`.hstat_dl50_decroissante()` ne regardait que le **signe** de la covariance
entre le log de la dose et la mortalité observée. C'était écrit ici comme une
décision — « on mesure le sens, pas la force » — et la mesure la dément.

Les deux essais ci-dessous ont **le même signe**, et ce n'est pas la même
chose :

| | mortalité observée | moitié basse − moitié haute |
|---|---|---|
| bruit au plafond | 97,5 · 97,5 · 100 · 95 · 92,5 · 97,5 | **0,033** |
| réponse retournée | 90 · 80 · 60 · 40 · 20 · 5 | **0,55** |

Le premier est du bruit d'échantillonnage entre des points collés au plafond ;
le second est une colonne de survivants. `HSTAT_DL50_INVERSION_MIN` (un tiers
de l'échelle) les sépare, et `.hstat_dl50_inversion()` rend **les deux
moyennes** plutôt qu'un booléen — le message les cite, et un refus qui ne
chiffre pas se lit comme un reproche.

C'est l'assertion qui distingue les deux codes : le test pose les deux essais
**et vérifie d'abord que leur covariance est négative dans les deux cas**.
Sans cela, une fonction qui ne regarderait que le signe passerait aussi.

#### Le champ disait l'inverse de ce qu'il fait

Second signalement de la même capture : *« dans la Colonne de regroupement
(facultatif), la colonne dose ou concentration n'apparaît pas or c'est elle qui
permet un regroupement »*.

Le fichier porte **quatre répétitions par dose**, et l'utilisateur cherchait à
les réunir. « Colonne de regroupement » se lit « colonne par laquelle
agréger » — or ce champ **découpe** le fichier en plusieurs essais. Il demandait
donc au champ l'inverse de ce que le champ fait, et la liste (qui écarte les
trois mesures depuis la correction précédente) ne pouvait que le décevoir.

**Le regroupement qu'il cherchait a toujours eu lieu, et rien ne l'annonçait.**
`hstat_dl50_essai()` somme les doses identiques depuis toujours — c'est la règle
de WIN DL, et la seule qui garde juste le nombre d'insectes testés. Vingt lignes
devenaient cinq doses **en silence**, et l'on lisait « 1 essai importé » sans
savoir ce qu'il en restait. Un mécanisme muet se réinvente : c'est ce silence
qui a envoyé la colonne des doses dans le champ voisin.

Trois corrections, chacune testée :

1. **Le libellé dit ce que le champ fait** — « Colonne qui sépare les essais » —
   et l'aide dit que les répétitions sont **déjà** regroupées d'office.
2. **L'essai compte ce qu'il a regroupé** (`lignes`, `regroupees`).
3. **L'import le dit** : « Les répétitions d'une même dose ont été regroupées :
   20 lignes donnent 5 doses. » Le message ne s'affiche pas quand il n'y a rien
   à regrouper — une phrase qui décrit une action qui n'a pas eu lieu est du
   bruit.

Au passage, la notification composait un **fragment** (`" ; %d écarté(s)…"`)
passé à `trf()`. Trois phrases entières, comme les six libellés de perte de
rendement : `trf()` ne traduit jamais ses arguments, et un bout de phrase au
dictionnaire ne se traduit nulle part.

#### Le troisième signalement était un vrai défaut, et je l'avais écarté

La boîte « Mise en forme générale » de l'onglet Graphique paraissait **vide**
sur la capture. J'ai construit l'interface, compté **dix** champs dans le
retour de `hstat_plot_extras_ui()`, et conclu que la capture était coupée.

**Elle ne l'était pas.** Signalé de nouveau — « le graphique ne fonctionne pas,
rien ne peut être coché » — avec cette fois la page déroulée jusqu'en bas : les
dix champs sont bien là, et le graphique aussi, **sous les quarante contrôles
de la colonne de gauche**. En haut à droite il n'y a que le titre de la boîte,
seul, et une grande zone vide.

**Ma mesure portait sur la fonction, pas sur la page.** `hstat_plot_extras_ui()`
rendait bien ses dix champs — c'est sa *place dans la rangée* qui était fausse,
et compter ce qu'une fonction retourne ne dit rien de l'endroit où cela
atterrit. C'est le même défaut de méthode que le cadre carré mesuré sur
l'image pendant qu'elle recouvrait ce qui la suivait, et que la sonde au
mauvais préfixe : **une mesure qui ne porte pas sur ce qui peut casser ne dit
rien**, et elle se trompe toujours dans le sens rassurant.

Et le prix est plus élevé qu'un défaut ordinaire : j'ai écrit ici, noir sur
blanc, que le signalement n'en était pas un. Une documentation qui **nie** un
défaut réel est pire qu'une documentation absente — elle empêche de le
chercher. C'est la faute symétrique de celle que ce dépôt traque (documenter un
défaut inventé), et elle coûte davantage.

##### Un enfant de `fluidRow` qui n'est pas une colonne casse la rangée

La cause se lit sur le DOM rendu, et elle est nette :

| Widget | Ancêtres |
|---|---|
| `gType` (Options du graphique) | `div.row > **div.col-sm-4** > div.box` |
| `graphe` | `div.row > **div.col-sm-8** > div.box` |
| `gAxisLine` (le kit) | `div.row > **div**` — aucune classe `col-*` |

Le kit était posé **entre** les deux boîtes, en `div` nu. Bootstrap fait
**flotter** `col-sm-4` et `col-sm-8` ; un bloc non flotté glisse entre eux :
son titre se dessine dans le flux, à côté du flottant de gauche — d'où le
libellé seul en haut à droite — pendant que ses `row` intérieures **dégagent**
les flottants et tombent sous la plus haute des deux colonnes, en poussant la
colonne du graphique avec elles.

Rien ne lève, rien ne manque, aucun réglage n'est inerte : **tout est là, au
mauvais endroit**. C'est pour cela que l'utilisateur lit « le graphique ne
fonctionne pas » — il faut dérouler toute la page pour l'atteindre.

Sur les **douze** panneaux du kit de l'application, c'était le **seul** hors
colonne. Le kit passe donc dans une `column(width = 12)` posée **après** le
graphique : c'est la disposition déjà retenue pour l'épidémiologie (« la boîte
de mise en forme vit sous celle d'export ») et pour les comparaisons post-hoc.
On voit la figure, on l'atteint, et elle reste visible pendant qu'on règle.

**Le test marche l'arbre de balises, pas le HTML.** C'est la même structure que
le navigateur recevra, et cela n'ajoute aucune dépendance à la liste de la CI —
`xml2` n'y figure pas, et ce qui n'est pas déclaré n'est pas garanti. Il balaie
les treize modules et exige que chaque panneau du kit ait un ancêtre `col-*`.

Deux moitiés le rendent discernant, et elles sont nécessaires toutes les deux :

1. il construit **une rangée fautive et la même corrigée**, et vérifie qu'il
   signale la première et pas la seconde — sans quoi un marcheur qui ne
   trouverait jamais rien passerait tout aussi bien ;
2. il compte les panneaux rencontrés et échoue sous neuf — un balayage qui ne
   rencontre rien ressemble à un balayage qui passe.

Un second test garde l'ordre : sur la DL50, `dl50-graphe` doit précéder
`dl50-gAxisLine` dans la page. On ouvre un onglet « Graphique » pour voir un
graphique.

##### Et la sonde qui a mesuré cela s'est trompée d'abord

Mon premier balayage XPath cherchait `substring(@id, string-length(@id) - 8)`
pour un suffixe de **huit** caractères — donc neuf caractères comparés à huit,
zéro correspondance. Il a annoncé « pas de famille axe » sur les **treize**
modules, y compris sur celui dont je venais d'établir qu'il portait
`dl50-gAxisLine`.

C'est cette contradiction avec un fait déjà mesuré qui l'a fait voir, et non
une relecture. Une sonde qui rend « rien nulle part » doit être soupçonnée
avant d'être crue : c'est toujours le sens rassurant.

#### Un bloc hors colonne ne déplace pas la figure : il barre les contrôles

Signalé de nouveau, et c'est la moitié du défaut que je n'avais pas nommée :
« les paramétrages et la sélection du type de graphique et des éléments tracés
ne sont pas modifiables ni cliquables ». J'avais décrit un problème de
**place** ; l'utilisateur, lui, décrivait un problème d'**accès**.

Les deux sont le même défaut. Le bloc non flotté posé entre deux colonnes
Bootstrap ne se contente pas de glisser entre elles : sa boîte occupe toute la
largeur du conteneur, par-dessus le flottant de gauche, et c'est **elle** qui
reçoit le clic. Mesuré sur les deux codes, avec `document.elementFromPoint` au
centre de chaque contrôle — la seule sonde qui **nomme** ce qui recevrait
l'événement :

| | avant (`c1b69b8`) | après (1.7.8) |
|---|---|---|
| ce qui reçoit le clic, sur les 8 contrôles | `div.checkbox` — jamais l'`input` | l'`input` lui-même |
| clic Playwright sur « Courbe dose-réponse » | **refusé** | OK, `gType` passe à `reponse` |
| clic sur « Courbe de l'essai » | **refusé** | OK, coché |

Compter les champs rendus ne l'aurait pas vu — c'est la faute déjà commise sur
ce même onglet. Compter les **pixels** non plus. Ce qui le voit, c'est le test
de survol, parce qu'il porte sur ce qui peut casser : le hit-testing.

### « Axes » et « Couleurs et légende » vivent sous la figure

Demandé à l'écran. Ce sont les deux sections les plus lourdes du panneau de la
DL50 — **treize** réglages pour la première, **neuf** pour la seconde — et elles
poussaient hors de l'écran le graphique qu'elles règlent : on changeait une
taille de graduation, puis on remontait pour voir ce qu'elle avait fait.

Même disposition, et même raison, que le kit de mise en forme posé juste en
dessous, que la boîte d'épidémiologie (« la boîte de mise en forme vit sous
celle d'export ») et que les comparaisons post-hoc. Mesuré au navigateur après
le déplacement :

| Bloc | Haut de page | Colonne |
|---|---|---|
| graphique | **266 px** | `col-sm-8` |
| export de l'image | 973 px | dans la boîte du graphique |
| **Axes** | **2124 px** | `col-sm-6` |
| **Couleurs et légende** | **2201 px** | `col-sm-6` |
| kit de mise en forme | 2876 px | `col-sm-12` |

Aucun débordement horizontal, zéro erreur de page, et les trois contrôles
essayés au clic (grille, second axe, type de graphique) répondent.

#### Puis sous l'export, dans la boîte de la figure

Redemandé à l'écran. Dans leur rangée à part, sous les **deux** colonnes, les
deux sections tombaient sous la plus haute — celle des quarante réglages de
gauche — et restaient loin du graphique. Elles vivent désormais **dans la boîte
de la figure, juste après « Export de l'image »** : on règle, et la figure est
juste au-dessus.

L'ordre du HTML ne distingue pas les deux dispositions — l'export précède les
deux sections dans l'une comme dans l'autre. C'est l'**arbre** qui tranche : le
test exige que `gXlab` et `gTheme` partagent la boîte et la `col-sm-8` du
graphique. Leur rangée étant intérieure à cette colonne, ses deux `col-sm-6` ne
peuvent flotter à côté de rien d'autre.

#### Chaque groupe dans sa propre `fluidRow`, jamais à la suite des deux boîtes

C'est le point de construction, et il découle directement du défaut corrigé en
1.7.8. `.row` porte un `clear: both` : une rangée neuve **dégage** les
flottants. Deux `col-sm-6` ajoutés à la rangée qui porte déjà `col-sm-4` et
`col-sm-8` se glisseraient au contraire **à côté** de la colonne de gauche dès
qu'elle est la plus haute — c'est exactement le défaut de flottement qui rendait
les contrôles inatteignables.

Le `col-sm-12` du kit, lui, ne peut pas se glisser à côté de quoi que ce soit :
c'est pourquoi il tenait dans la même rangée. Il passe malgré tout dans la
sienne, parce qu'une disposition qui ne tient que par la largeur d'un de ses
blocs n'est pas une disposition.

#### La virgule de la fratrie, encore

Piège d'édition rencontré pour la troisième fois dans ce dépôt, et il vaut
d'être réécrit : **la parenthèse qui fermait la boîte voyageait avec la section
retirée.** « Couleurs et légende » était le dernier enfant de la boîte, et sa
ligne finale portait donc cinq parenthèses — `numericInput`, `column`,
`fluidRow`, la section, **et la boîte**. En la déplaçant telle quelle, la boîte
perdait sa fermeture et « Repères DL », devenu dernier, gardait la sienne à
quatre. L'analyseur signale alors une erreur quarante lignes plus loin, à un
endroit sans rapport visible.

#### Le marcheur d'arbre est passé au premier niveau

Deux tests le demandent maintenant — celui qui balaie les treize panneaux du
kit, et celui qui garde l'ordre de la DL50. Il vivait dans le corps du premier ;
`.hstat_ancetres()` et `.hstat_dans_colonne()` sont désormais des aides de
fichier, comme les vingt autres de la suite. Deux copies d'un même marcheur
finiraient par diverger, et c'est la copie oubliée qui ment.

Le test d'ordre porte désormais sur les **trois** panneaux (`gAxisLine`,
`gXlab`, `gTheme`) et vérifie pour chacun l'ancêtre `col-*`. Deux mutations le
gardent : les sections reposées en `div` nu (1 échec) et la rangée des réglages
remise avant celle du graphique (2 échecs).

### Une proportion s'affiche en pourcentage, et le fichier la porte de même

Signalé à l'écran : « les valeurs qui doivent être en pourcentages, il faut les
mettre directement en pourcentage ». Le tableau « Détail par dose » écrivait
`0.62500` sous « Mortalité observée », **immédiatement à côté** de probits du
même ordre de grandeur (`0.23898`, `1.2368`). Deux colonnes voisines portent
alors des nombres indiscernables dont les unes sont des proportions et les
autres non.

Et l'interface se contredisait déjà elle-même : l'aide posée au-dessus du
tableau dose → mortalité annonce « ramené en pourcentage : les bornes restent
donc entre 0 et 100 % » pendant que le tableau rendait des proportions. Le
rapport `.PRN`, lui, écrit depuis toujours « Pourcentage de mortalité
naturelle : 85,00 % ».

**La liste est déclarée par tableau, jamais par nom de colonne seul.**
`Limite_inf` et `Limite_sup` sont des **proportions** dans le tableau
dose → mortalité et des **doses** dans celui des doses létales. Une liste plate
multiplierait donc des doses par cent : le tableau resterait complet,
parfaitement lisible, et faux. C'est l'assertion qui distingue les deux codes.

Trois autres décisions, chacune testée :

1. **Les colonnes de calcul restent des proportions.** `Mortalite_attendue`
   alimente la log-vraisemblance et `Mortalite_corrigee` la garde du tracé :
   convertir dans `hstat_dl50_ajuste()` toucherait les deux.
2. **L'écran et le fichier lisent la même source.** `detail_aff()` est le seul
   point de passage ; `table_mort()` convertit **dans le réactif**, que le
   rendu et les deux exports lisent tous les trois. Un fichier qui porterait
   `0,625` sous un en-tête annonçant « (%) » serait la copie qui ment.
3. **La mortalité naturelle suit avec son erreur-type.** Les convertir
   séparément ferait lire un écart-type de 0,004 à côté d'une valeur de 85.

### L'erreur-type et l'écart-type portent sur le log₁₀ de la dose

Signalé à l'écran : « les résultats de DL ± erreur-type et DL ± écart-type ne
comportent pas les bonnes valeurs ». **Les valeurs sont justes** ; c'est le
libellé qui promettait une arithmétique que le nombre ne fait pas. Sur la ligne
de la DL90 de l'essai signalé, « Dose » vaut 2,0720 et « Erreur-type » 0,13792 :
le lecteur pose 2,0720 ± 0,13792 = 1,934 – 2,210, et lit 1,508 – 2,846.

L'écart n'est pas un défaut de calcul, c'est un défaut d'étiquette —
l'erreur-type est celle du **log₁₀** de la dose, et l'encadrement vaut
10^(log₁₀ DL ± s), donc **asymétrique en dose**.

Le remède est celui que le tableau des paramètres appliquait déjà depuis
toujours : il porte une colonne « Unité » qui écrit « probit »,
« probit / log10(dose) », « log10(dose) ». Les tableaux de résultats, eux, ne
disaient rien. `HSTAT_DL50_ECHELLES` déclare les deux échelles une fois, et
`hstat_dl50_libelle_echelle()` compose le libellé — trois tableaux portent ces
colonnes, trois libellés écrits à la main finiraient par diverger.

**On ne donne surtout pas une seconde erreur-type en unité de dose à côté de la
première.** Ce seraient deux grandeurs pour une même incertitude, dont la
seconde — approchée, obtenue par la delta-méthode — contredirait l'intervalle
publié juste à côté. C'est la règle « deux réglages pour un même trait » sous
une autre forme.

Une étiquette corrigée dit ce que la colonne **est** ; elle ne dit pas encore
comment la lire, et c'est cette lecture-là qui était demandée. Une note posée
sous les deux tableaux la donne, avec sa vérification : sur la DL50,
10^(log₁₀ DL50 ± 1/b) rend la dose à un **probit** de plus.

#### Puis l'erreur-type et l'écart-type EN DOSE, à la demande

Redemandé à l'écran, capture à l'appui : « je veux les écarts-types et
l'erreur-type **des doses** », et « DL ± erreur-type » plutôt que « DL à ± 1
erreur-type ». Le paragraphe précédent écartait précisément cette seconde
erreur-type ; c'est l'utilisateur qui tranche, et elle est là — mais **à côté**
de celle du log10, jamais à sa place, et en disant d'où elle vient.

| Colonne | Contenu |
|---|---|
| Erreur-type / Écart-type (log10(dose)) | ceux de WIN DL, inchangés ; l'intervalle de Fieller en dérive |
| Erreur-type / Écart-type (dose) | delta-méthode : `s(DL) = ln(10) · DL · s(log10 DL)` |
| DL ± erreur-type / DL ± écart-type | « 2,0729 ± 0,658 » : la dose et **son** erreur-type, en unité de dose |

Trois décisions, chacune testée :

1. **La delta-méthode est une approximation, et la note le dit.** Au premier
   ordre, exacte quand `s(log10)` est petit ; sur un essai à pente faible
   l'erreur-type en dose peut dépasser la dose elle-même. L'intervalle publié
   reste celui de Fieller, calculé sur le log10 : c'est lui qui fait foi.
2. **L'écart-type en dose n'est plus constant d'un seuil à l'autre.** Sur le
   log10 il vaut `1/b` partout ; multiplié par la dose, il la suit. Le test
   exige les deux propriétés, chacune sur son échelle.
3. **`formatC()` cale ses nombres sur une largeur fixe.** « 2.073 ±   4.84 »
   sortait avec des blancs au milieu de la cellule : `trimws()` sur chaque
   moitié, et une assertion qui refuse tout double blanc.

**Et la même lecture avec l'erreur-type du log10, à côté.** Redemandé à
l'écran : deux colonnes « DL ± Erreur-type (log10(dose)) » et « DL ± Écart-type
(log10(dose)) ». Elles ont d'abord porté `log10(DL) ± s(log10)` ; l'utilisateur
a tranché pour **la dose de la colonne « Dose »**, suivie de l'erreur-type (ou
de l'écart-type) du log10 — ceux de WIN DL, exacts, sans la delta-méthode. Le
libellé dit sur quelle échelle porte le « ± », et c'est ce qui rend la lecture
honnête : « 2,0720 ± 0,13792 (log10(dose)) » ne promet plus une arithmétique en
dose, la colonne voisine « DL ± erreur-type » s'en charge. Le test exige la dose
au centre, et une erreur-type différente de celle de la dose.

Le test exige que la valeur après « ± » ne soit **pas** l'erreur-type du log10 :
« 2,0720 ± 0,13792 » est exactement la lecture fautive signalée, et une colonne
qui y reviendrait passerait sinon toutes les autres assertions.

#### « 84 % » n'est pas Φ(1), et l'écart vaut 1,3 % sur la dose

Piège rencontré en écrivant l'assertion. `Φ⁻¹(0,84)` vaut **0,9945**, pas 1 :
la dose lue à un écart-type au-dessus de la DL50 est celle de **84,13 %**, pas
celle de « 84 % » tout rond. Mesuré sur l'essai signalé : 0,9836 contre 0,9705,
soit **1,3 %** — davantage que toute tolérance raisonnable. L'assertion écrite
sur `seuils = c(84, 16)` échouait donc sur du code parfaitement juste, et la
formulation « rend exactement la DL84 et la DL16 » écrite plus haut dans ce
fichier est une approximation à 1 %. Le test épingle les deux : l'égalité sur
`100 · Φ(±1)` **et** la différence sur les seuils ronds.

#### `trf()` avale l'erreur levée en évaluant ses arguments

Et c'est le défaut le plus retors de ce lot, trouvé par mutation.
`hstat_dl50_libelle_echelle("Erreur-type", "dose")` — une clé de travers —
**ne lève pas**. `HSTAT_DL50_ECHELLES[["dose"]]` lève bien « subscript out of
bounds », mais `trf()` se replie sur le français quand `sprintf` échoue — une
traduction ayant perdu un marqueur ne doit pas faire tomber toute la sortie —
et ce repli attrape aussi l'erreur levée **en évaluant les arguments**. La
fonction rendait alors le gabarit nu, `"%s (%s)"`, qui partait comme **en-tête
de colonne**. La clé est donc vérifiée avant l'appel.

### Erreur-type et écart-type ne mesurent pas la même chose

Les confondre est l'erreur classique du bioessai, et elle change la conclusion :

- l'**erreur-type** mesure la **précision de l'estimation**. Elle diminue quand
  on teste plus d'individus ; c'est elle qui fonde les intervalles de
  confiance, et c'est elle que WIN DL imprime sous le nom « Écart-type ».
- l'**écart-type** mesure la **dispersion des sensibilités** dans la
  population. Dans le modèle probit, les log-tolérances suivent une loi normale
  de moyenne `−a/b` et d'écart-type `1/b` (Finney, 1971) : il vaut donc `1/b`,
  il est **le même pour toutes les doses létales**, et il ne diminue **pas**
  quand on teste plus d'individus. Une population hétérogène garde un grand
  écart-type même mesurée parfaitement.

La vérification qui les sépare, et que le test porte : `10^(log DL50 ± 1/b)`
rend la dose à **un probit** de plus et de moins, c'est-à-dire la **DL84,13** et
la **DL15,87**. L'écart-type décrit la courbe, pas l'essai.

Écrit « la DL84 et la DL16 » jusqu'ici, et c'était une approximation à 1 % :
`Φ⁻¹(0,84)` vaut **0,9945**, pas 1. Mesuré sur l'essai signalé, la différence
atteint **1,3 % sur la dose** — davantage que toute tolérance raisonnable, donc
assez pour faire échouer une assertion sur du code juste. Voir plus bas.

Piège posé par intuition, et faux : l'erreur-type **n'est pas minimale à la
DL50**. `var(m)` est un polynôme du second degré en `m`, minimal en
`m* = −Vab/Vbb`, qui ne coïncide avec la DL50 que si la covariance de `a` et
`b` l'y met. Sur l'essai de référence, la DL90 est estimée plus précisément que
la DL50.

### Deux graphiques, parce qu'ils ne montrent pas la même chose

La **droite de Henry** montre le *modèle* : le probit de la mortalité corrigée
est linéaire en log-dose, et c'est ce qui se vérifie à l'œil. La **courbe
dose-réponse** montre la *réponse mesurée* — une sigmoïde qui part de la
mortalité naturelle et monte vers 100 %. C'est celle qu'un rapport d'essai
publie, parce qu'elle se lit sans savoir ce qu'est un probit.

Trois pièges, tous silencieux, tous testés.

**Le point tracé n'est pas le même.** La droite porte le probit de la mortalité
**corrigée** ; la courbe porte la mortalité **observée**, parce que la courbe
ajustée inclut déjà `c`. Y poser les points corrigés les descendrait tous de la
valeur de `c`, et l'écart passerait pour un défaut d'ajustement.

**Une mortalité corrigée de 0 % ou de 100 % n'a pas de probit.**
`hstat_dl50_probit()` ramène la proportion dans `[1e-12 ; 1 − 1e-12]` pour ne
pas rendre l'infini : le point ressort à **±7,03**, une valeur qui ne mesure
rien — elle dépend de l'epsilon. Et comme l'étendue de l'axe se calcule sur les
points, **deux artefacts suffisent à étirer l'axe de −7,7 à +7,7** : mesuré sur
un essai à six doses dont une à 0 % et une à 100 %, les quatre points réels
occupaient **17 %** de la hauteur, la droite et sa bande écrasées au milieu.

Ces points sont donc écartés de la droite de Henry — et **nommés**, un point
qui disparaît sans un mot étant le défaut que ce dépôt traque ailleurs. La
courbe dose-réponse les porte tous : 0 % et 100 % sont des observations comme
les autres, et ce sont les doses qui **bornent** l'essai.

**La DL50 n'est pas à 50 % de mortalité observée.** Elle est définie sur la
mortalité corrigée : la dose à laquelle le produit tue la moitié des individus
que le témoin aurait laissés vivants. Sur une courbe de mortalités observées, le
repère passe donc à `c + (1 − c)·s`, pas à `s`. Avec un témoin nul les deux
coïncident — ce qui rend l'erreur invisible précisément sur les essais les plus
propres. Mesuré sur un témoin à 10 % : le repère DL50 est à **52,8 %**.

Deux conséquences de construction. L'intervalle se bâtit **sur le probit puis se
transporte** par F, qui est monotone : les bornes restent dans `[0 ; 100]` et
l'asymétrie de la sigmoïde est respectée — le bâtir sur le pourcentage le ferait
sortir du cadre aux extrêmes, là où l'on veut justement lire. Et le **second axe
en probit est masqué** sur la courbe dose-réponse : il placerait l'infini à 0 %
et à 100 %, c'est-à-dire aux deux graduations que cette courbe existe pour
montrer. Masqué côté interface, pas ignoré en silence.

Plusieurs essais de mortalités naturelles différentes n'ont pas de repère
commun : un seul trait serait faux pour tous sauf un. On s'abstient plutôt que
d'en tracer un au hasard.

### L'axe des doses : trois représentations, un seul ajustement

Demandé à l'écran : représenter la figure en dose aussi, et pas seulement sur
l'axe logarithmique. `HSTAT_DL50_ECHELLES_X` déclare trois lectures :

| Réglage | Positions | Graduations écrites |
|---|---|---|
| `log` (défaut) | log10(dose) | en **doses**, série 1-2-5 — le papier log-probit |
| `log10` | log10(dose) | en **logarithmes**, comme les colonnes « log10(dose) » des tableaux |
| `dose` | dose | en doses, échelle **arithmétique**, à partir de zéro |

**Le modèle est ajusté sur log10(dose) dans les trois cas : aucun chiffre ne
bouge.** Toutes les abscisses se calculent en log10 et `tx()` les porte dans la
représentation au moment du tracé ; le test exige que l'étiquette de la DL50
soit identique d'une échelle à l'autre.

Quatre points de construction, chacun testé :

1. **En arithmétique, la grille du modèle est régulière en dose.** Une grille
   régulière en log ne pose presque plus de points aux fortes doses, et la
   courbe y serait anguleuse.
2. **L'axe arithmétique part de zéro**, l'origine naturelle d'un axe de doses ;
   la courbe dose-réponse y rejoint la mortalité naturelle. La marge du haut se
   prend en dose : 8 % d'une étendue logarithmique feraient près de 40 % de vide.
3. **La droite de Henry devient une courbe.** Elle n'est droite qu'en log-dose :
   c'est un fait du modèle, et l'aide le dit plutôt que de laisser croire à un
   défaut d'ajustement.
4. **Les graduations logarithmiques mineures n'existent que sur l'axe `log`.**
   Sur un axe arithmétique elles mentiraient ; sur un axe écrit en logarithmes
   elles graduent des doses que les étiquettes ne nomment pas. Leur case se
   retire donc de l'interface hors de cet axe — offerte, elle se cocherait sans
   que l'image bouge.

Les bornes « Dose minimale / maximale » restent saisies **en doses** dans les
trois cas.

### Le rendu moderne des deux graphiques

Les deux figures étaient déjà en ggplot2 ; ce qui manquait, c'est ce qu'une
figure de bioessai publiée porte d'habitude. Le style « moderne » (défaut) les
ajoute, le style « classique » rend la figure d'avant **à l'identique** — pour
qui l'a déjà collée dans un rapport.

| Élément | Pourquoi |
|---|---|
| intervalle binomial sur chaque point | un point sur 10 insectes et un point sur 200 ne pèsent pas pareil dans l'ajustement ; sans barre, la figure les montre égaux |
| DL50 chiffrée : losange, lignes de rappel, étiquette avec unité | on ouvre le module pour lire une DL50 |
| axe gradué 1-2-5 et graduations logarithmiques mineures | « 3,16e-3 » ne se lit pas comme une dose qu'on aurait préparée |
| équation, χ², mortalité naturelle et méthode en légende | la figure se suffit sans le tableau |
| points pleins cerclés de blanc, grille fine, axes tracés | le point se détache de la courbe et de sa bande |

Quatre décisions, chacune testée :

1. **Wilson, pas Wald.** Wald rend un intervalle **nul** à 0 % et à 100 % —
   une certitude que l'essai ne donne pas, sur les doses mêmes qui encadrent un
   bioessai bien conçu. Sur la droite de Henry, la borne est corrigée d'Abbott
   puis passée au probit **par l'inverse de Hastings**, comme le point ; une
   borne sans probit fini est ramenée au bord du cadre.
2. **La DL50 de la figure n'a plus d'intervalle**, à la demande. Sur un essai
   à pente mal estimée, celui de Fieller couvre plusieurs décades
   ([0,0000133 ; 811] sur l'essai signalé) : la barre traversait tout le cadre
   et ne disait rien que la bande ne dise déjà. Il reste au **tableau**, qui
   fait foi — le recalculer à part pour la figure aurait fini par différer du
   tableau voisin. Le losange se pose à `c + (1 − c)/2` sur la courbe
   dose-réponse — la règle déjà écrite pour les repères.
3. **L'étiquette se pose là où la courbe ne passe pas** : elle monte, donc la
   place libre est en bas à droite de la DL50, ou en haut à gauche quand la
   DL50 est déjà dans la moitié droite de l'axe. Posée au-dessus, elle
   recouvrait la courbe — constaté au premier rendu.
4. **À plusieurs essais, pas d'étiquette ni d'équation** : six étiquettes se
   recouvriraient et six équations en pied de figure ne se liraient plus.
   Chaque essai garde son losange, à sa couleur.

L'habillage se pose **entre** le thème choisi et les réglages : il affine le
thème, et tout ce que l'utilisateur règle ensuite — tailles, styles, grille,
kit — l'emporte sur lui. Il ne fixe aucune taille de texte.

La légende du modèle tient sur **deux lignes** : sur une ligne, elle débordait
du cadre à sept pouces et se faisait rogner à l'export. Et les quatre réglages
du rendu vivent dans un `conditionalPanel` : offerts en classique, ils se
cocheraient sans que l'image bouge.

### Une bande dix fois trop large : l'incertitude sur la mortalité naturelle

Signalé à l'écran, captures à l'appui : sur un essai, la bande couvrait presque
tout le cadre ; sur un autre, elle collait à la courbe. Ce n'était **ni** le
facteur d'hétérogénéité **ni** le niveau de confiance — c'est la mesure qui l'a
dit, pas une relecture :

| Essai signalé (7 doses de 55 à 97,5 %, témoin 7,5 %) | demi-largeur en probit, centre de l'essai |
|---|---|
| EM, bande actuelle | **2,42** |
| Abbott | **0,20** |
| EM, mortalité naturelle tenue pour connue | **0,20** |

Le Chi-2 n'était pas significatif (p = 0,062) : le facteur d'hétérogénéité
valait 1. La cause est la **mortalité naturelle** : sous EM elle est estimée,
et aucune dose ne tuant peu, rien ne dit où elle est — son erreur-type vaut
**1,58, sur une proportion**. Cette ignorance se reporte sur la droite entière.

`HSTAT_DL50_BANDES` offre donc deux bandes, et aucune n'est fausse :

- **« Droite seule »** (défaut) — `c` tenue pour connue à sa valeur estimée. C'est
  le **complément de Schur** `V_ab − V_ac V_cc⁻¹ V_ca`, c'est-à-dire l'inverse du
  bloc (a, b) de l'information : exactement la bande d'Abbott et de la
  mortalité nulle, où `c` n'est pas estimée. Le test l'exige.
- **« Complète »** — avec l'incertitude sur `c`. C'est celle que supposent les
  intervalles du tableau (Fieller sous EM), qui **ne changent pas**.

La divergence ne passe pas en silence : au-delà d'un facteur deux, la note sous
la figure dit de combien la bande serait plus large, ou plus étroite, et
pourquoi. Une bande plus étroite que les intervalles publiés à côté, sans un
mot, se lirait comme une contradiction.

Le **niveau** se règle à part (`HSTAT_DL50_NIVEAUX`) : « celui du risque α »
reprend `f$t` tel quel, les autres suivent la même règle que l'ajustement —
Student sous hétérogénéité, normal sinon.

### DL10, DL50, DL90 et l'équation : des réglages, et pour les deux styles

Les doses létales se chiffrent **à la demande** sur la figure — une, deux ou les
trois —, chacune avec son losange à `c + (1 − c)·s` (ou `F⁻¹(s)` sur la droite
de Henry), ses lignes de rappel et son étiquette. `annot_dl` porte désormais
des **seuils** ; un booléen y garde son sens d'avant (VRAI = la DL50) pour
qu'un appel ancien ne change pas de sens, et un seuil hors du catalogue
n'invente pas de losange.

**Ces cases et celle de l'équation vivaient dans le panneau du style
moderne** : en « classique », elles disparaissaient cochées, sans un mot — un
réglage que l'image ignore. Elles valent maintenant pour les deux styles, et le
style « classique » ne rend donc plus *à l'identique* la figure d'origine dès
qu'une DL ou l'équation est demandée : c'est l'utilisateur qui la demande.

Toutes les cases décochées rendent `NULL` côté navigateur : c'est une demande
(aucune DL chiffrée), pas une absence de réglage — elle est lue comme
`numeric(0)` et ne retombe pas sur le défaut.

« Repères DL » vit sous « Couleurs et légende », dans la boîte de la figure, à
la demande ; la section porte aussi les DL chiffrées et l'équation, qui parlent
des mêmes doses. Le test passe par l'arbre (`col-sm-8`) et par l'ordre de la
page : après le dernier réglage de la légende, après le graphique.

### « Mise en forme générale » à la hauteur de « Points et traits »

Demandé à l'écran. La colonne des réglages est **plus haute** que la boîte de la
figure — mesuré au navigateur, 2437 px contre 1796 —, si bien que le kit, posé
dans une rangée à part sous les deux colonnes, tombait sous la plus haute et
laissait un grand vide à droite de « Points et traits ». Il **finit désormais la
boîte de la figure**, après « Repères DL » : il remplit ce vide, sur la même
ligne que « Points et traits » (mesuré : `gAxisLine` à 2090 px, `gPointTaille`
à 2269), et reste sous le graphique qu'il règle.

Sa rangée est intérieure à la boîte, donc à sa `col-sm-8` : le défaut de
flottement corrigé en 1.7.8 ne peut pas revenir. Le test exige la même boîte que
le graphique **et** l'ordre après le dernier réglage des repères — il a été
vérifié comme échouant sur la disposition d'avant.

### Les teintes des cartes se déclarent, et deux voisines se distinguent

Demandé à l'écran : « réordonner les couleurs des box afin qu'il ait un bon
agencement ». Chaque carte d'options prenait sa couleur à la main, et sur
l'onglet Graphique de la DL50 elles avaient fini par se ressembler là où elles
se touchent : **deux oranges** dans la même colonne (« Type de graphique »,
« Points et traits », à quatre degrés de teinte l'une de l'autre), un vert
d'export posé sur le vert-sarcelle des axes, deux gris-ardoise. Une couleur par
famille ne sert qu'à condition de distinguer deux familles voisines.

`HSTAT_OPT_TEINTES` déclare **dix** teintes, `.hstat_opt_carte()` les pose par
leur nom. Chaque teinte est à 15° au moins de toutes les autres (l'ardoise,
désaturée, se lit comme un gris), et chaque titre garde un contraste d'au moins
**4,5** sur son fond, le seuil WCAG d'un texte de 12 px — l'orange et le vert
d'avant étaient sous ce seuil. Un nom de teinte inconnu **lève** : retomber sur
une couleur par défaut recréerait en silence deux cartes identiques.

Répartition sur l'onglet Graphique, dans l'ordre de lecture : bleu, orange,
violet, sarcelle, magenta à gauche ; vert (export), indigo et ocre côte à côte,
rouge (repères), ardoise (mise en forme générale) à droite. Le test mesure les
**teintes** des cartes dans chaque onglet de la page rendue — pas une liste
codée en dur — et il a été vérifié comme échouant sur l'ancienne disposition.

### Un tableau de résultats se recopie, un paragraphe non

Les paramètres statistiques vivent dans **un tableau**, pas seulement dans le
résumé en prose : un chiffre lu dans un paragraphe ne se recopie pas dans un
rapport et ne s'exporte pas. Le résumé reste au-dessus pour la lecture rapide ;
le tableau porte les vingt valeurs, et c'est lui qui part en CSV et en Excel.

Détail de mise en forme qui a son importance : le tableau mêle des grandeurs
(2,19759), des probabilités (0,05) et des **entiers** (5 degrés de liberté).
Un format à décimales fixes écrivait « 5.00000 » degrés de liberté — on doute
d'un chiffre affiché comme s'il avait cinq décimales. La mise en forme est donc
faite à l'affichage seulement ; le tableau exporté reste numérique.

### Les listes existent pour que la sélection fonctionne

Ce sont deux pièces de WIN DL qui n'ont l'air de rien et qui se tiennent l'une
l'autre. Le manuel le dit sans détour : « il est conseillé pour les ajouts dans
les listes de ne pas utiliser des orthographes différentes pour décrire un même
élément **car la sélection de fichiers serait inefficace** ». Deux essais notés
« Cyfluthrine » et « cyfluthrine » ne se retrouvent jamais ensemble ; le
vocabulaire contrôlé est ce qui l'évite.

D'où trois décisions :

1. **Le doublon est refusé casse comprise**, et il est *annoncé*. Le taire
   ferait croire à un ajout.
2. **Un critère vide ne filtre pas.** C'est la différence entre « je ne demande
   rien sur l'espèce » et « je demande une espèce qui n'existe pas » : traiter
   le premier comme le second ne rendrait jamais aucun essai, et l'utilisateur
   conclurait que son fonds est vide. `selection()` distingue donc `NULL`
   (aucune sélection active) de `character(0)` (sélection vide) — et l'écran
   les distingue aussi.
3. **La seconde matière active et le ratio ne servent que si l'on trie sur les
   deux**, la case « (MA1) ou (MA1 et MA2) » du logiciel. Sans elle, un essai à
   une seule matière active serait écarté par un critère qui ne le concerne
   pas.

La température suit le manuel : une valeur → égalité, deux → intervalle. Les
bornes sont **remises dans l'ordre** plutôt que de rendre zéro essai sur une
inversion de saisie, qui n'apprendrait rien à personne.

### Les fichiers natifs se lisent en octets, pas en lignes

Les séparateurs de champ de la première ligne d'un fichier WIN DL sont les
octets **0x00 à 0x09**. `readLines()` s'arrête sur le premier zéro
(« nul character not allowed ») et perdrait l'en-tête entier. Le découpage en
lignes se fait donc aussi sur les octets : `rawToChar()` sur l'ensemble
rendrait une chaîne invalide dans la locale courante — les accents du CP437 ne
sont pas de l'UTF-8 — et `strsplit()` refuserait de travailler dessus.

L'écriture est symétrique, et pour la même raison : le zéro ne peut pas exister
dans une chaîne de R, l'en-tête se monte donc en `raw`.

## Variables à valeurs nulles : trois frontières, trois pièges

`hstat_vars_zero()` liste les colonnes dont **toutes les valeurs observées**
valent zéro — variance nulle, donc ni corrélation ni test. Le module de
nettoyage (étape 7) en propose quatre gestes : déclarer les zéros manquants,
les remplacer par une valeur, ressaisir les valeurs, supprimer les variables.

Trois cas limites, chacun constaté à l'écran et chacun fautif **dans le sens
silencieux** — la colonne disparaissait du diagnostic au lieu d'y figurer :

1. **Une colonne vide n'est pas une colonne de zéros.** Sans observation, il
   n'y a rien à comparer à zéro. Elle ressort dans `attr(res, "vides")`, que
   l'interface nomme à part. Et elle se présente sous **trois** formes : typée
   `logical` par les lecteurs de CSV, numérique tout-`NA`, ou remplie de
   chaînes vides (Excel, exports SPSS). Tester `is.na()` seul en laissait
   passer une, et placer l'exclusion des booléens avant en supprimait une
   autre.
2. **Les manquants ne comptent pas comme des zéros.** Une colonne `0/0/NA/0`
   est nulle sur ce qu'elle montre ; la colonne `Manquants` le dit à côté,
   plutôt que de mélanger « mesuré à zéro » et « pas de mesure ».
3. **Un booléen renseigné est écarté.** `FALSE` vaut bien 0 en arithmétique,
   mais une colonne de « non » est une réponse, pas une mesure : la ranger ici
   ferait proposer d'en « corriger les valeurs ».

### La virgule est une décimale, pas un séparateur

`hstat_zero_valeurs_parse()` ne peut pas lui donner les deux rôles : dans une
application française, « 2,5 » est la façon normale d'écrire deux et demi, et
la traiter en séparateur en faisait **deux** valeurs — donc un décompte faux,
donc un refus incompréhensible. Les séparateurs sont le retour à la ligne et
le point-virgule, exactement la convention du CSV français, qui existe pour
cette raison.

Le décompte est **vérifié** : une liste plus courte ou plus longue que la
colonne décalerait silencieusement toutes les observations. Refuser la saisie
vaut mieux.

### Ne pas écrire dans `transformationLog`

C'est un registre **typé** : ses entrées sont relues champ par champ
(`method`, `lambda`) pour inverser les transformations, et `entry$label` sur
une chaîne lève « $ operator is invalid for atomic vectors ». Un geste de
nettoyage se dépose donc par `hstat_ai_capture()`, pas là. Un test le garde.

## Réinitialisation : exhaustive par construction, jamais par énumération

`hstat_valeurs_initiales()` (`Utils.R`) est la **source unique** de l'état de
session : `reactiveValues` est construit depuis elle, et la réinitialisation la
reparcourt. Un champ ajouté là est donc créé au démarrage **et** effacé à la
remise à zéro, sans qu'on ait à y penser deux fois.

Avant, les deux listes étaient distinctes et avaient dérivé : `aiContext`,
`aiHistory`, `cahClusters`, `y2Vars`… survivaient à la réinitialisation.
La remise à zéro vide en plus tout champ créé en cours de session par un module
(`setdiff` sur `reactiveValuesToList`).

**`shinyjs::reset("file")` ne vide pas `input$file`.** Il remet le widget à
blanc, mais la valeur reste : la feuille Excel choisie et le bloc de combinaison
de feuilles survivaient donc à la réinitialisation. D'où `fichierNeutralise` et
le réactif `fichier_actif()` — **seule porte d'accès au fichier**, un test barre
tout accès direct à `input$file`.

**Aucune fonction essentielle ne doit dépendre d'un paquet optionnel.**
`shinyalert` est facultatif ; sans repli, `shinyalert()` levait une erreur avalée
par l'observateur et le bouton « Réinitialiser » ne faisait **rien, en silence**.
Le repli passe par `modalDialog`, qui fait partie de Shiny.

### Charger de nouvelles données EST une réinitialisation

Le bouton « Réinitialiser » n'est pas le seul geste qui rend l'état de session
caduc : **choisir un autre fichier le fait aussi**, et ne le faisait pas.
Constaté à l'écran — après un second chargement, les anciennes variables
restaient proposées et les résultats du premier fichier restaient affichés.

Quarante-huit champs créés par les modules portent des noms de colonnes ou des
niveaux de facteur (`yVarNames`, `selected_y_vars`, `x_label_levels`,
`legendLabels`, `customXLevels`…) ; aucun n'était effacé. On lisait donc des
tableaux, des graphiques et des recommandations portant sur des colonnes qui
n'existent plus — **pire qu'un écran vide, parce que ça ressemble à un
résultat**.

`hstat_reinitialiser_valeurs()` (`Utils.R`) porte donc la remise à zéro en un
seul exemplaire, et les **quatre** gestes l'appellent : le bouton, le chargement
d'un fichier, la combinaison de feuilles d'un classeur, la fusion de plusieurs
fichiers. Ce qui leur reste en propre est ce qui les distingue vraiment — le
bouton neutralise le fichier et revient à l'onglet de chargement ; un chargement
affecte ensuite les nouvelles données, **après** la remise à zéro, sinon elle
les effacerait.

**Le compteur `resetSignal` est monotone.** Les modules l'observent pour vider
leurs propres contrôles, et `observeEvent` ne réagit qu'à un *changement* de
valeur. Le remettre à son initiale (0) puis l'incrémenter rendrait toujours 1 :
le deuxième chargement ne signalerait plus rien. Il est donc lu avant la remise
à zéro et réécrit après.

**`reactiveValuesToList` sous `isolate()`.** Lire tous les champs prend une
dépendance sur chacun ; appelée depuis un observateur ordinaire, la fonction se
redéclencherait sur ses propres écritures, indéfiniment. Les appels actuels
passent par `observeEvent`, dont le corps est déjà isolé — l'`isolate()` protège
le prochain point d'appel, pas ceux d'aujourd'hui.

Deux remplacements du jeu de travail **n'y passent pas**, délibérément :
`mod_clean` (typage, découpage en classes) modifie les colonnes du fichier
courant, et « Utiliser comme jeu de données » (`mod_threshold`) dérive son
tableau de l'analyse en cours — purger effacerait l'analyse qui vient de le
produire. Un test vérifie que les trois portes d'*import*, elles, appellent bien
la remise à zéro : un quatrième chemin ajouté demain sans elle réintroduirait le
défaut en silence.

#### Un `reactiveVal` rangé dans `values` ne se vide pas comme les autres

`values$customXLevels` **est** une fonction — un `reactiveVal` — et le reste du
code l'appelle comme telle (`values$customXLevels()`). Lui affecter `NULL`
**détruit l'objet** au lieu de le vider : l'appel suivant lève « attempt to
apply non-function » et **tout le graphique post-hoc tombe**, sur un geste aussi
banal que charger un autre fichier.

`hstat_vider_valeurs()` le remet donc à `NULL` **en l'appelant**, ce qui
préserve l'objet. Le défaut dormait déjà dans le bouton « Réinitialiser » ;
l'étendre au chargement l'aurait rendu quotidien.

#### Les résultats multivariés ne vivent pas dans `values`

`mv_res` et `mv_launch` sont des `reactiveValues` propres à `app_server.R` : la
remise à zéro de `values` ne les touchait pas, et une ACP, une AFC ou une
k-means calculée sur le fichier *précédent* restait affichée après le
chargement du suivant. Les quatre gestes passent donc par
`.hstat_purger_session()`, qui fait les deux. `mv_launch` garde sa **forme** —
ses trois champs valent `FALSE` — parce que les lancements sont testés par
`req()`.

## Bilingue : traduire l'AFFICHAGE, pas les 9 700 appels

L'application compte ~9 700 chaînes destinées à l'utilisateur sur 24 fichiers.
Les envelopper une à une dans un appel de traduction toucherait chaque ligne de
code. La traduction est donc appliquée **au texte affiché**, dans le navigateur
(`www/hstat-i18n.js`), à partir d'un dictionnaire incorporé dans la page.
L'interface de `UX.R`, celle des modules, les notifications et les tableaux
rendus passent par le même filtre sans qu'aucun appel soit modifié.

**La clé est la chaîne française elle-même.** Conséquence voulue : une chaîne
absente du dictionnaire reste en français au lieu d'afficher un identifiant
technique. Une traduction incomplète dégrade doucement.

Quatre points à ne pas défaire :

1. **Le dictionnaire est incorporé** (`window.HSTAT_I18N`), jamais chargé par
   requête : le bilingue doit fonctionner hors ligne. Aucune API de traduction —
   elle exigerait une connexion, coûterait à l'usage, et traduirait mal le
   vocabulaire statistique.
2. **Un `MutationObserver` rattrape le contenu rendu après la bascule.** Sans
   lui, seule l'interface initiale serait traduite : notifications, tableaux et
   sorties Shiny resteraient en français.
3. **Le retour au français restitue le texte d'origine**, conservé sur le nœud
   (`__hstatFr`). Une traduction inverse par dictionnaire perdrait les accents
   et confondrait deux termes traduits pareil.
4. **Seules les correspondances exactes et complètes sont remplacées**, et un
   élément portant `data-hstat-notranslate` est ignoré : les données de
   l'utilisateur ne doivent jamais être traduites par morceaux.

#### Ce qui est traduisible, et ce qui ne l'est pas

La couverture se mesure sur les **libellés atteignables** : ceux qui existent
dans le DOM comme **texte entier d'un nœud** — libellé de widget, titre
d'onglet, titre de boîte, bouton, notification. Ce sont les seuls que le
traducteur du navigateur peut remplacer.

**904 sur 904, soit 100 %** (contre 580 auparavant).

Le dépôt compte par ailleurs ~3 300 autres chaînes françaises. Les traduire une
à une serait du travail perdu : ce sont des **fragments assemblés à
l'exécution**, qui n'apparaissent jamais comme chaîne complète dans la page. Ils
relèvent de `tr()` et `trf()`, côté R. Mesurer la couverture sur eux donnerait
un chiffre juste et sans signification.

Le plafond de poids vit désormais dans `HSTAT_I18N_KO_MAX` : il était écrit en
dur dans **deux** tests, même valeur recopiée — deux chiffres qui ne se parlent
pas finissent par diverger. Il est passé de 60 à 120 Ko, la couverture complète
portant le dictionnaire de ~53 à 79 Ko (26 Ko compressés, ce qui transite
réellement).

#### Le dictionnaire élague ses clés — la recherche doit le faire aussi

`hstat_i18n_load()` applique `trimws()` à ses clés, et c'est juste : une entrée
de CSV ne doit pas dépendre d'un blanc invisible. Mais `tr()` cherchait la
chaîne **telle quelle**. Conséquence non voulue : **toute chaîne bordée
d'espaces était intraduisible**, sans un mot.

Trente-huit gabarits étaient dans ce cas. Ce sont des fragments de phrase
assemblés par `paste0` — l'espace y sépare deux morceaux, il relève de la mise
en forme et jamais du texte. Ils restaient en français au milieu d'une interface
anglaise, **et le dictionnaire les contenait pourtant**.

`tr()` cherche donc sur la chaîne élaguée et rend l'espacement d'origine autour
de la traduction. L'espacement est de la présentation : on le retire pour
chercher, on le remet pour rendre. Un test vérifie qu'il ressort **à
l'identique**, jamais normalisé, et qu'une chaîne inconnue ressort intacte.

Détail d'implémentation : l'espacement **final** se prend par mesure
(`nchar(sub("[[:space:]]+$", "", x))`), pas par expression régulière — un `sub`
gourmand rendrait la chaîne entière.

Corollaire sur la **mesure** : compter la couverture en comparant les chaînes
brutes aux clés élaguées annonçait 38 manquantes que l'application traduit. Une
métrique doit modéliser le mécanisme qu'elle mesure, sinon elle décrit un autre
programme. Couverture réelle des chaînes passées à `tr()`/`trf()` : **263 sur
263**.

#### Corriger le français avant de le traduire

Une faute traduite se fige : elle devient une clé du dictionnaire, et la
corriger ensuite casse la correspondance. Les 55 corrections de français —
accents manquants dans les modules récents (« Memo enregistre », « etiquettes
deja posees »), et typographie (« Erreur: » pour « Erreur : », « succès! » pour
« succès ! ») — ont donc précédé la traduction.

Prudence nécessaire : le balayage des mots sans accent remonte aussi des
**identifiants** (`acp_resultats`, `donnees mixtes|afdm`) et des commentaires du
script de reproductibilité. Les corriger casserait des clés. Seuls les libellés
**affichés** ont été touchés, un par un.

#### `getParseData()` compte en octets, `substr()` en caractères

Le piège le plus coûteux de tout le chantier de traduction, et le plus
silencieux. L'outil qui convertit `paste0("texte ", x)` en `trf("texte %s", x)`
localise l'appel par l'analyseur de R, puis découpe la ligne à ces colonnes.

Or `getParseData()` rend des colonnes en **octets**, et `substr()` découpe en
**caractères**. Le décalage vaut le nombre d'octets surnuméraires de la ligne —
donc **nul tant qu'elle est en ASCII**. L'étendue extraite débordait sur la
virgule suivante, `str2lang()` levait « unexpected `,` », et l'appel était
sauté sans un mot.

Conséquence : l'outil échouait sur **toute ligne accentuée**, c'est-à-dire
exactement sur le français qu'il était censé traiter. Il annonçait 15
conversions là où il y en avait 146, et rien ne le disait — un outil de mesure
qui ment sur ce qu'il n'a pas vu. Corrigé, il en trouve **131** de plus, et la
couverture passe de 94,4 % à 96,6 %.

Règle : dès qu'on découpe une ligne source aux positions de `getParseData()`,
passer par `charToRaw()` / `rawToChar()`. Le `nchar()` d'un fichier source
français n'est jamais son nombre d'octets.

Deuxième piège du même outil : `strsplit("", "\n")` rend `character(0)`,
qu'`unlist()` fait disparaître. Redécouper les lignes réécrites supprimait
ainsi **toutes les lignes vides** des douze fichiers — un diff de plusieurs
milliers de lignes pour 131 conversions réelles. C'est `git diff --numstat` qui
l'a montré, avant tout test.

#### Ce que le modèle écrit, aucun dictionnaire ne le traduira

La réponse d'un modèle de langue est du **texte affiché** — mais elle n'existe
pas quand la page se construit, et le traducteur du navigateur ne remplace que
des correspondances connues. Trois invites imposaient « en français » **en
dur** : un utilisateur anglophone recevait une interprétation entière en
français, sans un mot d'avertissement.

C'est la plus grosse trace de français qui restait, et la seule qu'une mesure
de couverture du dictionnaire **ne peut pas voir** — elle ne mesure que ce qui
est écrit dans les sources.

`hstat_ai_consigne_langue()` (`Utils.R`) rend la consigne à insérer dans
l'invite, d'après `hstat_langue_session()`. Trois sites la prennent :
l'interprétation des résultats (invite et message système) et le livre de codes
de l'atelier CAQDAS — dont les libellés deviennent des **données** du projet, et
doivent donc suivre la langue de qui code.

Hors session Shiny la valeur par défaut reste le français : les fonctions
d'invite restent pures et testables, et aucun appel existant ne change de
comportement.

Même famille pour les **info-bulles de plotly** (`hovertemplate`) : elles ne
sont ni un nœud de texte ni un attribut HTML, le traducteur du navigateur ne
les voit pas. Elles passent par `tr()` côté serveur.

#### Une sortie déjà calculée suit le changement de langue

La langue vivait dans `session$userData`, qui **n'est pas réactive** : un
tableau, un verdict, une note composés par `trf()` en français restaient en
français après le passage à l'anglais, tant qu'aucune de leurs entrées ne
bougeait. Les gabarits étaient pourtant au dictionnaire — « Dernière mise à
jour : %s », « Rendement exprimé en %s » —, ce qui rendait le défaut
introuvable par la mesure de couverture.

`session$userData$langue_rv` porte le même état sous forme réactive, et
`hstat_langue_session()` n'en prend la dépendance **que pendant le calcul d'une
sortie** (`shiny::getCurrentOutputInfo()` n'y est pas `NULL`). Un observateur
ne la prend pas : relancer à chaque bascule ceux qui composent du texte
réafficherait leurs notifications et repasserait leurs mises à jour de champs.
Le test vérifie les deux moitiés — la sortie passe à « Cancel », l'observateur
ne s'est exécuté qu'une fois.

Une sortie cachée reste suspendue, comme toute sortie Shiny : elle se recalcule
dans la nouvelle langue quand on revient sur son onglet. La mesure au navigateur
doit donc **revisiter** les onglets après la bascule — lire ceux qu'on a
quittés ferait croire que le correctif ne marche pas.

#### Une clé à double espace ne se rencontre jamais

Le traducteur replie les blancs internes du nœud de texte **avant** de chercher
(`replace(/\s+/g, " ")`) : c'est ce qui rend traduisibles les phrases que Shiny
sérialise sur plusieurs lignes. Une clé du dictionnaire qui porte elle-même deux
espaces de suite ne peut donc **jamais** correspondre — elle est là, et elle ne
sert à rien. Trouvé sur la formule de conservation de la matière
(`HSTAT_DOSE_FORMULES`), restée en français en anglais : la double espace est
retirée de la source **et** de la clé.

#### Le test de couverture lisait les libellés, pas les options

Mesuré au navigateur, page rendue en anglais : **251 textes français**. Trois
familles, et une seule était vue par la suite :

| Famille | Nombre | Pourquoi rien ne le voyait |
|---|---|---|
| options de liste (`choices = c("Libellé" = "valeur")`) | 79 + ~100 | le test lisait le libellé du widget, jamais ses choix |
| paragraphes d'aide mêlant texte et balisage | 62 | l'entrée doit être le HTML **entier** de l'élément, que rien ne relevait |
| sorties composées par `trf()` | une dizaine | voir ci-dessus : la langue n'était pas réactive |

Les paragraphes ressortaient parfois **à moitié traduits** — « Choisissez un
facteur à *fixer* and a factor to *tester* » : les morceaux courts coupés par
une balise trouvaient chacun une entrée, la phrase entière aucune. C'est le
remplacement d'élément (`traduireHtml()`) qui règle le cas, à condition que le
dictionnaire porte la **version française d'origine** de l'élément.

D'où la méthode de capture, qui vaut d'être écrite : rendre la page en
**français**, mémoriser le HTML de chaque élément dans une `WeakMap` (sans
toucher au DOM — un attribut ajouté changerait le HTML de tous ses ancêtres, et
donc leurs clés), basculer en anglais, et relever les éléments qui portent
encore du français. On ne remonte d'un élément en ligne à son parent que si ce
parent ne contient que des éléments en ligne : sinon un `<small>` remonte à toute
la boîte.

Les morceaux isolés (« dans », « négative », « et nommé ») **n'entrent pas seuls
au dictionnaire** : un mot court est une valeur de données plausible, et c'est
l'entrée du paragraphe entier qui les couvre.

Un test rend les UI de tous les modules et exige que chaque libellé d'option
français soit au dictionnaire ; il décode les entités à la main plutôt que par
`xml2`, absent de la liste de la CI.

#### Un bandeau écrit en morceaux ne se traduit jamais

Signalé à l'écran : en anglais, le bandeau qui décrit la DL50 restait en
français. Il était écrit en **cinq chaînes adjacentes**, que le navigateur fond
en **un** nœud de texte ; le dictionnaire portait les cinq morceaux, et aucun ne
pouvait s'appliquer — c'est exactement la règle « les enfants texte adjacents ne
font qu'un seul nœud », que ce bandeau enfreignait depuis son écriture. Même
défaut sur celui des **doses et dilutions**. Les deux sont écrits d'un seul
tenant, les sept fragments morts quittent le dictionnaire.

Le bandeau **hors-mémoire**, posé sur une douzaine d'onglets, avait l'autre
forme du défaut : son balisage (`<b>…</b>`) était bien une entrée du
dictionnaire, mais il vivait à côté de l'icône, si bien que le balisage du
paragraphe portait aussi celui de l'icône et ne correspondait à rien. Le texte
vit désormais dans **son** `<span>`. Un test vérifie que le texte de chacun de
ces bandeaux est une entrée du dictionnaire ; il échoue sur les quatre avant
correction.

#### Une phrase coupée par une balise n'est plus une chaîne

Le traducteur remplace des **nœuds de texte**. Une phrase mise en forme —
`<b>Toutes fermées</b> — <code>[a ; b]</code>` — n'existe donc nulle part comme
nœud entier : le DOM la coupe en autant de morceaux qu'il y a de balises.
**73 entrées du dictionnaire étaient dans ce cas**, et ce sont précisément les
encadrés d'aide, ceux qui portent le plus d'explications. Elles ne pouvaient
jamais s'appliquer, et restaient en français quoi qu'on fasse.

`traduireHtml()` les traite au niveau de l'**élément** : quand le balisage
entier d'un élément coïncide avec une entrée, il est remplacé d'un bloc.

Traduire plutôt chaque morceau serait pire. Les morceaux courts (« La »,
« ou », « Lancez ») sont ceux qui ressemblent le plus à une valeur de données,
et les écarter par prudence rendrait une phrase à moitié anglaise — « La trial
record opposite is optional ».

**La clé passe par l'analyseur du navigateur avant d'être comparée.**
`innerHTML` est renormalisé à la lecture : guillemets simples devenus doubles,
entités résolues, attributs réordonnés. Comparer la chaîne du CSV telle qu'elle
y est écrite n'aurait presque jamais collé. Le banc d'essai du test normalise de
la même façon, sinon il testerait autre chose que la réalité.

L'ordre compte : le remplacement en bloc vient **avant** la passe sur les nœuds
de texte, dont les clés sont françaises et qui ne voit donc plus rien à faire
dans le sous-arbre remplacé. Le retour au français restitue le balisage
d'origine, conservé sur l'élément (`__hstatFrHtml`).

Cette passe ne consulte pas la liste des termes du fichier, et n'est donc pas
rejouée à son arrivée : un élément dont le balisage entier coïncide avec une
entrée du dictionnaire est un libellé par construction — une donnée ne peut pas
le reproduire.

#### Une classe posée dans le code mais absente de la feuille de style

Piège trouvé à l'audit, et parfaitement silencieux. La classe de l'encadré
d'interprétation était posée sur **dix-sept** `div` de `mod_tests.R` et définie
**nulle part** : l'encadré que le code construisait ne s'est jamais affiché,
l'interprétation sortait au fil du texte, sans rien qui la distingue des
résultats bruts qu'elle commente.

Elle portait en plus un accent (`interprétation-box`) — un identifiant reste
technique, sinon il dépend de l'encodage du fichier de style. Renommée
`hstat-interpretation`, définie dans `hstat-theme.css`.

Un test balaie les classes du préfixe du projet et exige une règle pour
chacune. Le contrôle ne porte **que** sur `hstat-*` : `btn`, `box`,
`col-md-6` viennent de Bootstrap et de shinydashboard, les exiger dans notre
feuille de style ferait échouer le test sur du code sain.

#### La comparaison des clés se fait des deux côtés élagués

`hstat_i18n_load()` élague ses clés **et** en retire les doublons ; `tr()`
cherche sur la chaîne élaguée. Une clé du CSV bordée d'espaces et un appel sans
espace sont donc la **même** entrée.

Conséquence pour tout contrôle : comparer les chaînes brutes signale des
gabarits « absents » qui sont en fait présents. L'audit s'y est laissé prendre
et a failli ajouter quatre doublons. Le test qui garde la couverture des appels
`tr()`/`trf()` élague les deux côtés.

#### Une cellule de tableau n'est pas un libellé

La correspondance exacte ne suffisait pas : une colonne du fichier chargé
valant « Oui »/« Non » — ou « Total », « Normal », « Moyenne » — coïncide **mot
pour mot** avec des libellés d'interface. Constaté à l'écran : passer en anglais
transformait les « Oui » de l'aperçu en « Yes ». L'application réécrivait les
données que l'utilisateur était venu lire ; c'est le pire défaut possible pour
un outil statistique, et il est silencieux.

Règle : dans une cellule `<td>`, on ne traduit **qu'au-delà de
`LONGUEUR_CELLULE` (25) caractères**. Une valeur de données n'est presque jamais
une phrase entière, alors qu'une interprétation l'est toujours. Les en-têtes
`<th>` restent traduits — ce sont des libellés, pas des données.

Le prix est assumé : une interprétation **courte** placée dans une cellule
(« Test exact de Fisher. », 21 caractères) reste en français. C'est la
dégradation douce du point 2 ; l'inverse — altérer une donnée — n'en est pas
une.

#### Le remplacement passe par une fonction, jamais par une chaîne

`String.replace(trouvé, chaîne)` interprète `$&`, `` $` `` et `$'` dans le
**remplacement** comme des références au texte trouvé. Une traduction contenant
ces suites ressortait corrompue. La forme fonction (`replace(net, function () {
return cible; })`) les rend littéralement.

Les deux défauts sont gardés par un test qui **exécute** le traducteur sous
`node` (banc d'essai fournissant le minimum de DOM), pas par une recherche de
chaîne dans le fichier : un test textuel passerait encore si le code changeait
de forme en gardant le défaut. Il a été vérifié comme échouant sur la version
d'avant correction, sur les deux points à la fois.

#### Les termes du fichier ne se traduisent jamais

La règle de longueur ci-dessus est une **heuristique** : elle protège « Oui »
dans une cellule, mais pas un **en-tête** — un `<th>` est un libellé, sauf
quand c'est le nom d'une variable du fichier. Et un tableau ajouté demain
échapperait à toute annotation posée à la main.

On procède donc à l'envers. Le serveur **envoie au navigateur** la liste des
termes qui viennent du fichier — noms de colonnes et modalités qualitatives
(`hstat_i18n_termes_donnees()`, message `hstat-termes-donnees`). Rien de ce qui
figure dans cette liste n'est traduit, où que ce soit dans la page. Un tableau
ajouté plus tard est protégé sans qu'on y pense.

Prix assumé : si une colonne s'appelle « Total », le libellé d'interface
« Total » cesse d'être traduit lui aussi. C'est la dégradation douce ; altérer
une donnée n'en est pas une.

La liste est **bornée** : une colonne de texte libre porte autant de modalités
que de lignes, l'envoyer entière alourdirait la page sans rien protéger d'utile
(une phrase entière ne coïncide pas avec un libellé). D'où `max_modalites` par
colonne et `max_termes` au total.

Un fichier chargé **alors que** la page est déjà en anglais aurait pu voir ses
valeurs traduites avant l'arrivée de la liste : la réception défait puis refait
la passe, sinon la protection n'agirait qu'au rendu suivant.

#### Phrases composées : traduire le gabarit, jamais les arguments

Les ~217 phrases construites par `sprintf()` n'existent nulle part dans le DOM
comme chaîne entière : le traducteur du navigateur, qui ne remplace que des
correspondances complètes, ne peut rien en faire.

`trf(fmt, ...)` (`Utils.R`) traduit **le gabarit** — « %s : %d valeur(s)
modifiée(s) » entre au dictionnaire avec ses marqueurs intacts — puis applique
`sprintf`. Conséquence voulue : **les arguments ne sont jamais traduits**. Ce
sont eux qui portent les données de l'utilisateur. La règle de protection est
ici obtenue **par construction**, pas par précaution.

Deux garde-fous :

- **Les gabarits ne partent pas au navigateur.** `hstat_i18n_json()` les écarte
  (`%[-0-9.]*[sdfgeix%]`) : traduits dans R avant d'exister, ils ne pourraient
  rien remplacer dans le DOM. 30,8 Ko retombent à 20,5. Le motif vise les
  marqueurs de `sprintf`, pas le caractère `%` seul — « % colonne » part
  toujours.
- **Le journal de reproductibilité est exclu.** `hstat_rlog_*` construit du
  **code R** ; traduire ses gabarits produirait un script que R refuserait
  d'analyser, alors que le journal a précisément pour promesse d'être
  exécutable. Un test balaie ses fonctions et échoue sur tout `trf()` qui s'y
  glisserait.

Une traduction fautive peut avoir perdu un marqueur : `sprintf` lèverait alors
« too few arguments » et ferait tomber toute la sortie pour une simple erreur de
dictionnaire. `trf()` retombe sur le français, qui marche.

#### Un libellé se déclare de trois façons, le balayage doit les connaître

Un titre d'onglet ou de boîte s'écrit `tabPanel("Titre", …)`,
`tabPanel(tagList(icon(…), " Titre"), …)` **ou** `title = tagList(icon(…),
" Titre")`. La troisième forme porte à elle seule 76 titres, et l'avoir
oubliée laissait « Supprimer Variable » en français au milieu d'une interface
anglaise — visible à l'écran, invisible à la mesure.

`hstat_i18n_coverage()` ne dit la vérité que si l'on sait quoi lui donner : le
test qui garde la couverture balaie donc les trois formes, plus les libellés
posés sur les widgets (deuxième argument des `*Input`).

Détail : une chaîne écrite `"\u03b1 (err prob)"` dans la source R ressort de
l'extraction **textuelle** avec l'échappement littéral, alors que R affiche
`α`. Le test les écarte — les compter le ferait échouer sur une différence qui
n'existe pas pour l'utilisateur.

#### Un mot ambigu n'entre pas seul au dictionnaire

La clé étant la chaîne française elle-même, un mot qui a **deux sens** ne peut
pas y figurer : « moyenne » vaut *medium* pour une taille d'effet et *mean* en
statistique. Une entrée pour l'un corromprait l'autre — le défaut symétrique de
celui que la restitution du texte d'origine évite déjà.

La nuance est donc portée par la **phrase entière** : quatre phrases complètes
plutôt qu'un gabarit et un adjectif. Un test vérifie que les adjectifs nus
(`moyenne`, `grande`, `petit`…) restent absents du dictionnaire.

En revanche, un mot **non ambigu choisi par le code** (« équiprobables »,
« blocs égaux ») passe explicitement par `tr()` au point d'appel. C'est la
distinction qui compte : `trf()` ne traduit jamais ses arguments *de lui-même*
— c'est ce qui protège les valeurs de l'utilisateur — mais le développeur peut
déclarer qu'un argument est un libellé, pas une donnée.

#### `tr()` doit suivre la session, sinon elle ne fait rien

Le défaut de `tr()` était `lang = "fr"`. Or **aucun** de ses ~250 points d'appel
ne passe `lang` : la fonction rendait donc le français quoi qu'il arrive. Elle
existait, le dictionnaire la servait, les tests la couvraient — en lui passant
`lang` explicitement, ce qui masquait exactement le défaut. Un défaut qui
neutralise sa propre fonction ne se voit nulle part ailleurs qu'à l'usage.

`lang = hstat_langue_session()`, comme `trf()` et `hstat_err_fr()` : la langue
vient de la **session**, jamais d'une option globale — sur un serveur partagé,
une option ferait basculer la langue de tous les utilisateurs. Un test compare
les deux valeurs par défaut, elles ne doivent plus diverger.

#### « faible » : la phrase porte la nuance, l'adjectif ne le peut pas

Même piège que « moyenne », rencontré à l'inverse. « faible » vaut *small* pour
une **taille d'effet** et *weak* pour une **force d'association** ; le mot ne
peut donc pas entrer seul au dictionnaire. Ce sont les deux sites de taille
d'effet (`interpret_manova_effect`, `interpret_permanova_effect`) qui portent
désormais la phrase entière — quatre gabarits chacun au lieu d'un adjectif
interpolé —, ce qui libère « faible » pour son sens d'association.

Le hasard des accords a résolu le cas voisin : la force d'association dit
« modérée » (accord avec *force*), la taille d'effet « modéré ». Deux chaînes
différentes, donc deux entrées légitimes.

#### Les enfants texte adjacents ne font qu'un seul nœud

Le piège le plus coûteux de la traduction des **alertes**, parce qu'il ressemble
à un succès. Dans

```r
showNotification(tagList(icon("x"), " Le résultat a ", n, " valeur(s)"))
```

le navigateur ne voit pas trois morceaux : il fond toute suite de caractères en
**un** nœud, « Le résultat a 3 valeur(s) » — une chaîne qui dépend des données
et qu'aucune clé ne peut couvrir. Mettre « valeur(s) » ou « au lieu de » au
dictionnaire ne sert donc à *rien* : ces morceaux n'existent nulle part comme
nœud. Trois entrées de ce genre ont été ajoutées puis retirées.

Une **balise** coupe le nœud : `tagList(icon(...), " texte fixe")` reste
traduisible par le dictionnaire, et c'est la forme la plus courante. La règle :

> dès qu'une valeur est interpolée **entre** deux morceaux de texte, l'unité
> affichée passe par `trf()`.

Un test balaie `showNotification`, `showModal`, `shinyalert` et `modalDialog` :
il reconstitue l'unité affichée (en distinguant `paste` de `paste0`, dont les
séparateurs diffèrent), la coupe sur les balises, et échoue sur tout morceau
français portant encore un `%s`.

Ce test ne vérifie **pas** que le gabarit est au dictionnaire — c'est le rôle
d'un autre — mais qu'il passe par `trf()`. Un `paste()` qui reconstituerait par
hasard une clé existante passerait sinon pour correct alors qu'il n'est jamais
traduit à l'exécution : le défaut exact recherché.

#### Un attribut n'est pas du contenu

`IGNORE` (SCRIPT, STYLE, TEXTAREA, CODE, PRE, SVG) protège ce qu'une balise
**contient** : le texte tapé dans une zone de saisie, un extrait de code. Le
`placeholder` d'un `<textarea>`, lui, est un **libellé** posé par
l'application. L'écarter avec le contenu laissait en français tous les exemples
de saisie — précisément les endroits où l'exemple *est* l'aide.

D'où `ignorableAttr()`, qui n'honore que l'exclusion explicite
(`data-hstat-notranslate`). Un test le vérifie sur un `placeholder` de
`<textarea>`.

Corollaire sur le contenu d'un `<code>`, lui bel et bien exclu : un exemple de
syntaxe qui y figure ne sera **jamais** traduit par le navigateur. Les blocs
d'aide qui en contiennent passent donc par `tr()`/`trf()` **côté serveur**, où
l'échantillon suit la langue.

#### Une syntaxe montrée est une syntaxe acceptée

Les exemples de sélection de lignes deviennent « 1 to 10 » en anglais. Les deux
analyseurs (`mod_filter.R`, `mod_clean.R`) acceptent donc `to` au même titre que
`à` : sans cela, la traduction enseignerait à l'utilisateur anglophone une
syntaxe que l'application refuse. Un test extrait `parseRowSelection` de l'arbre
syntaxique des deux modules et lui donne les trois écritures.

#### Une seule définition de ce qu'est un gabarit

`HSTAT_I18N_MARQUEUR` sert au filtre du dictionnaire **et** au test. Deux motifs
distincts finiraient par diverger, et l'un des deux mentirait.

Il ne tolère pas l'indicateur d'espace (`% d`), délibérément : « 100 % **de**
valeurs manquantes » n'est pas un gabarit, c'est un libellé où le pour-cent est
suivi du mot « de ». Un motif plus permissif y voyait un marqueur, écartait la
phrase du dictionnaire du navigateur, et la faisait passer pour une traduction
fautive.

Trois familles de texte, trois chemins :

| Texte | Chemin | Pourquoi |
|---|---|---|
| Interface (libellés, onglets, boutons) | dictionnaire côté navigateur | chaîne entière présente dans le DOM |
| Messages d'erreur, verdicts | `tr()` côté **serveur**, même CSV | composés phrase par phrase, donc absents du DOM comme chaîne entière |
| Interprétations **composées** (`sprintf`) | `trf()` côté **serveur**, gabarit dans le même CSV | la chaîne entière n'existe jamais dans le DOM ; seule l'armature est traduite, les arguments passent intacts |

`hstat_langue_session()` lit `session$userData` — **pas une option globale** :
sur un serveur partagé, une option ferait basculer la langue de tous les
utilisateurs dès que l'un change la sienne. La valeur par défaut de
`hstat_err_fr()` l'appelle, ce qui évite de toucher ses ~70 points d'appel.

Détail de typographie : le français met une espace avant les deux-points,
l'anglais non. Un test le vérifie — garder la ponctuation française dans une
phrase anglaise trahirait la traduction.

Un terme identique dans les deux langues (« Exploration ») est une **décision de
traduction**, pas un déchet : il compte dans la couverture, mais
`hstat_i18n_json()` ne l'envoie pas au navigateur où il ne ferait rien.

Piège corrigé : une clé de cache vide levait « attempt to use zero-length
variable name ». Un dictionnaire introuvable est un cas **normal** (paquet non
installé, exécution depuis un dossier quelconque) et ne doit pas empêcher le
démarrage.

`hstat_i18n_coverage()` dit ce qui est couvert et nomme ce qui manque ; un test
échoue si une entrée du menu latéral cesse d'être traduite.

## Dispositifs de malherbologie : du contenu, pas un moteur de plus

`hstat_malherbo_catalog()` (`mod_design.R`) porte cinq dispositifs de la
spécialité — densités croisées, série additive, méthodes intégrées de
désherbage, dose-réponse, efficacité et sélectivité d'un herbicide.

**Ce ne sont pas de nouveaux plans.** Ce sont des **structures de traitements**
posées sur les plans qui existent déjà (factoriel, blocs de Fisher) :
`hstat_design_base()` ramène le dispositif à son plan de base *une seule fois*,
en tête de `hstat_agri_design()`, et tout le reste du moteur l'ignore —
randomisation, carte, export, conseils d'analyse. Écrire un second moteur pour
la malherbologie ferait diverger les deux à la première correction, exactement
comme un second moteur de fusion pour les feuilles Excel. Un test l'interdit.

Ce que la spécialité apporte, c'est le **contenu** : les modalités usuelles, le
modèle à ajuster, et surtout **le piège propre à chaque dispositif**. Un
catalogue qui ne dirait que des noms n'apprendrait rien à qui sait déjà nommer
son essai.

### Le témoin est l'invariant, et il est testé

Chaque dispositif doit porter sa référence, faute de quoi il ne répond pas à sa
propre question :

| Dispositif | Témoin exigé | Sans lui |
|---|---|---|
| Série additive | A0, sans adventice | aucune perte de rendement n'est calculable |
| Dose-réponse | D0, dose nulle | la courbe n'est plus ancrée à l'origine |
| Efficacité / sélectivité | enherbé **et** propre | l'efficacité n'a plus de dénominateur, ou la baisse de rendement ne se distingue plus de la concurrence résiduelle |
| Désherbage intégré | T0 non désherbé | l'efficacité ne se mesure contre rien |
| Période critique | ET **et** PT permanents | le propre porte le dénominateur de toute perte, l'enherbé en borne le maximum ; sans eux, aucune des deux courbes n'est ancrée |
| Date et fréquence | T0 **et** TP | « aussi bien que le propre » ne se teste pas sans le propre |
| Parcelles appariées, bandes traitées | T0 non traité | rien à quoi comparer |
| Série substitutive | les deux peuplements **purs** | ils sont les dénominateurs de RY<sub>c</sub> et RY<sub>a</sub> ; sans eux, RYT n'existe pas |

Trois dispositifs reposent sur un plan que HStat possédait déjà — parcelles
appariées (`paired`) et bandes croisées (`strip`) — et n'en créent aucun : ils
lui apportent le contenu de la spécialité. Un test le vérifie.

Deux autres pièges sont écrits dans le catalogue et affichés à l'écran : une
dose-réponse doit **encadrer** la réponse (dose nulle *et* dose saturante),
sinon ED90 est extrapolé et non estimé ; et les densités croisées font varier
la densité **totale**, si bien qu'un effet attribué à la compétition peut
n'être qu'un effet de peuplement — c'est la raison d'être de la série additive.

### Les modalités ne contiennent pas de virgule

Le champ de saisie sépare les modalités par des virgules. Une virgule dans un
libellé du catalogue scinderait silencieusement une modalité en deux, et le
plan compterait un traitement de plus. Un test balaie les cinq dispositifs.

Corollaire : le générateur automatique « lettre + début..fin » est **désactivé**
sur ces dispositifs. Leurs modalités ne sont pas une suite (`A0, A1, A2`) mais
des doses et des stratégies ; il les écrasait dès le premier passage.

## Classeur Excel : les feuilles sont des fichiers comme les autres

Un classeur d'enquête porte souvent une feuille par année, par site ou par
vague. `hstat_excel_read_sheets()` les lit en une **liste de tableaux**, qui
part ensuite dans `hstat_merge_frames()` — celui-là même qui fusionne plusieurs
fichiers.

**Ne pas écrire un second moteur de fusion.** Toutes les jointures existantes
(empilement, jointure par clé, intersection…) deviennent disponibles sur les
feuilles sans une ligne de logique supplémentaire, et une correction faite dans
le moteur profite aux deux chemins.

`hstat_excel_sheets()` rend `character(0)` — jamais une erreur — pour tout ce
qui n'est pas un classeur lisible : elle alimente une sortie Shiny, où une
erreur ferait tomber tout le panneau de chargement.

Une feuille vide ou illisible est **écartée et nommée**, pas fatale : sur un
classeur de douze feuilles, une seule mal formée ne doit pas bloquer les onze
autres.

`hstat_excel_compat()` compare les colonnes et **conseille** : mêmes colonnes →
empilement, colonnes communes partielles → jointure par clé, aucune colonne
commune → ni l'un ni l'autre (et l'on suggère de vérifier les en-têtes).
L'utilisateur n'a pas à deviner ce que sa structure de données appelle.

Détail de langue : le moteur parle de « fichiers », c'est son vocabulaire
d'origine. Le message est retraduit en « feuilles » à l'affichage — lire
« 3 fichiers » après avoir combiné trois feuilles d'un même classeur est
déroutant.

## Les jeux de données intégrés à R : trois pièges, aucun visible

Demandé à l'écran : « écrire le nom de la donnée et pouvoir le charger sans
problème ». La fonctionnalité tient en un champ de texte et un bouton — et
c'est le « sans problème » qui demande tout le travail, parce que les trois
pièges sont muets.

`hstat_donnees_r()` (`R/utils.R`) est la porte unique. Le module ne calcule
rien : la règle du dépôt, et elle a ici une raison propre — un jeu chargé de
travers rend un tableau complet et faux.

### 1. Le nom du jeu n'est pas le nom du fichier de données

Le catalogue de R écrit `beaver1 (beavers)` : l'alias est `beaver1`, le
**fichier** `beavers`. Et `data(list = "beaver1")` ne crée **rien** — il se
contente d'un **avertissement**. Mesuré : **18 des 104 entrées** de `datasets`
sont dans ce cas (`BJsales.lead`, `beaver1`, `beaver2`, `euro.cross`, `fdeaths`,
`freeny.x`, les six `state.*`…). Un chargeur qui passerait l'alias à `data()`
refuserait donc un nom que le catalogue affiche, sans lever.

On charge par le **fichier**, on relève l'objet par son **alias**. Un fichier
qui crée plusieurs objets sans qu'aucun porte l'alias est **nommé** plutôt que
deviné — il y en a sept dans `datasets` (`state` en crée à lui seul **sept**).

### 2. La plupart de ces jeux ne sont pas des `data.frame`

Mesure sur `datasets` : **35** data.frame, **23** séries temporelles, **8**
matrices, **6** tables de contingence, **10** vecteurs nommés, **2** matrices de
distances, **3** listes de covariance. Les refuser reviendrait à refuser les
deux tiers du catalogue, c'est-à-dire à ne pas rendre le service demandé.

Ils sont donc convertis, et **la conversion est annoncée** :

| Classe | Ce qu'on en fait |
|---|---|
| `ts` / `mts` | colonnes `Temps`, `Annee`, `Periode` (si la fréquence > 1) puis les valeurs |
| `table`, tableau > 2 dimensions | format long : une ligne par croisement, effectif en `Freq` |
| matrice, `dist` | tableau, noms de lignes déplacés en colonne |
| vecteur nommé | une colonne de valeurs, une colonne de noms |
| liste de composantes de même longueur | tableau |

**La branche `ts` passe AVANT le test `is.matrix`.** Une série multiple *est*
une matrice : la prendre pour telle perdrait son temps, c'est-à-dire la seule
variable qu'une série temporelle apporte. C'est la colonne `Temps` qui sépare
les deux codes dans le test.

**`Annee` et `Periode` sont exacts, pas devinés** : ils se déduisent de la
fréquence déclarée par la série. À fréquence 1 ils ne diraient rien de plus que
`Temps`, et ne sont donc pas posés.

**Les noms de lignes sont une variable.** `mtcars` porte les modèles de voiture
en noms de lignes, et HStat n'a aucune notion de nom de ligne : sans cette
colonne, l'identité des individus est **perdue au chargement**.

Résultat mesuré : **101 des 104** entrées de `datasets`, et **758 des 804**
livrées par l'ensemble des paquets installés, deviennent un tableau exploitable.

### 3. Ce qui ne se convertit pas est nommé

Les trois listes de covariance (`ability.cov`, `Harman23.cor`, `Harman74.cor`)
ne sont pas des tableaux d'observations. Le refus **cite les composantes et
leurs longueurs** (`cov : 36, center : 6, n.obs : 1`) plutôt que de rendre un
tableau bancal ou un vide sans motif.

**Et il n'y a pas de repli par `as.matrix()` sur tout objet à deux
dimensions**, alors qu'il gagnerait quatre jeux. Mesure :
`as.matrix(Matrix::wrld_1deg)` **densifie** la matrice creuse — « allocating
vector of size 1.7 GiB ». Shiny sert toutes les sessions depuis un seul
processus R : ces 1,7 Go figeraient l'application pour tout le monde, pour
quatre jeux qui ne sont pas des tableaux d'observations. Les 46 refus restants
sont 27 listes hétérogènes, 6 graphes, 3 environnements, 6 matrices creuses et
4 objets spatiaux.

### `parent = globalenv()`, et surtout pas `emptyenv()`

Six fichiers de données des paquets installés ici sont des **scripts R** que
`data()` **évalue** au lieu de les désérialiser (`Matrix::CAex`,
`gmp::Oakley1`…). Dans un environnement clos, rien ne résout et le chargement
tombe sur « could not find function "stopifnot" ». C'est l'environnement que
`data()` suppose.

Ce n'est pas en contradiction avec le bac à sable des formules, qui est clos
pour une autre raison : il évalue une **saisie de l'utilisateur**, pas un
fichier livré par un paquet installé.

### Le chargeur rend la MÊME forme que `hstat_load_data()`

`mode`, `con`, `table`, `full_nrow`, `full_ncol`, `full_na`, `is_sampled`,
`kind`, `size`. C'est ce qui permet au serveur de traiter les deux sources par
les **mêmes affectations** — deux jeux d'affectations auraient fini par
diverger, et c'est la copie oubliée qui ment. Même procédé que
`hstat_rdt_table_prete()` face à `hstat_rdt_table()`. Un test compare les deux
listes de champs.

`size` vaut `NA`, jamais `0` : rien n'est lu sur disque, et `0` se lirait
« fichier vide ».

### C'est la quatrième porte d'import, donc la quatrième purge

Charger un jeu intégré est un **import** : sans `.hstat_purger_session()`, les
résultats, les sélections de variables et le journal du fichier précédent
survivraient à un jeu qui n'a aucune colonne en commun avec lui. Le test qui
gardait les trois portes en garde désormais **quatre**.

Le fichier déjà choisi n'est en revanche **pas** neutralisé : l'utilisateur peut
vouloir y revenir, et « Charger » comme la combinaison de feuilles restent des
gestes explicites. C'est la différence avec le bouton « Réinitialiser », qui
efface tout par définition.

### « Vouliez-vous dire » : la distance d'édition, pas `agrep`

`agrep()` a été essayé d'abord — et **ma première mesure était fausse**, dans le
sens rassurant comme toujours. J'avais écrit qu'il ne trouvait pas « iris » sur
la saisie « irs », après avoir lu les **quatre premiers** d'une liste de
**dix-huit**. Il le trouve. Ce qu'il ne fait pas, c'est **classer** : il rend ses
correspondances dans l'ordre du catalogue, si bien qu'« iris » sort au **rang
12** et n'atteint jamais les six proposées — lesquelles étaient
« AirPassengers, HairEyeColor, InsectSprays, UCBAdmissions,
USPersonalExpenditure, UScitiesD ».

(La `max.distance` fractionnaire est arrondie **au-dessus** : 0,1 × 3 = 0,3
autorise déjà une modification. C'est vérifié, pas supposé — j'avais d'abord
écrit l'inverse.)

La distance d'édition (`adist`) place « iris » en **tête** sur les cinq saisies
essayées, et le plafond suit la longueur de la saisie : une tolérance fixe
accepterait n'importe quoi sur un nom de trois lettres. L'assertion porte donc
sur les six **affichées** et sur le **rang** — une assertion écrite sur « il ne
trouve pas » ne gardait rien, puisqu'elle était simplement inexacte. **C'est la
cinquième fois dans ce dépôt qu'une mesure tronquée mène à une conclusion
fausse.**

La recherche par sous-chaîne est **littérale, casse retirée des deux côtés** :
`grepl(fixed = TRUE, ignore.case = TRUE)` **ignore l'argument en avertissant**,
une fois par appel — et un avertissement permanent en console finit par masquer
ceux qui comptent. Littérale aussi parce que la saisie vient de l'utilisateur :
« air( » ferait lever un balayage par motif.

La casse est rattrapée à l'identique pour le nom lui-même : qui écrit « Iris »
veut « iris », et le refuser sur une majuscule serait exactement le
« problème » que ce chemin existe pour éviter.

#### Les deux familles de suggestions se classent ENSEMBLE

Trouvé par les deux seuls échecs de la suite dans un conteneur où d'autres
paquets étaient installés. Mises bout à bout — sous-chaînes d'abord —, les
suggestions plaçaient « Affairs » (AER) devant « iris » sur la saisie « irs » :
il *contient* « irs », alors que « iris » n'est qu'à une lettre. Les deux
familles sont désormais classées par distance d'édition, et à distance égale
par l'**ordre du catalogue**, qui range `datasets` en tête : « iris » et « rs »
(tseries) sont tous deux à une lettre, et départager par la longueur proposait
d'abord le jeu d'un paquet installé en plus.

Le test du jeu `iris` exigeait de même **aucune** note, alors que `locfit` livre
aussi un `iris` et que la note des homonymes est alors juste. Il proscrit
désormais les notes de **conversion**, ce qu'il gardait vraiment : un test qui
dépend des paquets installés échoue sur l'environnement, pas sur le code.

### `make.unique` laisse la PREMIÈRE occurrence intacte

Défaut trouvé dans ma propre garde, et il est instructif : la garde annonçait
empêcher la collision et ne l'empêchait pas.
`make.unique(c("Nom", "Nom", "x"))[1]` rend **« Nom »** — le nom nu — et un
tableau portant déjà une colonne `Nom` en ressortait avec **deux** colonnes du
même nom, où toute lecture par nom rend la première sans qu'on sache laquelle.
Le nom candidat passe donc **en dernier**, et c'est le dernier élément qu'on
relève : `make.unique(c("Nom", "x", "Nom"))` rend « Nom.1 ». Le test épingle le
piège **et** le remède.

### `%||%` ne rattrape pas `NA`, et `cat[NA, ]` fabrique une ligne entière

Défaut trouvé en essayant les valeurs dégénérées, et c'est la forme la plus
coûteuse : un refus **plausible et faux**, qui accusait le paquet.

`as.character(NULL)[1]` vaut `NA_character_`, que `%||%` laisse passer puisqu'il
ne connaît que `NULL`. Ensuite `nzchar(NA)` vaut **TRUE** — le NA traversait donc
la garde de champ vide. Et `cat$Nom == NA` ne rend pas zéro ligne : c'est un
masque **tout-`NA` de la longueur de la table**, qui rend donc **autant de lignes
fantômes que la table en compte** — 104 mesurées sur `datasets` —, toutes
remplies de `NA`. `nrow(sel)` n'était pas nul, le résolveur croyait avoir trouvé
un jeu, et l'utilisateur lisait :

> Le jeu « NA » est annoncé par le paquet NA mais n'a pas pu être chargé.
> Vérifiez l'installation de ce paquet.

… là où son champ était simplement vide. Deux remèdes, tous deux nécessaires :
`.hstat_dr_texte()` ramène `NULL`, `NA` et le vecteur vide à la chaîne vide — la
seule valeur que la garde voit —, et l'indexation passe par **`which()`**, qui
laisse tomber les `NA` au lieu d'en faire une ligne. Le test épingle les deux
pièges (`nzchar(NA)` et la ligne fantôme) et les six saisies dégénérées.

### Le catalogue est construit sur demande, et il ne porte pas de jeton de session

Parcourir les index de données de tous les paquets installés coûte **0,3 s**
pour 804 jeux — et ne sert à rien à qui connaît le nom qu'il veut. Le tableau
n'est donc construit qu'à la demande (`req(isTRUE(input$rDataShowCat))`), et
retenu ensuite : un second affichage est instantané (0,003 s mesuré).

Contrairement au cache d'agrégations, il **ne porte pas de jeton de session** :
les paquets installés sont une propriété du **processus**, et deux sessions du
même processus voient le même catalogue. C'est juste, et c'est la seule fois
dans ce dépôt où un cache partagé l'est.

### Le parcours au navigateur : un défaut inventé, un défaut réel

Fait après coup, et il valait les deux passages.

**Ce qu'il a confirmé**, sur douze saisies : les six conversions annoncées, la
casse rattrapée, `paquet::jeu`, la suggestion sur une faute de frappe, le refus
nommé d'`ability.cov`, le champ vide, une saisie hostile (`air(`) — **douze sur
douze**, l'aperçu portant bien la colonne « Nom » et « Mazda RX4 », le catalogue
construit à la demande (zéro ligne avant la case, dix après), **zéro erreur de
page**, et l'onglet qui reste sur « Chargement ».

**Le défaut inventé.** Ma première sonde annonçait un bandeau de succès **vide**
sur les quatre chargements réussis, alors que les refus s'affichaient. Elle
dormait 4,5 s en dur — trop peu pour un chargement qui purge la session et
reconstruit les sélecteurs de vingt et un modules. Le DOM lu ensuite portait la
phrase entière, visible, 1018 × 58 px. **C'est la première fois dans ce dépôt
qu'une mesure fautive crie au loup au lieu de rassurer** — et la règle en sort
inchangée : on attend ce qu'on veut voir, on ne dort pas.

**Le défaut réel, que seule la mesure du temps pouvait montrer.** Un chargement
réussi prend **2,5 à 3,6 s**, et le clic ne donnait **aucun signe** pendant ce
temps — là où le chargement d'un fichier affiche sa barre depuis toujours. Deux
chemins d'import qui répondent différemment au même geste, c'est l'utilisateur
qui clique deux fois. Une barre couvre désormais les deux étapes (« Recherche du
nom », « Remise à zéro de la session », « Préparation »), vérifiée à l'écran.

**`Progress$new()` et non `withProgress()`**, pour deux raisons. Un seul
indicateur couvre les deux étapes, là où deux `withProgress` successifs en
afficheraient deux. Et surtout `withProgress` évalue son expression **dans une
fonction** : le `return(invisible(NULL))` du refus en sortirait sans quitter
l'observateur, et le chemin de succès s'exécuterait sur un refus — exactement le
piège déjà documenté pour `renderPlotly`. La fermeture passe par `on.exit()`,
qui joue sur les deux sorties, `return()` compris.

Note de méthode sur la sonde elle-même : le guetteur de barre appelle
`page.evaluate` toutes les 250 ms, et cette contention a fait ressortir un
premier chargement à **32 s**. Ce chiffre n'est pas celui de l'application — la
mesure sans guetteur donne 3,6 s sur le même démarrage à froid. Un instrument
qui perturbe ce qu'il mesure doit être dit, sinon c'est le chiffre qu'on retient.

### Un libellé coupé par une balise n'est plus une chaîne

La règle déjà écrite pour les encadrés d'aide, appliquée en écrivant ce bloc :
le DOM fond toute suite de caractères adjacents en **un** nœud, si bien qu'une
phrase écrite en trois morceaux n'existe nulle part comme chaîne entière et
qu'aucune entrée du dictionnaire ne peut la couvrir. Chaque libellé de ce bloc
est donc écrit **d'un tenant** — et les vingt-neuf chaînes ajoutées (vingt-une
par `tr()`/`trf()`, huit libellés d'interface) sont au dictionnaire.

## Un fichier statique servi sous un nom inchangé reste en cache

`hstat_asset()` estampille la feuille de style et les scripts de la version :
`hstat-theme.css?v=0.36.1`. Sans cela, le navigateur garde la version qu'il a
déjà — l'application est mise à jour sur le serveur, et l'utilisateur continue
de voir **l'ancienne mise en page** sans qu'aucun message ne le lui dise. Le cas
s'est présenté sur téléphone, où l'on ne sait même pas comment forcer un
rechargement.

L'estampille est la **version**, qui monte à chaque modification (règle du
dépôt) : le fichier est donc retéléchargé exactement quand il le faut, et mis en
cache le reste du temps. Un horodatage le ferait retélécharger à chaque
démarrage ; une valeur figée, jamais.

Un test barre tout appel direct à `"hstat-theme.css"`, `"hstat-session.js"` ou
`"hstat-i18n.js"` : c'est celui qu'on oublie qui garde l'ancien fichier.

## Responsive : rien ne disparaît, rien n'est coupé

Règle de conduite : ce qui ne tient pas en largeur se **replie** (colonnes
empilées) ou **défile dans son propre conteneur** (tableaux larges) — jamais
hors de la page. `.wrapper { overflow: hidden }` fait qu'un débordement n'est
pas rattrapable : la colonne est perdue, et **rien ne le signale**.

Toutes les règles vivent dans `www/hstat-theme.css`, section « RESPONSIVE ».
Elles étaient auparavant réparties entre la feuille de thème et un
`tags$style()` de `UX.R` ; un test échoue désormais sur tout `@media` réintroduit
dans `UX.R`, parce que deux endroits finissent par se contredire — et c'est
exactement ce qui s'était produit.

### Le défaut : 70 px de barre latérale posés sur le contenu

L'escamotage de la barre était écrit `translate(-230px, 0)`, la valeur
d'AdminLTE, alors que HStat déclare `dashboardSidebar(width = 300)`. Les 70 px
de différence restaient **par-dessus** le contenu sur tout écran de moins de
991 px : « Charger données » s'affichait « er données », sur **tous** les
onglets. Constaté sur un iPhone SE.

`translate(-100%, 0)` ne dépend d'aucun chiffre : la largeur peut changer,
l'escamotage suit. Un test barre le retour de tout pixel en dur.

Corollaire : ouverte, la barre se **pose** sur le contenu au lieu de le pousser.
Pousser de 230 px un contenu qu'elle recouvre sur 300 le décalait sans le
dégager — on perdait le bord gauche *et* le bord droit.

### Escamoter avec `transform` seul ne suffit pas

Trois règles déplacent la barre latérale, chacune avec **sa** valeur : celle
d'AdminLTE (−230 px, la largeur de *sa* barre), celle que shinydashboard injecte
pour `width = 300`, et celle du mode replié. Il suffit qu'une seule l'emporte
pour que la barre revienne **à moitié** sur le contenu — signalé à l'écran deux
fois, dont une dans un contexte (iframe SyGNAR sur téléphone) que la mesure
locale ne reproduisait pas.

D'où **deux mécanismes indépendants** : `left: -100%` *et*
`transform: translate(-100%, 0)`. `left` ne dépend d'aucun `transform` ; un
`transform` résiduel ne peut alors qu'éloigner la barre davantage, jamais la
ramener. Le défaut change de nature : au pire elle est trop cachée, jamais à
moitié posée sur le texte.

L'état **replié** (`sidebar-collapse`) vaut à **toute largeur**, hors de toute
media query : le repli ne connaît pas de largeur. Et la variante `sidebar-mini`
d'AdminLTE laisse un rail d'icônes de 50 px — le menu de HStat n'a pas d'icônes
seules, ce rail poserait des puces muettes sur le texte.

### Sur téléphone, le menu est un tiroir

Ouvert, il recouvre le contenu — c'est le comportement voulu d'un tiroir. Encore
faut-il qu'il se **referme** : on ouvre le menu, on choisit un onglet, et sans
cela il reste posé sur les résultats qu'on venait lire, le bouton qui le
fermerait étant lui-même recouvert. Il se referme donc au choix d'une entrée et
au premier contact avec le contenu.

Les événements passent par **jQuery** (`$(document).on`), jamais par
`addEventListener` : c'est la règle déjà apprise sur les événements de Shiny.

### Un conteneur flex en colonne réduit ses enfants à leur contenu

`.mv-layout` passait en `flex-direction: column` sous 1100 px, en gardant
`align-items: flex-start` : les deux colonnes se réduisaient alors à la largeur
de leur **contenu**. Le catalogue tombait à 285 px dans une fenêtre de 800, et à
**24 px** sur téléphone — un mot par ligne. Sous 1100 px l'empilement se fait
donc en **blocs**, dont la largeur ne se discute pas.

### Trois détails qui ne se voient qu'à l'usage

1. **`word-break: break-word` casse à l'intérieur des mots.** Posé sur `.btn`
   pour éviter qu'un libellé long ne déborde, il écrivait « Browse… » **une
   lettre par ligne**. `white-space: normal` seul suffit : le repli se fait aux
   espaces.
2. **Les marges négatives des `row` de Bootstrap** (−15 px) supposent un parent
   qui les rattrape par 15 px de rembourrage. Le rembourrage resserré du
   téléphone ne les rattrape plus : chaque rangée dépassait sa boîte de 7 px, et
   la boîte se mettait à défiler pour rien. Sur téléphone les colonnes sont de
   toute façon empilées : la gouttière négative n'a plus d'objet.
3. **Les champs sont à 16 px sur téléphone.** En dessous, Safari iOS **zoome**
   dès qu'on touche un champ, et la page reste zoomée : l'utilisateur se
   retrouve avec une interface coupée sans avoir rien demandé.

L'en-tête, lui, n'est pas amputé : ce sont des commandes, pas de la décoration.
Il est resserré (100 px de haut au lieu de 300 sur 667), et tout y reste.

## Messages d'erreur : jamais du R brut

`hstat_err_fr()` (`Utils.R`) traduit les erreurs de R en français. Toute erreur
montrée à l'utilisateur passe par là — `showNotification`, `validate(need())`,
colonne « Interprétation » d'un tableau de résultats, texte tracé dans un
graphique. Un test balaie le dépôt et échoue sur tout nouveau
`showNotification(paste("…", e$message))`.

Deux règles dans les traductions de `HSTAT_ERR_FR` :

1. **Cause puis geste.** « Variance nulle » ne suffit pas ; il faut « toutes les
   valeurs sont identiques, choisissez une autre variable ». Un test vérifie que
   chaque traduction contient un verbe d'action.
2. **Le message R d'origine survit**, entre parenthèses. Sans lui, un
   utilisateur qui demande de l'aide n'a plus rien à montrer, et une traduction
   fautive devient indébuggable.

Une erreur non reconnue n'est pas maquillée : elle est annoncée comme *non
traduite*. Présenter un message anglais comme une phrase française serait pire
que de dire qu'il ne l'est pas.

Même logique pour les paquets absents : `hstat_pkg_manquant()` donne la
commande d'installation **et** une analyse de repli déjà disponible.
« Package 'klaR' indisponible. » était une impasse.

### Une erreur d'API se traduit comme une erreur de R

Même règle, autre source. Les trois protocoles d'IA rendaient le message du
fournisseur **tel quel**, en anglais, précédé du code HTTP — précisément ce que
`hstat_err_fr()` existe pour empêcher côté R.

Le cas le plus courant est aussi le plus trompeur. Anthropic répond
**HTTP 400 — « Your credit balance is too low »** : la clé est **valide**, c'est
la facturation qui bloque. Signalé à l'écran dans ces termes — « malgré ma clé
API ». Qui lit « erreur 400 » cherche une faute de frappe dans une clé
parfaitement bonne, et ne la trouvera jamais.

Le piège de fond mérite d'être écrit noir sur blanc, parce que c'est la question
qu'on se pose devant le message d'origine : **un abonnement grand public (Claude
Pro ou Max, ChatGPT Plus…) ne donne aucun crédit d'API.** Ce sont deux produits
distincts, et le second se paie d'avance sur la console du fournisseur. HStat
n'y peut rien — mais il peut le dire.

**La reconnaissance se fait sur le message avant le code, parce que le code
ment.** Le manque de crédit est un 400 chez Anthropic et un **429** chez
OpenAI — soit le même code qu'un dépassement de cadence, qui appelle pourtant le
geste **inverse** : attendre plutôt que payer. Décider sur le seul code rendrait
donc, une fois sur deux, le conseil contraire à celui qu'il faut suivre. Le test
l'exige explicitement : les deux 429 ne doivent **pas** rendre la même phrase —
sans cette assertion, une fonction qui ignorerait le message passerait toutes
les autres en disant « crédit » partout.

Sept causes sont nommées (crédit, clé refusée, droit manquant, modèle inconnu,
cadence, requête trop longue, panne), chacune avec son geste. Une cause inconnue
n'est **pas** maquillée : phrase neutre et message brut, comme le fait déjà
`hstat_err_fr()` — présenter un message anglais comme une phrase française
serait pire que de dire qu'il ne l'est pas. Et le message d'origine survit entre
parenthèses dans tous les cas.

L'assemblage final (`« … (HTTP 400 — … ) »`) ne passe **pas** par `trf()` :
« HTTP » et les parenthèses n'ont rien à traduire, et trois gabarits de pure
ponctuation encombreraient le dictionnaire sans jamais rien changer à l'écran.

### `<<-` dans un gestionnaire d'erreur, sinon la ligne est perdue

Six analyses (normalité, homogénéité, t-test, Wilcoxon, Kruskal-Wallis,
Scheirer-Ray-Hare) construisaient une ligne de résultat portant
`hstat_err_fr(e)` — puis la **jetaient** :

```r
results_list <- list()
for (var in vars) tryCatch({ ... }, error = function(e) {
  results_list[[var]] <- data.frame(...)      # affectation LOCALE au gestionnaire
})
```

Le `<-` crée une copie dans le cadre du gestionnaire ; la liste de
l'observateur n'est pas touchée. À l'écran, la variable en échec **disparaît
du tableau sans un mot** — et si c'était la seule, l'utilisateur ne reçoit
qu'un « Aucun résultat généré » qui masque la vraie cause (« toutes les
observations portent la même valeur… »). Tout le travail de traduction des
messages était annulé à l'endroit même où il devait servir.

À ne pas confondre avec le cas légitime : `gdf[[fvar]] <- ...` dans les
gestionnaires de comparaisons multiples porte sur une variable **créée dans le
corps du gestionnaire**, que celui-ci renvoie. D'où la règle du balayage : dans
un `error =`/`warning = function(e)`, une affectation à un nom que le
gestionnaire n'a pas lui-même défini doit passer par `<<-`. Un test balaie le
dépôt ; il a été vérifié comme signalant exactement les six sites et aucun des
trois `gdf`. `values` est exclu — `reactiveValues` est un objet à référence,
y écrire depuis un gestionnaire a bien un effet au dehors.

## Persistance de la session

Un verrouillage d'écran ne doit pas fermer l'application. Trois pièces :

1. `session$allowReconnect("force")` dans `app_server.R`. **`"force"` et non
   `TRUE`** : sans lui, Shiny n'active la reprise que derrière un serveur qui la
   gère (Connect, Shiny Server Pro), or HStat tourne le plus souvent en local —
   cas où le besoin est le plus fort.
2. `www/hstat-session.js` : bandeau français, reconnexion à recul progressif,
   reprise immédiate au retour de visibilité / de focus / du réseau, signal de
   maintien toutes les 25 s, confirmation avant fermeture quand des données sont
   chargées.
3. Le voile gris de Shiny est masqué en CSS, sinon il recouvrirait le bandeau.

**Piège vérifié à l'écran : les événements de Shiny sont émis par jQuery.**
`document.addEventListener("shiny:disconnected", …)` ne les voit **jamais** —
le bandeau ne s'affichait pas du tout. Il faut `$(document).on(…)`.

Second piège : le fichier est chargé dans l'en-tête, donc parfois **avant** que
Shiny soit prêt. `Shiny.addCustomMessageHandler` n'existe pas encore et le
gestionnaire est perdu en silence ; on réessaie jusqu'à ce que Shiny réponde.

Le signal de maintien passe en `priority: "event"` : c'est un signal, pas une
entrée. Sans cela il resterait dans `input` et pourrait redéclencher des
observateurs en aval.

### Reconnecter ne suffit pas : la session reconnectée était VIDE

Signalé à l'écran — « lorsque l'ordinateur se verrouille ou passe en veille,
l'application se ferme ». Les trois pièces ci-dessus étaient en place, le
bandeau se reconnectait bien… et sur une page **vide**.

La cause est dans Shiny lui-même, lue dans `shiny.js` et `ShinySession` : la
reprise ouvre un **websocket neuf** qui envoie `init`, donc une **session
serveur neuve** ; l'ancienne est détruite dès la coupure (`wsClosed()` puis
`onSessionEnded`). `allowReconnect("force")` ne garde rien côté R — seul Shiny
Server rattache un websocket neuf à une session existante, par sa couche SockJS.
Données, nettoyage, filtres, résultats : tout repartait de zéro.

On garde donc l'**état**. L'onglet tire une clé (128 bits,
`crypto.getRandomValues`) rangée dans `sessionStorage` et l'envoie en entrée
`hstat_session_cle` ; à la fin d'une session qui porte des données, ses
`values`, `mv_res` et `mv_launch` sont déposés sous cette clé
(`hstat_session_deposer()`, `R/utils.R`), et la session suivante qui la
présente les reprend. `sessionStorage` survit au **rechargement** — y compris
celui qu'un navigateur impose à un onglet gelé pendant la veille — et il est
propre à l'onglet : un nouvel onglet n'hérite de rien.

Mesuré au navigateur, coupure du websocket puis rechargement de l'onglet :
« Mazda RX4 » réaffiché avec le correctif, **absent** sans lui.

Quatre décisions, chacune testée :

1. **La clé est une capacité.** Elle seule donne accès aux données d'une autre
   session : toute forme autre que 32 à 64 caractères `[A-Za-z0-9_-]` est
   refusée **avant** de toucher au dépôt.
2. **La reprise est à usage unique** : l'état quitte le dépôt, deux onglets ne
   se le partagent pas.
3. **Le dépôt est borné**, 24 h (`HSTAT_SESSION_GARDE_HEURES`, option
   `hstat.session.garde.heures`) et 20 sessions (`HSTAT_SESSION_GARDE_MAX`). Un
   onglet fermé pour de bon ne revient jamais : sans borne, un serveur partagé
   garderait les données de chaque visiteur. Ce qui sort est **libéré** — la
   connexion DuckDB se ferme —, pas seulement oublié. Tant que l'état est
   déposé, `onSessionEnded` ne ferme **pas** cette connexion : la fermer
   rendrait l'état repris inutilisable.
4. **Un `reactiveVal` se reprend en l'appelant** (`values$customXLevels`) :
   affecter l'ancien objet brancherait la nouvelle session sur un objet
   qu'aucun de ses observateurs n'écoute.

`resetSignal` n'est **pas** repris : les modules l'observent pour vider leurs
contrôles, et le faire passer de 0 à sa valeur d'avant effacerait les réglages
que la reconnexion vient de renvoyer.

La clé part sur `shiny:sessioninitialized`, pas sur `shiny:connected` : au
second, l'entrée n'est pas encore acceptée. C'est une entrée **ordinaire**,
pas un `priority: "event"` : elle reste dans les valeurs que Shiny renvoie à la
reconnexion, et la session neuve la connaît dès son premier message.

Ce qui ne survit pas, et il faut le savoir : l'état interne propre à un module
(un `reactiveVal` local à son serveur), et tout ce qui vit dans le **processus
R** si c'est lui qui s'arrête — fermer RStudio ou la console ferme l'application,
et c'est voulu.

## Classifications sur paquets optionnels

`klaR` (k-modes), `poLCA` (LCA) et `clustMixType` (k-prototypes) ne sont pas
installés par défaut : ce sont les seules analyses qu'on ne peut ni exécuter ni
tester sur une machine minimale.

D'où la règle : **sortir la statistique de qualité du paquet**.
`hstat_kmodes_pseudo_r2()`, `hstat_lca_entropie()` et `hstat_part_equilibre()`
vivent dans `Utils.R` et sont testées sur des valeurs posées à la main. C'est le
seul moyen de garder ces trois analyses sous contrôle sans pouvoir les lancer.

Elles rendent toutes un verdict à quatre états dont `indeterminable`
(`hstat_seuil_verdict`), et les `switch()` de `app_server.R` traitent ce
quatrième cas explicitement — sinon une partition non calculable serait
affichée comme « peu séparée », ce qui est faux.

## Mise en forme : les données de l'utilisateur cassent le markdown

Un tableau markdown vit sur **une ligne par enregistrement**, et la barre
verticale y sépare les colonnes. Deux caractères le détruisent donc, et tous
deux viennent de vraies données :

- le **retour à la ligne**, omniprésent dans les réponses libres du module
  qualitatif — la ligne se scinde et tout le tableau part de travers ;
- la **barre verticale**, qu'un en-tête de CSV peut porter (`Rendement|t/ha`).

`.hstat_rep_tableau_md()` protège désormais les deux, **y compris dans les noms
de colonnes** — ils ne l'étaient pas, et l'en-tête annonçait alors une colonne
de plus que le séparateur : le tableau ne se rendait plus du tout.

Corollaire : `.hstat_rep_cellules()` doit découper sur les barres **non
échappées** seulement, sinon le rendu HTML réinvente la colonne fantôme que
l'échappement venait d'éviter.

Même logique pour le texte alternatif des figures (`.hstat_rep_alt()`) : un
crochet dans un titre d'analyse fermait le `![...]` trop tôt, l'image n'était
plus reconnue et le markdown brut ressortait dans le document.

## Un curseur qui commence au défaut ne permet que d'agrandir

`HSTAT_LBL_PT_MIN` valait 12, puis 11 — le défaut de ggplot2. Le curseur de
taille des étiquettes partait donc **du** défaut : impossible de réduire. Or
c'est le besoin le plus courant, un nuage de plusieurs dizaines d'individus
voyant ses étiquettes se recouvrir. Le plancher est à **8 pt**, qui reste
lisible sur une figure exportée à 300 DPI.

Le **défaut**, lui, ne bouge pas : c'est toujours celui de ggplot2, l'état
d'origine qu'on doit pouvoir retrouver sans le chercher — et il doit rester
atteignable par le curseur. Un test vérifie les trois à la fois.

## Graphiques interactifs : le polyfill obsolète de plotly

plotly attache une dépendance `typedarray`, polyfill destiné aux navigateurs
sans tableaux typés (IE9). Son code référence `GLOBAL`, variable de Node.js
inexistante dans un navigateur : une `ReferenceError` était levée sur **chaque**
page portant un graphique interactif. Rien ne cassait, mais une erreur
permanente en console masque les vraies.

`hstat_plotly_clean()` retire la dépendance. Le nettoyage est posé sur
**`renderPlotly` lui-même**, pas sur chacun des dix appels : leurs corps
comportent des `return()` qui sauteraient purement et simplement un habillage de
l'expression. `shiny::exprToFunction()` transforme le bloc en fonction — le
`return()` en sort alors normalement, et la valeur passe bien par le nettoyage.

### Un attribut que le type de trace refuse

Même famille, même point de passage. Une trace `bar` n'a pas de `mode` — c'est
un attribut des nuages de points. Quand la conversion en dépose un,
`plotly_build()` avertit puis le jette : le graphique est juste, mais
l'avertissement revient à **chaque** rendu.

`HSTAT_PLOTLY_INTERDITS` liste les couples type → attribut refusé, et
`.hstat_plotly_attrs()` les retire **avant** la construction. C'est la
différence qui compte : un `suppressWarnings()` global étoufferait aussi les
avertissements qui signalent de vrais défauts. Un `mode` légitime, sur un nuage
de points, n'est pas touché — un test le vérifie, et vérifie aussi que
l'avertissement apparaît bien **sans** le nettoyage.

### Une barre absente se nomme

Une efficacité vaut `NA` dès que le témoin est nul : la formule d'Abbott n'est
pas définie. `geom_col()` retire alors la ligne, l'axe garde la place de la
modalité — vide — et le seul signal partait dans la console de R (« Removed 1
row containing missing values »). L'utilisateur voyait un trou.

Le décompte des valeurs hors cadre ne suffisait pas : il ne portait que sur les
valeurs **finies** sortant de bornes fixées à la main. Les modalités sans
valeur calculable sont donc comptées à part et **nommées** — « une valeur
manquante » n'aide pas à la retrouver parmi onze traitements. Chaque `geom_col`
du module porte en conséquence `na.rm = TRUE` : l'interface le dit déjà, la
console n'a pas à le répéter.

## Tests

`tests/testthat/test-hstat.R` est la suite de référence (celle qu'exécute
`R CMD check` via `tests/testthat.R`). Elle **balaie `R/`** — le socle puis
tous les modules — dans un environnement isolé, sans démarrer Shiny. Les
fonctions de calcul pures y sont testables directement ; les serveurs de module
le sont par `shiny::testServer()`, ce que la migration a rendu possible.

Le dossier est balayé, les fichiers ne sont **pas nommés un à un** : quatre
modules l'étaient, et un cinquième portant une fonction de calcul serait resté
invisible — ses tests auraient échoué sur « could not find function », loin de
la cause.

Placer la logique statistique dans `R/utils.R` plutôt que dans un `observeEvent`
la rend testable — c'est le motif suivi par `hstat_ref_test()`,
`hstat_metrics_*()`, `hstat_q_*()`, etc.

Lancer, depuis la racine du dépôt : **`testthat::test_dir("tests/testthat")`**.

Viser `tests/testthat` et non `tests` : testthat considère comme suite tout
fichier dont le nom commence par `test`, y compris `tests/testthat.R`, dont le
`library(HStat)` échoue tant que le paquet n'est pas installé. `R CMD check`,
lui, passe bien par `tests/testthat.R` une fois l'installation faite.

### Environnement de test sans accès à CRAN

CRAN peut être injoignable ; les paquets R sont alors disponibles via apt
(`apt-cache search '^r-cran-'`, ~1130 paquets) :

```sh
apt-get install -y r-cran-testthat r-cran-shiny r-cran-ggplot2 r-cran-dplyr \
                   r-cran-svglite r-cran-openxlsx r-cran-dt
```

`svglite` est indispensable au test d'export image (`ggsave(device = "svg")`) :
sans lui la suite tombe en erreur, alors que rien n'est cassé dans le code.

## Le paquet s'installe, et c'est l'installation qui a trouvé les deux défauts

`R CMD INSTALL` réussit, et `HStat::run_hstat()` sert l'application depuis le
paquet installé — interface complète, `www/` servi, les 19 analyses parcourues
sans une erreur, exactement comme depuis les sources.

### `Imports` ou `Suggests` : la frontière se mesure

`DESCRIPTION` déclarait **102 `Imports`** : `install.packages()` échouait si
**un seul** manquait — alors que l'application est bâtie pour tourner sans, et
le dit (`hstat_pkg_manquant()` donne la commande d'installation *et* une
analyse de repli). Le fichier contredisait le code.

> **`Imports`** = ce sans quoi l'espace de noms ne se charge pas ou l'interface
> ne se construit pas. **`Suggests`** = ce dont une *analyse* a besoin, et dont
> l'absence est déjà annoncée et surmontée.

Mesure, pas estimation : on relève `loadedNamespaces()` en bâtissant `ui` **et
les dix-sept UI de module** — 19 paquets. Réunis aux 22 que le socle importe
par `importFrom` (sans eux la `library()` échoue) et à `stats`, cela fait
**33 `Imports`** et **72 `Suggests`**. `run_hstat()` continue d'installer
*tout* au démarrage : pour l'utilisateur ordinaire, rien ne change.

### Un `importFrom` ne doit jamais nommer un aiguillage

Un nom importé vit dans `imports:HStat`, **cherché avant l'environnement
global** où `hstat_installer_replis_ui()` pose les aiguillages : l'aiguillage
ne pouvait donc jamais gagner. `importFrom(shinyjs, colourInput)` traînait dans
`NAMESPACE`, et shinyjs **ré-exporte** un ersatz devenu caduc — d'où
« colourInput() has been moved to the 'colourpicker' package », qui faisait
tomber **toute** la construction de l'interface.

Le défaut n'existe **que dans le paquet installé** : depuis les sources il n'y
a pas d'environnement d'imports, et l'aiguillage l'emportait. C'est la raison
d'être de cette étape — aucun parcours depuis le dépôt ne pouvait le voir.

### Le compilateur d'octets voit ce que la lecture ne voit pas

`mod_coding.R` appelait `hstat_q_apply_palette(p, palette, low = , high = )`
alors que les paramètres s'appellent `col_low` / `col_high`. R lève « unused
arguments » **à l'appel** : le nuage de mots tombait entièrement dès qu'une
palette autre que « default » était choisie. Jamais au chargement, jamais à la
lecture — seulement sous les doigts de l'utilisateur.

Un test balaie désormais tout appel à une fonction **maison** dont un argument
nommé ne correspond à aucun paramètre (les fonctions à `...` sont hors de
portée, elles absorbent tout). Il a été vérifié comme signalant exactement ce
site avant correction.

### `R CMD check` passe, et c'est lui qui a trouvé sept fonctions fantômes

Lancer, depuis la racine :

```sh
R CMD build --no-build-vignettes --no-manual .
_R_CHECK_FORCE_SUGGESTS_=false R CMD check --no-manual HStat_<version>.tar.gz
```

**`_R_CHECK_FORCE_SUGGESTS_=false` est la clé** : sans lui, le check exige que
les 72 `Suggests` soient installés et refuse de démarrer. C'est ce que font
rhub et CRAN ; le croire bloquant a longtemps fait passer le check pour
impossible ici.

État : **1 avertissement, 2 notes**, tous les trois expliqués plus bas. Point de
départ : 1 **erreur**, 5 avertissements, 3 notes.

#### Sept appels vers des fonctions qui n'existent pas

`glmmTMB::gaussian()`, `binomial()`, `poisson()`, `Gamma()`,
`inverse.gaussian()` — glmmTMB porte ces noms dans son espace de noms **sans
les exporter**, si bien qu'une attribution par `getNamespaceExports()` pouvait
les croire siens. Ce sont les familles de `stats`. Le sélecteur de loi du GLMM
levait « 'gaussian' is not an exported object ».

`emmeans::cld` n'existe pas davantage : enfermé dans un `tryCatch`, il rendait
`NULL` au lieu de lever — **un repli mort**, qui donnait l'illusion d'un filet
de sécurité.

`factoextra::fviz_mfa_biplot` n'existe pas non plus, et l'appel était dans un
`tryCatch(error = NULL)` : **le biplot AFM n'a jamais rien affiché**, sans un
message. Le module traitait pourtant déjà le cas pour l'AFDM — « factoextra n'a
pas de `fviz_famd_biplot`, on superpose » ; l'AFM appelait une fonction
fantôme. Il est composé de la même façon.

Un test balaie désormais **tous** les `pkg::objet` du dépôt et vérifie que
chacun existe. Un paquet absent de la machine est ignoré : le dire quand même
ferait échouer le test sur l'environnement, pas sur le code.

#### Un test qui ne trouve rien doit sauter, pas échouer

48 échecs pour **une seule** cause : sous `R CMD check`, le paquet est
*installé* — `inst/app/` y est aplati en `app/`, `R/` a disparu. Les tests qui
**balaient les sources** n'avaient plus rien à lire, concluaient à l'absence de
ce qu'ils cherchaient, et échouaient.

Vingt et un des quatre-vingts tests concernés n'avaient pas de garde. Le saut
est donc posé dans `.hstat_repo_root()` — **le localisateur, que tous
traversent** — et non dans chacun d'eux : une liste tenue à la main aurait
dérivé au premier test ajouté.

#### Deux défauts que seule l'intégration continue pouvait voir

**`PMCMRplus::dunnTest` n'existe pas.** `dunnTest` est le nom **de FSA**, et le
socle l'appelle correctement ainsi ; deux sites de `mod_tests.R` l'attribuaient
à PMCMRplus, dont la famille s'appelle `kwAllPairsDunnTest` — c'est d'ailleurs
la forme qu'emploient ses voisines immédiates (Conover, Nemenyi), qui lisent
comme elle `mc$p.value`. Le post-hoc de Dunn levait « is not an exported
object ».

Le test qui balaie les `pkg::objet` **saute les paquets absents de la machine**
— sinon il échouerait sur l'environnement et non sur le code. PMCMRplus n'étant
pas installé ici, seule la CI pouvait le voir. C'est le test qui fonctionne
comme prévu, pas une lacune.

**Le test des identifiants dupliqués était instable, à 6,1 % par rendu.**
`tabsetPanel()` numérote ses onglets `tab-<entier au hasard>-<n>`, l'entier
étant tiré entre 1000 et 10000 **à chaque construction**. L'application en rend
trente-quatre : la probabilité qu'au moins deux partagent le même tirage est de
6,1 %. Le test échouait donc environ une fois sur seize, sur un code
parfaitement correct.

Vérifié avant de conclure : passer un `id` explicite à `tabsetPanel()` **ne
change pas** ces ancres — l'`id` nomme la liaison d'entrée, pas les cibles.
J'avais commencé par ajouter huit identifiants sur cette hypothèse ; la mesure
l'a démentie, et ils ont été retirés. Le tirage est interne à Shiny.

Les ancres sont donc écartées du décompte. Ce que le test cherche — les
identifiants que **l'application** déclare deux fois, comme les 108 boutons
homonymes qu'il a trouvés — reste entièrement couvert : aucun d'eux ne porte
cette forme.

#### Ce qui reste, et pourquoi

| Reste | Raison |
|---|---|
| **WARNING** caractères non-ASCII | L'interface est en français : ~9 700 chaînes accentuées. Les échapper en `\uxxxx` rendrait la source illisible. Compromis assumé, pas un défaut. |
| **NOTE** `Suggests` indisponibles | Le conteneur est hors ligne ; 28 des 72 ne s'installent pas. Disparaît sur une machine reliée à CRAN. |
| **NOTE** « no visible global function definition » | Les **aiguillages** que relève le compilateur : `%>%`, `withSpinner`, `colourInput`, `updateColourInput`, `element_markdown`, `ggplotly`, `plotlyOutput` (relevé en 1.67.4, toutes dépendances installées). Ils vivent dans l'environnement global par contrat : le compilateur ne peut pas les y voir. |

Le troisième point se supprimerait en définissant les neuf au premier niveau du
paquet, comme `layout` l'a été. `layout` a dû l'être parce que son nom existe
aussi dans `graphics` et que le compilateur le résolvait là — sept
avertissements « unused argument ». Les autres n'ont pas d'homonyme de base :
la note est cosmétique, la fragilité ne l'était pas.

#### Trois nettoyages que le check a rendus visibles

- **`exportPattern(".")` ne servait à rien.** Le pont recopie depuis l'**espace
  de noms** (`ls(asNamespace("HStat"), all.names = TRUE)`), ce qui atteint les
  aides `.hstat_*` exportées ou non. Le prix, lui, était réel : une fiche de
  documentation réclamée pour chacun des ~240 objets exportés. Seul
  `run_hstat` est exporté désormais — rien n'est caché à l'application,
  seulement à `library(HStat)`.
- **Le socle appelait shiny sans préfixe** et dépendait donc de `importFrom` —
  or `checkboxInput` n'y figurait pas : `hstat_axe_titre_ui()` aurait échoué
  dans le paquet installé sans shiny attaché. 57 appels qualifiés.
- **`.hstat_scope_banner()` était défini dans `UX.R`** et appelé par des UI de
  **module**, donc par du code du paquet. Cela ne cassait rien — `UX.R` est
  sourcé avant qu'aucune UI ne soit construite — mais la dépendance allait à
  l'envers. Il a rejoint le socle.

## Déploiement : `app.R` à la racine

`app.R` (racine) est le pont vers `inst/app/` pour shinyapps.io, Posit Connect
et Shiny Server. Il doit se contenter de :

```r
shiny::shinyAppDir(app_dir)
```

**Ne jamais y faire `setwd()` puis `source()`.** Shiny résout le dossier de
l'application — et donc l'emplacement de `www/` — *avant* d'évaluer `app.R` :
un `setwd()` arrive trop tard. L'application déployée répondait alors 404 sur
`hstat-theme.css`, `Sortable.min.js` et toutes les polices, et s'affichait sans
son thème ni le glisser-déposer. Un test de non-régression garde cette règle.

`R/_disable_autoload.R` empêche par ailleurs Shiny de sourcer le dossier `R/`
du paquet dans l'environnement de l'application (`run_hstat` y était injecté).
Shiny cherche ce fichier dans `R/`, pas à la racine ; l'avertissement au
démarrage subsiste car Shiny l'émet avant de tester le fichier.

## Un seul écrivain d'image, et il est le seul à ouvrir un périphérique

`hstat_ecrire_image()` (`Utils.R`) écrit **toutes** les images de l'application ;
`.hstat_img_device()` est le **seul** endroit qui ouvre un périphérique
graphique. Un test balaie `inst/app/` et échoue sur tout `ggsave()`, `png()`,
`jpeg()`, `tiff()`, `bmp()`, `pdf()`, `postscript()`, `svg()` posé ailleurs.

Ce n'est pas une préférence de style. Ce que l'écrivain garantit — plafond de
résolution, fichier valide du format demandé, image de secours portant le motif
— ne profite qu'à ce qui passe par lui. Douze écritures brutes vivaient dehors
et n'en avaient rien : le rapport (deux), les tests statistiques (cinq), le
module qualitatif, la visualisation, et **le kit d'export partagé lui-même**.

Trois défauts en sont sortis, tous silencieux :

1. **Un `stop()` dans un `content =` ne laisse aucun fichier**, et Shiny renvoie
   sa page d'erreur HTML sous le nom `.png` demandé. Treize exports du kit
   partagé et l'export qualitatif étaient dans ce cas — on croyait tenir une
   image, on ouvrait du HTML.
2. **`on.exit()` s'accroche à un cadre de fonction, pas au bloc d'un
   `tryCatch`.** La fermeture du périphérique était donc repoussée à la sortie
   de `hstat_ecrire_image()` : le contrôle final lisait un fichier encore vide
   et croyait l'export perdu, et sur erreur l'image de secours était tracée sur
   un second périphérique **puis écrasée** par la fermeture du premier —
   l'utilisateur recevait une image vide au lieu du motif. D'où la fonction
   anonyme qui enferme le tracé.
3. **Le rapport plafonnait ses figures nulle part** : à 2400 dpi (choix proposé
   dans son interface) une figure de 9 pouces demande 21 600 px de côté, que le
   matriciel ne peut pas allouer.

`secours = FALSE` est l'unique dérogation, et elle est réservée au **rapport** :
là, une figure indessinable doit disparaître du document, une image d'erreur au
milieu d'un rapport remis serait pire que son absence. Partout ailleurs le filet
est indispensable — c'est lui qui empêche le HTML déguisé en PNG.

**Les réglages de format appartiennent à l'écrivain.** `qualite` (JPEG) et
`compression` (TIFF) y sont passés : c'est parce qu'ils vivaient dans le seul
module qui les propose que ce module gardait son propre `ggsave`. Un test vérifie
qu'ils **agissent** (qualité 5 pèse moins que qualité 100) et qu'une valeur
aberrante retombe sur 95 au lieu de faire tomber l'export.

### Le format et le DPI ne se déclarent qu'au catalogue

Dix-sept listes de formats et vingt champs de DPI étaient écrits à la main, et
ils avaient **divergé** : les neuf exports des analyses multivariées n'offraient
que quatre formats sur les sept que l'écrivain sait produire — et sans libellé —
tandis que deux modules écrivaient `20000` en clair là où les autres lisaient
`HSTAT_DPI_MAX`. C'est exactement ce qui s'était déjà produit : une montée du
plafond en avait laissé plusieurs en arrière.

`HSTAT_FORMATS_IMG`, `hstat_format_input()` et `hstat_dpi_input()` (`Utils.R`)
remplacent les trente-sept déclarations. Deux choix de construction :

1. **`hstat_format_input()` n'a pas d'argument `choices`**, et
   **`hstat_dpi_input()` n'a pas d'argument `max`.** C'est précisément ce qui
   permettait à chaque appel d'inventer sa propre liste et son propre plafond.
   Ce qui varie légitimement d'un site à l'autre — le libellé, le minimum, le
   pas, la largeur — reste paramétrable.
2. **Le catalogue est dérivé de ce que l'écrivain sait écrire.** Offrir un
   format qu'il ignore ne lève rien : `hstat_img_fmt()` retombe sur PNG, et
   l'utilisateur reçoit un PNG portant l'extension demandée. Un test vérifie
   les deux sens — chaque valeur du catalogue traverse `hstat_img_fmt()` sans
   changer, **et** produit un fichier dont les premiers octets sont ceux du
   format annoncé.

Mesuré dans la page rendue après correction : 31 champs de DPI, tous à 20 000 ;
29 sélecteurs de format, tous offrant les 7 formats.

Le balayage de garde vise le **champ de DPI**, pas le nombre 20 000 : les champs
de largeur et de hauteur en **pixels** portent le même plafond sans être des
résolutions. Il remonte donc à la tête de l'appel `numericInput(`, seule ligne
qui porte l'identifiant et le libellé — s'arrêter aux lignes voisines confondait
un champ de pixels avec le champ de DPI déclaré juste au-dessus.

### Le préfixe est le contrat

`hstat_export_plot_ui(ns, prefix)` déclare les quatre réglages et le bouton ;
`hstat_export_plot_handler(input, prefix, plot_fun)` les lit et écrit. **Le
module ne fournit plus que la fonction qui rend le graphique** — il n'écrit plus
une ligne de fichier, ne nomme plus de format, ne borne plus de résolution.

Quatre exports vivaient encore à côté du kit, et chacun y perdait quelque chose
que l'utilisateur voyait :

| Export | Ce qui manquait |
|---|---|
| Distribution (exploration) | PNG imposé, taille figée : ni format ni dimensions |
| Valeurs manquantes (exploration) | idem |
| Graphique descriptif | taille figée à 9,8 × 7,1 po — les curseurs voisins ne règlent que l'aperçu |
| Plan expérimental | taille figée à 11 × 7 po ; un dispositif à vingt blocs y écrase ses étiquettes |

Corollaire découvert en migrant : **l'aperçu et le téléchargement construisaient
chacun leur exemplaire du graphique**, avec les mêmes huit arguments recopiés.
Deux copies à tenir d'accord, et rien pour signaler qu'elles avaient divergé. Le
graphique passe donc par un `reactive()` unique, que `renderPlot` et l'export
lisent tous deux — c'est ce que faisaient déjà les modules bâtis sur le kit.

## Un seul écrivain de tableaux, comme il n'y a qu'un écrivain d'image

Vingt téléchargements de tableaux montaient chacun leur classeur : même boucle
sur les feuilles, même archive ZIP de CSV, même `tryCatch`, même notification.
Ce qui leur appartenait vraiment, c'est la **liste nommée de tableaux**.

`hstat_ecrire_classeur()`, `hstat_ecrire_csv_zip()`, `hstat_classeur_handler()`,
`hstat_csv_handler()` et `hstat_export_tables_handlers()` (`Utils.R`) portent le
reste. Bilan : −460 lignes dans `app_server.R`, −79 dans `mod_tests.R`.

Ils partageaient aussi le défaut des images : **un `req()` ou un `return(NULL)`
sans avoir écrit le fichier** fait renvoyer à Shiny sa page d'erreur HTML, que le
navigateur enregistre en `.xlsx` — Excel refuse alors de l'ouvrir, sans dire
pourquoi. Tout chemin écrit donc un classeur valide, portant le motif s'il n'y a
rien à exporter.

Trois pièges que la mise en commun a fermés :

1. **Un nom de feuille vient parfois d'une variable de l'utilisateur.** Les
   post-hoc nomment leurs feuilles `Lettres_<variable>_<facteur>`, tronqués à 31
   caractères mais **jamais nettoyés** : `addWorksheet()` lève sur `[ ] : * ? / \`,
   et l'export entier tombait pour un nom de colonne. `hstat_feuille_nom()`
   nettoie et tronque ; deux noms devenus identiques après troncature sont
   distingués, sinon Excel refuse le doublon.
2. **Le ZIP de CSV vidait `tempdir()`** de tous ses `.csv` avant d'écrire — un
   dossier partagé par toute la session. L'écriture se fait dans un sous-dossier
   dédié, supprimé à la sortie, et `zip` est appelé en mode silencieux (chaque
   téléchargement écrivait sa liste de fichiers dans la console du serveur).
3. **Un tableau seul n'a pas besoin d'une archive.** `hstat_csv_handler()` rend
   un `.csv` quand il n'y a qu'un tableau, un `.zip` au-delà — et l'extension
   annoncée suit, parce qu'un `.zip` contenant un CSV nu ne s'ouvre pas comme on
   s'y attend.

**Ce qui n'a pas été migré, et pourquoi.** L'export Excel du Khi² applique des
styles (en-têtes colorés, remplissage selon la significativité, largeurs
automatiques) : ce n'est plus une liste de tableaux, et le faire entrer de force
dans l'écrivain commun lui ferait perdre sa mise en forme. Le module de seuils
garde de même son modèle de dimensions en **pixels** lus à 96 ppp, documenté
plus haut : c'est une décision, pas un oubli.

### Le prix du contrat par préfixe, et le garde-fou qui le paie

Tant que chaque export déclarait son `output$<identifiant>`, une faute de frappe
se voyait à la lecture. Avec un préfixe, l'identifiant est **construit**
(`<préfixe>Xlsx`) : une lettre de travers débranche le bouton en silence — il
reste affiché, il ne fait rien, et rien dans le code ne le signale.

Un test refait donc la construction des deux côtés — boutons déclarés d'un côté,
producteurs de l'autre, kits compris — et échoue sur tout bouton sans
producteur. **108 boutons** sont couverts ; il a été vérifié comme signalant
exactement les deux boutons orphelins d'un préfixe volontairement mal
orthographié. Les identifiants construits en boucle (`paste0("mv_", key, …)`)
sortent des deux listes à la fois : ils ne sont pas couverts, et le test ne
prétend pas l'inverse.

## Audit : cinq défauts silencieux et les mesures qui les ont trouvés

Aucun ne se voyait à la lecture du code, et aucun ne faisait tomber quoi que ce
soit — c'est ce qui les rendait durables.

### Un observateur branché sur un champ que personne n'écrit

`observeEvent(values$multiResults, …)` déposait le contexte des **comparaisons
post-hoc**. Or rien n'écrit `multiResults` : le module écrit
`multiResultsMain`. L'observateur ne s'est donc jamais déclenché, et cette
famille manquait à l'onglet d'interprétation, au journal de reproductibilité et
au rapport.

Le test de couverture des familles ne pouvait pas le voir : il cherche l'**appel**
`hstat_ai_capture(values, "…")` dans le source, et le déclarait donc couvert. Un
second test vérifie désormais le **déclencheur** — tout `observeEvent(values$X)`
contenant une capture doit guetter un champ réellement écrit quelque part.

Corollaire : les métadonnées de cette capture lisaient `values$multiGroups`, lui
non plus jamais écrit. Les variables comparées se lisent dans le tableau
lui-même.

### Deux boutons, un seul identifiant

Les deux boutons « Diagnostiquer mes données » portaient
`runManovaDiagnostic`. Cliquer marchait — la liaison de Shiny lit l'id de
l'élément cliqué — mais `updateActionButton()` ou `shinyjs::disable()` n'en
auraient atteint qu'un, et le HTML était invalide.

La mesure porte sur la **page rendue**, pas sur le source : un identifiant écrit
deux fois dans deux branches qui ne s'affichent jamais ensemble n'est pas un
doublon. Détail qui a failli fausser la mesure : chercher `id="…"` sans l'espace
qui précède fait correspondre `data-grid="true"`, et annonce 108 doublons
imaginaires.

### `install.packages()` dans le corps du serveur

Six paquets des analyses multivariées étaient installés **à chaque session**.
Hors ligne, chaque ouverture attendait l'expiration de la requête CRAN (sept
tentatives relevées pour sept sessions d'essai) ; sur un serveur partagé, la
bibliothèque est le plus souvent en lecture seule, et deux sessions simultanées
pouvaient y écrire ensemble.

L'installation appartient au **démarrage** : `hstat_model_packages` (`Utils.R`),
traité une fois au source. Un test balaie les dix-sept fichiers et échoue sur
tout appel — en passant par l'analyseur de R, parce que plusieurs messages
citent `install.packages(...)` comme **aide à l'utilisateur** et qu'un balayage
textuel les compterait.

### Les intervalles de prévision gardaient la classe `ts`

`as.matrix()` sur une série multiple **ne retire pas** la classe `ts` des
colonnes extraites : `class(lo[, 1])` vaut « ts ». ggplot ne sait pas choisir
d'échelle pour ce type et le signalait à chaque tracé de prévision. La courbe
sortait quand même — mais un avertissement permanent en console masque les
vrais. Mesuré dans le journal du serveur : **1 avertissement avant, 0 après**.

### `sample(x, n)` pioche dans `1:x` quand `x` est un seul nombre

Quatre randomisations de plans d'expérience étaient dans ce cas. Un essai à un
seul traitement codé numériquement aurait vu apparaître un traitement qui
n'existe pas, **dans un plan d'expérience** et sans un mot. La forme employée
est désormais `x[sample.int(n)]`, qui tire sur les indices.

### Ce que l'audit a écarté, et pourquoi

- Les cinq réglages de style du **second axe** de la visualisation étaient lus
  dans la liste de dépendances du graphique mais déclarés nulle part. Ce n'est
  pas un défaut fonctionnel : l'axe Y2 est **volontairement calqué** sur Y1 et
  reprend ses styles. Les lectures mortes sont retirées — elles laissaient
  croire à des réglages absents.
- L'export Excel du Khi², les dimensions en pixels du module de seuils : des
  décisions documentées, pas des oublis.

### Une période répétée est presque toujours une date

Le sélecteur « Période (facteur intra-sujet, répété) » ne retenait que les
facteurs, les chaînes et les numériques à peu de modalités. Une colonne `Date`
n'est aucun des trois : elle n'apparaissait **jamais** dans la liste — alors que
l'exemple affiché sous le champ annonce « Ex. : temps, date, stade… ». Les
mesures répétées les plus courantes, celles datées, étaient donc inaccessibles.

`Date`, `POSIXct` et `POSIXlt` sont désormais éligibles comme facteur intra- et
inter-sujet.

**L'ordre des niveaux est celui du temps, et c'est le vrai piège.** `factor()`
appliqué à une `Date` classe sur la valeur sous-jacente, donc
chronologiquement ; passer d'abord par `as.character()` ou par un format
français trierait **alphabétiquement**, et le 5 avril viendrait avant le 19
mars. L'écart ne se voit qu'en traversant un changement de mois — à l'intérieur
d'un même mois les deux ordres coïncident, et un exemple mal choisi ferait
croire que le piège n'existe pas. Le test le vérifie sur des dates qui changent
de mois.

Deux messages accompagnent les cas dégénérés, qu'une colonne de dates rend
faciles à produire : un facteur à **une seule modalité** n'est pas répété, et un
facteur comptant **autant de modalités que d'observations** ne répète rien du
tout (le message invite alors à regrouper les dates par mois ou par stade).

## Le socle vit dans `R/`, l'application le charge par un pont

Première étape de la conversion en vrai paquet R, et elle est structurelle :
les ~5 700 lignes de définitions qui vivaient dans `inst/app/Utils.R` sont
passées dans **`R/utils.R`**, où elles forment le code du paquet.
`inst/app/Utils.R` reste en place — `HStat.R` le source toujours en premier —
mais il n'a plus que deux rôles : **charger le socle**, puis **faire ce qui doit
l'être au démarrage**.

### Pourquoi ce partage précisément

Dans un paquet R, le code de premier niveau est évalué **à l'installation**, pas
au chargement. Trois familles d'expressions ne peuvent donc pas rejoindre `R/` :

1. les **réglages de session** (`options(encoding=)`, `shiny.maxRequestSize`,
   `shiny.plot.res`) et la **locale** — ils appartiennent au démarrage ;
2. l'**installation des paquets** (`install_and_load(required_packages)`,
   `hstat_load_model_packages()`) — la liste est une définition, l'appel non ;
3. les **replis conditionnels** des paquets d'interface optionnels
   (`withSpinner`, `plotlyOutput`, `colourInput`, `pickerInput`, `rank_list`,
   `renderPlotly`). C'est le point le plus subtil : `if (!.hstat_has("plotly"))`
   placé dans `R/` figerait sur la machine de **construction** une décision qui
   appartient à la machine d'**exécution**.

S'y ajoutent les deux alias anti-masquage (`em <- shiny::em`,
`margin <- ggplot2::margin`) : ils protègent l'environnement de l'application,
pas le paquet.

Décompte réel du découpage : **256** expressions de premier niveau, dont **16**
restent au pont (139 lignes) et **240** partent au socle (5 740 lignes).

### Deux invariants, chacun testé

- **Le socle ne fait rien** : aucune expression de premier niveau autre qu'une
  affectation (`"_PACKAGE"`, support de la documentation, excepté). Un
  `options()` qui s'y glisserait serait posé à l'installation.
- **Le pont ne définit rien** d'autre que son chargeur : les seuls noms qu'il
  affecte sont `.hstat_charger_socle`, `.hstat_max_mb`, `em` et `margin`. Une
  fonction utilitaire qui y réapparaîtrait serait une **seconde source de
  vérité** — celle que l'application verrait, sans que le paquet ni les tests en
  sachent rien.

### Les sources priment sur le paquet installé

`.hstat_charger_socle()` cherche `R/utils.R` en remontant depuis le dossier de
l'application **avant** de se rabattre sur l'espace de noms. Sur un poste où
HStat est aussi installé, l'ordre inverse ferait travailler l'application sur une
version antérieure à celle qu'on est en train d'éditer — défaut particulièrement
pénible parce qu'il ne se voit pas. Un test vérifie l'ordre.

Quand le paquet est installé (`run_hstat()` sur `system.file("app")`), il n'y a
plus de fichier `R/utils.R` : le pont **recopie** alors les objets de l'espace de
noms dans l'environnement de l'application. La recopie est nécessaire parce que
l'application appelle aussi des aides internes `.hstat_*`, qu'un `library()` ne
rendrait pas visibles — d'où `exportPattern(".")` dans `NAMESPACE`, tenu à la
main et redéclaré en roxygen dans `R/utils.R` pour qu'un futur `document()` le
reproduise au lieu de l'effacer.

### Ce que cette étape ne prouve pas encore

`R CMD check` et `pkgload::load_all()` **n'ont pas pu être exécutés** ici : 22
des 107 `Imports` sont indisponibles hors ligne. Ce qui est vérifié, c'est que le
socle se charge **seul** (241 objets, `sys.source()` suffit), que la suite de
tests s'appuie désormais sur lui, et que l'application démarre et fonctionne
inchangée par le pont — 19 analyses parcourues, aucune erreur. La validation de
l'installation appartient à une machine disposant du réseau.

### Étape 2 : un module dans le paquet, et il devient testable

`mod_tests.R` est le module pilote : il vit désormais dans **`R/mod_tests.R`**.
Sa ligne a disparu de `HStat.R` — un module migré n'a plus de place dans l'ordre
de `source()`, qui était la contrainte à lever. Le pont charge `R/utils.R` puis
**tous les `R/mod_*.R`**, sans ordre : les modules ne font que définir, mesuré
sur les dix-sept fichiers (0 expression agissante).

**Le gain n'est pas théorique, il est vérifié** : `shiny::testServer()` exécute
`mod_tests_server` hors application. Le test lance la normalité, l'ANOVA, puis un
t de Student sur trois groupes, et observe ce que le module **écrit** dans
`values` — pas ce à quoi son code ressemble. Jusqu'ici c'était impossible : un
module n'existait que comme effet de bord d'un `source()` séquentiel.

Deux obstacles rencontrés, tous deux instructifs :

1. **Les replis d'interface vivaient dans le pont.** Tester le module échouait
   sur « could not find function `updatePickerInput` ». Leur **définition**
   appartient au paquet ; seule la **décision de les installer** appartient au
   démarrage. D'où `hstat_installer_replis_ui(envir)`, appelée par le pont — et
   appelable par un test. Le bloc y est évalué **tel quel**
   (`eval(quote({...}), envir)`) : une première tentative de le réécrire en
   `assign()` avait coupé une définition dont le corps tenait sur la ligne
   suivante.
2. **Le socle appelle sans préfixe.** Il vient de l'application, où `shiny` et
   `ggplot2` sont *attachés* ; dans un paquet, rien ne l'est. Mesure : **75
   symboles de 20 paquets**. Ils sont désormais déclarés en `importFrom` exacts
   — et non en `import()` entier, qui ferait s'entre-masquer `count`, `layout`
   ou `dataTableOutput` avec une résolution dépendant de l'ordre des directives.

Reste à faire, dit franchement : les **modules** appellent encore `renderDT`,
`renderPlotly` et consorts sans préfixe. Le test du module attache donc `DT` et
`ggplot2` explicitement. Qualifier ces appels est le chantier suivant, module par
module — c'est la convention que le dépôt s'est déjà donnée pour le reste du
code.

### Les balayages doivent voir les deux dossiers

Un test qui n'énumérerait que `inst/app/` **cesserait de voir** le code migré —
et passerait au vert en ne regardant plus rien. Tous les balayages passent donc
par `.hstat_sources_app()`, et la lecture d'un module par `.hstat_module_path()`.

Piège rencontré en posant ce localisateur : la substitution mécanique qui a
recalé les balayages a touché **le corps de la fonction elle-même**, qui s'est
mise à s'appeler récursivement — « C stack usage is too close to the limit ».
C'est exactement le défaut déjà documenté pour les réactifs de l'application ;
il s'attrape à l'exécution, jamais à la lecture.

### Étape 3 : un module migré n'appelle plus rien sans préfixe

`mod_tests.R` qualifie désormais ses **1 888** appels de fonctions d'autres
paquets (`shiny::`, `ggplot2::`, `DT::`, `dplyr::`, `shinydashboard::`,
`ggtext::`). Preuve mesurée : son serveur s'exécute sous `testServer()` avec
**shiny seul attaché** — plus de `library(DT)` ni `library(ggplot2)` dans le
test, qui devait auparavant reproduire le contrat de démarrage.

**Les replis deviennent des aiguillages permanents.**
`hstat_installer_replis_ui()` ne définissait un nom que si le paquet était
**absent** ; un paquet **installé mais non attaché** ne donnait donc ni l'un ni
l'autre — l'échec constaté en intégration continue (« could not find function
`updatePickerInput` »). Les onze noms concernés sont maintenant *toujours*
définis : ils pointent sur la fonction du paquet quand il est là, sur
l'équivalent de base sinon. L'application ne dépend plus de ce que `library()` a
attaché.

Ces onze noms ne se qualifient **jamais** : ce sont des fonctions de
l'application. Qualifier `renderPlotly` ferait sauter le nettoyage du polyfill
plotly ; qualifier `plotlyOutput` ferait sauter le repli quand plotly est
absent.

### Trois pièges de la réécriture mécanique, tous rencontrés

1. **Les colonnes de `getParseData()` sont en OCTETS, `substr()` en
   caractères.** Sur un fichier accentué, découper aux colonnes annoncées avec
   `substr()` corrompt le texte. Le remplacement se fait donc en octets, avec
   vérification systématique que les octets trouvés à la position sont bien le
   nom attendu.
2. **`tags$code(...)` est étiqueté `SYMBOL_FUNCTION_CALL`.** Une première passe
   a produit `tags$shiny::code(...)`, que R refuse d'analyser. Il faut écarter
   les appels précédés de `$` et `@`, pas seulement de `::`.
3. **Un paquet qui en ré-exporte un autre fausse l'attribution.** `plotly`
   ré-exporte `mutate`, `group_by`, `summarise` de dplyr, et `shinyjs`
   ré-exporte `colourInput` de colourpicker : prendre « le premier paquet qui
   exporte le symbole » donne une provenance vraie techniquement mais fausse
   sur le fond.

Un test garde l'invariant : dans un module **migré**, aucun appel non qualifié
n'appartient à un paquet des `Imports`. Il ne s'applique qu'aux modules déjà
dans `R/` — les autres l'atteindront à leur tour.

## `1:n` s'inverse à zéro, comme `2:n`

La règle était écrite pour `2:n` (coefficients d'un modèle sans pente) ; elle
vaut à l'identique pour `1:n`. `1:0` rend **`c(1, 0)`** : la boucle tourne une
fois sur un indice qui n'existe pas.

Quatorze sites étaient dans ce cas, tous de la forme `1:ncol(...)`,
`1:nrow(...)` ou `1:length(...)` — quatre dans `mod_tests.R`, deux dans
`mod_threshold.R`, huit dans `app_server.R`. Deux familles de conséquence :

- `openxlsx::setColWidths(wb, ..., cols = 1:ncol(x))` sur un tableau sans
  colonne passe une **colonne 0** à openxlsx, et l'export entier tombe ;
- `paste0("LD", 1:length(eigenvals))` sur un vecteur vide rend `"LD1"` et
  `"LD0"` — deux étiquettes pour une analyse qui n'en a aucune.

Aucun n'est atteignable par le chemin courant, ce qui est précisément pourquoi
ils ont duré. `seq_len(n)` rend le vide quand il n'y a rien à parcourir ; un
test barre le retour des trois formes.

## Épidémiologie : un module, huit familles, et le calcul hors du serveur

`R/mod_epidemio.R` ne **calcule rien**. Les ~20 fonctions `hstat_epi_*` vivent
dans `R/utils.R`, où elles sont testables — la règle du dépôt, qui a ici une
raison propre à la discipline : **un rapport de risque n'est jamais faux
bruyamment**. Il sort plausible, il se recopie dans un rapport sanitaire, et
c'est le recopiage qui fait foi.

Huit familles, déclarées **une seule fois** dans `HSTAT_EPI_ANALYSES` — le
sélecteur, l'encadré d'aide et les tests en dérivent :

| Famille | Ce qu'elle estime |
|---|---|
| DLNM | surface exposition × retard × réponse |
| Taux d'incidence | IRR, temps-personne en offset |
| Risque | OR **et** RR ajustés, et leur écart mesuré |
| Survie | Kaplan-Meier, log-rank, Cox + hypothèse PH |
| Cas-croisé | Poisson conditionnelle stratifiée sur le temps |
| Standardisation | directe, indirecte, SMR à intervalle exact |
| Test diagnostique | Se, Sp, VPP, VPN, RV, Youden, ROC |
| Impact | RA, FAE, FAP, NST/NSE |

Ce qui existait déjà **n'est pas recopié** : les OR/RR sur tableau 2×2 vivent
dans `mod_qualitative.R` (`hstat_q_ratios_2x2`) et y restent.

### Ce n'est pas le DLNM de l'onglet Séries temporelles

Celui-là est une méthode de **prévision** : on lui donne des expositions
futures, il rend un point prévu. Celui-ci estime la **forme** de l'effet et sa
répartition dans le temps ; il ne prévoit rien. Deux questions, deux sorties —
les confondre ferait publier une courbe exposition-réponse sous le nom d'une
prévision. Les deux coexistent, chacun dans son onglet.

### Un retard se désigne par sa valeur, jamais par son rang de colonne

Le défaut le plus coûteux de cette série, et il vient d'un script réel.
`crosspred(..., bylag = 0.5)` rend **une colonne par demi-retard** : colonne 1 =
retard 0, colonne 2 = retard 0,5, colonne 3 = retard 1. Lire
`matRRfit[i, lg + 1]` pour `lg = 0..5` donne donc les retards 0 ; 0,5 ; 1 ;
1,5 ; 2 ; 2,5 — **étiquetés « Lag 0 » à « Lag 5 »**.

Mesuré sur un jeu simulé :

| Étiquette affichée | Retard réellement lu | RR |
|---|---|---|
| Lag 5 | **2,5** | 1,1009 |
| Lag 5 (juste) | 5 | **0,9051** |

Un effet **protecteur** publié comme délétère. Rien ne lève, le tableau est
complet, et ses six lignes sont parfaitement plausibles. C'est la même famille
que `hstat_dl50_dose_pour()`, qui recollait ses seuils dans l'ordre de saisie
sur un tableau trié.

`.hstat_epi_lag_grille()` relit la grille sur les noms de colonnes et
`.hstat_epi_col_lag()` rapproche **par la valeur**. Un retard absent de la
grille est rendu **absent**, jamais rapproché : donner un chiffre pour un
retard que le modèle n'a pas évalué serait le même défaut sous une autre forme.

### Une seule exposition ne suffit jamais

La température n'agit pas seule : pluviométrie, humidité relative et vent
varient **ensemble**. Le module porte donc trois rôles, et c'est le partage qui
compte :

- l'exposition **principale** — sa surface est estimée, tracée, publiée ;
- les expositions **d'ajustement** — leur propre surface entre au modèle, avec
  sa structure de retard, mais on ne la publie pas ;
- les **covariables simples** — terme linéaire (jour férié, indicatrice).

Une exposition d'ajustement **garde ses retards** : la réduire à sa valeur du
mois même laisserait passer l'effet retardé de l'humidité dans le retard de la
température, ce qu'on cherchait précisément à éviter.

`hstat_epi_dlnm_multi()` fait de **chaque** exposition la principale tour à
tour ; les autres restent en ajustement. La garde est **par exposition** : une
variable trop plate ne doit pas emporter celles qu'on venait estimer.

#### Deux expositions corrélées se partagent l'effet, et aucune ne ressort

C'est le mode de défaillance propre au plan multi-expositions, et il ne lève
rien. Mesuré sur température et humidité à r = −0,83 :

| | RR au P90 | verdict |
|---|---|---|
| chacune seule | **1,451** [1,074 ; 1,960] | significatif |
| ajustées l'une sur l'autre | 1,246 [0,842 ; 1,844] | non significatif |

Les intervalles s'élargissent, les deux tombent à « non significatif », et l'on
conclut qu'**aucune** n'agit alors que leur effet conjoint est net.
`hstat_epi_collinearite()` le **mesure** et le **nomme** plutôt que de laisser
la conclusion se former toute seule.

#### Le test global porte sur UNE surface, et il a d'abord porté sur toutes

Trouvé par la mesure, pas par la relecture. Un balayage en `^cb` prend les
coefficients de **toutes** les surfaces du modèle : les trois lignes du tableau
portaient alors le **même** khi-deux sous trois noms différents.

| | avant | après |
|---|---|---|
| température | p = 0 | **p = 0,046** |
| humidité | p = 0 | **p = 0,311** |
| pluviométrie | p = 0 | **p = 0,0036** |

Seule la température agissait dans la simulation. Le motif est `^cb1v` et non
`^cb1` : les coefficients s'appellent `cb1v1.l1`, et un modèle à dix expositions
porterait un `cb10v1.l1` que `^cb1` attraperait.

Et le test ne **réajuste pas** : `lmtest::waldtest(fit, . ~ . - cb)` refait le
modèle sans la surface, ce qui sur une binomiale négative **ré-estime θ** — les
deux modèles ne diffèrent alors plus seulement par la surface. La forme
quadratique `b' V⁻¹ b` ne réajuste rien et ne peut pas échouer à converger.

#### `crosspred` retrouve sa surface par le nom déparsé de son argument

`deparse(substitute(basis))`, pas l'objet. Lui passer `cbs[[k]]` lui fait
chercher des coefficients nommés `cbs[[k]]v1.l1`, qui n'existent pas. L'appel
est donc **construit** avec le symbole (`cb1`, `cb2`…), celui-là même sous lequel
la surface est entrée dans la formule. Sur un modèle à une seule surface, un
appel fautif aurait pu tomber sur les bons coefficients par hasard — ce qui est
pire.

Les surfaces entrent d'ailleurs sous des noms **stables** et non sous le nom de
la colonne : un intitulé de fichier porte accents, espaces et parenthèses, que
`as.formula` refuse — et le contourner par des accents graves casse
l'appariement des coefficients.

### L'offset entre par la formule, jamais par l'argument `offset =`

Défaut **latent** trouvé par un test que je venais d'écrire. `glm()` applique
`subset` **aussi** à l'argument `offset` : lui passer le vecteur déjà filtré le
filtre une seconde fois, et l'appel lève « variable lengths differ ».

Tant qu'aucune ligne n'est écartée, les deux longueurs coïncident **par
hasard** et tout marche. Le défaut ne se réveille qu'au premier dénominateur
nul — c'est-à-dire exactement dans le cas que le module existe pour traiter.
`offset()` dans la formule est résolu dans `data`, donc sous-ensemblé avec elle.

### Le dénominateur ne s'invente pas

L'usage courant écrit `offset = log(N + 1)` pour éviter `log(0)`. C'est une
valeur **inventée** : elle affirme qu'un mois sans aucune naissance vivante
portait quand même un dénominateur de 1, et le taux estimé sur ce mois est alors
entièrement fabriqué par la constante. Un mois sans dénominateur n'informe aucun
taux — on l'**écarte**, et on le **compte**.

### OR et RR ne sont pas interchangeables, et l'écart se mesure

L'erreur la plus répandue de la littérature épidémiologique. La logistique rend
une **cote** ; on la lit comme un **risque**. L'approximation ne tient que si
l'issue est rare :

```
RR = OR / (1 − p₀ + p₀ · OR)
```

Mesuré sur une issue présente chez 48 % des observations : **OR 2,36 contre
RR 1,53**, soit **54 % de surestimation**. Les trois modèles sont donc ajustés
sur les **mêmes** données — logistique (OR), log-binomiale (RR), Poisson robuste
(RR) — et l'écart est une **colonne**, pas une supposition.

**La log-binomiale ne converge pas toujours**, et c'est sa faiblesse connue :
elle doit garder la probabilité prédite sous 1, contrainte que l'optimisation
viole dès que l'exposition est forte. Le repli est la **Poisson robuste** (Zou,
2004), qui converge toujours — et il est **nommé**. Un RR obtenu par un autre
modèle que celui annoncé serait la même faute que le t de Welch exécuté sous le
nom de Student.

La variance sandwich est écrite dans le socle, pas empruntée à `sandwich` : la
règle déjà posée pour les classifications sur paquets optionnels. Vérifiée
contre le paquet à **9 × 10⁻⁶** d'écart relatif.

### Un intervalle de comptage est exact, pas normal

L'approximation normale rend une borne basse **négative** dès que le compte est
petit — et un nombre de décès négatif n'est pas un intervalle. Sur 3 événements :
normal `[−0,39 ; 6,39]`, exact `[0,62 ; 8,77]`. Le cas est le quotidien d'un
registre de canton. La relation Poisson–khi-deux donne les bornes sans
itération, et elle est exacte. Vérifiée contre `stats::poisson.test`.

C'est cet intervalle qui porte le SMR : un SMR dont la borne basse serait
négative se lit « aucun décès attendu », ce qui n'a pas de sens.

### La valeur prédictive est une propriété du test DANS une population

Sensibilité et spécificité appartiennent au **test** ; les valeurs prédictives
au test **dans une population**. Mesuré sur un test à 99 % / 99 % :

| prévalence | VPP |
|---|---|
| 50 % (celle du fichier cas-témoins) | **99,0 %** |
| 0,1 % (celle de la population) | **9,0 %** |

Neuf « positifs » sur dix sont sains. Lire la VPP d'une étude cas-témoins — où
les cas sont sur-représentés **par construction** — comme si elle valait en
population est l'erreur la plus coûteuse de tout le dépistage. Les valeurs
prédictives passent donc par **Bayes**, jamais par les effectifs du tableau.

L'intervalle des proportions est celui de **Wilson**, pas de Wald : Wald sort de
`[0 ; 1]` dès que la proportion approche une borne — et une sensibilité de 100 %
est le cas le plus courant sur un petit échantillon.

### L'aire sous la courbe ROC est la statistique de Mann-Whitney

`AUC = P(score d'un malade > score d'un sain)`, ex æquo comptés pour moitié.
L'intégration trapézoïdale de la courbe et le calcul par les rangs donnent le
**même** nombre — vérifié à la précision machine — et c'est cette égalité qui
permet de contrôler l'implémentation sans se fier à un paquet.

### L'hypothèse de risques proportionnels n'est pas un détail

Si elle tombe, le HR n'est plus constant dans le temps et le chiffre unique
publié en est une **moyenne** — qui peut cacher un effet qui s'inverse. Le test
de Schoenfeld est calculé et **rendu**, jamais tu.

La courbe de survie passe par `geom_step`, **pas** `geom_line` : Kaplan-Meier
est une fonction en escalier, constante entre deux événements. La relier en
diagonale dessinerait une décroissance continue qui n'a pas eu lieu.

### Le cas-croisé exige un pas journalier, et il le dit

Chaque cas est son propre témoin : tout ce qui ne varie pas dans une strate —
sexe, comorbidités, mais aussi la saison et la tendance — s'élimine sans être
modélisé. C'est la raison d'être du plan, et pourquoi il n'a pas besoin des
harmoniques du DLNM.

La strate est **année × mois × jour de semaine** : le jour de semaine est ce qui
le distingue d'un appariement mensuel, car exposition et issue ont souvent un
rythme hebdomadaire. Sur des données **mensuelles**, la strate ne contient
qu'une ligne : il n'y a plus de témoin, et le modèle ne peut rien estimer. On
refuse en renvoyant au DLNM, plutôt que de rendre des coefficients vides.

### Sans taux de référence, on ne les invente pas

Les taux de l'ensemble du fichier servent alors de référence (standardisation
**interne**) — c'est légitime et courant, mais le SMR moyen vaut 1 **par
construction**, ce qui n'est pas la même lecture qu'un SMR contre une référence
externe. Le taire ferait croire à une comparaison nationale.

### La fraction attribuable en population dépend de la prévalence de l'exposition

Et c'est tout son intérêt : une exposition au risque énorme mais **rare** pèse
moins, en santé publique, qu'une exposition au risque modeste et **répandue**.
Confondre FAE et FAP fait ranger les priorités à l'envers. Sur un plan
cas-témoins la prévalence est **fixée par l'échantillonnage** : on le dit, sinon
la FAP ne décrit aucune population réelle.

Un risque attribuable **négatif** est un résultat — l'exposition protège — et le
libellé bascule de « nombre à exposer » à « nombre à traiter ». Le borner à zéro
masquerait précisément ce qu'il faut voir.

### Trois mesures fautives d'affilée, toutes dans le sens rassurant

Le panneau de mise en forme devait se **retirer** sur la surface 3D et les
diagnostics. Vérifier qu'il le faisait a demandé quatre sondes, et les trois
premières mentaient — chaque fois en annonçant que tout allait bien :

| Sonde | Ce qu'elle mesurait | Pourquoi elle ment |
|---|---|---|
| `count('#…epiXPolice')` | un identifiant qui **n'existe pas** (le vrai est `epiXPoliceBase`) | zéro partout, lu comme « retiré partout » |
| `count('#…epiXPoliceBase')` | la **présence dans le DOM** | `conditionalPanel` masque en CSS, il ne retire rien : présent partout |
| `isVisible(widget)` | la visibilité du **contenu** | la boîte est `collapsed = TRUE` : invisible partout, quelle que soit la condition |
| `closest('[data-display-if]')` depuis le widget | le panneau trouvé **par ascendance DOM** | rendait « présent » pour les six, sans jamais discriminer |
| le panneau trouvé **par sa condition**, dans l'onglet | le bon panneau, sans ambiguïté | juste : `none` sur les deux figures de base, `block` sur les quatre ggplot |

C'est la même leçon que le cadre carré des graphiques multivariés, où j'avais
mesuré l'**image** (bien carrée) pendant qu'elle recouvrait tout ce qui la
suivait : **une mesure qui ne porte pas sur ce qui peut casser ne dit rien**, et
elle se trompe toujours dans le sens rassurant.

**Et il faut dire ce que la mesure juste a conclu : le comportement était
correct depuis le début.** Les quatre premières sondes annonçaient un défaut qui
n'existait pas. La condition est malgré tout passée d'un drapeau serveur
(`output$figureGg`) à une lecture directe de `input.epiFigure` — non pour
corriger quoi que ce soit, mais parce qu'elle évite un aller-retour et une
sortie réactive de plus. Documenter un défaut inventé serait pire que ne rien
documenter : on le chercherait.

### Les figures de base ne prennent pas le kit ggplot

La surface 3D et les diagnostics sont tracés en graphiques de base : le thème,
les marges et la taille des clés ne les atteignent pas.
`HSTAT_EPI_FIGURES_BASE` les déclare **à côté du catalogue**, et le panneau de
mise en forme se **retire** pour elles. Offrir un réglage que l'image ignore est
le défaut que ce dépôt traque partout ailleurs.

Les six autres figures sont en ggplot2 et prennent les quatre familles du kit.
L'échelle des forêts est **logarithmique** quand tout est positif : un RR de 2 et
un RR de 0,5 sont le même écart en sens inverse, et une échelle linéaire écrase
le second contre l'axe. La carte de chaleur est **divergente centrée sur 1** —
la valeur neutre d'un rapport est 1, pas la moyenne du jeu.

### Un mot qui peut être une valeur de données n'entre pas au dictionnaire

Neuf chaînes de ce module ont dû être allongées plutôt que traduites :
« Malade », « Sain », « Ensemble », « Temps », « Proportion », « Facteurs »,
« Loi », « Issue », « sujets ». Ce sont toutes des **modalités plausibles** d'une
colonne d'un fichier de santé — traduire « Malade » réécrirait les données que
l'utilisateur était venu lire. Même remède que pour « moyenne » et « faible » :
la phrase entière porte la nuance.

Une colonne filtrée par une **valeur traduite** est par ailleurs une bombe à
retardement : le tableau est construit dans la langue du calcul, la figure filtre
dans celle du rendu. Basculer entre les deux viderait la figure sans un mot. Le
filtre passe donc par une clé stable (`.cle`), jamais par le libellé affiché.

### Le temps a trois sources, et `fmt` n'avait pas de défaut

Deux défauts de la même famille, tous deux sur la lecture de la date, et tous
deux signalés à l'écran.

**Le premier était muet et total.** `hstat_date_parse(x, fmt, lang)` n'a **pas
de valeur par défaut** pour `fmt` ; deux sites l'appelaient nu. L'erreur —
« l'argument "fmt" est manquant, avec aucune valeur par défaut » — ne tombait
que sur une colonne de date en **caractères**, c'est-à-dire le cas d'un CSV
ordinaire : une colonne déjà typée `Date` prend l'autre branche. C'est
exactement pourquoi ni le test du module ni le parcours au navigateur ne
l'avaient vu — les deux travaillaient sur une colonne typée. Les deux sites
passent par `hstat_date_auto()`, qui reconnaît le format et le **dit**.

**Le second était une friction, pas un défaut.** Beaucoup de fichiers de suivi
mensuel ne portent **aucune** colonne de date : ils portent « Mois » en toutes
lettres et « Annee » à côté — la forme d'un registre saisi à la main. Exiger
une date ISO obligeait à rouvrir le fichier dans un tableur pour fabriquer une
colonne que le fichier contient déjà, en deux morceaux.

`hstat_epi_temps()` est la **seule porte** des trois sources — colonne de date,
couple mois + année, ordre des lignes. L'écrire dans chaque analyse ferait
diverger trois copies, et c'est la copie oubliée qui ment.

Quatre décisions, chacune testée :

1. **Le jour est fixé au premier du mois, et c'est une hypothèse, donc elle se
   dit.** Une donnée mensuelle n'a pas de jour ; un lecteur qui verrait
   « 2005-01-01 » sans explication pourrait croire à une mesure du 1er janvier.
2. **La correspondance du mois est exacte, jamais par préfixe.** « ju » ne
   désigne ni juin ni juillet ; en rendre un au hasard décalerait toute la
   série d'un rang — un mois faux est parfaitement plausible en tableau. Les
   noms sont essayés du plus long au plus court et lus dans les **deux**
   langues : un fichier porte les mois qu'il porte, et rien ne dit qu'ils
   suivent la langue d'affichage.
3. **Une année à deux chiffres est refusée, pas devinée.** « 05 » vaut l'an 5
   ou 2005 selon la convention — deux séries distantes de deux millénaires,
   toutes deux plausibles.
4. **Un seul des deux champs ne compose rien, et on le dit.** Le taire
   laisserait croire que la date a été composée alors que le module est retombé
   sur l'ordre des lignes.

Le test exige que les deux chemins donnent **le même** AIC, pas seulement qu'ils
aboutissent : le fichier porte la même information en deux morceaux, un
résultat « calculable » mais différent serait la faute qu'on cherche à éviter.

#### Le chemin inverse : une date complète se décompose

Demandé à l'écran, et c'est l'autre moitié du point précédent : l'utilisateur
porte déjà une date complète (jour, mois, année) et veut en tirer ses trois
morceaux — pour grouper, filtrer, ou ajuster sur la saison et le rythme
hebdomadaire. Le champ acceptait déjà une date complète ; son libellé ne le
disait pas, et rien ne permettait de la décomposer.

**Le type produit n'est pas le même pour tous, et c'est lui qui décide du
résultat plutôt que du confort.** Une covariable entre **linéairement** dans le
modèle : un mois rendu en nombre y dirait « décembre = 12 × janvier », ce qui
est parfaitement plausible en tableau et faux.

| Partie | Type produit | Pourquoi |
|---|---|---|
| Année | entier | une tendance linéaire y a un sens |
| Mois | **facteur** `01`…`12` | un nombre entrerait linéairement |
| Jour du mois | entier | une quantité ; pour lire et filtrer, pas pour ajuster |
| Jour de la semaine | **facteur**, lundi en tête | le rythme hebdomadaire est cyclique, pas ordinal |

**Le facteur n'est pas *ordonné*.** C'est le piège du second rang : R pose alors
des contrastes polynomiaux (`contr.poly`), c'est-à-dire une tendance linéaire,
quadratique, cubique… sur les mois — le défaut qu'on venait d'éviter, sous un
autre nom, et avec des coefficients nommés `.L`, `.Q`, `.C` que personne ne
relie à un mois.

L'assertion porte donc sur la **matrice du modèle**, seul endroit où les trois
codes se distinguent : un facteur ordinaire y donne une colonne `Date_mois08`,
un entier une seule colonne, un facteur ordonné des colonnes en `.L` / `.Q`.

Quatre décisions de plus, chacune testée :

1. **L'extraction ajoute, elle ne remplace pas** — la colonne de date d'origine
   reste, et reste utilisable comme colonne de temps de l'analyse.
2. **Une homonyme n'est pas écrasée.** `Date_mois` déjà présent dans le fichier
   ferait perdre une colonne sans un mot ; `make.unique` distingue, et on le
   dit.
3. **Une ligne illisible est comptée.** Sans ce décompte, la colonne extraite
   porterait des `NA` dont personne ne connaîtrait le nombre.
4. **C'est une action, pas une case à cocher.** Un drapeau lu au moment du
   calcul créerait des colonnes qu'aucun sélecteur n'offre — « déclaré, mais
   inatteignable ». Le bouton les dépose dans le **jeu de travail**, donc elles
   apparaissent aussitôt en covariables, dans les champs Mois / Année, et dans
   tous les autres onglets.

Le dépôt ne passe **pas** par `hstat_reinitialiser_valeurs()` : comme le typage
de l'onglet Nettoyage, l'extraction dérive du fichier courant, elle ne le
remplace pas — purger effacerait l'analyse qui vient de la demander.

##### Lundi et dimanche : `%u` et `%w` ne diffèrent que sur un jour

Trou attrapé par mutation. `%u` numérote 1 = lundi, `%w` 0 = dimanche : sur
**lundi, mardi et jeudi** les deux rendent 1, 2 et 4 — les mêmes valeurs. Mon
jeu d'essai ne portait que ces trois-là, et la mutation `%u` → `%w` passait
donc sans être vue. Un **dimanche** suffit à les séparer, et c'est la cinquième
fois que ce dépôt réapprend qu'une donnée d'essai doit rendre la différence
mesurable.

### Un intervalle trop large est un budget de paramètres, pas un lissage manquant

Signalé à l'écran, capture à l'appui : RR = 19,68 pour un intervalle
**[1,100 ; 352,128]** — un facteur 320 entre les bornes — et la question qui
l'accompagnait : « est-ce possible de faire des lags continus pour réduire
cela ? »

**Les retards sont déjà continus, et c'est mesurable.** `arglag` pose une
spline naturelle sur le retard (`logknots`) depuis toujours : il n'existe pas
de version « discrète » à quitter. Ce n'est donc pas là que se joue la largeur.

La cause est arithmétique, et `hstat_epi_dlnm_budget()` la **compte** plutôt
que de la supposer. Sur l'essai signalé :

| Terme | Paramètres |
|---|---|
| Constante | 1 |
| Surface « Tmax_mean » | 20 |
| Surface « HR » | 20 |
| Saison (harmoniques) | 4 |
| Tendance | 3 |
| **Total** | **48** pour **118** observations |

Soit **2,5 observations par paramètre**. La convention épidémiologique en
demande dix ; en dessous de cinq, les intervalles s'ouvrent — c'est exactement
ce que l'écran montrait. `HSTAT_EPI_BUDGET_SEUILS` déclare les deux bornes une
seule fois (`confortable = 10`, `juste = 5`).

**Le message chiffre les leviers sur ce modèle-là, il ne récite pas une règle.**
« Retirer un nœud à l'exposition économise 10 paramètres ; retirer un nœud au
retard en économise 8 ; ne pas ajuster les expositions les unes sur les autres
en économise 20. » Un conseil qui ne chiffre pas se lit comme un reproche : on
sait que c'est trop, on ne sait pas de combien.

Le budget est **affiché** dans la ligne de synthèse *et* rendu en tableau
(`Budget_parametres`), donc exporté. Une alerte que personne ne lit ne vaut
rien — c'est la moitié du travail déjà oubliée ailleurs dans ce dépôt.

#### La souplesse de la surface devient un réglage, et elle descend jusqu'au linéaire

Elle valait `c(0.25, 0.50, 0.75)` en dur — trois nœuds, quatre degrés de
liberté sur l'exposition, multipliés par ceux du retard. C'est le levier qui
pèse le plus, et il n'était pas atteignable : l'utilisateur voyait l'intervalle
s'ouvrir sans pouvoir rien y faire. `HSTAT_EPI_NOEUDS_EXPO` déclare les cinq
entrées (linéaire, 1 à 4 nœuds) **avec leur coût en df dans le libellé** —
« 3 nœuds » ne dit rien à qui lit un intervalle trop large, « 4 df » le dit.

Mesuré sur l'essai signalé, du plus souple au plus parcimonieux : la largeur de
l'intervalle au P90 passe d'un rapport **24** à un rapport **5**, et les
paramètres de 24 à 12. Un test l'exige (`expect_lt`) plutôt que de le supposer.

**L'entrée linéaire est `fun = "lin"`, jamais une `ns` sans nœud** : `ns()`
refuse un vecteur de nœuds vide. `.hstat_epi_cb()` distingue donc la demande
**délibérée** de zéro nœud — légitime, une réponse monotone n'a pas besoin
d'une spline — de l'effondrement dégénéré d'une variable trop plate, qui reste
refusé et nommé. Sans cette distinction, le réglage le plus utile du panneau
lèverait sur le chemin qu'il existe pour ouvrir.

### Deux expositions ne partagent pas un axe en unités

Demandé à l'écran : représenter simultanément les expositions sur une même
figure. La réponse honnête distingue deux choses.

**L'axe des retards est commun** — c'est un nombre de mois, le même pour
toutes : la figure « effet par retard » se superpose donc nativement, une
courbe par exposition.

**L'axe des expositions ne l'est pas.** Une température en °C et une
pluviométrie en mm n'ont ni la même échelle ni la même unité ; les poser sur un
seul axe donnerait une figure où « 30 » est à la fois une canicule et une
averse. Deux chemins existent, et aucun n'est une superposition brute :

1. **Les facettes** (`scales = "free_x"`) : chaque exposition garde son axe.
2. **L'axe en percentiles** : le rang est **sans dimension**, donc commun. Le
   P90 de la température et le P90 de l'humidité se comparent — c'est
   exactement la lecture que `hstat_epi_dlnm_comparaison()` publie déjà en
   tableau.

`HSTAT_EPI_MULTI_MODES` déclare les deux, et la superposition en valeurs brutes
est **refusée**. Offrir un troisième mode qui écraserait deux unités sur un axe
serait le défaut que ce dépôt traque : une figure parfaitement lisible, et
fausse.

#### Deux listes disaient la même chose, et elles disent l'inverse

`HSTAT_EPI_MULTI_FACETTES` n'en faisait qu'une avec les coupes, et la phrase
affichée sous la figure parlait donc « d'une carte » sur une grille de coupes.
Or les deux se comportent à l'opposé, et c'est mesurable :

| Figure | Les expositions | Les facettes portent | L'axe X |
|---|---|---|---|
| **carte** | en **facettes** | l'exposition | l'exposition, en unités |
| **coupes** | **superposées** | le **retard** | le percentile |

Une carte ne se superpose pas — deux surfaces l'une sur l'autre ne laissent
voir que la dernière. Les coupes, elles, superposent bel et bien, et elles le
peuvent parce que leur axe est **déjà** le percentile, donc sans dimension.

Les tenir dans une seule liste faisait annoncer à l'utilisateur le contraire de
ce que la figure montre. Deux listes **disjointes** — `HSTAT_EPI_MULTI_FACETTES`
et `HSTAT_EPI_MULTI_PCT` — et deux phrases. Ce qu'elles gouvernent vraiment,
c'est le sélecteur de disposition : il ne s'offre qu'aux figures qui savent
porter les deux modes, sinon ce serait un réglage que l'image ignore.

Le forçage du mode dans le constructeur de `coupes` est, lui, **redondant** :
la branche pose son axe en percentiles quoi qu'on lui passe, et une mutation
qui le retire ne change rien. Il reste parce qu'il dit l'intention — la même
décision que pour les gardes de `hstat_coord_mat()` et `hstat_ellipse_ok()` —
mais aucune assertion ne le fige.

#### La couche se choisit par sa géométrie, jamais par son rang

Trouvé en écrivant l'assertion ci-dessus, et c'est la cinquième fois que ce
dépôt le réapprend. `ggplot_build(p)$data[[1]]` est ici le `geom_hline` de
référence : il n'a **pas** de colonne `x`, si bien que `all(x >= 0 & x <= 100)`
y vaut `TRUE` **sur le vide**. L'assertion passait sans rien mesurer — et
elle se trompait, comme toujours, dans le sens rassurant. La couche se relève
donc par `inherits(l$geom, "GeomLine")`.

Détail d'implémentation mesuré : `geom_tile()` et non `geom_raster()`. Deux
grilles d'expositions différentes ne donnent pas un pas régulier, et
`geom_raster` avertit **à chaque rendu** — un avertissement permanent en
console masque les vrais.

### Plusieurs issues se lancent en une fois, et la clé reste plate

Un essai porte rarement une seule issue : prématurés, faible poids de
naissance, mortinaissances se lisent sur le même fichier et avec le même
ajustement. Les relancer une par une, c'est ressaisir dix réglages à chaque
tour — donc en changer un sans le voir.

`hstat_epi_dlnm_multi()` boucle désormais **issue × exposition**. La clé du
résultat reste **plate** : le nom de l'exposition avec une seule issue —
exactement comme avant — et « issue — exposition » au-delà. Tout ce qui lit
`resultats` (sélecteur de figure, tableaux, export, figure multi) continue donc
de fonctionner sans une ligne de plus, et c'est ce qui rend l'extension sûre.
Un test le garde des deux côtés.

**L'ajustement mutuel reste dans une issue.** On ajuste une exposition sur les
autres **expositions**, jamais sur une autre issue : ce serait expliquer une
variable à expliquer par une autre. La colonne `Issue` de la comparaison
**disparaît** quand elle est constante — un même nom répété sur chaque ligne
ferait croire à un choix.

### Le dénominateur peut venir en plusieurs morceaux

Une population **et** une durée d'observation donnent des personnes-mois : sur
l'échelle logarithmique, le produit est la **somme des logarithmes**. Les
déclarer séparément évite de fabriquer la colonne produit dans un tableur, et
c'est tout ce que le champ multiple change.

**Une ligne dont un seul dénominateur manque est écartée.** Un mois sans
naissance vivante n'informe aucun taux, quel que soit le second — et l'usage
courant `log(N + 1)` invente une valeur qui fabrique entièrement le taux de ce
mois-là. Le décompte des lignes écartées est rendu, jamais tu.

### Une mesure d'ambiance n'est pas l'exposition d'une personne

Une station météo mesure l'**ambiance** ; ce qu'une personne subit en diffère
par son logement, son temps passé dehors, sa ventilation. La relation de
transfert usuelle est affine — `personnelle = a × ambiance + b` — et
`hstat_epi_proxy()` l'applique **avant** que les nœuds, la référence et les
percentiles soient calculés : appliquée après, elle ne déplacerait que
l'étiquette de l'axe.

Trois décisions, chacune testée :

1. **L'axe, la référence et les valeurs des tableaux changent ; le RR lu à un
   percentile donné, non.** La transformation est monotone croissante : le 90e
   percentile de l'ambiance *est* le 90e percentile du personnel. C'est
   exactement ce qui autorise à l'offrir — et c'est l'assertion qui sépare une
   transformation d'échelle d'un changement qui déplacerait l'effet.
   `expect_equal(rp$RR, ra$RR)` **et** `expect_false(all.equal(rp$Exposition,
   ra$Exposition))` : sans la seconde, une fonction qui ne transformerait rien
   passerait aussi.
2. **Un facteur nul ou négatif est refusé et nommé.** Nul, il écraserait la
   série sur une constante ; négatif, il **inverserait le sens de l'effet** —
   une protection publiée comme un excès de risque.
3. **Le facteur est propre à chaque exposition.** Un facteur d'infiltration de
   logement n'a rien à voir avec celui d'un polluant ; appliquer le même aux
   deux transformerait une série sans raison. D'où un champ `a` et un champ `b`
   par exposition, chacun traversant `ns()`.

**Et l'erreur de Berkson explique une part des intervalles larges.** Quand une
mesure d'ambiance sert à tout le monde, l'erreur est de type Berkson :
l'estimation ponctuelle reste à peu près non biaisée, mais sa **variance**
augmente. C'est la seconde cause d'un intervalle trop large, après le budget de
paramètres — et elle ne se corrige par aucun réglage : elle se dit.

### Le kit de mise en forme reprend les deux dernières familles de `mod_viz`

Le vocabulaire commun portait quatre familles ; il en manquait deux que
`mod_viz` était seul à offrir, et que l'épidémiologie demandait :

- les **styles** (`StTitre`, `StAxes`, `StGrad`), qui lisent `HSTAT_FONT_STYLES` ;
- les **bornes d'axe** (`Xmin/Xmax/Ymin/Ymax`).

Les bornes passent par `coord_cartesian()`, **jamais par `scale_*_continuous(limits=)`** :
le second *écarte* les observations hors bornes, ce qui recalcule les
statistiques de couche, tandis que le premier ne fait que cadrer. Et la coord
n'est posée **que si une borne est remplie** : en poser une systématiquement
remplacerait celle qu'un constructeur aurait choisie, sans un mot.

La valeur par défaut des quatre champs est `NULL`, jamais `NA` :
`numericInput(value = NA)` rend `value="NA"` dans le HTML, ce qu'un test du
dépôt barre déjà.

### L'étiquette de la ligne de référence se pose à côté du trait

`hstat_ligne_repere()` rend **une liste de couches** — le trait, et le texte
quand on le demande — plutôt que le trait seul. `HSTAT_EPI_REPERE_POS` et
`HSTAT_EPI_REPERE_COTE` déclarent les placements une seule fois.

Le piège est « milieu » : il a besoin de l'**étendue de l'autre axe** pour
savoir où est le milieu. Sans elle, on retombe sur « haut » plutôt que de poser
l'étiquette hors du cadre, où elle disparaîtrait sans un mot. L'ordonnée le
prouve dans le test — finie avec l'étendue, infinie sans : c'est l'assertion
qui distingue les deux codes.

### La boîte de mise en forme vit sous celle d'export

Demandé à l'écran. Elle occupait la colonne des réglages d'analyse, où elle
poussait hors de l'écran ce qu'on venait régler ; elle est désormais en
largeur 8, **sous** l'export, avec le graphique visible au-dessus pendant qu'on
la règle. C'est exactement le déplacement déjà fait pour les options du
post-hoc, et pour la même raison.

### Le bouton d'export rendait un gestionnaire que personne ne gardait

Signalé à l'écran — « je n'arrive pas à télécharger les graphiques ».

`hstat_export_plot_handler()` **rend** un `downloadHandler` ; les dix-sept
autres sites du dépôt l'affectent à `output$<préfixe>Dl`. L'épidémiologie
l'appelait **nu** : le gestionnaire était construit, puis jeté. Le bouton
restait affiché, et ne produisait rien.

**Et le test qui devait le garder comptait l'appel au lieu de l'affectation.**
Son motif s'arrêtait à `hstat_export_plot_handler\(input, "([A-Za-z0-9_.]+)"` :
il comptait donc un producteur là où il n'y en avait aucun — exactement le
défaut qu'il existe pour voir. Le `output$X <-` fait désormais partie du motif,
et la mutation qui remet l'appel nu le fait échouer.

### Onze tableaux calculés, trois affichés

`tables()` rend, sur un plan à deux issues et deux expositions : la
comparaison, le budget de paramètres, **deux tableaux par couple**, les
fenêtres de retard et la colinéarité — onze. L'interface en portait **trois**,
dans des emplacements figés. Les huit autres étaient calculés, **exportés**, et
jamais montrés : on lisait un classeur plus riche que l'écran qui l'avait
produit.

L'onglet « Tableaux » les émet tous, chacun sous son nom — **échappé**, puisque
ce nom porte une colonne du fichier (`Cumul_<exposition>`).

**Le plafond existe parce qu'un identifiant de sortie ne se retire pas.** Shiny
garde un observateur par sortie enregistrée ; sans borne, un plan à dix issues
et six expositions en poserait cent vingt-deux. Les rendus se posent donc une
seule fois, hors de tout observateur — les réenregistrer à chaque calcul
empilerait un observateur par passage —, et `local()` fige le rang, sans quoi
les quarante fermetures liraient la **dernière** valeur de `k` : le piège déjà
documenté pour `force(id)`.

Au-delà du plafond les tableaux restent dans l'export, **et on le dit**.

### La loi se choisit en deux temps, et ce n'est pas un détour

« Automatique » ne comparait que Poisson et la binomiale négative par AIC ;
sous Poisson surdispersé il se contentait de **conseiller** quasi-Poisson — un
réglage que l'utilisateur devait aller changer à la main, sur une analyse qu'il
croyait déjà ajustée au mieux.

On ne peut pas simplement ajouter quasi-Poisson au concours d'AIC : **un
quasi-modèle n'a pas de vraisemblance, donc pas d'AIC.** `stats::AIC()` y rend
`NA`, et `which.min` désignerait alors le survivant — le piège déjà documenté
ici. Ce sont deux questions distinctes :

1. l'AIC entre Poisson et binomiale négative dit quel **ajustement** est meilleur ;
2. la surdispersion dit si la **fonction de variance** tient — ce que l'AIC ne
   voit pas.

Sous Poisson surdispersé, les intervalles sont trop étroits : des effets
ressortent « significatifs » sans l'être. Un résultat faux et plausible, la
forme la plus coûteuse.

`hstat_epi_famille_auto()` porte la règle **hors du bloc d'ajustement** : dans
le corps de `hstat_epi_dlnm()` la branche quasi-Poisson n'est atteignable qu'en
faisant échouer `glm.nb`, donc intestable en pratique. Le seuil est testé des
deux côtés de sa frontière.

### Six réglages d'étiquette, une figure qui les lisait

Les réglages du repère (affichage, texte, position, côté, taille, style)
n'étaient lus **que** par « effet cumulé ». Sur la carte et les coupes,
l'utilisateur les déplaçait sans que rien ne bouge — « déclaré, lu, mais jamais
utilisé ». Et la figure multi ne recevait **aucune** option : elle était
appelée sans elles.

`.hstat_epi_repere_couche()` porte le repère, et `opts_fig()` fait voyager les
trois familles vers **les deux** constructeurs.

**La règle de placement : le repère se pose là où l'axe X porte l'exposition.**
Sur l'axe des retards il n'aurait aucun sens — une référence d'exposition n'est
pas un nombre de mois. Et **sur un axe en percentiles il se pose à son
percentile, jamais à sa valeur** : 29,7 posé sur un axe de 0 à 100 tomberait au
trentième centile par coïncidence d'échelle — faux, et parfaitement plausible.

En facettes, aucun repère : chaque exposition a sa référence et son axe, un
trait unique serait faux pour toutes sauf une. C'est la règle déjà écrite pour
les essais DL50 de mortalités naturelles différentes.

### L'échelle des facettes est un choix, et les quatre lectures sont légitimes

`scales = "free_x"` était écrit en dur. C'est le bon défaut quand les unités
diffèrent — mais il interdit précisément ce qu'on veut parfois lire : deux
panneaux dont les axes Y **coïncident**, seul cadre où l'amplitude des RR se
compare. À l'inverse, des échelles libres des deux côtés font paraître un effet
de 1,05 aussi ample qu'un effet de 3.

Aucune n'est plus juste : le libellé dit ce que chacune permet de comparer.

### La carte change de couleurs, jamais de nature

Une carte de température se lit en bleu-rouge ; une pluviométrie, une humidité
ou un polluant appellent d'autres couleurs — le bleu y dit « beaucoup », pas
« peu ».

**Ce qui ne se négocie pas, c'est que l'échelle reste divergente et centrée sur
1.** Le RR est un rapport : un RR de 2 et un RR de 0,5 sont le même écart en
sens inverse. Une palette séquentielle ferait passer « aucun effet » pour une
couleur quelconque au milieu du dégradé, et la moitié protectrice de la carte
deviendrait illisible. Le catalogue offre donc des **triplets**, jamais un type
d'échelle — et le test vérifie le centrage sur chacun.

### Les percentiles se matérialisent sur la courbe, avec leur RR

Demandé à l'écran, figure de thèse à l'appui : un point à chaque percentile
d'intérêt, étiqueté « P90 / RR=1,23 ». C'est le chiffre du tableau, posé là où
il se lit.

**La liste est un réglage, pas une constante** : un essai de canicule regarde
P95 et P99, un essai de froid P1 et P5.

Deux points de construction : le RR marqué est **lu sur la grille de
prédiction**, jamais recalculé — sinon le point flotte à côté de la ligne qu'il
désigne — et les marqueurs se posent **après** la courbe, un point dessous
disparaîtrait derrière elle.

### Une fenêtre de retard porte la covariance de ses retards

Demandé à l'écran, tableau de thèse à l'appui : publier le RR cumulé **sur un
intervalle** de retards — « Lag 0-1 mois (court terme) », « Lag 2-4 mois
(différé) ».

**Ce n'est ni une somme ni un quotient, et c'est tout le piège.** On ne peut ni
additionner les RR de chaque retard (ils se multiplient), ni diviser deux
cumuls pour obtenir leurs bornes : les retards d'un même modèle sont
**corrélés**. Mesuré sur deux fenêtres couvrant tout le décalage — les RR se
multiplient bien pour redonner le cumul (0,3894 contre 0,3893), mais les
largeurs d'intervalle ne s'additionnent pas du tout (1,61 + 0,81 contre 1,36).

L'effet d'une fenêtre est `w'b`, où `w` est la **somme** des lignes de la base
croisée sur les retards de la fenêtre ; sa variance est `w'Vw`, qui porte la
covariance complète.

**La reconstruction est vérifiée contre `crosspred`**, et c'est ce qui autorise
à s'en servir là où `crosspred` ne rend rien : sur chaque retard pris seul et
sur le cumul entier, l'estimation **et** l'erreur-type coïncident à 1e-8.

#### L'ordre des colonnes de la base croisée, et l'exposition qui se cale

Deux pièges, tous deux mesurés.

**L'ordre** : les colonnes sont `v1.l1, v1.l2, …` — l'exposition varie le plus
**lentement**, le retard le plus vite. `outer()` range à l'inverse (colonnes
d'abord) ; l'employer nu donnait des RR parfaitement plausibles et faux —
0,0122 attendu, **−0,2328** rendu. Une mutation le garde.

**Le calage** : évaluée au percentile exact, la fenêtre entière rendait 0,3902
là où le tableau des effets cumulés affichait 0,3893 — deux « P90 » différents
dans le même rapport, pour un écart qui n'est qu'un pas de grille. L'exposition
se cale donc sur la grille de prédiction, comme `hstat_epi_dlnm_rr()`, et c'est
ce qui rend l'invariant « fenêtre entière = cumul » **exact**, donc testable.

Les bornes d'une saisie inversée sont remises dans l'ordre, ce qui déborde est
ramené au décalage du modèle, et **ce qui ne se lit pas est nommé** — une
fenêtre disparue ferait publier un tableau incomplet sans que rien ne le dise.

## Audit de sécurité du module d'épidémiologie

Mené en **attaquant** le module, pas en le relisant. Deux vraies failles, et
elles ont la même signature : un résultat publiable, faux, que rien ne signale.

### Une référence hors de l'étendue rendait 0 ou l'infini

La spline n'est définie que sur l'étendue observée ; au-delà elle extrapole
sans borne et le rapport explose. Mesuré sur une exposition allant de 18,4 à
22,7 :

| Référence demandée | RR au P90 |
|---|---|
| `1e12` | **0** |
| `-1e12` | **Inf** |

Ni l'un ni l'autre ne lève : le tableau sort complet, avec un RR de zéro ou
l'infini sous une étiquette de percentile.

On **ramène** dans l'étendue plutôt que de refuser — une référence légèrement
hors bornes est une saisie ordinaire, et l'analyse reste juste une fois
ramenée — mais on le **dit**, sinon l'utilisateur lit des RR rapportés à une
référence qui n'est pas la sienne. Après correction : 0,29 et 0,34.

### Un décalage négatif était ramené à zéro en silence

Le modèle cessait alors d'être un modèle **à retards distribués** — une seule
colonne de surface au lieu de six — et rien ne le disait. Le négatif est
refusé ; un décalage illisible retombe sur le défaut, et le repli est **nommé**
plutôt que deviné.

### Ce que l'attaque a écarté, et pourquoi

- **Injection par un nom de colonne.** La surface entre au modèle sous un nom
  **stable** (`cb1`), jamais sous celui de la colonne : `as.formula` refuse
  accents, espaces et parenthèses, et les contourner par des accents graves
  casserait l'appariement des coefficients. Vérifié : aucun coefficient ne
  porte la charge, et le nom traverse les tableaux **intact** — on n'altère pas
  la donnée, c'est l'échappement au rendu qui empêche le balisage.
- **Texte du repère.** Il reste une **donnée de couche** : ggplot dessine du
  texte, il n'interprète pas de HTML.
- **Réglages d'apparence hostiles.** Palette, échelle de facettes, percentiles,
  tailles : neuf valeurs hostiles essayées sur chacun, aucune ne lève. C'est ce
  qui compte — une erreur dans un constructeur de figure emporte la sortie
  entière, donc tout l'onglet.
- **Noms de feuille Excel.** Les caractères qu'Excel refuse feraient tomber
  l'export **entier** pour un seul nom de colonne : `hstat_feuille_nom()` les
  retire et tronque à 31 caractères.

## Le test de performance mesure un compte, jamais une durée

Deux assertions de temps ont été écrites, et **les deux étaient fausses dans le
sens rassurant** — la troisième fois dans ce dépôt.

La première comparait le coût de deux surfaces à celui de quatre. Mesuré :
**2,04 s pour deux et 0,32 s pour quatre** — le premier appel paie le
chargement de `dlnm` et la compilation. Le rapport sortait à 0,16, si bien
qu'une implémentation **quadratique** l'aurait passé aussi.

La seconde comparait cinq figures à un ajustement : 0,767 s contre 0,020 s,
soit un rapport de 38 — et elle ne l'a pas signalé parce qu'elle se **sautait**
sur un ajustement trop rapide. Un test sauté ressemble à un test qui passe. Le
rapport de 38 ne disait d'ailleurs rien d'un réajustement : `ggplot_build` sur
une carte de plusieurs milliers de cases est simplement cher.

Les deux mesurent désormais un **compte**, exact et indépendant de la machine :

- `hstat_epi_dlnm_multi` appelle l'ajustement **exactement** une fois par
  couple issue × exposition — deux puis quatre, jamais quatre puis seize ;
- construire une figure ne déclenche **aucun** ajustement, six palettes et
  quatre échelles confondues.

Les deux mutations correspondantes sont attrapées.

### `dlnm` 2.4.7, et pourquoi pas la version courante

La version HEAD du miroir CRAN exige **R ≥ 4.4** ; l'environnement de ce dépôt
est en 4.3.3. La 2.4.7 se contente de R ≥ 3.2 et porte tout ce dont le module a
besoin. `tsModel` est sa dépendance, prise au même miroir.

`dlnm` et `survival` sont **nommés dans la liste de la CI**. `survival` est un
paquet recommandé, donc presque toujours présent — et c'est précisément la raison
de le nommer : ce qui n'est pas déclaré n'est pas garanti, et un test sauté
ressemble à un test qui passe.


## Une valeur jetée : le kit de mise en forme ne s'appliquait sur aucun module

Signalé à l'écran — « malgré avoir coché le tracé de x et y, les axes de tracés
n'apparaissent pas ». La cause n'est pas dans le kit, elle est dans une ligne
sans affectation, et sa portée dépasse de loin ce qui était signalé.

`hstat_apply_plot_opts()` écrivait :

```r
  g + hstat_plot_extras_theme(hstat_plot_extras_lire(input, prefix, familles))
  # la ligne suivante repart de `g`, celui d'AVANT
  g <- g + ggplot2::theme(plot.title = ..., axis.title = ..., axis.text = ...)
```

La valeur est **jetée**. Rien ne lève, rien n'est vide : les **neuf** réglages
du kit — trait des axes, sa couleur, son épaisseur, taille des clés de légende,
quatre marges — étaient déclarés, lus, et **sans aucun effet**, sur les
**quatre** modules servis par ce kit : ML, Deep Learning, séries temporelles,
épidémiologie. C'est le plus trompeur des trois défauts que ce dépôt traque, et
il touchait le point de passage commun plutôt qu'une copie.

Mesuré sur la figure construite, réglages demandés contre thème obtenu :

| Réglage demandé | avant | après |
|---|---|---|
| trait des axes, rouge, 2,5 | `element_blank` | `element_line` #FF0000, 2,5 |
| marge haute 40 pt | **6,5 pt** (le défaut du thème) | 40 pt |
| clés de légende 2,5 lignes | 1,2 ligne | 2,5 lignes |

**Et le test qui gardait le kit ne pouvait pas le voir** : il cherchait l'appel
`hstat_plot_extras_theme(` dans le source de chaque module servi. L'appel était
bien là — c'est sa valeur qui se perdait. Une assertion qui compte les appels ne
garde rien ; c'est l'**effet sur le thème construit** qui se vérifie désormais,
et il a été vérifié comme échouant sur la version d'avant correction.

Détail de méthode, et c'est la cinquième fois dans ce dépôt : ma **première**
mesure employait le préfixe `epiMef` au lieu de `epiG`. Elle annonçait bien
`element_blank`… mais elle l'aurait annoncé sur du code corrigé aussi, puisque
aucune entrée ne correspondait. **Une mesure qui ne porte pas sur ce qui peut
casser ne dit rien**, et elle se trompe toujours dans le sens rassurant. La
mesure juste compare les deux codes sur le même préfixe.

Les **quatre marges du test portent quatre valeurs différentes** (40, 41, 42,
43) : un kit posé de travers — l'ordre haut/droite/bas/gauche échangé — ne
passerait pas davantage. Quatre fois la même valeur rendrait l'assertion aveugle
à cette faute-là.

Le commentaire « le kit se pose en dernier » a été recalé : il se pose **après
le thème**, qui est la seule contrainte réelle (un thème complet remplace tout
ce qui le précède). Ce qui suit — la face des textes, le recadrage — ne touche
ni l'axe, ni les marges, ni les clés. Une documentation qui décrit un ordre que
le code ne tient pas se retourne contre celui qui la lit.

### « Nommer la ligne de référence » ne commande que le nom

Trouvé en branchant le réglage suivant. `.hstat_epi_repere_couche()` commençait
par `if (!isTRUE(rp$montrer)) return(NULL)` : décocher la case effaçait le
**trait** lui-même, et non son étiquette. Or le trait est la **référence à
laquelle tous les RR se rapportent** — la figure perdait son point d'appui pour
un libellé qui ne parle que du nom.

C'est le défaut que ce dépôt traque sous une autre forme : un réglage qui fait
davantage que ce que son libellé annonce. L'étiquette seule disparaît désormais.

### L'épaisseur de la ligne de référence est un réglage

`hstat_ligne_repere()` prenait déjà `epaisseur` ; l'épidémiologie ne la lui
passait pas et héritait de 0,5 sans pouvoir en changer. Un curseur la porte
(0,1 à 3).

La carte s'intitule désormais **« Ligne de référence »** et non « Étiquette de
la ligne de référence » : un titre qui ne parle que de l'étiquette en portant
l'épaisseur du **trait** ferait chercher ce réglage ailleurs — c'est le même
arbitrage que « Mise en forme générale », qui ne nomme aucune famille pour
rester vrai quel que soit son contenu.

Le test lit l'épaisseur **deux fois, à deux valeurs** (2,4 puis 0,8) : une
valeur codée en dur satisferait une lecture unique.

### Les fenêtres de retard sont une option

Toutes les études ne publient pas de RR par fenêtre, et le bloc posait un
tableau de plus **par exposition**, à l'écran comme dans le classeur exporté.
Une case le commande, décochée par défaut.

**Décochée, on ne retombe pas sur le catalogue par défaut.** `fenetres()` rend
une liste vide, pas `HSTAT_EPI_FENETRES` : y retomber poserait les tableaux que
l'utilisateur vient de retirer, et la case serait un réglage que l'application
ignore — exactement ce que ce dépôt corrige ailleurs.

### Cinq modules d'application rejoignent « 3. Analyses statistiques »

La section s'appelait alors « 3. Relations & inférence » ; elle a été renommée
en 1.36.3 (voir « La barre latérale se lit sans plisser les yeux »).

Rendement/Gain de rendement, Seuils d'efficacité, Diversité écologique,
Épidémiologie et DL50/CL50 quittent « 5. Planification & outils ». Ce sont des
analyses inférentielles — elles estiment, testent et publient des intervalles —
et non des outils de préparation ; la section 5 garde le plan d'expérience et
les doses & dilutions, qui se calculent **avant** l'essai.

Le test mesure le **menu rendu**, pas l'ordre des lignes du fichier : un item
déplacé dans un autre conteneur sortirait au même rang de source et à une tout
autre place à l'écran. Il vérifie **les deux moitiés** — les cinq sous la
section 3, et `design`/`dosage` toujours après la section 5 : sans la seconde,
une interface qui aurait tout empilé sous la section 3 passerait aussi.

**Une assertion existante a dû être réécrite, et il faut dire laquelle.**
« *Gain de rendement* se place entre le plan et les seuils » exigeait
`design < yield` — le rendement venant **après** le plan d'expérience, dans
l'ordre où l'on travaille. C'est une autre lecture du menu, légitime elle
aussi ; le rangement retenu classe par **nature d'analyse**. Ce qui restait
vrai a été gardé (`yield < threshold` : on calcule un rendement avant de le
comparer à un seuil), et la raison du changement est écrite dans le test plutôt
que l'assertion supprimée en silence — une assertion qui disparaît sans motif
se relit comme un oubli.


## Le kit passe de quatre familles à neuf, et deux modules les prennent

Demandé à l'écran : « toutes les options de modification de graphique qui se
trouvent dans *Visualisation des données* » doivent être dans **Diversité
écologique** et **DL50/CL50**.

**La réponse n'est pas de recopier une treizième fois.** Le kit par familles
existait déjà (`hstat_plot_extras_ui` / `_lire` / `_theme`) avec quatre
familles ; il en porte neuf. Ce qui manquait aux deux modules y entre une
seule fois, et les onze autres panneaux peuvent le prendre demain sans une
ligne :

| Famille ajoutée | Réglages | Où elle s'applique |
|---|---|---|
| `styles` | style du titre, des titres d'axes, des graduations | `theme()` |
| `angles` | inclinaison des graduations X **et** Y | `theme()` |
| `legende` | titre de légende, taille du titre, taille du texte | `theme()` + `labs()` |
| `bornes` | X min/max, Y min/max | `coord_cartesian()` |
| `pas` | pas des graduations X et Y | l'**échelle** |

### Les bornes et le pas ne sont pas un thème

`hstat_plot_extras_theme()` rend un `theme()`, qui ne porte ni cadrage ni
graduations. D'où une **seconde** fonction, `hstat_plot_extras_scales()`, que
le module pose sur le graphique. Les deux lisent la même liste : un module qui
n'appellerait que la première perdrait le pas et les bornes sans un mot — c'est
ce que le test vérifie *sur le module*, pas sur l'aide.

### `hstat_plot_opts_ui` cesse de déclarer sa propre copie

Elle portait les styles et les bornes **en dur**, alors que ce sont exactement
deux des familles. Elle les prend désormais au kit. **Les suffixes n'ont pas
bougé** (`<préfixe>StTitre`, `<préfixe>Xmin`…), ce qui est la condition pour
que les quatre modules servis — ML, Deep Learning, séries temporelles,
épidémiologie — ne voient rien changer : un renommage aurait débranché leurs
réglages en silence. Mesuré après coup sur un graphique construit : faces,
trait des axes, marges, clés et cadrage identiques.

### Un `element_markdown` refuse la fusion, et seulement là où ggtext est là

Le piège le plus coûteux de ce lot, trouvé en branchant `styles` sur la
diversité. ggplot2 **refuse** de fusionner deux éléments de classes
différentes :

```
Only elements of the same class can be merged
```

Le module pose son titre en `element_markdown()` — pour que le markdown d'un
titre soit rendu — et le `element_text()` du kit faisait **lever la
construction entière**. Or `element_markdown` est un aiguillage : sans ggtext
il retombe sur `element_text` et tout marche. La panne dépend donc de
l'environnement, ce qui est la pire à diagnostiquer, et elle ne se serait pas
vue ici.

D'où `hstat_plot_extras_theme(o, titre = FALSE)` : le kit fournit la **valeur**
du style, le module l'applique sur son propre élément. Une mutation le garde —
elle fait lever la figure, exactement comme le défaut d'origine.

### Le pas modifie l'échelle posée, il n'en ajoute pas une seconde

Deux `scale_y_continuous()` ne s'ajoutent pas : le second **remplace** le
premier en avertissant. Sur la DL50, cela coûterait l'étiquetage : son axe X
porte des log₁₀ affichés **en doses**, et une échelle neuve rendrait des log
nus. `.hstat_extras_pas()` écrit donc les graduations sur l'échelle existante
et n'en ajoute une que s'il n'y en a aucune.

Mesuré sur l'essai de référence — le pas de 1 en log₁₀ donne bien les décades,
et les étiquettes restent des doses :

| | sans pas | pas X = 1 |
|---|---|---|
| axe X | 0,001 · 0,00316 · 0,01 · 0,0316 | **0,001 · 0,01** |
| axe Y | −2 · 0 · 2 | **−3 … 3** (pas Y = 1) |

### Un axe discret n'a pas de pas, et le défaut est prudent

« Une graduation sur deux » n'a aucun sens sur des noms de traitement, et poser
une échelle continue par-dessus ferait lever ggplot sur « Discrete value
supplied to continuous scale » — donc tomber l'onglet entier pour un réglage
d'habillage. Quand on ne peut pas établir que l'axe est numérique, **on ne pose
rien** : un pas absent est un réglage qui manque, un graphique qui ne se trace
plus est un onglet perdu.

#### Le mappage s'évalue, il ne se lit pas au nom

Ma première version prenait `all.vars(mapping)[1]`. Sur
`aes(y = .data[["Valeur"]])` — **l'idiome dominant de ce dépôt**, celui de tout
graphique bâti sur un nom de colonne variable — elle rendait « .data », absent
des colonnes, et concluait « axe discret ». Le pas ne s'appliquait donc
**jamais** sur le cas général, et rien ne le disait : le réglage existait, se
déplaçait, et l'image ne bougeait pas.

Le mappage est désormais **évalué** contre le tableau, avec `.data` lié à
celui-ci — les deux idiomes passent, sans dépendance nouvelle, et
`baseenv()` en environnement englobant empêche de résoudre un nom quelconque au
passage. Une mutation qui remet `all.vars` fait échouer les deux tests de pas.

### Ce que chaque module prend, et ce qu'il garde

**Diversité écologique** prend les neuf familles. Ses deux réglages qui
faisaient doublon ont disparu au profit du kit : `divTitreStyle` → `divXStTitre`,
`divAngleX` → `divXAngleX` (et l'axe Y, qu'elle n'avait pas). Elle garde ses
**tailles** nommées, que le kit n'a pas.

**DL50/CL50** ne prend que `angles` et `pas`. Il portait déjà sa police, ses
bornes, et des **styles plus fins que le kit** — X et Y séparés. Lui poser ces
familles-là aurait déclaré deux réglages pour un même trait, et c'est le
second, invisible, qui finit par mentir. Son `gGradXAngle` cède la place à la
paire du kit : il n'avait d'angle que sur X, et la convention du dépôt en veut
deux, de 0 à 90°.

Ce qui reste **volontairement hors du kit** est ce qui parle des données d'un
module et non de sa mise en forme : le type de graphique, la géométrie, la
palette, les valeurs portées sur les barres, l'éditeur d'étiquettes par niveau
et le rendu interactif. Les y mettre donnerait des réglages que l'image ignore.

### Un enfant qui fixe sa propre face n'hérite rien de son parent

Trouvé **au navigateur**, et par rien d'autre : changer le style des titres
d'axes de la diversité rendait un PNG **identique à l'octet près** — 20 814
octets avant, 20 814 après.

Le kit pose `axis.title`. Ce que la figure trace est `axis.title.x`, que le
module construit par `hstat_axe_titre_lire()` — un `element_textbox` qui fixe
**sa propre** face à « plain ». Un enfant qui déclare une propriété n'hérite pas
celle du parent : le réglage était déclaré, lu, appliqué au thème, et sans le
moindre effet. Le style se passe donc à l'aide, comme la taille l'était déjà.

**Et mon test ne pouvait pas le voir : il mesurait `axis.title`, le parent.**
C'est la même faute que le cadre carré mesuré sur l'image pendant qu'elle
recouvrait ce qui la suivait, et que la sonde au mauvais préfixe du lot
précédent. **Une mesure qui ne porte pas sur ce qui peut casser ne dit rien**,
et elle se trompe toujours dans le sens rassurant. Le test lit désormais
`axis.title.x` et `axis.title.y`, et une mutation qui retire le passage du
style le fait échouer sur les deux.

Corollaire de méthode : le parcours au navigateur n'est pas une formalité de
fin de lot. Ici il a trouvé ce que 605 tests laissaient passer, parce qu'il
regarde les **octets de l'image** et non une propriété choisie à la main.

### Le défaut du kit ne s'élargit pas quand son catalogue s'élargit

Le défaut le plus coûteux de ce lot, et c'est une **mesure** qui l'a imposé, pas
une relecture. Les cinq familles nouvelles étaient d'abord entrées dans le
**défaut** de `hstat_plot_extras_ui()`. Or `mod_yield` appelle le kit **sans
nommer de familles** — et déclarait déjà chez lui `yieldAngleX`, `yieldAngleY`,
`yieldLegendeTitre` et `yieldPasY`.

Résultat : **quatre identifiants en double dans la page rendue**, donc deux
réglages pour un même trait, dont un seul agit. Rien ne lève, rien ne s'affiche
de travers. C'est le test des identifiants dupliqués qui l'a vu — pas moi.

Un module qui écrit `hstat_plot_extras_ui(ns, "x")` demande **le kit tel qu'il
était** ; l'élargir sous lui est exactement le contraire de « se prend par
famille ». `HSTAT_PLOT_EXTRAS_DEFAUT` garde donc les quatre familles d'origine,
`HSTAT_PLOT_EXTRAS_FAMILLES` nomme les neuf, et une famille nouvelle se demande
**nommément**. Une mutation qui recolle les deux fait échouer le test.

Corollaire : la liste plate `HSTAT_PLOT_EXTRAS` **dérive** désormais de la carte
par famille. C'étaient deux déclarations de la même chose, tenues d'accord par
une assertion ; la faire dériver rend la divergence impossible plutôt que
détectable. L'assertion devenue tautologique est remplacée par celle qui garde
encore quelque chose : les familles sont **disjointes** — un réglage rangé dans
deux d'entre elles serait déclaré deux fois par un module qui prend les deux.

### La lecture porte les mêmes familles que la déclaration

Défaut introduit puis attrapé à la mesure : j'avais ajouté `angles` et `pas` à
l'**interface** de la DL50 sans les ajouter à sa **lecture**. Les curseurs
s'affichaient, se déplaçaient, et la figure ne bougeait pas — le défaut que ce
dépôt traque, reproduit par inadvertance en le corrigeant ailleurs. Le test
l'exige désormais explicitement (`graphe_opt()$extras$familles`), et la
mutation correspondante échoue sur trois assertions.

## Audit 1.15.1 : six résultats faux, une adresse trop libre

Mené comme les précédents : chaque constat a été **déclenché** par un script
avant d'être corrigé, puis rejoué sur le code corrigé.

### Six résultats plausibles et faux

| Site | Entrée | Ce qui sortait |
|---|---|---|
| `hstat_epi_smr()` | taux de référence manquant sur des lignes | ses événements comptés dans O, ses attendus retirés de E : **SMR 2, « excès »** au lieu de 1 |
| `hstat_epi_impact()` | groupe exposé vide (A = B = 0) | la garde venait **après** Haldane, qui ajoute 0,5 partout : **RR 1,0 [0,13 ; 7,75]** pour un groupe sans sujet |
| `hstat_epi_survie()` | âge continu en premier facteur | **57 strates** de Kaplan-Meier, log-rank à 56 ddl, p = 8,6e-21, là où le Cox sur la même variable rend p = 0,45 |
| `build_series()` (séries) | une date illisible au milieu du fichier | `order()` range les NA à la fin : la valeur sans date devenait la **dernière** observation, donc une valeur du jeu de test |
| `hstat_dose_bilan()` | sens « grammage », concentration en g/kg | un produit **solide** dosé en mL/ha, alors que le sens « dose » le rendait en kg/ha |
| suppression / filtre de lignes | jeu à une seule colonne | `[-rows, ]` le réduisait à un **vecteur**, pour toute la suite de la session |

Au-delà de `HSTAT_EPI_KM_GROUPES_MAX` (10) valeurs, une variable numérique
reste au Cox, qui sait la traiter, et Kaplan-Meier porte la courbe d'ensemble —
**et on le dit**. Un facteur 0/1 reste un groupe.

### `hstat_contenu_sur()` : quatorze téléchargements pouvaient rendre du HTML

Un `req()` dans un `content =` lève une erreur silencieuse : Shiny renvoie sa
page HTML sous le nom `.csv` ou `.xlsx`. Quatorze contenus en portaient un, avec
un bouton visible avant tout calcul. L'enveloppe écrit à la place un fichier
**valide du format demandé** — CSV, classeur, image, archive — qui porte le
motif ; le format se lit sur l'extension du fichier temporaire, que Shiny tire
du nom du téléchargement. Un `validate()` y écrit son propre message.

Un test balaie les `downloadHandler` de l'application et échoue sur tout
contenu portant `req(` ou `validate(` sans l'enveloppe ; il a été vérifié comme
échouant quand on en retire une.

L'enveloppe a été posée **par l'analyseur**, et le piège des colonnes en octets
s'est présenté une fois de plus, doublé d'un second : `mod_tests.R` mélange les
fins de ligne. Découpé sur `\r\n`, il donnait des positions décalées de
plusieurs lignes et un fichier qui ne s'analysait plus. On découpe sur `\n`, on
retire le `\r` final avant l'analyse, et l'on compte en octets.

### Le nombre de classes des partitions est borné côté serveur

`k <- input$mv_kmeans_k %||% 3` : `%||%` laisse passer `NA`, et le `min = 2` du
champ n'est qu'affiché. k = 1 faisait tomber la projection des centres, un champ
vidé levait « missing value where TRUE/FALSE needed ». Les six sites (k-means,
k-modes, k-prototypes) et le panneau de la HCPC passent par
`hstat_borne_client()`, aux bornes de leur champ.

### Les mois abrégés sans point

« févr », « fév », « 25-sept-2024 » étaient refusés : la table ne connaissait
que « févr. ». `.hstat_mois_variantes()` porte désormais la table unique des
deux lecteurs, variantes sans point comprises, et le contrôle d'aller-retour
ramène les noms de mois à leur **numéro** avant de comparer — sans quoi
« 03 févr. 2024 » était lue juste, puis refusée par sa propre relecture, qui
écrit « février ». La correspondance reste exacte : « ju » ne désigne rien.

### L'adresse d'un service d'IA : http et https, rien d'autre

L'adresse se saisit dans le navigateur, et `httr` passe par curl, qui ouvre
aussi `file://`, `ftp://`, `gopher://` et `dict://`. Sur un serveur partagé, un
visiteur faisait lire au processus R un fichier du disque, ou parler un autre
protocole à un service interne. `hstat_ai_url()` rend désormais la chaîne
**vide** pour tout autre schéma, `.hstat_ai_post()` refuse avant tout réseau,
et le diagnostic le dit. Jamais de repli silencieux sur l'adresse du
fournisseur : l'utilisateur croirait parler au service qu'il a désigné.

Ce qui reste permis, délibérément : `http://127.0.0.1` — c'est le serveur
local, la seule offre gratuite et hors ligne. Bloquer les adresses privées
fermerait précisément celle-là.

### La préparation des données ne dépend pas de l'habillage

`plotData()` (Visualisation) prenait une dépendance sur le thème, le format
d'affichage des dates et le **titre du second axe** — qui se tape lettre par
lettre. Chaque frappe refaisait toute la préparation, agrégation comprise. Le
réactif du graphique les lit déjà : ils quittent celui des données.

### Ce que l'audit a écarté, et pourquoi

- **`input$tsOLwd` « jamais déclaré »** : il l'est, par
  `paste0(prefix, "Lwd")` dans `hstat_plot_opts_ui()`. Un balayage qui cherche
  le littéral ne voit pas un identifiant composé.
- **La raréfaction au-delà de l'effectif total rend la richesse observée** :
  c'est aussi ce que rend `vegan::rarefy()`, la référence des tests.

## Le séparateur décimal se choisit avant de télécharger

Demandé à l'écran : choisir, **avant** de télécharger, entre la virgule et le
point — pour les tableaux **et** pour les figures qui portent des nombres. Un
tableur réglé à la française lit « 1.5 » comme du texte ou une date ; un tableur
anglais lit « 1,5 » comme deux colonnes. Aucun des deux n'est juste pour tout
le monde : c'est un réglage, et il appartient à l'utilisateur.

### Une fenêtre avant chaque fichier, et nulle part ailleurs

`www/hstat-decimale.js` intercepte **tous** les téléchargements — les liens
Shiny (`a.shiny-download-link`) et les boutons CSV/Excel de DataTables — et
demande : virgule ou point. **C'est le seul endroit où le choix se fait.**

Il a d'abord vécu en trois endroits : la fenêtre, une bascule « 1.5 | 1,5 »
dans le bandeau, et un sélecteur sous la liste des formats de chacun des
dix-sept blocs d'export (34 dans la page rendue), avec une case « Ne plus
demander » pour la visite. Demandé à l'écran : le retirer de l'interface, pour
qu'il n'apparaisse **que** pendant le téléchargement. Bandeau, sélecteurs
(`hstat_decimale_ui()`) et case ont disparu.

Conséquence assumée, et c'est elle qui rend la fenêtre supportable : elle
revient à **chaque** téléchargement. Une case « Ne plus demander » sans aucun
autre endroit où changer le choix rendrait le réglage définitif jusqu'au
rechargement. La fenêtre est donc **pré-cochée sur le dernier choix**
(`localStorage`) et **Entrée** la confirme — sauf quand le focus est sur
« Annuler », où Entrée annule.

**Le défaut reste le point** : c'est la sortie d'avant, au caractère près. Un
test compare le CSV au point à celui de `write.csv()` octet pour octet — aucun
export existant ne change sans que l'utilisateur le demande.

Un test barre le retour du sélecteur dans `hstat_format_input()` et dans le kit
d'export, de la bascule dans `UX.R`, de `sessionStorage` dans le script, et des
règles de style correspondantes.

### Le choix voyage par le websocket, le fichier par HTTP

Le choix vit dans `session$userData$decimale`, comme la langue et pour la même
raison : une option globale ferait basculer les exports de tous les
utilisateurs d'un serveur partagé. `hstat_decimale_session()` le lit.

Mais le choix part par le **websocket** et le fichier par une **requête HTTP** :
rien ne garantit que le premier arrive avant la seconde, et le fichier
porterait alors le séparateur d'avant. Le serveur **accuse réception**
(`hstat-decimale-ok`) et le navigateur attend cet accusé avant de lancer le
téléchargement — trois secondes au plus : au-delà, un fichier au mauvais
séparateur vaut mieux qu'un clic sans effet.

### Les écrivains communs le lisent, aucun export n'y pense

C'est ce qui rend le réglage applicable « dans toute l'application » : il n'y a
qu'**un** écrivain de CSV, de classeur et d'image.

| Écrivain | Ce que fait la virgule |
|---|---|
| `hstat_ecrire_csv()` (nouveau, seul écrivain CSV) | nombres en `1,5`, champs séparés par `;` — la convention du CSV français, sans laquelle « 1,5 » ferait deux colonnes |
| `hstat_ecrire_classeur()` et les `writeData` des modules | nombres et texte écrits avec la virgule (voir ci-dessous) |
| `hstat_ecrire_image()` | graduations, valeurs portées, titres, équations |
| boutons de DataTables (`.hstat_dt_buttons()`) | conversion au clic, dans le navigateur |

Vingt et un `utils::write.csv()` des modules passent désormais par
`hstat_ecrire_csv()`, et un balayage par l'analyseur barre le retour de
`write.csv`, `write.table` et `fwrite` hors du socle, ainsi que de tout
`writeData`, `write.xlsx` ou `write_xlsx` dont les données ne traversent pas
`hstat_decimale_tableau()`. Six tableaux posaient `buttons = c('copy', 'csv',
'excel')` à la main : ils passent par `.hstat_dt_buttons()`, qui porte la
conversion, et le littéral est barré.

**Un classeur Excel écrit ses nombres avec la virgule choisie, en texte.**
Ce paragraphe disait d'abord l'inverse — « les nombres restent des nombres,
leur virgule suit les réglages régionaux d'Excel » — et c'est précisément ce qui
a été signalé à l'écran : « la virgule ne s'applique pas dans les résultats
téléchargés ». Le fichier stocke `<v>5.84</v>` sans séparateur, et c'est
**Excel** qui choisit celui qu'il affiche, d'après les réglages de l'ordinateur :
sur un poste réglé au point, le choix fait dans HStat était ignoré, et la note
de la fenêtre ne suffisait pas à le faire comprendre. Le réglage existait,
l'image (ici, la feuille) ne bougeait pas — le défaut que ce dépôt traque.

Aucun format de nombre ne force la virgule : le séparateur d'un format Excel
suit toujours la machine. La seule écriture qu'Excel affiche telle quelle est
le **texte**. `hstat_decimale_classeur()` l'applique à tous les classeurs —
l'écrivain commun et les quinze sites qui montent le leur — et les boutons Excel
de DataTables suivent la même règle. Le prix est connu et la fenêtre le dit :
la cellule n'entre plus dans une formule tant qu'on ne l'a pas convertie
(« Convertir en nombre »). **Le point garde des nombres**, au caractère près.

`as.character()` rend quinze chiffres significatifs, la précision d'un double :
rien n'est arrondi dans le fichier, et le test le relit. Une date reste une date,
un entier s'écrit sans virgule, un `NA` ou un infini reste une case vide.

Le balayage qui garde les écrivains exige désormais `hstat_decimale_classeur()`
autour des données d'un classeur : `hstat_decimale_tableau()` seul — qui ne
convertit que le texte, et reste le bon chemin pour le CSV — y laisserait les
nombres au point.

### Un nombre écrit dans un texte, pas un identifiant

`hstat_decimale_texte()` convertit les nombres **écrits** dans du texte :
« 2.073 ± 0.658 », « RR=1.23 », « p < 0.001 ». Trois protections, chacune
testée, toutes dans `HSTAT_DECIMALE_MOTIF` :

1. **précédé d'une lettre, d'un chiffre, d'un `_` ou d'un point**, ce n'est pas
   un nombre mais un identifiant — « T1.2 », « x1.5 » sont des noms de modalité
   ou de colonne, et les réécrire altérerait les données de l'utilisateur ;
2. **suivi d'un second « .chiffre »**, c'est une date ou une version
   (« 04.08.2026 », « 1.13.0 ») : la virgule en ferait trois nombres ;
3. **aucun séparateur de milliers** n'est posé : il serait lu comme une décimale
   de plus.

Un facteur dont deux niveaux deviendraient identiques (« 0.5 » et « 0,5 »)
garde ses niveaux : `levels<-` les **fusionnerait**, et une modalité
disparaîtrait du fichier.

Le navigateur applique **la même règle** (`hstatDecimaleCellule()`), écrite sans
lookbehind : un navigateur qui ne le connaît pas refuserait le fichier **entier**
à l'analyse. Un test l'exécute sous `node` et compare ses sorties à celles de R,
cas par cas.

### Les figures se convertissent sur leur texte, après construction

Corriger chaque constructeur aurait recopié la règle dans dix-neuf modules, et
`sprintf("%.2f")` ne lit aucune option de toute façon. La figure est donc
convertie **une fois construite** : `.hstat_decimale_grob()` prend la grille
(ggplot, patchwork) et remplace le texte de chaque nœud — graduations, valeurs
portées, `geom_text_repel` (`$lab`), et jusqu'aux nombres d'une expression
plotmath (`R^2 == 0.75`).

Deux pièges, tous deux constatés :

1. **Un titre d'axe à retour à la ligne n'a pas de texte avant le tracé.**
   `element_textbox_simple()` (ggtext) range le sien dans une mise en page C++
   et ne pose ses morceaux que dans `makeContent()`. « Dose 2.5 mg » gardait son
   point à côté de graduations à la virgule. Toute grille dotée d'un
   `makeContent()` est donc enveloppée (`hstat_decimale_differee`) et convertie
   **après** sa mise en page ; la méthode est enregistrée auprès de grid à
   l'emploi, l'application tournant aussi depuis les sources, sans `NAMESPACE`.
2. **`getS3method()` cherche le générique depuis l'appelant.** `makeContent`
   n'étant pas attaché, il rendait `NULL` et l'enveloppe ne se posait jamais.
   D'où `envir = asNamespace("grid")`.

Les graphiques **de base**, tracés par une fonction, passent par
`options(OutDec = ",")`, que leurs axes lisent d'eux-mêmes ; l'option est rendue
à sa valeur à la sortie, et un test le vérifie.

### Un lien de téléchargement ne s'enregistre plus à l'aveugle

Signalé à l'écran : le graphique de la DL50 arrivait sous le nom
**`dl50-gDl.htm`**. Le serveur, lui, produisait bien le PNG — mesuré au
navigateur. Ce nom est la signature d'une réponse **« 404 Not Found »** en HTML :
le lien pointait vers une session qui n'existait plus (veille, serveur
redémarré), et le navigateur enregistrait la page d'erreur sous le nom du lien.
La fenêtre Shiny de RStudio ignore en outre le nom envoyé par le serveur.

`hstat-decimale.js`, qui interceptait déjà chaque lien pour le choix du
séparateur, **demande désormais le fichier par `fetch`** et ne l'enregistre que
si la réponse vaut 200 **et** annonce un nom (`Content-Disposition`). Sinon il
dit pourquoi : session expirée (404), serveur en échec, connexion coupée. Un nom
non ASCII passe chez Shiny par une redirection où l'en-tête ne dit que
« attachment » : il est alors lu dans le dernier segment de l'adresse. Le test
exécute le script sous `node` sur les six cas.

Deux défauts voisins, trouvés en reproduisant la veille :

- **Les essais de la DL50 repartaient vides après une reconnexion** : c'est un
  `reactiveVal` local au module, que la reprise de session n'atteignait pas. Il
  est rangé dans `values$dl50Essais` — déposé et repris comme `customXLevels` —
  et `HSTAT_VALEURS_PERSISTANTES` l'écarte de la remise à zéro : un chargement
  de fichier ne le vidait pas avant, il ne le vide pas davantage. Une session
  qui ne porte que des essais (saisis, sans fichier) est elle aussi déposée
  (`hstat_session_a_garder()`).
- **Sans essai, le graphique écrivait du texte sous l'extension `.png`.** Il
  passe par l'image de secours de `hstat_ecrire_image()`, qui porte le motif.

### Ce qui garde le point, délibérément

Le **fichier d'essai WIN DL** (`dlTxt`) est le format natif que le logiciel
relit : avec la virgule, il ne se rouvrirait plus. Le **rapport** `.prn`, lui,
est un document de lecture et suit le choix.

## Fins de ligne

Attention : le dépôt est **mixte**, et bien plus qu'il n'y paraît. La fin de
ligne suit le fichier, pas le dossier — le déplacement des modules dans `R/` ne
l'a pas changée. Sont en **CRLF** : `R/utils.R`, `R/mod_clean.R`,
`R/mod_descriptive.R`, `R/mod_design.R`, `R/mod_explore.R`, `R/mod_filter.R`,
`R/mod_qualitative.R`, `R/mod_tests.R`, `R/mod_threshold.R`, `R/mod_viz.R`,
`inst/app/Utils.R`, `inst/app/HStat.R`, `inst/app/app.R` et `README.md`.
Sont en **LF** : `R/mod_ai.R`, `R/mod_coding.R`, `R/mod_dl.R`, `R/mod_ml.R`,
`R/mod_report.R`, `R/mod_timeseries.R`, `R/run_hstat.R`, `R/zzz.R`,
`R/_disable_autoload.R`, `inst/app/UX.R`, `inst/app/app_server.R`, le `app.R`
racine, `CLAUDE.md` et la suite de tests.

Préserver les fins de ligne existantes lors d'une édition — un fichier réécrit
intégralement en LF produit un diff de plusieurs milliers de lignes qui masque
le changement réel.

Vérifier avant d'éditer plutôt que se fier à cette liste :

```sh
file inst/app/mon_fichier.R   # « with CRLF line terminators » ou non
```

Vérification rapide avant de committer :

```sh
git diff --numstat   # le nombre de lignes doit correspondre au changement réel
```

## Langue

Interface, messages, commentaires de code et interprétations statistiques sont
en **français**. Les identifiants (noms de fonctions, d'inputs, de variables)
restent en anglais ou en abrégé technique.


### Orthographe : corriger en masse sans rien casser

Le français sans accent est une faute, et elle était partout. La correction se
fait **à la position exacte donnée par l'analyseur de R** (`getParseData`,
positions en **octets** — `substr()` compte en caractères), sur les seules
chaînes de prose, à partir des mots que hunspell rejette et dont **une seule**
variante accentuée est un mot français.

Trois garde-fous, appliqués par construction. Chacun répare un dégât constaté :

1. **Une chaîne sans espace n'est pas corrigée.** C'est peut-être un nom de
   colonne (`Modalite`), une valeur de `switch` (`indeterminable`) ou une
   classe CSS : un accent l'y rend introuvable. Les cas sont examinés un par un.
2. **Une chaîne qui sert de motif à `grepl`/`sub`/`gsub` n'est corrigée nulle
   part.** Ces motifs se comparent à du texte déjà déplié par
   `hstat_sans_accents()`.
3. **Ni CSS, ni JavaScript, ni code R engendré.** Le premier balayage a produit
   `text-décoration` (propriété inexistante), `{priority: 'évent'}` (le message
   change de nature) et `use = "pairwise.complète.obs"` (le script du journal
   ne s'exécutait plus). Aucun des trois ne se voit à l'analyse syntaxique.

Quand plusieurs formes accentuées sont valides, **la finale est conservée** :
« separe » donne « sépare », jamais « séparé ». Le participe passé se rétablit
ensuite sur le contexte grammatical (auxiliaire, négation, nom qui précède) ;
l'inverse ne serait pas rattrapable, un verbe conjugué n'offrant aucun indice.

Le correcteur ne peut pas tout : « traite », « installe », « demande » sont des
mots valides, et « homoscedasticite » n'existe ni nu ni accentué dans son
dictionnaire. Ces deux familles se traitent à part, par le contexte et à la
main.

### Un motif comparé à du texte déplié reste sans accent

`hstat_sans_accents()` (`Utils.R`) est la **seule** définition du repli : le
même `chartr` était recopié sept fois, et une copie oubliée c'est un
rapprochement qui échoue en silence.

Corollaire, et c'est le piège : `.hstat_rlog_code()` compare un titre **déplié**
à ses motifs. Accentuer `grepl("regression lineaire", t)` en
`grepl("régression linéaire", t)` fait que la condition n'est **plus jamais**
vraie — le journal de reproductibilité restait vide pour la régression
linéaire, l'AFDM et les tests à une référence, sans erreur ni avertissement.
Un test balaie les variables affectées depuis `hstat_sans_accents()` et refuse
tout motif accentué qui les vise.

Même famille, trouvée du même coup : le détecteur d'échelle ordinale comparait
des libellés **non dépliés** à une liste où « énormément » côtoyait
« enormement » ; et le lexique de sentiment contenait « qualité » et
« problème », qui ne peuvent jamais correspondre à un jeton déjà déplié.

### Un nom de colonne se relabellise, il ne s'accentue pas

`dq$Gravite` casserait sur une machine dont la locale n'est pas UTF-8 : le nom
interne reste sans accent. Mais un tableau rendu tel quel affiche ses **noms de
colonne**, et « Gravite » est une faute à l'écran. D'où `hstat_dq_affichage()`,
appelée au rendu **et** à la construction du rapport — les deux, sinon le
document exporté garde l'orthographe fautive que l'écran a corrigée.

Le piège symétrique est plus grave : la colonne créée s'appelait `Ecart_type`
et quatorze lectures la demandaient sous `Écart_type`. La colonne existait, la
lecture rendait `NULL`, la sortie partait sans un mot. Un test rapproche les
chaînes accentuées des **symboles** du même fichier.

### Traduction anglaise : un terme, un mot

- « graphique » se dit **plot** — celui de R et de ggplot2 — jamais « chart ».
- Une répétition de bloc est un **replicate** ; « repetition » désigne la redite.
- **dataset**, en un mot.
- Le seuil alpha est un **significance level**.
- L'anglais ne met pas d'espace avant « : ; ! ? » ni avant le pour-cent, mais
  **les deux-points ne disparaissent pas** : « Seuil : » rendu « Threshold »
  perd le signe qui annonce le champ.

Un test garde ces règles, plus l'égalité des marqueurs de `sprintf` des deux
côtés — une traduction qui en perd un fait tomber toute la sortie.

### Le recalage du dictionnaire ne fusionne jamais deux clés

La clé **est** la chaîne française : corriger une faute dans le code sans
corriger la clé rend l'entrée inutile, en silence. Le recalage rapproche donc
les clés orphelines des chaînes réellement produites — y compris celles qui
sont **assemblées à l'exécution** (`HSTAT_ERR_FR`, les recommandations), et qui
n'existent nulle part comme chaîne entière dans le code.

Mais deux clés distinctes ne doivent jamais converger vers la même : « Code »
absorbé par « code », et l'une des deux traductions disparaît.

### Une dépendance web annoncée sous un nom qui n'existe pas

`shiny::sliderInput()` attache la dépendance « strftime » en annonçant
`strftime-min.js`, alors que le paquet livre `strftime.min.js` : 404 sur
**chaque** page. Rien ne casse, mais une erreur permanente en console masque
les vraies — exactement le polyfill `typedarray` de plotly.

`hstat_reparer_deps()` republie la dépendance corrigée sous une version
supérieure : `resolveDependencies()` garde la plus haute, la déclaration
réparée l'emporte donc sur celles que chaque curseur pose de son côté.

### Ce que la suite de tests ne peut pas voir

Elle ne démarre jamais Shiny. Les défauts d'interface — un onglet qui ne se
rend pas, une exception JavaScript, un rapport vide — se trouvent en **lançant
l'application** et en la pilotant dans un navigateur, sur un jeu normal *et* sur
un jeu hostile (colonne vide, colonne constante, valeurs manquantes, retour à
la ligne dans une cellule, barre verticale et accent grave dans un nom de
colonne).

Note d'environnement, à ne pas confondre avec un défaut d'HStat : sur les
paquets R de Debian, `jquery.nouislider.min.js` est un lien vers la version
autonome de noUiSlider, qui n'installe pas le greffon jQuery. Les filtres
numériques de DT y sont donc inertes et la console affiche
`$x.noUiSlider is not a function`. Le paquet CRAN n'a pas ce défaut.

## Audit de sécurité : le bac à sable tenait, le balisage non

Deux défauts trouvés en attaquant l'application plutôt qu'en la relisant. Aucun
des deux ne lève, aucun ne laisse un vide.

### Un nom de colonne exécute du JavaScript

La règle « un nom de colonne n'entre jamais tel quel dans du balisage » était
écrite pour deux notifications de `mod_tests.R`. **Un troisième site l'avait
manquée**, et c'est le plus coûteux : l'interprétation des corrélations compose
`<b>%s – %s</b>` avec `Variable_X` et `Variable_Y`, qui *sont* les noms des
colonnes du fichier.

Mesuré au navigateur sur un CSV dont une colonne s'appelle
`<img src=x onerror=alert(1)>` :

| | avant | après |
|---|---|---|
| éléments `<img>` injectés dans le DOM | **3** | 0 |
| boîtes `alert()` réellement ouvertes | **3** | 0 |

Ce n'est donc pas seulement un nom affiché faux — c'est du **JavaScript
arbitraire qui s'exécute**, déposé par un fichier de données. Le vecteur est
banal pour un outil de statistique : on ouvre le CSV d'un collègue, un jeu
public téléchargé, l'export d'un logiciel tiers.

La moitié « affichage » se voit dans le texte rendu : la colonne **disparaît**,
et l'utilisateur lit « — Masse & surface (pearson) : r = −0,999 », une
corrélation entre une variable sans nom et une autre.

Détail instructif du rendu : `Rdt <2023> & suite` ressortait, lui, correctement
échappé. `<2023>` n'est pas un début de balise valide — un nom de balise ne peut
pas commencer par un chiffre — et l'analyseur du navigateur le re-sérialise en
texte. **Un essai qui n'aurait employé que ce nom-là aurait conclu que tout va
bien.** Il faut une charge qui soit une *vraie* balise pour que le défaut se
voie.

Le balayage qui garde la règle passe par l'**analyseur** : l'appel fautif
s'étend sur quatre lignes, aucune recherche textuelle ne l'aurait vu. Trois
sites sûrs sont **nommés** en exception plutôt que devinés (le `Cible` des mémos
vaut `names(HSTAT_MEMO_CIBLES)`, une constante du paquet ; les deux sites de
`app_server.R` n'interpolent que des nombres mis en forme).

#### `paste0("f.R", ":", character(0))` rend une chaîne, pas rien

Le balayage a d'abord signalé **les seize fichiers** du dépôt. La cause tient en
une ligne : `paste0` recycle jusqu'à la plus longue de ses entrées, mais une
entrée de longueur zéro ne ramène pas le résultat à zéro — il vaut `"f.R:"`,
de longueur 1. Indexer un vecteur vide par ce `TRUE` rend **`NA`**, que
`length()` compte pour un.

C'est la famille de « les opérateurs vectoriels recyclent, l'indexation non »,
déjà rencontrée sur `n[ok]` dans le module DL50. Un balayage qui crie au loup
finit désactivé : on borne avant de composer la clé.

### La liste blanche borne ce qu'on appelle, pas ce que cela coûte

Quatre-vingt-dix-neuf tentatives d'évasion essayées une par une — `system`,
`get`, `match.fun`, `do.call`, les vingt fonctions d'ordre supérieur, les huit
façons d'attraper un environnement, les structures de contrôle, l'indexation,
les lectures de fichier, `reg.finalizer`, `trace` — et **quatre-vingt-dix-neuf
refusées**. Le bac à sable tient.

Mais `paste0` est légitime, et imbriqué il **double la chaîne** à chaque niveau.
Le texte de la formule double en même temps, si bien qu'on atteint le mégaoctet
de formule en dix-huit niveaux — et une formule se **colle**, elle n'a pas à
être tapée :

| imbrications | formule collée | alloué | durée |
|---|---|---|---|
| 10 | 10 Ko | 9,8 Mo | 0,27 s |
| 15 | 328 Ko | 313 Mo | 10,6 s |
| 18 | 2,6 Mo | **2,5 Go** | **98 s** |

Shiny sert toutes les sessions depuis **un seul processus R** : ces 98 secondes
figent l'application pour tout le monde, et l'allocation de 2,5 Go la fait tuer
par le système. Aucune évasion n'est nécessaire pour cela.

`HSTAT_FORMULA_MAX_CHARS` (10 000) borne donc la **longueur**, et c'est bien la
grandeur utile : le texte doublant avec le résultat, la borner borne l'autre.
Sous la borne, le pire cas est **mesuré** — neuf imbrications, 5 111 caractères,
4,9 Mo en 0,14 s — et la dixième est refusée en 0,00 s.

Rien de réel n'est gêné : une moyenne de ligne sur **deux cents colonnes** aux
noms de quarante caractères fait 8 415 caractères, mesurés.

Ce que R refuse déjà de lui-même, et qu'il ne sert à rien de redire : une
imbrication de plus de cent niveaux (« contextstack overflow ») et une formule
de cent mille caractères (« C stack usage is too close to the limit »). Les deux
rendent une erreur propre, pas un blocage.

### Ce que l'audit a écarté, et pourquoi

- **Injection de formule dans les exports CSV** (une cellule commençant par
  `=`, `+`, `-` ou `@` s'exécute à l'ouverture dans un tableur). Préfixer par
  une apostrophe **corromprait les données** : une colonne de texte porte
  légitimement `-` pour une absence, et c'est précisément ce que ce module
  existe pour préserver. La donnée exportée est par ailleurs celle que
  l'utilisateur a lui-même chargée.
- ~~**`readRDS` sur un projet de codage téléversé.**~~ Écarté à tort : voir
  « Audit de l'application » plus bas. La désérialisation de R **peut**
  exécuter du code avant R 4.4.0 (CVE-2024-27322).
- **`escape = FALSE` de DT** : **zéro** occurrence dans le dépôt. Toutes les
  cellules de tableau sont échappées par DT.
- **Les deux `shinyjs::runjs`** n'interpolent qu'un entier et une chaîne base64
  ; les identifiants du script de glisser-déposer passent tous par `ns()`.
- **Aucun secret littéral** dans le dépôt, et aucune variable d'environnement
  courante lue d'office — la règle `GITHUB_MODELS_TOKEN` tient.
- **Pas d'en-tête `Content-Security-Policy`.** L'application construit son
  interface avec des scripts en ligne (`tags$script(HTML(...))`) : une CSP
  stricte la casserait entièrement. C'est une décision, pas un oubli.

### Ce que la mesure dit du poids de la page

Relevé sur la page réellement servie :

| | |
|---|---|
| page d'accueil | 2 143 Ko, **332 Ko après gzip** (httpuv compresse) |
| dont dictionnaire bilingue en ligne | 476 Ko, **160 Ko gzip** — soit la moitié du transfert |
| nœuds du DOM au premier rendu | 28 091 |
| champs de saisie / listes déroulantes | 1 024 / 278 |
| premier rendu complet mesuré | 10,6 s |

Le dictionnaire est **incorporé dans la page**, donc retéléchargé à **chaque**
ouverture — un utilisateur francophone paie 160 Ko pour une traduction qu'il
n'utilise pas. Le servir en fichier statique estampillé
(`hstat-i18n-dict.js?v=<version>`, comme le fait déjà `hstat_asset()`) le
rendrait **cacheable** sans rien perdre du hors-ligne : un fichier de `www/` est
servi par l'application elle-même, pas par le réseau. C'est la seule
optimisation de poids qui vaille la peine ; elle touche l'ordre de chargement de
`hstat-i18n.js` et n'a pas été faite ici.

### Le cadre carré ne coûte rien, mesuré

Le passage des dix graphiques multivariés au cadre 7 × 7 ajoute 40 % de pixels
(706 kpx contre 504). Le temps de tracé, lui, **baisse** — 196 ms contre 243 —
parce qu'il est dominé par le calcul des géométries et non par la trame. Le
fichier gagne 15 Ko.

### Ce que le parcours au navigateur a donné

Vingt et un onglets parcourus deux fois, sur un jeu agronomique normal puis sur
un jeu hostile (noms à chevrons, à esperluette, à barre verticale, à retour à la
ligne ; colonne constante, colonne vide, colonne de zéros, deux noms dont l'un
est le préfixe de l'autre) : **zéro sortie Shiny en erreur, zéro exception de
page**. La seule erreur de console est
`$x.noUiSlider is not a function`, déjà documentée ici comme un défaut de
l'empaquetage Debian de DT et non d'HStat.

## Le dictionnaire part en fichier, pas dans la page

Il était écrit en clair dans un `<script>` de l'en-tête. Mesuré sur la page
réellement servie : **476 Ko sur 2 143**, soit **160 Ko des 332 Ko** qui
transitent après gzip — **la moitié du transfert**. Et un script en ligne fait
partie du HTML : il repart à **chaque** ouverture, y compris chez un
francophone qui ne s'en sert jamais.

Servi en ressource statique estampillée (`hstat_i18n_script()` →
`hstat_i18n_asset()`), il est **revalidé** au lieu d'être renvoyé :

| | avant | après |
|---|---|---|
| page d'accueil, gzip | **331,7 Ko** | **170,9 Ko** |
| dictionnaire, 1re visite | dans la page | 163 Ko, requête à part |
| dictionnaire, visites suivantes | **160 Ko renvoyés** | **304, zéro octet** |

La première visite coûte donc le même total ; **toutes les suivantes sont
divisées par deux**. Mesuré au navigateur : `200` puis `304` sur la même URL.

**Ce n'est pas un recul sur le hors-ligne.** Le fichier est servi par
l'application elle-même, jamais par le réseau : la promesse était « aucune
requête à un tiers », pas « aucune requête ». Aucune API de traduction, aucun
CDN — rien n'a changé de ce côté.

### Ce que `addResourcePath` donne, mesuré et non supposé

Banc httpuv à deux ressources, l'une par `addResourcePath`, l'autre par `www/` :
les **deux** rendent `Last-Modified`, **aucune** ne rend `ETag` ni
`Cache-Control`, et une requête conditionnelle `If-Modified-Since` reçoit
**304 avec un corps de zéro octet**. La compression joue de la même façon des
deux côtés. C'est ce qui rend le gain réel plutôt que théorique.

L'estampille vient de `hstat_asset()`, donc de la version : un dictionnaire
corrigé arrive avec la montée de version, et pas avant. C'est exactement la
raison pour laquelle la feuille de style est déjà estampillée.

Le fichier vit dans `tempdir()`, pas dans `inst/app/www/`. Un fichier engendré
et commité dériverait de son CSV à la première correction oubliée — la dérive
que ce dépôt corrige partout ailleurs — et `inst/` est en lecture seule quand le
paquet est installé. L'écriture est donc faite au démarrage, dans un dossier
toujours accessible.

### Et il ne part plus avec la page : il se charge à la demande

Sorti du HTML, le dictionnaire restait un `<script src>` de l'en-tête — donc
téléchargé à **chaque première visite**, y compris chez un utilisateur
francophone qui ne bascule jamais. Mesuré au navigateur :

| | avant | après |
|---|---|---|
| transfert au premier rendu | **1 064 Ko** | **898 Ko** |
| dictionnaire au démarrage | 166 Ko transférés (515 Ko décodés) | **0 requête** |
| après bascule en anglais | — | 1 requête, menu traduit |

Le français est le **défaut** : il ne doit rien payer pour une traduction qu'il
n'utilisera pas. `hstat_i18n_script()` ne pose donc que l'**adresse**
(`window.HSTAT_I18N_SRC`), et `hstat-i18n.js` va chercher le fichier au premier
passage en anglais — **une seule fois**, un aller-retour n'en redemande pas un.

Trois points de construction, chacun testé :

1. **Revenir au français ne charge rien.** Le texte d'origine est conservé sur
   les nœuds (`__hstatFr`) : seul le passage à l'anglais a besoin du
   dictionnaire, et c'est donc le seul qui attend.
2. **Le repli d'incorporation passe par le même chemin.** Si la page a déjà posé
   `window.HSTAT_I18N` — écriture du fichier impossible, banc d'essai — il n'y a
   rien à aller chercher et la bascule reste synchrone. C'est ce qui garde les
   tests existants du traducteur valables sans les toucher.
3. **Une traduction qui n'arrive pas ne fige pas l'interface.** Sur `onerror`,
   on reste sur le français, qui marche, plutôt que de laisser la bascule sans
   effet et sans un mot.

**L'ordre des deux balises survit, sa raison a changé.** La balise ne porte plus
le dictionnaire mais son adresse ; le traducteur la lit dès son chargement. Le
test garde donc la même assertion — et son commentaire a été recalé, une
documentation qui explique un mécanisme disparu étant pire qu'absente.

**Le test porte sur le comportement, pas sur la forme du code.** Un banc node
sans dictionnaire dans la page, avec une injection de script simulée, vérifie :
zéro requête au démarrage, zéro en restant en français, une seule au passage à
l'anglais — **et que le texte est réellement traduit**. Sans cette dernière
assertion, un chargement qui n'aboutirait pas passerait pour un succès.

Vérifié au navigateur, parce que la persistance est le cas qui pouvait
régresser : un utilisateur déjà en anglais qui **recharge** retrouve l'anglais,
avec une seule requête et aucune erreur.

#### Ce que l'audit a mesuré et n'a pas corrigé

- **`fa-brands-400.woff2` : 108 Ko téléchargés, zéro glyphe rendu.** Mesuré sur
  la page : 1 342 éléments emploient « Font Awesome 6 Free », **aucun** « Font
  Awesome 6 Brands ». La police vient de la dépendance que Shiny attache ; la
  supprimer demanderait de remplacer cette dépendance, au risque de perdre
  **toutes** les icônes. Elle est mise en cache après la première visite : le
  rapport risque/gain ne le justifie pas, et c'est une décision, pas un oubli.
- **Premier rendu : 5,4 à 6,5 s**, pour 22 528 nœuds, 1 355 entrées liées et
  687 sorties liées — toute l'interface est construite au démarrage. C'est
  architectural : le corriger demanderait de ne bâtir un onglet qu'à son
  ouverture, ce qui touche les vingt et un modules.
- **Chargement d'un fichier de 5 000 × 20 : 7,1 s.** Les onglets les plus longs
  à rendre sont Seuils d'efficacité (6,3 s) et Visualisation (6,2 s).

### La charge utile est du pur ASCII, et ce n'est pas du confort

Un `<script src>` classique **hérite du jeu de caractères du document** quand la
réponse n'en déclare pas. Un dictionnaire dont les accents ne tiendraient que
par cet héritage se corromprait au premier navigateur, mandataire ou serveur qui
en décide autrement — et il se corromprait **silencieusement**, en rendant des
caractères de remplacement au milieu d'une traduction.

`.hstat_i18n_ascii()` échappe donc tout caractère hors ASCII en `\uXXXX`. Le prix
est mesuré et dérisoire : **+2,7 Ko après gzip, soit +1,7 %**. Vérifié au
navigateur : 5 035 entrées relues, clés accentuées intactes
(`"Corrélations"` → `"Correlations"`).

**Au-delà du plan multilingue de base, `\uXXXX` ne suffit pas** : JavaScript
attend une **paire de substitution**. Un emoji glissé dans un libellé — ils
existent dans les interfaces modernes — sortirait sinon en caractère de
remplacement. Un test l'épingle sur U+1F4CA.

### L'ordre est la moitié du mécanisme

`hstat-i18n.js` lit `window.HSTAT_I18N` **dès son chargement**
(`var DICT = window.HSTAT_I18N || {}` dans l'IIFE), pas à la bascule. La balise
du dictionnaire doit donc **précéder** celle du traducteur. Posée après, le
dictionnaire serait bien là et le traducteur ne verrait rien : l'interface
resterait en français **sans qu'aucune erreur ne le dise** — le mode de
défaillance que ce dépôt traque partout. Un test compare les positions dans
`UX.R`.

### Le repli redevient l'incorporation

Si l'écriture ou la déclaration échoue (disque plein, dossier temporaire
inaccessible), `hstat_i18n_asset()` rend `NA` et `hstat_i18n_script()` incorpore
le dictionnaire comme avant. Plus lourd, et le bilingue marche — c'est la seule
chose qui compte. Les deux chemins lisent `hstat_i18n_payload()` : ils ne peuvent
pas diverger.

### Vérifié au navigateur, pas seulement en R

Une ressource qui se charge sans que la traduction s'applique serait pire que
l'état d'avant. Le parcours mesure donc la **bascule complète** :

| | |
|---|---|
| menu en français | Chargement, Exploration, Nettoyage, Filtrage… |
| après clic sur EN | Loading, Exploration, Cleaning, Filtering… |
| libellés | « Charger données » → « Load data » |
| retour au français | **exact**, caractère pour caractère |
| erreurs de console | **0** |

Observation au passage, **non corrigée et délibérément** : le titre de section
« GRAINE » reste en français en anglais. Il n'est pas au dictionnaire — seuls
« Graine (reproductibilité) » et « Graine aléatoire » y sont. L'y ajouter seul
serait la faute que ce dépôt documente déjà : « graine » est un nom de variable
parfaitement plausible dans un fichier d'agronomie, et la règle de longueur des
cellules `<td>` ne protège pas un mot de six lettres. C'est une lacune de
couverture, pas un défaut de ce chemin — le contenu du dictionnaire n'a pas
changé d'un octet, seule sa livraison a changé.

## `%B` et `%b` lisent LC_TIME, et l'application n'en règle qu'un autre

Signalé à l'écran : axe réglé sur « JJ Mois », données d'août 2026, et
l'étiquette sortait **« 04 August »** dans une interface entièrement française.

La cause tient en une ligne. `inst/app/Utils.R` pose `Sys.setlocale("LC_CTYPE",
…)` — **et rien d'autre**. `%B`, `%b`, `%A` et `%a` lisent `LC_TIME`, qui reste
à ce que R a trouvé au démarrage. Reproduit ici sous `LC_TIME = C.UTF-8` :
`format(as.Date("2026-08-04"), "%d %B")` rend bien « 04 August ».

**Poser `LC_TIME` en français ne serait pas le correctif.** D'abord parce que
cela dépend de ce que le système a installé — un conteneur minimal n'a pas de
locale française. Ensuite et surtout parce que cela donnerait des mois
**français** à un utilisateur qui a choisi l'anglais. *Une application bilingue
ne peut pas faire dépendre sa langue d'un réglage du système d'exploitation.*

Les noms viennent donc d'une table déclarée — `HSTAT_MOIS`, `HSTAT_MOIS_ABR`,
`HSTAT_JOURS`, `HSTAT_JOURS_ABR` — et `hstat_date_fmt()` la lit selon
`hstat_langue_session()`. C'est la même règle que pour les palettes, les thèmes
et les formats d'image : **une liste se déclare une fois**, elle ne se devine
pas dans l'ambiance.

Trois points de construction :

1. **Le nom est injecté dans le format avant `format()`.** Aucun nom de mois ne
   contient de `%` : la substitution ne peut donc pas être relue comme un code.
2. **`%%` est un pour-cent littéral.** Un `gsub("%B", …)` nu abîmerait `%%B`,
   qui est un pour-cent suivi de la lettre B. `.hstat_pct_sub()` parcourt la
   chaîne plutôt que de substituer à l'aveugle.
3. **Le jour de la semaine est indexé par `%u` (1 = lundi), jamais par `%w`**
   (0 = dimanche), qui décalerait **tous** les noms d'un rang — une faute qui
   rend un nom de jour parfaitement plausible, et faux.

### La lecture souffrait du même mal, et personne ne l'avait vu

`as.Date("25-mars-2024", "%d-%b-%Y")` rend **`NA`** sous une locale anglaise ;
`as.Date("25-Mar-2024", …)` rend `NA` sous une locale française. Le fichier de
l'utilisateur devenait donc **illisible selon le système qui fait tourner
l'application** — et le message parlait d'un format de date, pas d'une locale.

`hstat_date_parse()` reconnaît les mois des **deux** langues, quelle que soit
celle de la session : un fichier porte les mois qu'il porte, et rien ne dit
qu'ils suivent la langue d'affichage choisie.

Les noms sont essayés **du plus long au plus court** — « juillet » avant
« juil. » —, sans quoi le préfixe mordrait d'abord et laisserait « let »
derrière lui.

### Toutes les écritures de date entrent, et la langue n'y est pour rien

Demandé à l'écran, capture à l'appui : le graphique sortait **vide**, axe X sur
« Date/Temporelle », colonne `Semaine` en ISO — et le sélecteur « Format des
données source » était resté sur **MM/JJ/AAAA (US)**. Le format source se
*déclarait*, et il devait tomber juste.

Mesuré sur le module avant / après, sur quatre dates ISO :

| Format déclaré | avant | après |
|---|---|---|
| `%m/%d/%Y` (US, faux) | **0 date lue sur 4, 0 point tracé** | 4 / 4 |
| `%Y-%m-%d` (juste) | 4 / 4 | 4 / 4 |

Le même tableau a montré **trois** défauts, et ils ne sont pas de même nature :

1. **Le silence.** Format qui ne correspond pas → `NA` partout → cadre vide,
   sans un mot. L'utilisateur cherche du côté de ses variables.
2. **La valeur plausible et fausse.** « 20/10/2026 » lu en `%Y/%m/%d` rend
   l'an **20** : le `%Y` de R accepte deux chiffres. Le graphique se trace,
   l'axe couvre deux mille ans, et rien ne le dit. C'est le pire des trois.
3. **Le format absent de la liste.** « 20 octobre 2026 » n'était offert par
   **aucune** entrée du sélecteur source (six entrées), alors que le format
   d'*affichage* le proposait — on pouvait donc écrire une date qu'on ne savait
   pas relire.

`hstat_date_auto()` (`R/utils.R`) porte la règle, et `HSTAT_DATE_FORMATS_SRC`
déclare les **onze** formats une seule fois : le sélecteur en dérive, et le
balayage emprunte la même liste. Deux listes recopiées finissent par diverger.

**Un format n'est retenu que s'il se relit.** C'est ce contrôle
(`.hstat_date_coherent()`), et lui seul, qui barre l'an 20 : la date obtenue se
réécrirait « 0020/10/20 », qui ne ressemble pas à l'original. Que `as.Date()` ne
rende pas `NA` ne prouve rien — c'est la leçon déjà apprise sur
« 2026-08-04 bloc A ». L'aller-retour tolère le zéro de tête (sinon
« 3 novembre 2026 » serait refusé par sa propre écriture, que `format()` rend
« 03 novembre ») et il est tenté **dans les deux langues**.

**Un choix explicite n'est jamais écrasé.** Quand le format déclaré relit la
colonne, on le garde : sur « 01/02/2026 », l'utilisateur est le seul à savoir
s'il s'agit du 1er février ou du 2 janvier.

**L'ambiguïté se dit, elle ne se tranche pas en silence.** Quand plusieurs
formats relisent tout *et rendent des dates différentes*, ils sont nommés à
l'écran. Un jour supérieur à 12 tranche de lui-même — c'est l'assertion qui
empêche une fonction de crier à l'ambiguïté sur toute date numérique.

**L'ordre de départage est fixe et ne dépend pas de la session** : le non
ambigu d'abord (l'année en tête ne peut pas se confondre avec un jour), puis
jour-en-tête, puis mois-en-tête. Le faire dépendre de `hstat_langue_session()`
serait précisément ce que la demande interdit — *le choix de la langue de
l'application ne doit pas empêcher le type de date choisi*.

#### Trois modules lisaient les dates, chacun à sa façon

Le sélecteur de `mod_viz` n'était que le plus visible. Les deux autres étaient
**muets**, ce qui est pire :

| Site | Ce qu'il faisait | Conséquence |
|---|---|---|
| `mod_viz` | format déclaré, exact | cadre vide |
| `mod_clean` (typage « date ») | `as.Date()` nu, donc ISO seul | une colonne datée à la française était **intypable**, et le refus parlait d'autre chose |
| `mod_timeseries` | `as.Date(as.character(...))`, puis `if (all(is.na(dts))) dts <- NULL` | l'**axe des dates disparaissait sans un mot**, remplacé par le rang de l'observation |

Les trois passent par le même lecteur, et les trois disent ce qu'ils ont lu.

#### Le test porte sur le module, pas sur le lecteur

Un test appelant `hstat_date_auto()` seul serait resté vert pendant que le
graphique sortait vide : il aurait vérifié que le lecteur sait lire, jamais que
le module l'emploie. C'est exactement la leçon de l'échelle de l'axe X, et le
test construit donc la figure et compte les points tracés.

### Les exemples de l'interface disaient autre chose que ce que l'axe rend

« JJ-Mois (ex: 25-**Mar**) » annonçait l'abréviation anglaise pour un axe qui
sort désormais « 25-**mars** ». Les dix exemples et l'aide ont été recalés sur
ce que l'application produit réellement. Un libellé qui promet ce que la figure
ne donne pas est le défaut que ce dépôt traque partout ailleurs.

Note de typographie, volontaire : le français **ne capitalise pas** les noms de
mois (« 04 août », pas « 04 Août »). Et trois d'entre eux ne s'abrègent pas —
« mars », « mai », « juin » : écrire « mars. » serait une faute, pas une
abréviation.

### Le test doit être discernable de la locale du banc

L'assertion « `hstat_date_fmt(d, "%d %B", "fr")` vaut `04 août` » passerait
**avec ou sans correctif** sur une machine dont `LC_TIME` est déjà français.
Le test se saute donc explicitement dans ce cas, et vérifie d'abord que
`format()` **ne** rend **pas** le mois français — c'est la même leçon que
« précision et rappel coïncident sur une matrice équilibrée » : une donnée
d'essai doit rendre la différence mesurable.

## « Graine » entre au dictionnaire, et c'était un arbitrage

Le libellé du champ de graine aléatoire de l'en-tête restait en français en
anglais. Il n'était pas au dictionnaire — seuls « Graine (reproductibilité) » et
« Graine aléatoire » y figuraient.

Il avait d'abord été laissé de côté au titre de la règle « un mot ambigu n'entre
pas seul au dictionnaire » : « graine » est un nom de colonne parfaitement
plausible dans un fichier d'agronomie. Le risque est réel mais **borné**, et il
l'est par un mécanisme qui existe déjà : les noms de colonnes et les modalités
partent au navigateur dans la liste des termes de données
(`hstat_i18n_termes_donnees`), et rien de ce qui y figure n'est traduit. Reste
une cellule de texte libre valant exactement « Graine » — sous 25 caractères,
donc non protégée par la règle de longueur. C'est le résidu assumé.

Détail de mesure qui a failli m'égarer : la sonde au navigateur relevait
**« GRAINE »** en capitales, et la chaîne n'existait nulle part dans le code.
`innerText` rend le texte **après** `text-transform: uppercase` ; le nœud porte
« Graine ». Chercher la mauvaise chaîne aurait conclu à une absence.

## Diversité écologique : le socle calcule, vegan sert de témoin

`R/mod_diversity.R` ne calcule **rien**. Les ~40 indices vivent dans
`R/utils.R` (`hstat_div_*`), et c'est la règle du dépôt appliquée à la lettre :
une statistique posée dans un `observeEvent` n'est pas testable.

Mais il y a ici une seconde raison, propre à ce module. **`vegan` n'est pas
appelé.** Shannon, Simpson, Chao1, ACE, la raréfaction, Jaccard, Sørensen,
Bray-Curtis, Morisita-Horn — tout est calculé en R de base : ce sont des sommes
et des comptages. `vegan` est présent en `Imports` pour les analyses
multivariées, mais un indice de diversité qui tomberait avec lui serait un
indice de moins.

Ce qui reste de `vegan`, c'est son rôle de **témoin** : un test confronte dix
grandeurs aux siennes.

| | écart |
|---|---|
| Shannon, Simpson, Simpson inverse | **0** (1e-10) |
| Chao1 corrigé, ACE, raréfaction | **0** (1e-8) |
| Jaccard, Sørensen, Bray-Curtis, Morisita-Horn, Morisita | **0** (1e-10) |
| alpha de Fisher | 5 × 10⁻⁶ (bissection) |

Le test se **saute** si `vegan` manque — d'où son inscription explicite dans la
liste de la CI : il y arrivait par dépendance transitive, donc par chance, et un
test sauté ressemble à un test qui passe.

### La base du logarithme fait partie du seuil

C'est le piège central du module, et il est **silencieux**.
`vegan::diversity()` calcule en logarithme **naturel**. La grille de lecture la
plus employée en écologie francophone (Frontier) est, elle, en **bits**.
Appliquer l'une à l'autre ne lève rien et ne laisse aucun vide : cela rend un
verdict plausible et faux.

Mesuré sur un relevé de huit espèces parfaitement régulier :

| | valeur | classe rendue |
|---|---|---|
| H′ en bits, grille en bits | 3,000 | **Élevée** |
| H′ en nats, grille convertie | 2,079 | **Élevée** |
| H′ en nats, grille **non** convertie | 2,079 | **Moyenne** |

Chaque grille déclare donc sa base, et `hstat_div_verdict()` convertit **avant**
de comparer. Le test choisit ce relevé-là précisément parce que les deux
lectures y **divergent** : sur une autre valeur elles coïncideraient, et
l'assertion passerait avec ou sans le correctif — c'est la leçon de « précision
et rappel coïncident sur une matrice équilibrée ».

### Un seuil publié n'est pas une convention d'usage

L'utilisateur a demandé les seuils **avec le nom de leurs auteurs**. La réponse
honnête distingue deux choses que l'on confond couramment :

- **`origine = "primaire"`** — l'auteur cité **énonce lui-même** ces bornes.
  Magurran (2004, p. 107) écrit que H′ « se situe habituellement entre 1,5 et
  3,5 et ne dépasse que rarement 4,5 ». C'est un **cadrage d'ordre de grandeur
  observé**, et c'est ainsi qu'il est présenté — pas comme une grille de qualité.
- **`origine = "usage"`** — convention répandue dont l'**indice** a un auteur
  mais dont la **grille** n'en a pas un seul. Pielou (1966) définit J = H′/H′max
  et sa lecture aux bornes relève de la définition ; les coupures 0,5 / 0,65 /
  0,8 relèvent de l'usage francophone (Daget 1976, Barbault 1981).

Un seuil présenté comme publié alors qu'il relève de l'usage est exactement le
genre d'affirmation qu'un rapport recopie sans la vérifier. La colonne
« Origine » est donc **affichée**, et un test exige que les deux valeurs existent
réellement dans le catalogue : si tout était « usage », la colonne ne
distinguerait rien.

Onze grilles sont déclarées (Shannon en bits et en nats, Pielou, Simpson,
Berger-Parker, Good, complétude, Jaccard, Sørensen, Margalef, équitabilité de
Simpson), chacune avec ses bornes, ses libellés, ses interprétations, son
auteur, sa référence **complète** et son origine. Un test vérifie que les
quatre voyagent ensemble et que la référence dépasse soixante caractères — une
référence qui se réduirait à un nom ne se retrouve pas.

### Ce qui rend NA, et pourquoi ce n'est pas un accident

Trois cas, tous documentés dans le code et tous testés :

1. **Un peuplement monospécifique n'a pas d'équitabilité.** H′ = 0 et H′max = 0,
   donc J = 0/0. `NaN` traverserait toutes les sorties et ferait lever la
   moindre condition posée dessus ; `NA` dit ce qui est le cas.
2. **Les estimateurs de richesse comptent des individus.** Sur des
   recouvrements ou des biomasses, « singleton » n'a aucun sens : Chao1, ACE,
   jackknife, bootstrap et la couverture de Good rendent `NA` plutôt qu'un
   nombre calculé sur des décimales arrondies — plausible et faux.
3. **Chao1 de 1984 divise par F2.** À zéro doubleton — le cas *fréquent* d'un
   petit inventaire — elle n'est pas définie. C'est la forme **corrigée du
   biais** (Chao 1987) qui est affichée en premier, et c'est aussi celle que
   `vegan::estimateR` rend sous `S.chao1`.

L'intervalle de Chao1 est **log-normal, jamais symétrique** : sa borne basse ne
peut pas descendre sous le nombre d'espèces réellement observées, et un
intervalle symétrique le fait dès que la variance est grande. « Moins d'espèces
que celles comptées » ne veut rien dire.

### Une même dissimilarité recouvre deux phénomènes opposés

Baselga (2010) : deux relevés peuvent différer parce que les espèces se
**remplacent** (turnover) ou parce que l'un est un **sous-ensemble appauvri** de
l'autre (emboîtement). Conclure « les deux milieux diffèrent » sans les séparer
fait manquer ce que l'on cherchait à montrer.

Les deux identités — βsor = βsim + βsne et βjac = βjtu + βjne — sont la **raison
d'être** de la partition : si elles ne tiennent pas, les composantes ne se
somment plus à la dissimilarité. Le test les vérifie à 1e-12, **et** il les
discerne sur deux cas construits : deux relevés emboîtés (turnover = 0,
emboîtement > 0) et deux relevés disjoints de même richesse (turnover = 1,
emboîtement = 0). Sur un jeu quelconque les deux composantes se mélangent et
l'assertion ne discernerait rien.

### Similarité ou dissimilarité : les deux se publient

Les confondre **inverse la conclusion**. Jaccard vaut 0,80 entre deux relevés
très semblables en similarité, et entre deux relevés très différents en
dissimilarité. Les deux sont donc rendues côte à côte et **nommées**, plutôt
qu'une seule sous un nom qu'il faudrait deviner. Un test vérifie qu'elles sont
bien complémentaires.

Les distances métriques (euclidienne, Manhattan) restent en **distance** : les
rendre en « similarité » exigerait une normalisation arbitraire. On le dit
plutôt que d'inventer une échelle.

### La forme du fichier se déclare, elle ne s'infère pas

Deux formes existent sur le terrain, et aucune ne se devine : **long** (une
ligne par relevé × espèce, avec ou sans colonne d'effectif) et **large** (la
matrice déjà faite). Une fiche large dont la première colonne porte des noms
d'espèces serait lue à l'envers **sans un mot**, et tous les indices sortiraient
plausibles et faux.

Trois décisions du constructeur, chacune annoncée à l'écran parce qu'aucune ne
va de soi :

- **Sans colonne d'effectif, chaque ligne est un individu.** C'est la forme
  d'une fiche de terrain — mais c'est une hypothèse, donc elle se dit. Un
  fichier portant une colonne d'effectif non sélectionnée serait sinon compté à
  raison d'une observation par ligne.
- **Deux lignes de même relevé sont agrégées, pas empilées.** Un fichier qui
  répète un relevé sur plusieurs lignes est courant, et deux lignes homonymes
  compteraient sinon pour deux sites dans toute la diversité bêta.
- **Un effectif négatif est écarté et compté.** Le taire ferait disparaître une
  ligne sans cause visible.

### Huit figures, une seule sortie

Le catalogue (`HSTAT_DIV_GRAPHIQUES`) est déclaré une fois et le sélecteur en
dérive. Huit `plotOutput` côte à côte auraient demandé **huit blocs d'export à
tenir d'accord**, et c'est la copie oubliée qui ment — la dérive déjà corrigée
sur les formats d'image, les champs de DPI, les thèmes et les palettes.
L'aperçu et le téléchargement lisent la même fonction.

### Les comparaisons par paire se calculent en produits matriciels

Trouvé à l'audit, sans rien d'hostile : la partition de Baselga prenait **31 s
pour 300 relevés et 375 s pour 1 000**, Jaccard 12,7 s à 1 000 relevés, Chao
27,7 s. Chaque paire appelait une fonction R, et Baselga montait en plus un
`data.frame` par paire avant de les empiler. Shiny sert toutes les sessions
depuis un seul processus R : ces secondes-là, tout le monde les attend.

Le nombre d'espèces communes à deux relevés est un **produit scalaire** de
leurs vecteurs de présence : `tcrossprod()` rend les n × n d'un coup
(`.hstat_div_abc_mat()`). Bray-Curtis passe par la distance de Manhattan,
Morisita-Horn par le produit des profils, et Chao aussi — chacune de ses sommes
porte sur les espèces communes, singletons et doubletons partagés compris.
Seul Canberra garde une boucle, **une ligne contre toutes les suivantes**.

| 1 000 relevés × 200 espèces | avant | après |
|---|---|---|
| Baselga | 375 s | **0,28 s** |
| Jaccard | 12,7 s | **0,19 s** |
| Chao-Jaccard | 27,7 s | **1,0 s** |
| Canberra | 11,6 s | **3,6 s** |

**La définition par paire reste la référence.** `hstat_div_sim_binaire()` et
`hstat_div_sim_abondance()` ne servent plus au calcul de la matrice, mais le
test confronte chaque coefficient à elles, sur les cas qui font diverger une
vectorisation fautive : relevé vide (dénominateur nul, donc `NA`), effectifs
non entiers (Morisita et Chao rendent `NA`), singletons et doubletons. Mesuré
avant de publier : 1 320 cas, zéro écart. Et le test **compte les appels par
paire** — zéro — parce que l'égalité des valeurs passerait aussi sur la double
boucle d'avant.

Piège rencontré en chemin : `pmax(1, M)` **perd les dimensions** de la matrice,
le résultat prenant les attributs du premier argument, un scalaire. On écrit
`pmax(M, 1)`.

### La matrice relevés × espèces se borne avant d'être construite

Une colonne de **texte libre** choisie comme relevé ou comme espèce donne autant
de lignes et de colonnes que le fichier compte de lignes, et la matrice est
dense. Mesuré : 6 000 lignes donnaient une matrice de 6 000 × 6 000, **52 s et
1,8 Go** ; 12 000 ne rendaient jamais la main.

`HSTAT_DIV_CELLULES_MAX` (2 millions de cases) refuse **avant** `tapply()`, en
0,18 s, et le refus nomme les deux comptes : ce sont eux qui disent qu'une
colonne porte une valeur par ligne. `HSTAT_DIV_RELEVES_MAX` (1 000 relevés)
borne les analyses par paire, qui rendent n (n − 1) / 2 lignes : l'onglet le
dit par `validate()`, et l'export omet ces deux feuilles plutôt que de tomber
entier.

### Un fichier de comptages : l'identité du relevé, et les stades

Signalé à l'écran, capture à l'appui : une fiche d'entomologie porte des
colonnes d'**identité** (traitement, période d'observation, semaine) puis une
colonne par couple **espèce × stade** (`ch_Cocc`, `ad_Cocc`, `ad_Chrysope`,
`ind_Mante`…). Le module ne savait lire ni l'une ni l'autre.

#### Un relevé peut être désigné par plusieurs colonnes

`var_site` n'en acceptait qu'une. Or c'est le **croisement** (traitement ×
période × semaine) qui fait l'unité d'échantillonnage : n'en prendre qu'une
**agrège tout le reste sans un mot**. Mesuré sur le fichier reproduit — douze
lignes, deux traitements, six dates :

| Clé du relevé | relevés obtenus |
|---|---|
| `Traitement` seul | **2** |
| les trois colonnes | **11** |

Choisir « Traitement » seul fond les six semaines en un point, et la diversité
bêta n'a plus que deux relevés là où l'essai en porte onze. Les indices sortent
alors parfaitement plausibles, et faux.

`.hstat_div_cle()` compose la clé, et une date y entre par son **écriture** :
`as.character()` sur un `Date` rend bien l'ISO, mais un `POSIXct` y perdrait son
fuseau.

#### Les stades d'une même espèce ne sont pas deux espèces

C'est le piège coûteux, et il est **muet**. `ch_Cocc` et `ad_Cocc` sont la même
espèce à deux stades. Comptés séparément, ils gonflent la richesse — **huit
colonnes pour six espèces** — et avec elle tout ce qui en dépend. Mesuré sur le
relevé « Témoin » du fichier reproduit :

| | sans regroupement | avec |
|---|---|---|
| richesse | **8** | 6 |
| Shannon (bits) | **2,8153** | 2,1613 |

Soit **30 % d'écart sur l'indice lui-même**, pas seulement sur le décompte.
Rien ne lève, rien ne manque : le tableau est complet et faux.

**La détection est pilotée par les données, pas par un catalogue de stades.**
Une liste de préfixes connus (`ch`, `ad`, `lv`, `ind`…) raterait toute notation
maison. Ici un préfixe n'est reconnu que si le **même** nom d'espèce apparaît
sous **au moins deux** préfixes différents — et c'est ce seuil de deux qui rend
la détection sûre : une colonne `Bloc_1` seule ne ressemble à rien.

Corollaire : **un préfixe isolé ne renomme rien.** `ad_Chrysope` n'apparaît qu'à
un stade et garde son nom de colonne ; le réduire à « Chrysope » inventerait une
lecture que le fichier ne porte pas — et `Bloc_1` deviendrait l'espèce « 1 ».

**Le regroupement ne se devine pas**, c'est la règle du témoin des gains : il
est proposé, jamais appliqué d'office. Mais **non regroupé, le cas est nommé** —
une richesse gonflée sans un mot est précisément ce qu'on corrige.

Le regroupement se fait **à un seul endroit**, sur la matrice montée, et non
dans chacune des deux branches : `ch_Cocc` peut tout aussi bien être une
*modalité* de la colonne d'espèces en forme longue, et deux copies de la règle
finiraient par diverger. Les effectifs sont **additionnés**, jamais remplacés :
le total du relevé ne change pas, et un test le vérifie — regrouper deux stades
ne fait disparaître aucun individu.

#### `input$divSite` est devenu un vecteur

`if (nzchar(input$divSite %||% ""))` y rendrait un vecteur de booléens, et
`if()` sur plus d'une valeur **lève** depuis R 4.2. C'est la longueur qui
décide. Le piège est le même que partout ailleurs quand un `selectInput` passe
en `multiple = TRUE`.

#### Une échelle continue ne se remplace pas par une palette qualitative

Trois défauts du module ont été trouvés **au navigateur**, aucun par la suite de
tests — et le premier ne laissait rien à lire.

La palette choisie par l'utilisateur était posée sur **toutes** les figures.
C'est juste tant que l'esthétique de groupe est discrète (une couleur par
relevé, une par espèce). La carte de chaleur de dissimilarité, elle, remplit ses
cases par une **valeur** et porte donc son propre dégradé : `scale_fill_brewer`
posé par-dessus fait lever ggplot sur « Continuous value supplied to a discrete
scale », et **le graphique ne sort pas du tout**. Mesuré : sept figures sur huit
s'affichaient.

`HSTAT_DIV_GRAPHIQUES_CONTINUS` est déclarée **à côté du catalogue** plutôt
qu'écrite en dur dans le réactif : une neuvième figure à dégradé s'y inscrit au
lieu de retrouver le défaut. Le test construit les **huit** figures et exige que
chacune passe `ggplot_build` — la seule étape où l'incompatibilité des échelles
se manifeste, une figure mal composée s'assemblant sans un mot.

Aucun test n'exerçait le réactif du graphique : le catalogue était vérifié (huit
entrées), le constructeur ne l'était pas. **Compter les entrées d'un catalogue
ne dit rien de ce qu'elles produisent.**

#### Un comptage n'a pas de décimales — et l'assertion s'est trompée deux fois

`DT::formatRound` était appliqué à **toutes** les colonnes numériques : le
tableau annonçait « 392.000 individus » et « 12.000 espèces » à côté de
« 9.500 ». On doute d'un entier affiché comme s'il avait trois décimales, et
l'œil cherche la fraction qui le justifierait — le défaut déjà corrigé sur le
tableau de la DL50 (« 5.00000 degrés de liberté »).

`hstat_cols_entieres()` et `hstat_dt_arrondi()` (`R/utils.R`) portent la règle.
Le critère porte sur les valeurs **observées** : une colonne entièrement
manquante n'est pas « entière » (il n'y a rien à arrondir), un `NA` au milieu
d'entiers n'empêche pas la colonne d'en être une, et la tolérance existe parce
qu'un comptage transite par un double — `sum()` sur des entiers rend un double,
où 12 vaut parfois 11,999999999998.

**La leçon est dans les deux assertions fausses qui ont précédé la bonne**, et
c'est la troisième fois que l'outil de mesure ment dans le sens rassurant :

1. La première vérifiait que `hstat_div_richesse()` rend bien des comptages
   **entiers**. C'est vrai, et sans rapport : le défaut était dans
   l'**affichage**. Remettre `formatRound` sur toutes les colonnes ne la faisait
   pas échouer.
2. La deuxième comptait les appels à `DT::formatRound` dans le source du module
   et en exigeait **deux**. Le compte était satisfait par un appel **sans
   rapport**, posé ailleurs dans le même fichier. Une assertion qui ne distingue
   pas les deux codes ne garde rien.

C'est donc l'**effet** qui se vérifie : les décimales que DT pose réellement sur
chaque colonne, lues dans la définition qu'il engendre. Et le jeu d'essai croise
les deux traitements **dans le même tableau** — sans une colonne fractionnaire à
côté, une fonction qui arrondirait tout à zéro passerait aussi.

Corollaire de structure : la règle vivait dans le corps du `moduleServer`, où
rien n'est testable. Elle a rejoint le socle — la règle du dépôt sur les
statistiques vaut aussi pour les règles de mise en forme.

#### Deux boîtes du même nom, c'est une de trop

Le panneau de gauche portait le **choix** de la figure et ses paramètres de
calcul (indice tracé, échelle, nombre d'espèces, permutations) ; celui de droite
sa **mise en forme** (titres, tailles, thème, marges). Les deux s'intitulaient
« Options du graphique ». Qui cherche le thème ouvre la première et ne le trouve
pas ; qui cherche les permutations ouvre la seconde. C'est le libellé qui promet
ce que la carte ne porte pas, défaut que ce dépôt traque partout ailleurs.

La première s'appelle désormais « Choix de la figure ». La seconde garde le nom
qu'emploient les onze autres panneaux de mise en forme de l'application : deux
vocabulaires pour une même chose, c'est le début de la dérive.

### L'échelle de l'axe X se pose une fois, pas dans chaque constructeur

Signalé à l'écran, capture à l'appui : le réglage « Format d'affichage sur
l'axe » était sur **MM-JJ** et l'axe d'un nuage de points sortait
« Aug / Sep / Oct » — les graduations automatiques de ggplot, et en anglais.

**La cause n'était pas dans l'échelle.** `viz_get_x_scale()` rendait déjà les
bonnes étiquettes, et un test appelé sur elle seule l'aurait confirmé. Elle
était dans sa **pose** : chaque constructeur de `mod_viz.R` devait l'ajouter
lui-même, et **trois sur quatorze** le faisaient (courbe, et les deux
saisonniers). Mesuré :

| pose l'échelle | ne la pose pas |
|---|---|
| line, seasonal_smooth, seasonal_evolution | **scatter**, bar, box, violin, area, histogram, density, heatmap, pie, donut, treemap |

C'est la dérive que ce dépôt corrige partout ailleurs — formats d'image, champs
de DPI, thèmes, palettes : une règle recopiée finit par diverger, et c'est la
copie oubliée qui ment. Ici elle mentait sur **onze** types. Et le format de
date n'était pas seul à tomber : le **renommage des étiquettes** et l'**ordre
personnalisé** voyagent par la même fonction.

Elle est donc posée **au point de passage commun**, dans `createPlot()` après le
`switch`, où aucun type ne peut l'oublier. Trois réserves, chacune nécessaire :

1. **Les types sans axe X cartésien sont exclus** (camembert, anneau, treemap).
2. **On ne pose rien si le constructeur l'a déjà fait.** Deux échelles ne
   s'ajoutent pas : la seconde *remplace* la première en avertissant. Les trois
   qui posent la leur travaillent sur un tableau temporaire propre à leur
   transformation.
3. **L'échelle se bâtit sur ce que la figure porte** (`p$data`), jamais sur la
   colonne d'origine. Piège rencontré en posant ce bloc : les barres passent X
   en **facteur**, l'histogramme et la densité le ramènent à un tableau
   d'effectifs dont X est du **caractère**. Une `scale_x_date` bâtie sur
   `data[[x_var]]` — encore une `Date` à ce stade — y levait
   « transform_date() works with objects of class <Date> only » et faisait
   tomber **trois types qui, avant, s'affichaient**. Même leçon que la mesure du
   cadre carré : ce qu'on regarde doit être ce qui peut casser.

#### Une date reste une date même présentée en discret

Corollaire du point 3. Les barres et l'histogramme rendent l'axe **discret**, et
ses niveaux sont les dates *écrites* (« 2026-08-04 »). La branche discrète de
`viz_get_x_scale()` ne formatait rien : l'utilisateur réglait « MM-JJ » et ses
barres restaient en ISO, sans un mot.

Elle formate donc les niveaux qui **sont** des dates — et rien d'autre.

**Le critère est la forme *et* la valeur, et le second ne suffit pas.**
`as.Date(v, "%Y-%m-%d")` est tolérante d'une façon qui surprend : mesurée, elle
accepte **« 2026-08-04 bloc A »** et rend le 4 août, **en jetant le suffixe sans
un mot**. Un critère qui se contenterait de « `as.Date` ne rend pas `NA` »
réécrirait donc cette modalité en « 08-04 », et « bloc A » disparaîtrait de
l'axe — une donnée de l'utilisateur altérée, ce que ce dépôt tient pour le pire
défaut possible.

La première version du test ne portait que sur « T1 » et « 2024-13-45 », que
`as.Date` refuse d'elle-même : **retirer le contrôle de forme ne la faisait pas
échouer**. Le jeu d'essai porte désormais « 2026-08-04 bloc A », « 2026-08-04X »
et « 2024-1-5 ». Une assertion qui ne distingue pas les deux codes ne garde rien
— c'est la quatrième fois que ce dépôt le réapprend.

Le renommage explicite **prime** sur le format : qui a nommé son niveau
« Semaine 1 » ne veut pas le voir redevenir une date.

#### Le test porte sur les types, pas sur la fonction

C'est la forme qui compte ici. Un test appelant `viz_get_x_scale()` serait passé
au vert pendant que onze graphiques sur quatorze ignoraient le réglage : il
aurait vérifié que **l'échelle sait formater**, jamais que **le graphique la
porte**. Le test construit donc les neuf types à axe cartésien et lit les
étiquettes rendues par `ggplot_build` — la seule étape où l'étiquette réellement
affichée existe.

## Audit de l'application : ce que le navigateur envoie n'est jamais borné par l'interface

Mené sur toute l'application après celui de la DL50, avec la même méthode :
**mesurer**, pas relire. Une règle en sort, et elle vaut partout : un `max =`
sur un `numericInput`, un nombre de lignes dans un tableau `DT`, une liste de
choix — tout cela est **affiché** par le navigateur, qui peut envoyer autre
chose. Shiny sert toutes les sessions depuis **un seul processus R** : une
entrée non bornée côté serveur fige l'application pour tout le monde.

### Les indices de cellule, dans trois tableaux et non un

La faille corrigée sur la DL50 (`input$saisie_cell_edit` non borné) existait à
l'identique dans **Doses & dilutions** et **Rendement**. `hstat_indice_client()`
(`R/utils.R`) remplace `.hstat_dl50_indice()` : **un** entier, dans les bornes,
sinon `NA` et l'édition est ignorée. Trois copies d'un même garde-fou finiraient
par diverger ; c'est la copie oubliée qui laisse passer l'écriture.

`HSTAT_SAISIE_MAX` (1 000 lignes) remplace de même `HSTAT_DL50_SAISIE_MAX` et
borne l'ajout de ligne **et** le collage des trois tableaux de saisie — le
tableau voyage entier vers le navigateur à chaque modification.

### Vingt paramètres coûteux n'étaient bornés que par le bas

Époques, arbres, itérations, permutations, horizon de prévision, décalage d'un
DLNM, tirages de randomisation… Le serveur prenait `max(valeur, plancher)` et
rien au-dessus : un nombre d'époques d'un milliard partait tel quel.
`hstat_borne_client(x, défaut, min, max)` borne des deux côtés, et **reprend
exactement les chiffres du champ** — un test lit chaque appel et le compare au
`min`/`max` du `numericInput` correspondant. Deux champs n'avaient pas de
plafond du tout (`dlStepmax`, `simH`) : ils en ont reçu un.

### Un plan d'expérience se refuse avant d'être construit

Mesuré : un plan complètement randomisé de 10 traitements × 200 000 répétitions
prenait 11,2 s, un factoriel 60 × 60 × 60 autant — chacun figeant le processus.
`hstat_design_unites()` compte les parcelles **sans les construire** (produit
des niveaux × répétitions ; `n²` pour un carré latin), et `hstat_agri_design()`
refuse au-delà de `HSTAT_DESIGN_UNITES_MAX` (10 000) en 0,2 s, en disant que
c'est le factoriel qui multiplie. `hstat_sample_allocation()` faisait un
`expand.grid()` pour compter : il prend désormais le produit des longueurs.

Le refus passe par la classe `hstat_refus` : `hstat_err_fr()` le rend **tel
quel**. Sans elle, un refus métier écrit en français serait annoncé comme une
« erreur non traduite » — ce qui est vrai pour une erreur de R, et faux ici.

### Le filtre par valeur changeait de nature avec la casse

En mode « contient », il était **littéral** sensible à la casse et passait par
une **expression régulière** insensible à la casse : « a.b » y rencontrait
« axb », et « (x » levait. `hstat_filtre_valeurs()` est littéral dans les deux
cas, borné à `HSTAT_FILTRE_VALEURS_MAX` valeurs (la boucle est linéaire en ce
nombre), et ce qui est coupé se dit.

### Les `.rds` : l'affirmation écrite plus haut était fausse

Ce fichier disait « contrairement au `pickle` de Python, la désérialisation de
R n'exécute rien ». **C'est faux jusqu'à R 4.3.x** : un `.rds` construit à cet
effet peut faire exécuter du code à sa lecture (CVE-2024-27322, corrigée dans
R 4.4.0). Et ce sont précisément des fichiers **téléversés** que l'application
lit — chargement de données, fusion de fichiers, projet de codage. Une
documentation qui rassure à tort est pire qu'une documentation absente : elle
empêche de chercher.

`hstat_lire_rds()` est la seule porte (un test barre tout autre `readRDS`), et
elle ne rend que des données (`hstat_rds_inerte()`, voir 1.97.3). Sous
R < 4.4.0 elle **refuse**, dit pourquoi et propose CSV ou Excel. Une
installation personnelle, qui ne lit que ses propres fichiers, la rouvre par
`options(hstat.rds.autoriser = TRUE)` : refuser sans échappatoire casserait le
rechargement des projets de codage là où le risque n'existe pas.

### Un fichier DuckDB n'est pas qu'un conteneur de tables

Il peut porter des **vues**, et une vue peut lire n'importe quel fichier du
serveur ou une adresse distante à la première requête. `read_only = TRUE`
protège le fichier, pas le reste du disque. `hstat_duckdb_open_file()` ouvre
donc avec `enable_external_access = "false"`
(`HSTAT_DUCKDB_FICHIER_CONFIG`) : les tables se lisent, les vues vers
l'extérieur échouent. La connexion en mémoire du mode hors-mémoire, elle, garde
l'accès : c'est elle qui lit les CSV et Parquet de l'utilisateur.

### Un champ affiché que rien ne lit

`tsHorizon` (« Horizon futur (h) », séries temporelles) était déclaré et **lu
nulle part** — l'horizon réel est `simH`. On le réglait sans effet. Retiré.

### Ce que l'audit a écarté, et pourquoi

- **Les fichiers de scénario** (`simFile` de ML, DL, séries temporelles) n'ont
  pas de plafond propre : ils passent par le plafond d'envoi global et sont
  lus par les mêmes lecteurs que le reste.
- **Le plafond d'envoi de 100 Go** est voulu : c'est le chemin hors-mémoire des
  CSV et Parquet volumineux, lus par DuckDB sans être chargés. Les formats
  Excel, SPSS, Stata et `.rds`, eux, sont chargés en mémoire — c'est une
  limite de ces formats, pas un oubli.
- **Le balisage des modules récents** (épidémiologie, diversité, rendement) :
  aucun nom de colonne n'entre dans `HTML()` sans échappement.

## Audit complet : fonctionnalités, performances, sécurité

Mené en **mesurant**, comme les précédents : suite complète, parcours des
vingt-deux onglets au navigateur sur un jeu normal puis hostile, chronométrages
du serveur, et balayage des entrées que le navigateur peut envoyer.

### Ce qui tient, mesuré

| | résultat |
|---|---|
| suite testthat (`main`) | 692 tests, 2 échecs connus de l'environnement, 0 erreur |
| parcours, jeu normal | 22 onglets, **0** sortie en erreur, **0** exception de page |
| parcours, jeu hostile | idem ; colonne `<img src=x onerror=alert(1)>` : **0** balise injectée, **0** `alert()` |
| injection de code | aucun `eval`/`parse` de saisie hors du bac à sable des formules, aucun `system()` |
| motifs | aucun `grepl` sur un motif venu de la saisie sans `fixed = TRUE` |

La seule erreur de console reste `$x.noUiSlider is not a function`, déjà
documentée comme un défaut de l'empaquetage Debian de DT.

### La page se sérialisait à chaque visite : 4,5 s du processus partagé

L'interface est un objet **statique**, construit une fois au démarrage — et
Shiny la sérialisait de nouveau à **chaque** ouverture de la page : 1,7 Mo de
balises, **4,4 à 5 s** mesurées, dont 99 % dans `htmltools::renderTags()`.
Shiny sert toutes les sessions depuis **un seul processus R** : pendant ces
cinq secondes, tout le monde attend. Dix visiteurs qui ouvrent la page
ensemble, c'est presque une minute de gel.

Une fonction d'interface peut rendre directement une `httpResponse`, que Shiny
sert telle quelle. `hstat_ui_en_cache()` sérialise à la première visite et
garde le résultat :

| | avant | après |
|---|---|---|
| requête `GET /` côté serveur | **4,4 – 5,0 s** | **4 ms** |
| premier rendu au navigateur | 7,6 – 32,8 s (selon la charge) | **2,7 s** |

Le HTML servi est le même **au caractère près** — longueur identique, seuls
diffèrent les identifiants d'onglets que `tabsetPanel()` tire au hasard à
chaque démarrage de processus. Trois points de construction, chacun testé :

1. **`renderPage` est interne à shiny** : pris par `get()` sur l'espace de
   noms, et s'il venait à manquer, l'interface est rendue telle quelle — Shiny
   la sérialise alors lui-même, comme avant. Le gain se perd, jamais la page.
2. **Le mode test de Shiny change le HTML** : il fait partie de la clé.
3. **Une interface déjà fonction reste intacte** : elle peut dépendre de la
   requête, et la mettre en cache servirait à l'un la page d'un autre.

Le test compte les sérialisations par une `tagFunction` qui incrémente un
compteur : deux visites, **une** sérialisation. Une mutation qui retire la mise
en cache le fait échouer.

### La requête reste dynamique, et une erreur de sérialisation se lève

La première version **avalait** l'erreur : `tryCatch(..., error = NULL)`, puis
l'interface brute rendue à Shiny, qui la sérialisait une seconde fois. La cause
d'origine était perdue, rien n'était consigné, et chaque visite payait **deux**
sérialisations ratées tant que le défaut durait.

`hstat_ui_en_cache()` reste une **fonction de la requête**, évaluée par Shiny
dans son contexte de restauration, et c'est elle qui sérialise à la demande. Ce
qui est gardé, c'est le résultat d'une sérialisation **réussie**, jamais un
échec :

1. **L'erreur se lève**, de classe `hstat_serialisation`, avec la cause
   d'origine dans son message **et** dans `$parent`. Elle est consignée en
   console, Shiny répond 500. Rien n'entre en cache : un défaut passager se
   corrige à la visite suivante. Le test compte **une** tentative par visite,
   pas deux.
2. **La page se revalide.** Elle porte un `ETag` (empreinte `rlang::hash` du
   HTML) et `Cache-Control: no-cache` : le navigateur redemande toujours, et une
   page inchangée répond **304 sans corps**. Mesuré au navigateur : **181 694
   octets** au premier chargement, **260** au rechargement. `no-cache` n'est pas
   `no-store` : une nouvelle version change l'empreinte, aucune page périmée ne
   peut être servie.
3. **Le cache se chauffe hors requête**, par `later::later()` dès que la boucle
   d'événements est libre. Première visite sept secondes après l'ouverture du
   port : **4,65 s** avant, **14 ms** après. Un échec à cette étape est
   consigné, jamais fatal : la requête réessaie et lève alors l'erreur.

`later` évalue ses rappels **hors des gestionnaires de l'appelant** : un
`suppressMessages()` posé autour de `later::run_now()` ne voit rien. Les
gestionnaires vivent donc **dans** le rappel.

## La première session bloquait tout le monde 28 secondes

Trouvé en mesurant la réactivité du serveur **pendant** qu'une session
s'ouvre, et le défaut existait bien avant : un `GET /` lancé à l'instant où un
visiteur arrive attendait **28 s**. Shiny sert toutes les sessions depuis un
seul processus R — pendant ce temps, aucune page, aucun clic, aucune autre
session ne recevait de réponse. Un rechargement prenait **30 s**.

Le profil est sans ambiguïté : plus de **80 %** de ce temps est le compilateur
d'octets de R (`compiler:::tryCmpfun`). Deux causes, et il faut les deux
remèdes — chacun seul laisse la moitié :

| | 1re vraie session | 2e session |
|---|---|---|
| avant | **28 s** | 1,7 s |
| session fictive seule | 10,7 s | — |
| session fictive + `server` compilé | **2,8 s** | — |

1. **La fonction `server` n'est jamais compilée par le JIT.** Mesuré : après
   une session, son corps est toujours un arbre syntaxique. Elle était donc
   interprétée à chaque ouverture, et chaque fermeture qu'elle crée était
   neuve. `compiler::cmpfun()` explicite, une fois.
2. **Le JIT compile le reste au premier usage** : les dix-neuf serveurs de
   module, et surtout les fonctions que `observe()`, `reactive()` et
   `render*()` fabriquent à partir de leurs expressions — qu'**aucun nom ne
   désigne**, si bien qu'aucune précompilation par nom ne les atteint (la
   tentative a laissé 8,7 s sur la table). Une **session fictive**
   (`shiny::testServer`) passe par exactement le même code qu'un visiteur, donc
   remplit exactement le même cache.

`hstat_prechauffer_session()` fait les deux dès que le processus est libre, en
**deux rappels successifs** : une requête arrivée entre les deux est servie
entre les deux. Le démarrage n'est pas allongé, et rien n'est ajouté au travail
total — ce prix, le premier visiteur le payait.

**L'enveloppe est la pièce qui rend la compilation différée possible.**
`shinyApp()` capture la fonction serveur une fois pour toutes : la remplacer
ensuite dans l'environnement global ne changerait rien. L'enveloppe lit
`courant` **à chaque session**, si bien que celles ouvertes après la
compilation passent par le code compilé. Une mutation qui retire l'échange fait
échouer le test.

Un échec n'est jamais fatal — c'est un gain de temps, pas une condition de
fonctionnement. `options(hstat.prechauffage = FALSE)` le désactive. Le pire cas
qui reste : un visiteur arrivé **pendant** le préchauffage attend la fin de
l'étape en cours, soit au plus ce qu'il attendait déjà.

**`later` est déclaré en `Suggests` et nommé dans la liste de la CI.** Il
arrive avec shiny, donc il est toujours là — et c'est précisément pourquoi
l'oubli ne se voyait pas en local : `R CMD check` refuse tout `later::` non
déclaré, et le test qui confronte les paquets appelés à `DESCRIPTION` aussi.
L'appel reste gardé par `requireNamespace()` : ce qui n'est pas déclaré n'est
pas garanti.

`shiny::testServer()` refuse de s'imbriquer (« may not indirectly call
itself ») : le préchauffage ne doit jamais être déclenché depuis un test qui
tourne lui-même sous `testServer`. D'où l'argument `differer = FALSE`, qui rend
l'enveloppe et ses deux étapes sans rien planifier.

### Une étape enchaînée à délai nul passe devant la requête

Mesuré au repos sur 1.13 : le port s'ouvre en **12 s**, mais une page demandée
à cet instant attendait **40 s** — la somme exacte des trois étapes de
préchauffage (sérialisation 5 s, compilation 9 s, session fictive 25 s). La
promesse écrite plus haut — « une requête arrivée entre les deux est servie
entre les deux » — ne tenait pas : httpuv traite une requête en plusieurs
rappels successifs, et une étape replanifiée à délai nul se replace devant
eux.

Deux corrections, chacune testée :

1. **Une seconde d'écart entre les étapes** (`HSTAT_PRECHAUFFAGE_ECART`). La
   page d'ouverture n'attend plus que la sérialisation et la compilation, dont
   sa propre session a de toute façon besoin : **40 s → 14 s**.
2. **Une vraie session ouverte avant la session fictive l'annule.** Le visiteur
   a déjà payé la compilation que le préchauffage devait lui épargner ; la
   rejouer bloquerait 25 s de plus le processus partagé, pour personne. C'est le
   cas d'un lancement local, où le navigateur s'ouvre en même temps que le port.

La session fictive ne compte pas elle-même comme une vraie session : sans ce
drapeau (`en_fictive`), elle se désactiverait en se lançant.

### Visualisation : l'export vit sous la figure

Demandé à l'écran, capture à l'appui : « Exporter le graphique » occupait une
rangée de largeur 12 sous les **deux** colonnes, donc sous la plus haute — celle
des réglages —, loin de la figure qu'il exporte. La boîte vit désormais dans la
colonne `col-sm-8` du graphique, juste dessous (`box(width = NULL)` : la colonne
porte la largeur). Le test passe par l'arbre et par l'ordre de la page, comme
celui de la DL50 ; il échoue sur l'ancienne disposition.

### Une variable lue d'ensemble, sans le détail des niveaux de X

Demandé à l'écran, capture à l'appui : tracer HAUTEUR en une seule boîte,
nommée d'après la colonne (« TRAITEMENTS »), plutôt qu'une boîte par
traitement. La case « Ne pas détailler les niveaux de X » ramène la colonne X à
un facteur d'un niveau — son propre nom — dans `plotData()`, **avant** la
lecture des dates et des nombres, qui ne doivent pas s'y appliquer.

`HSTAT_VIZ_X_REGROUPABLE` déclare les types où X est un axe de catégories
(boîte, violon, barres, nuage) : sur un histogramme ou une densité, X **est** la
mesure, et la ramener à un niveau effacerait la variable tracée. La liste sert
à l'interface (la case n'y est offerte que pour ces types) **et** au calcul : une
case restée cochée après un changement de type ne fait rien ailleurs. Les
étiquettes par niveau ne s'appliquent pas tant qu'elle est cochée, et
l'interface le dit. Le test construit les quatre types et lit l'étiquette
rendue, puis vérifie que décocher rend les six niveaux.

### Un pas de graduation fixe un nombre de traits, et c'est le navigateur qui le choisit

`seq(debut, fin, by = pas)` rend (fin − début) / pas traits, et ggplot les
dessine **tous**. Mesuré sur un axe de 0 à 100 :

| pas | traits | rendu |
|---|---|---|
| 1 | 101 | 0,14 s |
| 0,001 | 100 001 | **21 s** |
| 0,0001 | 1 000 001 | plus de deux minutes |

Rien d'hostile n'est nécessaire : un rendement en kg/ha (5 000) gradué au pas
de 0,5 en demande dix mille. **Dix sites** construisaient leur suite ainsi —
Visualisation (X, Y, second axe en ggplot et en plotly), comparaisons post-hoc
(X, Y), seuils d'efficacité, rendement, et le kit de mise en forme partagé.

`hstat_graduations()` est la porte unique. Au-delà de
`HSTAT_GRADUATIONS_MAX` (100) traits, le pas est **élargi** sur la série 1-2-5
de ses multiples, jamais ignoré : les graduations restent des multiples du pas
demandé, et l'axe se lit encore — cent traits ne se lisent déjà plus. Sous le
plafond, la suite est **exactement** celle d'avant, et le test l'exige.

Un balayage par l'analyseur barre le retour d'un `seq(..., by = <pas>)` dans
les quatre modules concernés.

### L'écrivain d'images bornait la résolution, pas la taille

`hstat_ecrire_image()` ramenait le DPI pour tenir sous 20 000 px, mais pas en
dessous de 72. Des pouces venus du navigateur — l'export du graphique du Khi²
calcule pixels / 96 sans borne — pouvaient valoir un million : même à 72 DPI le bitmap dépassait ce que Cairo sait allouer, et
**l'image de secours, tracée à la même taille, échouait avec lui**. Aucun
fichier n'était écrit, et Shiny renvoyait sa page d'erreur HTML sous le nom
`.png` — le défaut exact que l'écrivain commun existe pour empêcher.

La taille est désormais bornée chez l'écrivain, entre `HSTAT_IMG_POUCES_MIN`
(1) et `HSTAT_IMG_POUCES_MAX` (200) — 200 pouces étant aussi la plus grande page
qu'un PDF puisse porter. Le test lit les **octets** du fichier produit : la
signature PNG, et les dimensions d'en-tête d'une figure ordinaire, inchangées.

### Trois corrections de passage

- **Le kit lisait une quosure par `[[`**, ce que rlang déprécie : un
  avertissement à **chaque** tracé portant un pas, dans la console d'un serveur
  partagé. Trouvé par le test ci-dessus, pas par une relecture. L'expression se
  prend par `rlang::quo_get_expr()`.
- **Un nombre de strates fractionnaire** faisait lever `sprintf("%d", 2.5)` et
  tomber la sortie du calcul d'effectif d'enquête : `as.integer()` avant.
- **Le type de plan entrait tel quel dans le nom du fichier téléchargé** :
  il passe par `hstat_nom_fichier()`, comme les autres noms construits depuis
  une saisie.

### Ce que l'audit a écarté, et pourquoi

- **Les dimensions d'export en pixels** des modules qui passent par
  `hstat_export_dims()` étaient déjà bornées à 200 pouces : seuls les exports
  qui calculent leurs pouces à la main étaient exposés.
- **Les autres champs numériques sans plafond** (effectifs de puissance, nombre
  de solutions filles, tailles de test des séries) sont bornés côté serveur
  par leur calcul ou par `hstat_borne_client()` : vérifiés un par un.
- **Le badge `#multiYBadge`** est écrit sans `ns()` des deux côtés — interface
  et JavaScript — et se rencontre donc : ce n'est pas le défaut de namespace
  déjà documenté.
- **Les deux `shinyjs::runjs`** n'interpolent qu'un entier et une chaîne base64.

## Audit 1.15.2 : les vingt-deux onglets, ouverts, cliqués, attaqués

Mené en **mesurant**, comme les précédents. Trois passes, sur toute
l'application et sans exception de module :

| Passe | Résultat |
|---|---|
| suite testthat | 736 tests avant, 0 échec, 33 sautés (paquets optionnels absents) |
| les 22 onglets ouverts au navigateur, jeu normal puis hostile | 0 sortie en erreur, 0 exception de page, 0 balise injectée, 0 `alert()` |
| chaque bouton d'action visible cliqué, onglet par onglet | 92 boutons, **aucune session tombée**, seuls les refus attendus |

La seule erreur de console reste `$x.noUiSlider is not a function`, l'empaquetage
Debian de DT déjà documenté.

### Un plafond d'interface ne protège rien : cinq qui manquaient

La règle est écrite depuis l'audit précédent (`hstat_borne_client()`). Un
balayage de **tous** les champs dotés d'un `max =` contre leurs lectures serveur
en a trouvé cinq dont le coût dépend de la valeur :

| Champ | Ce qu'une valeur forgée coûtait |
|---|---|
| `mv_kmeans_nstart` | k-means est **linéaire** en `nstart` : 1,2 s pour 100, 10,5 s pour 1 000 — des heures pour 10⁶ |
| `sar_p` … `sar_Q` (SARIMA) | autant de paramètres à optimiser que l'ordre demandé |
| `ai_maxdoc`, `ai_ncodes` | le corpus **entier** envoyé chez un tiers payant ; un champ vidé faisait lever `if (NA)` |
| `descPlotWidth`, `descPlotHeight` | une image d'un million de pixels de côté |

Le test qui confronte chaque `hstat_borne_client()` au `min`/`max` de son champ
couvre les cinq sans une ligne de plus : il lit l'arbre.

### Une grille de courbe a une TAILLE fixe, jamais un PAS fixe

La courbe « marge d'erreur en fonction de n » de l'onglet enquête traçait
`seq(20, 1,5 × n_final, by = 5)`. L'effectif dépend de champs **sans plafond** —
effet de plan, écart-type — et un effet de plan de 10⁶ donnait n_final ≈ 4,8 ×
10⁸, donc ~10⁸ points et autant d'appels à la marge. La grille compte désormais
`HSTAT_SV_COURBE_POINTS` (400) points ; la forme de la courbe ne change pas.

Au passage, `hstat_survey_size()` refuse une marge nulle, vide ou négative et un
effet de plan inférieur à 1 : une marge nulle rendait un effectif **infini**, et
un champ vidé « NA personnes à enquêter ».

### Un `.xlsx` est une archive, et sa taille sur disque ne dit rien

readxl décompresse la feuille entière avant de l'analyser. Mesuré : une feuille
de **387 Ko** sur disque en fait **93 Mo** décompressée (rapport 241) et demande
**13 s** — quelques Mo envoyés figent donc le processus partagé plusieurs
minutes. Le plafond d'envoi de 100 Go, posé pour le chemin hors-mémoire des CSV,
ne protège rien ici.

`hstat_lire_excel()` est la **seule porte** vers `readxl::read_excel()` (un test
barre tout autre appel ; il y en avait sept). `hstat_excel_controle()` lit la
table des matières de l'archive — sans rien décompresser — et refuse au-delà de
`HSTAT_EXCEL_DECOMP_MAX` (500 Mo) ou d'un rapport `HSTAT_EXCEL_RATIO_MAX` (100)
dès que la feuille dépasse 50 Mo. Un classeur réel se compresse d'un facteur 5 à
20 ; un `.xls`, binaire, n'est pas une archive et passe.

La lecture **par feuilles** contrôle l'archive **avant** sa boucle : dans la
boucle, le refus aurait été rangé parmi les feuilles « ignorées », son motif
jamais lu.

### Un nuage interactif est allégé, et l'allègement se dit

La conversion plotly et l'envoi sont linéaires en nombre de points : 100 000
points font 2,1 s et **8,1 Mo** de JSON. `.hstat_plotly_alleger()`, posé dans
`hstat_plotly_clean()` — donc sous **chaque** `renderPlotly` —, ramène les
traces de **points** à `HSTAT_PLOTLY_POINTS_MAX` (20 000) par un pas régulier,
chaque groupe gardant sa part (un groupe rare ne disparaît pas). Mesuré :
8,1 Mo → **1,8 Mo**.

Deux types de traces ne sont **jamais** touchés : la boîte à moustaches, qui
calcule ses quartiles dans le navigateur sur **toutes** les valeurs, et la
courbe, dont l'allègement changerait la forme. Une annotation sur la figure dit
combien de points sont montrés : une figure à laquelle il manque des points sans
rien qui le dise se lit comme un jeu plus petit.

### L'atelier de codage relisait un message du navigateur sans le borner

Le dépôt d'un code portait `start`, `end` et `code` venus du navigateur. Un
vecteur faisait lever `if()` — donc fermer la session —, et des bornes hors du
texte s'enregistraient telles quelles (début à −10⁹), faussant la ligne de
codage et l'export. Le code doit être **un** identifiant connu, les bornes sont
ramenées dans `[0 ; nchar(texte)]`. Le curseur de document passe par
`hstat_indice_client()`, comme les trois tableaux éditables.

### Deux fautes de français, et leur clé avec elles

« le résultat **à** 3 valeur(s) » (verbe avoir : **a**) et « « %s » applique à »
(**appliqué**). La clé du dictionnaire est la phrase française : corrigée dans
le code seul, la traduction anglaise aurait cessé de s'appliquer en silence.

### Ce que l'audit a écarté, et pourquoi

- **La largeur rendue par `clientData`** est forgeable elle aussi, mais c'est le
  mécanisme de **tout** `renderPlot` de Shiny, pas une particularité de HStat.
- **Une clé d'API posée dans l'environnement du serveur** sert à tout visiteur
  qui choisit le fournisseur sans saisir de clé : c'est le mode d'exploitation
  prévu, et l'adresse ne peut plus la détourner (audit précédent). Un
  exploitant qui ne veut pas payer pour ses visiteurs ne pose pas la variable.
- **`eval()`** : six sites, tous sur du code de l'application (mappages ggplot,
  `Authors@R`, `crosspred`), aucun sur une saisie hors du bac à sable.
- **Les modèles ML, DL et le clustering** sont déjà plafonnés
  (`HSTAT_DIST_MAX_N`, `HSTAT_ML_MAX_N`, époques et arbres bornés).

## Tests appariés : un test à un échantillon sur les différences

Deux mesures prises sur la **même** unité (avant / après, gauche / droite, deux
méthodes sur le même échantillon) ne sont pas deux groupes. Le module ne
proposait que des tests à groupes indépendants : le t de Welch ou de Student,
et le « Test de Wilcoxon », qui est Mann-Whitney. Appliqués à des mesures liées,
ils versent la variabilité d'une unité à l'autre dans l'erreur. Mesuré sur dix
plantes qui gagnent chacune 1 ± 0,3 mais diffèrent entre elles de ± 5 :
**apparié p = 2 × 10⁻⁶, Welch p = 0,54**. L'effet est net, et le mauvais test
ne le voit pas.

Trois boutons, rangés avec leur famille :

| Bouton | Colonne | Calcul |
|---|---|---|
| Test t apparié | paramétriques | t de Student sur les différences, dz de Cohen |
| Wilcoxon apparié (rangs signés) | non paramétriques | rangs signés des différences, r = Z / √n |
| Test du signe apparié | non paramétriques | binomial sur le signe des différences, sans hypothèse de symétrie |

**Le test apparié EST le test à un échantillon des différences contre 0.**
`hstat_test_apparie()` passe donc par `hstat_ref_test()`, qui portait déjà le t,
le Wilcoxon signé et le test du signe. Une statistique n'a qu'une définition
dans ce dépôt, et le test vérifie l'égalité avec `t.test(paired = TRUE)`,
`wilcox.test(paired = TRUE)` et `binom.test()`.

**Le sens est fixe et dit : deuxième mesure MOINS première.** Une alternative
unilatérale « supérieure » se lit « la deuxième dépasse la première ».
L'interprétation est écrite en deux phrases entières plutôt qu'avec un
adjectif en argument, parce que `trf()` ne traduit pas ses arguments et que
« supérieure à » ne s'ordonne pas pareil en anglais.

### Deux formes de fichier, et aucune ne se devine

- **Deux colonnes** : exactement deux variables réponse, une ligne par unité.
  Une ligne à laquelle manque une mesure est écartée **et comptée**.
- **Format long** : la réponse, le facteur (deux modalités) et le **sujet** du
  bloc « Mesures répétées ». Un sujet mesuré plusieurs fois dans une même
  condition est ramené à sa moyenne, c'est annoncé. Un sujet auquel manque une
  condition est écarté et **nommé**.

Aucun sélecteur de colonne de plus : deux façons de désigner les mêmes colonnes
finiraient par diverger. Seuls la forme, l'hypothèse alternative et le niveau de
confiance sont des réglages propres.

### Ce qui se dit au lieu de lever

- **Des différences toutes égales** n'ont ni t ni rangs : verdict
  `indeterminable`, avec la valeur de la différence. Le test du signe, lui,
  reste calculable tant qu'elles ne sont pas nulles.
- **La normalité se juge sur les différences**, pas sur chaque mesure : c'est
  l'hypothèse du t apparié. Rejetée (Shapiro-Wilk), elle oriente vers le
  Wilcoxon apparié ou le test du signe, dans la note sous le tableau de détail.
- **Un facteur à plus de deux modalités** renvoie à l'ANOVA à mesures répétées
  ou à Friedman.

## Audit des tests sautés : un test sauté ne garde rien, il faut le faire tourner

La suite locale annonçait **33 tests sautés**, tous pour la même raison : quatre
paquets absents de ce conteneur — `dlnm` (26), `duckdb` (4), `agricolae` (2),
`PMCMRplus` (1). La CI, elle, rend **0 sauté** : les quatre y sont nommés dans
la liste d'installation. Les sauts sont donc propres à l'environnement, pas au
dépôt. Mais ce n'est vrai que pour une CI qui a tourné : localement, ces 33
tests ne prouvaient rien.

Les quatre ont été installés depuis le miroir CRAN de GitHub (`dlnm` en 2.4.7,
qui accepte R 4.3 ; `duckdb` compilé depuis les sources). **Les 33 tests
tournent et passent.**

### Un test qui passe ne prouve pas qu'il garde : neuf mutations

Chaque règle gardée par les tests réactivés a été abîmée à dessein :

| Mutation | Échecs |
|---|---|
| retard rapproché d'une colonne voisine au lieu d'être rendu absent | 1 |
| retard lu par son rang de colonne | 1 |
| test de Wald sur toutes les surfaces (`^cb`) | 2 |
| référence hors étendue non ramenée | 4 |
| demi-matrice PMCMRplus non symétrisée | 2 |
| facteur de transfert négatif accepté | 3 |
| fenêtre de retard amputée de son premier retard | 4 |
| Games-Howell protégé par l'ANOVA de Fisher | 3 |
| effets simples sans protection | 1 |

**Neuf sur neuf attrapées.**

### Ce que l'audit a trouvé : deux défauts réels

**Un DLNM à dix expositions ou plus ne se calculait pas.** Les surfaces entrent
dans la formule sous `cb1`, `cb2`… Or `dlnm::crosspred()` retrouve les
coefficients d'une surface **par motif sur son nom** : celui de `cb1` attrapait
aussi `cb10`. Mesuré : neuf expositions passent, la dixième rend « Prédiction
impossible : réduisez le nombre de nœuds ou le décalage » — un motif qui accuse
un réglage sans rapport. Rien ne plafonne le nombre d'expositions, et un fichier
climatique en porte facilement dix.

Les noms ont désormais tous la **même longueur** (`cb01` … `cb10`) : aucun n'est
le préfixe d'un autre. Sous dix expositions la largeur vaut 1, et les noms ne
changent pas. Les fenêtres de retard filtraient elles aussi par `^cb1` sans le
`v` final, que le test de Wald exige déjà ; elles le portent aussi. C'est un
**mutant équivalent** une fois les noms calés, et documenté comme tel : aucun
test ne le fige.

**Une boîte ou un violon sur un axe de dates traçait UNE seule boîte.** Une boîte
groupe par la valeur discrète de x, et une date n'en a pas : quatre dates de
trois mesures donnaient une boîte mêlant les quatre. ggplot2 avertissait « did
you forget `aes(group = ...)` » — c'est la CI qui l'affichait, à chaque passe,
sans que rien n'échoue. Une date est désormais groupée, avec la couleur en
interaction quand il y en a une (sans quoi deux lots d'une même date se
fondraient). Un X numérique n'est groupé qu'en deçà de
`HSTAT_VIZ_GROUPES_X_MAX` (50) valeurs distinctes : au-delà, chaque valeur
donnerait une boîte d'une observation.

### Et un bruit de console

Avec un seul essai, la figure DL50 posait un titre de légende `colour` et `fill`
qu'aucune couche n'utilise : ggplot2 ≥ 3.5.2 annonce « Ignoring unknown labels »
à **chaque** rendu, dans la console du serveur partagé. La CI en affichait des
dizaines par passe. Le titre ne se pose plus que s'il y a une légende.

### Leçon de méthode

Lire la sortie d'une CI verte n'est pas une formalité. Les deux défauts de la
figure étaient écrits en toutes lettres dans les avertissements d'une passe
réussie — et un avertissement répété à chaque passe finit par ne plus se lire.

## Friedman exige un plan non répliqué et complet, Durbin un plan équilibré

Signalé à l'écran : « Non paramétrique répété » rendait Friedman avec la
statistique et la p-value **vides** et l'interprétation « — ». Un fichier
d'essai porte rarement une observation par sujet et par période : plusieurs
plantes par parcelle et par date, une date manquée. `friedman.test()` lève alors
« not an unreplicated complete block design », et l'erreur était avalée par un
`tryCatch(..., error = NULL)`.

`hstat_rm_blocs()` / `hstat_rm_np()` (`R/utils.R`) préparent et calculent, hors
du serveur — la règle du dépôt :

1. **Plusieurs mesures d'un sujet à une période → leur moyenne**, la règle déjà
   posée pour les tests appariés ; et c'est annoncé.
2. **Friedman écarte le sujet incomplet et le nomme.** Le test vérifie la
   statistique contre `friedman.test()` sur les moyennes des sujets complets.
3. **Durbin refuse un plan déséquilibré.** `PMCMRplus::durbinTest()` ne lève
   pas hors d'un plan en blocs incomplets équilibré : il rend un khi-deux
   **négatif** et p = 1 — mesuré −62 sur quatre sujets complets et un
   incomplet, c'est-à-dire « non significatif » sur un effet net. Le refus
   nomme les tailles et oriente vers Friedman ou ART.
4. **Un échec ne laisse jamais « — »** : la colonne « Interprétation » porte le
   motif. Et l'interprétation dit « Le test de Friedman » (ou Durbin) « entre
   les périodes », là où elle disait « L'ANOVA ».

Trois mutations (moyenne retirée, garde d'équilibre retirée, sujets incomplets
gardés) sont toutes attrapées.

## La couleur d'un bouton dit sa famille

Demandé à l'écran :

| Famille | Couleur | Où c'est posé |
|---|---|---|
| tests paramétriques | vert (`btn-success`) | `mod_tests.R`, colonne « Tests paramétriques » |
| tests non paramétriques | bleu (`btn-primary`), titre compris | `mod_tests.R`, colonne « Tests non-paramétriques » |
| charger, télécharger | vert (`--mixte`) | **la feuille de style**, pas les boutons |

Les quatre-vingt-dix-huit `downloadButton()` portent chacun leur classe
(`btn-info`, `btn-primary`…) : une couleur recopiée sur chacun finirait par
diverger, et c'est le bouton oublié qui ment. La règle vise donc
`.btn.shiny-download-link`, dont la spécificité l'emporte sur `.btn-info` sans
`!important`, plus le « Parcourir » des `fileInput` (`.btn-file`) et les exports
CSV / Excel des tableaux DT. « Copier » n'est pas un fichier et garde sa couleur.

### `actionButton()` ajoute toujours `btn-default`, et c'est lui qui gagnait

La mesure au navigateur l'a montré avant toute modification de couleur :
« Charger » et **tous** les boutons de test sortaient **blancs**
(`rgb(255, 255, 255)`), alors que le code les déclarait `btn-success` depuis
toujours. `shiny::actionButton()` et `downloadButton()` ajoutent `btn-default`
à la classe demandée ; dans `hstat-theme.css`, la règle `.btn-default` venait
**après** les règles de couleur, à spécificité égale — elle l'emportait. Les
couleurs voulues par le code ne s'affichaient nulle part dans l'application.

`.btn-default` est donc posée **avant** les couleurs, et chaque couleur porte
son survol : `.btn-default:hover` (une classe et une pseudo-classe) battait
`.btn-success` (une classe), et un bouton vert blanchissait sous la souris. Le
test vérifie l'**ordre** des règles — c'est la cause, pas la couleur, qu'il faut
garder.

Le chi² d'adéquation et la comparaison à une norme gardent leur couleur de
section : ce sont des familles à part, et le chi² d'adéquation n'est pas un test
paramétrique au sens où l'est le t.

Le test lit l'**interface rendue** et la **règle entière** (sélecteurs *et*
couleur) : une règle qui viserait les bons sélecteurs avec une autre couleur
passerait une assertion qui ne lirait que les sélecteurs.

## Le bloc de combinaison des feuilles s'ouvre à la demande

Il était déplié d'office (`open = NA`), au motif qu'une ligne repliée passait
inaperçue. Demandé à l'écran : c'est à l'utilisateur de l'ouvrir. Déplié, il
poussait hors de l'écran le bouton « Charger » pour qui voulait seulement lire
une feuille. Le titre du bloc dit le nombre de feuilles, ce qui suffit à le
signaler. Le test exige l'absence de **tout** argument `open` — même `NA`, le
navigateur le lit comme « ouvert ».

Même règle, même raison, pour **« Utiliser un jeu de données intégré à R »** :
il était visible d'office (un `div`), et poussait la fusion de fichiers hors de
l'écran pour qui charge son propre fichier. C'est désormais un `details` replié,
comme la fusion juste en dessous ; le titre reste visible. Le test lit l'arbre
de `UX.R` et refuse tout `open`, une mutation `open = NA` le fait échouer.

## Tout sélectionner, tout désélectionner : une couleur chacun

Quatorze boutons dans quatre modules portaient chacun leur couleur — vert,
rouge, orange ou gris selon le module où on les avait écrits. Ils passent par
`hstat_btn_tout()` / `hstat_btn_aucun()` (`R/utils.R`), qui posent une classe
propre ; la feuille de style la colore **une fois** : **violet** (#6741d9) pour
cocher, **ardoise** (#5f6b7a) pour décocher. Les deux boutons de la boîte
d'actions des listes `pickerInput` (`actions-box`) suivent la même règle.

Ni vert (charger, télécharger, tests paramétriques), ni bleu (non
paramétriques), ni **rouge** : décocher n'efface rien, et le rouge est la
couleur d'un geste destructeur. Contraste du texte blanc : 6,3 et 5,4, au-dessus
du seuil WCAG de 4,5.

Un balayage barre tout `actionButton(…, "Tout sélectionner")` posé à la main :
c'est la copie oubliée qui garderait l'ancienne couleur. Il compte aussi les
appels aux deux aides — un balayage qui ne rencontre rien ressemble à un
balayage qui passe.

## Valeurs manquantes : chaque méthode porte son seuil

Le choix d'une méthode d'imputation dépend de la part de valeurs manquantes, et
l'interface ne le disait que pour la suppression (« si < 5 % »).
`HSTAT_NA_METHODES` (`R/utils.R`) déclare, une fois, le libellé du choix, le
seuil, l'usage et le plafond numérique de chaque méthode ; le libellé du bouton
radio, le tableau du guide, la recommandation et la note d'adéquation en
dérivent tous.

| Méthode | Seuil de NA | Source |
|---|---|---|
| suppression des lignes | moins de 5 % | Schafer (1999), Graham (2009) |
| moyenne, médiane, mode (imputations simples) | 5 à 15 % | réduisent la variance : au-delà, imputation multiple |
| KNN | 5 à 20 % | se dégrade quand les voisins sont incomplets |
| missForest | 5 à 30 % | Stekhoven & Bühlmann (2012), éprouvé jusqu'à 30 % |
| MICE/PMM | 5 à 30 % | Jakobsen et al. (2017) : exploratoire au-delà |
| valeur spécifique | selon le sens du NA | pas de plafond tiré des données |

Au-delà de 30 % (`HSTAT_NA_SEUIL_RETRAIT`), aucune méthode n'est sûre : la
recommandation propose de retirer la variable. MICE/PMM a d'abord porté un
plafond de 40 % ; il a été ramené à 30 %, à la demande, au niveau de
missForest — le seuil de retrait suit, sans quoi la recommandation
proposerait entre 30 et 40 % une méthode que la note déclare au-delà de son
seuil.

**La recommandation et la note ne peuvent pas se contredire.** Elles existaient
en deux copies (le texte et le bouton « Adopter »), avec des seuils déjà
différents de ceux du guide — 30 % d'un côté, rien de l'autre.
`hstat_na_recommandation()` est la seule, et un test exige que la méthode
recommandée soit **adaptée** au pourcentage qui l'a fait recommander.

**La note d'adéquation confronte le choix aux données** : sous les méthodes,
elle nomme la variable la plus incomplète parmi celles retenues, son
pourcentage, et dit si la méthode choisie est dans son seuil. Elle est verte ou
rouge, jamais muette. `hstat_na_adequation()` rend `NA` sur un pourcentage non
calculable — on ne branche pas sur une valeur absente.

Le guide affiche un **nom court** par méthode, pas le libellé du choix : le
libellé porte déjà le seuil, et le tableau le répétait à côté de sa propre
colonne « Seuil de NA ». Les noms courts sont des phrases (« Remplacement par la
moyenne »), jamais un mot nu : « moyenne » seul n'entre pas au dictionnaire.

Mesure au navigateur, piège rencontré une fois de plus : la note sortait vide
sur un démarrage à froid parce que la sonde attendait six secondes après
« Charger » — le fichier n'était pas encore chargé. Relancée sur l'application
chaude, elle rend la phrase. On attend ce qu'on veut voir, on ne dort pas.

## Plan & Puissance : le sens du gradient est un réglage autonome

Signalé à l'écran : changer le **sens des blocs** retournait la flèche du
gradient. Le menu ne proposait que « sens direct (haut→bas / gauche→droite) »
et « sens inverse » — un seul réglage pour deux axes —, et l'axe était
**recalculé** à chaque rendu pour rester perpendiculaire aux blocs. Une flèche
haut→bas posée sur des blocs empilés devenait gauche→droite dès que les blocs
passaient côte à côte, sans que personne l'ait demandé.

Le menu porte désormais **quatre directions séparées** — haut→bas, bas→haut,
gauche→droite, droite→gauche — plus « Automatique » et « Aucun ».
`hstat_dsg_gradient()` (`R/mod_design.R`) est la seule porte, et les **trois**
chemins de rendu du plan y passent (facetté par bloc, facetté par réplique,
plan simple) :

- une direction explicite est rendue **telle quelle**, quel que soit l'axe des
  blocs ;
- seul « Automatique » suit les blocs, perpendiculairement, dans le sens direct.

Corollaire sur la numérotation des blocs : elle suivait le sens du gradient.
Elle le suit encore quand le gradient court **le long** de l'empilement des
blocs ; sinon c'est le « Sens des blocs » qui la décide — une flèche horizontale
ne dit rien de l'ordre de blocs empilés verticalement.

Le test lit la **direction réelle de la flèche sur la figure construite**
(segment du panneau-flèche), sous `testServer()`, en changeant le sens des
blocs entre deux rendus. Sur l'ancien code il échoue exactement sur le défaut
signalé : `vertical_down` demandé, `horizontal_right` rendu.

### Puis : les blocs sont perpendiculaires au gradient choisi

Redemandé à l'écran : le gradient ne bouge plus quand on change les blocs —
**ce sont les blocs qui suivent le gradient**. Un gradient choisi commande
l'axe des blocs (vertical → blocs empilés, horizontal → blocs côte à côte), sur
les trois rendus, et l'emporte sur un « Sens des blocs » ou une orientation des
traitements contraires. Le sens inverse n'existe pas : changer le sens des
blocs ne retourne jamais le gradient. Seul « Automatique » laisse le « Sens des
blocs » décider, le gradient se posant alors perpendiculairement.

Un observateur aligne le menu « Sens des blocs » sur le gradient choisi
(`HSTAT_DSG_SENS_BLOCS`) : un menu qui dirait « gauche → droite » sous des
blocs empilés serait un réglage qui ment.

Sur le plan simple (sans facettes), l'axe des blocs était **deviné** —
« plus de rangées que de colonnes » — et le critère prenait 3 blocs de 4
parcelles pour des blocs en colonnes : le gradient automatique y tombait
**parallèle** aux blocs. L'axe est désormais **suivi** à travers les
transpositions (`blocs_en_y`), et les traits de séparation des blocs suivent le
même axe : après une transposition ils restaient horizontaux, sur des blocs
devenus des colonnes.

La section « Gradient d'hétérogénéité » vit sous la ligne « Sens des blocs » :
les deux se règlent ensemble.

### La répartition de l'échantillon accepte un nombre de répétitions imposé

Demandé à l'écran : dans « Répartition automatique de l'échantillon », choisir
soi-même le nombre de répétitions, et que le plan expérimental le reprenne. Le
moteur (`hstat_repartition()`) savait déjà borner les blocs par `max_blocks` —
**l'interface ne le lui passait jamais** : un réglage qui existait sans pouvoir
être atteint.

Le mode « Nombre de répétitions imposé » (`fixed`) pose R tel que saisi, et les
échantillons par parcelle complètent : `m = ceiling(nper / R)`. Le nombre de
blocs est ce que le terrain permet, pas ce que le calcul voudrait ; un R plus
grand que le requis donne `m = 1` et des unités en plus, que l'aperçu **dit**
(`excedent`). Un nombre absent ou aberrant retombe sur les répétitions seules,
jamais sur le sous-échantillonnage, que personne n'a demandé.

Le nombre passe par `hstat_borne_client()` aux bornes de `dsgRep` (1 à 1000),
et **les deux chemins vers le plan le transmettent** : le bouton « Utiliser
cette taille » et le lien « Récupérer le nombre de facteurs ». Le second ne
portait que les facteurs : sans les répétitions, le plan restait sur ses trois
blocs par défaut. Vérifié au navigateur : 5 répétitions imposées donnent
`dsgRep = 5` et 84 échantillons par parcelle pour 417 requis.

### La taille d'effet porte ses seuils, et ce sont ceux de SA mesure

Demandé à l'écran : indiquer sous « Taille d'effet » les seuils d'un effet
petit, moyen et grand. Un nombre nu ne dit pas s'il est petit ou grand, et
**les seuils changent d'une mesure à l'autre** : 0,25 est un f moyen mais un d
petit. `HSTAT_POW_REPERES` déclare les seuils une fois, par mesure (d, r, q, f,
w, h de Cohen 1988 ; OR de Chen, Cohen & Chen 2010) ; l'indication sous le
champ **et** la classe du tableau des résultats en dérivent.

Le tableau « Conventions (Cohen) », posé à côté de la courbe de puissance, a
d'abord été recalé sur la même table — il donnait les seuils de **f²**
(0,02 / 0,15 / 0,35) pour les tests factoriels, dont le champ attend **f**
(λ = f² × N), soit des repères dix fois trop petits. Puis il a été **retiré**,
à la demande : l'indication sous le champ porte déjà les seuils de la mesure en
cours, là où l'on saisit. La courbe de puissance prend toute la largeur, et un
test barre le retour du tableau et de sa fonction.

Trois décisions, chacune testée :

1. **Le ratio de taux n'a pas de convention publiée**, on n'en invente pas :
   l'indication le dit, et la classe vaut `NA`.
2. **Deux corrélations se classent sur q**, jamais sur r1 : le champ porte r1,
   et le classer comme un q confondrait un coefficient avec un écart de
   coefficients. `hstat_pow_valeur()` calcule q = |atanh(r1) − atanh(r2)|.
3. **En sensibilité, la valeur saisie n'est pas classée** : elle n'entre pas
   dans le calcul. C'est l'effet **détectable**, calculé, que le tableau des
   résultats classe (ligne « Classe de la taille d'effet »).

Le signe ne compte pas, et un OR inférieur à 1 se lit par son inverse. Les
phrases sont écrites d'un tenant et les en-têtes portent « Effet » devant
l'adjectif : « moyen » seul n'entre pas au dictionnaire.

### Les tailles de légende étaient ignorées sur le rendu par défaut

Signalé à l'écran : « les tailles de texte et de police ne fonctionnent pas ».
Mesuré sur la figure construite, réglage par réglage : sur le rendu **par
défaut** (blocs en facettes), la taille des modalités et du titre de légende
n'avait **aucun** effet — la légende suivait la police des axes.

La figure y est une composition **patchwork** (panneau-flèche du gradient +
plan), et `.apply_legend_fonts()` comme le kit de mise en forme rendaient une
composition **telle quelle**, pour ne pas toucher aux piles de légendes. Ils se
posent désormais sur le **panneau du plan** — celui qui porte les parcelles
(`.hstat_dsg_sur_plan()`) —, jamais sur l'ensemble : posé sur le panneau-flèche,
le trait d'axe du kit y dessinerait des axes.

Vérifié au navigateur : chacun des cinq réglages (étiquettes, axes, modalités,
titre de légende, texte du gradient) change l'image affichée. Le test mesure la
taille lue sur le thème du panneau du plan ; trois mutations le gardent.

## Numéros de lignes, volcan, légende de la distribution, Shapiro-Wilk par groupe

### Les lignes identifiées se nomment par leur nom de ligne

« Traitement des valeurs manquantes » et « Valeurs aberrantes et
winsorisation » disent désormais QUELLES lignes portent les valeurs
identifiées (`hstat_na_lignes()`, `hstat_outlier_lignes()`). Le numéro est le
**nom de ligne** du jeu de travail, celui de l'aperçu des données nettoyées :
une position se décalerait à chaque ligne supprimée, et l'utilisateur
chercherait dans son fichier une ligne qui n'est plus la bonne. Les plages se
compactent (`3, 5-8, 12`, `hstat_lignes_compactes()`).

Les bornes de détection ont quitté le module pour le socle
(`hstat_outlier_bornes()`) : la détection, le traitement et le détail des
lignes les partagent, trois copies d'une même règle finiraient par diverger.
Le détail se lit au moment de la détection, sur les mêmes réglages que le
résumé — relire les champs en direct afficherait des lignes que le tableau
voisin ne compte pas.

### Diagramme volcan

Un point par ligne du fichier, lu sur les données **filtrées** et jamais sur la
préparation du graphique, qui agrégerait deux gènes au même log2 FC en un
seul point. `hstat_volcan_donnees()` classe sur les **deux** seuils — un grand
effet non significatif, ou significatif mais minuscule, n'est pas signalé —,
ramène une p-value nulle à la plus petite positive (−log10(0) est infini) et
**compte** ce qu'il écarte (p manquante, négative ou > 1 ; rapport non positif
en mode « rapport »).

Trois exclusions dans `createPlot()`, chacune nécessaire : la couleur de
l'utilisateur (le volcan colore par classe), l'échelle X commune (sur un X
numérique elle pose une graduation par valeur distincte, des milliers), et
les titres d'axe par défaut (le nom brut de la colonne effacerait « −log10 »).
Graduations et bornes se calculent sur les valeurs transformées.

Deux pièges du rendu interactif, tous deux trouvés au navigateur. `ggplotly`
ignore les `labels` d'une échelle : la légende affichait « hausse », « ns ».
La couleur porte donc le **libellé** lui-même, effectif compris. Et ggrepel
n'a pas de traduction plotly : la couche disparaissait, et avec elle les noms
des points. `hstat_sans_repel()` la remplace par un `geom_text` décalé par
`position_nudge` — un `vjust` serait ignoré par plotly, qui poserait le nom
sur le point. L'éditeur d'étiquettes de l'axe X est masqué pour le volcan :
il annonçait « trop de valeurs uniques » sur un axe continu.

### La distribution dit ce que portent les barres et la courbe

Signalé à l'écran : rien ne disait à quoi correspond la courbe rouge. Les
barres sont la densité **observée** ; la courbe, la densité **estimée par
noyau** — un lissage des barres, pas une loi normale ajustée. Sans légende,
elle se lit couramment comme « la normale », et l'on conclut à tort sur la
normalité.

### Shapiro-Wilk par groupe, sur les données brutes et sur les résidus

Option du bouton « Test de normalité ». Le test global mélange les groupes :
deux groupes normaux éloignés forment une distribution bimodale que
Shapiro-Wilk rejette alors qu'aucune hypothèse n'est violée — le test le
vérifie sur des quantiles normaux exacts, un tirage aléatoire pouvant rejeter
par hasard.

`hstat_shapiro_groupes()` : une ligne par modalité de chaque facteur
sélectionné, sur les données brutes et/ou sur les résidus (écart à la moyenne
de la cellule qui croise tous les facteurs, soit le modèle factoriel complet),
plus une ligne « Ensemble » des résidus regroupés. **Avec un seul facteur, le
résidu d'un groupe n'est que la valeur centrée : W est identique** sur les deux
sources, et la colonne Interprétation le dit plutôt que de laisser croire à
deux calculs. Un groupe de moins de trois valeurs garde sa ligne, motif à
l'appui.

## Knock-down : KD50 / KC50 et KT50 dans le module DL50

Le knock-down (« abattement ») est la paralysie rapide d'un insecte exposé à un
insecticide neurotoxique (pyréthrinoïdes, DDT) : il tombe, sans être forcément
mort. **KD50 / KC50** est la dose ou la concentration qui abat 50 % des
individus à temps d'exposition fixé ; **KT50** le temps qui en abat 50 % à
concentration fixée — l'indicateur de surveillance de la résistance kdr.

**Le calcul est celui de la DL50, et c'est ce qui autorise à l'offrir ici** :
même probit sur le log10 de la dose ou du temps, mêmes intervalles de Fieller,
même correction du témoin. Un second moteur divergerait à la première
correction. Ce qui change, c'est le **vocabulaire** : `HSTAT_DL50_VOCAB`
déclare, par grandeur, le préfixe (DL, KD, KT) et des **phrases entières**
(axes, en-têtes, légende du modèle) — jamais un gabarit et un mot, `trf()` ne
traduisant pas ses arguments. Un « DL50 » écrit sur un temps d'abattement serait
un chiffre juste sous un nom faux.

La grandeur se choisit au-dessus des onglets (`input$reponse`) et voyage sur
l'ajustement (`hstat_dl50_ajuste(reponse =)`) : verdict, tableaux, figure et
rapport `.PRN` la lisent. Un nom inconnu retombe sur la mortalité.

**Les comptages d'un KT50 ne sont pas indépendants** quand on lit le même lot à
5, 10, 15 min : le modèle binomial suppose un lot par temps, et les intervalles
sont alors trop étroits. C'est la convention de l'usage, donc on calcule — et le
verdict le dit.

Le test exige les deux moitiés : les **chiffres identiques** d'une grandeur à
l'autre, et les **noms différents** (verdict, avertissement d'extrapolation,
axes, repères, `.PRN`). Les phrases du vocabulaire vivent dans une constante,
que le balayage des littéraux ne voit pas : un test dédié les exige au
dictionnaire.

### L'équation se lit sous la droite, plus en légende

Demandé à l'écran : en pied de figure, l'équation se lisait loin de ce qu'elle
décrit. Elle se pose **dans le cadre**, juste sous la droite (ou la courbe), aux
trois quarts de l'axe des doses : la droite monte, la place libre est en dessous
et à droite. Elle ne sort jamais par le bas du panneau. Sa taille se règle en
points (`gModeleTaille`), convertie en millimètres pour ggplot (`/ .pt`). Le
pied de figure ne porte plus rien, et le thème moderne a perdu son réglage de
`plot.caption`, devenu sans objet.

Le test relit l'étiquette sur la couche de texte qui la porte — **dans
`aes_params`**, pas dans `data` : c'est là qu'`annotate()` range son libellé, et
une sonde qui lit `data$label` rend « aucune équation » sur une figure qui en
porte une. Il exige la position sous la droite et deux tailles différentes pour
deux réglages.

### La mortalité corrigée dans « Paramètres de la régression » : celle du témoin

Elle y est d'abord entrée **dose par dose** ; ces lignes ont été retirées à la
demande — le détail par dose les porte déjà, et le tableau des paramètres ne
doit tenir que des grandeurs de l'ajustement. Reste **la mortalité corrigée du
témoin** (`hstat_dl50_temoin_corrige()`), corrigée par la mortalité naturelle
**retenue** par l'ajustement : `(p0 − c) / (1 − c)`, la même `c` que les doses
létales.

Elle vaut **0 sous Abbott**, où `c` est le témoin lui-même, et s'en écarte sous
EM, où `c` est estimée sur tout l'essai : c'est l'écart entre ce que le témoin a
montré et ce que le modèle a retenu. Le test exige les deux, sans quoi il ne
distinguerait pas la formule d'une constante. Sans témoin ou à `c = 1`, elle
vaut `NA`, jamais zéro — qui se lirait « témoin conforme ».

### « Grandeur étudiée » est repliée par défaut

Demandé à l'écran : la boîte poussait la saisie hors de l'écran pour le cas
courant, une DL50 en dose. Elle n'est **pas** supprimée — elle porte le choix du
knock-down (KD50, KT50) et celui de la DL ou de la CL, qui disparaîtraient avec
elle. Repliée, ses réglages existent et gardent leur valeur par défaut
(mortalité, dose) ; le test vérifie les deux.

## Une nouvelle feuille chargée ne vide plus les listes de colonnes

Signalé à l'écran : dans la DL50, après le chargement d'une **autre feuille** du
classeur, « D'où viennent les données » ne proposait plus rien de sélectionné —
les trois listes (doses, effectifs, morts) restaient vides.

Mesuré au navigateur, la cause est double. Les listes se **remplissaient**
bien des nouvelles colonnes, mais :

1. **rien n'y était jamais sélectionné**, même au premier chargement : la
   sélection reprenait `isolate(input$colDose)`, `NULL` au départ ;
2. après une nouvelle feuille, elle reprenait la colonne **précédente**, absente
   des nouveaux choix : `updateSelectInput()` reçoit alors un `selected`
   inconnu, et la liste reste **vide**.

`hstat_garder_choix(courant, choix, defaut)` (`R/utils.R`) porte la règle : ce
qui existe encore est gardé, sinon le défaut — lui aussi rapproché des choix —,
sinon rien. `%||% defaut`, l'idiome d'avant, ne rattrape que `NULL` : une valeur
**périmée** n'est pas `NULL`, elle passait.

La DL50 **propose** désormais une colonne par rôle
(`.hstat_dl50_colonnes_proposees()`), d'après son nom d'abord (« Concentration »,
« Effectif testé », « Morts_48h »), puis dans l'ordre des colonnes. Une colonne
de **survivants** n'est jamais proposée pour les morts : c'est l'inversion déjà
documentée plus haut.

Même défaut, même remède, partout où il existait : mesures répétées (sujet,
facteurs intra et inter), seuils d'efficacité (traitements, témoin, mesures,
répétition), atelier de codage (question ouverte, document, code du
dictionnaire) et critères de sélection des essais DL50. Un balayage par
l'analyseur barre le retour de `selected = isolate(input$x)` nu ou suivi de
`%||%`.

Le test du module relève les messages de mise à jour à la **racine** de la
session : sous `testServer()`, la session d'un module est un mandataire qui
refuse l'affectation (`session$rootScope()$sendInputMessage <- …`). Il a été
vérifié comme échouant sur l'ancien code (six assertions).

### La DL10 extrapolée ne sort plus du cadre

Signalé à l'écran : la DL90 s'affichait sur la figure, la DL10 non. Elle était
calculée — mais extrapolée sous la plus faible dose testée, donc hors de la
fenêtre, et le filtre des losanges la retirait **sans un mot**. Le cadre
s'étend désormais aux DL chiffrées demandées, dans la limite de **deux
décades** au-delà des doses testées : plus loin, la DL ne repose que sur le
prolongement de la droite, et un cadre étiré sur cinq décades écraserait l'essai
en un point. Des bornes saisies à la main l'emportent toujours, et le test le
vérifie dans les deux sens.

### DL ou CL : l'utilisateur dit ce qui varie

Le module nommait tout « DL ». Or une **dose** (quantité par individu :
application topique, ingestion) et une **concentration** (milieu, eau, air,
support imprégné) ne se publient pas sous le même nom : une « DL50 » en mg/L
n'existe pas. Un second choix, « Ce qui varie d'un lot à l'autre », fixe le
nom : DL/CL pour la mortalité, KD/KC pour le knock-down. Il ne s'applique pas au
KT50, où c'est le temps qui varie.

`hstat_dl50_cle(reponse, grandeur)` compose la clé du vocabulaire
(`mortalite_c`, `kd_c`) ; le serveur la lit partout par `cle_reponse()`, et les
cases des DL chiffrées et des repères **portent le préfixe de la grandeur** —
écrites « DL10 » en dur, elles annonceraient une dose létale sur un essai de
concentration.

## Audit 1.24.1 : un arbre qui ne rendait jamais la main

Mené comme les précédents : suite complète (784 tests, 0 échec, 0 sauté), les
22 onglets ouverts au navigateur sur un jeu normal puis hostile (0 sortie en
erreur, 0 exception de page, 0 balise injectée), puis **chaque bouton cliqué**.
C'est ce dernier passage qui a trouvé le seul défaut grave.

### L'arbre CART essaie 2^(k-1) coupures par nœud

Après « Lancer » dans l'onglet Machine learning, le serveur ne répondait plus —
plusieurs minutes à 90 % de processeur, **pour toutes les sessions**. Le profil
(`Rprof` posé avant `runApp`) désigne `rpart::rpart`. Avec une cible à **trois
classes ou plus**, rpart essaie toutes les partitions des k modalités d'un
prédicteur qualitatif, à chaque nœud. Mesuré sur 1 000 lignes et 4 classes :

| modalités | 20 | 22 | 24 |
|---|---|---|---|
| durée | 0,25 s | 0,8 s | 2,9 s |

Le temps double à chaque modalité : une colonne d'identifiants, de dates lues
comme texte ou de réponses libres (60 modalités) ne rendait jamais la main.
Cible binaire ou quantitative : rpart **trie** les modalités, le coût reste
linéaire, et rien n'est refusé.

`hstat_cart_niveaux_bloquants()` repère les prédicteurs au-delà de
`HSTAT_CART_NIVEAUX_MAX` (20) ; l'arbre est alors **refusé et nommé** dans le
tableau de comparaison (« Texte (60) »), les autres modèles s'ajustent. Le test
pose la frontière des deux côtés (20 passe, 21 non) et exige le refus en moins
de dix secondes sous `testServer()`.

### Onze champs dont le coût suit la valeur, bornés côté serveur

La règle est écrite depuis longtemps (`hstat_borne_client()`), un balayage de
tous les champs dotés d'un `max =` en a trouvé onze qui y échappaient :
imputations MICE, classes de découpage, cases d'histogramme, profondeur
d'arbre, lignes échantillonnées (dont le ré-échantillonnage hors-mémoire),
axes d'ACP, facteurs du calcul de puissance (une boucle d'interface **par
facteur**), décimales des valeurs portées, et trois niveaux de confiance — un
niveau de 5 rendait des bornes `NaN` sous une étiquette « IC500% ». Le test qui
confronte chaque borne au champ couvre les nouvelles sans une ligne de plus ;
un second exige que ces entrées ne soient **lues** que par leur borne (une ligne
qui ne fait que les nommer, dans une liste de dépendances, n'est pas une
lecture).

### Le Wilcoxon renonce à son intervalle au-delà de 20 000 valeurs

L'intervalle de Hodges-Lehmann se cherche par `uniroot` en recalculant les
rangs à chaque pas : vingt fois le coût du test. 2 × 10⁵ paires faisaient
**11 s** de processus partagé. Au-delà de `HSTAT_WILCOX_IC_MAX` il n'est pas
calculé, **et la note le dit** ; la p-value porte toujours sur toutes les
valeurs.

### Le volcan n'étiquette pas plus que son curseur

`n_labels` venait du navigateur sans plafond : tous les points significatifs
partaient en étiquettes. `HSTAT_VOLCAN_LABELS_MAX` (50), celui du curseur.

### Deux avertissements de console, chacun étouffé à sa source seule

- **`boxmode`** : plotly (R) vérifie la mise en page contre un schéma qui ne
  porte pas cet attribut propre aux boîtes, et avertit à **chaque** rendu d'une
  boîte groupée — en le gardant, et plotly.js l'applique. Le rendu passe deux
  fois par `plotly_build()` (nettoyage, puis sérialisation) : les deux sont
  enveloppés, et seul ce message précis (`HSTAT_PLOTLY_LAYOUT_TOLERES`) est
  étouffé. Un autre attribut inconnu avertit toujours, et le test le vérifie.
- **`geom_violin(drop = FALSE)`** n'existe que depuis ggplot2 3.5.0 ; avant, il
  avertissait à chaque tracé. `hstat_violin_drop()` ne le passe que si la stat
  le déclare.

Note de méthode : le premier balayage des lectures signalait `pcaComponents` et
`valueLabelDigits` encore « non bornés » — à tort : les lignes trouvées ne
faisaient que nommer l'entrée dans une liste de dépendances. Une assertion qui
compte une dépendance comme une lecture crie au loup, et finit désactivée.

## L'AFC lit aussi une table de contingence déjà construite

Signalé à l'écran : « je n'arrive pas à sélectionner la table de contingence ».
L'AFC n'acceptait que **deux variables qualitatives** — une ligne par
observation, ou par croisement avec une colonne d'effectifs. Or un tableau
croisé sorti d'un tableur a la forme inverse : une ligne par modalité de la
première variable, **une colonne d'effectifs par modalité de la seconde**.
C'est la forme d'entrée naturelle de l'AFC, et il fallait la déplier d'abord.

« Forme des données » offre les deux. `hstat_table_contingence_large()`
(`R/utils.R`) lit la seconde, et rend la même forme que
`hstat_table_contingence()` : le reste de l'analyse n'en sait rien. La table
est proposée d'office quand le fichier n'a pas deux variables qualitatives à
croiser mais porte des colonnes numériques (`VADeaths`).

Quatre décisions, chacune testée :

1. **Une case vide est un zéro**, et c'est compté : une table de contingence
   n'a pas de case manquante, seulement des croisements jamais observés.
2. **Un effectif négatif refuse la table**, colonne nommée ; une colonne de
   texte aussi.
3. **Deux lignes de même étiquette s'additionnent**, et c'est dit.
4. **La colonne d'étiquettes n'est jamais un effectif**, même cochée parmi les
   colonnes d'effectifs.

Le blocage de sélection signalé, lui, ne s'est pas reproduit : `Freq` se
présélectionne et se choisit au clic, mesuré au navigateur.

## La légende d'un graphique multivarié se modifie

Demandé à l'écran, sur l'AFC : la légende disait « Type », « Colonne »,
« Ligne » — les mots du code. Les dix-sept graphiques multivariés (les quatorze
du catalogue et les trois historiques, ACP, HCPC, AFD) portent désormais le
titre de la légende (ou son masquage), le renommage de ses éléments et les
tailles du titre et du texte. La position existait déjà.

`hstat_legende_ui()` déclare, `hstat_legende_depuis()` lit et
`hstat_legende_appliquer()` (`R/utils.R`) applique, sur le graphique **déjà
construit** — comme le titre et les libellés d'axes de `mv_habille()`. Aucune
analyse n'a à les connaître.

Trois décisions, chacune testée :

1. **Le renommage passe par les libellés de l'échelle, jamais par les
   données.** Couleurs, formes et ordre ne bougent pas, et une palette choisie
   avant (Set1…) survit : l'échelle existante est **clonée** puis complétée,
   jamais remplacée par une neuve, qui reprendrait la teinte par défaut.
2. **Toutes les échelles reçoivent le même titre et les mêmes libellés** :
   ggplot fusionne alors couleur et forme en **une** légende, comme avant —
   deux titres différents la scinderaient en deux.
3. **« ancien = nouveau », coupé au premier « = »** : un nouveau libellé peut
   en contenir un, et une ligne incomplète ne renomme rien.

Le test de l'AFC passe par `mv_habille()`, le chemin du graphique tracé : une
mutation qui retire le branchement le fait échouer, alors que le test de l'aide
seule passerait encore.

### Une carte factorielle se centre sur son origine

Demandé à l'écran. ggplot cadre sur les données : l'origine d'une carte — le
centre de gravité des profils — tombe alors près d'un bord, et les deux moitiés
d'un axe paraissent inégales. La case « Centrer le graphique sur l'origine
(0, 0) », à côté des réglages de légende, étend chaque axe **continu**
symétriquement autour de zéro (`hstat_centrer_origine()`), avec 10 % de marge
au-delà du point le plus éloigné : son étiquette tient alors dans le cadre.

Par `expand_limits()`, jamais par `coord_cartesian()` : le second remplacerait
le `coord_fixed()` d'une carte et changerait son rapport d'aspect. Un axe
discret n'a pas d'origine et n'est pas touché. Le test exige que le cadrage
d'avant **ne soit pas** déjà centré, sans quoi l'assertion ne garderait rien.

### Le tableau croisé qualitatif lit lui aussi une colonne d'effectifs

Demandé à l'écran : que `xtabs(Freq ~ Gender + Admit, data = df)` fonctionne.
L'analyse qualitative « Tableaux croisés (2 variables) » comptait les lignes ;
sur `UCBAdmissions` déplié, chaque case valait 6 (les six départements), donc
une indépendance parfaite. `hstat_q_nominal_bivariate()` prend désormais
`poids` : chaque ligne pèse sa valeur, comme dans l'AFC. La colonne est
proposée d'après son nom (`hstat_effectif_propose()`), un effectif négatif ou
illisible est écarté et compté, et la note dit d'où viennent les effectifs.
Les modalités restent triées par ordre alphabétique, comme avant.

### Une couleur s'écrit en six chiffres hexadécimaux

Trouvé en vérifiant ce lot au navigateur : le graphique de l'AFC ne se
dessinait **pas du tout** sur ce conteneur — « Malformed colour string `#bbb` ».
`#bbb` est du CSS valide, mais farver, qui décode les couleurs de ggplot2, ne
l'accepte que dans ses versions récentes : sur une installation plus ancienne,
le graphique entier tombe pour la couleur d'un trait d'axe. Les dix-neuf
couleurs à trois chiffres des sources sont écrites en six, et un test balaie
les chaînes de l'analyseur pour en barrer le retour.

## La validité d'un essai DL50 se juge sur des seuils choisis

Demandé à l'écran : préciser le ou les seuils de mortalité du témoin et en
déduire la validité de l'essai. Le seuil fixe de 20 % (`HSTAT_DL50_TEMOIN_MAX`)
ne disait qu'« élevée » ; il ne laissait ni choisir 10 %, ni distinguer
« valide sans correction » de « valide après Abbott ».

`hstat_dl50_validite(fit, seuil_correction, seuil_rejet, base)` rend quatre
états (`HSTAT_DL50_VALIDITE_ETATS`) : sous le seuil de correction, **valide** ;
entre les deux, **valide après correction d'Abbott** ; au-delà du seuil de
rejet, **non valide** ; sans témoin ou sans seuil, **non jugée** — jamais
« valide », l'absence ne prouve rien. Défauts 5 % et 20 %, l'usage OMS.

`base` choisit la mortalité comparée : **observée** (l'usage) ou **corrigée**
par la mortalité naturelle retenue (`hstat_dl50_temoin_corrige`). Sous Abbott
la seconde vaut 0 par construction : le test l'exige, sans quoi on croirait la
base sans effet. Un champ vidé n'applique pas ce seuil ; deux seuils inversés
sont remis dans l'ordre.

Le module n'affiche plus l'alerte au seuil fixe (`alerte_temoin = FALSE`) :
elle contredirait un seuil de rejet choisi à 10 %. Les identifiants ne
commencent pas par « g », réservé aux réglages de la figure.

## Nettoyage : les doublons se repèrent et se traitent

Une ligne saisie deux fois compte deux fois dans toutes les moyennes et
resserre les intervalles. L'étape 8 du Nettoyage les repère
(`hstat_doublons()`) sur toutes les colonnes ou sur une clé, et propose quatre
traitements : supprimer en gardant la première ou la dernière occurrence
(`hstat_doublons_superflus()`), supprimer les lignes sélectionnées, marquer
d'une colonne portant le numéro de groupe. Une cellule du tableau des doublons
se **corrige** en place.

Quatre décisions, chacune testée :

1. **Deux NA au même endroit sont égaux** : une recopie porte ses manquants aux
   mêmes places.
2. **La ligne se nomme par son nom de ligne**, jamais par sa position, comme
   `hstat_na_lignes()` ; la correction d'une cellule retrouve la ligne par ce
   nom.
3. **Casse et espaces ne s'ignorent que sur demande**, et seulement dans la
   comparaison : « Témoin » et « témoin » sont une modalité ou deux, seul
   l'utilisateur le sait.
4. **Une saisie prend le type de sa colonne** (`hstat_valeur_saisie()`) : la
   virgule décimale est lue, l'illisible est refusé et nommé, jamais converti en
   NA. Un facteur reçoit le niveau neuf (`hstat_ecrire_cellule()`), sans quoi
   la saisie deviendrait NA. Ligne et colonne venues du navigateur passent par
   `hstat_indice_client()`.

Le message du traitement n'est pas effacé par l'observateur des données : il
aurait disparu à l'écriture même qu'il annonce.

## Audit 1.25.1 : deux défauts dans les doublons

Mené sur le lot précédent avant tout le reste : messages forgés rejoués sous
`testServer()`, chronométrage, puis les vingt-deux onglets au navigateur (jeu
normal et hostile : 0 erreur, 0 balise injectée).

- **Une liste de lignes n'était pas bornée.** Supprimer trente mille doublons
  épars composait une notification de plusieurs centaines de Ko, envoyée au
  navigateur et illisible. `hstat_lignes_compactes(max = 100)` coupe la liste et
  dit combien il en reste (« … (+49900) »), une écriture qui se lit dans les
  deux langues.
- **Une cellule date-heure corrigée pouvait fermer la session.** Une saisie
  illisible dans une colonne `POSIXct` levait dans l'observateur. Elle est lue
  comme une date-heure ou refusée et nommée, et toute écriture qui lève encore
  se dit au lieu de fermer la session.

Mesuré : le repérage coûte 0,3 s sur 100 000 lignes et 2,9 s sur 500 000. Il ne
tourne que lorsque la boîte est ouverte, c'est-à-dire quand ses sorties sont
affichées.

## Les filtres numériques de DT reçoivent le greffon qu'ils appellent

La seule erreur de console qui restait à chaque audit,
`$x.noUiSlider is not a function`, était notée ici comme un défaut de
l'environnement. C'en est un, mais il touche toute installation de DT par les
paquets Debian. Et ce n'était pas qu'un bruit de console : **les filtres
numériques des tableaux restaient inertes**.

DT 0.31 appelle l'**ancienne interface jQuery** de noUiSlider (version 7.0.10).
Debian livre noUiSlider 15, une bibliothèque autonome sans greffon jQuery, sous
le nom de fichier du greffon (lien symbolique).
`.hstat_nouislider_casse()` lit le fichier que DT chargerait. S'il ne déclare
pas le greffon, `hstat_reparer_deps()` pose dans la page le greffon 7.0.10
d'origine (`www/lib/nouislider`, repris du miroir CRAN de DT), **sous le même
nom**. Shiny enregistre par leur nom les dépendances de la page initiale et
ne charge jamais une seconde dépendance de même nom : la copie cassée, attachée
plus tard par DT, est ignorée. Une installation CRAN, dont le fichier est
juste, n'est pas touchée.

Vérifié au navigateur. La console est vide sur les vingt-deux onglets, avec le
jeu normal comme avec le jeu hostile. Seize curseurs sont rendus dans l'onglet
Filtrage, et en déplacer un filtre bien le tableau (1 ligne sur 60).

## Un fil « mort » pour le serveur peut être lu par le navigateur

Signalé à l'écran : les analyses multivariées **qualitatives et mixtes**
(ACM, AFC, k-modes, LCA, régression logistique, AFDM, AFM, k-prototypes)
s'affichaient sans aucun réglage — ni variables, ni métriques.

Leurs boîtes vivent dans des `conditionalPanel(condition =
"input.mv_category == 'quali'")`, et seul le catalogue change cette entrée.
L'écriture `Shiny.setInputValue('mv_category', cat)` avait été retirée en 1.6.2
comme **fil mort** : aucun observateur **serveur** ne la lisait. Elle était lue
par le **navigateur**. La catégorie restait « quanti », les deux panneaux
restaient masqués, et leurs sorties, suspendues, ne se rendaient jamais.

Règle : avant de déclarer une entrée morte, chercher aussi `input.<id>` dans
les conditions des `conditionalPanel` et dans le JavaScript. Un test exige que
`selectMethod()` écrive la catégorie, sans `priority: 'event'` — une valeur
d'événement ne reste pas dans `input`, et un panneau relu plus tard ne la
verrait plus.

### L'AFC de deux variables indépendantes n'a pas d'axe

Trouvé en relançant les analyses une fois les panneaux revenus : croiser les
deux facteurs d'un plan **équilibré** (traitement × bloc) donne une inertie
**nulle**. Les parts de variance des axes valent alors 0/0, et
`if (dim12 >= 70)` levait « missing value where TRUE/FALSE needed », affiché
tel quel à la place des métriques. Ce n'est pas une erreur, c'est un résultat :
l'AFC le dit et nomme les deux variables.

Au passage, les quatorze analyses rendaient `conditionMessage(e)` brut en cas
d'échec : elles passent par `hstat_err_fr()`, comme le reste de l'application.

### Une ligne n'est pas toujours un individu : la colonne d'effectifs de l'AFC

Signalé à l'écran, sur `HairEyeColor` chargé depuis R : l'AFC de Hair × Eye
annonçait « exactement indépendantes ». Le jeu, déplié en format long, porte
**une ligne par croisement** et ses effectifs dans `Freq` ; compter les lignes
rend 2 dans chaque case, donc une indépendance parfaite — alors que les vrais
effectifs donnent p = 2 × 10⁻²⁵. Le message d'inertie nulle de 1.25.3 était
juste sur la table qu'il voyait, et faux sur les données.

`hstat_table_contingence()` construit la table, avec une **colonne d'effectifs**
facultative ; `hstat_effectif_propose()` la présélectionne d'après son **nom**
(`HSTAT_EFFECTIF_NOMS` : Freq, effectif, n…), jamais d'après ses valeurs — une
mesure entière n'est pas un effectif. Un effectif négatif est écarté et compté,
et la note sous l'analyse dit d'où viennent les effectifs. Quand l'inertie est
nulle sans pondération alors qu'une telle colonne existe, le refus la **nomme**.

## Navigateur ou fenêtre Shiny : la question se pose au lancement

Demandé à l'écran : choisir, à l'ouverture, si HStat s'ouvre dans le
navigateur ou dans la fenêtre Shiny de RStudio, et pouvoir en faire le défaut.
La question ne peut se poser **qu'avant** que l'application existe : elle vit
donc dans `run_hstat()`, à la console (`utils::menu`), et non dans l'interface.

Quatre réponses — navigateur ou fenêtre, « cette fois » ou « par défaut
désormais ». Trois décisions, chacune testée :

1. **Rien n'est écrit sans accord.** Le défaut n'est déposé dans
   `tools::R_user_dir("HStat", "config")` que sur les réponses 3 et 4 ;
   `run_hstat(ouverture = "demander")` l'oublie et repose la question.
2. **Hors session interactive, on ne choisit rien** : Shiny garde son propre
   comportement, et un `launch.browser` passé explicitement l'emporte toujours.
3. **Les lanceurs sont ceux de RStudio** (`.rs.invokeShinyWindowViewer`,
   `.rs.invokeShinyWindowExternal`) : ce sont ceux de son bouton « Run App »,
   et ils traversent le mandataire de RStudio Server, ce que `browseURL()` sur
   une adresse locale ne sait pas faire. Hors RStudio, la fenêtre Shiny
   n'existe pas : on ouvre le navigateur, **et on le dit**.

Un fichier de défaut porteur d'une valeur inconnue ne vaut pas un choix : on
redemande plutôt que d'ouvrir là où personne ne l'a demandé.

## `run_hstat()` ne se met plus à jour tout seul

La vérification au lancement (lecture du `DESCRIPTION` de la branche
principale, réinstallation par `remotes::install_github()`, relance de la
nouvelle version) a été **retirée à la demande**, avec l'argument
`mise_a_jour`, l'option `hstat.mise_a_jour`, son test et `remotes` des
`Suggests` et de la liste de la CI. Une mise à jour se fait à la main :
`remotes::install_github("houphouet/hstat")`, puis redémarrer R.

## ANOVA à mesures répétées à plusieurs facteurs : strates, interactions, effets simples

Demandé à l'écran : prendre en compte plusieurs facteurs et leurs interactions.
Le modèle croisait déjà les facteurs (`A * B`) ; trois choses manquaient, et la
première faussait les résultats.

**Un seul `(1 | sujet)` mettait toutes les strates d'erreur en commun.** Avec
deux facteurs intra-sujet, l'ANOVA à mesures répétées teste chaque effet contre
**sa** strate (sujet × A, sujet × B). Mesuré sur un essai à deux facteurs intra :
l'interaction sortait à F = 0,56 sur 55 ddl avec l'ancien modèle, contre
F = 5,91 sur 22 ddl pour afex — la même conclusion inversée.
`hstat_rm_aleatoire()` pose une strate par combinaison stricte de facteurs intra
(la combinaison complète est la résiduelle, une strate non identifiable n'est
pas posée), et le modèle mixte reproduit afex à 1e-3 près sur F et les ddl. Une
variance de strate estimée nulle (ajustement singulier) est mise en commun avec
la résiduelle : c'est l'estimation REML, pas un défaut.

**Les interactions se choisissent** (`HSTAT_RM_INTERACTIONS`) : plan complet
(défaut, le comportement d'avant), ordre 2, effets principaux seuls. afex ajuste
toujours le plan complet, et on le dit quand un autre choix est demandé.

**Les effets simples se lisent à chaque niveau des autres facteurs**
(`hstat_rm_posthoc()`, `emmeans(..., by = )`) : quand l'interaction est
significative, la comparaison d'un facteur seul moyenne sur les autres et ne
décrit aucune condition réelle. Une interaction significative est **nommée** au
-dessus du tableau, et un graphique d'interaction (moyennes ajustées ± IC 95 %
des deux premiers facteurs) se télécharge par le kit d'export.

Le test exige l'égalité avec afex **et** l'écart de l'ancien modèle : sans la
seconde moitié, il passerait aussi sur le code d'avant.

## Visualisation : barres groupées sur l'axe Y2, courbes à barres d'erreur

Demandé à l'écran, figure de publication à l'appui : des températures et des
humidités en barres sur l'axe droit, des effectifs d'insectes en courbes à
barres d'erreur sur l'axe gauche, une série par mois — dans les couleurs par
défaut de ggplot2. L'axe secondaire existait ; trois choses manquaient.

1. **Les barres de l'axe Y2 se superposaient.** Une couche par série : chaque
   couche ne décale que ses propres barres, et la dernière recouvrait les
   autres à la même abscisse. `hstat_barres_groupees()` les pose en **une**
   couche décalée, **sous** les courbes — posées par-dessus, elles masquaient
   ce qu'on vient lire. Et son `show.legend = NA`, pas `TRUE` : `TRUE` force la
   couche dans toutes les légendes, et chaque clé de courbe portait un carré
   gris.
2. **Une barre partait du zéro de l'autre axe.** L'axe droit est une
   transformation affine de l'axe gauche, calée sur les minima des deux. Des
   barres (ou des aires) sur l'axe droit imposent que les deux zéros
   coïncident : sans cela la barre part du zéro gauche, et sa hauteur ne se lit
   plus sur son axe. Le test exige `trans(0) == 0`.
3. **Les barres d'erreur n'existaient sur aucune courbe.** `vizErrorBars`
   (erreur-type, écart-type, IC 95 %) vaut pour les courbes de Y1 **et** de
   l'axe secondaire : un seul réglage, deux finiraient par se contredire.
   `hstat_viz_resume_erreur()` calcule sur les **répétitions** de chaque
   abscisse et la courbe passe par leurs moyennes — un point par abscisse,
   plus le zigzag d'une répétition à l'autre. Une abscisse d'une seule valeur
   n'a **pas** de barre (un écart-type d'une valeur n'existe pas, une barre
   nulle se lirait « aucune variabilité »). Les barres entourent la
   **moyenne** : sous une agrégation par médiane ou somme, on refuse et on le
   dit. Leur largeur se rapporte au plus petit écart entre abscisses
   (`hstat_largeur_erreur()`) : 0,2 sur un axe de dates vaut 0,2 jour.

**Les couleurs par défaut sont celles de ggplot2** (`hstat_couleurs_series()`,
c'est-à-dire `scales::hue_pal()`), là où l'axe double et les étiquettes de
légende posaient une palette maison. Les sélecteurs de couleur de chaque série
en partent ; une série sans choix explicite les retrouve, dans l'ordre de
sélection des Y.

## Une feuille dont les nombres sont écrits en texte

Signalé à l'écran : après le passage d'une feuille Excel à une autre, les trois
listes de colonnes de la DL50 restaient **vides**. Elles n'offraient que les
colonnes de type numérique, or readxl lit une colonne en **texte** dès qu'une
seule de ses cellules l'est — « 0,5 » saisi avec la virgule, « - » pour une
absence. La feuille portait ses doses, et le module ne les voyait pas.

`.hstat_dl50_colonnes_numeriques()` offre toute colonne que
`hstat_as_numeric_fr()` sait lire, et `.hstat_dl50_nombres()` la convertit au
calcul. Les marques d'absence usuelles (`HSTAT_ABSENCES`, `R/utils.R` : « - », « NA »,
« nd »…) valent une case vide : comptées contre le seuil de 90 %, un seul « - »
refusait une colonne de morts. Quand aucune colonne n'est lisible, une
notification le dit au lieu de laisser trois listes vides sans un mot.

**La lecture d'abord, la purge ensuite.** Le chargement d'un fichier purgeait
la session **avant** de lire : une feuille illisible effaçait les données déjà
en place, et chaque onglet se vidait sans dire pourquoi. La lecture précède
désormais la fermeture de l'ancienne connexion, le vidage du cache et la purge.

### Les morts avant le knock-down

Mesuré sur la fiche signalée (« Répétition, Concentration, Total Insecte
utilisé, Vivants_24h, Knock-down_24h, Morts_24h… ») : la colonne proposée pour
les morts était **« Knock-down_24h »**. Un motif unique prend la première
colonne qui le rencontre dans l'ordre du fichier, et le knock-down y précède
les morts. `HSTAT_DL50_COLONNES_MOTIFS` porte désormais ses motifs **par ordre
de priorité** : les morts d'abord, l'abattement seulement en repli.

### Plusieurs essais : la légende se renomme, chaque essai chiffre ses DL

Demandé à l'écran, figure à deux essais à l'appui : la légende disait « Essai »
et « Essai 1 », et les DL10/50/90 n'étaient chiffrées que pour un essai seul —
à plusieurs, seuls les losanges restaient, sans valeur.

**Les niveaux de la légende se renomment**, un champ par essai tracé
(`gLegNom_<i>`), vide par défaut : le nom de l'essai s'affiche en indication et
un champ vide le garde. `hstat_dl50_noms_essais()` donne les noms par défaut —
la figure et l'interface lisent la même fonction, sans quoi on proposerait de
renommer un essai que la figure n'affiche pas. Le renommage porte sur le nom de
l'essai **avant** toute couche : courbe, bande, points, losanges et étiquettes
suivent ensemble. Deux essais renommés pareil restent deux niveaux
(`make.unique`) : les fondre mêlerait leurs couleurs. Le champ n'existe qu'à
plusieurs essais — à un seul il n'y a pas de légende, et ce serait un réglage
que l'image ignore.

**Chaque losange porte son étiquette**, à la couleur de son essai : c'est la
couleur qui dit de quel essai parle le chiffre. Jusqu'à dix-huit étiquettes :
ggrepel les écarte et les relie à leur losange ; sans lui, elles s'alternent de
part et d'autre de la courbe. Les lignes de rappel vers les axes restent
réservées à l'essai seul — six faisceaux de pointillés se croiseraient.

### DL ou CL se choisit à vue, et une DL hors du cadre se chiffre au bord

Signalé à l'écran : « je dois pouvoir remplacer DL50 par CL50 », et « la DL10
ne s'affiche pas ».

**Le choix DL / CL existait, mais personne ne le trouvait** : il vivait dans la
boîte « Grandeur étudiée », repliée par défaut. Un réglage qu'on ne trouve pas
n'existe pas. Le bouton radio `exposition` est sorti de la boîte et posé sur une
ligne au-dessus des onglets ; il renomme tout — tableaux, verdict, figure,
cases des DL chiffrées, rapport `.PRN`. La boîte garde l'aide, et reste repliée.
Le test passe par l'arbre : aucun ancêtre `collapsed-box`.

**La DL10 tombait hors du cadre, en silence.** À pente faible (0,33 sur l'essai
signalé) elle vaut 2 × 10⁻⁸, quatre décades sous la plus faible dose — au-delà
des deux décades dont le cadre s'étend pour suivre les DL demandées. Le filtre
des losanges la retirait sans un mot. Elle est désormais chiffrée **au bord du
cadre**, du côté où elle se trouve, à la hauteur de son repère et juste sous
son trait (l'étiquette « DL10 » du repère est posée au-dessus). Le libellé ne
porte que le chiffre — la mention « hors du cadre, extrapolée » a été retirée
à la demande.


#### Les trois doses létales d'office, et lisibles

Signalé à l'écran après la fusion : « les DL10, DL50 et DL90 ne sont pas
chiffrées pour chaque essai ». Elles l'étaient — à condition de cocher DL10 et
DL90, la case n'en portant que la DL50 par défaut. Un réglage qu'il faut
découvrir pour obtenir ce qu'on a demandé se lit comme une demande ignorée. Les
trois sont cochées d'office ; le test lit l'interface **rendue** et a été
vérifié comme échouant sur l'ancien défaut. Les étiquettes de plusieurs essais
prennent la taille de celle d'un essai seul : à 2,6 mm elles se lisaient à peine.

## Audit 1.33.7 : trois risques résiduels fermés dans le code

Mené sur toute l'application en 1.33.6 : exécution de code, injection de
balisage, expressions régulières, fichiers téléversés, services d'IA, reprise
de session. Aucune faille exploitable ; trois risques signalés comme résiduels
se sont révélés corrigeables côté application.

### Un service d'IA ne sert plus de relais vers le réseau interne

L'adresse est saisie par le visiteur, et c'est le **serveur** qui appelle. Sur
un serveur partagé, le processus R devenait un relais vers ce que le visiteur
ne joint pas lui-même — au premier chef l'adresse de métadonnées du nuage
(169.254.169.254), qui rend des identifiants. `.hstat_ai_classe_hote()` range
l'hôte en cinq classes et `.hstat_ai_classe_permise()` tranche :

| Classe | Exemples | Règle |
|---|---|---|
| lien local, métadonnées | 169.254/16, fe80::/10, `metadata.google.internal` | **toujours** refusée |
| non canonique | `2852039166`, `0xa9fea9fe`, `0251.0376.0251.0376` | **toujours** refusée — curl lit les trois comme 169.254.169.254 |
| réseau privé | 10/8, 172.16/12, 192.168/16, 100.64/10, fc00::/7, 0/8 | refusée, sauf `options(hstat.ai.reseau_prive = TRUE)` |
| cette machine | 127/8, ::1, `localhost` | **permise** : c'est le serveur local, gratuit et hors ligne |
| nom public | `api.openai.com` | permis, puis jugé sur ses adresses |

Un **nom** se juge sur ce qu'il désigne, au moment de l'appel
(`.hstat_ai_dns_ok()`, par `curl::nslookup`) : un nom public peut pointer sur
l'adresse de métadonnées. Et **aucune redirection n'est suivie** : un 302
ramènerait l'appel là où la vérification l'a refusé.

Ce qui reste hors de portée, et il faut le dire : le **rebond DNS** — un nom
qui change d'adresse entre la vérification et l'appel. C'est l'affaire du
pare-feu du serveur.

Une assertion existante a changé de sens, et c'est voulu : `192.168.1.5` était
accepté, il est refusé par défaut et rouvert par l'option.

### La page porte des en-têtes de sécurité

`HSTAT_ENTETES_SECURITE`, posés par `hstat_ui_en_cache()` : une politique de
contenu limitée à ce que l'interface respecte déjà (`object-src 'none'`,
`base-uri 'self'`, `form-action 'self'`), `nosniff` et une politique de
référent. **Ni `script-src` ni `frame-ancestors`** : l'interface dépend de
scripts écrits dans la page, et elle s'intègre en iframe. Le test l'exige.

### Un texte venu du navigateur se borne avant d'être mis en page

`hstat_texte_client()` rend une seule chaîne, jamais `NA`, coupée à
`HSTAT_TEXTE_CLIENT_MAX` (500) caractères. Le coût d'un libellé forgé d'un
mégaoctet n'est pas sa lecture mais son **rendu** : le texte d'une figure se
met en page caractère par caractère, dans le processus qui sert toutes les
sessions. Les libellés de légende (renommage multivarié, noms d'essais de la
DL50) y passent ; le renommage est aussi borné à 200 lignes.

La taille du message lui-même, analysé par httpuv avant tout code de
l'application, ne se borne pas depuis R : c'est le serveur frontal qui le
peut. Le plafond de téléversement, lui, se règle déjà par
`HSTAT_MAX_UPLOAD_MB`.

## La barre latérale se replie par section

Demandé à l'écran : les modules des sections 1 à 5 sont masqués ; le survol du
titre de section les déroule le temps du passage, le clic les garde ouverts
(un second clic les replie). « 6. À propos » reste toujours déplié.

Le marqueur est déclaratif, dans `UX.R` (`data-hstat-repli = "1"` sur le
titre) ; `www/hstat-menu.js` regroupe les entrées qui suivent chaque titre
jusqu'au suivant. La structure du menu reste **plate** — l'imbriquer
changerait l'arbre que lisent les tests d'ordre du menu et le pilotage des
onglets par shinydashboard.

Trois décisions :

1. **Le masquage est posé par le script, jamais par la feuille de style** : si
   le script ne se charge pas, le menu reste visible au lieu de disparaître.
2. **Un délai de 250 ms avant de replier** au départ du pointeur : sans lui, le
   passage du titre aux entrées refermerait la section sous le curseur.
3. **L'état épinglé survit au rechargement** (`localStorage`), et le titre se
   pilote au clavier (Entrée, Espace).

Piège constaté, et il ne lève rien : jQuery lit l'attribut
`data-hstat-repli="1"` comme la donnée `hstatRepli`. La première version s'en
servait de marqueur d'initialisation — chaque section se croyait déjà prête, et
rien n'était replié. Le marqueur est une classe (`hstat-repli-pret`).

## La barre latérale se lit sans plisser les yeux

Demandé à l'écran : le texte de la barre latérale gagne 4 px — titres de section
14,5 px (10,5 avant), entrées 17,5 px (13,5), chevron 15 px (11). Deux sections
changent de nom : « 2. Analyses descriptives » (« Description ») et « 3. Analyses
statistiques » (« Relations & inférence »). La clé du dictionnaire est la
chaîne française : l'ancienne entrée est remplacée, pas laissée orpheline.

L'espacement des lettres des titres passe de 0,07 à 0,02 em : à 14,5 px,
« 4. MODÉLISATION & PRÉDICTION » touchait son chevron (mesuré au navigateur).

Ce resserrement ne tient que pour la police mesurée : il restait 4 px de marge
sous Linux, et une police système plus large (Windows, macOS) faisait passer le
titre sous le chevron. AdminLTE pose `white-space: nowrap` et
`overflow: hidden` sur les titres ; ils reviennent désormais à la ligne, et le
`padding-right` réserve la place du chevron quelle que soit la police.

L'entrée regroupée sous « 2. Analyses descriptives » s'appelait elle aussi
« Analyses descriptives » : le titre et son premier élément se lisaient comme
un seul. Elle devient « Statistiques descriptives », qui est d'ailleurs sa
traduction anglaise (« Descriptive statistics ») — un terme, un mot. Un test
garde les libellés, les tailles et le retour à la ligne ; il a été vérifié
comme échouant quand on retire ce dernier.

## La solution mère se calcule selon le type de test

Demandé à l'écran, protocoles à l'appui : récupérer les formules de trois
protocoles du Programme coton et préciser, dans le module DL50/CL50, le type de
test qui détermine les doses ou les concentrations de la solution mère.
L'onglet « Solution mère » les porte — dans **« Doses & dilutions »**, voir
plus bas —, et `HSTAT_MERE_TESTS` les déclare une
fois — le sélecteur, la fiche du test et le report vers l'essai en dérivent.

| Test | Grandeur publiée | Unité des niveaux | Formule de la mère |
|---|---|---|---|
| Application topique (chenilles) | dose — DL | µg/g | Q (µg) = D·x·V·100 ÷ (a·P) |
| Trempage de disques, IRAC 035 (jassides) | concentration — CL | mg/L | m (mg) = C·V ÷ (P/100) |
| Tubes imprégnés, vial test (H. armigera) | concentration — CL | µg/tube | Q (mg) = C·V·100 ÷ P |

Les exemples des protocoles sont retrouvés au chiffre près, et le test les
porte : 52,63 mg pour 1 mg/mL dans 50 mL à 95 % ; 13,3333 mg dans 10 mL, soit
1,2 mg/mL ; 1 mL puis 5 mL dans une fiole de 100 mL, 0,5 mL par tube → 6 et
30 µg. Les formules sont écrites une fois (`HSTAT_MERE_FORMULES`) et
affichées à côté de chaque chiffre : une pesée qu'on ne peut pas refaire à la
main sera recalculée, pas pesée.

Quatre décisions, chacune testée :

1. **La convention de rang est celle du protocole, et elle change le premier
   niveau.** IRAC 035 écrit Cf = C mère ÷ k^(i−1) : la mère est le rang 1.
   L'application topique teste « huit doses de solutions filles » : la
   première est déjà diluée. La case « La solution mère est le premier niveau
   testé » porte ce choix, et le type de test la pose à sa valeur.
2. **Le prélèvement se lit toujours sur la mère** (Vi = Cf·Vf ÷ C mère), la
   règle de la gamme de dilutions du même module. Sous le plus petit volume pipetable, le
   protocole IRAC demande une dilution intermédiaire validée : on le dit.
3. **Une pureté hors de ]0 ; 100] est refusée** : au-delà de 100, la masse
   pesée serait plus petite que la masse active visée, sans un signe.
   Une formulation liquide en % m/m exige sa densité : un % m/m n'est pas des
   g/L.
4. **Le type de test ne touche pas à l'essai.** Sa fiche dit le nom publié
   (DL ou CL), l'unité, le solvant, l'effectif et le seuil de rejet du témoin ;
   rien n'en est reporté dans le module DL50/CL50 (voir plus bas).

### Le calcul vit dans « Doses & dilutions », et l'essai n'en reçoit rien

Demandé à l'écran : l'onglet est passé du module DL50/CL50 à « Doses &
dilutions ». C'est sa place — la solution mère se prépare **avant** l'essai,
comme les dilutions — et les fonctions ont quitté le préfixe `dl50` :
`hstat_mere_topique()`, `hstat_mere_concentration()`, `hstat_mere_tube()`,
`hstat_mere_serie()`, `hstat_mere_tube_preleve()`, dans `R/mod_dosage.R`.

Deux boutons y ont d'abord porté le type de test et les niveaux vers l'essai
DL50/CL50 (nom publié, unité, méthode, seuil de rejet, tableau de saisie), par
l'état partagé `values$mereVersDl50`. **Ils ont été retirés à la demande** :
le calcul de la solution mère n'agit pas sur l'essai et ne remplit pas son
tableau de saisie. Les deux modules sont indépendants, et un test le garde —
aucun de ces boutons dans l'interface, aucun `mereVersDl50` écrit, et le code
du module DL50 ne nomme ni ce champ ni `HSTAT_MERE_*`.

## Doses & dilutions : un catalogue d'unités, et un pont ne se devine pas

Demandé à l'écran : « toutes les unités de doses, de concentrations, de volumes,
de masses », en tenant compte des conversions possibles. `HSTAT_UNITES`
(`R/mod_dosage.R`) les déclare **une fois** — unité, catégorie, base, facteur,
groupe — et tout en dérive : les sélecteurs groupés (`hstat_unites_choix()`),
les tables d'avant (`HSTAT_DOSE_UNITES`, `HSTAT_CONC_UNITES`, `HSTAT_VOL_UNITES`,
désormais **dérivées**) et la seule porte de conversion, `hstat_unite_convertir()`.

| Catégorie | Bases | Pont entre bases |
|---|---|---|
| masse, volume | g, L | masse volumique |
| dose à la surface | kg/ha, L/ha | masse volumique |
| concentration | g/L (m/v), g/kg (m/m), mol/L | masse volumique, masse molaire |
| surface | ha | — |

Les doses composées sont **bâties** depuis les tables de masse, de volume et de
surface (le gallon et la livre ne s'écrivent qu'une fois) ; on ne croise que ce
qui figure sur une étiquette ou un protocole — « t/m² » n'existe nulle part.

Quatre décisions, chacune testée :

1. **Un pont ne vaut jamais 1 par défaut.** 400 g/kg ne sont 400 g/L qu'à
   densité 1 : faux de 20 % sur une formulation à 1,2, sans un signe. Sans la
   masse volumique (ou la masse molaire), la conversion rend NA **et nomme la
   grandeur qui manque** (attribut `motif`). La version d'avant additionnait
   des g/kg à des g/L dans le total des dilutions : ce total est désormais NA
   pour le produit concerné, et un avertissement le dit.
2. **« % » reste le pour-cent des étiquettes** (m/v, 10 g/L) et « ppm » celui
   des solutions aqueuses (mg/L) ; leurs versions massiques s'écrivent
   « % m/m » et « ppm m/m ». Deux sens sous un même nom feraient une erreur
   d'un facteur égal à la densité.
3. **La conversion ajoute, elle ne remplace pas** : la dose et le grammage
   convertis sont des lignes posées juste après leur originale, avec le
   facteur pour formule ; les concentrations converties des dilutions, des
   colonnes `_conv` après les leurs. Une conversion impossible garde sa ligne,
   motif à l'appui.
4. **Chaque grandeur se saisit dans son unité et se ramène à celle du
   calcul** : bouillie (volume par surface), superficie, cuve, grammage ; et
   dans « Solution mère », chaque champ du protocole porte son unité — les
   formules et les résultats restent dans les unités du protocole, au chiffre
   près. Le test vérifie que les mêmes grandeurs écrites autrement donnent les
   mêmes chiffres, et que l'aller-retour est exact pour toute paire d'une même
   base.

L'onglet **« Convertisseur d'unités »** rend une valeur dans toutes les unités
de sa grandeur (masses et volumes ensemble pour une quantité de produit), avec
le facteur ou le motif sur chaque ligne. Il lit le même catalogue que les
calculs : une table recopiée ici finirait par les contredire.

Une assertion d'avant a changé : « g/hL » y servait d'unité **inconnue** ; c'est
désormais une vraie unité (400 g/hL = 4 g/L), et le test emploie « g/xx ».

### Le litre s'écrit « l »

Demandé à l'écran, pour toute l'application : ml, µl, g/l, l/ha, mol/l. La
règle tient dans une expression, `.HSTAT_UNITE_L` (`R/mod_dosage.R`) : un « L »
seul ou précédé d'un préfixe d'unité (n, µ, m, c, d, h, k), qui n'est ni dans un
mot ni suivi d'une apostrophe. Elle a été appliquée **aux chaînes des sources
par l'analyseur**, jamais au texte du fichier : `4L`, `10L` sont des entiers R,
et une substitution textuelle les aurait cassés sans que rien ne lève. Les
seules chaînes du litre étaient dans « Doses & dilutions » ; restent en « L »
ce qui n'est pas une unité (L-BFGS-B, des initiales d'auteurs, un motif `\L`).
Le dictionnaire suit, clé française et traduction : la clé **est** la chaîne.

**Les écritures en « L » restent comprises.** `.hstat_unite_cle()` les ramène
à leur clé avant toute recherche : un tableau de dilutions enregistré, un appel
existant ou un fichier collé les portent encore. `M` et `mM` (molaire) ne
bougent pas. Un test balaie les chaînes de l'application et barre le retour du
« L » ; un libellé de conversion porte la **clé** de l'unité, jamais
l'écriture saisie.

### La solution mère précède les filles, et sa concentration y passe

Demandé à l'écran : l'onglet « Solution mère » vient avant « Solutions filles
(dilutions) », et sa boîte « Solutions filles » est **retirée** — la gamme se
prépare dans l'onglet des dilutions, qui sait déjà prélever dans la mère,
compter l'eau, sommer le besoin en mère et traiter plusieurs produits. Deux
gammes en deux endroits, c'est la copie oubliée qui ment. Partis avec elle :
`hstat_mere_serie()`, `hstat_mere_tube_preleve()`, `hstat_mere_tube_quantite()`
et leurs formules.

Le bouton « Utiliser cette solution mère… » reprend la concentration calculée
comme concentration mère, en **mg/ml** : les trois protocoles la rendent dans
cette grandeur (1 µg/µl = 1 mg/ml), sans conversion à deviner. Deux pièges,
tous deux évités par construction :

1. **Le champ cible vit dans un onglet caché**, construit par un `renderUI`
   suspendu tant qu'on ne l'a pas ouvert : une mise à jour envoyée à un champ
   qui n'existe pas se perd. `dilMaUi` est donc rendu même caché.
2. **Changer d'unité reconstruisait les champs**, et la reconstruction relisait
   leur valeur avant que la concentration reprise n'y soit posée. Le drapeau
   « unité molaire » est un `reactiveVal` qui ne change — et ne fait
   reconstruire — que si l'on passe du massique au molaire.

### La mère reprise garde son unité, et le produit n'a plus à être nommé

Demandé à l'écran : la concentration reprise de « Solution mère » arrivait
toujours en mg/ml, et l'ajout aux solutions filles exigeait un nom commercial.
`hstat_mere_conc_unite()` reprend la concentration dans l'unité où elle a été
obtenue : µg/µl pour l'application topique, la saisie elle-même (valeur et
unité) pour le trempage et le vial test — 40 mg/l reste 40 mg/l. Une unité que
la liste des concentrations ignore retombe sur le mg/ml de `c_mere`.

Le nom commercial est **facultatif** : sans lui, `hstat_dilution_nom_defaut()`
nomme la solution d'après ses matières actives (« A + B »), ou « Solution
mère ». Un nom déjà pris reçoit un numéro (« A (2) ») : sans cela, une seconde
solution sans nom **remplacerait** la première, la règle qui regroupe les
lignes d'un même produit.

### Une concentration en masse dit qu'elle porte sur la matière active

Demandé à l'écran : « 0,12 µg m.a./g » doit être reconnu. Les concentrations
dont le numérateur est une masse (m/v et m/m) s'affichent « µg m.a./g »,
« g m.a./l »… (`.hstat_libelles_ma()`), comme le résultat de la solution mère ;
la **clé** reste « µg/g », si bien qu'aucun calcul ni aucune valeur enregistrée
ne change. `.hstat_unite_cle()` lit « µg m.a./g », « µg m.a/µl », « mg ma/L »
comme leur clé : la mention de la matière active n'est pas une autre unité. Le
pour-cent, le ppm et les unités molaires gardent leur libellé.

### Une feuille par produit

Le téléchargement des solutions filles porte **une feuille par produit**
(`hstat_dilution_feuilles()`), puis celle des formules : la gamme d'un produit
se prépare à part. L'écran garde un seul tableau. Les noms de feuille passent
par l'écrivain de classeurs, qui nettoie ce qu'Excel refuse.

### Le seuil de rejet du témoin ne dépasse pas 10 %

Demandé à l'écran pour la DL50/CL50. `HSTAT_DL50_SEUIL_REJET_MAX` (10) : un
seuil saisi plus haut est ramené à 10, un champ vide vaut 10 — sans seuil de
rejet, n'importe quel témoin passerait — et le seuil de correction ne dépasse
pas celui de rejet. Le test pose un témoin à 12,2 % : rejeté sous la règle,
accepté sous un seuil de 20 %. Sur un témoin à 10 % les deux codes rendraient
le même verdict.


### Le message d'un tableau vide ne recouvre plus la note qui suit

Signalé à l'écran, dans « Une mortalité, quelle dose ? » : le motif d'un tableau
DT vide (« Aucune mortalité exploitable… ») et la note placée dessous
s'écrivaient l'un sur l'autre. htmlwidgets pose son message d'erreur **en
position absolue**, à la hauteur du widget masqué — une vingtaine de pixels
pour un tableau vide —, et un message de deux lignes déborde sur ce qui suit.
La règle `.html-widget-output + .htmlwidgets-error` de `hstat-theme.css` le
remet dans le flux (`position: static`, `height: auto`) : il pousse la note au
lieu de la recouvrir. Elle vaut pour les ~110 `validate()` posés dans des
`renderDT` et `renderPlotly` de l'application, pas pour ce seul tableau.

Même lot, demandé à l'écran : dans « Solutions filles (dilutions) », la boîte
« La gamme à préparer » passe en largeur 4 et « Formules employées » en
largeur 3.

### Le texte du modèle se montre ligne par ligne

Demandé à l'écran : afficher ou masquer, sur la figure de la DL50/CL50, le texte
qui porte le khi², la mortalité naturelle, etc. La case générale existait sous
un libellé qui ne nommait que l'équation (« Équation du modèle et ajustement
sous la droite »), si bien qu'on ne savait pas qu'elle portait aussi le khi² ;
elle s'appelle désormais « Afficher le texte du modèle sur le graphique », et
une case par ligne (`gModeleLignes`, `HSTAT_DL50_MODELE_LIGNES`) choisit ce
qui s'écrit : équation, khi² de l'ajustement, mortalité naturelle et méthode.

Toutes les lignes décochées n'écrivent **rien** : c'est une demande, pas
l'absence d'un réglage. Le `%||%` du dépôt traite un vecteur **vide** comme
`NULL` — il aurait fait retomber `character(0)` sur les trois lignes par défaut.
La lecture passe donc par `is.null()`, et le test exige qu'aucune ligne cochée
ne rende aucun texte.

### La synthèse a son onglet, et ses cases portent la couleur du groupe

Demandé à l'écran : les synthèses post-hoc quittent le bas de « Effets
principaux » pour un onglet **« Synthèse »** de « Résultats et
visualisations », entre « Graphiques » et « Rapport ». Elles s'intitulent
« Synthèse : écart-type » et « Synthèse : erreur-type » (la boîte « Résultats
des tests » prend les mêmes titres).

Le tableau prend l'habit des tableaux DT (`table.hstat-synthese`, dans la
feuille de style), et **chaque case d'une modalité prend la couleur de son
groupe**. `hstat_posthoc_synthese()` range le groupe de chaque case à part
(`attr(tab, "groupes")`) : le relire dans « 5.50 ± 0.58 bc » le confondrait
avec un nombre. `hstat_groupes_couleurs()` est la palette **unique** — la
colonne « groups » du tableau DT et la synthèse la lisent toutes deux, sinon un
même groupe aurait deux couleurs d'un onglet à l'autre. Les groupes propres aux
effets simples prennent un second arc-en-ciel, plus pâle, **après** la palette
principale : les y mêler changerait la couleur d'un groupe déjà affiché.

### Les groupes gardent leur couleur dans le classeur Excel

Demandé à l'écran : distinguer les groupes d'un coup d'œil dans les fichiers
téléchargés. `hstat_ecrire_classeur()` colore désormais chaque groupe, avec la
teinte de l'écran (`hstat_groupes_couleurs()`), posée sur du blanc
(`.hstat_couleur_opaque()`) : Excel n'a pas de transparence.

- **Un tableau à colonne de lettres** (`HSTAT_GROUPES_COLONNES` : `groups`,
  `Groupes`) : toute la ligne prend la couleur de son groupe. Une ligne sans
  groupe et l'en-tête restent blancs.
- **Une synthèse** : seules les cases des modalités sont colorées.
  `.hstat_synth_empiler_feuille()` porte la matrice des groupes de la feuille
  empilée (`attr(, "hstat_groupes")`), titres et lignes du test global compris
  (vides).
- **Une palette pour tout le classeur** (`hstat_classeur_couleurs()`) : un
  groupe a la même couleur d'une feuille à l'autre, et les effets principaux,
  écrits en premier, gardent les couleurs de l'écran.
- **Le chi²** monte son propre classeur : la colonne `Groupe` des modalités et
  sa synthèse passent par `hstat_classeur_colorer()`.

**Un CSV ne peut pas porter de couleur** : c'est du texte brut, et un tableur
qui l'ouvre n'y lit aucun style. Les lettres de groupes y restent écrites ;
la couleur demande le classeur Excel.

### Solution mère : le grade technique se nomme

Sous « Matière active technique (pureté en %) », la ligne « Produit à peser »
devient **« Grade technique »** ; une formulation solide garde « Produit à
peser ». La ligne « Matière active pure dans la mère » (C × V) est retirée :
on ne la pèse pas, et elle se lisait comme la quantité à peser. Le protocole
du trempage de disques s'écrit « Protocole IRAC 035 » (puis « IRAC 015, 016
et 035 », voir plus bas).

### La matière active se choisit dans une liste, et la liste s'enrichit

`HSTAT_MATIERES_ACTIVES` (`R/mod_dosage.R`) est la liste fournie par
l'utilisateur — 109 matières actives du coton (liste CSP), **recopiée telle
quelle**, noms communs internationaux, dans son ordre. Elle n'entre pas au
dictionnaire : un nom de matière active est une donnée, pas un libellé.

`hstat_ma_input()` (`R/utils.R`, comme `hstat_format_input()` : un constructeur
à identifiant libre que le test du namespace des modules prendrait pour fautif)
remplace les `textInput` des deux champs « Matière active »
(dose à l'hectare, et chaque ligne des solutions filles) : une liste qui filtre
à la frappe et **accepte un nom absent** (`create`). Trois points, chacun
testé :

1. **`createOnBlur`** : quitter le champ garde ce qui a été tapé ; sinon un nom
   hors liste s'effaçait au premier clic ailleurs.
2. **`delimiter`** n'est plus la virgule : « 2,4-D (amine salt) » serait coupé
   en deux entrées à la création.
3. **Un nom tapé hors liste est proposé dans tous les champs**, et **gardé
   d'une session à l'autre** (`hstat_ma_ajouter()`, un nom par ligne dans
   `tools::R_user_dir("HStat", "data")/matieres_actives_ajoutees.txt`). Un
   doublon de casse n'est pas ajouté : « deltamethrin » à côté de
   « Deltamethrin » est le doublon que la liste existe pour éviter. Une faute
   enregistrée se retire en supprimant sa ligne ;
   `options(hstat.ma.fichier = NA)` coupe l'enregistrement, et sous testthat
   rien n'est jamais écrit dans le dossier réel.

Une valeur posée depuis un autre onglet (reprise du calcul de dose) passe par
`.ma_poser()`, qui l'ajoute aux choix **avant** de la sélectionner : selectize
refuse une valeur qu'il ne connaît pas, et le champ resterait vide.

#### Partout où l'on saisit une matière active

Demandé à l'écran : la liste s'applique **dans toute l'application**. Trois
sites, une seule source (`hstat_ma_catalogue()` : la liste fournie, puis les
ajouts enregistrés) et une seule règle d'ajout (`hstat_ma_retenir()`) :

| Site | Comment |
|---|---|
| Doses & dilutions, champs « Matière active » | `hstat_ma_input()` |
| Fiche d'essai DL50, « Matière active n°1 / n°2 » | `hstat_ma_input()`, à la place du vocabulaire propre de la fiche |
| Tableau éditable des produits saisis | un `<datalist>` posé sur le champ d'édition de DT |

**DT n'a pas de liste déroulante en cellule**, mais son champ d'édition est un
`<input type="text">` ordinaire, et le navigateur sait lui proposer un
`<datalist>`. Le script pose l'attribut `list` à l'instant où DT crée le champ
(`focusin` délégué en jQuery : DT recrée le champ à chaque double-clic), et
seulement sur la colonne `Matiere_active` — son index se lit dans
`HSTAT_DILUTION_COLS`, jamais en dur. Vérifié au navigateur : 109 suggestions
sur la cellule. Un nom tapé dans la cellule rejoint la liste comme les autres.

Les **critères de sélection** des essais DL50 (`selMa1`, `selMa2`) ne prennent
**pas** la liste : ils ne proposent que les matières actives des essais
chargés, et offrir un nom absent du fonds ne peut que rendre zéro essai.

Le protocole du trempage de disques s'écrit désormais « Protocole IRAC 015,
016 et 035 ».

#### Revue 1.45.1 : le fichier des ajouts, et deux listes qui ne se voyaient pas

Trois défauts, trouvés en relisant le lot précédent :

1. **Le fichier des ajouts était inscriptible par tout visiteur.** Sur un
   serveur partagé, `R_user_dir` est commun à toutes les sessions : un client
   modifié y écrivait ce qu'il voulait, sans plafond, retours à la ligne
   compris, et ses noms apparaissaient chez tous les autres. La persistance
   n'a donc lieu **qu'en session interactive** (comme la mise à jour de
   `run_hstat()`), ou sur `options(hstat.ma.fichier = …)` explicite ; le
   fichier est plafonné à `HSTAT_MA_AJOUTS_MAX` (1000) noms, un appel n'en
   retient que `HSTAT_MA_PAR_APPEL` (20), et `.hstat_ma_nettoyer()` retire les
   caractères de contrôle.
2. **Un nom enregistré n'était jamais proposé dans le champ de la dose.** Ce
   champ est construit avec la seule liste fournie, et l'observateur qui y
   pose les ajouts portait `ignoreInit = TRUE`. Il se déclenche désormais aussi
   à l'apparition du champ (`is.null(input$doseMatiere)`). Le test d'avant ne
   lisait que l'état interne et passait sur le défaut ; il lit maintenant le
   message envoyé au navigateur, et une mutation qui remet l'ancien
   déclencheur le fait échouer.
3. **Les deux modules ne se voyaient pas.** Un nom ajouté dans « Doses &
   dilutions » n'apparaissait dans la fiche DL50 qu'au rechargement.
   `hstat_ma_session()` range les ajouts de la session dans
   `session$userData`, que les deux modules partagent.

`hstat_ma_choix()` compose la liste proposée **une fois** : elle était
recomposée en cinq endroits.

### Vial test : la pesée suit la concentration et le volume préparé

Corrigé d'après la fiche de laboratoire de l'utilisateur, après trois
formulations successives (C par flacon, Q × V, C × nombre de flacons). C est
une **concentration** — 40 mg/l, soit 40 µg/ml —, et la pesée suit le volume
préparé — `hstat_mere_tube(C, v, V, P, Vprep)` :

```
Q (mg) = C (mg/l) × V (l) × 100 ÷ P (%)
Concentration de la solution mère = C
Quantité par flacon (µg) = C (mg/l) × v (ml)
Nombre de flacons à traiter = V ÷ v
```

Exemple de la fiche, testé : C = 40 mg/l, P = 97,5 % → 41,0256 mg pour 1 l,
4,10256 mg pour 100 ml. Le champ « Convertir la masse à peser pour un volume
de » donne la pesée pour un autre volume, à la même concentration. La
concentration envoyée aux dilutions est C en mg/ml (0,04 mg/ml).

### Les deux synthèses ont chacune leur onglet

Demandé à l'écran : l'onglet « Synthèse » des comparaisons multiples devient
**deux** onglets, « Synthèse : écart-type » puis « Synthèse : erreur-type »,
entre « Graphiques » et « Rapport », chacun ne portant que sa table. Les
synthèses ne s'affichent plus sous la boîte « Résultats des tests » ; celles
des tests sans post-hoc (t, Wilcoxon, ANOVA, Kruskal-Wallis, norme, apparié)
restent calculées et partent au classeur Excel, une feuille chacune.

### La mortalité du témoin s'alerte dès 10 %

Demandé à l'écran : `HSTAT_DL50_TEMOIN_MAX` passe de 20 % à **10 %**. C'est le
seuil cité dans le message de refus (« bien au-delà des 10 % que la correction
d'Abbott supporte »), dans l'alerte du verdict et dans les causes mesurées
(`.hstat_dl50_causes`) ; il rejoint le plafond du seuil de rejet
(`HSTAT_DL50_SEUIL_REJET_MAX`). Les mentions de 20 % plus haut dans ce fichier
décrivent l'état d'avant. Le test exige qu'un témoin à 15 % soit signalé : à
20 %, il ne l'était pas.

### La masse à peser et la concentration de la mère ne s'arrondissent pas

Demandé à l'écran : « donne les chiffres complets ». La masse à peser (grade
technique, produit, matière active technique) et la concentration de la
solution mère sortaient arrondies — 41,0256 mg, 52,63 mg — alors que c'est la
valeur que l'on recopie sur la fiche de pesée. `hstat_fmt_complet()`
(`R/mod_dosage.R`) les écrit à **quinze chiffres significatifs**, la précision
d'un double : au-delà ne resterait que le bruit binaire (0,1 + 0,2 sort 0,3).
Sans notation scientifique — « 0.00001 » se recopie. Les trois protocoles la
prennent (topique, trempage, vial test), la notification de reprise aussi, et
la concentration envoyée aux dilutions n'est plus arrondie à huit chiffres.
La quantité par flacon et les volumes gardent leur arrondi.

### Doses & dilutions : l'arrondi se demande, il n'est plus posé d'office

Demandé à l'écran : un bouton d'arrondi comme dans les autres modules, et plus
aucun arrondi par défaut. La case « Arrondir les résultats » (`dosArrondir`,
décochée) et son nombre de décimales (`dosDecimales`) vivent au-dessus des
onglets et valent pour les quatre : dose à l'hectare, solution mère, solutions
filles, convertisseur. Décochée, `.fmt()` rend la valeur complète
(`hstat_fmt_complet()`, quinze chiffres significatifs) ; cochée, elle l'arrondit
(`hstat_fmt_nb()`). Le réglage propre aux dilutions (`dilDecimales`, 4 décimales
d'office) a disparu : deux réglages pour un même trait, c'est le second qui
ment. Les facteurs de conversion écrits dans les formules sont eux aussi
complets, et la concentration reprise dans un champ n'est plus arrondie.

## Revue 1.46.1 : toute l'application, quatre angles

Revue de code, de sécurité et de nettoyage menée sur l'ensemble des sources, pas
sur un seul module. Ce qui a été corrigé :

- **Une variable calculée n'écrase plus une colonne du fichier.** L'onglet
  Nettoyage refusait un nom pris pour une variable constante, pas pour une
  variable calculée : « Rendement » remplaçait la mesure d'origine sous une
  notification de succès. Nom et valeur de la variable constante passent par
  `hstat_texte_client()`.
- **Un test qui ne rejette pas ne démontre rien.** `interpret_normality()` et
  `interpret_homogeneity()` écrivaient « La distribution est normale » à
  p ≥ 0,05 ; ils disent « non rejetée », et passent tous par `tr()`/`trf()`.
- **Les exports de « Doses & dilutions » portent des nombres.** Ils recevaient
  le texte de l'écran, séparateur de milliers compris (« 1 234.5 ») : un
  tableur le lisait comme du texte. `.num_export()` rend les colonnes
  numériques, arrondies seulement si l'utilisateur l'a demandé.
- **Une seule sélection de lignes** : `hstat_lignes_selection()` remplace les
  deux copies de Filtrage et Nettoyage, qui avaient dérivé.
- **Code mort retiré** : onze observateurs de l'ancien onglet d'aide à la
  décision (ils forçaient en plus l'évaluation de réactifs coûteux), la boucle
  multivariée équivalente, deux aides de graphique du chi² post-hoc,
  `.safe_book`, `kv_row`, `hstat_pas_debut`, `hstat_rdt_convertir`,
  `hstat_epi_taux_ic`, `hstat_vol_vers_ref` et quatre constantes.
- **Aides partagées** : `.hstat_json_esc()` (deux copies), `.mv_badge()` (trois
  copies), `hstat_borne_client()` pour le risque α de la DL50 et trois nombres
  de facteurs ou de composantes (un champ vidé envoyait NA),
  `hstat_sans_accents()` dans la recherche de mémos (`iconv` rendait « 'e »
  sous macOS et NA sur un UTF-8 invalide), `hstat_ecrire_classeur()` pour
  l'export Excel multivarié (le nettoyage local écrivait « Donn_es » et faisait
  lever deux noms identiques), `hstat_err_fr()` pour neuf messages d'erreur
  bruts.
- **Efficacité** : courbe d'accumulation vectorisée (mêmes tirages, même
  résultat), validation croisée de l'AFD en un seul `lda(CV = TRUE)` au lieu de
  n ajustements, distance de la CAH réutilisée par la silhouette, somme des
  carrés intra de la HCPC sans boucle par individu, décomposition STL et
  raréfaction/accumulation de la diversité sorties du réactif d'habillage.
- **Traduction** : une vingtaine de phrases composées par `sprintf` passent par
  `trf()`, et le verdict de richesse lexicale est écrit en deux phrases
  entières.

Laissé pour un lot à part, parce que chacun touche des valeurs affichées ou
plusieurs modules : une seule échelle de p-values (`hstat_p_txt`), les cinq
catalogues de palettes hors `hstat_scales_palette()`, les deux choisisseurs de
thème multivariés, les blocs d'export d'image faits main (qualitatif,
diagnostics du modèle), `.write_xlsx` du qualitatif, le VIF par `lm` répétés et
le dépôt segment par segment du codage par dictionnaire.

## Les six chantiers laissés par la revue 1.46.1

Chacun remplace plusieurs copies par une seule porte, sans changer ce qu'une
analyse calcule.

| Version | Chantier | Porte unique |
|---|---|---|
| 1.46.2 | VIF par `lm` répétés (quatre copies) | `hstat_vif()` : `diag(solve(cor))`, repli par `lm` si la corrélation est singulière ; même valeurs au chiffre près, `Inf` sur une colonne dupliquée |
| 1.46.2 | `.write_xlsx` du qualitatif | `hstat_ecrire_classeur()`, qui ajuste désormais la largeur des colonnes |
| 1.46.3 | deux choisisseurs de thème multivariés | `viz_get_theme()` connaît `"gg"` et `"hstat"` (`HSTAT_THEMES_MV`) |
| 1.46.3 | exports d'image faits main (diagnostics, QQ-plot, qualitatif) | `hstat_export_plot_ui()` / `hstat_export_plot_handler()` |
| 1.46.4 | cinq catalogues de palettes | `hstat_palettes_choix()`, `hstat_palette_couleurs()`, `hstat_scales_palette()` : une palette Brewer est interpolée au-delà de son plafond au lieu de rendre des séries grises |
| 1.46.5 | trois écritures de p-value et trois échelles de significativité | `hstat_p_txt()` et `hstat_p_niveau()` |

**Une p-value nulle n'existe pas** : `hstat_p_txt()` écrit « < 2.2e-16 » sous
la précision machine, et la notation scientifique sous 1e-4 — quatre décimales
fixes écraseraient « 3e-10 » en « 0.0000 », qui se lit « p nulle ». Les
gabarits de la DL50 passent de `p = %.4f` à `p = %s`, clés du dictionnaire
comprises. Un test barre le retour de `format.pval`, `fmt_p` et
`chi2_interp_p` dans les sources.
Le paquet `writexl` quitte `Suggests`, la liste d'installation et celle de la CI : il ne servait qu'à `.write_xlsx`.

## Les commentaires disent la règle, l'historique vit ici

Demandé à l'écran : les commentaires des sources avaient fini par raconter
chaque correction — mesures, fausses pistes, « j'avais d'abord écrit… » —
jusqu'à 31 % des lignes de `R/utils.R` et 30 % de `R/mod_dl50.R`. En 1.46.6,
chaque bloc de commentaires est ramené à la phrase qui énonce la règle (et à
la première phrase de chaque étape numérotée) : 12 600 lignes de commentaires
deviennent environ 6 200, soit moins de 10 % des sources. Le code n'a pas
changé d'une ligne ; le récit, lui, reste dans ce fichier et dans l'historique
git.

Règle pour la suite : un commentaire dit **pourquoi** le code est ainsi, en
une ou deux lignes ; le récit de la découverte va dans `CLAUDE.md`.

## Statistiques de diffusion : anonymes, consenties, une fois par jour

Demandé : suivre la diffusion mondiale de HStat sans donnée personnelle.
`run_hstat()` envoie, **après accord**, un signal de lancement à GoatCounter
(`HSTAT_STATS_SITE`, `https://hstat.goatcounter.com`, réglable par
`options(hstat.statistiques.site = …)`) : `/lancement/<version>/<système>`,
l'agent portant la version de R. Le pays est déduit par GoatCounter, qui ne
stocke pas l'adresse IP ; ni identifiant, ni nom de fichier, ni donnée, ni
résultat ne part.

Quatre décisions, chacune testée :

1. **Rien sans accord.** La politique du CRAN interdit d'envoyer des données
   sans consentement : la question se pose une fois, en session interactive,
   comme celle du navigateur. Hors session interactive (serveur déployé),
   rien ne part. Une question annulée ne vaut ni oui ni non.
2. **L'option l'emporte** : `options(hstat.statistiques = FALSE)` coupe tout,
   quelle que soit la réponse mémorisée ; `run_hstat(statistiques = …)`
   change la réponse.
3. **Une fois par jour et par machine** : relancer dix fois ne fait pas dix
   installations.
4. **Le lancement n'attend jamais** : l'envoi part en tâche de fond (`curl`
   multi relancé par `later`), et tout échec est muet. Sous testthat, rien ne
   part.

Ce qui ne peut pas se faire depuis le code : créer le compte GoatCounter au
code `hstat`. Tant qu'il n'existe pas, les signaux sont simplement perdus.

### Puis : automatique, sans question (1.49.0)

Demandé à l'écran : plus de question au lancement. Le signal part d'office, au
plus une fois par jour ; au premier lancement une **note** (pas une question)
dit ce qui part et comment l'arrêter, puis le choix « oui » est mémorisé pour
qu'elle ne revienne pas. Ce qui reste un refus l'emporte toujours : une réponse
« non » déjà mémorisée, `run_hstat(statistiques = FALSE)` et
`options(hstat.statistiques = FALSE)`. Rien ne part sous testthat, sous
`R CMD check` (`_R_CHECK_PACKAGE_NAME_`) ni en intégration continue (`CI`).

Le compte s'appelle `hstatistique` : `HSTAT_STATS_SITE` vaut
`https://hstatistique.goatcounter.com`. Le README porte un pixel de comptage
(`/count?p=/github`) : GitHub ne laisse aucun script s'exécuter dans un README,
une image est le seul compteur possible. GitHub sert les images par son
mandataire, qui les met en cache : ce pixel compte des affichages approximatifs,
pas des visiteurs.

### Trois compteurs, dont celui des téléchargements (1.50.0)

Signalé à l'écran : le tableau de bord GoatCounter restait sur « No data
received », et la demande était de suivre les **téléchargements**. Trois
chemins se lisent désormais dans le tableau de bord :

| Chemin | Quand | Ce qu'il compte |
|---|---|---|
| `/installation/<version>/<système>` | une fois par machine et par version | les téléchargements : première installation ou mise à jour |
| `/lancement/<version>/<système>` | une fois par jour et par machine | l'usage |
| `/application/<version>` | à chaque ouverture de la page | les ouvertures, comptées par le navigateur |

Le troisième est le script GoatCounter lui-même (`hstat_stats_script()`,
`R/utils.R`, posé dans `UX.R`) : il part du navigateur, que le service ne
prend pas pour un robot. `allow_local` est nécessaire — `count.js` ignore
d'office une page servie depuis la machine, le cas ordinaire de HStat. Un
refus (option ou choix mémorisé) retire le script de la page.

Les signaux envoyés par R portent un agent de la forme d'un navigateur
(`Mozilla/5.0 (…) HStat/<version>`) : GoatCounter écarte en silence les agents
qu'il prend pour des robots. Non vérifié d'ici — le conteneur ne joint pas
goatcounter.com.

Un téléchargement depuis GitHub ne se compte pas autrement :
`install_github()` n'exécute aucun code du paquet, et GitHub ne publie que les
clones des quatorze derniers jours (Insights → Traffic).

## Accessibilité : mesurée par axe-core, corrigée au point commun

Demandé : optimiser l'accessibilité et l'ergonomie de toute l'application.
L'audit passe **axe-core 4.10** sur les vingt-deux onglets de la page rendue.

| | avant | après |
|---|---|---|
| contrastes insuffisants | 383 | 22 |
| icônes avec `aria-label` interdit | 188 | 0 |
| champs sans étiquette (selectize, couleur, curseur) | 113 | 2 |
| sauts de niveau de titre | 17 | 9 |
| zone défilante inaccessible au clavier | 1 | 0 |

Le reste est une traîne de couleurs écrites à la main dans un seul module
chacune ; les deux défauts de la barre latérale qui subsistent viennent de
shinydashboard lui-même (le `div` qu'il range dans la liste du menu).

**Une correction posée module par module oublie le module suivant.** D'où trois
points communs :

1. **`www/hstat-a11y.js`**, appliqué au DOM rendu et à tout ce que Shiny ajoute
   ensuite (`MutationObserver`) : icônes décoratives cachées aux lecteurs
   d'écran (`role="presentation"` interdit `aria-label`), nom accessible pour
   un bouton qui n'a qu'une icône, champs selectize reliés à leur étiquette
   (le `<select>` d'origine est caché, le champ visible est neuf), `tabindex`
   sur une sortie de texte qui défile, état des boutons de repli de boîte,
   `aria-current` sur l'entrée active du menu. Il ajoute un **lien
   d'évitement** (premier arrêt de la touche Tab), un bouton **« Retour en
   haut »** sur les pages longues, et remonte en haut à chaque changement
   d'onglet — sinon le nouvel onglet s'ouvrait à la hauteur où l'on lisait
   l'ancien.
2. **La feuille de style** : en-têtes de boîte, encadrés, bandeau, bouton
   « Réinitialiser » et curseurs à 4,5:1 sous texte blanc ; `--ink3` (texte
   discret) passe à `#5f6b7a` ; le focus clavier est toujours visible (il était
   effacé, `outline: none`, sur les titres de section) ; le mouvement est
   réduit si le système le demande. Les gris `#7f8c8d` et `#8a93a3` écrits en
   ligne dans les modules sont remplacés partout, **clés du dictionnaire
   comprises** : une clé est le HTML de l'élément, la changer d'un côté seul
   casserait la traduction.
3. **`hstat_couleur_lisible()`** (`R/utils.R`) assombrit une couleur, teinte
   gardée, jusqu'à 4,5:1 sur son fond ; `.hstat_opt_section()` l'applique au
   titre de chaque carte d'options, devenu un `h4` (il suivait un `h3` en
   sautant deux niveaux).

Le rôle de bouton des titres de section du menu passe sur un `<span>`
intérieur : un `<li>` de liste ne peut porter que `listitem`.

## ACP : une modalité trop petite n'emporte plus les ellipses des autres

Signalé à l'écran, figure à l'appui : ellipses demandées, groupes sur une
variable qualitative à plusieurs individus par modalité — et la figure
ressortait colorée par **contribution**, sans un groupe ni une ellipse.

La garde `hstat_ellipse_ok()` rend `ok = FALSE` dès qu'**une** modalité compte
moins de trois individus (ou des points alignés). L'ACP la lisait comme
« aucun groupe exploitable » et abandonnait **tout** le regroupement : un seul
site isolé suffisait à perdre les ellipses de tous les autres. Le cas est
courant — un fichier d'enquête porte toujours une localité moins représentée.
Les analyses multivariées du catalogue (`mv_add_ind_ellipses`) faisaient déjà
la part des choses ; l'ACP historique non.

Les individus restent désormais colorés par groupe, et chaque groupe
exploitable reçoit son ellipse ; les autres sont nommés dans la notification.
Les ellipses ne viennent plus de factoextra — `addEllipses = TRUE` lève sur un
groupe dégénéré et emportait la couche entière — mais de
`hstat_ellipses_confiance()` (`R/utils.R`), qui trace la même ellipse de
confiance de la moyenne (centre + √χ²₂(niveau) · chol(Σ/n)), groupe par groupe.
Le test la confronte à `ggpubr::stat_conf_ellipse`, la fonction qu'appelle
factoextra : même étendue à 10⁻³ près. La légende porte le nom de la variable
au lieu de « Groups ».

Vérifié sur `iris`, puis sur `iris` dont une espèce ne garde que deux
individus : avant, aucune ellipse ; après, deux ellipses et trois couleurs.

Le test qui garde ce correctif calcule ses coordonnées par `stats::prcomp()`,
pas par FactoMineR : `R CMD check` ne l'installe pas, et la garde comme les
ellipses ne dépendent que des coordonnées. Un test qui exige un paquet sans
`skip_if_not_installed()` fait échouer le check sur l'environnement.

### L'ellipse de dispersion s'étend aux individus (1.51.0)

Demandé à l'écran : que les ellipses de l'ACP couvrent les individus du
groupe, comme `fviz_pca_ind(..., ellipse.type = "norm")`. L'ellipse tracée
jusque-là était celle de la **moyenne** : elle dit où se trouve le centre du
groupe et rétrécit quand l'effectif monte, si bien qu'elle ne couvre presque
aucun individu. `HSTAT_ELLIPSE_TYPES` déclare les deux, et
`hstat_ellipses_confiance(type =)` trace l'une ou l'autre :

| Type | Covariance | Rayon |
|---|---|---|
| `dispersion` (défaut de l'interface) | Σ | √(2 · F(niveau ; 2, n − 1)) — `stat_ellipse(type = "norm")` |
| `confiance` | Σ / n | √χ²₂(niveau) |

Le niveau se règle (0,5 à 0,99, borné côté serveur). Le test confronte la
dispersion à `ggplot2::stat_ellipse` et exige qu'elle soit plus large que
celle de la moyenne.

### ACM, AFDM, AFM : les mêmes ellipses, biplot compris (1.52.0)

Demandé à l'écran : appliquer l'ellipse de dispersion aux autres analyses
multivariées, biplots compris. Les trois analyses factorielles du catalogue
passent par `mv_ellipse_couche()` (`app_server.R`), qui lit
`hstat_ellipse_ok()` puis `hstat_ellipses_confiance()` — la porte de l'ACP. Le
type (`<préfixe>_ellipsetype`, dispersion par défaut) et le niveau valent pour
les deux sources d'ellipses : les individus colorés par groupe, et la case
« Entourer les individus ».

Quatre défauts trouvés en construisant les figures, aucun ne levait :

1. **Colorer les individus par groupe ne marchait sur aucune des trois.**
   Sous factoextra 1.0.7, un facteur dans `col.ind` lève « the condition has
   length > 1 » sur `fviz_famd_ind` et `fviz_mfa_ind`, et heurte le dégradé de
   `gradient.cols` sur l'ACM (« Discrete value supplied to a continuous
   scale »). L'erreur était avalée et la figure retombait sur le nuage nu. Le
   groupe passe par `habillage`.
2. **Le biplot n'avait pas d'ellipse** : `addEllipses` n'était posé que sur le
   tracé des individus.
3. **La case d'ellipses de l'AFM ne faisait rien** : `mv_add_ind_ellipses()`
   n'y était pas appelée.
4. **L'ellipse de la case suivait toujours les axes 1-2**, quel que soit le
   plan affiché.

Une ellipse par une variable **autre** que celle qui colore les individus ne
mappe pas la couleur : l'échelle du graphique peut être continue (contribution,
cos²), et un facteur la ferait lever. Chaque ellipse porte sa couleur et son
nom. La même variable que le groupe coloré n'est pas tracée deux fois.

PLS-DA et AFD traçaient déjà une ellipse de dispersion (`stat_ellipse`) ; les
partitions (k-means, HCPC) gardent leur enveloppe convexe.

Trois points relevés en revue, chacun testé. **Une première valeur « none »**
vaut « pas de groupe » pour factoextra (`habillage[1] != "none"`) : tous les
individus sortaient d'une seule couleur. `hstat_habillage()` (`R/utils.R`)
renomme la modalité « none  » ; l'ACP passe par elle aussi. **La légende porte
le nom de la variable**, pas « Groups ». **L'ellipse de la case ne relance pas
`ggplot_build`** pour recentrer : elle porte son propre `expand_limits`
symétrique, tiré de ses contours. L'ellipse d'ensemble et celles d'une autre
variable gardent la palette par défaut de ggplot2, pas celle choisie pour les
individus.

## Les commentaires : la règle, sans l'historique

Demandé à l'écran (1.48.3) : retirer les commentaires en trop et tout
commentaire d'historique. Appliqué à toutes les sources de l'application —
`R/`, `inst/app/`, `app.R`, les scripts et la feuille de style de `www/` ;
la suite de tests garde les siens, qui disent ce qu'elle garde.

- Les séparateurs (`# ====`, `/* ---- */`) sont retirés, une bannière garde
  son titre sur une ligne.
- Un bloc garde sa première phrase (deux lignes au plus) et la première phrase
  de chaque point d'une liste numérotée.
- Une phrase d'historique (« signalé à l'écran », « demandé », « d'avant »,
  « désormais », « était », « vivait ici », « mesuré au navigateur »…) part ;
  un bloc qui n'en portait pas d'autre disparaît.
- Les commentaires roxygen (`#'`) ne sont pas touchés.

Environ 6 500 lignes de commentaires R deviennent 4 800, et 450 lignes de
commentaires JavaScript et CSS sont retirées. La vérification porte sur le
code, pas sur la relecture : pour chacun des 29 fichiers R, la suite des jetons
hors commentaires et le texte de chaque chaîne sont identiques à ceux d'avant,
et les scripts de `www/` sont identiques une fois leurs commentaires ôtés.

Règle pour la suite : le récit d'une correction va ici, jamais dans le code.

Deux reprises en 1.48.4. Treize fichiers gardaient des bannières à tirets
(`# ---- Titre`, `# ── 2. log(x+1) ──`) : elles se réduisent à `# Titre`. Et la
coupe à la « première phrase » s'était arrêtée sur le point d'un numéro ou d'une
abréviation : dix-sept titres réduits à `# 1.` ont retrouvé leur intitulé, et sept
légendes de paramètres (`# prob.`, `# C.`, `# D : dose cible (µg/g) ; x.`) leur
texte entier. Une légende de paramètres n'est pas une phrase de récit : elle se
garde entière. Vérifié de même : jetons et chaînes identiques à la version d'avant.

## Sélection génétique : une analyse, toutes les méthodes du sélectionneur

Demandé à l'écran : un module de sélection des variétés et des races qui couvre
le matériel (variétés, lignées, parents, croisements, hybrides, espèces ou
races), le dispositif (localités × années × répétitions), tous les caractères
et les variables environnementales, et qui dise **à la fin** ce qui améliore le
caractère recherché et ce qui le déprécie. `R/mod_genetique.R` (19ᵉ module) ;
le calcul vit dans des fonctions de premier niveau (`hstat_gen_*`), testables,
et le serveur ne fait que lire, afficher et exporter.

| Famille | Fonction | Référence |
|---|---|---|
| composantes de variance, H², CVg/CVe, précision sélective, gain génétique | `hstat_gen_anova()` | Johnson et al. (1955), Resende & Duarte (2007) |
| diallèle : AGC, ASC, réciproques, σ²A, σ²D, ratio de Baker, hétérosis | `hstat_gen_griffing()` | Griffing (1956), méthodes 1 à 4 ; Baker (1978) |
| classement multicritère des croisements | `hstat_gen_classement_croisements()` | ASC standardisées, signe selon le sens |
| AMMI, ASV, YSI, WAAS | `hstat_gen_ammi()` | Gollob (1968), Purchase (2000), Olivoto (2019) |
| GGE biplot : qui gagne où, moyenne × stabilité, environnements | `hstat_gen_gge()` | Yan et al. (2000) |
| stabilité : b et S²d, Wricke, Shukla, Lin-Binns | `hstat_gen_stabilite()` | Finlay & Wilkinson, Eberhart & Russell |
| MGIDI, MTSI, GYT biplot | `hstat_gen_mgidi()`, `_mtsi()`, `_gyt()` | Olivoto & Nardino (2021), Yan & Frégeau-Reid (2018) |
| covariables, régression factorielle | `hstat_gen_covariables()`, `_regression_factorielle()` | Denis (1988) |
| corrélations génotypiques, pistes | `hstat_gen_correlations()`, `_pistes()` | Dewey & Lu (1959) |
| synthèse des facteurs, consensus des classements | `hstat_gen_synthese_facteurs()`, `_consensus()` | — |

Décisions, chacune testée :

1. **Le génotype se teste contre l'interaction G × E**, pas contre l'erreur,
   dans l'analyse combinée : c'est le modèle à génotypes aléatoires, et l'erreur
   seule rendrait des génotypes « significatifs » qui ne le sont que dans un
   environnement.
2. **Griffing par moindres carrés, AGC de somme nulle**, retrouvé au chiffre
   près contre les formules publiées des méthodes 2 et 4 (AGC et somme des
   carrés). Une variance négative est ramenée à zéro **et dite**.
3. **Le sens d'amélioration est un réglage par caractère** (`genMinimiser`),
   proposé d'après le nom de la colonne : un rendement s'augmente, une durée de
   cycle ou des dégâts se diminuent. Tout en dépend — ASV et YSI, gagnant GGE,
   rééchelle 0-100 du MGIDI (`.hstat_gen_reechelle`), GYT (un caractère à
   diminuer entre en rendement / caractère), effet favorable ou défavorable.
4. **Une covariable se juge au niveau où elle varie.** Constante dans chaque
   environnement (pluie, sol), elle se teste sur les environnements : la tester
   sur les parcelles compterait plusieurs fois le même environnement. Variable
   d'une parcelle à l'autre (pression des ravageurs, pratique), elle se teste
   sur les parcelles, à génotype et environnement fixés.
5. **AMMI, GGE et la stabilité refusent un tableau incomplet** et nomment la
   première case vide : imputer une case changerait l'interaction qu'on mesure.
6. **Le génotype recommandé est un consensus** : sept classements (valeur
   génétique, MGIDI, MTSI, YSI, GGE, GYT, Lin-Binns) et les génotypes retenus par
   au moins la moitié.
7. **Une classe se lit en phrase entière** (« Moyenne (H² de 0,3 à 0,6) »,
   « AGC faible × AGC élevée ») : « moyenne » ou « faible » seuls n'entrent pas
   au dictionnaire.
8. **Une figure indisponible dit pourquoi** (`hstat_gen_pas_dispo()`, classe
   `hstat_gen_absent`) au lieu d'un cadre vide ; les dix-neuf figures passent
   `ggplot_build` sous `testServer()`.

### Comparaisons de génotypes, synthèse en graphique, lecture des métriques

Trois demandes à l'écran, faites ensemble.

**Les moyennes de génotypes se comparent, et leurs groupes se colorent.**
`hstat_gen_comparaisons()` : Tukey (défaut), Bonferroni ou LSD de Fisher, avec le
carré moyen qui a testé l'effet génotype (G × E dans l'analyse combinée) — la
variance d'une moyenne de génotype que porte `n_par_moyenne`. Les lettres sont
posées sur les génotypes rangés selon le **sens d'amélioration** : le meilleur
porte « a », qu'il soit le plus grand rendement ou la floraison la plus précoce.
Le test retrouve `TukeyHSD()` au chiffre près. Le résultat sort au format des
résultats post-hoc (`bloc`), si bien que `hstat_posthoc_synthese()`, la
coloration et l'export du classeur s'appliquent sans une ligne de plus.

**Une synthèse se présente en tableau ou en graphique.**
`hstat_synthese_figure()` (`R/utils.R`) dessine la même table qu'à l'écran,
chaque case de modalité colorée par son groupe (la couleur opaque du classeur),
les lignes du test global en gris, plusieurs tables en facettes. Elle sert aux
deux synthèses post-hoc (`mod_tests`) et à celle des génotypes ; le bloc
d'export ne propose pas de thème (`theme = FALSE`) : un thème n'y changerait que
le fond d'un tableau dessiné. La hauteur suit le nombre de lignes.

**Chaque métrique porte ses seuils et sa signification génétique.**
`HSTAT_GEN_METRIQUES` déclare, une fois, les bornes, la classe, ce que la classe
dit au sélectionneur et la référence : H², CVg, CVe, CVg/CVe, précision
sélective, gain génétique, ratio de Baker, degré de dominance, b et S²d.
`hstat_gen_interpretation()` lit les valeurs de l'essai, `hstat_gen_grille_metriques()`
rend la grille complète ; les deux partent au classeur. Le test vérifie chaque
seuil des deux côtés de sa frontière.

**Les réglages du graphique couvrent ceux de Visualisation** : tailles du
sous-titre, des titres d'axes et des graduations, position du titre, épaisseur
des traits, opacité, masquage des grilles, couleurs de chaque élément (génotypes,
environnements, favorable, défavorable, sélection, non significatif), valeurs
portées et leurs décimales, plus le kit complet des neuf familles. Une couleur
qui n'est pas un code hexadécimal retombe sur le défaut. « Masquer la grille »
retire ce que le thème pose ; ne rien cocher laisse le thème décider, sinon le
choix d'un thème sans grille serait contredit.

### Revue 1.57.0 : dix défauts du module génétique

Revue de code menée sur le lot 1.55.0–1.56.0. Chaque défaut est gardé par un test.

- **Un caractère nommé comme une colonne interne** (`G`, `E`, `R`, `Type`, `P1`,
  `P2`) écrasait les génotypes, les environnements ou les répétitions : tous les
  résultats sortaient plausibles et faux. Il est renommé « R (caractère) », la
  note le dit, et `pr$noms` relie le nom choisi au nom interne — le caractère
  principal et les caractères à diminuer passent par elle.
- **Un génotype sans mesure pour un caractère faisait tomber le MGIDI**, donc la
  session : l'indice était calculé sur les génotypes complets et le tableau bâti
  sur tous. `.hstat_gen_ideotype()` rend les génotypes retenus, et ceux qu'il
  écarte sont nommés.
- **Plus de quinze caractères faisaient tomber la synthèse** : les corrélations
  ne portent que sur les quinze premiers, et la synthèse les indexait par tous.
- **Une covariable qualitative constante par environnement** se testait sur les
  parcelles, chaque environnement compté autant de fois qu'il en porte. Elle se
  teste désormais sur les moyennes des environnements, comme la numérique.
- **Le ratio de Baker avait deux lectures** (0,5/0,75 dans la note du diallèle,
  0,4/0,7 dans la grille). La note lit la grille, `HSTAT_GEN_METRIQUES$baker`.
- **Un effet non testable était dit « Non significatif »** (diallèle sans
  répétition), et l'AMMI annonçait « 1 axe significatif » sans aucun test. Ils
  rendent « Non calculable », et la note de l'AMMI dit pourquoi le premier axe
  est retenu.
- **Le diallèle ignorait le seuil α choisi** : il comparait à 0,05.
- **Une ligne à un seul parent** était prise pour l'autofécondation de ce
  parent, quel que soit le génotype. Elle n'est un parent que si elle porte son
  nom ; sinon, c'est un croisement incomplet, écarté et nommé.
- **Un caractère principal constant faisait lever l'analyse des pistes**
  (`if (NA)`) : la corrélation est refusée et nommée.
- **Sans répétition, l'ANOVA de l'AMMI comptait l'interaction deux fois** : la
  ligne « Erreur » de `y ~ E + G` *est* l'interaction, déjà décomposée par les
  axes. Elle est retirée, et le test exige que les SC somment à la totale.

Enfin, chaque analyse d'un caractère est gardée **à l'itération** : une erreur
imprévue devient un refus nommé pour ce caractère seul, et ne fait plus
disparaître les résultats des autres. Une garde extérieure reste autour de la
synthèse, qui croise les caractères : elle se dit en notification au lieu de
fermer la session.

Écarté, et pourquoi : stocker les caractères sous un préfixe (`.car_<nom>`,
comme `.cov_` pour les covariables) éviterait le renommage visible ; il
toucherait chaque lecture `d[[trait]]` du module, pour un cas — une colonne
mesurée nommée `R`, `G` ou `P1` — que le renommage annoncé couvre déjà.

### Les figures génétiques ont un rendu de publication

Demandé à l'écran : « les graphiques doivent être beaux ». Le réglage « Rendu
des figures » (`genStyle`, `HSTAT_GEN_STYLES`) vaut « moderne » par défaut :
`.hstat_gen_habillage()` se pose **entre** le thème choisi et les réglages de
l'utilisateur, si bien que tout ce qu'on règle ensuite l'emporte. Il donne un
fond blanc, une grille principale légère sans grille secondaire, des axes tracés
et un titre calé sur la figure entière. « Classique » rend le thème seul.

Figure par figure :

- **Points cerclés de blanc** (forme 21, triangles 24) dans les biplots et
  l'AMMI1 : la couleur passe en `fill`, et un point se détache de ceux qu'il
  chevauche.
- **Les cartes** (ASC, sensibilités, corrélations) n'ont ni trait d'axe ni
  grille sous leurs tuiles, et leur texte passe au blanc sur une case foncée.
  Elles le déclarent elles-mêmes (`.hstat_gen_tuiles()`) : le serveur garde le
  thème propre à la figure (`propre <- p$theme`) et le repose **après** le
  thème complet choisi, qui l'aurait effacé — les graduations inclinées des
  corrélations se perdaient ainsi.
- **Les corrélations ne montrent que le triangle inférieur** : la matrice est
  symétrique et sa diagonale vaut 1. Une estimation au-delà de 1 garde son
  chiffre, mais sa couleur sature (`oob = squish`) au lieu de tomber en gris.
- **Les sensibilités se colorent relativement à leur covariable** : chacune a
  son unité, et une pluviométrie en mm écraserait une température en °C. Le
  chiffre écrit reste la pente.
- **L'héritabilité garde ses couleurs de classe** (défavorable, ocre,
  favorable). Elle quitte donc `HSTAT_GEN_GRAPHIQUES_PALETTE` : la palette
  choisie aurait remplacé un code par une décoration.
- **Un sous-titre long revient à la ligne** (`.hstat_gen_coupe()`) au lieu de
  sortir du cadre.

### Un caractère constant ne décompose rien (1.57.1)

Trouvé en produisant un jeu d'essai « pièges » pour le module : un caractère
constant (ou sans interaction G × E) passait l'AMMI avec des parts d'axes en
0/0. L'ASV et le WAAS sortaient `NaN`, le MTSI tombait sur « NA/NaN/Inf in
foreign function call » et emportait toute la synthèse, et le GGE levait
`if (NA)`. L'AMMI refuse désormais un caractère constant ou sans interaction,
le GGE un tableau où les génotypes ne diffèrent nulle part, la régression
factorielle rend `NULL`, et le MTSI écarte une colonne non numérique au lieu de
tomber. Chaque refus est nommé ; le test les vérifie tous.

### Un angle laissé à 0 n'efface pas l'inclinaison d'une figure (1.57.2)

Trouvé en produisant les résultats des jeux d'essai : sur la carte des
corrélations, les noms des caractères se chevauchaient. La figure pose ses
graduations à 45°, mais le kit de mise en forme, posé après elle, rend l'angle
de son curseur — 0 par défaut — et l'effaçait. Un angle laissé à 0 garde
désormais l'inclinaison propre à la figure ; un angle choisi l'emporte. Les
moyennes par environnement s'inclinent d'elles-mêmes quand les noms
d'environnement sont longs. L'étiquette penchée prend `vjust = 1` (1.57.3) :
le kit centre une étiquette droite (`vjust = 0.5`), et penchée ainsi elle
mordait sur le titre de l'axe.

La synthèse en graphique (`hstat_synthese_figure()`) part de `theme_void()`,
dont le fond est transparent : exportée en PNG, elle s'ouvrait sur un fond noir
dans certaines visionneuses, son titre noir invisible. Le fond est blanc.

### Héritabilité au sens strict, et des figures au rendu de l'analyse multivariée (1.58.0)

Demandé à l'écran.

**L'héritabilité au sens strict h² = σ²A / σ²P** demande la variance additive,
que seul le diallèle estime (σ²A = 4σ²agc / (1 + F)). `hstat_gen_griffing()`
la rend (`h2_strict`, `h2_large`, même base parcelle) ; `hstat_gen_composantes_h2()`
la range dans les composantes, juste après H², pour le caractère qui a un
diallèle — `NA` ailleurs, jamais une valeur devinée. Elle a sa grille
(`HSTAT_GEN_METRIQUES$h2_strict`, Robinson et al. 1949) et sa signification
génétique propre : la part qui se transmet des parents aux descendants. La
figure de l'héritabilité porte alors H² et h² côte à côte ; sans diallèle,
elle garde H² et ses couleurs de classe, et dit ce qui manque pour h².

**Les biplots prennent l'allure de ceux de l'analyse multivariée** : axes en
tirets, noms des environnements en gras, et, quand le type de matériel est
renseigné, une couleur par type avec son enveloppe convexe (réglage
« Entourer chaque type de matériel »). Une enveloppe et non une ellipse : sur
trois ou quatre génotypes par type, l'ellipse de dispersion à 95 % (F(2, 2)
≈ 19) couvrait tout le plan et écrasait les points — mesuré avant d'être
écarté.

**Les barres sont cerclées de noir**, et la barre d'erreur des AGC ne garde
que sa **moitié extérieure** : de l'extrémité de la barre en s'éloignant de
zéro, vers le haut pour une barre positive, vers le bas pour une négative.

### Le Wilcoxon au-delà du plafond se vérifie par un compte (1.58.1)

Le test « le Wilcoxon à un échantillon renonce à son intervalle » chronométrait
l'appel et exigeait moins d'une seconde. Le « R CMD check » de la CI l'a fait
échouer à 1,26 s, sur un code inchangé : la règle déjà écrite pour le DLNM —
un test de performance mesure un compte, jamais une durée — n'y était pas
appliquée. Il compte désormais, par `trace()` sur `wilcox.test.default`, les
appels qui demandent l'intervalle : zéro au-delà du plafond, au moins un en
deçà, sans quoi le traceur pourrait ne rien voir et passer quand même.

### La figure de l'héritabilité : l'une, l'autre ou les deux (1.59.0)

Demandé à l'écran. « Héritabilité affichée » (`genHeritAffiche`,
`HSTAT_GEN_HERITABILITES`) n'apparaît que sous cette figure : les deux côte à
côte (défaut), H² seule ou h² seule. Une héritabilité seule prend les couleurs
de ses classes, dans l'ordre faible, moyenne, élevée (`breaks`, sans quoi la
légende les range par ordre alphabétique : « Élevée » avant « Faible »). h²
seule sans diallèle n'est pas un cadre vide : la figure dit qu'il faut les
colonnes Parent 1 et Parent 2.

Le balayage des accents (« une colonne créée et une colonne lue portent le même
nom ») a signalé en CI le titre d'axe « h² » contre le symbole local `h2` (le
vecteur des H² passé au MGIDI) : c'est un libellé, pas une lecture de colonne.
Il rejoint les couples connus, motif écrit dans le test (1.59.1).

### Un effet direct négligeable se classe par la corrélation (1.60.0)

Demandé à l'écran : `Degats_chenilles` sortait « Favorable » au rendement avec
un effet direct de 0,055 dans l'analyse des pistes, alors que sa corrélation
avec le rendement vaut −0,97. Un effet direct sous
`HSTAT_GEN_PISTE_DIRECT_NEGLIGEABLE` (0,1) ne dit pas le sens : c'est un
artefact de colinéarité, l'effet passe par les autres caractères. Le sens et
l'intensité se lisent alors sur la corrélation, si elle atteint
`HSTAT_GEN_PISTE_CORRELATION_FORTE` (0,3), et la lecture dit « effet surtout
indirect ». Un effet direct net garde son sens. Le test vérifie aussi le sens
inversé d'un caractère à diminuer.

#### Revue 1.60.1 : pas de saut au seuil, et une intensité qui dit ce qu'elle mesure

Trois points de la revue de code, chacun testé.

1. **Une colinéarité ne s'arrête pas à 0,1.** Avec un effet direct de 0,12 et
   r = −0,97, le classement repassait « Favorable » juste au-dessus du seuil.
   Un effet direct de **signe contraire** à une corrélation forte suit la
   corrélation, et la lecture le dit (« de sens contraire à la corrélation
   (colinéarité) »). Contredit par une corrélation faible, il garde son sens.
   La règle vit dans `.hstat_gen_piste_sens()`.
2. **`Intensite_mesure` nomme la grandeur de `Intensite`** : effet standardisé
   de la covariable, effet direct, corrélation, ou AGC. Dans un même sens, une
   ligne lue sur la corrélation vient **après** les effets directs : −0,97 ne
   se range pas devant un effet direct de 0,6 qui n'est pas la même grandeur.
3. **Les deux seuils se testent des deux côtés** (0,099 / 0,101 et
   0,29 / 0,31) ; quatre mutations — chaque seuil déplacé, la règle du signe
   contraire retirée, l'ordre perdu — échouent toutes.

### Le README perd deux sections (1.60.2)

Demandé à l'écran : « Six things worth knowing » et « Errors you can act on »
sont retirées du README, et la ligne « Genetic selection » du tableau « What
you can do » passe juste sous « Explore » (les analyses multivariées). Leur
contenu reste documenté ici même ; aucun test ni lien ne pointait vers elles.

### Le README liste les paquets R (1.60.3)

Demandé à l'écran. La section « R packages » (sous « Install and run ») nomme
les `Imports` (requis) puis les `Suggests` (optionnels), rangés par usage.
C'est une copie de `DESCRIPTION`, donc un test la garde dans les deux sens :
un paquet ajouté à `DESCRIPTION` sans être listé, ou listé sans y figurer, le
fait échouer, ainsi qu'un paquet requis rangé parmi les optionnels. Vérifié
par deux mutations (un paquet retiré, un paquet inventé).

### « Sélection génétique » vient sous « Analyses multivariées » (1.60.4)

Demandé à l'écran. Dans le menu, l'entrée passe de la fin de la section
« 3. Analyses statistiques » (après DL50 / CL50) à la ligne qui suit les
analyses multivariées, dont elle reprend les biplots. Le test du menu rendu
l'exige (entre `multivariate` et `qualitative`) ; vérifié comme échouant sur
l'ancienne place.

#### Le test du menu garde la place, pas seulement l'ordre (1.60.5)

Relu après coup. L'assertion de 1.60.4 ne demandait que l'ordre relatif
multivarié < génétique < qualitatif : une entrée glissée entre les deux
premières, ou les trois déplacées ensemble dans une autre section, passaient.
Le test relève désormais la liste des entrées du menu rendu et exige que
`genetique` soit **l'entrée qui suit** `multivariate`, et que les deux restent
entre les titres des sections 3 et 4. Les deux mutations échouent. Le titre
du test nomme aussi la sélection génétique, qu'il garde.

### Une barre des analyses, et la sélection ne porte pas que sur le rendement (1.61.0)

Demandé à l'écran, trois changements.

**La barre des analyses.** Les onglets de « Résultats de la sélection »
(synthèse, variance et héritabilité, comparaisons, diallèle, AMMI, GGE,
stabilité, sélection multicaractère, environnement, corrélations, graphique)
passent dans une barre au-dessus des deux colonnes (`genNav`, des pastilles
sans contenu). Les panneaux vivent dans un `tabsetPanel(type = "hidden")`
(`genOnglets`) ; un observateur du serveur passe de l'un à l'autre. Le test
exige la barre avant les deux boîtes, chaque analyse dans la barre et dans les
résultats, et le changement de panneau au clic — il échoue si l'on retire
l'observateur. `.hstat-gen-nav` a sa règle dans la feuille de style.

**« Couleurs des éléments » suit « Titres et libellés »**, dans la même colonne
des options du graphique.

**Le caractère principal n'est pas forcément le rendement.** Le sélecteur
s'appelait « Caractère principal (rendement) », et le GYT, la synthèse (« Rendement
et stabilité (YSI) ») et la note de l'AMMI (« rang du rendement ») parlaient du
rendement quel que soit le caractère choisi. Ils disent désormais « caractère
principal » et nomment le caractère retenu ; une aide sous le sélecteur dit
que tout caractère mesuré peut l'être. L'argument de `hstat_gen_gyt()` s'appelle
`principal`. Le test choisit la teneur en fibre et exige un GYT croisé sur elle
et une synthèse qui la nomme. Le rendement reste proposé d'office quand une
colonne le porte : ce n'est qu'une proposition.


### Lignées × testeurs : l'AGC et l'ASC hors du diallèle (1.62.0)

Demandé à l'écran : intégrer les calculs d'aptitude générale (AGC) et
spécifique (ASC) à la combinaison. Le diallèle de Griffing les portait déjà ;
ce qui manquait, c'est l'autre plan du sélectionneur, **lignées × testeurs**
(Kempthorne 1957) : chaque lignée (femelle, Parent 1) croisée avec chaque
testeur (mâle, Parent 2), deux groupes distincts. Le modèle de Griffing les
mettait dans un même lot et ne séparait ni lignées, ni testeurs, ni L × T.

`hstat_gen_ligne_testeur()` rend la **même forme** que `hstat_gen_griffing()`
(`agc`, `croisements`, `anova`, `variances`, `baker`, `h2_strict`) : synthèse,
h² au sens strict, classement des croisements, figures et export suivent sans
une ligne de plus. Les parties communes — hétérosis, profil des AGC, sens des
ASC, table des composantes — vivent dans `.hstat_gen_croisements_finir()` et
`.hstat_gen_variances_ac()`, appelées par les deux.

| Grandeur | Formule, sur les moyennes des croisements |
|---|---|
| AGC d'une lignée, d'un testeur | ȳi. − ȳ.., ȳ.j − ȳ.. |
| ASC | ȳij − ȳi. − ȳ.j + ȳ.. |
| erreurs-types | √(CMe / rt), √(CMe / rl), √(CMe / r) (Singh & Chaudhary 1985) |
| σ²agc lignées, testeurs | (CM_L − CM_LT) / t, (CM_T − CM_LT) / l |
| σ²agc moyenne | [((l−1)CM_L + (t−1)CM_T)/(l+t−2) − CM_LT] / (2lt − l − t) |

Les F et les ddl sont ceux de `aov(Y ~ R + L * T)` sur les parcelles, au
chiffre près, et le test le vérifie avec les erreurs-types et les composantes.
Lignées et testeurs se rangent **chacun à part**, et la figure des AGC les met
en deux panneaux : une lignée ne se compare pas à un testeur. La part de chaque
source dans la variance des croisements (`Contribution_pct`) est donnée.

Le plan se choisit (`genPlanCroisement`) : automatique par défaut, lu sur les
croisements — des Parents 1 et des Parents 2 **disjoints**, au moins deux de
chaque, c'est un plan lignées × testeurs ; un diallèle, même demi, fait figurer
un même parent des deux côtés. Un plan demandé l'emporte : forcé en diallèle,
un plan lignées × testeurs s'analyse comme un diallèle incomplet. Un parent des
deux côtés, un croisement manquant (nommé) ou moins de deux lignées ou testeurs
refusent le plan. Quatre mutations — erreurs-types échangées, détection sans
l'intersection, rang commun aux deux groupes, variance des lignées divisée par
l — sont attrapées.

L'onglet s'appelle « Aptitudes à la combinaison (AGC, ASC) », les sélecteurs
« Parent 1 (femelle, lignée) » et « Parent 2 (mâle, testeur) ». Les rôles
s'écrivent « Lignée (Parent 1) » et « Testeur (Parent 2) » : « Lignée » seul
est une modalité plausible d'une colonne de type de matériel.

### Un seul réglage de décimales pour tous les tableaux (1.63.0)

Demandé à l'écran : un arrondi pour tous les tableaux du module, sans doublon,
juste sous « Caractère affiché ». « Décimales des tableaux » (`genDecimales`,
3 par défaut, 0 à `HSTAT_GEN_DECIMALES_MAX` = 8, borné par
`hstat_gen_decimales()`) gouverne tous les `DTOutput` du module : ils passent
par `gen_dt()`, qui lit ce réglage, et la synthèse des génotypes (tableau,
graphique et export) le lit aussi. Le « Décimales » propre à la synthèse
(`genSynthDec`) est retiré : deux réglages pour un même trait, c'est le second
qui ment. Celui des valeurs portées sur le graphique reste : il règle la
figure, pas un tableau.

Six colonnes étaient arrondies **au calcul** (contributions du MGIDI à 2, W du
MTSI à 2, Z du GYT à 3, intensités de la synthèse des facteurs à 3,
corrélations à 4) : elles plafonnaient l'affichage quel que soit le réglage.
Elles portent désormais la valeur complète, et c'est l'affichage qui arrondit.

Le test lit les décimales que DT pose réellement sur une colonne, à 1 puis à
5, vérifie que la synthèse suit, et qu'un champ vide ou hors bornes retombe
sur le défaut ou la borne. Deux mutations (réglage ignoré par les tableaux,
puis par la synthèse) le font échouer.

### La palette agit sur toutes les figures, et le contour des barres se règle (1.64.0)

Signalé à l'écran : « les palettes de couleur ne fonctionnent pas ». Mesuré : la
palette n'agissait que sur deux figures sur dix-neuf (moyennes par
environnement, Finlay-Wilkinson). Sur les biplots, le MGIDI, le MTSI, l'AMMI…
on la changeait sans que l'image bouge — le défaut « réglage que l'image
ignore » que ce dépôt traque.

Deux portes, chacune testée :

- `hstat_gen_couleurs_roles()` : les rôles **sans sens propre** (génotypes,
  environnements, sélection, `HSTAT_GEN_PALETTE_ROLES`) prennent les couleurs
  de la palette, tant que leur sélecteur est resté à son défaut ; une couleur
  choisie à la main l'emporte. Favorable, défavorable et non significatif
  portent un **sens** : ils gardent leurs couleurs, et l'héritabilité, l'AGC
  et les cartes d'ASC gardent leur code.
- `hstat_gen_appliquer_palette()` : toute couleur ou tout remplissage discret
  que la figure ne fixe pas elle-même (groupes de types, génotypes des
  moyennes) suit la palette. Une échelle que la figure pose déjà n'est pas
  touchée, et une esthétique continue, qui refuserait une échelle discrète,
  laisse la figure telle quelle.

« Couleurs du module (défaut) » ouvre la liste et rend exactement l'image
d'avant. `HSTAT_GEN_GRAPHIQUES_PALETTE` disparaît avec l'ancienne règle.

Demandé à l'écran : « Épaisseur du contour des barres » (`genContour`, 0 à 3,
0,3 par défaut) règle le trait des six figures en barres ; 0 l'efface
(`colour = NA`). Deux mutations (palette ignorée, contour figé) font échouer
le test.

### Les décimales des tableaux se cochent, comme dans les tests statistiques (1.65.0)

Demandé à l'écran : le réglage fonctionne comme « Arrondir les résultats » des
tests statistiques. La case « Décimales des tableaux » (`genArrondir`) est
**décochée** par défaut : les tableaux et la synthèse portent les valeurs
réelles, sans arrondi. Cochée, elle ouvre « Nombre de décimales »
(`genDecimales`, 3 par défaut, 0 à 8). `hstat_gen_decimales(arrondir, x)` rend
`NA` tant que la case est décochée, et `.hstat_gen_dt()` ne pose alors aucun
`formatRound`. Le test exige l'absence d'arrondi décochée, puis le nombre choisi
cochée, sur les tableaux comme sur la synthèse.

### Solution mère à plusieurs matières actives, classe IRAC, et une gamme par matière active (1.66.0)

Demandé à l'écran, sur l'onglet « Solution mère » de « Doses & dilutions ».

**Chaque matière active a sa propre solution mère**, pour les trois types de
test. Le protocole reste commun (masse de l'insecte et volumes ; formulation et
volume ; volume par flacon et volume total) ; « Nombre de matières actives »
(`mereNbMa`, 1 à `HSTAT_MERE_NB_MAX` = 10) ouvre une carte par matière active :
nom, classe, cible (`mereCible<test><i>`, son identifiant suit le test parce que
son unité et sa valeur par défaut en dépendent, `HSTAT_MERE_CIBLES`) et pureté
(ou teneur et densité d'une formulation). `hstat_mere_multi()` calcule chacune
par la fonction de son test, inchangée : une matière active donne exactement le
chiffre qu'elle donnait seule, et une qui ne se calcule pas n'emporte pas les
autres.

**La classe de mode d'action** (`HSTAT_MA_CLASSES`, `hstat_ma_classe()`) :
IRAC pour les insecticides et acaricides, HRAC pour les herbicides, FRAC pour
les fongicides — une matière active désherbante n'a pas de classe IRAC. Une
huile végétale, un régulateur de croissance ou un nom ambigu (« Pyridines »)
n'en ont pas : on n'en invente pas. La liste déroulante l'affiche
(`hstat_ma_libelles()`, « Deltamethrin — IRAC 3A ») partout où l'on choisit une
matière active, la valeur restant le nom. Le champ de classe se remplit au choix
du nom et se corrige à la main ; une classe corrigée reste tant que le nom ne
change pas.

**Les conversions valent pour les trois tests** : « Convertir la masse à peser
pour un volume de » (`mereVprep`, ex-champ du seul vial test) et « Convertir la
masse à peser en » (`mereMasseUnite`). Elles **ajoutent** des lignes, la masse
reste aussi en mg.

**Export** : une feuille Excel par matière active (`hstat_mere_tables()`), le
CSV en un seul tableau ; chaque ligne porte la matière active et sa classe.

**La reprise vers les dilutions** porte toutes les matières actives calculées
(`reprise()`), chacune dans sa propre carte : concentration mère et unité, 1re
fille, coefficient, nombre de filles, volume final et unité, conversions des
volumes et des concentrations. « Ajouter ces matières actives au tableau » les
pose comme autant de produits, avec leur classe. Les conversions demandées pour
une matière active voyagent avec ses lignes (`attr(res, "conv_volume")`,
`"conv_conc"`) et l'emportent sur celles du tableau entier, qui restent
inchangées. Quatre mutations (conversion par ligne ignorée, conversion de masse
retirée, classe perdue à l'ajout, classe non suivie) sont attrapées.

### Vider les produits saisis vide aussi les solutions filles (1.66.1)

Demandé à l'écran : après « Vider le tableau » des produits saisis, la boîte
« Solutions filles » gardait la gamme du dernier calcul — une gamme sans les
produits qui l'ont produite, que l'export emportait aussi. Le résultat est un
`reactiveVal` posé par « Calculer » et remis à `NULL` par « Vider » ; le tableau
retombe sur son invite, et les téléchargements sur leur fichier de motif.

## ART-ANOVA et ART-C, par ARTool (1.67.0)

Demandé à l'écran : sous Scheirer-Ray-Hare, une ART-ANOVA qui prenne plus de
deux facteurs, et son post-hoc ART-C avec ajustement. Le calcul vit dans le
socle (`R/utils.R`) :

| Fonction | Rôle |
|---|---|
| `hstat_art_anova()` | `ARTool::art()` sur le plan factoriel **complet** des facteurs choisis, puis `anova()` : une ligne par effet et par interaction |
| `hstat_art_posthoc()` | ART-C d'un effet principal (`art.con(m, facteur, adjust =)`), comparaisons, lettres, et le test global de l'effet |
| `hstat_art_effet_simple()` | ART-C d'un effet simple sur le terme `f1:f2`, l'ajustement portant sur les seules paires du niveau fixé |
| `hstat_art_omnibus()` | le test global d'un effet, sous la forme de `hstat_omnibus()` |

Quatre décisions, chacune testée :

1. **Le modèle est toujours factoriel complet** : ARTool refuse un modèle
   additif (« Model must include all combinations of interactions »). La case
   « Inclure les interactions » ne le concerne donc pas, et une notification le
   dit. Au-delà de `HSTAT_ART_FACTEURS_MAX` (5) facteurs, refus nommé : ART
   ajuste un modèle aligné par effet, soit 2^k − 1.
2. **Colonnes et modalités sont recodées** (`f1`, `n1`…) avant l'ajustement :
   emmeans met entre parenthèses une modalité qui porte un tiret (« (T-1) »),
   et l'étiquette de contraste ne se rapprocherait plus des niveaux. Les noms
   d'origine reviennent sur les tableaux. Un facteur numérique garde l'ordre
   des nombres.
3. **ART-C se protège par l'effet de l'ART-ANOVA**, pas par Kruskal-Wallis :
   `Test_global` vaut « ART-ANOVA » et la synthèse écrit F. Les effets
   principaux sont comparés sur un seul modèle par variable, de **tous** les
   facteurs choisis ; l'analyse des interactions ajuste le modèle à deux
   facteurs de la paire, comme le fait la branche paramétrique.
4. **L'ajustement de l'effet simple porte sur ses paires**, pas sur toutes les
   cellules : `art.con(..., adjust = "none")`, puis `p.adjust` sur la
   sous-matrice du niveau. Le test compare les p-values elles-mêmes — sur le
   jeu d'essai les lettres coïncident avec ou sans ajustement.

Les résultats sont confrontés à `ARTool::anova()` et `ARTool::art.con()` au
chiffre près ; quatre mutations (ajustement ignoré sur l'effet principal, sur
l'effet simple, ajustement sur toutes les cellules, protection par
Kruskal-Wallis) sont attrapées. ARTool est installé ici depuis le miroir CRAN
de GitHub (0.11.2).

### Revue 1.67.1 : neuf défauts de l'ART-ANOVA et d'ART-C

Revue de code menée sur le lot 1.67.0. Chaque défaut est gardé par un test, et
chaque correction a été retirée une à une pour vérifier qu'une assertion échoue.

1. **Le nombre de modalités et de cellules n'était pas borné**, seulement celui
   des facteurs. Mesuré : `art.con` sur les cellules d'une paire prend 1,2 s à
   100 cellules et 20 s à 200 ; l'ANOVA à cinq facteurs 6,5 s à 216 cellules. Une
   colonne d'identifiants figeait le processus partagé. `.hstat_art_donnees()`
   refuse, **avant tout ajustement**, au-delà de `HSTAT_ART_NIVEAUX_MAX` (30)
   modalités par facteur ou de `HSTAT_ART_CELLULES_MAX` (100) cellules, et sans
   répétition (autant d'observations que de cellules).
2. **Une cellule vide** faisait lever « aliased coefficients », non traduit, et
   emportait les lettres de tous les facteurs (un seul modèle les porte). Le plan
   complet exige chaque combinaison : la première cellule vide est nommée
   (« A = a3, B = b2, C = c1 »), la règle de l'AMMI et du GGE.
3. **Les moyennes et N d'ART-C portaient sur d'autres lignes que le modèle** :
   celui-ci ne garde que les lignes complètes sur tous les facteurs choisis,
   le résumé ne retirait que les manquants de la réponse. Il porte désormais sur
   les mêmes lignes (`cas_complets`).
4. **Les effets simples réajustaient le modèle de la paire à chaque niveau**, dans
   les deux sens. Le bloc d'interaction l'ajuste une fois et le passe
   (`perform_simple_effect_posthoc(art_fit =)`). Le test compte les ajustements :
   sept, au lieu de douze. Compter les appels à `ARTool::art()` ne garderait rien
   — `art.con()` en réajuste un lui-même.
5. **Un modèle de paire impossible laissait les effets simples vides sans un
   mot** : son motif est notifié (« Interaction A x B non testée : … »).
6. **L'effet se cherchait par son nom d'affichage**, où les noms de colonnes sont
   joints par « : » : une colonne « A:B » se confondait avec une interaction.
   `hstat_art_ligne()` lit le terme codé (`f1:f2`). Remettre la recherche par nom dans
   `hstat_art_omnibus()` est un mutant équivalent — un effet principal précède
   toujours les interactions dans la table — ; c'est la lecture d'une
   interaction parmi trois facteurs qui se tromperait, et le test la pose.
7. **Deux heures d'un même jour devenaient une modalité** (POSIXct formaté au
   jour) ; elles gardent l'heure. Et les doses sortaient dans l'ordre 10, 2, 5 :
   le post-hoc convertissait tout facteur par `factor(as.character(.))`, et
   `merge()` retriait sur le texte. Un facteur numérique ou date garde l'ordre de
   ses valeurs, et les lignes fusionnées suivent l'ordre des modalités — pour
   toutes les méthodes post-hoc, pas seulement ART-C.
8. **La clé `paste(var, effet, sep = "_")`** confondait (« a », « b_c ») et
   (« a_b », « c ») : une ligne écrasait l'autre. Les lignes s'empilent par rang.
9. **Les motifs étaient composés par `paste0(var, " : ", …)`** et joints par
   « \n », qu'une notification ne rend pas : `trf("%s : %s", …)` et
   `hstat_lignes_notification()`, qui pose un `<br>` entre les messages.

#### Seconde revue (1.67.2)

- **Les effets simples sortaient encore en ordre de texte** : le second `merge()`,
  celui de `perform_simple_effect_posthoc()`, retriait lui aussi. Les deux
  fusions sont recalées sur l'ordre des modalités ; le test lit les lignes
  « Dose | Bloc=b1 ».
- **Les tables post-hoc s'écrasaient sous une même clé** (`paste(var, fvar,
  "main", sep = "_")`, et celles des effets simples) : elles s'empilent par rang,
  comme les lignes du bouton ART-ANOVA.
- **Deux autres notifications joignaient par « \n »** (Scheirer-Ray-Hare, refus
  du chi² d'adéquation) : `hstat_lignes_notification()`.
- **Un modèle ART impossible se notifiait une fois par facteur** ; une fois par
  variable désormais.
- **`hstat_art_ligne()` rendait `NULL` sur un ajustement manqué** : une table
  vide, aux colonnes de la table.
- **Le refus des cellules dit le geste** : retirer un facteur de la sélection. Le
  modèle des effets principaux porte sur tous les facteurs choisis : c'est voulu
  (ART aligne chaque effet sur le plan complet), et 120 cellules le refusent.
- **Les p-values d'interaction passent par `hstat_p_txt()`** : `round(p, 4)`
  annonçait « p = 0 ».

Le compteur d'ajustements se pose sur la copie de `hstat_art_anova` que le
**module** appelle, trouvée en remontant depuis `environment(mod_tests_server)` :
en CI, l'environnement global en porte une autre, et un traceur posé sur la
copie que voit le test comptait zéro (1.67.3). Le test le vérifie avec une copie
leurre posée dans l'environnement global.

Le test des notifications remplace `shiny::showNotification` par
`testthat::local_mocked_bindings(.package = "shiny")` : c'est la seule façon de
lire sous `testServer()` le texte rendu, plutôt que l'appel dans le source.

#### Troisième revue (1.67.6)

Revue de code et de sécurité de toute l'application ; la seconde n'a rien
trouvé. Six défauts corrigés, chacun gardé par un test, et quatre mutations
attrapées :

1. **ART-C recalculait la table des contrastes de cellules à chaque niveau et
   dans chaque sens** : cinq appels à `art.con` pour une paire Dose × Bloc. Le
   modèle porte un cache (`fit$cache`, un environnement partagé par toutes les
   copies de la liste), et le terme `f1:f2` ne se calcule qu'une fois. Le test
   compte les appels à `art.con` : trois, et non sept.
2. **L'interprétation d'un test pouvait écrire « (p = 0) »** : dix-sept
   `round(p_value, 8)` dans `interpret_test_results`, `interpret_normality` et
   `interpret_homogeneity` passent par `hstat_p_txt()`.
3. **Le post-hoc restait sur Dunn après une ART-ANOVA**, et ses lettres se
   seraient protégées par Kruskal-Wallis. Il est présélectionné sur ART-C, et
   on le dit : c'est une présélection, pas un verrou.
4. **La boucle du bouton ART-ANOVA n'avait pas de garde par variable** : une
   erreur imprévue emportait les résultats de toutes les autres. Chaque
   variable passe par son `tryCatch`, et l'échec devient une ligne nommée.
5. **L'annonce d'une interaction joignait ses deux lignes par « \n »**, qu'une
   notification ne rend pas ; et les notes du chi² composaient par `paste0`.
   `hstat_lignes_notification()` et `trf("%s : %s", …)`. La clé multiligne du
   dictionnaire est remplacée par deux clés.
6. **Une réponse en facteur se lisait par ses codes de niveau** : « 0.2 »,
   « -0.5 » devenaient 1, 2, 3. Elle passe par `hstat_as_numeric_fr()`, qui lit
   les valeurs, et une réponse de texte est refusée et nommée.

Piège du test : l'`html` rendu échappe « -> » en « -&gt; ».

#### Quatrième revue (1.67.7)

Six points de la revue de code, chacun gardé par un test, et quatre mutations
attrapées.

1. **Le post-hoc lisait encore une réponse en facteur par ses codes** : seul le
   bouton ART-ANOVA avait été corrigé, si bien que les lettres d'ART-C portaient
   sur 1, 2, 3 quand le tableau voisin portait sur −0,5, 0,2, 1,7.
   `hstat_reponse_numerique()` (`R/utils.R`) est la seule lecture d'une réponse
   dans `mod_tests.R` : un facteur par ses étiquettes, la virgule décimale lue,
   un booléen en 0/1.
2. **Une marque d'absence ne refuse plus la colonne entière.** `.hstat_art_donnees()`
   passait par `hstat_as_numeric_fr()`, qui rend `NULL` sous 90 % de valeurs
   lisibles : 15 % de « - » ou « nd » refusaient la réponse. Une valeur
   illisible est désormais un NA, écarté et compté ; seule une colonne sans
   aucun nombre est refusée.
3. **Le test de la garde par variable écrivait dans l'espace de noms verrouillé**
   (`assign()`), ce qui lève sous `R CMD check` avec ARTool installé. La panne
   est simulée par `trace()`, qui sait poser un traceur sur une liaison
   verrouillée.
4. **Le chiffre écrit ne contredit plus le verdict.** `hstat_p_egal()` rend
   « = 0.0123 » ou « < 2.2e-16 », et ajoute des décimales tant que la valeur
   arrondie passerait de l'autre côté du seuil : p = 0,04996 s'écrivait
   « 0.0500 » à côté de « différence significative ». Les dix-sept gabarits
   passent de « (p = %s) » à « (p %s) », clés du dictionnaire comprises.
5. **La présélection d'ART-C exige un modèle ajusté** : des lignes d'échec seules
   portent aussi `Test = "ART-ANOVA"`, et la notification annonçait une
   protection que rien n'assurait.
6. **Le nom de la variable n'est plus écrit deux fois** sur une ligne d'échec :
   il est dans sa colonne, et seule la notification le préfixe.

Le doublon de `codes <-` signalé dans `hstat_art_ligne()` n'existait plus.
Mutant équivalent, documenté : la conversion de la réponse dans
`perform_simple_effect_posthoc()` ne change rien sur le chemin d'ART-C, la
colonne y étant déjà convertie en amont. Elle reste pour les autres appelants.

#### Cinquième revue (1.67.8)

Huit points de la revue de code sur 1.67.7, chacun gardé par un test, et sept
mutations attrapées.

1. **Une date redevenait NA.** `hstat_reponse_numerique()` passait une `Date`
   ou un `POSIXct` par `as.character()` : une date de floraison — une réponse
   courante d'essai — était écartée comme « non numérique » de l'ANOVA, des
   mesures répétées et du post-hoc. Une date, une date-heure ou une durée se lit
   par sa valeur (`as.numeric()`, jours ou secondes).
2. **Le modèle mixte ajustait une autre colonne que celle jugée** : la garde de
   famille lisait la réponse convertie, `lmer`/`glmer` la colonne brute. La
   colonne est convertie une fois, avant la garde et l'ajustement.
3. **L'ART-ANOVA acceptait une colonne de libellés où se glissent quelques
   codes** (10 sur 60) et l'analysait sur ces seules lignes. Elle exige
   `HSTAT_REPONSE_PART_LISIBLE` (90 %) des valeurs renseignées lisibles, les
   marques d'absence n'y comptant pas, et le refus chiffre les deux.
4. **Quatre « p = » écrivaient encore un chiffre contraire au verdict, ou
   « p = < 2.2e-16 »** : l'interprétation du test à une norme, le sous-titre du
   graphique du chi² et trois affichages de la sélection génétique. Tous passent
   par `hstat_p_egal()`, au seuil α choisi pour la génétique (`res$alpha`).
5. **Shapiro-Wilk par groupe, le décompte de la normalité, le test global qui
   protège les lettres, la synthèse et deux chemins post-hoc** lisaient encore
   un facteur par ses codes : tous passent par `hstat_reponse_numerique()`.
6. **Une seule lecture d'un nombre écrit en texte.** `.hstat_texte_nombre()`
   porte les espaces, la virgule et les refus ; `hstat_as_numeric_fr()`
   (colonne entière, `NULL` sous 90 %) et `hstat_reponse_numerique()` (une
   réponse) l'appellent. Les marques d'absence (`HSTAT_ABSENCES`,
   `.hstat_sans_absences()`) quittent la DL50 pour le socle.
7. **`hstat_p_egal()` s'arrêtait à douze décimales** : au-delà, il écrit
   « < 0.05 » plutôt qu'un chiffre arrondi qui contredirait le verdict.
8. **Un code hexadécimal (« 0x10 ») ou « Inf » n'est pas une mesure** : rendu
   NA. Une virgule suivie d'exactement trois chiffres (« 1,250 ») reste une
   décimale — c'est l'écriture française —, mais l'ART-ANOVA dit combien de
   valeurs ont cette forme, au cas où ce serait un séparateur de milliers.

#### Sixième revue (1.67.9)

Huit points de la revue de code sur 1.67.8, chacun gardé par un test.

1. **Les colonnes de dates et de nombres écrits en texte n'étaient pas
   proposées** : le sélecteur des variables réponse ne gardait que les colonnes
   `is.numeric()`, si bien que les points 1 et 5 de la revue précédente ne
   s'atteignaient que sous `testServer()`. `hstat_colonnes_mesurables()` offre
   les nombres, les dates, les durées et le texte lisible à
   `HSTAT_REPONSE_PART_LISIBLE` ; `hstat_reponses_converties()` convertit les
   variables réponse choisies (jamais un facteur choisi) à l'entrée de chaque
   test (`.donnees_tests()`), et le graphique post-hoc lit sa réponse de même.
2. **L'alerte « 1,250 » visait toute valeur à trois décimales**, « 0,125 »
   comprise. `.hstat_virgule_milliers()` exige un premier chiffre non nul et se
   tait dès qu'une autre virgule de la colonne est une décimale (« 2,5 »).
3. **Le repli de `hstat_p_egal()` écrivait toujours « < »** et doublait le
   seuil des gabarits (« (p < 0.05 < 0.05) ») : il écrit « < » ou « >= »
   selon p, et les quatre gabarits de normalité et d'homogénéité ne portent
   plus « < 0.05 » / « >= 0.05 », clés du dictionnaire comprises.
4. **L'interprétation du test à une norme** passe par `trf()` (deux phrases
   entières, supérieure et inférieure) et juge au seuil `1 − conf.level` : à
   99 %, p = 0,03 n'est plus « significatif ».
5. **La DL50 lit les nombres comme les tests** : `.hstat_dl50_nombres()` passe
   par `.hstat_texte_nombre()`, sans le repli `as.numeric()` qui lisait
   « 0x1A » et perdait « 2,5 ». `hstat_as_numeric_fr()` ne compte plus une
   marque d'absence contre la part lisible, et lit ce seuil dans
   `HSTAT_REPONSE_PART_LISIBLE`.
6. **Les commentaires des constantes** sont replacés sur la bonne.
7. **Le test du modèle mixte** compare ses effets fixes à `lmer` ajusté sur la
   colonne convertie, à 1e-6, au lieu d'une tolérance relative de 50 %.
8. **Une valeur infinie n'est une mesure sous aucun type** : la branche
   numérique la rend NA comme la branche texte.

Le repli de `hstat_p_egal()` écrit son seuil à quinze chiffres : `format()`
l'arrondit à sept, et un seuil de 0,05 + 2e-14 s'écrivait « >= 0.05 ».

Le test du module passe par `testServer()` : le sélecteur doit offrir une date
et un texte lisible, et Kruskal-Wallis doit les lire par leur valeur. Sur des
nombres écrits de même largeur (`format()` les complète d'espaces), l'ordre du
texte coïncide avec celui des nombres et le test passait sans la conversion ; il
mêle donc des valeurs à un et à deux chiffres. Neuf mutations attrapées.

## Vérification avec toutes les dépendances (1.67.4)

Les 25 paquets suggérés absents du conteneur ont été installés : sept par apt,
les autres depuis le miroir CRAN de GitHub (`git clone https://github.com/cran/<p>`
puis `R CMD INSTALL`), CRAN étant injoignable. Trois demandaient une version
compatible avec R 4.3.3 : **rcompanion 2.4.36** (2.5.0 exige R ≥ 4.4), **Deriv
4.1.6** pour neuralnet (la version courante exige R ≥ 4.5), et **ggfittext
0.10.2** pour treemapify (la 0.10.4 installée exigeait ggplot2 ≥ 3.5). Seule la
bibliothèque libtorch manque : `torch::install_torch()` télécharge depuis
download.pytorch.org, que le mandataire refuse.

Résultat : **912 tests, 0 échec, 0 sauté** — les trois tests du plan
expérimental, qui échouaient faute d'agricolae, passent, et les quatre de
duckdb s'exécutent.

`R CMD check` avec ces paquets : la note « no visible binding » portait
vingt-trois noms de colonnes employés dans `aes()` (sélection génétique,
`.hstat_poids` de la visualisation). Ils rejoignent `utils::globalVariables()`
dans `R/zzz.R` ; la note ne porte plus que les sept aiguillages, vérifié par un
second `R CMD check`.

## Analyse stratifiée qualitative : Kruskal-Wallis et groupes de Dunn (1.68.0)

Demandé à l'écran : dans « Analyses de données qualitatives d'enquête », quand
on coche « Analyser selon un facteur X (analyse stratifiée) », appliquer
directement le test de Kruskal-Wallis entre les modalités de X, et donner les
groupes pour savoir quelles modalités diffèrent effectivement.

`hstat_q_kw_strates()` (`R/mod_qualitative.R`) reprend la démarche du module
de tests : Kruskal-Wallis, puis test de Dunn avec la correction choisie
(`gof_posthoc_adjust`), lettres par `multcompView`, protection par le test
global (`gof_kw_protege`, cochée par défaut). `hstat_dunn()` calcule la
statistique de `PMCMRplus::kwAllPairsDunnTest` (correction des ex aequo) sans
en dépendre ; le test la retrouve au chiffre près. Ses résultats passent en
tête de l'analyse stratifiée : tableau des groupes, test, comparaisons deux à
deux, figure des rangs moyens avec leurs lettres, et une interprétation qui
nomme les paires qui diffèrent.

Quatre décisions, chacune testée :

1. **Y se lit dans son ordre, jamais dans l'ordre alphabétique** : par ses
   valeurs s'il est mesurable (`hstat_colonne_mesurable()`), sinon par le rang
   de ses modalités dans l'ordre déclaré (`gof_ordre`) ou l'ordre canonique de
   l'échelle (`hstat_q_ordinal_levels()`). L'ordre retenu est écrit dans
   l'interprétation.
2. **Une variable sans ordre naturel le dit** : Kruskal-Wallis compare des
   positions, et un ordre alphabétique en donnerait de plausibles et fausses.
3. **Les rangs les plus élevés prennent « a »**, comme les lettres du chi².
4. **Une réponse absente de l'ordre déclaré est écartée et comptée.**

Sept mutations attrapées, dont celle qui ignore l'ordre déclaré dans le module :
le test du module déclare l'ordre **inversé**, sans quoi l'ordre canonique
donnerait le même classement et l'assertion ne garderait rien.

## Corrélation selon les modalités d'un facteur (1.69.0)

Demandé à l'écran, sur un essai de sols : corréler `stock_carbone_t_ha` et
`mos_pct` dans chaque modalité de `type_sol` et d'`occupation_terre`. La boîte
« Corrélation selon les modalités d'un facteur » du module Corrélations le fait ;
le calcul vit dans le socle (`hstat_cor_groupes()`, `R/utils.R`).

| Sortie | Calcul |
|---|---|
| par modalité | `hstat_correlation_tests()` sur chaque modalité, p ajustée entre modalités |
| égalité des corrélations | Q = Σ wᵢ (zᵢ − z̄)², z = atanh(r), χ² à k − 1 ddl |
| comparaisons deux à deux | (z₁ − z₂) / √(v₁ + v₂), correction choisie, lettres (la plus forte prend « a ») |
| toutes les observations, intra-modalités | r global, et r des écarts aux moyennes de modalité (corrélation partielle, ddl n − k − 1) |

Quatre décisions, chacune testée :

1. **La méthode, l'hypothèse, le niveau et la correction sont ceux de la
   configuration du haut** : deux réglages pour un même trait, c'est le second
   qui ment.
2. **La variance de z suit la méthode** : 1/(n − 3) pour Pearson, Bonett &
   Wright (2000) pour Spearman, (1 + r²/2)/(n − 3), et Kendall, 0,437/(n − 4).
   L'interprétation dit que c'est une approximation pour les corrélations de
   rang.
3. **Les facteurs se prennent séparément, croisés, ou les deux**
   (`HSTAT_COR_GROUPES_MODES`). Au-delà de 50 modalités, refus nommé.
4. **La corrélation globale se confronte à l'intra-modalités** : de signes
   opposés, c'est le paradoxe de Simpson, et il est dit ; significative en tout
   mais pas dans les modalités, elle tient aux différences entre modalités.

Les lettres se protègent par le test d'égalité (réglage décochable). Une
modalité de moins de trois observations, ou à variable constante, garde sa ligne
et est nommée. Le test vérifie les coefficients contre `cor.test()`, la
statistique z contre `psych::r.test()`, l'intra-modalités contre le coefficient
de X dans `lm(Y ~ X + G)` ; neuf mutations attrapées. Sur les données signalées,
la corrélation diffère selon le type de sol (Q = 7,27, p = 0,007 ;
r = 0,960 contre 0,991) mais pas selon l'occupation des terres (p = 0,62).

### Le post-hoc LM/GLM lit un modèle mixte sans `$` (1.69.1)

Signalé à l'écran : « Error in $: $ operator not defined for this S4 class »,
dans `identify_categorical_predictors()`, au lancement du post-hoc LM/GLM
(`multiTest = "lm_emmeans"`) après un modèle mixte. Les boutons LMM, GLMM et
mesures répétées rangent dans `values$modelList` un `lmerMod` ou un `glmerMod`,
objets S4 de lme4, sur lesquels `model$model` lève. La lecture passe par
`stats::model.frame()` et `stats::terms()`, qui valent pour lm, glm, lme4 et
glmmTMB ; seuls les **effets fixes** sont des prédicteurs (`terms()` d'un
modèle mixte ne porte pas le facteur de groupement aléatoire). Même défaut,
muet celui-là, dans `lm_cld_letters()` : un `tryCatch` avalait l'erreur et les
moyennes observées ± ET / ES disparaissaient du tableau des lettres. Le type
affiché suit le modèle (`hstat_type_modele()` : LM, GLM, LMM, GLMM). Le test
rejoue le chemin du journal — LMM puis post-hoc — et échoue sur l'ancien code
avec le message exact ; les deux corrections sont gardées par mutation.

## Comparaison à une norme, modalité par modalité (1.70.0)

Demandé à l'écran : quand la variable catégorielle porte plusieurs modalités,
confronter d'office la norme aux valeurs de chaque modalité.

- **Tests quantitatifs** (t, z, TOST, variance, Wilcoxon signé, signe) : avec
  un ou plusieurs facteurs choisis dans « Facteur(s) » et la case « Comparer
  chaque modalité du ou des facteurs à la norme » (cochée par défaut), chaque
  modalité de chaque facteur est testée contre la norme
  (`hstat_ref_par_modalite()`, `R/utils.R`). Sans facteur, ou case décochée,
  l'échantillon entier, comme avant.
- **Proportions** (binomial, chi², Poisson) : « Toutes les modalités, une à
  une » est le premier choix, présélectionné dès qu'il y en a plusieurs
  (`hstat_ref_prop_modalites()`) : la proportion de chaque modalité contre p0.

Quatre décisions, chacune testée :

1. **Chaque ligne est exactement le test à un échantillon sur la modalité** :
   le test le confronte à `t.test()` et `binom.test()` au chiffre près.
2. **Plusieurs modalités contre une même norme forment une famille** : la
   correction se choisit (`HSTAT_REF_AJUSTEMENTS`, aucune par défaut). Corrigée,
   la p-value affichée est la corrigée, et **l'interprétation est réécrite sur
   elle** (`.hstat_ref_reinterp()`) : un verdict tiré de la p brute à côté
   d'une p corrigée non significative se contredirait. Le test prend une graine
   où une modalité a p < 0,05 et p corrigée ≥ 0,05 — sans elle, il passerait
   sans la réécriture. Le TOST se réinterprète avec sa marge
   (`.hstat_ref_interp_tost()`, sortie de `hstat_ref_test()`).
3. **Une modalité non testable garde sa ligne et son motif** ; une valeur sans
   modalité est comptée ; au-delà de `HSTAT_REF_MODALITES_MAX` (50) modalités,
   refus nommé. Un facteur numérique garde l'ordre des nombres.
4. **La synthèse porte une table par modalité** (`hstat_synthese_reference(facteur = )`),
   « Facteur = modalité », et le détail gagne les colonnes `Facteur` et
   `Modalite` (`p_ajustee` quand une correction est choisie).

La réponse se lit par `.donnees_tests()`, comme les autres tests : une
colonne en facteur ou en texte se lit par ses valeurs, plus par ses codes.
Quatre mutations attrapées.

### Plusieurs facteurs : séparément, croisés, ou les deux (1.71.0)

Demandé à l'écran : quand plus d'un facteur est choisi, prendre en compte
l'analyse de plusieurs facteurs. « Avec plusieurs facteurs »
(`refModeFacteurs`, n'apparaît qu'à partir de deux facteurs) reprend les modes
de la corrélation par modalités (`HSTAT_COR_GROUPES_MODES`) : chaque facteur
séparément, leur croisement — une ligne par combinaison de modalités observée,
« Variete × Dose = V1 | 2 » —, ou les deux, le défaut.
`hstat_groupements_facteurs()` (`R/utils.R`) rend un groupement par entrée, et
chacun passe par `hstat_ref_par_modalite()` : la correction porte sur les
modalités d'un groupement, une cellule d'une seule valeur garde sa ligne et
son motif, et le plafond de 50 vaut pour les cellules du croisement.

Le croisement garde l'ordre des nombres de chaque facteur (`lex.order`,
`.hstat_synth_niveaux()`). Mutant équivalent, documenté : sans
`.hstat_synth_niveaux()`, `interaction()` ordonne déjà un numérique ; seule une
date-heure se grouperait autrement. Le test vérifie chaque cellule contre
`t.test()`, et le module sous les trois modes ; deux mutations attrapées (mode
ignoré, ordre lexical perdu). Les proportions ne prennent pas de facteur : leur
comparaison porte sur les modalités de la variable elle-même.

## Une signature de fonction ne porte pas d'accent (1.71.1)

Signalé à l'écran, au chargement du paquet :

```
Dans gsub("^\\s+", "", signature) :
  unable to translate 'function (items_df, levels_order = NULL, scale_name = "<c3>\u0089chelle") ' to a wide string
```

RStudio déparse la signature de chaque fonction du paquet pour son index de
complétion ; sous Windows, une valeur par défaut accentuée ne se convertit pas
et l'avertissement tombe au chargement. Six fonctions en portaient une
(`hstat_btn_tout`, `hstat_btn_aucun`, `hstat_cap_Y_group`,
`hstat_q_likert_scale`, `hstat_q_or_rr_2x2`, `hstat_synthese_reference`) :
leur défaut vaut `NULL`, et le texte accentué est posé dans le corps — le
comportement ne change pas. Écrire l'accent en `É` ne suffirait pas : la
valeur reste la même chaîne, et c'est elle que le déparsage écrit.

Un test balaie les signatures (`deparse(args(f))`) de toutes les fonctions du
paquet et refuse tout caractère non ASCII ; il échoue quand on remet l'accent.

## Les commentaires d'historique et les bannières disparaissent (1.71.2)

Demandé à l'écran : retirer les commentaires inutiles et garder l'essentiel. Le
raccourcissement automatique des blocs à leur première phrase a été essayé et
abandonné : il retirait le « pourquoi » (la raison d'`allow_local`, la règle
des covariables) et coupait sur « p. ex. ». Sont retirés à la place :

- les phrases d'historique (« ne s'affichent plus ici, à la demande », « le
  défaut que ce bloc corrige, signalé à l'écran ») ;
- les commentaires qui paraphrasent la ligne suivante (« Lire le fichier en
  binaire et encoder en base64 », « Ajout d'un segment ») ;
- les tirets et signes égal des bannières (124 lignes), titre gardé ; un titre
  fusionné à la phrase qui le suivait prend « : » et une minuscule ;
- deux phrases coupées sur « (ex. » par la passe de 1.46.6, complétées.

Vérifié : dans les 20 fichiers R modifiés, la suite des jetons hors
commentaires et le texte des chaînes sont identiques à ceux d'avant.

## La refonte de l'interface (1.72.0)

Demandée à l'écran : appliquer à toute l'application la maquette « HStat —
Refonte UI » (Claude Design, quatre écrans : accueil et analyse, clair et
sombre). La palette et les polices (IBM Plex Sans et Mono, Newsreader) étaient
déjà celles du thème ; l'écart portait sur l'en-tête, la barre latérale, les
cartes et l'absence de page d'accueil.

| Élément | Avant | Après |
|---|---|---|
| En-tête | bandeau bleu d'AdminLTE | blanc ; logo (flacon), version, pastille du jeu chargé, recherche Ctrl K |
| Barre latérale | gris anthracite, liseré bleu | blanche ; entrée active en pastille bleu clair |
| Boîtes | liseré de couleur de 3 px | cartes à 14 px de rayon ; le statut colore l'icône du titre |
| Encadrés (callout) | aplats saturés à texte blanc | fonds doux, texte sombre (contraste AA) |
| Interprétation | encadré à liseré gauche | phrase de verdict en Newsreader italique |
| Thème sombre | partiel, perdu au rechargement | chaque jeton redéfini, choix retenu (`localStorage`) |
| Dégradés en ligne | 35 | 0 (aplats de la palette) |

**Tout passe par les jetons** (`--paper`, `--ink`, `--line`, `--accent-text`…) :
le sombre ne redéfinit que les jetons, et un test exige que `body.hstat-dark`
redéfinisse **chacun** de ceux du clair. Un jeton oublié laisserait un texte
sombre sur fond sombre, sans que rien le signale.

Ce qui n'a **pas** changé, et c'est voulu : la structure du menu (six sections
numérotées, sections repliables), les tailles de texte de la barre latérale
(demandées à l'écran en 1.36.3, gardées par un test), les couleurs de famille
des boutons, les en-têtes pleins (contraste AA vérifié), et le vert des
téléchargements.

### Une page d'accueil, et un en-tête par onglet

`R/mod_accueil.R` est le 20ᵉ module. `HSTAT_PAGES` déclare une entrée par
onglet (section, titre, icône, description) : l'en-tête de chaque page
(`hstat_page_tete()`), la grille des modules de l'accueil et la recherche en
dérivent. Un test confronte la table aux entrées du menu **dans les deux sens**
et exige que le titre soit le libellé du menu, mot pour mot.

L'accueil montre le parcours, la carte du jeu chargé (dimensions, valeurs
manquantes, type de chaque variable) et des analyses **suggérées d'après la
structure** (`hstat_accueil_suggestions()`) : un numérique et un facteur
proposent la comparaison de groupes, des valeurs manquantes le nettoyage, une
date les séries temporelles. Rien n'y est inventé : seule l'étape « Charger »
peut être constatée, les autres restent des destinations sans état — un
« Fait » posé sur « Préparer » serait un faux.

Les phrases suivent le nombre (`.hstat_nb()`) : « 1 variable numérique »,
jamais « variable(s) ». Un test barre le retour de « (s) » sur la page.

### Trois défauts trouvés en vérifiant au navigateur

1. **Une règle sombre sur `.btn-default` effaçait les couleurs de famille.**
   Shiny ajoute `btn-default` à **tout** bouton ; `body.hstat-dark .btn-default`
   (spécificité 0,2,1) l'emportait sur `.btn-success` : en sombre, les boutons
   de test, les téléchargements et « Réinitialiser » devenaient gris. Les jetons
   suffisent ; un test barre le retour de la règle.
2. **Sur téléphone, une colonne flex se réduisait à zéro de large.** La page
   d'accueil sortait un mot par ligne. Mesuré : `display: flex` → 0 px,
   `display: block` → 304 px, dans le même parent. Le conteneur passe en bloc et
   les colonnes flex portent `width: 100%`.
3. **L'en-tête mobile recouvrait le contenu** : AdminLTE plafonne
   `.main-header` à 100 px de haut. Levé sur téléphone, et la barre de commandes
   passe en flex pour que le bouton de menu ne reste pas seul sur sa ligne.

### Îlots clairs en thème sombre

Trois cents fonds clairs sont posés **en ligne** dans les modules. Les réécrire
tous ne tiendrait pas ; `hstat-ui.js` repère, en sombre, les éléments dont le
fond en ligne est clair (luminance > 0,6) et leur pose `hstat-ilot-clair`, qui
garde un texte sombre. L'îlot reste clair, mais il se lit.

### Ce que la sonde a appris

La première session après un redémarrage compile toute l'application : plus de
vingt secondes. Une sonde qui dort six secondes conclut que l'accueil est vide.
On attend ce qu'on veut voir (`waitForSelector`), on ne dort pas — la règle déjà
écrite pour le chargement d'un jeu intégré.

## L'accueil présente l'application, il ne lance rien (1.73.0)

Demandé à l'écran : retravailler l'accueil pour qu'il présente brièvement HStat
sans lancer d'analyse, et retirer « Tous les modules ». Partis avec eux : les
analyses suggérées, la carte du jeu chargé et le parcours à état
(`hstat_accueil_profil()`, `hstat_accueil_suggestions()`,
`hstat_accueil_type()`). La pastille du bandeau dit déjà quel jeu est chargé.

La page compte trois blocs, tous déclarés dans `R/mod_accueil.R` (« Une
analyse en cinq étapes » et le point fort « Session préservée » ont été retirés
à la demande en 1.73.1) :

| Bloc | Source | Lien |
|---|---|---|
| bandeau d'introduction | texte, et quatre chiffres | « Charger des données » (ou « Explorer le jeu chargé »), « Citer HStat » |
| « Ce que couvre HStat » | `HSTAT_ACCUEIL_DOMAINES`, une carte par section du menu 1 à 5 | aucun |
| « Pourquoi HStat » | `HSTAT_ACCUEIL_ATOUTS` | aucun |

Trois décisions, chacune testée :

1. **Aucun chiffre n'est écrit en dur.** Modules (`HSTAT_PAGES`, hors
   chargement et citation), domaines, formats d'image (`HSTAT_FORMATS_IMG`) et
   DPI (`HSTAT_DPI_MAX`) se lisent dans leurs tables ; le nombre de modules de
   chaque domaine se compte sur sa section.
2. **Seuls trois liens** : chargement, exploration du jeu chargé, citation.
   Le test refuse tout autre `data-hstat-aller` sur la page.
3. **Un point fort décrit ce que l'application fait** : conditions
   d'application, formats d'export, bilingue sans connexion, erreurs
   expliquées, séparateur décimal — tous documentés plus
   haut dans ce fichier.

Piège rencontré : `.hstat-atout span` visait aussi la pastille de l'icône,
qui passait en `display: block` et perdait son centrage. Les sélecteurs portent
sur `div > span`.

## Une variable X absente des données n'écrit pas de colonne vide (1.73.1)

Signalé à l'écran : « Error in [[<-.data.frame: le tableau de remplacement a
0 ligne, le tableau remplacé en a 60 », dans `plotData()` (Visualisation).
Après le chargement d'un autre fichier, le sélecteur X garde l'ancien nom le
temps de l'aller-retour, et la remise à zéro a purgé les étiquettes de
niveaux : la branche « facteur sans étiquettes » faisait
`factor(data[[x_var]])` sur une colonne absente, c'est-à-dire un facteur de
longueur nulle écrit dans le tableau.

Tout ce qui lit la variable X de l'onglet passe par
`hstat_cols_pretes(values$filteredData, input$vizXVar)` (la règle « une
sélection survit au jeu de données qu'elle désigne ») : `plotData()`,
`aggregatedData()` — dont le `group_by` levait sur une colonne absente —, les
deux observateurs qui relevaient le type et les niveaux de X (ils écrivaient
des étiquettes vides pour l'ancien nom) et le volcan (X et Y). La variable
périmée attend sa mise à jour (`req`). Présente dans le fichier mais retirée
du regroupement de l'agrégation, X est nommée **avant** le calcul, et la
figure précédente s'efface plutôt que de passer pour la nouvelle. Les
vérifications de X devenues toujours vraies dans `plotData()` sont retirées.

Écarté : geler les sélecteurs au changement de fichier
(`freezeReactiveValue()`). Ils sont reconstruits par `renderUI`, et la garde
par colonne couvre aussi l'agrégation sans dépendre du moment où le
navigateur répond.

Le test reproduit les deux cas, agrégation comprise ; il échoue, sur l'erreur
d'origine, quand on retire la garde.

## Modélisation & prédiction : entraînement, validation, test (1.74.0)

Demandé à l'écran : diviser les données en trois jeux, proposer une division et
laisser l'utilisateur la modifier. Les quatre entraînements de la section 4 —
séries temporelles, Machine Learning, Deep Learning (MLP) et LSTM — passent par
le même socle (`R/utils.R`) :

| Fonction | Rôle |
|---|---|
| `hstat_partition_proposee(n)` | parts proposées d'après la taille (`HSTAT_PARTITION_PROPOSITIONS`) |
| `hstat_partition_parts()` | la proposition, ou la saisie de l'utilisateur contrôlée |
| `hstat_partition_effectifs()` | effectifs de chaque jeu, au moins 2 observations chacun |
| `hstat_partition_indices()` | tirage aléatoire, stratifié par classe, ou blocs dans l'ordre du temps |
| `hstat_partition_ui()` / `hstat_partition_serveur()` | choix, proposition et résumé (parts, effectifs, rôle de chaque jeu) |

| Observations | Proposition |
|---|---|
| moins de 500 | 60 / 20 / 20 |
| 500 à 49 999 | 70 / 15 / 15 |
| 50 000 et plus | 80 / 10 / 10 |

Un petit jeu garde des parts de validation et de test plus grandes, sans quoi
elles ne compteraient que quelques lignes. En mode « Personnalisée »,
l'utilisateur saisit l'entraînement (40 à 90 %) et la validation ; le test
reçoit le reste, et validation et test gardent chacun au moins 5 %. Passer en
personnalisé part de la proposition courante. Les champs `mlSplit`, `dlSplit`,
`tsTestN` et `lstmTestN` sont retirés.

Rôle de chaque jeu, dans chaque module :

- **Machine Learning** : la recherche d'hyperparamètres ajuste sur
  l'entraînement et note sur la validation (glmnet, rpart compris : l'alpha et
  l'élagage se choisissent sur la validation). Les modèles sont **classés sur
  la validation** ; le test donne leur performance, resté à l'écart du réglage
  et du choix. Une cible qualitative est répartie classe par classe, et chaque
  classe garde au moins une observation à l'entraînement.
- **Deep Learning** : la standardisation est apprise sur l'entraînement seul
  (elle l'était sur toutes les lignes). Sous torch, la perte de validation suit
  chaque époque et le réseau rendu est celui de l'époque où elle est minimale
  (arrêt précoce) ; la courbe d'apprentissage porte les deux pertes.
- **Séries temporelles** : trois blocs successifs. Chaque modèle est ajusté sur
  l'entraînement et classé sur sa prévision de la validation, puis réajusté sur
  l'entraînement et la validation réunis et évalué sur sa prévision du test.
- **LSTM** : la partition porte sur les fenêtres, dans l'ordre du temps ; arrêt
  précoce sur la validation, comme le MLP. Le centrage est appris sur la partie
  de la série que voit l'entraînement.

Les tableaux de métriques portent les colonnes Validation et Test
(`hstat_metriques_val_test()`), et l'interprétation nomme les trois effectifs.

Le chemin torch (MLP et LSTM) n'a pas pu être exécuté ici : la bibliothèque
libtorch manque, `install_torch()` étant refusé par le mandataire. Il est
vérifié à l'analyse syntaxique seulement.

Les tests du classement exigent des données où **validation et test ne
rangent pas les modèles dans le même ordre** : sur deux modèles les deux
classements coïncidaient, et un tri sur le test passait l'assertion. Les
graines retenues les font diverger, et la mutation « trier sur le test » fait
échouer les tests du Machine Learning et des séries temporelles.

Sous `R CMD check`, la CI n'installe pas tous les paquets suggérés : le test du
classement en Machine Learning, qui comparait quatre modèles dont kNN et Naïve
Bayes, n'en gardait que deux et échouait. Il compare désormais l'arbre et le
modèle linéaire, livrés avec R (rpart, nnet), sur une graine où leurs
classements de validation et de test divergent (1.74.1).

En CI, glmnet 5.2 (4.1.8 ici) rangeait les deux modèles dans le même ordre sur
la validation et sur le test, et le test échouait sur un code juste (1.74.2).
Il parcourt désormais les graines de partition jusqu'à en trouver une où les
deux classements diffèrent, exige le tri sur la validation à chacune, et échoue
s'il n'en trouve aucune : un tri sur le test ne rendrait jamais de classements
différents. La mutation reste attrapée.

## Modèles séparés, réseau de neurones à profondeur choisie, actualisation automatique (1.75.0)

Demandé à l'écran : séparer la régression logistique de la régression linéaire,
et de même Ridge, Lasso et Elastic-Net ; pouvoir exécuter chaque modèle seul ;
choisir automatiquement le nombre de couches du réseau de neurones tout en
laissant l'utilisateur le fixer ; et que les résultats d'un module s'actualisent
quand on y change un réglage.

### Un modèle par entrée, filtré par la tâche

`.ml_catalog(task)` (`R/mod_ml.R`) porte `lm`, `logit`, `ridge`, `lasso`,
`enet` à la place de `lmglm` et `glmnet`. Le catalogue ne propose que ce qui
s'applique à la tâche lue sur la cible : pas de logistique ni de Naïve Bayes
pour une cible numérique, pas de régression linéaire pour une cible
catégorielle. Changer de cible garde la sélection (`.ml_selection_tache()` : le
linéaire devient logistique et inversement). Un modèle lancé sur la mauvaise
tâche — possible par un message forgé — refuse et dit lequel choisir.

| Modèle | alpha | Ce qu'il rend en plus |
|---|---|---|
| Ridge | 0 | toutes les variables, coefficients rétrécis |
| Lasso | 1 | nombre de variables retenues (coefficients non nuls) |
| Elastic-Net | 0,1 à 0,9 choisi sur la validation, ou saisi | alpha retenu et variables retenues |

lambda reste choisi par validation croisée sur l'entraînement (`cv.glmnet`).
La logistique passe en multinomiale au-delà de deux classes et le dit.

### Chaque modèle s'exécute seul, et ne dépend pas des autres

Un bouton par modèle coché (`mlRun1_<id>`, rendus par `mlRunUn`) l'entraîne
seul ; les résultats des autres sont gardés tant que les données et la
partition n'ont pas changé (`etat`, signature `rlang::hash` de
l'entraînement, de la validation et du test). « Entraîner et comparer » garde
les modèles déjà ajustés sur les mêmes données **et** les mêmes réglages
(signature des hyperparamètres rangée par modèle) : cocher un modèle n'ajuste
que lui, en décocher un le retire. Chaque modèle repart de sa propre graine
(graine choisie + un entier tiré de l'identifiant du modèle, ce que demande la règle
« une graine posée dans une boucle doit varier avec la boucle ») : sans
cela, la forêt aléatoire rendait un autre résultat selon que le Lasso (dont la
validation croisée tire au hasard) avait été lancé avant elle. Le test l'exige,
et la mutation qui retire la graine par modèle échoue ; sur l'arbre seul,
déterministe, elle passait.

`fits()` devient un réactif sur l'état : une erreur de préparation y est rangée
et rendue par `validate()`, parce qu'un `validate()` levé dans un observateur
disparaît sans un mot.

### Le nombre de couches se choisit sur la validation

`hstat_nn_*` (`R/utils.R`) sert le module DL et le réseau du module ML :

| Fonction | Rôle |
|---|---|
| `hstat_nn_ui(ns, prefixe)` | « Nombre de couches cachées » (Automatique, 1 à 5) et « Neurones par couche » (facultatif) |
| `hstat_nn_candidats()` / `hstat_nn_lire()` | une architecture si l'utilisateur la fixe, plusieurs profondeurs sinon |
| `hstat_nn_profondeurs(n)` | 1 couche ; 2 dès 200 lignes d'entraînement ; 3 dès 1000 (`HSTAT_NN_SEUILS_PROFONDEUR`) |
| `hstat_nn_largeurs()` | 2/3 des entrées plus les sorties, divisé par deux à chaque couche ; poids sous n/2 |
| `hstat_nn_selection()` | la plus simple dont l'erreur de validation reste à 2 % de la meilleure |
| `hstat_nn_neuralnet()` | le perceptron neuralnet commun (classification et régression) |

Automatique, chaque profondeur est entraînée et notée sur la validation ; le
module DL affiche le tableau des architectures essayées. Une couche passe par
`nnet` (decay réglé sur la validation), plusieurs par `neuralnet`, entraîné
dans le module ML sur au plus `HSTAT_NN_ML_MAX_N` (3 000) lignes, ce que les
hyperparamètres affichés disent. neuralnet ne converge pas toujours au seuil
de 0,01 en classification : le module ML essaie 0,05 puis 0,1 (`seuils`). Le
champ « Couches cachées » texte du module DL est retiré.

### Actualisation automatique

`www/hstat-relance.js` : un réglage changé dans la boîte d'une analyse déjà
lancée relance cette analyse, 800 ms après la dernière modification.
`HSTAT_RELANCE_AUTO` déclare les boutons d'analyse (motifs d'identifiants sans
le préfixe de module) ; **les boutons qui modifient les données n'y sont pas**
— appliquer un nettoyage, un filtre, remplacer le jeu de travail ne doit jamais
se rejouer seul. La bascule « Actualisation auto » du bandeau l'arrête, et le
choix est retenu (`localStorage`).

Trois règles, chacune nécessaire :

1. **La portée est la boîte du bouton** (`.box`) : changer l'affichage d'un
   graphique, dans une autre boîte, ne réentraîne rien.
2. **Seul un geste de l'utilisateur postérieur à la dernière relance compte.**
   Les mises à jour envoyées par le serveur après un calcul (`updateSelectInput`
   du modèle affiché…) déclenchent aussi `shiny:inputchanged` : sans cette
   garde, elles relanceraient l'analyse en boucle.
3. **Une relance attend que Shiny soit libre** (`shiny-busy`), puis clique le
   dernier bouton cliqué dans la boîte.

Un bouton peut désigner celui à relancer (`data-hstat-relance-cible`) : les
boutons « un seul modèle » désignent « Entraîner et comparer ». Sans cela,
l'actualisation qui suivait un modèle lancé seul ne relançait que lui, et les
autres disparaissaient du tableau dès que les données changeaient — vu au
navigateur, sur la capture du tableau réduit au seul Lasso.

Vérifié au navigateur sur iris : le catalogue d'une cible numérique ne propose
ni logistique ni Naïve Bayes ; un modèle coché puis lancé seul s'ajoute au
tableau ; changer la graine actualise le tableau sans clic ; bascule éteinte,
il ne bouge pas. Un test exige que chaque motif désigne un bouton réel et
qu'aucun bouton qui modifie les données ne corresponde.

### Plusieurs modèles d'un coup : celui qui ne s'applique pas est écarté (1.76.0)

Demandé à l'écran : exécuter ensemble plusieurs modèles pour désigner le
meilleur sur les métriques, et, quand les variables choisies ne se prêtent pas
à un modèle, exécuter les autres sans lui.

`.ml_inapplicable(id, p)` (`R/mod_ml.R`) dit, **avant** tout ajustement,
pourquoi un modèle ne s'applique pas : mauvaise tâche (linéaire sur une cible
catégorielle, logistique ou Naïve Bayes sur une cible numérique), paquet absent
(`.ml_paquets()`), arbre CART devant une cible multi-classe et une variable à
trop de modalités. Le modèle est retiré du lot, les autres s'exécutent, et il
est **nommé** avec sa raison : une notification au lancement et un encadré sous
le tableau de comparaison (`mlExclus`). Il n'occupe plus une ligne « Échec » du
tableau, qui ne compare que des modèles ajustés. Quand aucun modèle choisi ne
s'applique, la comparaison le dit au lieu d'afficher un tableau vide. Les
gardes dans `fit_ml()` restent : la fonction peut être appelée autrement.

### Revue 1.76.1 : neuf points sur le lot 1.75–1.76

Revue de code sur toute l'application, chaque point gardé par un test ou
vérifié :

1. **Le réseau de neurones automatique pouvait figer le processus partagé.**
   Le decay se réglait par trois ajustements sur **tout** l'entraînement
   (jusqu'à 200 000 lignes), et le module DL entraînait chaque profondeur sur
   tout l'entraînement. Profondeurs et decay se comparent désormais sur
   `HSTAT_NN_ESSAI_N` (2 000) lignes ; seule l'architecture retenue voit tout
   l'entraînement (une couche) ou `HSTAT_NN_ML_MAX_N` (3 000) lignes (plusieurs,
   neuralnet). Le test compte les ajustements `nnet` : trois sur l'échantillon,
   un seul sur tout l'entraînement — la mutation qui règle sur tout échoue.
2. **Plafond de poids.** `nnet` refusait en anglais (« too many weights ») un
   réseau large ; `HSTAT_NN_POIDS_MAX` (20 000) borne les largeurs proposées, et
   `hstat_nn_filtrer()` écarte et **nomme** une architecture saisie trop lourde.
3. **Une architecture en échec n'était pas nommée**, et le texte annonçait une
   comparaison qui n'avait pas eu lieu (sans neuralnet, toutes les profondes
   échouaient). Elles sont écartées d'avance sans neuralnet, les échecs sont
   cités dans le diagnostic d'ajustement (ML) ou dans la colonne « Motif de
   l'échec » (DL), et le compte ne porte que sur les architectures entraînées.
4. **`test[A-Z]…` attrapait aussi le bouton radio `testType`** : changer le
   type de comparaisons ne relançait rien. Le script ignore désormais un
   changement seulement s'il vient d'un vrai bouton (`.action-button`), pas
   d'après l'identifiant.
5. **Le geste se rattache à sa boîte** : un clic dans une autre boîte ou un
   autre onglet ne fait plus passer une mise à jour du serveur pour un réglage
   de l'utilisateur. Les listes et calendriers posés hors de la boîte comptent.
6. **Un échec mis en cache ne se retentait jamais** ; ne sont gardés que les
   modèles réussis.
7. **Un modèle lancé seul gardait des résultats aux réglages antérieurs**, ou
   de modèles décochés, classés à côté de lui. Ils sont retirés.
8. **Les noms de modèles écartés restaient en français** dans l'interface
   anglaise : ils passent par `tr()`.
9. **Une prédiction qui échoue sur la validation** emportait les autres
   architectures du module DL : elle est gardée comme un échec d'entraînement.

Le test de l'arbre CART sur une variable à trop de modalités attendait un refus
*dans* le tableau de comparaison ; l'arbre est désormais écarté avant tout
ajustement. Il est lancé avec la logistique et exige l'exclusion nommée, et que
la logistique tourne (1.76.2).

### Simplification 1.76.3 : le lot ML / DL / actualisation allégé

Quatre relectures (réutilisation, simplification, efficacité, profondeur) du lot
1.75–1.76. Appliqué :

- **Une seule boucle d'architectures** : `hstat_nn_essayer()` (`R/utils.R`)
  entraîne chaque candidat, nomme les échecs et retient l'indice ; le ML et le
  DL l'appellent tous deux. `tune_score` (copie de `hstat_nn_erreur`) est
  retiré.
- **Un réglage changé ne réajuste que son modèle** : `.ML_REGLAGES` déclare
  les réglages lus par chaque modèle, et la signature gardée avec un résultat
  ne porte que sur eux (et `hpAuto`). Avant, changer k des voisins réajustait
  la forêt, le boosting et le réseau.
- **La graine d'un modèle vient de son identifiant**, plus de son rang : insérer
  un modèle dans le catalogue ne change plus les résultats des suivants.
- **Un réseau profond n'est plus entraîné deux fois** quand l'échantillon de
  comparaison est déjà tout l'entraînement, ni comparé quand il est seul.
- **Un réseau neuralnet ne garde que ses poids** : l'objet rendu par le paquet
  porte quatre à cinq copies des données d'entraînement, que la session gardait.
- **Les données préparées sont partagées** par les modèles gardés et le nouveau.
- `.ml_label()`, `hstat_garder_choix()` pour la sélection par tâche,
  `hstat_pkg_manquant()` pour neuralnet absent, la notification redondante avec
  l'encadré des modèles écartés retirée, arguments morts et seuils de profondeur
  inatteignables retirés, commentaires qui paraphrasaient le code retirés.

Écarté, et pourquoi : une table déclarative par modèle (tâches, paquets,
gardes) qui remplacerait `.ml_catalog`, `.ml_inapplicable` et les gardes de
`fit_ml` — la fonction peut être appelée hors du lanceur ; un marqueur
`data-hstat-relance` sur les boutons au lieu de `HSTAT_RELANCE_AUTO`, et des
événements natifs au lieu de `shiny:inputchanged` — refonte de l'actualisation,
pour un lot à part ; retirer les entraînements longs de l'actualisation
automatique — c'est ce qui a été demandé ; même moteur pour toutes les
profondeurs du réseau — change les résultats.

Le test du lancement par modèle attendait qu'un réglage changé réajuste tout ;
il exige désormais que `hpCp` ne réajuste que l'arbre, et que `hpAuto`, lu par
tous, les réajuste tous (1.76.4).

### Revue 1.76.5 : dix points de la première revue programmée

Première passe de la revue toutes les deux heures. Chaque point est gardé par
un test, et deux mutations (tâche lue sur toute la colonne, exclusions perdues
au lancement d'un modèle seul) sont attrapées.

1. **Une graine hors de la plage des entiers faisait échouer chaque modèle** :
   `as.integer(3e9)` vaut `NA`, et `set.seed(NA)` lève. `hstat_graine()`
   (`R/utils.R`) la ramène dans la plage ; elle sert au ML, au DL et au
   décalage propre à chaque modèle. La graine effective est exportée.
2. **L'interprétation annonçait « recherche automatique » sous des réglages
   saisis** : Ridge, Lasso, Elastic-Net et le réseau écrivent leurs
   hyperparamètres dans les deux modes. Le résultat porte `auto`, et le mode
   manuel dit « Réglages saisis : … ».
3. **La tâche se lit sur les lignes complètes**, celles que l'entraînement
   verra (`tache()`), et la liste des modèles suit aussi un changement de
   données ou de prédicteurs, plus seulement de cible. Une cible à 30 valeurs
   dont 6 sur les lignes complètes proposait la régression linéaire, aussitôt
   écartée au lancement.
4. **Un modèle lancé seul effaçait l'encadré des modèles écartés** ; ceux qui
   restent cochés y restent.
5. **Changer d'onglet dans une boîte relançait son analyse** : les entrées de
   navigation (`.nav`, `.shiny-tab-input`) ne comptent plus comme réglage.
6. **CLAUDE.md** annonçait 5 000 lignes pour `HSTAT_NN_ML_MAX_N`, qui vaut
   3 000.
7. **Un réseau profond se pèse avec une sortie par classe** : neuralnet en pose
   deux à deux classes, là où nnet n'en pose qu'une
   (`hstat_nn_filtrer(n_sorties_profond =)`).
8. **`hstat_nn_neuralnet()` gardait la matrice des cibles et la formule** dans
   la fermeture de prédiction ; elles sont retirées avec les données.
9. **Des neurones saisis hors bornes étaient ignorés sans un mot** : la note
   les nomme (`hstat_nn_candidats()$notes`), dans le ML et le DL.

### Revue de sécurité 1.76.6 : quatre entraînements qui figeaient le processus partagé

Première revue de sécurité programmée. Elle contredit une ligne de l'audit
1.15.2 (« les modèles ML, DL et le clustering sont déjà plafonnés ») :
`HSTAT_ML_MAX_N` borne les lignes, pas le travail de neuralnet ni de libsvm.
Les quatre cas passent par l'interface normale ou par un message forgé, et
bloquent toutes les sessions.

| Cas | Mesure | Remède |
|---|---|---|
| neuralnet du DL sur tout l'entraînement | 20 000 lignes, réseau 21-10 : plus de 17 min, interrompu | entraîné sur au plus `HSTAT_NN_ML_MAX_N` (3 000) lignes, et on le dit |
| neuralnet profond, plafond de poids seul | 5 × 60 neurones : ~2 h par seuil | `HSTAT_NN_TRAVAIL_MAX` (lignes × poids × itérations, ~1 min) borne les itérations, partagées entre les seuils |
| SVM, C borné par le bas seulement | C = 1e4 sur 5 000 lignes : plus de 20 min | C ≤ 100 (le maximum du champ), entraînement sur au plus `HSTAT_SVM_MAX_N` (5 000) lignes |
| fenêtre du LSTM sans plafond serveur | `lstmLook` = 1e6 : matrice de fenêtres de l'ordre du Go | `hstat_borne_client(input$lstmLook, 12, 2, 200)` |

Mesuré avant de choisir les plafonds : C = 1 000 sur 3 000 lignes prend 16 s,
C = 100 sur 2 000 lignes 1,4 s. Un réseau qui n'a pas convergé dans le budget
le dit (« le plafond imposé par la taille du réseau et des données ») plutôt
que de demander plus d'itérations. Un vecteur de neurones forgé passe par les
mêmes bornes que la saisie. En mode manuel, le SVM affiche le C réellement
employé.

Écarté : retirer les entraînements de l'actualisation automatique. Ils sont
désormais bornés, et c'est ce qui a été demandé.

La borne du C du SVM s'écrit en chiffre (`hstat_borne_client(input$hpCost,
1, 0.01, 100)`) : le test qui confronte chaque borne à son champ l'évalue
hors du module, où une constante du module n'existe pas. Et la graine propre
à chaque modèle se calcule dans l'appel à `set.seed()` : le balayage des
graines lit la variable de boucle sur cette ligne-là (1.76.7).

## Visualisation : le panneau des paramètres suit l'ordre du travail (1.77.0)

Demandé à l'écran : « Variable(s) à Visualiser » et « Type de Graphique »
viennent juste sous « Sélection des Variables ». On choisit X, puis Y, puis la
figure ; les réglages de mise en forme (étiquettes, ordre des catégories,
dates), les variables supplémentaires et l'agrégation suivent.

Les huit encadrés prennent chacun une teinte de `HSTAT_OPT_TEINTES`, **dans
l'ordre du cercle chromatique** : bleu, indigo, violet, magenta, rouge,
orange, ocre, vert. Ils portaient huit couleurs de huit familles différentes
(gris, vert pomme, rose, bleu ciel…), sans lien entre elles. Les sous-encadrés
prennent la teinte de leur section. Le test lit l'ordre des titres et la suite
des teintes dans le source.

## Seuils d'efficacité : une moyenne contre une valeur seuil (1.77.0)

Demandé à l'écran : en plus des efficacités, comparer la **moyenne** d'une
mesure à une valeur seuil — un pH eau dont la référence moyenne est 5,5. La
boîte « Moyennes comparées à une valeur seuil » lit le fichier chargé, pas le
tableau des efficacités.

`hstat_moyenne_seuil()` (`R/mod_threshold.R`) rend une ligne par modalité :
effectif, moyenne, écart-type, erreur-type, IC à 95 %, écart au seuil (absolu
et relatif), position, conformité, part des observations conformes, et le test
t de la moyenne contre le seuil. `hstat_moyenne_seuil_figure()` trace les
moyennes en barres ou en points, avec la barre d'erreur choisie et le trait du
seuil nommé.

Quatre décisions, chacune testée :

1. **Le sens se déclare** (`HSTAT_SEUIL_SENS`) : « atteindre le seuil » (pH
   minimal), « rester sous le seuil » (teneur maximale admise), ou sans sens —
   la colonne de conformité disparaît alors, et l'on lit la part au-dessus.
2. **La conformité se juge sur la moyenne, et la part d'observations conformes
   l'accompagne** : une moyenne conforme peut cacher un tiers de parcelles
   sous le seuil.
3. **Des valeurs toutes identiques n'ont pas de test** : la ligne le dit, elle
   ne porte pas de p.
4. **Une ligne sans valeur ou sans modalité est écartée et comptée.**

Les couleurs viennent du navigateur : un code qui n'est pas hexadécimal
retombe sur le défaut (`.hstat_couleur_hex()`), et les décimales sont bornées
côté serveur.

## ACP : une couleur par individu sur le biplot (1.78.0)

Signalé à l'écran, capture à l'appui : sur le biplot coloré par cos² ou par
saturation, ce sont les variables qui portent le dégradé, et les individus
sortaient en gris clair — « Forêt », « Jachère », « Cultures » se lisaient à
peine. « Couleur des individus (biplot) » (`pcaIndCouleur`,
`HSTAT_PCA_COULEUR_IND`) donne désormais une couleur à chaque individu par
défaut, point et nom de la même teinte ; « Gris (neutre) » rend l'image
d'avant. Le réglage n'apparaît que sur un biplot dont les variables portent le
dégradé : coloré par contribution, ce sont les individus qui le portent.

`hstat_colorer_individus()` (`R/utils.R`) reconnaît les couches des individus
à leurs **noms** (colonne `name` des données de la couche), jamais à leur rang
ni à leur nombre de lignes, et pose la couleur en **valeur fixe**
(`aes_params`) : aucune échelle n'est ajoutée, si bien que le dégradé des
variables garde la sienne et sa légende. Les teintes sont celles de ggplot2
(`hstat_couleurs_series()`), assombries jusqu'à 4,5:1 sur fond blanc
(`hstat_couleur_lisible()`) pour que le nom se lise. Le test lit les couleurs
sur la figure construite ; une mutation qui pose la même couleur partout le
fait échouer.

## Revue 1.78.1 : un graphique d'ACP tracé depuis un résultat absent

Signalé à l'écran : « erreur d'évaluation de l'argument 'x' lors de la
sélection d'une méthode pour la fonction 'rowMeans' : argument non numérique »,
non traduit, sous le graphique de l'ACP. Après un calcul qui échoue (une
variable qualitative glissée parmi les variables, une colonne constante),
`pcaResultReactive()` vaut `NULL`, mais le rendu n'était gardé que par
`values$pcaResult`, rempli par le calcul précédent : `createPcaPlot(NULL)`
appelait `rowMeans()` sur rien. Le rendu exige désormais le résultat lui-même,
`createPcaPlot()` refuse un résultat absent par une phrase traduite
(`hstat_refus`), et les deux graphiques de la HCPC, qui en dépendent, sont
gardés de même. Cinq téléchargements d'image multivariés (ACP, dendrogramme et
carte HCPC, individus et variables AFD) construisent leur figure sous
`tryCatch` : une erreur y donne l'image de secours, jamais la page d'erreur HTML
sous un nom `.png`. Le test monte le vrai serveur et fait échouer le calcul.

Le second message du même signalement,
`unable to translate 'function (items_df, …, scale_name = "<c3>\u0089chelle")'`,
vient d'une version **installée** antérieure à 1.71.1 : aucune signature du
paquet ne porte plus d'accent (le test qui balaie les signatures le garde). Il
disparaît en réinstallant le paquet dans une session R neuve.

Trois points dans la boîte « Moyennes comparées à une valeur seuil » :

- **Sans sens imposé, les couleurs choisies ne faisaient rien** : la figure
  colorait au-dessus et au-dessous avec deux couleurs écrites en dur. Les deux
  sélecteurs colorent désormais « conforme, ou au-dessus du seuil » et « non
  conforme, ou au-dessous ».
- **La variable mesurée était offerte comme modalités comparées** dès qu'elle
  porte 30 valeurs distinctes ou moins ; la choisir rendait en silence la
  moyenne d'ensemble. Elle est retirée des choix.
- **Une colonne d'identifiants figeait le processus partagé** : une t et une
  barre par valeur, 26 s mesurées pour 20 000 valeurs. Au-delà de
  `HSTAT_REF_MODALITES_MAX` (50) modalités, refus nommé, comme la comparaison à
  une norme.

## Le thème clair n'est plus un blanc pur (1.78.2)

Demandé à l'écran : le fond blanc fatiguait les yeux. Les jetons du thème clair
s'adoucissent, au plus près du fond de shinydashboard (#ecf0f5) :

| Jeton | Avant | Après |
|---|---|---|
| `--bg` (fond de page) | #f3f5f8 | #e8ecf1 |
| `--paper` (cartes, en-tête, barre latérale) | #ffffff | #f7f8fa |
| `--panel`, `--stripe` | #f8fafc, #f7f9fc | #eff2f6, #f0f3f7 |
| `--line`, `--line2` | #e7eaf0, #d4dae2 | #dce1e8, #c9d0da |

Le contraste reste AA partout : `--ink3` vaut 4,57:1 sur le fond le plus
sombre (#e8ecf1), `--ok` 4,67:1.

Une trentaine de blocs posent `background: white` (ou #fff, #fafafa) en ligne
dans les modules. Les réécrire un à un oublierait le suivant : `hstat-ui.js`
marque en thème clair tout fond **posé en ligne** de luminance > 0,94
(`hstat-ilot-blanc`), et la feuille de style lui donne `var(--paper)` avec
`!important`, la seule déclaration qui l'emporte sur un style en ligne. La
luminance se lit sur `el.style` et non sur le style calculé : sinon un îlot
déjà adouci se lirait comme une teinte voulue. Un fond teinté (#f0f8ff,
#e8f4fd…) reste tel quel. En sombre, ces blocs repassent en îlots clairs comme
avant. Les figures, elles, gardent leur fond blanc : c'est celui de l'export.

### Deux défauts trouvés en parcourant l'application

Les 24 onglets ouverts au navigateur, chaque bouton d'action cliqué, puis de
vraies analyses lancées (ANOVA, Kruskal-Wallis, Welch, ART, post-hoc, ACP,
DL50, ML, rendement, seuils, diversité, sélection génétique) : aucune sortie en
erreur, aucune session perdue. Deux défauts :

1. **Visualisation proposait la 2ᵉ colonne en Y**, quelle qu'elle soit. Sur un
   fichier d'essai c'est souvent un facteur (« Bloc ») : la première figure
   était un nuage sans échelle, et une notification d'erreur apparaissait avant
   tout choix. `hstat_viz_y_defaut()` propose la première colonne numérique qui
   n'est pas X, et la 2ᵉ colonne seulement s'il n'y en a aucune.
2. **« Copier dans le presse-papiers » (Citer HStat)** laissait une promesse
   rejetée sans gestionnaire quand le navigateur refuse l'accès : erreur de
   page, et rien de copié. Le refus retombe sur `execCommand('copy')`.

Piège du pilote, à ne pas reprendre : une fenêtre modale laissée ouverte rend
**tous** les clics suivants « non cliquables » — 36 boutons de Tests l'ont été
pour une seule fenêtre ouverte dans Visualisation. Le pilote la referme après
chaque clic. Et les entrées du menu sont repliées par défaut : on y navigue par
`jQuery(a).trigger('click')`, comme le fait l'application.

## Lancer et piloter l'application : le skill `run-hstat` (1.78.3)

`.claude/skills/run-hstat/` met en commun ce que les parcours au navigateur
recopiaient d'un lot à l'autre dans le dossier de travail :

| Fichier | Rôle |
|---|---|
| `install-deps.sh` | R et ~90 paquets par apt, puis le miroir CRAN de GitHub dans l'ordre des dépendances, versions épinglées pour R 4.3 |
| `serve.sh` | lance l'application depuis les sources en arrière-plan, attend que la page réponde |
| `driver.js` | pilote Playwright : `tour` (onglets, `--click`), `analyses` (analyses réelles), `eval` ; code de sortie 1 sur une erreur |
| `essai.csv` | jeu d'essai de 72 lignes, valeurs manquantes et nom de colonne hostile compris |

Deux points qui ne se voient qu'à l'usage, tous deux dans le pilote :

1. **Un « ok » doit dire ce qu'il a fait.** La tournée `--click` rapporte le
   nombre de boutons cliqués : sans lui, un onglet dont les boutons vivent dans
   un sous-onglet masqué rendait « 0 défaut » sur zéro clic.
2. **Un essai automatique n'envoie pas de statistiques de diffusion** : le
   pilote intercepte les requêtes vers GoatCounter, que le mandataire refuse de
   toute façon (erreur de console à chaque page).

Le skill est hors du paquet (`.Rbuildignore` écarte `.claude`), et l'arbre du
README le décrit fichier par fichier.

## Le thème clair baisse encore d'éclat (1.78.4)

Demandé à l'écran : le fond blanc restait trop agressif. Mesuré au navigateur, le
fond des cartes (`--paper`, #f7f8fa, luminance relative 0,94) couvrait plus de
80 % de l'écran. Les surfaces descendent toutes sous 0,88 :

| Jeton | 1.78.3 | 1.78.4 |
|---|---|---|
| `--bg` | #e8ecf1 | #dde1e7 |
| `--paper` | #f7f8fa (0,94) | #eceef2 (0,85) |
| `--panel`, `--stripe` | #eff2f6, #f0f3f7 | #e4e7ec, #e6e9ee |
| `--line`, `--line2` | #dce1e8, #c9d0da | #cdd3dc, #b9c1cc |

Les teintes douces (`--*-soft`) suivent, et quatre couleurs de texte
s'assombrissent pour garder l'AA sur les fonds plus sombres : `--ink2`, `--ink3`,
`--ok` / `--mixte`, `--quali` (texte et teinte douce compris).

Deux sources de clair restaient hors des jetons :

1. **Les teintes posées en ligne** dans les modules (#e8f4fd…) sont plus claires
   que les cartes. `hstat-ui.js` marque `hstat-ilot-teinte` celles de luminance
   comprise entre 0,86 et 0,94, assombries par `filter: brightness(.93)` : la
   couleur reste, l'éclat baisse. Au-delà de 0,94, le blanc prend toujours le fond
   des cartes.
2. **Les figures** ont un fond blanc, celui de l'export. Il est atténué **à l'écran
   seulement** (`brightness(.94)` sur `.shiny-plot-output img` et
   `.js-plotly-plot`) ; le fichier téléchargé reste blanc. Une figure dans une
   teinte déjà assombrie ne l'est pas deux fois.

Le test borne la luminance des quatre fonds (< 0,88), garde l'AA de chaque texte
sur chaque fond et sur sa teinte douce ; il échoue quand on remet l'ancien
`--paper`.

## HCPC : le dendrogramme et la carte lisent les mêmes groupes (1.78.5)

Signalé à l'écran, captures à l'appui : le petit groupe était rouge sur le
dendrogramme et bleu sur la carte. Trois causes, chacune corrigée :

1. **L'ordre de la palette.** `fviz_dend` donne la 1re couleur à la branche de
   **gauche** ; `fviz_cluster` donne la couleur i à la **classe i**, que HCPC
   numérote par le centre des groupes sur l'axe 1. `hstat_hcpc_groupes_dendro()`
   (`R/utils.R`) relit la coupe de l'arbre, la numérote comme HCPC et rend
   l'ordre des classes de gauche à droite (`gauche_droite`) : le dendrogramme
   prend `couleurs[gauche_droite]`.
2. **Les rectangles avaient une troisième palette** (`rect_border = "jco"`).
   `fviz_dend` n'accepte pour eux qu'une couleur ou un nom de palette — un
   vecteur fait lever `if (color == "cluster")`. `hstat_dend_rect_couleurs()`
   pose ensuite les couleurs, de gauche à droite, sur la couche `GeomRect`.
3. **La consolidation** (`consol = TRUE`, défaut de HCPC) déplace des individus
   après la coupe : la carte montrait la partition consolidée, le dendrogramme
   celle d'avant (7 individus sur 156 dans l'essai). Elle devient une case,
   « Consolider les classes par k-means », **décochée** ; cochée, la légende du
   dendrogramme dit combien d'individus changent de classe sur la carte (chaque
   groupe de l'arbre y prend alors la classe majoritaire de ses individus).

Au-delà de `HSTAT_DIST_MAX_N`, les feuilles sont les centres de la
pré-partition k-means (`kk`) : la légende le dit, et le seuil d'éclaircissement
des étiquettes se compte sur les feuilles (`length(tree$order)`), plus sur les
individus. La légende du
dendrogramme revient à la ligne : plus longue que la figure, elle était rognée à
gauche.

Le test monte le serveur et compare, sur la figure construite, la couleur de
chaque feuille et de chaque rectangle à celle de sa classe sur la carte ; il
échoue quand la palette reprend l'ordre des numéros, et quand on retire le
recoloriage des rectangles. Les deux téléchargements d'image passent par les
mêmes fonctions.

### Le nombre de clusters n'a pas de plafond fixe (1.78.6)

Demandé à l'écran : selon les études, il faut parfois bien plus de dix groupes.
Le champ « Nombre de clusters » perd son `max = 10`, et `HCPC()` reçoit `max`
au moins égal au nombre demandé (il limite sinon ses classes à 10 ou n/2).
`hstat_hcpc_nb_classes()` (`R/utils.R`) garde la seule borne réelle : une
partition de n éléments a au plus n − 1 classes — n individus, ou n centres de
la pré-partition k-means. Un nombre ramené à cette borne est annoncé.

Le test de la règle « une borne serveur reprend celle du champ » ne s'applique
plus à ce champ : il n'a pas de plafond, et la lecture passe par l'aide. Vérifié
au navigateur à 25 groupes, dendrogramme et carte concordants.

### Le nombre de groupes se détermine aussi par la méthode de Ward (1.79.0)

Demandé à l'écran. « Nombre de groupes » offre deux choix : **Nombre choisi**
(le champ, défaut) ou **Méthode de Ward (saut d'inertie)**. Le second retient,
entre 2 et le « Nombre maximal de groupes examinés » (10 par défaut, sans
plafond fixe), le k qui minimise
intra(k) / intra(k − 1) : la fusion suivante ferait le plus grand saut
d'inertie intra-classe.

**Le critère se calcule dans HStat, jamais par `nb.clust = -1`.** C'est la CI
qui l'a montré : sous FactoMineR 2.18 (dont `HCPC()` emploie l'indice de
Krzanowski-Lai plutôt que le rapport des inerties), `nb.clust = -1` retenait
**6** groupes sur un jeu qui en porte nettement 3, alors que la même version
installée ici en retenait 3. Le choix automatique dépend donc de plus que la
version : la « méthode de Ward » ne doit pas lui être confiée. `hstat_hcpc_ward_k()`
(`R/utils.R`) lit les inerties intra-classes de HCPC (`call$t$within`, qui ne
dépendent que de l'arbre de Ward), choisit k, puis HCPC est relancée avec ce
nombre — une seule fois de plus, et seulement si k ou la consolidation
l'exigent.

Le résultat porte `attr(, "hstat_ward_max")` : le dendrogramme l'écrit en
sous-titre, une notification annonce le nombre retenu. Le graphique des
hauteurs de fusion prend la même fonction pour sa « coupure suggérée » ; il
prenait `which.max(diff(hauteurs))`, des sauts négatifs puisque les hauteurs
décroissent, donc le plus petit saut.

Le test pose trois groupes nets, saisit 6 dans le champ du nombre fixe et exige
3 en mode Ward, recalcule le critère à part, et vérifie que la coupure suggérée
des hauteurs est la même ; repasser en « Nombre choisi » rend 6 groupes. La
mutation qui ignore le mode Ward le fait échouer.

Une assertion de 1.78.5 cherchait `consol = consol)` dans le source : l'appel
continue depuis 1.78.6 (`min = 2, max = …`), et la CI l'a signalée. Elle porte
désormais sur l'appel `lancer(nbclust, consol)` (1.79.1). Le calcul du critère
dans HStat, et le test qui exige qu'aucun `nb.clust = -1` ne revienne, datent de
1.79.2.

## Tests statistiques : chaque test porte sa taille d'effet et son interprétation (1.80.0)

Demandé à l'écran. La p-value dit si un écart est **détectable**, la taille
d'effet s'il **compte en pratique** : un essai de cinq cents parcelles rend
significatif un écart sans portée, un essai de six parcelles laisse passer un
grand effet. Chaque ligne du tableau des résultats porte désormais quatre
colonnes — `Taille_effet`, `IC_effet`, `Mesure_effet`, `Interpretation_effet`.

`HSTAT_EFFET_MESURES` (`R/utils.R`) déclare, une fois, chaque mesure, ses trois
seuils (petit, moyen, grand) et sa source ; `HSTAT_POW_REPERES` du calcul de
puissance en est un sous-ensemble — il a quitté `R/mod_design.R`, les modules
se chargeant avant le socle, et ses valeurs ne changent pas.

| Test | Mesure | Seuils | Source |
|---|---|---|---|
| t de Student, t de Welch | d de Cohen (écart-type commun ; moyenne des variances pour Welch), IC de Hedges & Olkin | 0,2 / 0,5 / 0,8 | Cohen (1988) |
| t apparié | dz | 0,2 / 0,5 / 0,8 | Cohen (1988) |
| Wilcoxon, Wilcoxon apparié, Wilcoxon signé | r = Z / √N (ex aequo corrigés) | 0,1 / 0,3 / 0,5 | Rosenthal (1991) |
| ANOVA | η² (un effet), η² partiel (plusieurs) | 0,01 / 0,06 / 0,14 | Cohen (1988), Richardson (2011) |
| ANOVA de Welch | ω² estimé depuis F | idem | Kirk (1996) |
| Kruskal-Wallis | η²(H) = (H − k + 1)/(n − k) | idem | Tomczak & Tomczak (2014) |
| Scheirer-Ray-Hare | η² sur les rangs, H / ddl total | idem | — |
| ART-ANOVA, mesures répétées | η² partiel depuis F et ses ddl | idem | — |
| Friedman | W de Kendall = χ² / (n(k − 1)) | 0,1 / 0,3 / 0,5 | Tomczak & Tomczak (2014) |
| chi² d'adéquation | w de Cohen = √(χ²/N) | 0,1 / 0,3 / 0,5 | Cohen (1988) |
| régression linéaire | f² = R² / (1 − R²) | 0,02 / 0,15 / 0,35 | Cohen (1988) |
| norme : t, z ; proportions | d ; h de Cohen | 0,2 / 0,5 / 0,8 | Cohen (1988) |

Quatre décisions, chacune testée :

1. **L'interprétation croise la classe et le verdict** (`hstat_p_verdict()`) :
   significatif et négligeable, c'est l'effectif qui rend l'écart détectable ;
   non significatif mais moyen ou grand, l'échantillon manque probablement de
   puissance. Une p non calculable — et le TOST, où un p petit conclut à
   l'équivalence — ne donne que la classe. Quatre phrases de base et six
   phrases de suite, écrites entières : « petit » ou « moyen » seuls n'entrent
   pas au dictionnaire.
2. **Sous une correction des p-values** (comparaison à une norme par
   modalité), l'interprétation de l'effet est réécrite sur la p corrigée,
   comme celle du test.
3. **Une mesure sans repères publiés** (rapport de variances, rapport de taux)
   garde sa valeur et son nom, sans classe : on n'invente pas de seuil. Un
   odds-ratio inférieur à 1 se lit par son inverse.
4. **Une ligne d'échec n'a pas de taille d'effet** : les lignes s'empilent par
   `hstat_lier_lignes()`, qui comble de NA les colonnes absentes — `rbind()`
   aurait levé sur deux lignes de colonnes différentes, et emporté le tableau.

Les repères de lecture (`hstat_effet_reperes()`) sont dans un bloc repliable
sous le tableau des résultats. Les calculateurs sont confrontés à leurs
références : d contre la formule, |r| contre `qnorm(p/2)/√N` de `wilcox.test`,
η² partiel contre les sommes de carrés d'`aov`, η²(H) contre `kruskal.test`,
W contre `friedman.test`. Deux mutations (verdict ignoré, odds-ratio non
inversé) sont attrapées.

Le test du module saute sans `car` (1.80.1) : le test t appelle
`car::leveneTest`, et sans lui il rend sa ligne d'échec, sans taille d'effet.
`R CMD check` ne l'installe pas.

## Visualisation : le graphique en radar (1.81.0)

Demandé à l'écran : un radar dans « Visualisation des données », les groupes
superposés avec une légende pour une comparaison rapide jusqu'à 7, côte à côte
au-delà, et une standardisation des variables quand elles ne sont pas dans la
même unité. **« 7 au maximum » porte sur les groupes** (les polygones) : au-delà
de sept, des polygones superposés ne se lisent plus. Le nombre de variables, lui,
n'est pas plafonné ; il en faut trois au moins, une par axe.

Le calcul vit dans le socle (`R/utils.R`), le module ne fait que lire :

| Fonction | Rôle |
|---|---|
| `hstat_radar_donnees()` | standardise, résume par groupe (moyenne ou médiane), choisit la disposition, dit ce qu'il a fait (`attr(, "radar")$notes`) |
| `hstat_radar_groupes()` | reprend les noms et l'ordre choisis pour l'axe X de l'onglet |
| `hstat_radar_plot()` | construit le radar en coordonnées cartésiennes : anneaux, rayons, polygones, facettes côte à côte |
| `hstat_radar_theme()` | retire axes, grille et fond, et la légende côte à côte |

| Standardisation | Calcul | Échelle radiale |
|---|---|---|
| aucune | unités d'origine | celle des données |
| min-max | (x − min) / (max − min) | **0 à 1, fixe** |
| score z | (x − moyenne) / écart-type | celle des données |
| % du maximum | 100 · x / max\|x\| | jusqu'à 100 |

Quatre décisions, chacune testée :

1. **La standardisation porte sur toutes les observations**, avant le résumé par
   groupe : standardiser des moyennes de groupe effacerait la dispersion que les
   groupes partagent. Une variable constante n'a pas d'écart à standardiser, et
   c'est dit.
2. **Sans standardisation, un écart d'ordre de grandeur se signale** (une décade
   entre les médianes) : la plus grande variable écrase les autres sur un axe
   commun.
3. **La disposition automatique bascule à 8 groupes**, et une superposition
   demandée au-delà de 7 retombe côte à côte en le disant. Côte à côte, chaque
   radar a son titre de facette et la légende disparaît.
4. **L'échelle min-max est fixe**, 0 à 1 : calée sur les données, un groupe
   dominant à 0,6 aurait paru toucher le bord.

Le radar lit les données **filtrées**, pas la préparation du graphique, qui
pivote les Y. Il prend les noms et l'ordre de l'éditeur de l'axe X ; deux noms
identiques gardent ceux d'origine, sinon deux groupes se fondraient en un
polygone. « Écrire les valeurs » porte les résumés en unités d'origine, même sur
un axe standardisé. Quatre mutations sont attrapées (frontière des 7 groupes,
résumé ignoré, noms de l'axe X ignorés, échelle min-max calée sur les données).

Piège rencontré : `hstat_refus()` construit la condition, il ne la lève pas —
on écrit `stop(hstat_refus(...))`.

### La forme épouse les données (1.82.0)

Demandé à l'écran : que le radar « prenne toutes les formes selon les données ».
Standardisées sur **toutes les observations**, les moyennes de groupe se tassent
au milieu de l'axe — mesuré : sur un essai à quatre groupes proches, la masse
ne couvrait que 0,1 de l'échelle 0-1 —, et tous les polygones avaient la même
silhouette. Deux réglages, chacun testé :

1. **« Adaptée aux groupes »** (`groupes`, standardisation par défaut) : chaque
   axe va du groupe le plus bas (centre) au plus haut (bord), calculé **après**
   le résumé par groupe. La forme compare les groupes sur chaque variable, pas
   les variables entre elles, et la note le dit. Une variable égale d'un groupe
   à l'autre se pose au milieu et est nommée ; un seul groupe retombe sur le
   min-max des observations, et c'est dit. `Brut` garde les unités d'origine.
2. **« Échelle radiale »** (`HSTAT_RADAR_ECHELLES`) : « ajustée » (défaut) fait
   encadrer les valeurs tracées par les graduations de `pretty()`, si bien que
   les polygones occupent tout le cadre ; « complète » garde l'échelle d'avant
   (0 à 1, 0 à 100, ou à partir de zéro).

Défaut trouvé en chemin, il existait avant : les graduations étaient filtrées
sous la plus petite valeur (`graduations >= bas`), si bien que le centre
pouvait passer **au-dessus** d'un score z négatif, et le point sortait vers le
côté opposé. `pretty()` encadre déjà les valeurs : le filtre est retiré. Trois
mutations sont attrapées (standardisation par groupes ignorée, échelle ajustée
ignorée, filtre remis), et une quatrième dans le module (réglage d'échelle non
transmis).

### Aucune limite de variables, au plus 7 groupes superposés (1.83.0)

Demandé à l'écran, essai à 12 paramètres et 6 groupes à l'appui. Le nombre de
variables (une par axe) n'a plus de plafond : le sélecteur des Y perd son
`maxItems = 50`. Celui des groupes superposés reste à 7
(`HSTAT_RADAR_SUPERPOSE_MAX`) ; au-delà, un radar par groupe, côte à côte, sur
**une seule** figure (`facet_wrap(ncol = ceiling(sqrt(k)))`).

Trois réglages rendent le côte à côte lisible, chacun testé :

1. **Les noms longs reviennent à la ligne** (`.hstat_radar_coupe()`, sur `_`,
   espace, point ou tiret) et **le texte rapetisse** avec le nombre de colonnes
   et d'axes : à 9 radars, « Longueur_fibre_mm » chevauchait son voisin.
2. **Les points rapetissent** dans la même proportion.
3. **Le cadre interactif grandit avec les rangées.** `plotlyOutput` est fixé à
   600 px : neuf radars y tenaient dans des cases de 150 px.
   `hstat_radar_hauteur()` rend, côte à côte, une rangée par la largeur d'une
   colonne (lue dans `session$clientData`), et le serveur pose cette hauteur sur
   le conteneur (`shinyjs::runjs`) et sur la mise en page plotly. Superposés,
   600 px.

Vérifié au navigateur sur deux jeux d'essai : 12 paramètres × 6 groupes
(superposés, une légende, 0 erreur) et 12 × 9 (neuf radars, trois rangées,
0 erreur). Cinq mutations sont attrapées (retour à la ligne retiré, texte non
réduit, hauteur fixe, une seule colonne, `maxItems` remis).

## Session dans le nuage : un hook installe R une fois (1.83.1)

`.claude/hooks/session-start.sh`, déclaré dans `.claude/settings.json`, lance
`install-deps.sh` (le skill `run-hstat`) au démarrage d'une session Claude Code
dans le nuage, et seulement là (`CLAUDE_CODE_REMOTE`). Il est synchrone : la
session attend que R et les paquets soient en place.

Il ne refait rien tant que le hook, `install-deps.sh` et `DESCRIPTION` n'ont pas
changé : leurs empreintes sont gardées dans la bibliothèque R elle-même
(`/usr/local/lib/R/site-library/.hstat-session-start.sha256`), qui disparaît
avec les paquets. Mesuré : 51 s quand tout est déjà installé, 0,004 s ensuite.
`install-deps.sh` n'échoue pas sur un paquet du miroir manquant ; le hook exige
donc `testthat`, `shiny` et `shinydashboard`, sans lesquels la suite ne démarre
pas. Il pose aussi `LANG=C.UTF-8` : en locale C, `parse()` décode mal un accent
voisin d'un échappement `\u`, et signale une faute qui n'existe pas.

Au passage, la recherche Ctrl K (`hstat-ui.js`) ne bâtit plus de sélecteur
jQuery par concaténation : elle compare l'attribut `data-value` exactement.

## En-têtes de boîte sur fond neutre, bandeau lisible à toute largeur (1.84.0)

Demandé à l'écran : un design le plus professionnel possible. Les 158 boîtes à
en-tête plein (`solidHeader = TRUE`) portaient un aplat saturé à texte blanc :
une boîte de réglages `danger` se lisait comme une alarme rouge, et cinq
couleurs pleines se disputaient chaque page. L'en-tête prend désormais le **fond
neutre** des panneaux (`--panel`), un **filet de 3 px** de la couleur du statut
en haut, le titre à l'encre (`--ink`) et l'icône de la couleur du statut. Une
teinte douce par statut a été essayée d'abord : le rose de `--danger-soft`
gardait l'air d'une alarme sur une simple boîte de réglages. Tout
passe par les jetons : le thème sombre suit sans une règle de plus, et
`--info` rejoint les jetons (il était écrit en dur, sans équivalent sombre).

Le test de contraste lit les jetons des deux thèmes et exige 4,5:1 pour le
titre **et** pour l'icône sur le fond de l'en-tête ; il refuse un fond hexadécimal
écrit en dur sur un en-tête plein. Une mutation (fond `--danger` au lieu de
`--panel`) le fait échouer.

Le bandeau, mesuré à 1440 px de large :

- l'invite de la recherche était coupée (« Chercher un module : ANC… ») : elle
  dit « Chercher un module », la clé du dictionnaire déjà présente ; l'entrée
  orpheline des exemples est retirée ;
- le libellé « Graine » disparaissait sous 1500 px, laissant « 123 » seul : il
  ne se masque plus que sous 1180 px, et le bloc porte une infobulle
  « Graine (reproductibilité) ».

### Liste d'autorisations : aucune règle ajoutée

L'analyse des transcripts (une session) ne laisse aucune commande en lecture
seule qui demande une règle : `grep`, `sed`, `head`, `tail`, `cat`, `git
log/diff/status` et `gh api` en lecture sont déjà autorisés d'office ;
`python3`, `Rscript`, `node` et `bash` exécutent du code arbitraire, et `cp`,
`git commit`, `git fetch` écrivent. `.claude/settings.json` ne porte donc que
le hook.

## Plan & Puissance : les clés de la légende portent la couleur des traitements (1.84.1)

Signalé à l'écran, captures à l'appui : la légende des plans (Fisher, factoriel,
carré latin, complètement randomisé) n'affichait que les noms des traitements,
sans leur couleur. Les parcelles sont des `geom_tile(colour = "white",
linewidth = <séparation>)` : le liseré blanc qui les sépare se reporte sur la
clé de la légende, et la recouvre dès que la séparation s'épaissit ou que le
tracé se fait à plus haute résolution (Windows). Reproduit sous ggplot2 4.0.5
avec une séparation de 3 : clés réduites à un trait.

`.hstat_dsg_cles_pleines()` (`R/mod_design.R`) pose
`guide_legend(override.aes = list(colour = NA, linewidth = 0))` sur la légende
`fill`, dans `.finir_kit()` : tous les plans passent par `.finir_plan()`, la
correction n'est écrite qu'une fois. Le test lit la surcharge sur le panneau du
plan, sous ggplot2 3.4 comme 4.0 (les guides y sont rangés différemment), pour
Fisher, carré latin et complètement randomisé ; il échoue sans la correction.

Le test exige agricolae (1.84.2) : Fisher, carré latin et complètement
randomisé sont tirés par `agricolae::design.*`, et `R CMD check` ne
l'installe pas. Sans `skip_if_not_installed("agricolae")`, le check échouait
sur l'environnement, pas sur le code.

## Strip-plot : une bande colorée par modalité, le second facteur en étiquettes (1.84.3)

Demandé à l'écran, figure de référence à l'appui (« Criss cross design ») : le
plan en bandes croisées colorait chaque parcelle par sa **combinaison**
(« G1 | N0 »), avec une légende de dix-huit entrées et une seconde pile de
légendes dessinée à la main qui répétait les mêmes combinaisons. Il prend
désormais la forme de référence, dans chaque bloc :

- **une rangée par modalité du Facteur 1**, remplie de sa couleur — la bande
  horizontale ; des traits épais (couleur et épaisseur des séparateurs de
  blocs) entre les rangées ;
- **une colonne par modalité du Facteur 2**, séparée par un trait fin (réglage
  « couleur des sous-parcelles ») — la bande verticale ;
- **l'étiquette porte la modalité du Facteur 2**, colorée par elle, en teintes
  foncées (`.hstat_dsg_couleurs_texte()`) lisibles sur les bandes vives ;
- **deux légendes natives** nommées par les facteurs : le remplissage pour le
  premier, la couleur du texte (clé « a ») pour le second. La pile dessinée à
  la main ne sert plus qu'au split-plot.

L'ordre des bandes dans un bloc est l'ordre d'apparition tiré par la
randomisation : chaque bloc a son propre ordre de rangées et de colonnes.

### Les facteurs renommés ne font plus perdre le rendu par bloc

Les branches split-plot et strip-plot cherchaient des colonnes nommées
`Facteur1` et `Facteur2` en dur. Renommer les facteurs (« gen », « nitro »)
faisait retomber les deux plans sur le rendu générique, sans un mot.
`.hstat_dsg_noms_facteurs()` prend les noms de l'interface (`facteurs`, passé
par le module), et les noms par défaut à défaut.

### La correction 1.84.1 ajoutait une légende fantôme

`.hstat_dsg_sur_plan()` applique le kit et les clés pleines à tout panneau
portant un `geom_tile`. La case colorée de la pile de légendes du split-plot en
porte un : elle recevait `guides(fill = guide_legend())`, qui l'emportait sur
son `guide = "none"`, et une légende « lab » s'ajoutait à droite de la figure.
La case porte désormais `show.legend = FALSE`, et l'aide ne traite comme plan
que les tuiles qui vont à la légende.

Le test pose des facteurs renommés et lit la figure : remplissage par le
Facteur 1 seul (aucun « | »), une modalité par rangée et par colonne dans
chaque bloc, étiquettes colorées par le Facteur 2, titres des deux légendes,
pas de pile dessinée ; puis le split-plot rendu par bloc, sans légende sur la
case de la pile. Trois mutations le font échouer (remplissage par la
combinaison, `show.legend` retiré, noms des facteurs non transmis).

## Plans : une couleur distincte par traitement (1.85.0)

Signalé à l'écran, sur un plan Alpha lattice à 17 traitements : des modalités
portaient la même couleur. La palette de ggplot2 répartit ses teintes sur le
cercle HCL à luminance égale ; à 17 niveaux, deux voisines ne s'écartent plus
que de quelques degrés, et le cercle se referme (A0 et A16 sont deux roses).
Mesuré en Lab : écart minimal de moins de 20 entre deux de ses 17 couleurs.

`hstat_couleurs_distinctes(n)` (`R/utils.R`) choisit, dans une grille HCL
claire à moyenne (luminance ≥ 58, le texte noir des cases reste lisible),
chaque couleur la plus éloignée en Lab de celles déjà retenues. Écart minimal
mesuré : 41 à 8 couleurs, 30 à 17, 21 à 30. Elle entre au catalogue
(`HSTAT_PALETTE_DISTINCTE`, « Couleurs toutes distinctes (nombreuses
modalités) », dans le groupe des palettes par défaut, après celle de ggplot2)
et devient le **défaut du module Plan & Puissance** — pour tous les plans, pas
le seul Alpha. Les autres modules gardent la palette de ggplot2 par défaut, et
celle-ci reste offerte dans les plans.

Le test exige l'écart minimal sur la nouvelle palette **et** son absence sur
celle de ggplot2 (sans quoi il ne distinguerait pas les deux), puis lit les
couleurs du plan Alpha construit ; la mutation qui remet ggplot2 par défaut le
fait échouer.

## Un champ numérique vidé ne fait pas tomber le plan (1.85.1)

Signalé à l'écran, sur un split-split plot : « Error in if : valeur manquante
là où TRUE / FALSE est requis », dans `build_design_plot`. Un `numericInput`
vidé envoie `NA`, que `%||%` laisse passer : avec « Échantillons par parcelle
élémentaire (n) » vide, `if (nplot > 1)` levait. Reproduit en balayant chaque
entrée du module à `NA` sous `testServer()` ; c'était la seule.

`n_ech()` lit n une fois (entier ≥ 1, sinon 1) pour ses quatre lecteurs ; les
répétitions passent par `hstat_borne_client(input$dsgRep, 3, 1, 1000)`, les
bornes du champ, et la graine par `hstat_graine()`. Un n fractionnaire ne fait
plus lever `sprintf("%d")`. Le test vide les trois champs sur un split-split
plot ; la mutation qui remet l'ancienne lecture de n le fait échouer.

## Plans : les modalités se saisissent aussi en lettres seules (1.86.0)

Demandé à l'écran : définir des modalités comme Irrigation (IR, NR, SS, CA)
et Stockage (C, S, L). Le calcul les acceptait déjà sur tous les plans ;
c'était l'interface qui les empêchait. Le générateur « Lettre + Début / Fin »
réécrivait le champ des modalités de **tous** les facteurs dès qu'un réglage
d'un seul bougeait, et la reconstruction des champs (changement de plan ou du
nombre de facteurs) les remettait à leurs valeurs par défaut.

- **Chaque facteur choisit son mode** (`dsgFMode<i>`,
  `HSTAT_DSG_MODES_MODALITES`) : « Lettre + numéros (A0, A1…) », le défaut,
  ou « Saisie libre (IR, NR, SS…) », qui retire le générateur et laisse le
  champ à l'utilisateur.
- **Le générateur ne réécrit qu'un facteur dont il a vu changer les
  réglages** (lettre, début, fin) : sa signature est retenue par facteur.
- **Une saisie survit à la reconstruction des champs** (`isolate(input)`).
- **`hstat_dsg_modalites()`** lit les modalités séparées par virgule ou
  point-virgule, retire les espaces et les vides, et garde un doublon une fois.
- L'import depuis « Puissance statistique » remet le générateur en accord avec
  les modalités qu'il pose, sans quoi il les réécrirait au prochain réglage.

Le test vérifie, sous `testServer()`, qu'aucune mise à jour du champ n'est
envoyée en saisie libre ni au réglage du générateur d'un autre facteur, que le
plan porte IR, NR, SS, CA et C, S, L, et que le générateur reste actif sur le
facteur qu'on règle. Deux mutations (signature retirée, mode libre ignoré)
le font échouer.

Le test exige agricolae (1.86.1) : le split-plot est tiré par
`agricolae::design.split`, et `R CMD check` ne l'installe pas — la même garde
que les tests de 1.84.2.

## Le carré latin porte toujours ses deux gradients (1.86.2)

Signalé à l'écran, capture à l'appui : sur le carré latin, seul le gradient des
colonnes s'affichait. Dès que « Sens du gradient » portait une direction, le
plan à deux gradients n'en dessinait qu'une ; et « Orientation du 2e gradient »,
offert pour ce plan, n'était lu nulle part sur son chemin de rendu — un réglage
que l'image ignorait.

`hstat_dsg_deux_gradients()` (`R/mod_design.R`) rend les deux directions : la
1re suit « Sens du gradient » (vertical par défaut, celui des lignes), la 2e
« Orientation du 2e gradient », ramenée sur l'axe orthogonal si elle a été
posée sur le même — deux flèches sur un axe se superposeraient. « Aucun » sur
le 1er retire les deux, sur le 2e le 2e seul. Tout plan dont la structure porte
deux gradients (`attr(b, "gradient") == "both"`) passe par elle.

Le texte « Gradient » de chaque flèche touchait les graduations des axes : le
cadre s'étend au-delà du texte (`expand_limits`). Le test lit les flèches de la
figure construite, un sens choisi pour le 1er gradient puis pour le 2e ; il
échoue sur l'ancienne condition.

## Revue 1.86.3 : sept défauts des plans d'expérience

Revue de code et de sécurité du lot 1.84.3–1.86.2. Chaque correction est
gardée par le test « plans : modalites decimales, plafond, plan quitte, bandes
et split-plot », et sept mutations le font échouer.

1. **Une modalité décimale était coupée en deux.** « 0,5; 1; 1,5 » donnait
   0, 5, 1. `hstat_dsg_modalites()` suit la règle des collages : avec un
   point-virgule, lui seul sépare, et la virgule est une décimale.
2. **La palette « Couleurs toutes distinctes » était ignorée** par le module
   Qualitatif (dégradé de bleus) et par la DL50 (remplacée par le défaut).
   `hstat_palette_connue()` (`R/utils.R`) lit le catalogue commun pour les deux.
3. **Les noms et doses d'un dispositif de malherbologie restaient** après le
   retour à un plan ordinaire : la reconstruction des champs les reprenait. En
   quittant un tel dispositif, le nom revient au défaut et les modalités
   reprennent la suite du générateur (`hstat_dsg_suite()`).
4. **Le test des couleurs distinctes construit un Alpha lattice** : il exige
   agricolae (`skip_if_not_installed`).
5. **Les bandes de blocage du strip-plot tombaient hors des parcelles.** Sous
   `scale_y_reverse()`, `panel_params$y.range` est en unités transformées
   (négatives). `.hstat_dsg_plage()` les ramène en unités de données, dans
   l'ordre visuel, pour les bandes comme pour l'obstacle.
6. **La carte du split-plot contredisait le carnet de terrain.** Le rendu
   par bloc retirait les grandes parcelles avec une graine figée
   (`set.seed(123 + bi * 17)`, qui touchait aussi le générateur global), et
   `hstat_place_design()` mélangeait leurs lignes. Split et strip suivent
   désormais l'ordre de la randomisation du carnet ; les autres plans en blocs
   gardent leur réarrangement intra-bloc.
7. **Un message forgé figeait le processus partagé** : le générateur faisait
   `seq.int(début, fin)` sans plafond. Début et fin sont bornés à 999
   (champ et serveur), et un facteur porte au plus `HSTAT_DSG_MODALITES_MAX`
   (500) modalités, saisies ou générées ; une coupe est annoncée.

## Post-hoc non paramétriques : le rang moyen suit les lettres (1.87.0)

Demandé à l'écran : pour les comparaisons multiples non paramétriques, toujours
ajouter les rangs, dans les tableaux comme dans les synthèses, juste après les
lettres des groupes. Les lettres disent quelles modalités diffèrent ; le rang
moyen dit dans quel sens et de combien, ce qu'une moyenne ne dit pas pour un
test qui compare des rangs.

| Méthode | Rang publié |
|---|---|
| Kruskal (agricolae), Dunn, Conover, Nemenyi | rangs de toutes les observations complètes (ex aequo moyennés), moyennés par modalité — `hstat_rangs_moyens()` |
| ART-C | rangs **alignés** du terme testé (`aligned.ranks` d'ARTool), moyennés par modalité — `.hstat_art_rangs()` ; ce sont eux que compare ART-C |

- **Effets principaux** : rangs sur les lignes du test. **Effets simples** :
  rangs à l'intérieur du niveau fixé (le sous-tableau que compare le test) ;
  pour ART-C, les rangs alignés du terme `f1:f2` restreints à ce niveau.
- **Les tableaux** portent la colonne `Rang_moyen` juste après `groups`
  (`.hstat_col_deplacer()`), arrondie avec les autres colonnes.
- **Les chaînes composées et la synthèse** écrivent
  « 12.5 ± 1.2 ab (rang moyen 8.50) » : `.hstat_pm(..., rangs =)` ajoute
  `trf("(rang moyen %s)")` après les lettres, à l'arrondi choisi ou à deux
  décimales sans arrondi demandé. La figure de synthèse et le classeur suivent.
- **La rétro-transformation** garde le rang : une transformation monotone ne
  change pas les rangs.
- **Un post-hoc paramétrique n'a pas de rang** : la colonne n'existe pas, et
  un rang `NA` n'ajoute rien à la chaîne.

Le test vérifie les rangs contre `tapply(rank(y), g, mean)` (effets principaux
et simples, Dunn), contre `ARTool::art()` pour ART-C — et qu'ils diffèrent des
rangs bruts —, la place après `groups`, la cellule de synthèse et l'absence en
paramétrique. Quatre mutations attrapées ; retirer le réordonnancement est un
mutant équivalent (`merge()` place déjà les lettres en dernier), gardé pour
l'intention.

Piège rencontré : un nom d'aide `.hstat_col_apres` existait déjà
(`R/utils.R`, autre signature) ; le second l'aurait remplacé au chargement et
fait échouer ses appelants sur « argument "valeurs" is missing ». Chercher le
nom avant d'en créer un.

## MANOVA : interactions choisies, résultats en data frame ; options des graphiques sous la figure (1.88.0)

Demandé à l'écran : « Dans le MANOVA, il faut prendre en compte les
interactions », « Mets les résultats du manova dans un data frame », et mettre
les options des graphiques sous le graphique dans l'Exploration et l'analyse
multivariée.

### MANOVA et PERMANOVA

Elles lisaient la case « Inclure les interactions (ANOVA/Scheirer-Ray-Hare) »,
décochée par défaut : la MANOVA tournait donc **sans interaction** sauf à
cocher une case qui ne la nommait pas. « Interactions de la MANOVA et de la
PERMANOVA » (`manovaInteractions`) reprend `HSTAT_RM_INTERACTIONS` — plan
complet (défaut), ordre 2, effets principaux seuls — et la formule passe par
`hstat_rm_termes()`, comme les mesures répétées.

| Fonction (`R/utils.R`) | Rôle |
|---|---|
| `hstat_manova_ajuster()` | formule, ajustement, refus nommé, note des cellules vides |
| `hstat_manova_tableau()` | data frame long : une ligne par effet et par statistique (Pillai, Wilks, Hotelling-Lawley, Roy), valeur, F approché, **ses** ddl, p, verdict |
| `hstat_manova_univariees()` | ANOVA univariées de suivi : une ligne par réponse et par effet (ddl, SC, CM, F, p) |
| `hstat_manova_nom_effet()` | retire les accents graves que `summary.manova` met autour d'un nom non syntaxique |

Quatre décisions, chacune testée :

1. **Les ddl du tableau long sont ceux du F approché de chaque statistique**
   (`num Df`, `den Df`) : le tableau large d'avant écrivait les ddl du modèle,
   identiques pour les quatre tests alors que Wilks ou Roy n'ont pas le même
   dénominateur. Le test exige des ddl différents entre Pillai et Wilks.
2. **Un plan sans répétition est refusé et nommé** : `summary.manova` levait
   « No error degrees of freedom » (ou « residuals have rank… »), non traduit.
   Le refus propose « Effets principaux seuls ».
3. **Une cellule vide est nommée** : la MANOVA réduit en silence les ddl de
   l'interaction qui la croise.
4. **Un réglage inconnu retombe sur le plan complet**, pas sur l'absence
   d'interaction.

Les deux data frames s'affichent dans « Détails techniques » de la boîte
MANOVA et partent au classeur (feuilles `MANOVA` et `ANOVA_univariees`). Le
tableau large (`manovaParamResults`) reste : les diagnostics et les effets
simples le lisent.

### Les options des graphiques sous la figure

- **Exploration** : dans « Distribution des Variables » et « Analyse des
  Valeurs Manquantes », le graphique vient juste sous le choix de la variable,
  puis les options graphiques, le kit de mise en forme et l'export.
- **Analyses du catalogue multivarié** : la boîte « Options d'affichage des
  graphiques » quitte les réglages du haut (`mv_<clé>_controls`) pour
  `mv_<clé>_gopts`, rendu sous la figure dans l'onglet « Graphique ». Les
  identifiants des réglages ne changent pas. La sortie est rendue même cachée
  (`suspendWhenHidden = FALSE`) : l'analyse lancée avant d'ouvrir l'onglet
  lit déjà les réglages.
- **ACP, HCPC, AFD** : la figure ouvre l'onglet « Graphiques », et ses réglages
  (type de visualisation, coloration, source des étiquettes ; axes, tailles)
  la suivent. Les sorties d'étiquettes et d'axes déplacées dans l'onglet sont
  rendues même cachées, pour la même raison.

Le test lit l'interface de l'Exploration rendue, le corps des `_controls` et
l'ordre de `UX.R` ; il échoue sur l'ancienne disposition (huit assertions).

### Les derniers réglages d'affichage, et l'interaction du post-hoc multivarié (1.88.1)

Redemandé à l'écran. Trois réglages d'affichage restaient au-dessus de leur
figure : le type de graphique de l'AFE (`mv_efa_plot`, rendu désormais avec
les options sous la figure), l'axe du graphique des contributions de l'ACP
(`pcaCTRAxisSelect`) et la source des étiquettes de la HCPC
(`hcpcLabelSourceSelect`, avec la sélection des axes). Les deux derniers sont
rendus même cachés.

Le post-hoc multivarié (comparaisons multiples) ne comparait les cellules
croisées que si « Activer l'analyse des interactions » était cochée. Il les
compare désormais dès deux facteurs, sauf si « Effets principaux seuls » est
choisi pour la MANOVA : un seul réglage décide de l'interaction pour le test et
pour son post-hoc. Le test vérifie les deux sens.

#### Un réglage ne porte pas l'identifiant de sa figure (1.88.2)

Le type de graphique de l'AFE s'appelait `mv_efa_plot`, comme la figure
(`output$mv_efa_plot`). Le doublon d'identifiant existait déjà ; le
déplacement sous la figure l'a rendu visible au navigateur, où
`getElementById` rendait la figure au lieu du sélecteur. Le réglage devient
`mv_efa_plottype`, comme les `_plottype` des analyses factorielles, et un test
barre tout `*Input("mv_<clé>_plot")`.

## La fenêtre Shiny de RStudio ne se ferme plus à la mise en veille (1.88.3)

Signalé à l'écran : la fenêtre Shiny se fermait quand l'ordinateur passait en
veille ou en veille prolongée. La reprise de session (bandeau, `allowReconnect`,
dépôt de l'état) n'avait pas le temps de jouer : à chaque fermeture du websocket,
`shiny.js` appelle `$notifyDisconnected()`, qui envoie `"disconnected"` à la
fenêtre parente (`window.parent.postMessage`), et **RStudio ferme alors sa fenêtre
Shiny** (ou vide le volet Viewer). La veille coupe le websocket : la fenêtre
partait avant le moindre essai de reconnexion.

`hstat-session.js` remplace `$notifyDisconnected` de l'instance `Shiny.shinyapp`
par une fonction qui ne fait rien (`retenirNotification()`, posée dès que l'objet
existe et à chaque `shiny:connected`). Le message n'est envoyé au parent
(`abandonner()`) qu'après `ECHECS_ABANDON` (12) essais faits **page visible**,
soit environ trois minutes et demie : le serveur a alors été arrêté, et RStudio
peut fermer sa fenêtre comme avant. Une page cachée ne compte pas ses essais :
pendant la veille, les minuteries sont suspendues et le processus R attend.

Mesuré au navigateur, l'application chargée dans un cadre comme le fait RStudio,
puis le websocket fermé : l'ancien script envoie `"disconnected"` au parent, le
nouveau n'envoie rien, et la session se reconnecte (« Connexion rétablie »). Le
test exécute le script sous `node` et rejoue la coupure telle que `shiny.js` la
fait ; il échoue quand on retire la retenue.

Ce qui reste hors de portée : si c'est **le processus R** qui s'arrête (RStudio
fermé, session R redémarrée), la fenêtre ne peut pas revenir — c'est le serveur
qui disparaît, pas la connexion.

## Une seule case « Inclure les interactions » pour toutes les analyses (1.89.0)

Demandé à l'écran : « Inclure les interactions (ANOVA/Scheirer-Ray-Hare) » et
« Interactions de la MANOVA et de la PERMANOVA » ne font plus qu'un. La case
« Inclure les interactions » (`interaction`, décochée par défaut) décide des
interactions de toutes les analyses à plusieurs facteurs : ANOVA,
Scheirer-Ray-Hare, modèles (généralisés) mixtes, mesures répétées, MANOVA,
PERMANOVA, et les cellules croisées du post-hoc multivarié. `.inter_mode()`
(`mod_tests_server`) la traduit en `"complet"` ou `"aucune"` pour
`hstat_rm_termes()`.

Partis avec elle : le sélecteur `manovaInteractions` et celui des mesures
répétées, `rmInteractions` — trois réglages pour un même trait, c'est le
second qui ment. Le choix « interactions d'ordre 2 seulement » n'est plus
offert dans l'interface ; `HSTAT_RM_INTERACTIONS` et `hstat_rm_termes()` le
gardent. L'ART-ANOVA inclut toujours toutes les interactions (ARTool refuse un
modèle additif), et le moteur afex aussi : l'aide sous la case et la
notification le disent.

Conséquence assumée : la case étant décochée par défaut, la MANOVA, la
PERMANOVA et les mesures répétées partent désormais sans interaction ; on la
coche pour les avoir. Le test lance la MANOVA, la PERMANOVA, les mesures
répétées et le post-hoc multivarié case cochée puis décochée, et deux
mutations (mesures répétées ou PERMANOVA qui ignorent la case) le font
échouer.

## L'espace sépare les milliers, « ; » les deux ddl, et la synthèse règle la taille de ses valeurs (1.90.0)

Signalé à l'écran, capture de « Synthèse : erreur-type » à l'appui : la ligne
ddl affichait « 5, 243.2 », qui se lit comme « cinq mille deux cent
quarante-trois » à séparateur de milliers. Deux sources de virgule :

1. **`DT::formatRound` sépare les milliers par une virgule** par défaut. Les
   huit appels de l'application (dont `hstat_dt_arrondi()`) passent
   `mark = " "`. Un test lit le rendu que DT engendre et balaie les sources.
2. **Les deux ddl d'un test étaient joints par une virgule** — ANOVA et Welch
   (`hstat_omnibus`), test global d'ART, Levene, mesures répétées (afex et
   lmerTest), MANOVA, comparaisons de génotypes. Ils se séparent par « ; ». La
   synthèse post-hoc normalisait elle-même le séparateur en « , » : elle écrit
   désormais « ; », et réécrit un ddl ancien à virgule (session reprise). Une
   virgule n'y est un séparateur que si la chaîne ne porte pas déjà de
   point-virgule — un ddl fractionnaire écrit à la française ne serait pas
   coupé.

**La taille des valeurs de la synthèse en graphique se règle** (« Taille des
valeurs (pt) », 6 à 24, 10 par défaut), dans les deux onglets de synthèse
post-hoc et dans celle des génotypes. `hstat_synthese_taille()` borne côté
serveur, la taille passe en millimètres (`/ ggplot2::.pt`) à
`hstat_synthese_figure()`, et `hstat_synthese_hauteur()` agrandit chaque ligne
avec le texte, sans quoi un texte agrandi déborderait sur la case voisine. Le
test lit la taille sur la figure construite sous `testServer()` ; trois
mutations (virgule des milliers remise, normalisation retirée, curseur ignoré)
le font échouer.

Deux tests de la synthèse attendaient encore « 4, 15 » et « 2, 15 » : ils
suivent la nouvelle écriture « ; » (1.90.1). Suite complète : 992 tests,
0 échec.

## Un degré de liberté par ligne dans les synthèses (1.91.0)

Demandé à l'écran : « une ligne pour chaque degré de liberté, ne pas mettre
les deux valeurs dans la même cellule ». La ligne « ddl » des synthèses
post-hoc et de tests (écran, figure, classeur) devient deux lignes,
`HSTAT_SYNTH_DDL` : **« ddl de l'effet »** (numérateur) puis **« ddl
résiduel »** (dénominateur). `.hstat_synth_ddl_lignes()` coupe le ddl stocké
sur « ; » (sur la virgule pour un ddl ancien). Un test à un seul ddl le pose
sur la ligne qui lui revient : le résiduel pour un t (t² = F(1, ddl)), celui
de l'effet pour H, χ² et Friedman ; l'autre case reste vide. Une table porte
désormais six lignes de test (`attr(tab, "n_stat") <- 6L`), que lisent le
rendu HTML et la figure. La synthèse du χ² d'adéquation, qui n'a qu'un ddl,
garde sa ligne unique.

### Et une colonne par ddl dans les tableaux de résultats (1.92.0)

Demandé ensuite : « pour tous les tests qui ont deux ddl, il faut préciser ces
deux ddl avec une colonne distincte ». `hstat_ddl_colonnes()` remplace, au
même rang, la colonne `ddl` par `ddl_effet` et `ddl_residuel` dès qu'une ligne
au moins porte deux ddl : tableau « Résultats des tests » à l'écran et dans le
classeur, et `ddl_global` des trois classeurs post-hoc (`ddl_global_effet`,
`ddl_global_residuel`). Les deux colonnes sont numériques. Un ddl seul suit la
règle des synthèses (le résiduel pour un t), et un tableau sans aucun couple
garde sa colonne unique. Le stockage interne (`values$testResultsDF`) garde
« 2 ; 15 » : la synthèse, l'interprétation et les tailles d'effet le lisent.

Un troisième test de synthèse lisait N et le ddl d'un t à leur ancien rang
(1.92.1) : il suit les deux lignes de ddl.

Le test de la taille des valeurs lance un Tukey sous `testServer()`, qui passe
par `agricolae::HSD.test` : sans `skip_if_not_installed("agricolae")`, R CMD
check (qui ne l'installe pas) échouait sur l'environnement (1.92.2).

## Seuils, Visualisation et Statistiques descriptives réorganisés (1.93.0)

Demandé à l'écran, en une fois.

**Seuils d'efficacité.** « Moyennes comparées à une valeur seuil » devient
**« Comparer à une valeur de référence »**. Ses réglages (variable, modalités,
valeur, sens, barres d'erreur, couleurs, titres) forment un onglet de la boîte
« Configuration de l'analyse », juste après « Calcul depuis un témoin » ; la
boîte du même nom, sous le graphique des seuils, ne garde que la figure, la
note, l'export et le tableau. Le texte d'aide (« Moyenne d'une mesure par
modalité… ») est retiré.

**Les réglages d'« Apparence & options » habillent les deux figures.**
`seuil_habillage()` (serveur de `mod_threshold`) pose le thème, les tailles,
les styles, l'inclinaison des graduations, les traits d'axe, la grille et la
légende ; `seuil_legende()` traduit la position de la légende (les coins
compris). Le graphique des seuils et la comparaison les lisent tous deux, puis
le kit de mise en forme. L'export de la comparaison ne propose plus de thème
(`theme = FALSE`) : un second sélecteur contredirait le premier, et le test du
thème au kit nomme l'exception.

**La figure de comparaison** : barres cerclées de noir, et seule la moitié
extérieure de la barre d'erreur — vers le haut pour une moyenne positive, vers
le bas pour une négative, la règle déjà suivie par les AGC. En points, la barre
d'erreur reste entière : un point n'a pas de côté extérieur.

**L'étiquette du seuil ne déclenche plus « Ignoring unknown parameters:
`label.size` ».** ggplot2 4 a retiré `label.size` des paramètres de
`geom_label`, au profit de `linewidth`. `.hstat_label_sans_bord()`
(`R/utils.R`) lit les paramètres que la géométrie valide
(`GeomLabel$parameters(TRUE)`) et rend l'un ou l'autre ; le bandeau d'obstacle
du plan d'expérience y passe aussi. Lire `formals(geom_label)` ne suffit pas :
un paramètre déprécié peut y rester alors que `layer()` le refuse.

**Visualisation des données.** « Variables Supplémentaires » et « Agrégation
des Données » quittent la colonne des paramètres pour la colonne de la figure,
côte à côte (deux `column(6)`), entre « Graphique » et « Exporter le
graphique ». Le bouton « Actualiser le graphique » reste dans les paramètres.
La boîte d'introduction « Visualisation Interactive des Données » est retirée.

**Statistiques descriptives.** La boîte « Visualisation des Données » est
retirée avec tout ce qui ne servait qu'à elle : `generate_desc_plot()`, les
sorties `descPlot*`, l'export `descPl` et la touche Entrée de `descPlotTitle`
dans `UX.R`. Les tests qui la comptaient parmi les panneaux du kit la
laissent. **Nettoyage** : « Exemples d'utilisation » du calculateur de
variables se replie (`details`, fermé par défaut).

**`make_badge` : argument inutilisé.** La revue 1.46.1 avait réuni trois
copies en `.mv_badge(ok, warn, label)` (`R/utils.R`), mais le serveur gardait
une fonction locale du **même nom** à deux arguments (`.mv_badge(st, label)`,
pour le catalogue multivarié). Définie dans le corps de `server`, elle masquait
celle du socle pour toute fermeture du serveur : les conditions d'application
de l'ACP, de la HCPC et de l'AFD levaient « argument inutilisé ». La locale
s'appelle `.mv_badge_niveau`. Le test monte le vrai serveur et rend les trois
sorties ; il échoue sur l'ancien code.

Sous ggplot2 4 (R 4.6 de la CI), une position de légende numérique est rangée
dans `legend.position.inside`, `legend.position` valant `"inside"` : le test
qui lisait `legend.position` échouait sous R CMD check (1.93.1).
`.hstat_legende_position()` (`R/utils.R`) pose l'une ou l'autre forme selon la
version, pour les deux figures des seuils, et le test lit les deux.

## Revue 1.93.2 : trois défauts de la 1.93.0, et le code allégé

Revue de code, revue de sécurité et allègement menés sur la PR fusionnée
(1.89.0–1.93.1), puis un parcours des 24 onglets au navigateur, chaque bouton
cliqué, et les analyses réelles du pilote : aucune sortie en erreur, aucune
exception de page. La revue de sécurité n'a rien trouvé d'exploitable.

Trois défauts corrigés, chacun gardé par un test qui échoue sans le correctif :

1. **La figure « Comparer à une valeur de référence » perdait son sous-titre**
   (« n modalité(s) sur N conformes au seuil ») : l'habillage commun posait
   `plot.subtitle = element_blank()`. Elle passe `sous_titre = TRUE`.
2. **L'arrondi effaçait la fraction du ddl de Welch.** Depuis 1.92.0, les
   colonnes `ddl_effet` et `ddl_residuel` sont numériques, et « Arrondir les
   résultats » les prenait : 13,33 devenait 13 à 0 décimale. Elles sont
   exclues de l'arrondi, comme `p_value`.
3. **Le ddl d'un coefficient de régression linéaire et celui du TOST
   tombaient dans `ddl_effet`.** Ce sont des t, à un seul ddl, le résiduel :
   `hstat_ddl_colonnes()` les reconnaît.

Allègement, sans changer ce qui s'affiche :

- **Une seule garde contre le masquage.** Le défaut du badge de l'ACP (une
  fonction du serveur masquait celle du socle) est gardé en général : un test
  refuse toute fonction définie dans un corps de serveur ou de module sous le
  nom d'une fonction de premier niveau de `R/`. `.mv_badge()` porte les quatre
  niveaux (`niveau =`), `.mv_badge_niveau()` du serveur n'existe plus.
- **`label.size` ne passe plus qu'au socle** (`.hstat_label_sans_bord(epaisseur)`) :
  les deux étiquettes du diagramme de pistes avertissaient encore sous
  ggplot2 4. Un test barre son retour hors de `R/utils.R`.
- **`hstat_face(gras, italique)`** remplace trois copies (seuils, qualitatif,
  ACP), dont deux levaient sur une case absente.
- **Seuils d'efficacité** : un seul thème de légende pour les deux figures
  (`seuil_legende_theme()`), les familles du kit déclarées une fois
  (`HSTAT_SEUIL_FAMILLES`), l'angle et les tailles bornés côté serveur, et
  `hstat_moyenne_seuil_figure()` perd ses arguments `theme` et `base`, que le
  module recouvrait.
- **La taille de la synthèse en graphique** se passe en points
  (`taille_pt`) : la figure garde sa taille, et `hstat_synthese_hauteur(p)` la
  relit.
- Retirés : le chargeur `plotLoader` de la Visualisation (masqué, jamais
  affiché) et neuf clés du dictionnaire laissées par le graphique descriptif.

### Outils de session

- **Le hook de démarrage ne réinstalle plus à chaque commit.** Il hachait
  `DESCRIPTION` entier, dont la version monte à chaque commit : l'installation
  (20 à 50 s) repartait à chaque session. Il hache désormais `DESCRIPTION`
  sans sa ligne `Version:`.
- **Le pilote saute les boutons d'un bloc replié** et clique sans attendre de
  navigation (`noWaitAfter`) : « Appliquer les Types », « Charger » (jeu
  intégré) et « Fusionner » ressortaient « non cliquables » sans défaut réel.

## Revue 1.93.3 : les p-values écrites dans une phrase, et le ddl du GLM

Revue de code, de sécurité et allègement menés sur toute l'application, après
un parcours des 24 onglets au navigateur (chaque bouton cliqué) et les analyses
réelles du pilote : aucune sortie en erreur. La revue de sécurité n'a rien
trouvé d'exploitable ; le hook de démarrage et la liste d'autorisations n'ont
rien demandé.

**Une p-value écrite dans une phrase passe par `hstat_p_egal()`.** Une
trentaine de phrases écrivaient « p = %s » avec `hstat_p_txt()` — quatre
décimales fixes : « p = 0.0500 < 0,05 : association significative » (un chiffre
contraire au verdict), ou « p = < 2.2e-16 ». Elles écrivent « p %s » avec
`hstat_p_egal()`, au seuil de la phrase (0,001, 0,01, α), clés du dictionnaire
comprises : corrélation ordinale et comparaison de rangs du qualitatif, tau de
Kendall, tableaux croisés, test des proportions, MANOVA et PERMANOVA, post-hoc
protégé, interaction des mesures répétées, TOST, Shapiro-Wilk des différences,
ajustement, identité, fusion et parallélisme de la DL50, test global de la
surface du DLNM, Bartlett de l'ACP et de l'AFE, sorties console de normalité et
d'homogénéité. Les phrases du qualitatif ne répètent plus le seuil (« p = %s <
0,001 : … ») : le niveau est dans les mots. Le verdict de la MANOVA et de la
PERMANOVA passe par `hstat_p_verdict()`, et il est traduit.

Un test barre le retour de « p = %s » dans les sources (hors « p = %s
variables », un nombre de variables) et de la forme `paste0("… p = ",
hstat_p_txt(…))` ; une mutation sur la ligne du KMO le fait échouer.

**Le GLM écrit le ddl résiduel sur chaque coefficient.** Il posait
`df.null − df.residual`, le ddl du modèle, alors que le t du coefficient se lit
à `df.residual` : un facteur à quatre niveaux sur 40 lignes affichait ddl = 3 à
côté d'une p-value calculée sur 36. Une ligne GLM, LMM ou GLMM range son ddl
seul dans la colonne du résiduel (`hstat_ddl_colonnes()`). Le test monte le
serveur sous `testServer()` ; la mutation qui remet l'ancien calcul échoue.

Écarté, et pourquoi : réunir les deux échelles de p-value du qualitatif en une
aide qui indexe ses gabarits — le balayage de couverture du dictionnaire ne voit
que les chaînes littérales passées à `trf()` ; porter le type de ddl sur chaque
ligne de résultat plutôt que de le lire sur le nom du test — six producteurs à
toucher pour un cas qui ne se mélange pas aujourd'hui.


## Machine learning : ne garder que les variables stables (1.94.0)

Demandé : prédire avec les seules variables nécessaires à un modèle stable. La
case « Ne garder que les variables stables » (`mlStab`) refait une sélection
sur des moitiés tirées au hasard, puis **tous** les modèles cochés s'ajustent
sur les variables retenues. Décochée par défaut : rien ne change.

`hstat_stab_selection()` (`R/utils.R`) porte le calcul :

| Méthode | Une variable ressort d'un tirage si… | Cible |
|---|---|---|
| `enet` | un de ses coefficients est non nul (alpha 0,5, `lambda.1se`) | toutes |
| `backward` | elle reste au bout de l'élimination descendante au BIC | numérique |
| `rf` | son importance par permutation dépasse la meilleure copie permutée | toutes |

- **La sélection ne voit que l'entraînement.** Choisir les variables sur toutes
  les données rendrait la validation et le test optimistes. Le test modifie la
  validation et le test et exige des fréquences identiques.
- **Le modèle entier est ajusté à côté**, même graine et même validation : la
  colonne « (validation, toutes les variables) » dit ce que la sélection coûte
  ou rapporte. Cela double le temps d'entraînement.
- **Une variable qualitative compte d'un bloc**, jamais modalité par modalité.
- **`hstat_backward_bic()` lit l'accroissement de RSS sur la matrice du modèle
  complet** au lieu de réajuster chaque sous-modèle ; le test la confronte à
  `step()`. Pas de version logistique : le critère de Wald y retirerait un
  prédicteur qui sépare parfaitement les classes.
- **Deux variables très corrélées se partagent les sélections** et peuvent être
  écartées toutes deux : les paires (|r| ≥ 0,8) sont nommées.
- **Aucune variable au seuil** : aucun modèle n'est lancé, mais les fréquences
  restent affichées.
- **Bornes** : lignes par tirage et colonnes par méthode (`HSTAT_STAB_MAX_N`,
  `HSTAT_STAB_MAX_COLS`), et 120 s au plus (`HSTAT_STAB_MAX_S`), l'arrêt étant
  annoncé. Changer le seuil relit les fréquences sans refaire les tirages.
- Ridge, Lasso et Elastic-Net demandent deux colonnes : avec une seule variable
  retenue, `.ml_inapplicable()` les écarte et le dit.

Mesuré sur 18 variables dont 4 utiles, 60 tirages, 8 jeux (utiles retrouvées sur
4) : à 60 lignes, 3,25 pour `backward` et 2,38 pour `enet` ; 3,75 pour les deux
à 150 lignes ; 4 à 500. Relations linéaires : elles n'avantagent pas la forêt.

## Le modèle le plus stable se propose tout seul (1.95.0)

Demandé : que la sélection des variables stables s'applique aussi aux
régressions linéaire et logistique de l'analyse multivariée, et que, **sans
réglage manuel**, le modèle le plus stable soit proposé et comparé aux modèles
non retenus — dans l'analyse multivariée comme en Machine learning.

`hstat_choix_stable()` (`R/utils.R`) porte la règle, commune aux deux modules :
les candidats sont évalués sur **les mêmes** rééchantillonnages, et est retenu
le plus simple de ceux dont l'erreur moyenne reste à moins d'**une erreur-type**
de la plus faible (règle de Breiman et al., 1984). À complexité égale,
l'emporte celui qui est le plus souvent le meilleur (colonne « Part des
rééchantillonnages où il est le meilleur »). Chaque ligne porte son motif.

| Module | Candidats | Rééchantillonnages | Erreur | Complexité |
|---|---|---|---|---|
| Régression linéaire, logistique (multivarié) | toutes les variables, puis les variables stables d'Elastic-Net, du backward BIC (linéaire seulement) et de la forêt | validation croisée 5 plis × 10 (`hstat_cv_plis`, stratifiée par classe) | RMSE ; log-loss | coefficients, puis variables |
| Machine learning | chaque modèle coché, avec les variables stables **et** avec toutes | 200 tirages avec remise du jeu de validation (`hstat_erreurs_bootstrap`) | RMSE ; taux d'erreur | variables, puis famille (`.ML_COMPLEXITE`) |

Cinq décisions, chacune testée :

1. **L'erreur-type n'est pas la même selon le rééchantillonnage.** Sur des plis
   de validation croisée, c'est celle de la moyenne (écart-type / √plis) ; sur
   des tirages avec remise, c'est **l'écart-type des tirages lui-même**
   (`bootstrap = TRUE`). Diviser par √200 rendait la tolérance artificiellement
   étroite : le linéaire sur 18 variables passait devant le même sur les 3
   vraies variables pour 0,013 de RMSE, quand l'erreur-type valait 0,10. Le test
   pose un écart retenu sous une règle et écarté sous l'autre.
2. **La sélection n'arrête plus l'entraînement.** Case cochée par défaut en ML ;
   sans variable au seuil, ou si la sélection est impossible (trop peu de
   lignes), les modèles s'ajustent avec toutes les variables et une note le dit.
   Le test « aucune variable stable » attendait une erreur : il exige désormais
   l'ajustement et la note.
3. **La version complète d'un modèle se consulte.** En ML, chaque modèle existe
   en deux versions (`id` et `id@tout`) dans « Modèle affiché » ; le
   diagnostic, l'importance et le simulateur suivent les variables de la
   version choisie (`f$p_tout`). Le modèle proposé est présélectionné.
4. **Les résultats multivariés portent sur le modèle retenu** : coefficients,
   diagnostics et figure sont ceux de ses variables, et la carte « Choix
   automatique du modèle le plus stable » donne les candidats, la fréquence de
   sélection de chaque variable et les motifs ; le classeur ajoute les feuilles
   `Choix_du_modele` et `Stabilite_variables`. La case « Proposer
   automatiquement le modèle le plus stable » (cochée) rend l'ancien
   comportement.
5. **Un même motif d'échec ne se répète pas par méthode** (« au moins 30
   lignes » une fois, les trois méthodes nommées).

Limite assumée, et dite à l'écran : dans l'analyse multivariée, les variables
sont choisies sur toutes les lignes, si bien que l'erreur de validation croisée
des modèles réduits et les p-values du modèle retenu sont un peu optimistes. Refaire la sélection dans chaque pli
(50 × trois méthodes × 50 tirages) ne tiendrait pas dans un clic. En ML la
sélection ne voit que l'entraînement, et le choix la validation : le test reste
à l'écart.

La validation croisée est bornée : 5 000 lignes tirées au hasard au plus
(`HSTAT_CHOIX_MAX_N`, et on le dit) et 30 s, après dix plis au moins. Les plis
sont joués pour tous les candidats avant de passer au suivant, si bien qu'un
arrêt garde des comparaisons sur les mêmes plis.

Les en-têtes sont des phrases (« Modèle retenu », « Motif du choix »,
« Nombre de coefficients ») : « Retenu » ou « Motif » seuls seraient des
modalités plausibles d'un fichier.

### Revue 1.95.1 : onze défauts du choix automatique

- **La version « toutes les variables » restait celle d'avant.** La signature
  des modèles gardés ne portait que sur les variables stables : ajouter ou
  retirer une variable non stable ne réajustait rien. Elle porte aussi sur les
  jeux complets.
- **La réponse choisie parmi les prédicteurs** (« Tout sélectionner » en
  régression logistique) faisait échouer toute la validation croisée : elle
  ressortait comme la variable la plus stable. `setdiff()` la retire.
- **Les candidats se comparent sur les rééchantillonnages communs.** Un modèle
  qui échoue sur un pli (modalité rare absente de l'ajustement) échappait à
  l'erreur que les autres y payaient.
- **Une date est une quantité** dans la sélection par stabilité, comme pour
  `lm()` : en facteur, elle portait une modalité par jour.
- **Un ajustement lent s'arrête avant dix plis**, au bout de
  `HSTAT_CHOIX_ARRET_S` (60 s) et de deux plis au moins : 800 modalités sur
  5 000 lignes bloquaient le processus partagé 193 s.
- **La graine écrite et celle des tirages sont celles du calcul**, pas celle du
  champ au moment de l'affichage. Et la colonne « toutes les variables » de la
  comparaison n'apparaît que si une version complète existe : elle sortait vide.
- **La case du choix automatique porte un libellé nu**, traduit par le
  navigateur : `tr()` rendait le panneau dépendant de la langue, et passer en
  anglais effaçait la réponse et les prédicteurs choisis (vu au navigateur).
- **Ridge, Lasso ou Elastic-Net seuls avec une seule variable stable**
  arrêtaient l'entraînement ; ils s'ajustent avec toutes les variables, et une
  note le dit.
- **Une classe rare absente des 5 000 lignes tirées** faisait échouer tous les
  plis de la validation croisée.
- **Le modèle à l'erreur la plus faible est nommé avec sa version** (stables ou
  toutes) : le texte opposait un modèle à lui-même.

### Un nom de colonne ne s'exécute jamais (1.95.2)

Revue de sécurité. Les formules se composaient en collant le nom de la colonne
entre deux accents graves. Une colonne nommée
`` Y` + system("…") + `Y `` refermait la citation, et `lm()` exécutait le reste
du nom : un fichier piégé faisait tourner du code R sur le serveur, donc dans le
processus de toutes les sessions. Le défaut touchait une quarantaine de
formules (tests, post-hoc, multivarié, épidémiologie, mesures répétées,
facettes) et existait depuis le début.

- **`hstat_bt()` est la seule façon de citer un nom** dans une formule : elle
  échappe l'accent grave et la barre oblique inverse. Un test balaie les
  chaînes des sources et refuse tout accent grave collé à la main.
- **`hstat_nom_colonne()` est la seconde barrière**, à l'import et aux
  renommages : l'accent grave y devient une apostrophe. Elle couvre les paquets
  qui recollent les noms de leur côté.
- **Le test mesure l'exécution, pas la chaîne.** Un nom piégé, passé sans le
  nettoyage d'entrée, traverse les régressions, MANOVA, PERMANOVA,
  l'épidémiologie et dix-sept boutons du module de tests ; un compteur dit s'il
  s'est exécuté. L'ancienne écriture sert de témoin : elle l'incrémente.
- **emmeans 2 recolle les noms lui-même** (1.95.3) : un nom à accent grave y
  lève à l'analyse, sans s'exécuter. Seul l'import protège ce chemin. Le test
  n'exige donc un post-hoc que par Tukey (agricolae), absent de `R CMD check`,
  où Bonferroni (emmeans 2.0.5) restait seul et échouait.

Allègement du même lot :

- **`.hstat_reg_ajuste()`** ajuste le modèle pour la validation croisée comme
  pour l'AIC ; `.hstat_reg_formule()` écrit la formule partout. Son
  environnement est celui de l'appelant : `summary()` d'un `multinom` y relit
  ses arguments.
- **`.ml_version(f, clé)`** lit une version (`rf` ou `rf@tout`) : la convention
  était décodée à sept endroits. `.hstat_metrique()` lit une métrique par son
  nom (six copies).
- **Changer le seuil, la méthode ou la case ne réajuste plus les versions
  « toutes les variables »** : elles ne dépendent pas des variables stables
  (`sig_tout`).
- **`hstat_backward_bic()`** met à jour ses coefficients au lieu de refaire un QR
  par variable retirée ; mêmes sélections.

Deux défauts trouvés en chemin :

- **PLS et AFD gardaient la réponse parmi les prédicteurs.** En PLS, toutes les
  numériques sont cochées d'office : une réponse numérique s'expliquait
  elle-même. `mv_predicteurs()` et `afd_vars()` la retirent, effectif du bandeau
  des conditions compris.
- **La PLS à réponse numérique échouait** si pls n'est pas attaché :
  `pls::R2()` appelle `mvrValstats()` depuis son appelant.

## Tableaux croisés : une ligne et une colonne « Total » (1.96.0)

Signalé à l'écran : « Pourcentages du total (%) » ne donnait le total d'aucune
ligne ni d'aucune colonne. Les quatre tableaux croisés (effectifs, profils ligne,
profils colonne, pourcentages du total) portent désormais les deux marges, à
l'écran en gras comme dans les exports. `.hstat_q_marges()`
(`R/mod_qualitative.R`) les calcule.

- **Un total se lit sur les effectifs, jamais sur les pourcentages arrondis.** Sur
  l'essai signalé, la somme des cases affichées vaut 98,9 et le total juste 98,8
  (168 insectes sur 170). Une addition à la main peut donc différer d'un dixième.
- **Les marges restent dans les tableaux** : le khi², les figures, les effectifs
  attendus et les résidus ne les voient pas.
- **Une modalité déjà nommée « Total »** fait prendre à la marge le nom « Total
  général ».

## Analyses qualitatives : modalités renommées, valeurs et textes à la taille voulue (1.97.0)

Demandé à l'écran, dans « Personnaliser le graphique ». Le calcul vit dans
trois fonctions de `R/mod_qualitative.R` : `hstat_q_modalites()` relève les
modalités du graphique affiché (axe horizontal, axe vertical, légende),
`hstat_q_renommer()` les renomme, `hstat_q_valeurs()` règle les valeurs écrites.

- **Le renommage passe par les libellés de l'échelle**, jamais par les données :
  tableaux et exports gardent les noms d'origine, couleurs et palette ne bougent
  pas.
- **Un nom appartient à une variable, pas à un graphique.** L'identifiant du
  champ porte les variables analysées, la variable et la modalité : le nom suit
  d'un graphique à l'autre, et ne passe pas au « Oui » d'une autre variable.
  Un fichier rechargé repart des noms d'origine.
- **Deux modalités ne prennent pas le même nom** (`hstat_etiquettes_x()`), et
  c'est dit. La règle se rejoue tant qu'il reste un doublon (1.97.1) : avec
  Oui → « Non » et Non → « NSP », rendre son nom à « Non » créait le doublon
  suivant, et l'axe portait deux « Non ».
- **L'analyse stratifiée nomme Y comme ses autres graphiques** (`Modalite`) :
  sous `.Y`, un nom saisi sur « Distribution de Y selon X » se perdait sur
  « Observé vs attendu » (1.97.1).
- **L'identifiant d'un champ ne lit que les sélecteurs du mode lancé** (1.97.1) :
  ouvrir « Tableaux croisés » remplissait « Variable 2 », et l'analyse à une
  variable, relancée, perdait les noms saisis.
- **Changer de type d'analyse garde les variables choisies** (1.97.1) : la liste
  reconstruite revenait à la première colonne du fichier, sans un mot, et la
  relance portait sur une autre variable. Vu au navigateur.
- **« Axe X » est l'axe horizontal affiché.** Sur les barres retournées
  (`coord_flip`), le titre saisi partait sur l'axe vertical : un test figeait ce
  comportement, il exige désormais l'inverse.
- **« Tous les textes (%) »** agrandit titre, axes, graduations, légende et
  valeurs ensemble ; « Valeurs sur le graphique (%) » les seules valeurs, dont la
  marge grandit pour ne pas les rogner. Sur un nuage de mots, les mots grandissent
  mais ne se masquent pas : ils sont le graphique.
- **Les champs sont rendus même cachés** : ouvrir un `<details>` ne prévient pas
  Shiny, et la liste resterait vide.

### Un titre de figure n'est pas du balisage (1.97.1)

Revue de sécurité. ggtext lit toute image citée dans un titre : `<img src=…>`
ou `![](…)`. Un titre d'axe saisi, ou un nom de colonne pris comme titre,
faisait afficher un fichier image du serveur, ou envoyer une requête à une
adresse interne. Trouvé en corrigeant : gridtext lève sur toute balise qu'il ne
connaît pas, et markdown en fabrique avec des noms de colonnes ordinaires —
« 1. Quel est votre âge ? » (liste), « # plants » (titre), « > 5 ans », une
adresse web ou de courriel. La figure entière tombait.

- **`.hstat_sans_image()` est la seule porte vers ggtext** (`hstat_axe_titre()`
  et l'aiguillage `element_markdown`). Elle pose une classe sur l'élément ; au
  tracé, `.hstat_texte_sans_image()` ne laisse passer que les balises de style
  de gridtext (gras, italique, exposant, indice, couleur, retour à la ligne) et
  écrit le reste tel quel.
- **Le test compte les lectures d'image**, avec ggtext nu pour témoin, et trace
  treize noms qui faisaient tomber la figure. Vérifié sous ggplot2 3.4 et 4.0.
- **Un caractère déjà échappé devient son entité** (1.97.2) : « Prix \$ HT »
  affichait « Prix &#36; HT », la barre oblique échappant l'entité posée après
  elle ; et « \\[a](b) » redevenait un lien, sur lequel gridtext lève.
- **Une balise se lit en entier** (1.97.2), `style` pour seul attribut.
  `<p><b:img src=…>` commençait comme une balise permise, et le lecteur HTML y
  voyait une image : le filtre de 1.97.1 se contournait. Un titre qui commence
  par une tabulation (bloc de code) ne fait plus tomber la figure. Vérifié sur
  plus de 4 000 textes hostiles tirés au hasard : aucune image lue, aucune erreur.

### Revue du module qualitatif (1.97.2)

- **Les libellés d'une échelle restent ceux du fichier** : « jamais, souvent »
  prenait les majuscules de l'échelle type, et l'analyse ne trouvait plus rien.
- **La médiane ordinale est une modalité**, la plus basse de deux quand
  l'effectif est pair ; entre deux rangs, l'analyse s'arrêtait.
- **Chaque groupe de l'adéquation stratifiée porte toutes les modalités de Y** :
  une modalité absente compte zéro. Un groupe 10/10/0 sortait « compatible »
  avec trois parts égales.
- **Une paire se juge sur ses deux effectifs et leurs proportions attendues**,
  comme `hstat_chi2_comparaisons()` : 58 contre 42 sortait significatif sous un
  test global qui ne l'était pas.
- **La p Monte-Carlo tire par modalité** (`rmultinom`), pas individu par
  individu : 16 s et 2 Go pour 20 000 lignes. Au-delà de
  `HSTAT_Q_MODALITES_MAX` modalités, refus nommé ; l'énumération exacte s'arrête
  à `HSTAT_Q_EXACT_MAX` compositions.
- **Le lexique de sentiment suit la racinisation**, cochée par défaut : il ne
  rencontrait presque plus aucun mot.
- **Le module lit le jeu de travail** (filtré, sinon nettoyé), comme les autres :
  il restait sur `values$data`, et ignorait lignes supprimées, imputations et
  filtres.
- **Les items de Likert partagent une échelle**, lue sur tous : celle du premier
  faisait perdre les réponses aux niveaux qu'il ne portait pas.
- **L'ordre lu se dit, et la seconde variable d'une corrélation a le sien** :
  « gros < moyenne < petit », l'ordre alphabétique, inversait le rhô sans un mot.
  Une réponse hors de l'ordre déclaré est comptée.
- **Une ligne de recodage se rapproche des modalités connues**
  (`hstat_q_recode_lignes()`) : coupée au premier « = », « a=b » recodait « a ».
  « Oui » et « Oui » suivi d'un espace y sont deux modalités.
- **OR et RR s'interprètent sur les valeurs complètes**, seul le tableau est
  arrondi ; et une modalité « Autres » n'est plus confondue avec le reste.
- **Un ordre de niveaux saisi** reste quand on change l'autre variable.

#### Seconde revue (1.97.3)

- **Une mesure stratifiée garde Kruskal-Wallis.** Le refus de l'adéquation
  au-delà de 100 valeurs distinctes emportait aussi la comparaison des groupes,
  déjà calculée.
- **Un code numérique suit l'ordre déclaré** dès qu'il diffère de celui des
  nombres (échelle inversée, « 9 = sans avis » retiré) ; sinon il garde ses
  valeurs.
- **Un niveau retiré de l'ordre reste retiré** quand on choisit l'autre variable :
  le champ était reconstruit avec tous les niveaux, sans un mot.
- **« Oui  = A » se recode**, signe aligné par des espaces ou une tabulation.
- **L'énumération exacte s'arrête à `HSTAT_Q_EXACT_N_MAX` individus** : EMT coûte
  le carré de n, 12 s à 100 000 lignes.

#### Revue de l'atelier de codage (1.97.3)

- **Une étiquette porte sa question** (colonne `question`). Le même `doc_id` existe
  pour chaque question ouverte : les étiquettes de la première surlignaient le
  texte de la seconde, et entraient dans ses tableaux.
- **Charger un autre fichier vide l'atelier** : les lignes étiquetées ne sont plus
  les mêmes.
- **Un projet enregistré porte ses mémos** (`hstat_code_projet_lire()`) ; ils
  étaient perdus au rechargement.
- **Un identifiant d'étiquette ne se redonne pas** : après un retrait, deux
  étiquettes portaient le même, et en retirer une retirait l'autre.
- **Deux codes de même libellé s'affichent par leur chemin** (`hstat_code_nom()`) :
  la matrice tombait, la carte et le portrait les fondaient en un.
- **Une sélection retient sa réponse** : déposée après être passé à la suivante,
  elle y étiquetait un passage non choisi.
- **Une colonne du fichier nommée « Code » ou « Extrait »** n'écrase plus celle du
  tableau, ni une modalité « Total » la marge de la matrice.
- **Les étiquettes se posent d'un seul tenant** (`hstat_seg_lier()`) : 9 000
  étiquettes de dictionnaire passaient de 12 s à 0,6 s.
- **Une réponse se désigne par son numéro de ligne d'origine**, pas par sa
  position : une ligne supprimée au nettoyage décalait toutes les étiquettes.
- **Entre deux occurrences, la plus proche de la sélection** : un emoji décale les
  bornes du navigateur, et la première occurrence était étiquetée.
- **Un mémo de code supprimé l'est aussi dans le livre de codes**, d'où il revenait.
- **Déplacer un code refuse l'homonyme** sous le même parent.
- **L'atelier ne compare pas deux codeurs humains** : recharger un projet remplace
  le codage en cours, et l'écran conseillait de le faire.

#### Un projet `.rds` ne porte que des données (1.97.3)

Revue de sécurité. La porte « R ≥ 4.4.0 » ne suffisait pas : un environnement
déguisé en tableau, à **liaison active**, garde sa fonction à la lecture et
l'exécute dès qu'on lit une colonne. Un visiteur faisait ainsi tourner du code
sur le serveur partagé.

- **`hstat_rds_inerte()` ne laisse passer que des vecteurs et des listes**, à toute
  profondeur, dans les trois lecteurs de `.rds`. Environnement, fonction, appel ou
  objet S4 : refus nommé. Un attribut d'un autre type (pointeur de data.table,
  `terms`) est retiré.
- **Le livre de codes rechargé est converti en texte** : une colonne-liste portant
  un objet `HTML` entrait telle quelle dans la page.
