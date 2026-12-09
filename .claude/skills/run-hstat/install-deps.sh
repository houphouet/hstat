#!/usr/bin/env bash
# Installe R et les paquets de HStat dans un conteneur Ubuntu où CRAN est
# injoignable : apt d'abord, puis le miroir CRAN de GitHub pour le reste.
# Usage : bash .claude/skills/run-hstat/install-deps.sh   (en root)
set -u
export DEBIAN_FRONTEND=noninteractive
apt-get update -q >/dev/null
apt-get install -y -q r-base-core r-base-dev gfortran r-cran-dbi r-cran-dt r-cran-factominer r-cran-mass r-cran-rcolorbrewer r-cran-vim r-cran-afex r-cran-base64enc r-cran-car r-cran-cluster r-cran-colourpicker r-cran-corrplot r-cran-curl r-cran-data.table r-cran-dbscan r-cran-dplyr r-cran-e1071 r-cran-emmeans r-cran-factoextra r-cran-forecast r-cran-ggplot2 r-cran-ggrepel r-cran-ggtext r-cran-glmmtmb r-cran-glmnet r-cran-haven r-cran-htmltools r-cran-httr r-cran-jsonlite r-cran-later r-cran-lavaan r-cran-lme4 r-cran-lmertest r-cran-lmtest r-cran-magrittr r-cran-mclust r-cran-mice r-cran-multcomp r-cran-multcompview r-cran-nnet r-cran-openxlsx r-cran-proc r-cran-patchwork r-cran-plotly r-cran-pls r-cran-prophet r-cran-psych r-cran-pwr r-cran-randomforest r-cran-readxl r-cran-rlang r-cran-rpart r-cran-scales r-cran-shiny r-cran-shinycssloaders r-cran-shinydashboard r-cran-shinyjs r-cran-survival r-cran-svglite r-cran-testthat r-cran-tibble r-cran-tidyr r-cran-vegan r-cran-zip r-cran-gmp r-cran-rmpfr r-cran-suppdists r-cran-ksamples r-cran-itertools r-cran-mitools r-cran-plyr r-cran-nortest r-cran-coin r-cran-matrixstats r-cran-boot r-cran-expm r-cran-modeltools r-cran-stringdist r-cran-assertthat r-cran-combinat r-cran-miniui r-cran-labelled r-cran-highr r-cran-classint r-cran-r.cache r-cran-lamw >/tmp/hstat-apt.log 2>&1 || { tail -5 /tmp/hstat-apt.log; exit 1; }
echo "apt : OK"

# Absents d'apt. L'ordre compte : une dépendance avant le paquet qui l'exige.
# Les versions épinglées sont les dernières compatibles avec R 4.3.
GH="AlgDesign agricolae BWStest PMCMRplus ARTool tsModel dlnm@2.4.7 shades ggfittext@0.10.2 treemapify
    shinyWidgets shinyalert sortable kknn klaR poLCA clustMixType heplots Deriv@4.1.6 neuralnet
    missForest dunn.test FSA dlm EMT LambertW butcher bestNormalize FlexParamCurve questionr"
src=$(mktemp -d)
for spec in $GH; do
  p=${spec%@*}; tag=""; [ "$spec" != "$p" ] && tag=${spec#*@}
  Rscript -e "q(status = !requireNamespace('$p', quietly = TRUE))" 2>/dev/null && { echo "déjà : $p"; continue; }
  git clone -q --depth 1 ${tag:+--branch $tag} "https://github.com/cran/$p.git" "$src/$p" &&
    R CMD INSTALL "$src/$p" >"$src/$p.log" 2>&1 && echo "installé : $p" || { echo "ÉCHEC : $p"; tail -3 "$src/$p.log"; }
done
rm -rf "$src"
