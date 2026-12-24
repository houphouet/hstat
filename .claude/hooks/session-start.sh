#!/bin/bash
# Installe R et les paquets de HStat au démarrage d'une session Claude Code
# dans le nuage. Ne refait rien tant que les fichiers qui décident de
# l'installation n'ont pas changé.
set -euo pipefail

if [ "${CLAUDE_CODE_REMOTE:-}" != "true" ]; then
  exit 0
fi

cd "${CLAUDE_PROJECT_DIR:-.}"

bib=/usr/local/lib/R/site-library
hashes="$bib/.hstat-session-start.sha256"
# DESCRIPTION sans sa ligne Version : chaque commit monte la version, et le
# hook reinstallerait sinon a chaque session.
signature() {
  { cat .claude/hooks/session-start.sh .claude/skills/run-hstat/install-deps.sh
    grep -v '^Version:' DESCRIPTION; } | sha256sum | cut -d' ' -f1
}
if [ "$(cat "$hashes" 2>/dev/null)" != "$(signature)" ]; then
  rm -f "$hashes"
  bash .claude/skills/run-hstat/install-deps.sh
  # Sans ces trois paquets, la suite de tests ne démarre pas.
  Rscript -e 'ok <- vapply(c("testthat", "shiny", "shinydashboard"), requireNamespace, logical(1), quietly = TRUE); if (!all(ok)) { message("absents : ", paste(names(ok)[!ok], collapse = ", ")); quit(status = 1) }'
  mkdir -p "$bib"
  signature > "$hashes"
fi

# Les sources sont en UTF-8 : en locale C, R décode mal les accents.
if [ -n "${CLAUDE_ENV_FILE:-}" ]; then
  echo 'export LANG=C.UTF-8 LC_ALL=C.UTF-8' >> "$CLAUDE_ENV_FILE"
fi
