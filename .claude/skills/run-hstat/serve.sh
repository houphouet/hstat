#!/usr/bin/env bash
# Lance HStat depuis les sources, en arrière-plan, et attend que la page réponde.
# Usage : bash .claude/skills/run-hstat/serve.sh start|stop|status [port]
set -u
cd "$(git -C "$(dirname "$0")" rev-parse --show-toplevel)"
PORT=${2:-4848}; PIDF=/tmp/hstat-$PORT.pid; LOG=/tmp/hstat-$PORT.log
case "${1:-start}" in
  start)
    [ -f "$PIDF" ] && kill -0 "$(cat "$PIDF")" 2>/dev/null && { echo "déjà lancé (pid $(cat "$PIDF"))"; exit 0; }
    nohup Rscript -e "shiny::runApp('inst/app/HStat.R', port = $PORT, host = '127.0.0.1', launch.browser = FALSE)" >"$LOG" 2>&1 &
    echo $! >"$PIDF"
    for i in $(seq 1 150); do
      code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$PORT/" 2>/dev/null)
      [ "$code" = 200 ] && { echo "prêt : http://127.0.0.1:$PORT/ (pid $(cat "$PIDF"), journal $LOG, ${i}x2 s)"; exit 0; }
      kill -0 "$(cat "$PIDF")" 2>/dev/null || { echo "R s'est arrêté :"; tail -20 "$LOG"; exit 1; }
      sleep 2
    done
    echo "pas de réponse après 300 s"; tail -20 "$LOG"; exit 1 ;;
  stop)   [ -f "$PIDF" ] && kill "$(cat "$PIDF")" 2>/dev/null; rm -f "$PIDF"; echo arrêté ;;
  status) curl -s -o /dev/null -w '%{http_code}\n' "http://127.0.0.1:$PORT/" ;;
esac
