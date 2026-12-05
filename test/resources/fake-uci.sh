#!/usr/bin/env bash
# A scripted UCI engine for the engine.process tests.
#   ok    answers a search at once
#   slow  answers a search only when told to stop
#   die   exits in the middle of a search
mode="${1:-ok}"
while IFS= read -r line; do
  case "$line" in
    uci)
      echo "id name Fake 1.0"
      echo "id author hive-chess tests"
      echo "option name MultiPV type spin default 1 min 1 max 5"
      echo "uciok"
      ;;
    isready)
      echo "readyok"
      ;;
    go*)
      case "$mode" in
        die) exit 3 ;;
        slow) ;;
        *)
          echo "info depth 1 multipv 1 nodes 10 score cp 20 pv e2e4 e7e5"
          echo "info depth 2 multipv 1 nodes 30 score cp 25 pv e2e4 e7e5 g1f3"
          echo "bestmove e2e4 ponder e7e5"
          ;;
      esac
      ;;
    stop)
      if [ "$mode" = slow ]; then
        echo "info depth 1 multipv 1 nodes 5 score cp 1 pv d2d4"
        echo "bestmove d2d4"
      fi
      ;;
    quit)
      exit 0
      ;;
  esac
done
