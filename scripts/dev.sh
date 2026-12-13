#!/bin/sh
# Démarre, arrête et affiche l'éditeur dans la session tmux voxelite.
# Usage : scripts/dev.sh start|stop|restart|logs [lignes]
# Le travail est fait par le dev.sh de game-kit ($GAME_KIT_DIR, sinon ../game-kit).
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
GAME_KIT_DIR=${GAME_KIT_DIR:-$ROOT/../game-kit}
APP_ROOT=$ROOT GAME_KIT_PORT=${GAME_KIT_PORT:-7781} GAME_KIT_SESSION=voxelite exec "$GAME_KIT_DIR/scripts/dev.sh" "$@"
