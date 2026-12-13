#!/bin/sh
# Lance l'application si elle ne tourne pas, puis Claude Code avec le channel
# de la console. Les arguments sont passés à claude (ex. --continue).
# Le travail est fait par le claude.sh de game-kit ($GAME_KIT_DIR, sinon ../game-kit).
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd)
GAME_KIT_DIR=${GAME_KIT_DIR:-$ROOT/../game-kit}
APP_ROOT=$ROOT GAME_KIT_PORT=${GAME_KIT_PORT:-7781} GAME_KIT_SESSION=voxelite exec "$GAME_KIT_DIR/scripts/claude.sh" "$@"
