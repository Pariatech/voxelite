# voxelite

Éditeur de modèles en voxels, en Common Lisp (SBCL, raylib), modifiable à chaud par MCP.

## Démarrage
- Le noyau est la bibliothèque **game-kit**, dépôt à part, attendue dans `../game-kit` (ou `$GAME_KIT_DIR`). Son `README.md` donne l'API et les règles (dessin sans allocation, rechargement, saisie…). Le package `voxelite` utilise `game-kit` (`:use`).
- Projet de référence : `../rogue-dungeon-crawler` (même structure, mêmes scripts).
- `scripts/dev.sh start|stop|restart|logs` gère l'éditeur dans la session tmux `voxelite`.
- `scripts/claude.sh [arguments de claude]` lance l'éditeur s'il ne tourne pas, attend le serveur MCP, puis ouvre Claude Code avec le channel de la console.
- **Port MCP : 7781** (rogue-company 7777, business-simulator 7778, pallet-optimizer 7779, rogue-dungeon-crawler 7780). Fixé dans `scripts/dev.sh`, `scripts/claude.sh` et `.mcp.json`.
- L'éditeur doit tourner avant d'utiliser les outils MCP. Sinon, reconnecter avec `/mcp`.
- Tests : `sbcl --non-interactive --load scripts/test.lisp` (sans fenêtre).
- Une fenêtre sans focus est ralentie par macOS (environ 9 images/s) : mesurer avec `game_benchmark` en variante `scene`.

## Structure
- `src/package.lisp` : package.
- `src/view.lisp` : vue de l'éditeur, sans raylib (testée) : orbite autour d'une cible (`view-orbit`, `view-pan`, `view-zoom`, `view-frame`) et vol libre (`view-toggle-fly`, `view-fly`) ; repose sur `camera-orbit` de game-kit.
- `src/editor-scene.lisp` : scène principale. Rendu en pleine résolution (`window-pixel-size`) par le shader propre de game-kit (`use-flat-shader`) : grille au sol (axe X rouge, Z bleu) et modèle de démonstration (`*demo-cubes*`, en attendant le modèle voxel du jalon 1). Clic droit glissé : tourner ; milieu ou Maj + droit : déplacer ; molette : zoom ; F : cadrer ; Tab : vol libre (WASD/ZQSD, E/Q, Maj), Tab ou Échap pour revenir. Après un changement des maillages : `(reload-meshes (current-scene *state*))`.
- `src/main.lisp` : `*state*` et `main`.
- `models/` : modèles d'exemple (vide pour l'instant).

## Plan
- `docs/implementation.md` : document d'implémentation (décisions, ce qui va dans game-kit, format, exports, outils MCP, jalons). Le lire avant d'ajouter un système.
- État : jalon 0 fait (projet, quaternions, `builder-quad-colors`, caméra en orbite, `camera-ray`, shader propre dans game-kit). Prochain : jalon 1, module `voxel-model` dans game-kit.
