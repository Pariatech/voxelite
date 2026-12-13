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
- `src/demo-model.lisp` : `make-demo-model`, modèle de démonstration en trois pièces (socle, tour enfant du socle, drapeau enfant de la tour, tourné autour de sa hampe), en attendant l'ouverture de fichiers.
- `src/editor-scene.lisp` : scène principale. Rendu en pleine résolution (`window-pixel-size`) par le shader propre de game-kit (`use-flat-shader`) : grille au sol (axe X rouge, Z bleu) et le modèle (`scene-model`, un `voxel-model` de game-kit, avec son `voxel-renderer` et sa `voxel-pose` ; les chunks sales sont remaillés avant chaque dessin). Clic droit glissé : tourner ; milieu ou Maj + droit : déplacer ; molette : zoom ; F : cadrer ; Tab : vol libre (WASD/ZQSD, E/Q, Maj), Tab ou Échap pour revenir. Après un changement du code des maillages : `(reload-meshes (current-scene *state*))` ; de `make-demo-model` : `(reset-demo (current-scene *state*))`.
- `src/main.lisp` : `*state*` et `main`.
- `models/` : modèles d'exemple (vide pour l'instant).

## Plan
- `docs/implementation.md` : document d'implémentation (décisions, ce qui va dans game-kit, format, exports, outils MCP, jalons). Le lire avant d'ajouter un système.
- Les modèles (`voxel-model`, `voxel-part`, palette, maillage avec AO, pose, rendu) sont dans game-kit, `src/voxel-model.lisp` ; API dans son README, « Modèles en voxels ».
- État : jalons 0 et 1 faits. Prochain : jalon 2 (visée, poser / enlever / peindre / pipette, palette à l'écran, annuler/rétablir, format `.vxl`, premiers outils `voxel_*`).
