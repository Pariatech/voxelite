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
- `src/view.lisp` : vue de l'éditeur, sans raylib (testée) : orbite autour d'une cible sur l'axe vertical de l'origine (`view-orbit`, `view-raise`, `view-pan`, `view-zoom`, `view-frame`) et vol libre (`view-toggle-fly`, `view-fly`) ; repose sur `camera-orbit` de game-kit.
- `src/demo-model.lisp` : `make-demo-model`, modèle de démonstration en trois pièces (socle, tour enfant du socle, drapeau enfant de la tour, tourné autour de sa hampe) ; ouvert au démarrage.
- `src/history.lisp` : annuler / rétablir. Une entrée (`edit`) garde, par pièce (par objet), les voxels changés (indice, ancienne et nouvelle valeur) et les couleurs de palette changées ; historique plafonné en octets (`*history-byte-limit*`).
- `src/document.lisp` : le document ouvert (`doc-model`, `doc-path`, `doc-modified-p`, pièce active, couleur, outil = action, forme, creux, symétrie, sélection, historique). **Toute modification passe par `with-edit` et `doc-set-voxel` / `doc-set-color`** : souris, raccourcis et outils MCP partagent l'historique. `doc-revert-edit` défait l'entrée ouverte (aperçus). `begin-edit`, `doc-undo`, `doc-save` posent d'abord la sélection flottante. `doc-save`, `open-document` (chemins relatifs dans `models/`, `.vxl` ajouté).
- `src/edit.lisp` : commandes `edit-voxel` (action `:place` `:erase` `:paint` `:set`, symétrie du document autour du centre de la pièce), `edit-box`, `edit-line`, `edit-sphere` (ellipsoïde dans une boîte, creux possible), `edit-fill` (connexe par les faces, 3D ou une couche), `edit-fill-enclosed` (Poser + Remplir à la souris : une zone vide fermée du plan de la face visée, sinon des autres plans, Y d'abord ; jamais un plan ouvert), `edit-shape`.
- `src/selection.lisp` : sélection (boîte), sélection flottante (déplacer, `doc-rotate-selection`, `doc-flip-selection` : une entrée ouverte refaite à chaque changement, posée par `doc-commit-floating`), presse-papiers `*clipboard*` (copier, couper, coller, effacer).
- `src/pick.lisp` : visée dans le repère de la pièce active (`pick-ray` : `:voxel`, `:floor` ou NIL ; `pick-target` = case où poser) ; `plane-cell` pour poser en glissant.
- `src/tools.lisp` : traits de la souris (`begin-stroke`, `continue-stroke`, `stroke-thicken`, `end-stroke`) : action × forme ; les formes et la sélection se tirent sur le plan de la face visée, la molette donne l'épaisseur (une sphère est ronde d'office, la molette corrige), l'aperçu est la forme refaite (`doc-revert-edit`) ; pipette (`pick-color`).
- `src/ui.lisp`, `src/panels.lisp` : interface sans allocation ; panneau de droite (fichier, rangées de boutons `*panel-rows*` : actions, formes, creux, symétrie, sélection, tourner, retourner ; palette 16 × 16, couleur, pièce, visée, historique, sélection, message). `panel-layout` et `do-panel-buttons` servent au dessin et aux clics.
- `src/cursor.lisp` : curseur 3D et contour de la pièce active (arêtes en baguettes, maillages dynamiques de 72 quads).
- `src/editor-scene.lisp` : scène principale. Rendu en pleine résolution (`window-pixel-size`) par le shader propre de game-kit (`use-flat-shader`) : grille au sol (axe X rouge, Z bleu), modèle du document (`voxel-renderer`, `voxel-pose` ; chunks sales remaillés avant chaque dessin), contour, curseur, panneau. Vue : clic droit glissé : tourner autour de l'axe vertical de l'origine ; Espace / Maj + Espace : monter / descendre la cible (`view-raise`) ; milieu ou Maj + droit : déplacer ; molette : zoom ; F : cadrer (retour sur l'axe, même hauteur) ; Tab : vol libre (WASD/ZQSD, E/Q, Maj), Tab ou Échap pour revenir. Édition : clic gauche (glisser = un trait) ; B poser, E effacer, P peindre ; 1 à 6 : voxel, ligne, boîte, sphère, remplissage, sélection ; - et = (ou pavé - +) : taille du pinceau Voxel (cube N³, 1 à 16, `doc-brush`, `brush-box`) ; H : creux ; X Y Z : symétrie ; molette pendant une forme : épaisseur ; Ctrl + A (ou Q) / C / X / V / D : tout, copier, couper, coller, désélectionner ; flèches (selon la vue), Page haut/bas, Maj × 8 : déplacer la sélection ; R : tourner ; Suppr : effacer ; Entrée : poser ; Échap : désélectionner ; Alt + clic ou I : pipette ; [ ] : couleur ; Ctrl/Cmd + Z (ou + W, le Z de l'AZERTY) : annuler ; + Maj, ou Ctrl + Y : rétablir ; Ctrl/Cmd + S : enregistrer ; Ctrl/Cmd + N : nouveau modèle (+ Maj : abandonner les modifications) ; boutons « Pièce < > » : changer de pièce active (`doc-set-active-part`). `set-document` change de document ; `say` affiche un message. Après un changement du code des maillages : `(reload-meshes (current-scene *state*))` ; de `make-demo-model` : `(reset-demo (current-scene *state*))`.
- `src/mcp-tools.lisp` : outils `voxel_info` (JSON du modèle), `voxel_slice` (tranche en texte hexadécimal), `voxel_set` (voxels en une entrée d'historique), `voxel_file` (new, open, save ; refuse d'abandonner des modifications sans `force`), `voxel_undo`, `voxel_shape` (formes, action, symétrie), `voxel_palette` (lire, changer, couleur active), `voxel_select` (sélection, déplacer, tourner, retourner, presse-papiers). Nouveaux outils : reconnecter avec `/mcp`.
- `src/main.lisp` : `*state*` et `main`.
- `models/` : modèles (`.vxl`) ; `demo.vxl` est le modèle de démonstration.

## Plan
- `docs/implementation.md` : document d'implémentation (décisions, ce qui va dans game-kit, format, exports, outils MCP, jalons). Le lire avant d'ajouter un système.
- Les modèles (`voxel-model`, `voxel-part`, palette, maillage avec AO, pose, rendu) sont dans game-kit, `src/voxel-model.lisp` ; API dans son README, « Modèles en voxels ».
- État : jalons 0 à 3 faits. Prochain : jalon 4 (arbre de pièces, pivots, gizmo, panneau des pièces ; `voxel_part`).
- Tester à la souris par `game_input` : donner position et bouton dans le même appel ; la souris réelle reprend la main dès qu'elle bouge.
