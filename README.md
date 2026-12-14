# voxelite

Éditeur de modèles en voxels, en Common Lisp (SBCL, raylib). Il est bâti sur [game-kit](https://github.com/Pariatech/game-kit) : Claude Code peut le modifier **à chaud**, pendant qu'il tourne, et éditer les modèles par ses outils MCP.

On ébauche un modèle en gros blocs, on l'anime pièce par pièce, puis on affine : chaque pièce peut passer à une finesse ×2, ×4 ou ×8 pour être sculptée. Les modèles s'exportent en glTF et en OBJ pour les jeux, et en planches de sprites.

![Le chevalier d'essai, sculpté à la finesse ×4, dans l'éditeur](docs/chevalier.png)

## Fonctions

- **Édition :**
  - actions Poser, Effacer et Peindre ;
  - formes Voxel (pinceau cube de 1 à 16), Ligne, Boîte, Sphère, Remplir et Rond (boule qui suit la surface) ;
  - formes pleines ou creuses ;
  - symétrie X, Y, Z ;
  - pipette, palette de 256 couleurs.
- **Sélection :** boîte flottante qu'on déplace, tourne et retourne ; copier, couper, coller.
- **Pièces :**
  - arbre de pièces avec pivot, décalage et rotation de repos ;
  - créer, renommer, changer de parent, redimensionner (ancrage par axe), cacher, isoler ;
  - gizmo pour tourner et déplacer.
- **Sculpture :**
  - finesse par pièce : Subdiviser (×2, ×4, ×8 ; la forme est gardée) ou Simplifier ;
  - Adoucir (retire ce qui dépasse, comble les petits creux) ;
  - Chanfreiner (biseau à 45° sur les arêtes).
- **Animation :**
  - clips à images clés par pièce : rotation autour du pivot, déplacement ;
  - interpolation droite, douce ou en palier ;
  - timeline, lecture, mode Animer.
- **Historique :** annuler et rétablir illimités, plafonnés en mémoire. La souris, les raccourcis et les outils MCP partagent le même historique.
- **Fichiers `.vxl` :** S-expressions lisibles et comparables dans git. La lecture est sûre (rien n'est évalué).
- **Exports :**
  - **glTF** (`.glb`) : un nœud par pièce, hiérarchie et clips gardés ;
  - **OBJ** avec `.mtl` et texture de palette ;
  - **planches de sprites** : 5 directions × les images des clips, avec un fichier qui les décrit.

  Les maillages exportés sont étanches, sans jonction en T.
- **Rendu sans allocation par image**, maillage par chunks avec occlusion ambiante.

## Prérequis

- SBCL (testé avec la 2.6.10), Quicklisp ;
- raylib (Homebrew : `/opt/homebrew/lib`) ;
- [game-kit](https://github.com/Pariatech/game-kit), cloné à côté de ce dépôt (`../game-kit`), ou ailleurs avec `$GAME_KIT_DIR` ;
- tmux, pour `scripts/dev.sh` ;
- Bun, pour le pont de la console de game-kit (seulement avec Claude Code).

Les autres prérequis de game-kit sont listés dans [son README](https://github.com/Pariatech/game-kit#prérequis).

## Lancer

```sh
git clone git@github.com:Pariatech/game-kit.git
git clone git@github.com:Pariatech/voxelite.git
cd voxelite
scripts/dev.sh start      # l'éditeur dans la session tmux voxelite
scripts/dev.sh logs       # sa sortie ; aussi stop, restart
```

Avec Claude Code, `scripts/claude.sh` lance l'éditeur s'il ne tourne pas, attend son serveur MCP (port **7781**), puis ouvre Claude Code avec le channel de la console. Le jeton MCP est créé au premier lancement dans `.mcp-token`, qui est ignoré par git.

Le modèle de démonstration (`models/demo.vxl`) s'ouvre au démarrage. Les modèles s'enregistrent dans `models/`, les exports vont dans `exports/`.

## Commandes

| Vue | |
|---|---|
| Clic droit glissé | tourner autour de l'axe vertical |
| Milieu, ou Maj + droit | déplacer la vue |
| Molette | zoom |
| Espace, Maj + Espace | monter, descendre |
| F | cadrer le modèle |
| Tab | vol libre (WASD ou ZQSD, E/Q, Maj), Tab ou Échap pour revenir |

| Édition | |
|---|---|
| Clic gauche, glisser | appliquer l'outil (un glisser = une entrée d'historique) |
| B, E, P | Poser, Effacer, Peindre (Adoucir et Chanfrein : boutons du panneau) |
| 1 à 7 | Voxel, Ligne, Boîte, Sphère, Remplir, Sélection, Rond |
| `-` `=` | taille du pinceau |
| Molette pendant une forme | épaisseur |
| H | creux |
| X, Y, Z | symétrie |
| Alt + clic, ou I | pipette |
| `[` `]` | couleur précédente, suivante |
| Ctrl + A, C, X, V, D | tout sélectionner, copier, couper, coller, désélectionner |
| Flèches, Page haut/bas | déplacer la sélection (Maj : × 8) ; R : tourner ; Suppr : effacer ; Entrée : poser |
| Alt + flèches | déplacer la pièce active d'un voxel (Maj : d'un bloc) |
| Ctrl + Z, Ctrl + Maj + Z (ou Ctrl + Y) | annuler, rétablir (Ctrl + W sur un clavier AZERTY) |
| Ctrl + S, Ctrl + N | enregistrer, nouveau modèle (dans un nouvel onglet) |
| Ctrl + Maj + S | enregistrer sous : choisir le dossier comme pour ouvrir, taper le nom, Entrée (une seconde Entrée pour remplacer un fichier) ; Ctrl + S fait de même pour un modèle jamais enregistré |
| Ctrl + O | ouvrir un modèle : parcourir les dossiers (Entrée ou clic : entrer, ouvrir ; Retour arrière : dossier parent), taper pour filtrer ; Échap : fermer |
| Clic sur le nom du modèle (en haut à droite) | le renommer (Entrée : valider, Échap : annuler) ; renomme aussi son fichier |
| Ctrl + Tab, Ctrl + Maj + Tab (ou Ctrl + Page bas/haut) | onglet suivant, précédent |
| Ctrl + F4, ou clic sur x ou du milieu sur l'onglet | fermer l'onglet (Maj : sans enregistrer) ; + : nouveau modèle |
| Ctrl + E, Ctrl + Maj + E | exporter OBJ et glTF ; planche de sprites |

| Animation | |
|---|---|
| T | mode Animer |
| Flèches, Alt + flèches | tourner, déplacer la pièce active à l'image courante |
| Gizmo | tirer un anneau ou une flèche (Maj : libre, Échap : annuler) |
| K, Maj + K | poser, retirer une clé |
| I | interpolation : droite, douce, palier |
| `,` `.` (Maj : clé) ; Début, Fin | changer d'image |
| Entrée | lecture |

Sous macOS, Cmd remplace Ctrl. Le panneau de gauche gère les pièces (arbre, taille, finesse, pivot) et les clips ; celui de droite, les outils, la sélection, le pinceau et la palette.

## Outils MCP

En plus des outils `game_*` de game-kit (évaluer, recharger, capture, saisie simulée…), l'éditeur offre des outils pour travailler sur le modèle :

| Outil | |
|---|---|
| `voxel_info` | le modèle en JSON : pièces, couleurs, clips, état de lecture |
| `voxel_slice` | une tranche d'une pièce en texte hexadécimal |
| `voxel_set` | des voxels, en une entrée d'historique |
| `voxel_shape` | formes, actions (dont `smooth`, `chamfer`), symétrie |
| `voxel_select` | sélection, déplacer, tourner, retourner, presse-papiers |
| `voxel_palette` | lire, changer la palette, couleur active |
| `voxel_part` | créer, régler (nom, parent, pivot, décalage, rotation, finesse), redimensionner, supprimer des pièces |
| `voxel_keyframe` | clés et clips, lecture |
| `voxel_file` | onglets (nouveau, ouvrir, activer, fermer), enregistrer, exporter (obj, gltf, sprites) |
| `voxel_undo` | annuler, rétablir |

Le serveur n'écoute que sur `127.0.0.1` et exige le jeton. `game_eval` évalue du Lisp arbitraire : voir la section Sécurité de game-kit.

## Unités

Le modèle compte en **blocs**. Une pièce de finesse *r* a des voxels de 1/*r* bloc. Pivot, décalage et déplacements des clés sont en blocs : changer la finesse d'une pièce ne déplace ni elle, ni ses enfants, ni son animation. Les coordonnées des voxels (outils, sélection, MCP) sont en voxels de la pièce. Une pièce a au plus 256 voxels par axe.

## Tests

```sh
sbcl --non-interactive --load scripts/test.lisp
```

Les tests tournent sans fenêtre (FiveAM).

## Documentation

- [`docs/implementation.md`](docs/implementation.md) : le document d'implémentation (décisions, format `.vxl`, exports, jalons).
- [`CLAUDE.md`](CLAUDE.md) : la structure du code, fichier par fichier, et les consignes pour Claude Code.

## Licence

Copyright (C) 2026 Gabriel Pariat.

voxelite est un logiciel libre sous [GNU Affero General Public License, version 3](LICENSE) (AGPLv3), ou toute version ultérieure. Qui le modifie et le fait utiliser par d'autres, y compris par le réseau, doit leur offrir le code source de sa version.

game-kit, dont il dépend, est sous licence MIT, compatible avec l'AGPLv3.
