# Document d'implémentation

Voxelite : éditeur de modèles en voxels, en Common Lisp (SBCL, raylib, game-kit), modifiable à chaud par MCP. Les modèles servent d'assets aux jeux game-kit, s'exportent en OBJ/glTF et planches de sprites, et s'animent par pièces articulées.

## 1. Décisions prises

| Sujet | Choix |
| --- | --- |
| Usage | Assets des jeux game-kit, exports standard, planches de sprites pour les billboards. |
| Couleurs | Palette indexée de 256 couleurs par modèle ; index 0 = vide. |
| Taille | Jusqu'à 256 × 256 × 256 par pièce, maillée en chunks. |
| Caméra | Orbite (par défaut) et vol libre (touche de bascule). |
| Rendu de l'éditeur | Couleurs pleines, lumière directionnelle, occlusion ambiante par sommet. |
| Outils (premier jalon utilisable) | Poser, enlever, peindre, pipette ; boîte, ligne, sphère, remplissage ; symétrie X/Y/Z ; sélection, déplacement, copier/coller, rotation et retournement ; annuler/rétablir. |
| Animation | Pièces en arbre parent/enfant avec pivots ; clips nommés d'images clés (translation et rotation en quaternion par pièce), interpolés (lerp, slerp). |
| Format natif | S-expressions (`.vxl`), voxels en suites RLE par rangée, lues par `read` avec `*read-eval*` à `nil`. |
| Chargeur pour les jeux | Module `voxel-model` dans game-kit, partagé par l'éditeur et les jeux. |
| Interface | Widgets immédiats maison, sans allocation, sur `draw.lisp`. |
| Ordre des exports | OBJ puis glTF, ensuite planches de sprites. Pas de `.vox` (MagicaVoxel) : abandonné, l'utilisateur n'en veut pas. |
| MCP | Outils `voxel_*` : Claude lit et sculpte les modèles avec l'utilisateur. Port **7781**. |

## 2. Principes

1. **Ce qui sert aux jeux va dans game-kit** : modèle de données, lecture du format, maillage, dessin et pose des pièces, maths (quaternions). L'éditeur garde les outils, l'historique, l'interface et les exports.
2. **Le modèle est indépendant de raylib.** Données, outils, historique, lecture/écriture et exports se testent sans fenêtre (FiveAM). Le GPU n'intervient qu'au maillage chargé et au dessin.
3. **Zéro allocation par image** dans la boucle (dessin, survol, interface). Une édition peut allouer (historique), pas le survol ni le dessin. Contrôle par `game_profile` en mode `alloc`.
4. **Toute modification passe par une commande** (`edit`) : poser une boîte, peindre, déplacer une sélection… La commande écrit ses voxels par `model-set-voxel`, qui note l'ancienne valeur dans l'entrée d'historique en cours et marque le chunk sale. Souris, raccourcis et outils MCP produisent les mêmes commandes, donc Claude et l'utilisateur partagent l'annulation.
5. **Seuls les chunks sales sont remaillés**, une fois par image, après les éditions.
6. **Modifiable à chaud** : état en `defvar`, réglages en `defparameter`, objets en `defclass`.

## 3. Ce qu'on ajoute à game-kit

### 3.1 Quaternions (`math3d.lisp`)

`quat` en `(simple-array single-float (4))` : `quat-identity!`, `quat-from-axis-angle!`, `quat-mul!`, `quat-slerp!`, `quat-normalize!`, `mat4-from-quat-translation!` (rotation + pivot + translation), `mat4-rotation-x!`/`z!`. Tests de valeurs connues.

### 3.2 Couleur par sommet (`render3d.lisp`)

`builder-quad` n'a qu'une couleur par quad. Ajouter `builder-quad-colors` (une couleur RGB par coin) pour l'occlusion ambiante. Choisir la diagonale du quad selon l'AO (correction d'anisotropie classique).

### 3.3 Caméra en orbite (`render3d.lisp`)

`camera-orbit camera target-x target-y target-z distance` place l'œil à l'opposé du regard (lacet et tangage de la caméra, tournés par `camera-look`). `camera-up` (avec `camera-right`) sert au déplacement de la cible, que garde la vue de l'éditeur (`src/view.lisp`). `camera-ray` donne le rayon de la souris. La caméra libre existante reste pour le vol libre.

### 3.4 Shader « propre »

Un second programme à côté du shader PS1 : couleur du sommet × (ambiante + lumière directionnelle sur la normale), sans tramage ni basse résolution. `use-flat-shader target camera light-dir ambient`. Il sert aussi aux jeux qui veulent des modèles non PS1.

### 3.5 Modèles voxel (`voxel-model.lisp`)

- `voxel-model` : palette (256 × ARGB en `(unsigned-byte 32)`), pièces, clips.
- `voxel-part` : nom, parent, taille (w h d ≤ 256), voxels en `(simple-array (unsigned-byte 8) (*))` (index de palette), pivot (en voxels, peut être demi-entier), décalage au repos dans le parent.
- `voxel-clip` : nom, durée, boucle ; par pièce, des pistes d'images clés (temps, translation, quaternion).
- Lecture/écriture du format `.vxl` (§6), dans `voxel-file.lisp` ; `voxel-part-raycast` pour viser.
- Maillage : chunks de 16³ par pièce : au pire (damier) 12 288 faces, sous les 16 384 quads d'un maillage, donc jamais de débordement. Faces cachées éliminées, AO par sommet à partir des 3 voisins de chaque coin, dans la pièce seulement.
- `voxel-pose` : matrices par pièce, préallouées. `voxel-pose-rest!` (pose de repos) ; `voxel-pose-evaluate! pose model clip time` (pose animée, sans allocation).
- `voxel-renderer` (maillages GPU des chunks, `voxel-renderer-sync`) et `draw-voxel-model shader renderer pose root-matrix`.

La grille de `grid.lisp` n'est pas reprise : elle est faite pour les mondes (types de cellules, escaliers, collisions), alors qu'une pièce n'a besoin que d'un octet par voxel et d'un maillage avec AO.

## 4. Structure de l'éditeur

```
voxelite/
  voxelite.asd           ; dépend de game-kit
  scripts/ run.lisp test.lisp dev.sh claude.sh
  .mcp.json              ; port 7781
  src/
    package.lisp
    document.lisp        ; document ouvert : modèle, pièce active, sélection, chemin, modifié ?
    history.lisp         ; entrées d'annulation (pièce, indices, anciennes et nouvelles valeurs)
    edit.lisp            ; commandes : set, box, line, sphere, fill, paint, symétrie appliquée ici
    selection.lisp       ; boîte de sélection, presse-papiers, déplacer, tourner, retourner
    pick.lisp            ; rayon souris → voxel touché + face (DDA sur la pièce active, dans son repère)
    tools.lisp           ; outils interactifs (aperçu pendant le glisser, validation au relâcher)
    ui.lisp              ; widgets immédiats : bouton, case, curseur, liste, champ texte, panneau
    panels.lisp          ; palette, outils, pièces (arbre), propriétés, timeline
    viewport.lisp        ; rendu 3D : modèle, grille au sol, boîte de la pièce, aperçu, gizmo pivot
    editor-scene.lisp    ; scène principale, raccourcis
    export/ obj.lisp gltf.lisp sprites.lisp
    mcp-tools.lisp       ; outils voxel_*
    main.lisp            ; *state*, main
  tests/                 ; sans fenêtre
  models/                ; modèles d'exemple
```

## 5. Édition

- **Viser :** rayon de la souris transformé dans le repère de la pièce active (inverse de sa matrice de pose), puis DDA dans la pièce. Sans voxel touché, le rayon touche le sol de la pièce. Le contour de la pièce active est dessiné ; une case visée hors de la pièce est signalée (panneau en rouge, message au clic).
- **Traits :** un glisser est une entrée d'historique. Poser continue sur le plan de la face visée au départ (pas d'empilement vers la caméra) ; effacer reste dans la couche du premier voxel ; peindre suit la souris.
- **Modes de clic :** poser (sur la face visée), enlever, peindre ; Alt = pipette. Clic gauche : action ; clic droit : orbite ; bouton du milieu ou Maj + clic droit : déplacement de la vue ; molette : zoom ; F : cadrer la pièce ; Tab : orbite ↔ vol libre.
- **Formes :** boîte et ligne par glisser (début → fin sur le plan de la face visée, hauteur ajustable à la molette), sphère/ellipsoïde dans une boîte, remplissage 3D connexe (même couleur) ou limité à une face.
- **Symétrie :** axes X, Y et Z activables, autour du centre de la pièce (un plan réglable viendra si besoin) ; appliquée dans `edit.lisp`, donc à tous les outils et aux outils MCP (pas à la sélection).
- **Sélection :** boîte de voxels ; flèches pour déplacer (Maj : ×8), Ctrl+C/X/V, rotation de 90° par axe, retournement ; la sélection flotte jusqu'à validation.
- **Historique :** une entrée par commande, illimitée en nombre mais plafonnée en octets (par défaut 256 Mo, les plus anciennes sont jetées). Ctrl+Z, Ctrl+Maj+Z.
- **Pièces :** créer, renommer, supprimer, changer de parent, redimensionner (ancrage réglable), régler le pivot (gizmo), cacher, isoler.
- **Animation :** timeline du clip actif ; poser une image clé pour la pièce sélectionnée (rotation par gizmo ou champs numériques) ; lecture, boucle, vitesse. On édite les voxels en pose de repos ; l'aperçu de pose se joue à part.

## 6. Format `.vxl`

```lisp
(:voxelite 1
 :palette #(#xff000000 #xff3a2f2b ...)          ; 256 ARGB, index 0 ignoré
 :parts ((:name "torse" :parent nil :size (8 10 4)
          :pivot (4.0 0.0 2.0) :offset (0.0 6.0 0.0)
          :voxels ((y z (x0 count index) ...) ...))  ; RLE par rangée, rangées vides omises
         (:name "tete" :parent "torse" ...))
 :clips ((:name "marche" :duration 1.0 :loop t
          :tracks (("bras-g" (0.0 :rot (0 0 0 1) :pos (0 0 0)) (0.5 :rot (...)) ...)))))
```

Lecture par `read` sous `with-standard-io-syntax`, `*read-eval*` à `nil`, package dédié ; validation stricte (tailles, index, noms de parents). Le numéro de version permet de migrer.

## 7. Exports

1. **OBJ** (+ MTL, texture palette 256 × 1) : une pièce par `o`, en pose de repos. Maillage glouton (greedy) pour réduire les faces, sans AO.
2. **glTF 2.0** (`.glb`) : un nœud par pièce, hiérarchie et pivots conservés, clips exportés en animations (translation, rotation, interpolation linéaire). Couleurs par sommet ou texture palette.
3. **Planches de sprites** : rendu hors écran du modèle sous N directions (8 par défaut, tout le tour : en miroir, une arme passerait dans l'autre main ; ou 5 dessinées + 3 en miroir, que `sprite-sheet.lisp` de rogue-dungeon-crawler lit aussi) × images des clips, dans une planche PNG ; taille de cellule, pas entre images, angle de caméra et avant du modèle réglables. PNG non compressé (stocké) : à compresser plus tard si les planches deviennent lourdes.

## 8. Outils MCP

| Outil | Rôle |
| --- | --- |
| `voxel_info` | Modèle ouvert : pièces, tailles, palette utilisée, clips, sélection. |
| `voxel_slice` | Une tranche d'une pièce en texte (un caractère par index), pour que Claude « voie » le modèle. |
| `voxel_set` | Liste de voxels `(x y z index)` dans une pièce. |
| `voxel_shape` | Boîte, ligne, sphère, remplissage, avec l'index et la symétrie courante. |
| `voxel_palette` | Lire ou fixer des couleurs. |
| `voxel_select` | Sélection, déplacer, tourner, retourner, copier, couper, coller. |
| `voxel_part` | Créer, régler (parent, pivot, décalage), redimensionner une pièce. |
| `voxel_keyframe` | Poser une image clé. |
| `voxel_file` | Nouveau, ouvrir, enregistrer, exporter. |
| `voxel_undo` | Annuler / rétablir. |

Chaque outil passe par `call-in-main-thread` et par les commandes du §2.4 : une modification de Claude s'annule comme une autre. `game_screenshot` montre le résultat.

## 9. Jalons

0. ✅ **Projet** : `voxelite.asd`, scripts (port 7781), `.mcp.json`, scène vide qui tourne, tests qui passent. Quaternions, `builder-quad-colors`, `camera-orbit`, shader propre dans game-kit.
1. ✅ **Voir un modèle** : `voxel-model` (données, maillage par chunks avec AO, dessin), une pièce d'exemple codée en dur, caméra en orbite et vol libre, grille au sol.
2. ✅ **Éditer** : visée, poser / enlever / peindre / pipette, palette à l'écran (premiers widgets), annuler/rétablir, lecture/écriture `.vxl`. Outils `voxel_info`, `voxel_slice`, `voxel_set`, `voxel_file`, `voxel_undo`.
3. ✅ **Outils complets** : formes, remplissage, symétrie, sélection et presse-papiers ; `voxel_shape`, `voxel_palette`, `voxel_select`. → *premier jalon utilisable.*
4. ✅ **Pièces** : arbre de pièces, pivots, gizmo, panneau ; `voxel_part`. Le gizmo montre le pivot (repère X Y Z) ; on le place d'un clic (outil Pivot) ou par `voxel_part`, on déplace la pièce par Alt + flèches. Renommer et la rotation de repos passent par `voxel_part` (pas encore de champ texte).
5. ✅ **Export OBJ puis glTF** (pose de repos). Couleurs par une texture palette 256 × 1 (aussi pour glTF, plutôt que des couleurs par sommet : lue partout). Nœuds glTF à l'origine du pivot : translation = décalage + pivot − pivot du parent, sommets − pivot.
6. ✅ **Animation** : clips, timeline, images clés, lecture ; export glTF des animations ; `voxel_keyframe`. Une clé donne la rotation de la pièce autour de son pivot (elle remplace celle de repos) et un déplacement ajouté au décalage ; l'éditeur compte en images (24 par seconde). Mode Animer (T) : la vue montre la pose, clic sur une pièce pour l'activer, flèches pour la tourner (une clé posée à l'image courante). glTF : deux canaux par pièce animée, clés complétées en 0 et à la fin, boucle dans `extras` ; vérifié dans Blender. Ensuite : gizmo à poignées (anneaux pour tourner, flèches pour déplacer, autour du pivot, aux axes du parent ; crans de 15° et d'un voxel, Maj : libre ; Échap annule ; en mode Animer il pose une clé, au repos avec l'outil Pivot il règle rotation et décalage de repos) et interpolation par clé (droite, douce, palier ; glTF : clés gardées en LINEAR ou STEP, sinon échantillonnées à chaque image).
7. ✅ **Planches de sprites** et chargement d'un modèle dans rogue-dungeon-crawler (validation du module game-kit en conditions réelles). Planches : `export/sprites.lisp`, rendu hors écran par le shader propre (fond transparent, `read-render-target-rgba` de game-kit), vue orthographique de face (ou `pitch`), lumière fixe par rapport à la caméra, cadrage commun à toutes les cases ; description `.lisp` lue par `read-sprite-sheet-description` de rogue-dungeon-crawler. Chargement dans le jeu : **en glTF, pas en `.vxl`** (choix de l'utilisateur : un format standard) ; game-kit a un lecteur glTF général (`gltf.lisp` : `.glb` et `.gltf`, hiérarchie, couleur de base, animations LINEAR / STEP / CUBICSPLINE, pose sans allocation, dessin par le shader PS1 ou propre). La scène d'essai du jeu montre un coffre et un chevalier en glTF et le même chevalier en planche de sprites.
8. ✅ **Sculpture** (idée de l'utilisateur ; plan détaillé plus bas, « Jalon 8 ») : ébaucher en gros blocs, puis subdiviser (×2, ×4, ×8) pour sculpter et ajouter du détail. Piste retenue : une taille de voxel par pièce (« Subdiviser » coupe chaque bloc en 2³, 4³ ou 8³ de même couleur ; un détail fin va dans une pièce enfant plus fine), puis des pinceaux de sculpture (creuser / ajouter au pinceau rond, adoucir, chanfreiner). Écartée pour l'instant : la subdivision bloc par bloc (octree : tout le stockage, le maillage et les outils à refaire, jonctions en T entre tailles).

### Jalon 8 : sculpture ✅

**Idée.** On ébauche en gros blocs, puis on affine : une pièce passe à une
finesse ×2, ×4 ou ×8 (chaque bloc devient 2³, 4³ ou 8³ voxels de sa couleur,
la forme ne bouge pas), et on la sculpte : creuser, ajouter, adoucir, petits
détails. Un détail plus fin qu'une pièce va dans une pièce enfant plus fine.

**Unités.** L'unité du modèle est le **bloc** (le voxel d'aujourd'hui). Chaque
pièce a une **finesse** `r` ∈ {1, 2, 4, 8} : ses voxels mesurent 1/r bloc. Ce
qui place les pièces est **en blocs** : décalage, pivot, déplacements des clés,
taille affichée. Ainsi, subdiviser une pièce ne déplace rien : ni elle, ni ses
enfants, ni ses clés. Les coordonnées des voxels (outils, sélection, `voxel_set`,
`voxel_slice`) restent celles de la pièce, en voxels fins. La finesse est
absolue (par rapport au bloc), pas relative au parent ; une nouvelle pièce
enfant prend celle de son parent.

**game-kit (`voxel-model.lisp`, `voxel-file.lisp`, shaders).**
- `voxel-part-resolution` (1 par défaut). La pose garde deux matrices par
  pièce : le **repère** (en blocs, sans l'échelle : celui que voient les
  enfants, le gizmo, les clés) et la matrice des **voxels** = repère × échelle
  1/r (dessin, visée, boîtes). `voxel-pose-matrix` reste celle des voxels (rien
  ne change pour le code qui l'utilise) ; `voxel-pose-frame` donne le repère.
  Sans allocation, comme aujourd'hui.
- Le pivot, aujourd'hui en voxels de la pièce, passe en blocs ; pour r = 1
  c'est la même valeur.
- `.vxl` version 2 : `:resolution r` par pièce (omis si 1). Un fichier version 1
  se lit tel quel (tout à r = 1) ; on écrit toujours la version 2.
- Shaders (PS1 et propre) : la normale est mise à l'échelle par la matrice du
  modèle (longueur 1/r) ; le test « sommet sans normale » (`dot(n, n) > 0.25`)
  doit se faire sur la normale du sommet avant transformation, puis normaliser.
  Sinon une pièce fine serait éclairée sans direction.
- Limite : 256 voxels par axe et par pièce. Une pièce de 40 blocs ne passe pas
  à ×8 (320) : la commande refuse et le dit. Mémoire : 1 octet par voxel ; une
  pièce de 256³ fait 16 Mo, son entrée d'historique aussi.

**voxelite.**
1. **Subdiviser / Simplifier** (`doc-set-part-resolution doc index r`, une
   entrée d'historique de structure) : ×k recopie chaque voxel en k³ ;
   l'inverse garde, par cellule de k³, la couleur la plus présente si au moins
   la moitié est pleine, sinon vide (perte de détail, d'où l'annulation).
   Panneau des pièces : rangée « Finesse » ×1 ×2 ×4 ×8 (le bouton actif est
   la finesse courante) ; taille affichée en voxels et en blocs. `voxel_part`
   `set` avec `resolution` ; `voxel_info` la donne.
2. **Tout ce qui suppose des voxels d'un bloc** passe par la finesse :
   visée (`pick.lisp` : l'inverse de la matrice n'est plus rigide, utiliser
   S⁻¹ × inverse rigide du repère), contour, curseur et grille de la pièce
   active (les traits gardent une épaisseur constante), symétrie (centre de la
   pièce, inchangé), changement de parent et redimensionnement (pivot et
   décalage en blocs), gizmo (au repère, en blocs ; flèches par crans d'un voxel
   de la pièce), Alt + flèches (un voxel de la pièce, Maj : un bloc).
3. **Exports** : glTF et OBJ mettent chaque pièce à son échelle (sommets × 1/r ×
   `scale`) ; glTF garde les nœuds en blocs. Planches : rien à changer (la pose
   suffit). Le maillage étanche (jonctions en T) reste par pièce.
4. **Pinceaux de sculpture** (nouvelle forme « Rond », pour Poser, Effacer,
   Peindre) : une boule de rayon R voxels (1 à 16, - et = comme le pinceau
   cube) centrée sur la case visée, appliquée le long du trait ; Effacer creuse
   dans la surface visée, Poser ajoute sur la face visée. Symétrie appliquée.
5. **Adoucir** (nouvelle action, à la souris dans une boule de rayon R, ou
   sur la sélection) : un voxel plein entouré de moins de 9 pleins sur ses 26
   voisins est retiré ; un vide entouré de plus de 17 pleins est rempli (de la
   couleur la plus présente autour). Un passage par trait, sur un instantané
   (pas d'effet de cascade dans le même passage). Les seuils seront réglés à
   l'essai. Fait : seuils 9 et 17 (règle symétrique), boule de rayon 2 au
   moins à la souris ; boutons « Adoucir sél. » pour la sélection.
6. **Chanfreiner** (nouvelle action, dans une boule de rayon R ou sur la
   sélection, largeur L voxels) : L passages ; chacun retire les voxels pleins
   qui ont du vide sur deux faces perpendiculaires (une arête vive, ou un
   coin), sur un instantané du passage. Les arêtes deviennent un biseau à 45°
   de L voxels ; les faces planes ne bougent pas.

**Étapes et vérifications.** (a) game-kit : finesse, pose à deux matrices,
`.vxl` v2, shaders ; tests (pose d'une pièce ×2 et de son enfant, aller-retour
v1 → v2, pas d'allocation). (b) voxelite : Subdiviser / Simplifier, visée,
panneau, MCP, exports ; tests (la forme ne bouge pas, annulation, la visée
d'une pièce ×4, glTF d'une pièce ×2 aux mêmes bornes dans Blender). (c)
pinceau Rond, Adoucir et Chanfreiner ; tests sur des formes connues (un cube
adouci perd ses coins ; un cube chanfreiné de L garde ses faces et perd
L(L+1)/2 voxels par arête et par tranche). Essai à la souris, benchmark (0 octet par image), un commit par
étape.

**Pas maintenant.** Subdivision bloc par bloc (octree), finesse ×16, finesse
différente selon les axes, pinceaux « gonfler » et « aplatir ».

**Décidé avec l'utilisateur** : finesse ×8 au plus ; Simplifier garde la
couleur la plus présente si la cellule est au moins à moitié pleine ; le
chanfrein est dans ce jalon.

### À faire plus tard (animation)

Proposé, pas encore fait, à peu près du plus utile au moins urgent :
- **Pose miroir** : copier la pose d'une pièce sur sa jumelle (bras-g ↔ bras-d), et décaler d'une demi-boucle : un cycle de marche en deux clés.
- **Rotation libre au gizmo** : tirer le centre blanc tourne la pièce comme une boule (trackball).
- **Courbes lisses à travers les clés** : Catmull-Rom pour le déplacement, squad pour la rotation (plus d'arrêt à chaque clé) ; export échantillonné ou en CUBICSPLINE avec tangentes.
- **Clés sur la timeline** : les glisser pour changer leur image, copier-coller une clé ou une pose.
- **Pelures d'oignon** : poses des images voisines en transparence.
- **Fermer la boucle** : garder la dernière image égale à la première (option), ou avertir si elles diffèrent.
- **Angles affichés** : rotation X Y Z de la pièce active à l'image courante, dans le panneau.
- **Éditeur de courbes** (tangentes à la main) : beaucoup d'interface, en dernier.

## 10. Tests

Sans fenêtre (`sbcl --non-interactive --load scripts/test.lisp`) : quaternions et slerp ; aller-retour `.vxl` ; chaque commande d'édition et son annulation (contenu identique après annuler) ; symétrie ; rotation et retournement de sélection ; remplissage ; nombre de faces et valeurs d'AO d'un maillage connu ; pose d'une hiérarchie ; validité structurelle des exports OBJ et glTF (relecture du JSON, tailles des tampons) ; absence d'allocation du survol et de l'évaluation de pose (`sb-ext:get-bytes-consed`).

## 11. Risques et questions ouvertes

- **Interface immédiate** : saisie de texte, focus et défilement demandent du soin ; commencer par le strict nécessaire (boutons, palette, liste de pièces).
- **AO d'une pièce à l'autre** : l'occlusion ne voit que la pièce (le pied d'une pièce posée sur une autre n'est pas assombri). Voulu, puisque les pièces bougent ; à revoir si c'est gênant sur des modèles statiques en plusieurs pièces.
- **AO et maillage glouton** sont incompatibles : l'éditeur maille sans fusion (avec AO), les exports fusionnent (sans AO, ou AO cuite en texture plus tard).
- **Taille de l'historique** sur des remplissages de 256³ (16 Mo par entrée au pire) : plafond en octets, et entrées compactes (indices + valeurs).
- **Interpolation des rotations libres** : les voxels tournés ne sont plus alignés ; c'est voulu pour l'animation, mais l'édition se fait toujours en pose de repos.
- **Modifs de game-kit** : la bibliothèque sert à d'autres projets ; chaque ajout garde la compatibilité et ses tests.
