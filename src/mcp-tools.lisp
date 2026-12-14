(in-package #:voxelite)

;;; Outils MCP de l'éditeur (docs/implementation.md, §8), en plus des game_* de
;;; game-kit. Ils passent par le document et son historique, sur le thread
;;; principal : une modification faite par Claude s'annule comme une autre.
;;; Nouveaux outils : reconnecter avec /mcp pour les voir.

(defun require-editor ()
  (let ((scene (current-scene *state*)))
    (unless (typep scene 'editor-scene)
      (error "La scène courante n'est pas l'éditeur."))
    scene))

(defparameter *export-run-timeout* 120
  "Secondes accordées à un export sur le thread principal (une planche de
sprites en 16 directions dépasse de loin les 2 s d'une tâche ordinaire). Une
tâche interrompue au milieu d'un rendu hors écran peut laisser le GPU dans un
état faux et faire planter l'éditeur : mieux vaut attendre.")

(defmacro in-editor ((scene doc &rest options) &body body)
  "BODY sur le thread principal, avec la scène et le document de l'éditeur.
OPTIONS : celles de CALL-IN-MAIN-THREAD (:run-timeout, :wait)."
  `(call-in-main-thread
    (lambda ()
      (let* ((,scene (require-editor))
             (,doc (scene-document ,scene)))
        (declare (ignorable ,scene ,doc))
        ,@body))
    ,@options))

(defun part-designator (part)
  "Nom ou index (JSON) d'une pièce, ou NIL pour la pièce active."
  (etypecase part
    (null nil)
    (string (or (ignore-errors (parse-integer part)) part))
    (integer part)))

(defun argb-hex (argb)
  (format nil "#~6,'0X" (ldb (byte 24 0) argb)))

(defun parse-hex-color (text)
  "#RRGGBB ou RRGGBB → ARGB opaque."
  (let ((hex (string-left-trim "#" text)))
    (unless (and (= 6 (length hex)) (every (lambda (c) (digit-char-p c 16)) hex))
      (error "Couleur ~s : attendu #RRGGBB." text))
    (logior #xff000000 (parse-integer hex :radix 16))))

(defun selection-info (doc)
  (let ((box (doc-selection doc)))
    (and box (ht "from" (subseq box 0 3) "to" (subseq box 3)
                 "floating" (json-value (and (doc-floating doc) t))))))

(defun part-info (model index)
  (let ((part (voxel-model-part model index)))
    (ht "index" index
        "name" (voxel-part-name part)
        "parent" (let ((p (voxel-part-parent part))) (if (minusp p) nil p))
        "size" (list (voxel-part-width part) (voxel-part-height part) (voxel-part-depth part))
        "resolution" (voxel-part-resolution part)
        "pivot" (list (voxel-part-pivot-x part) (voxel-part-pivot-y part) (voxel-part-pivot-z part))
        "offset" (list (voxel-part-offset-x part) (voxel-part-offset-y part) (voxel-part-offset-z part))
        "rotation" (coerce (voxel-part-rotation part) 'list)
        "voxels" (voxel-part-count part)
        "visible" (json-value (voxel-part-visible-p part)))))

(defun document-info (doc)
  (let ((model (doc-model doc)))
    (ht "file" (or (doc-path doc) nil)
        "modified" (json-value (doc-modified-p doc))
        "tool" (string-downcase (doc-tool doc))
        "color" (doc-color doc)
        "shape" (string-downcase (doc-shape doc))
        "hollow" (json-value (doc-hollow-p doc))
        "symmetry" (format nil "~{~a~}" (mapcar (lambda (a) (char "xyz" a)) (doc-symmetry doc)))
        "color_hex" (argb-hex (aref (voxel-model-palette model) (doc-color doc)))
        "active_part" (doc-active-part doc)
        "isolated" (json-value (doc-isolated-p doc))
        "parts" (loop for i below (voxel-model-part-count model)
                      collect (part-info model i))
        "colors_used" (let ((used (make-hash-table :test #'equal))
                            (palette (voxel-model-palette model)))
                        (loop for part across (voxel-model-parts model)
                              do (loop for index across (voxel-part-voxels part)
                                       unless (zerop index)
                                         do (setf (gethash (princ-to-string index) used)
                                                  (argb-hex (aref palette index)))))
                        used)
        "selection" (selection-info doc)
        "clipboard" (and *clipboard* (list (floating-width *clipboard*) (floating-height *clipboard*)
                                           (floating-depth *clipboard*)))
        "clips" (loop for clip across (voxel-model-clips model)
                      collect (ht "name" (voxel-clip-name clip)
                                  "frames" (clip-frames clip)
                                  "loop" (json-value (voxel-clip-loop-p clip))
                                  "parts" (map 'list #'voxel-track-part (voxel-clip-tracks clip))))
        "animation" (animation-info doc)
        "undo" (length (history-undo (doc-history doc)))
        "redo" (length (history-redo (doc-history doc))))))

(defun animation-info (doc)
  (let ((clip (doc-clip doc)))
    (ht "clip" (if clip (voxel-clip-name clip) nil)
        "frame" (doc-frame doc)
        "fps" *animation-fps*
        "animating" (json-value (doc-animating-p doc))
        "playing" (json-value (doc-playing-p doc)))))

(defun clip-info (clip)
  (ht "name" (voxel-clip-name clip)
      "frames" (clip-frames clip)
      "fps" *animation-fps*
      "loop" (json-value (voxel-clip-loop-p clip))
      "tracks" (map 'list (lambda (track)
                            (ht "part" (voxel-track-part track)
                                "keys" (map 'list (lambda (key)
                                                    (ht "frame" (time-frame (voxel-key-time key))
                                                        "offset" (list (voxel-key-x key) (voxel-key-y key)
                                                                       (voxel-key-z key))
                                                        "rotation" (coerce (voxel-key-rotation key) 'list)
                                                        "interpolation" (string-downcase
                                                                         (voxel-key-interpolation key))))
                                            (voxel-track-keys track))))
                    (voxel-clip-tracks clip))))

(define-mcp-tool "voxel_info" ()
    "Le modèle de l'onglet actif en JSON, et les onglets (tabs, active_tab) : fichier, modifié ?, outil, couleur active, pièces
(index, nom, parent, taille W H D, pivot, décalage, nombre de voxels), couleurs
utilisées (index → #RRGGBB), tailles de l'historique. Repère : X vers la droite,
Y vers le haut, Z vers l'avant ; le voxel (x y z) occupe le cube
(x y z)–(x+1 y+1 z+1) de sa pièce."
  (in-editor (scene doc)
    (let ((info (document-info doc))
          (tabs (scene-tabs scene)))
      (setf (gethash "active_tab" info) (tab-set-active tabs)
            (gethash "tabs" info) (loop for i below (tab-count tabs)
                                        for tab-doc = (tab-document (tab-at tabs i))
                                        collect (ht "title" (doc-title tab-doc)
                                                    "file" (or (doc-path tab-doc) nil)
                                                    "modified" (json-value (doc-modified-p tab-doc)))))
      (with-output-to-string (s) (yason:encode info s)))))

(defun slice-text (part axis coordinate)
  "Tranche de PART en texte : deux chiffres hexadécimaux par voxel (index de
palette), .. pour le vide."
  (let ((w (voxel-part-width part)) (h (voxel-part-height part)) (d (voxel-part-depth part)))
    (with-output-to-string (s)
      (flet ((row (count cell)
               (dotimes (i count)
                 (let ((index (funcall cell i)))
                   (if (zerop index) (write-string ".." s) (format s "~2,'0X" index))))
               (terpri s)))
        (ecase axis
          (:y (unless (< -1 coordinate h) (error "Y = ~d hors de 0 à ~d." coordinate (1- h)))
           (format s "Tranche Y = ~d de ~s : une ligne par Z (0 en haut), X vers la droite (0 à ~d).~%"
                   coordinate (voxel-part-name part) (1- w))
           (dotimes (z d) (row w (lambda (x) (voxel-part-voxel part x coordinate z)))))
          (:z (unless (< -1 coordinate d) (error "Z = ~d hors de 0 à ~d." coordinate (1- d)))
           (format s "Tranche Z = ~d de ~s : une ligne par Y (~d en haut), X vers la droite (0 à ~d).~%"
                   coordinate (voxel-part-name part) (1- h) (1- w))
           (loop for y from (1- h) downto 0
                 do (row w (lambda (x) (voxel-part-voxel part x y coordinate)))))
          (:x (unless (< -1 coordinate w) (error "X = ~d hors de 0 à ~d." coordinate (1- w)))
           (format s "Tranche X = ~d de ~s : une ligne par Y (~d en haut), Z vers la droite (0 à ~d).~%"
                   coordinate (voxel-part-name part) (1- h) (1- d))
           (loop for y from (1- h) downto 0
                 do (row d (lambda (z) (voxel-part-voxel part coordinate y z))))))))))

(define-mcp-tool "voxel_slice"
    ((part "part" "string" "Pièce : nom ou index. Par défaut, la pièce active.")
     (axis "axis" "string" "Axe perpendiculaire à la tranche (y par défaut : vue de dessus)."
           :enum ("x" "y" "z"))
     (index "index" "integer" "Coordonnée de la tranche sur cet axe." :required t))
    "Une tranche d'une pièce en texte, pour voir le modèle : deux chiffres
hexadécimaux par voxel (index de palette, voir voxel_info pour les couleurs),
.. pour le vide."
  (in-editor (scene doc)
    (slice-text (doc-part doc (part-designator part))
                (if axis (intern (string-upcase axis) :keyword) :y)
                index)))

(define-mcp-tool "voxel_set"
    ((voxels "voxels" "array" "Liste de [x, y, z, index] : index de palette 1 à 255, 0 pour effacer." :required t)
     (part "part" "string" "Pièce : nom ou index. Par défaut, la pièce active.")
     (label "label" "string" "Libellé dans l'historique."))
    "Change des voxels d'une pièce, en une seule entrée d'historique (une
annulation défait tout). Les voxels hors de la pièce sont ignorés. Renvoie le
nombre de voxels changés."
  (in-editor (scene doc)
    (let ((target (doc-part doc (part-designator part)))
          (changed 0) (outside 0))
      (dolist (voxel voxels)
        (unless (and (listp voxel) (= 4 (length voxel)) (every #'integerp voxel)
                     (<= 0 (fourth voxel) 255))
          (error "Voxel ~s : attendu [x, y, z, index] avec index de 0 à 255." voxel)))
      (with-edit (doc (or label "Claude : voxels"))
        (dolist (voxel voxels)
          (destructuring-bind (x y z index) voxel
            (cond ((not (voxel-part-in-bounds-p target x y z)) (incf outside))
                  ((doc-set-voxel doc target x y z index) (incf changed))))))
      (format nil "~d voxel~:p changé~:p dans ~s~[~:;, ~:*~d hors de la pièce~]."
              changed (voxel-part-name target) outside))))

(define-mcp-tool "voxel_file"
    ((action "action" "string" "new : nouveau modèle (nouvel onglet) ; open : ouvrir (nouvel onglet, ou celui où le fichier est déjà ouvert) ; save : enregistrer ; export : exporter (format) ; tab : activer l'onglet tab ; close : fermer l'onglet tab (l'actif par défaut)."
             :required t :enum ("new" "open" "save" "export" "tab" "close"))
     (tab "tab" "integer" "Pour tab et close : index de l'onglet (0 = le premier ; voxel_info les liste).")
     (export-format "format" "string" "Pour export : obj (+ .mtl et texture palette), gltf (.glb, hiérarchie des pièces, clips) ou sprites (planche PNG : 8 rangées de directions, de face et tout le tour par la droite (ou 5 avec directions, le jeu fait le reste en miroir) × les images des clips, + sa description .lisp pour make-sprite-sheet de rogue-dungeon-crawler). obj et gltf par défaut."
             :enum ("obj" "gltf" "sprites"))
     (clips "clips" "array" "Pour sprites : noms des clips (tous par défaut).")
     (step "step" "integer" "Pour sprites : une image de la planche toutes les step images du clip (2 par défaut : 12 images/s).")
     (cell "cell" "integer" "Pour sprites : côté d'une case en pixels (64 par défaut).")
     (pitch "pitch" "number" "Pour sprites : degrés de la caméra au-dessus de l'horizon (0 par défaut : base au bas des cases).")
     (facing "facing" "string" "Pour sprites : l'avant du modèle (+z par défaut)." :enum ("+z" "-z" "+x" "-x"))
     (voxel-size "voxel_size" "number" "Pour sprites : taille d'un voxel en mètres dans le jeu (0,0625 par défaut).")
     (directions "directions" "integer" "Pour sprites : 8 rangées de directions (par défaut, sans miroir : l'arme reste dans la bonne main), 16 (tout le tour de 22,5° en 22,5°, sans miroir) ou 5.")
     (pack "pack" "boolean" "Pour sprites : planche serrée (images rognées, sans doublons, rangées en atlas ; le .lisp donne le rectangle et la place de chaque image). Pas lue par rogue-dungeon-crawler.")
     (scale "scale" "number" "Pour export : taille d'un voxel dans le fichier (1 par défaut).")
     (path "path" "string" "Fichier .vxl (relatif : dans models/). Pour open, et save sous un autre nom.")
     (size "size" "array" "Pour new : [w, h, d] de la première pièce (32 × 32 × 32 par défaut).")
     (force "force" "boolean" "Pour close : abandonner les modifications non enregistrées."))
    "Onglets et fichiers : nouveau modèle ou fichier .vxl ouvert dans un nouvel
onglet, activer ou fermer un onglet (refuse un modèle modifié sans force),
enregistrer, ou exporter le modèle de l'onglet actif (pose de repos, maillage
glouton, couleurs par une texture palette 256 × 1) : path relatif dans
exports/, par défaut le nom du fichier. Un export peut durer jusqu'à
*export-run-timeout* secondes."
  (in-editor (scene doc
              :run-timeout (if (string= action "export") *export-run-timeout* game-kit::*job-run-timeout*)
              :wait (if (string= action "export") (+ 5 *export-run-timeout*) game-kit::*job-wait-timeout*))
    (progn
      (cond ((and (string= action "export") (equal export-format "sprites"))
             (format nil "Exporté : ~{~a~^, ~}."
                     (apply #'scene-export-sprites scene
                            (append (and path (list :name (pathname-name path)))
                                    (and clips (list :clips (coerce clips 'list)))
                                    (and step (list :step (max 1 step)))
                                    (and cell (list :cell (max 8 (min 512 cell))))
                                    (and pitch (list :pitch pitch))
                                    (and facing (list :facing (intern (string-upcase facing) :keyword)))
                                    (and voxel-size (list :voxel-size voxel-size))
                                    (and directions (list :directions directions))
                                    (and pack (list :pack t))))))
            ((string= action "export")
             (let ((written (loop for f in (if export-format (list (if (string= export-format "obj") :obj :gltf))
                                                '(:obj :gltf))
                                  append (doc-export doc f (and path (pathname-name path)) (or scale 1)))))
               (format nil "Exporté : ~{~a~^, ~}." written)))
            ((string= action "save")
             (format nil "Enregistré : ~a" (doc-save doc path)))
            ((string= action "open")
             (unless path (error "Il faut un chemin."))
             (let* ((new (open-document path))
                    (index (tab-find (scene-tabs scene) (doc-path new))))
               (if index
                   (progn (switch-tab scene index)
                          (format nil "Déjà ouvert : onglet ~d activé (~a)." index (doc-title (scene-document scene))))
                   (progn (open-tab scene new)
                          (format nil "Ouvert dans l'onglet ~d : ~a (~d pièce~:p)."
                                  (tab-set-active (scene-tabs scene)) (doc-path new)
                                  (voxel-model-part-count (doc-model new)))))))
            ((string= action "tab")
             (unless tab (error "Il faut l'index de l'onglet (tab)."))
             (switch-tab scene tab)
             (format nil "Onglet ~d : ~a." tab (doc-title (scene-document scene))))
            ((string= action "close")
             (let ((index (or tab (tab-set-active (scene-tabs scene)))))
               (unless (< -1 index (tab-count (scene-tabs scene)))
                 (error "Pas d'onglet ~d (il y en a ~d)." index (tab-count (scene-tabs scene))))
               (format nil "Fermé : ~a. Onglet actif : ~d (~a)."
                       (close-tab scene index :force force)
                       (tab-set-active (scene-tabs scene)) (doc-title (scene-document scene)))))
            ((string= action "new")
             (let ((size (or size *default-part-size*)))
               (unless (and (listp size) (= 3 (length size))
                            (every (lambda (n) (typep n `(integer 1 ,+voxel-max-size+))) size))
                 (error "Taille ~s : attendu [w, h, d] de 1 à ~d." size +voxel-max-size+))
               (open-tab scene (make-document :model (make-new-model size)))
               (format nil "Nouveau modèle dans l'onglet ~d : une pièce de ~{~d~^ × ~}."
                       (tab-set-active (scene-tabs scene)) size)))
            (t (error "Action inconnue : ~a." action))))))

(define-mcp-tool "voxel_undo"
    ((action "action" "string" "undo (par défaut) ou redo." :enum ("undo" "redo"))
     (count "count" "integer" "Nombre d'entrées (1 par défaut)."))
    "Annule ou rétablit des entrées de l'historique, partagé avec l'utilisateur.
Renvoie leurs libellés."
  (in-editor (scene doc)
    (when (and (doc-edit doc) (not (doc-floating doc)))
      (error "Une modification est en cours (trait à la souris)."))
    (let ((labels (loop repeat (max 1 (or count 1))
                        for label = (if (equal action "redo") (doc-redo doc) (doc-undo doc))
                        while label collect label)))
      (if labels
          (format nil "~:[Annulé~;Rétabli~] : ~{~a~^, ~}." (equal action "redo") labels)
          (format nil "Rien à ~:[annuler~;rétablir~]." (equal action "redo"))))))

(defun parse-point (value name)
  (unless (and (listp value) (= 3 (length value)) (every #'integerp value))
    (error "~a ~s : attendu [x, y, z] entiers." name value))
  value)

(defun parse-axes (text)
  "\"xz\" → (0 2)."
  (sort (remove-duplicates
         (loop for c across (string-downcase text)
               collect (or (position c "xyz")
                           (error "Symétrie ~s : lettres x, y, z seulement." text))))
        #'<))

(define-mcp-tool "voxel_shape"
    ((shape "shape" "string" "Forme. round : boule de rayon radius centrée sur from." :required t :enum ("voxel" "line" "box" "sphere" "fill" "round"))
     (from "from" "array" "[x, y, z] : premier coin, début de la ligne, ou départ du remplissage." :required t)
     (to "to" "array" "[x, y, z] : coin opposé (bornes comprises) ou fin de la ligne. Pas pour voxel et fill.")
     (index "index" "integer" "Index de palette (1 à 255). Par défaut, la couleur active.")
     (action "action" "string" "set (par défaut) : écrire partout ; place : seulement les cases vides ; erase : vider ; paint : recolorer les cases pleines ; smooth : adoucir (retire les voxels qui ont 9 voisins pleins ou moins sur 26, remplit les vides qui en ont 17 ou plus) ; chamfer : chanfreiner (retire les voxels qui ont du vide sur deux axes : une passe par voxel de biseau). smooth et chamfer agissent dans la boîte from–to (shape box) ou dans la boule (shape round), par passes."
             :enum ("set" "place" "erase" "paint" "smooth" "chamfer"))
     (radius "radius" "integer" "Pour round : rayon de la boule en voxels (1 : une case ; 3 par défaut).")
     (passes "passes" "integer" "Pour smooth et chamfer : nombre de passes (1 par défaut ; pour chamfer, la largeur du biseau).")
     (hollow "hollow" "boolean" "Boîte ou sphère creuse (seulement la coquille).")
     (plane "plane" "string" "Pour fill : rester dans la couche perpendiculaire à cet axe (sinon en 3D)."
            :enum ("x" "y" "z"))
     (symmetry "symmetry" "string" "Axes de symétrie, par exemple \"x\" ou \"xz\" ; \"\" pour aucun. Par défaut, ceux du document (voxel_info).")
     (part "part" "string" "Pièce : nom ou index. Par défaut, la pièce active.")
     (label "label" "string" "Libellé dans l'historique."))
    "Dessine une forme dans une pièce, en une entrée d'historique : voxel, ligne
(de from à to), boîte ou sphère (ellipsoïde inscrit dans la boîte from–to),
remplissage (cases connexes, par les faces, de même valeur que from). La
symétrie miroite autour du centre de la pièce (x → w-1-x). Renvoie le nombre
de voxels changés."
  (in-editor (scene doc)
    (let* ((target (doc-part doc (part-designator part)))
           (shape (intern (string-upcase shape) :keyword))
           (action (if action (intern (string-upcase action) :keyword) :set))
           (index (if (eq action :erase) 0 (or index (doc-color doc))))
           (from (parse-point from "from"))
           (sculpt (member action '(:smooth :chamfer)))
           (to (if (member shape '(:line :box :sphere))
                   (parse-point (or to (error "Il faut to pour ~(~a~)." shape)) "to")
                   from))
           (symmetry (if symmetry (parse-axes symmetry) (doc-symmetry doc))))
      (when (and sculpt (not (member shape '(:box :round))))
        (error "smooth et chamfer : shape box ou round."))
      (unless (<= 0 index 255) (error "Index ~d hors de 0 à 255." index))
      (when (and (zerop index) (member action '(:place :paint)))
        (error "Index 0 : utiliser action erase."))
      (let ((changed
              (let ((saved (doc-symmetry doc)))
                (setf (doc-symmetry doc) symmetry)
                (unwind-protect
                     (with-edit (doc (or label (format nil "Claude : ~(~a~)" (shape-label shape))))
                       (let ((radius (or radius 3)))
                         (cond
                           ((and sculpt (eq shape :round))
                            (destructuring-bind (x y z) from
                              (let ((r (1- radius)))
                                (sculpt-cells doc target action
                                              (sculpt-region doc target (- x r) (- y r) (- z r) (+ x r) (+ y r) (+ z r)
                                                             :center from :radius radius)
                                              (or passes 1)))))
                           (sculpt
                            (apply #'edit-sculpt doc target action (append from to (list :passes (or passes 1)))))
                           ((eq shape :round)
                            (apply #'edit-ball doc target action index (append from (list radius))))
                           (t
                            (edit-shape doc target shape action index
                                        (first from) (second from) (third from)
                                        (first to) (second to) (third to)
                                        :hollow hollow
                                        :axis (and plane (position (char plane 0) "xyz"))))))
                       (doc-edit-change-count doc))
                  (setf (doc-symmetry doc) saved)))))
        (format nil "~d voxel~:p changé~:p dans ~s." changed (voxel-part-name target))))))

(define-mcp-tool "voxel_palette"
    ((colors "colors" "array" "Pour changer des couleurs : liste de [index, \"#RRGGBB\"] (index 1 à 255), en une entrée d'historique.")
     (from "from" "integer" "Pour lire : premier index (1 par défaut).")
     (to "to" "integer" "Pour lire : dernier index (255 par défaut).")
     (active "active" "integer" "Index qui devient la couleur active (outils de la souris)."))
    "Lit ou change la palette du modèle (256 couleurs, l'index 0 est le vide).
Sans colors : renvoie les couleurs de from à to, une par ligne (index #RRGGBB),
celles utilisées par le modèle marquées d'un *."
  (in-editor (scene doc)
    (let* ((model (doc-model doc))
           (palette (voxel-model-palette model)))
      (when active
        (unless (<= 1 active 255) (error "Couleur active ~d hors de 1 à 255." active))
        (setf (doc-color doc) active))
      (if colors
          (progn
            (dolist (c colors)
              (unless (and (listp c) (= 2 (length c)) (integerp (first c)) (<= 1 (first c) 255)
                           (stringp (second c)))
                (error "Couleur ~s : attendu [index, \"#RRGGBB\"] avec index de 1 à 255." c))
              (parse-hex-color (second c)))
            (let ((changed (with-edit (doc "Claude : palette")
                             (dolist (c colors)
                               (doc-set-color doc (first c) (parse-hex-color (second c))))
                             (doc-edit-change-count doc))))
              (format nil "~d couleur~:p changée~:p." changed)))
          (let ((used (make-array 256 :element-type 'bit :initial-element 0)))
            (loop for p across (voxel-model-parts model)
                  do (loop for i across (voxel-part-voxels p) do (setf (sbit used i) 1)))
            (with-output-to-string (s)
              (loop for i from (max 1 (or from 1)) to (min 255 (or to 255))
                    do (format s "~d ~a~:[~; *~]~%" i (argb-hex (aref palette i))
                               (= 1 (sbit used i))))))))))

(define-mcp-tool "voxel_select"
    ((action "action" "string" "select : la boîte from–to ; all : toute la pièce ; none : désélectionner ; move : déplacer de delta ; rotate : quarts de tour (turns) autour de axis ; flip : retourner le long de axis ; copy, cut, delete ; paste : coller, coin bas en at ; commit : poser la sélection flottante."
             :required t
             :enum ("select" "all" "none" "move" "rotate" "flip" "copy" "cut" "delete" "paste" "commit"))
     (from "from" "array" "Pour select : [x, y, z], premier coin.")
     (to "to" "array" "Pour select : [x, y, z], coin opposé (bornes comprises).")
     (delta "delta" "array" "Pour move : [dx, dy, dz].")
     (axis "axis" "string" "Pour rotate et flip." :enum ("x" "y" "z"))
     (turns "turns" "integer" "Pour rotate : quarts de tour, sens direct (1 par défaut ; -1 l'autre sens).")
     (at "at" "array" "Pour paste : [x, y, z] du coin bas (par défaut le coin de la sélection, sinon 0 0 0)."))
    "Sélection de la pièce active et presse-papiers, comme à la souris. move,
rotate, flip et paste font flotter la sélection : elle traverse les autres
voxels sans les abîmer jusqu'à commit (ou une autre modification) ; le tout
fait une entrée d'historique. Les cases vides de la sélection ne recouvrent
rien. Renvoie la sélection en JSON."
  (in-editor (scene doc)
    (when (and (doc-edit doc) (not (doc-floating doc)))
      (error "Une modification est en cours (trait à la souris)."))
    (flet ((need (value name) (or value (error "Il faut ~a pour ~a." name action)))
           (axis-index () (position (char (or axis (error "Il faut axis.")) 0) "xyz"))
           (need-selection (ok) (unless ok (error "Rien de sélectionné."))))
      (cond ((string= action "select")
             (destructuring-bind (x0 y0 z0) (parse-point (need from "from") "from")
               (destructuring-bind (x1 y1 z1) (parse-point (need to "to") "to")
                 (unless (doc-select doc x0 y0 z0 x1 y1 z1)
                   (error "La boîte est hors de la pièce.")))))
            ((string= action "all") (doc-select-all doc))
            ((string= action "none") (doc-deselect doc))
            ((string= action "move")
             (destructuring-bind (dx dy dz) (parse-point (need delta "delta") "delta")
               (need-selection (doc-move-selection doc dx dy dz))))
            ((string= action "rotate") (need-selection (doc-rotate-selection doc (axis-index) (or turns 1))))
            ((string= action "flip") (need-selection (doc-flip-selection doc (axis-index))))
            ((string= action "copy") (need-selection (doc-copy doc)))
            ((string= action "cut") (need-selection (doc-cut doc)))
            ((string= action "delete") (need-selection (doc-delete-selection doc)))
            ((string= action "paste")
             (let ((box (doc-selection doc)))
               (destructuring-bind (x y z) (if at (parse-point at "at")
                                               (if box (subseq box 0 3) (list 0 0 0)))
                 (unless (doc-paste doc x y z) (error "Presse-papiers vide.")))))
            ((string= action "commit") (doc-commit-floating doc))
            (t (error "Action inconnue : ~a." action)))
      (with-output-to-string (s)
        (yason:encode (ht "selection" (selection-info doc)
                          "clipboard" (and *clipboard* (list (floating-width *clipboard*)
                                                             (floating-height *clipboard*)
                                                             (floating-depth *clipboard*)))
                          "undo" (length (history-undo (doc-history doc))))
                      s)))))

(defun parse-numbers (value name count)
  (unless (and (listp value) (= count (length value)) (every #'realp value))
    (error "~a ~s : attendu ~d nombres." name value count))
  value)

(define-mcp-tool "voxel_part"
    ((action "action" "string" "create : nouvelle pièce ; delete : la supprimer avec ses descendantes ; set : changer ses propriétés ; resize : changer sa taille ; activate : en faire la pièce active (souris) ; show, hide : la montrer, la cacher ; isolate : ne montrer que la pièce active (bascule, vue seulement)."
             :required t :enum ("create" "delete" "set" "resize" "activate" "show" "hide" "isolate"))
     (part "part" "string" "Pièce visée : nom ou index. Par défaut, la pièce active. Pour create : ignoré.")
     (name "name" "string" "create : nom (unique) ; set : nouveau nom.")
     (size "size" "array" "create, resize : [w, h, d] en voxels de la pièce, de 1 à 256.")
     (resolution "resolution" "integer" "create, set : finesse, voxels par bloc (1, 2, 4 ou 8). À set : Subdiviser (plus fine, la forme est gardée, chaque voxel devient k³ voxels) ou Simplifier (moins fine : une cellule garde la couleur la plus présente si elle est au moins à moitié pleine). La taille en voxels suit ; 256 voxels par axe au plus. Par défaut à create : celle du parent.")
     (parent "parent" "string" "create, set : pièce parente (nom ou index) ; \"\" pour une racine. Changer de parent garde le pivot à sa place dans le monde.")
     (offset "offset" "array" "create, set : [x, y, z], décalage dans le repère du parent (en blocs). Par défaut à create : une racine est centrée sur l'origine au sol, un enfant est au coin de son parent.")
     (pivot "pivot" "array" "set : [x, y, z] du pivot, en blocs depuis le coin de la pièce (la pièce ne bouge pas ; à la finesse 1, un bloc = un voxel). Une articulation se met souvent au centre d'une face.")
     (rotation "rotation" "array" "set : rotation de repos autour du pivot : [x, y, z] en degrés (appliqués X, puis Y, puis Z) ou [x, y, z, w] (quaternion).")
     (anchor "anchor" "array" "resize : par axe, le côté qui reste en place : \"low\", \"center\" ou \"high\" (par défaut [\"center\", \"low\", \"center\"]). Le contenu ne bouge pas dans le monde."))
    "Crée, règle, redimensionne ou supprime une pièce du modèle. Une pièce est
placée dans son parent : le point P de la pièce (en blocs : voxel / finesse)
va en R·(P − pivot) + pivot + offset. Chaque changement est une entrée d'historique (set en fait une par
propriété). Renvoie la pièce en JSON (voir voxel_info)."
  (in-editor (scene doc)
    (when (and (doc-edit doc) (not (doc-floating doc)))
      (error "Une modification est en cours (trait à la souris)."))
    (let* ((model (doc-model doc))
           (parent-index (and parent (if (string= parent "") nil (part-index doc (part-designator parent)))))
           (index
             (cond
               ((string= action "create")
                (let ((size (if size (parse-point size "size") *new-part-size*)))
                  (unless (every (lambda (n) (<= 1 n +voxel-max-size+)) size)
                    (error "Taille ~s hors de 1 à ~d." size +voxel-max-size+))
                  (doc-add-part doc :name name :size size :parent parent-index :resolution resolution
                                    :offset (and offset (parse-numbers offset "offset" 3)))))
               ((string= action "delete")
                (let ((i (part-index doc (part-designator part))))
                  (doc-delete-part doc i)
                  (doc-active-part doc)))
               ((string= action "activate")
                (doc-set-active-part doc (part-index doc (part-designator part))))
               ((or (string= action "show") (string= action "hide"))
                (let ((i (part-index doc (part-designator part))))
                  (doc-set-part-visible doc i (string= action "show"))
                  i))
               ((string= action "isolate")
                (doc-toggle-isolate doc)
                (doc-active-part doc))
               ((string= action "resize")
                (let ((i (part-index doc (part-designator part)))
                      (size (parse-point (or size (error "Il faut size.")) "size")))
                  (unless (every (lambda (n) (<= 1 n +voxel-max-size+)) size)
                    (error "Taille ~s hors de 1 à ~d." size +voxel-max-size+))
                  (apply #'doc-resize-part doc i
                         (append size
                                 (list (if anchor
                                           (mapcar (lambda (a)
                                                     (cond ((equal a "low") :low) ((equal a "center") :center)
                                                           ((equal a "high") :high)
                                                           (t (error "Ancrage ~s : low, center ou high." a))))
                                                   (parse-numbers-list anchor))
                                           '(:center :low :center)))))
                  i))
               ((string= action "set")
                (let ((i (part-index doc (part-designator part))))
                  (when parent
                    (setf i (doc-set-part-parent doc i parent-index)))
                  (when resolution
                    (doc-set-part-resolution doc i resolution))
                  (when pivot
                    (apply #'doc-set-part-pivot doc i (parse-numbers pivot "pivot" 3)))
                  (when offset
                    (apply #'doc-set-part-offset doc i (parse-numbers offset "offset" 3)))
                  (when rotation
                    (unless (and (listp rotation) (member (length rotation) '(3 4)) (every #'realp rotation))
                      (error "Rotation ~s : [x, y, z] en degrés ou [x, y, z, w]." rotation))
                    (let ((q (if (= 3 (length rotation)) (coerce (apply #'euler-quat rotation) 'list) rotation)))
                      (apply #'doc-set-part-rotation doc i q)))
                  (when name
                    (doc-rename-part doc i name))
                  i))
               (t (error "Action inconnue : ~a." action)))))
      (with-output-to-string (s)
        (yason:encode (part-info model index) s)))))

(defun parse-numbers-list (value)
  (unless (and (listp value) (= 3 (length value)))
    (error "Ancrage ~s : attendu trois valeurs." value))
  value)

(defun parse-rotation (rotation)
  "[x, y, z] en degrés (X, puis Y, puis Z) ou [x, y, z, w] → liste quaternion."
  (unless (and (listp rotation) (member (length rotation) '(3 4)) (every #'realp rotation))
    (error "Rotation ~s : [x, y, z] en degrés ou [x, y, z, w]." rotation))
  (if (= 3 (length rotation)) (coerce (apply #'euler-quat rotation) 'list) rotation))

(defun parse-yes-no (value what)
  (cond ((equal value "yes") t)
        ((equal value "no") nil)
        (t (error "~a ~s : yes ou no." what value))))

(define-mcp-tool "voxel_keyframe"
    ((action "action" "string" "set : poser (ou changer) une image clé ; delete : la retirer ; create_clip, set_clip, delete_clip, activate_clip : les clips ; show : montrer le clip à une image (mode Animer) ; play, stop : lecture dans l'éditeur ; rest : revenir à la pose de repos (édition des voxels) ; get : lire le clip."
             :required t :enum ("set" "delete" "create_clip" "set_clip" "delete_clip" "activate_clip"
                                "show" "play" "stop" "rest" "get"))
     (clip "clip" "string" "Clip visé : nom ou index. Par défaut, le clip actif. create_clip : son nom.")
     (part "part" "string" "set, delete : pièce (nom ou index). Par défaut, la pièce active.")
     (frame "frame" "integer" "set, delete, show : image (24 par seconde, 0 au début). Par défaut, l'image courante.")
     (rotation "rotation" "array" "set : rotation de la pièce autour de son pivot à cette image, dans le repère du parent : [x, y, z] en degrés (X, puis Y, puis Z) ou [x, y, z, w]. Elle remplace la rotation de repos ([0, 0, 0] : non tournée). Par défaut, la valeur actuelle à cette image.")
     (offset "offset" "array" "set : déplacement [x, y, z] (voxels, repère du parent) ajouté au décalage de repos ; [0, 0, 0] : en place. Par défaut, la valeur actuelle.")
     (interpolation "interpolation" "string" "set : mode jusqu'à la clé suivante : linear (droit), smooth (départ et arrivée adoucis) ou step (palier : la pièce saute à la clé suivante). Par défaut, celui de la clé déjà là, sinon celui qui vaut à cette image."
                    :enum ("linear" "smooth" "step"))
     (name "name" "string" "set_clip : nouveau nom.")
     (frames "frames" "integer" "create_clip, set_clip : durée en images (24 par défaut).")
     (loop-mode "loop" "string" "create_clip, set_clip : yes (boucle, par défaut à la création) ou no."
                :enum ("yes" "no")))
    "Animation par images clés. Un clip a une durée (en images, 24 par seconde),
une boucle, et une piste par pièce animée ; une image clé donne la rotation
de la pièce autour de son pivot et son déplacement. Entre deux clés :
interpolation (linéaire, sphérique pour la rotation) ; une pièce sans piste
reste au repos. set sans clip en crée un. Chaque changement est une entrée
d'historique. Renvoie le clip en JSON (pistes et clés) et l'état de lecture."
  (in-editor (scene doc)
    (when (and (doc-edit doc) (not (doc-floating doc)))
      (error "Une modification est en cours (trait à la souris)."))
    (let ((index (and part (part-index doc (part-designator part)))))
      (flet ((target-frame () (or frame (doc-frame doc)))
             (designator () (and clip (or (ignore-errors (parse-integer clip)) clip))))
        (when (and clip (not (string= action "create_clip")))
          (doc-set-active-clip doc (clip-index doc (designator))))
        (cond
          ((string= action "set")
           (doc-set-key doc (or index (doc-active-part doc)) (target-frame)
                        :rotation (and rotation (parse-rotation rotation))
                        :offset (and offset (parse-numbers offset "offset" 3))
                        :interpolation (and interpolation
                                            (cdr (assoc interpolation '(("linear" . :linear) ("smooth" . :smooth)
                                                                        ("step" . :step))
                                                        :test #'string=))))
           (setf (doc-animating-p doc) t)
           (doc-set-frame doc (target-frame)))
          ((string= action "delete")
           (unless (doc-delete-key doc (or index (doc-active-part doc)) (target-frame))
             (error "Pas de clé à l'image ~d pour ~a." (target-frame)
                    (voxel-part-name (doc-part doc index)))))
          ((string= action "create_clip")
           (doc-add-clip doc :name (or clip "clip") :frames (or frames *animation-fps*)
                             :loop (if loop-mode (parse-yes-no loop-mode "loop") t)))
          ((string= action "set_clip")
           (apply #'doc-set-clip doc nil
                  (append (and name (list :name name))
                          (and frames (list :frames frames))
                          (and loop-mode (list :loop (parse-yes-no loop-mode "loop"))))))
          ((string= action "delete_clip") (doc-delete-clip doc))
          ((string= action "activate_clip") (setf (doc-animating-p doc) t))
          ((string= action "show")
           (setf (doc-animating-p doc) t)
           (doc-set-frame doc (target-frame)))
          ((string= action "play")
           (setf (doc-animating-p doc) t)
           (unless (doc-playing-p doc) (doc-toggle-play doc)))
          ((string= action "stop") (setf (doc-playing-p doc) nil))
          ((string= action "rest") (setf (doc-animating-p doc) nil (doc-playing-p doc) nil))
          ((string= action "get"))
          (t (error "Action inconnue : ~a." action))))
      (with-output-to-string (s)
        (yason:encode (ht "clip" (let ((c (doc-clip doc))) (if c (clip-info c) nil))
                          "state" (animation-info doc))
                      s)))))
