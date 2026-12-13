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

(defmacro in-editor ((scene doc) &body body)
  "BODY sur le thread principal, avec la scène et le document de l'éditeur."
  `(call-in-main-thread
    (lambda ()
      (let* ((,scene (require-editor))
             (,doc (scene-document ,scene)))
        (declare (ignorable ,scene ,doc))
        ,@body))))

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

(defun document-info (doc)
  (let ((model (doc-model doc)))
    (ht "file" (or (doc-path doc) nil)
        "modified" (json-value (doc-modified-p doc))
        "tool" (string-downcase (doc-tool doc))
        "color" (doc-color doc)
        "color_hex" (argb-hex (aref (voxel-model-palette model) (doc-color doc)))
        "active_part" (doc-active-part doc)
        "parts" (loop for part across (voxel-model-parts model)
                      for i from 0
                      collect (ht "index" i
                                  "name" (voxel-part-name part)
                                  "parent" (let ((p (voxel-part-parent part)))
                                             (if (minusp p) nil p))
                                  "size" (list (voxel-part-width part) (voxel-part-height part)
                                               (voxel-part-depth part))
                                  "pivot" (list (voxel-part-pivot-x part) (voxel-part-pivot-y part)
                                                (voxel-part-pivot-z part))
                                  "offset" (list (voxel-part-offset-x part) (voxel-part-offset-y part)
                                                 (voxel-part-offset-z part))
                                  "voxels" (voxel-part-count part)
                                  "visible" (json-value (voxel-part-visible-p part))))
        "colors_used" (let ((used (make-hash-table :test #'equal))
                            (palette (voxel-model-palette model)))
                        (loop for part across (voxel-model-parts model)
                              do (loop for index across (voxel-part-voxels part)
                                       unless (zerop index)
                                         do (setf (gethash (princ-to-string index) used)
                                                  (argb-hex (aref palette index)))))
                        used)
        "undo" (length (history-undo (doc-history doc)))
        "redo" (length (history-redo (doc-history doc))))))

(define-mcp-tool "voxel_info" ()
    "Le modèle ouvert en JSON : fichier, modifié ?, outil, couleur active, pièces
(index, nom, parent, taille W H D, pivot, décalage, nombre de voxels), couleurs
utilisées (index → #RRGGBB), tailles de l'historique. Repère : X vers la droite,
Y vers le haut, Z vers l'avant ; le voxel (x y z) occupe le cube
(x y z)–(x+1 y+1 z+1) de sa pièce."
  (in-editor (scene doc)
    (with-output-to-string (s) (yason:encode (document-info doc) s))))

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
    ((action "action" "string" "new : nouveau modèle ; open : ouvrir ; save : enregistrer."
             :required t :enum ("new" "open" "save"))
     (path "path" "string" "Fichier .vxl (relatif : dans models/). Pour open, et save sous un autre nom.")
     (size "size" "array" "Pour new : [w, h, d] de la première pièce (32 × 32 × 32 par défaut).")
     (force "force" "boolean" "Pour new et open : abandonner les modifications non enregistrées."))
    "Nouveau modèle, ouvrir ou enregistrer un fichier .vxl. Refuse d'abandonner
un modèle modifié sans force."
  (in-editor (scene doc)
    (flet ((check-unsaved ()
             (when (and (doc-modified-p doc) (not force))
               (error "Le modèle ~a a des modifications non enregistrées : enregistrer, ou force."
                      (doc-title doc)))))
      (cond ((string= action "save")
             (format nil "Enregistré : ~a" (doc-save doc path)))
            ((string= action "open")
             (unless path (error "Il faut un chemin."))
             (check-unsaved)
             (let ((new (open-document path)))
               (set-document scene new)
               (format nil "Ouvert : ~a (~d pièce~:p)." (doc-path new)
                       (voxel-model-part-count (doc-model new)))))
            ((string= action "new")
             (check-unsaved)
             (let ((size (or size *default-part-size*)))
               (unless (and (listp size) (= 3 (length size))
                            (every (lambda (n) (typep n `(integer 1 ,+voxel-max-size+))) size))
                 (error "Taille ~s : attendu [w, h, d] de 1 à ~d." size +voxel-max-size+))
               (set-document scene (make-document :model (make-new-model size)))
               (format nil "Nouveau modèle : une pièce de ~{~d~^ × ~}." size)))
            (t (error "Action inconnue : ~a." action))))))

(define-mcp-tool "voxel_undo"
    ((action "action" "string" "undo (par défaut) ou redo." :enum ("undo" "redo"))
     (count "count" "integer" "Nombre d'entrées (1 par défaut)."))
    "Annule ou rétablit des entrées de l'historique, partagé avec l'utilisateur.
Renvoie leurs libellés."
  (in-editor (scene doc)
    (when (doc-edit doc) (error "Une modification est en cours (trait à la souris)."))
    (let ((labels (loop repeat (max 1 (or count 1))
                        for label = (if (equal action "redo") (doc-redo doc) (doc-undo doc))
                        while label collect label)))
      (if labels
          (format nil "~:[Annulé~;Rétabli~] : ~{~a~^, ~}." (equal action "redo") labels)
          (format nil "Rien à ~:[annuler~;rétablir~]." (equal action "redo"))))))
