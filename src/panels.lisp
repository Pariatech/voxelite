(in-package #:voxelite)

;;; Panneau de droite : fichier, outils, palette, couleur active, pièce, visée,
;;; historique, dernier message. PANEL-LAYOUT donne les positions ; le dessin
;;; (DRAW-PANEL) et les clics (PANEL-CLICK) l'utilisent tous les deux.

;;; Tailles des panneaux, en points pour une fenêtre de 1080 points de haut
;;; (texte de 15) : elles suivent la taille du texte (TEXT-SIZE), comme la police.
(defparameter *panel-width* 248)
(defparameter *panel-padding* 12)
(defparameter *parts-panel-width* 248 "Largeur du panneau des pièces, à gauche.")

(defun ui-scale ()
  "Échelle de l'interface : la taille du texte des panneaux sur celle de référence (15)."
  (/ (float (max 12 (text-size 30)) 1f0) 15f0))

(declaim (inline ui))
(defun ui (points)
  "POINTS (mesurés à l'échelle 1) à l'échelle de l'interface."
  (round (* points (ui-scale))))

(defun panel-width () (ui *panel-width*))
(defun panel-padding () (ui *panel-padding*))
(defun parts-panel-width () (ui *parts-panel-width*))

;; Rangées de boutons du panneau : chaque élément est (:tool action),
;; (:shape forme), (:hollow), (:symmetry axe), (:rotate axe), (:flip axe),
;; (:part ±1 : pièce précédente, suivante), (:brush ±1), (:brush-size : la
;; taille du pinceau, affichée) ou (:label texte).

(defparameter *number-labels*
  (coerce (loop for i from 0 to 256 collect (princ-to-string i)) 'vector)
  "Textes des petits nombres, pour les afficher sans allocation.")

(defun text-item-p (item)
  "Vrai pour un élément du panneau qui s'affiche sans être un bouton."
  (member (first item) '(:label :brush-size :size-value :clip-name :duration-value :speed-value)))
(defparameter *panel-rows*
  '(((:tool :place) (:tool :erase) (:tool :paint))
    ((:tool :smooth) (:tool :chamfer))
    ((:shape :voxel) (:shape :line) (:shape :box))
    ((:shape :sphere) (:shape :fill) (:shape :round) (:hollow))
    ((:label "Symétrie") (:symmetry 0) (:symmetry 1) (:symmetry 2))
    ((:shape :select))
    ((:sculpt-selection :smooth) (:sculpt-selection :chamfer))
    ((:label "Tourner") (:rotate 0) (:rotate 1) (:rotate 2))
    ((:label "Retourner") (:flip 0) (:flip 1) (:flip 2))
    ((:label "Pinceau") (:brush -1) (:brush-size) (:brush 1))))

(defun panel-x () (- *window-width* (panel-width)))

(defun panel-swatch-size ()
  (floor (- (panel-width) (* 2 (panel-padding))) 16))

(defun panel-layout ()
  "Positions du panneau, en points : valeurs multiples
x y-titre y-boutons hauteur-bouton y-palette côté-case y-infos taille-texte."
  (let* ((x (+ (panel-x) (panel-padding)))
         (size (max 12 (text-size 30)))
         (button (+ size 12))
         (y-title (panel-padding))
         (y-tools (+ y-title size 14))
         (y-palette (+ y-tools (* (length *panel-rows*) (+ button 4)) size 12))
         (swatch (panel-swatch-size))
         (y-info (+ y-palette (* 16 swatch) 14)))
    (values x y-title y-tools button y-palette swatch y-info size)))

(defun panel-item-weight (item)
  "Part de la largeur d'une rangée : un libellé prend deux fois plus qu'un bouton."
  (if (member (first item) '(:label :clip-name)) 4 2))


(defmacro do-button-rows ((item bx by bw bh) (rows x y width button) &body body)
  "BODY pour chaque élément des rangées ROWS posées en (X Y) sur WIDTH points,
des boutons de hauteur BUTTON, avec la case de l'élément (BX BY BW BH)."
  (let ((row (gensym)) (total (gensym)) (before (gensym)) (previous (gensym))
        (x0 (gensym)) (w (gensym)))
    `(let ((,x0 ,x) (,w (+ 4 ,width)) (,bh ,button))
       (loop for ,row in ,rows
             for ,by from ,y by (+ ,bh 4)
             for ,total = (loop for i in ,row sum (panel-item-weight i))
             do (loop for ,item in ,row
                      for ,before = 0 then (+ ,before (panel-item-weight ,previous))
                      for ,previous = ,item
                      for ,bx = (+ ,x0 (floor (* ,before ,w) ,total))
                      for ,bw = (- (floor (* (+ ,before (panel-item-weight ,item)) ,w) ,total)
                                   (floor (* ,before ,w) ,total) 4)
                      do (progn ,@body))))))

(defmacro do-panel-buttons ((item bx by bw bh) &body body)
  "BODY pour chaque élément des rangées du panneau, avec sa case (BX BY BW BH)."
  (let ((x (gensym)) (y (gensym)) (button (gensym)))
    `(multiple-value-bind (,x y-title ,y ,button) (panel-layout)
       (declare (ignore y-title))
       (do-button-rows (,item ,bx ,by ,bw ,bh)
           (*panel-rows* ,x ,y (- (panel-width) (* 2 (panel-padding))) ,button)
         ,@body))))

(defun panel-item-label (doc item)
  (ecase (first item)
    (:tool (tool-label (second item)))
    (:shape (shape-label (second item)))
    (:hollow "Creux")
    (:sculpt-selection (if (eq (second item) :smooth) "Adoucir sél." "Chanfr. sél."))
    ((:symmetry :rotate :flip) (case (second item) (0 "X") (1 "Y") (t "Z")))
    (:part (if (minusp (second item)) "<" ">"))
    (:brush (if (minusp (second item)) "-" "+"))
    (:brush-size (svref *number-labels* (doc-brush doc)))
    (:new-part "Nouvelle")
    (:new-child "Enfant")
    (:delete-part "Supprimer")
    (:isolate "Isoler")
    (:parent (if (minusp (second item)) "<" ">"))
    (:size (if (minusp (third item)) "-" "+"))
    (:size-value (svref *number-labels* (part-size (doc-part doc) (second item))))
    (:resolution (case (second item) (1 "x1") (2 "x2") (4 "x4") (t "x8")))
    (:animate "Animer")
    (:clip (if (minusp (second item)) "<" ">"))
    (:clip-name (let ((clip (doc-clip doc))) (if clip (voxel-clip-name clip) "aucun clip")))
    (:new-clip "Nouveau")
    (:delete-clip "Supprimer")
    (:duration (if (minusp (second item)) "-" "+"))
    (:duration-value (let ((clip (doc-clip doc)))
                       (cond ((null clip) "-")
                             ((<= (clip-frames clip) 256) (svref *number-labels* (clip-frames clip)))
                             (t "256+"))))
    (:loop "Boucle")
    (:play "Lecture")
    (:speed (if (minusp (second item)) "-" "+"))
    (:speed-value (svref *speed-labels* (doc-speed doc)))
    (:set-key "Clé")
    (:delete-key "Retirer")
    (:key-rotate (case (second item) (0 "X") (1 "Y") (t "Z")))
    (:interp (case (second item) (:linear "Droit") (:smooth "Doux") (t "Palier")))
    (:label (second item))))

(defun panel-item-active-p (doc item)
  (ecase (first item)
    (:tool (eq (doc-tool doc) (second item)))
    (:shape (eq (doc-shape doc) (second item)))
    (:hollow (doc-hollow-p doc))
    (:symmetry (member (second item) (doc-symmetry doc)))
    (:isolate (doc-isolated-p doc))
    (:resolution (= (second item) (voxel-part-resolution (doc-part doc))))
    (:animate (doc-animating-p doc))
    (:loop (let ((clip (doc-clip doc))) (and clip (voxel-clip-loop-p clip))))
    (:play (doc-playing-p doc))
    (:interp (and (doc-clip doc)
                  (eq (second item) (segment-interpolation doc (doc-active-part doc) (doc-frame doc)))))
    ((:clip :clip-name :new-clip :delete-clip :duration :duration-value :speed :speed-value
      :set-key :delete-key :key-rotate)
     nil)
    ((:rotate :flip :part :brush :brush-size :label :new-part :new-child :delete-part :sculpt-selection
      :parent :size :size-value)
     nil)))

(defun panel-item-click (doc item)
  (ecase (first item)
    (:tool (setf (doc-tool doc) (second item)))
    (:shape (setf (doc-shape doc) (second item)))
    (:hollow (setf (doc-hollow-p doc) (not (doc-hollow-p doc))))
    (:symmetry (doc-toggle-symmetry doc (second item)))
    (:rotate (doc-rotate-selection doc (second item)))
    (:flip (doc-flip-selection doc (second item)))
    (:sculpt-selection (doc-sculpt-selection doc (second item)))
    (:part (doc-set-active-part doc (+ (doc-active-part doc) (second item))))
    (:brush (setf (doc-brush doc) (max 1 (min *max-brush* (+ (doc-brush doc) (second item))))))
    (:new-part (doc-add-part doc))
    (:new-child (doc-add-part doc :parent (doc-active-part doc)))
    (:delete-part (doc-delete-part doc (doc-active-part doc)))
    (:isolate (doc-toggle-isolate doc))
    (:parent (doc-cycle-parent doc (second item)))
    (:size (doc-step-size doc (second item) (* (third item) (if (shift-down-p) 8 1))))
    (:resolution (doc-set-part-resolution doc (doc-active-part doc) (second item)))
    (:animate (doc-toggle-animate doc))
    (:clip (doc-set-active-clip doc (+ (or (doc-clip-index doc) 0) (second item))))
    (:new-clip (doc-add-clip doc))
    (:delete-clip (doc-delete-clip doc))
    (:duration (doc-step-duration doc (* (second item) (if (shift-down-p) 8 1))))
    (:loop (let ((clip (or (doc-clip doc) (error "Pas de clip."))))
             (doc-set-clip doc nil :loop (not (voxel-clip-loop-p clip)))))
    (:play (doc-toggle-play doc))
    (:speed (setf (doc-speed doc) (max 0 (min (1- (length *speeds*)) (+ (doc-speed doc) (second item))))))
    (:set-key (setf (doc-animating-p doc) t)
              (doc-set-key doc (doc-active-part doc) (doc-frame doc)))
    (:delete-key (doc-delete-key doc (doc-active-part doc) (doc-frame doc)))
    (:interp (setf (doc-animating-p doc) t)
             (doc-set-interpolation doc (doc-active-part doc) (doc-frame doc) (second item)))
    (:key-rotate (setf (doc-animating-p doc) t)
                 (doc-key-rotate doc (second item) (* (if (shift-down-p) -1 1) *key-rotation-step*)))
    ((:label :brush-size :size-value :clip-name :duration-value :speed-value) nil)))

(defun tab-bar-height ()
  "Hauteur de la barre d'onglets, en haut de la vue."
  (+ (max 12 (text-size 30)) 12))

(defun mouse-over-tab-bar-p ()
  (and (< (mouse-y) (tab-bar-height))
       (< (parts-panel-width) (mouse-x) (panel-x))))

(defun mouse-over-panel-p ()
  "Vrai au-dessus d'un des deux panneaux (outils à droite, pièces à gauche) ou
de la barre d'onglets."
  (or (>= (mouse-x) (panel-x)) (< (mouse-x) (parts-panel-width))
      (< (mouse-y) (tab-bar-height))))

(defun panel-click (doc mx my)
  "Clic gauche en (MX MY) sur le panneau : bouton ou couleur. Renvoie vrai si
le clic a servi."
  (or (do-panel-buttons (item bx by bw bh)
        (when (and (point-in-rect-p mx my bx by bw bh) (not (text-item-p item)))
          (panel-item-click doc item)
          (return-from panel-click t)))
      (multiple-value-bind (x y-title y-tools button y-palette swatch) (panel-layout)
        (declare (ignore y-title y-tools button))
        (when (point-in-rect-p mx my x y-palette (* 16 swatch) (* 16 swatch))
          (let ((index (+ (floor (- mx x) swatch) (* 16 (floor (- my y-palette) swatch)))))
            (when (<= 1 index 255)
              (setf (doc-color doc) index)
              t))))))

(defclass panel-buffers ()
  ((a :initform (make-text-buffer) :reader buffer-a)
   (b :initform (make-text-buffer) :reader buffer-b)
   (c :initform (make-text-buffer) :reader buffer-c))
  (:documentation "Tampons des nombres du panneau."))

(defun draw-panel (scene)
  (let* ((doc (scene-document scene))
         (model (doc-model doc))
         (palette (voxel-model-palette model))
         (buffers (scene-buffers scene))
         (pick (scene-pick scene)))
    (multiple-value-bind (x y-title y-tools button y-palette swatch y-info size) (panel-layout)
      (declare (ignore y-tools button))
      (let ((mx (mouse-x)) (my (mouse-y)))
        (draw-rectangle (panel-x) 0 (panel-width) *window-height* '(30 32 38))
        ;; Fichier.
        (let ((edit (scene-title-edit scene)))
          (if edit
              ;; Saisie du nom : un champ, le curseur clignote.
              (let ((w (measure-text edit size)))
                (draw-rectangle (- x 4) (- y-title 3) (- (panel-width) (* 2 (panel-padding)) -8) (+ size 6)
                                '(55 60 72))
                (draw-text edit x y-title size :white)
                (when (< (mod *frame* 60) 36)
                  (draw-rectangle (+ x w 2) y-title 2 size '(230 230 230))))
              (let ((w (draw-label (doc-title doc) x y-title size
                                   (if (and (mouse-over-title-p) (not (mouse-button-down-p :mouse-button-left)))
                                       :skyblue :white))))
                (when (doc-modified-p doc)
                  (draw-text " *" (+ x w) y-title size :orange)))))
        ;; Boutons.
        (do-panel-buttons (item bx by bw bh)
          (if (text-item-p item)
              (draw-text (panel-item-label doc item) bx (+ by (floor (- bh size) 2)) size
                         (if (eq (first item) :label) :lightgray :white))
              (draw-button (panel-item-label doc item) bx by bw bh (panel-item-active-p doc item)
                           (point-in-rect-p mx my bx by bw bh) size)))
        ;; Palette : 16 × 16, l'index 0 (vide) en damier.
        (draw-text "Palette   [ ]" x (- y-palette size 6) size :lightgray)
        (dotimes (row 16)
          (dotimes (column 16)
            (let ((index (+ column (* 16 row)))
                  (sx (+ x (* column swatch))) (sy (+ y-palette (* row swatch))))
              (if (zerop index)
                  (progn (draw-rectangle sx sy swatch swatch '(90 90 90))
                         (draw-rectangle sx sy (floor swatch 2) (floor swatch 2) '(150 150 150)))
                  (draw-rectangle sx sy swatch swatch (argb-color (aref palette index)))))))
        (let ((color (doc-color doc)))
          (draw-frame (- (+ x (* swatch (mod color 16))) 1) (- (+ y-palette (* swatch (floor color 16))) 1)
                      (+ swatch 2) (+ swatch 2) 2 :white))
        ;; Couleur active.
        (let ((big (* 2 size)) (line (+ size 8)))
          (draw-rectangle x y-info big big (argb-color (aref palette (doc-color doc))))
          (draw-frame x y-info big big 1 :gray)
          (let ((tx (+ x big 10)))
            (incf tx (draw-label "Couleur " tx (+ y-info (floor (- big size) 2)) size :lightgray))
            (draw-number (doc-color doc) (buffer-a buffers) tx (+ y-info (floor (- big size) 2)) size :white))
          ;; Pièce active.
          (let* ((part (doc-part doc))
                 (y (+ y-info big 12))
                 (tx x))
            (incf tx (draw-label "Pièce " tx y size :lightgray))
            (incf tx (draw-label (voxel-part-name part) tx y size :white))
            (incf tx (draw-label "  " tx y size :white))
            (incf tx (draw-number (voxel-part-width part) (buffer-a buffers) tx y size :gray))
            (incf tx (draw-label "×" tx y size :gray))
            (incf tx (draw-number (voxel-part-height part) (buffer-b buffers) tx y size :gray))
            (incf tx (draw-label "×" tx y size :gray))
            (draw-number (voxel-part-depth part) (buffer-c buffers) tx y size :gray)
            ;; Visée.
            (incf y line)
            (setf tx (+ x (draw-label "Visée " x y size :lightgray)))
            (if (or (eq (pick-kind pick) :voxel)
                    (and (pick-kind pick) (eq (doc-tool doc) :place)))
                (multiple-value-bind (px py pz)
                    (if (eq (doc-tool doc) :place)
                        (pick-target pick)
                        (values (pick-x pick) (pick-y pick) (pick-z pick)))
                  (let ((color (if (voxel-part-in-bounds-p part px py pz) :white :red)))
                    (incf tx (draw-number px (buffer-a buffers) tx y size color))
                    (incf tx (draw-label " " tx y size color))
                    (incf tx (draw-number py (buffer-b buffers) tx y size color))
                    (incf tx (draw-label " " tx y size color))
                    (incf tx (draw-number pz (buffer-c buffers) tx y size color))
                    (unless (eq color :white)
                      (draw-text "  hors pièce" tx y size :red))))
                (draw-text "-" tx y size :gray))
            ;; Historique.
            (incf y line)
            (setf tx (+ x (draw-label "Annuler " x y size :lightgray)))
            (incf tx (draw-number (length (history-undo (doc-history doc))) (buffer-a buffers)
                                  tx y size :white))
            (incf tx (draw-label "   Rétablir " tx y size :lightgray))
            (draw-number (length (history-redo (doc-history doc))) (buffer-b buffers) tx y size :white)
            ;; Sélection.
            (let ((box (doc-selection doc)))
              (when box
                (incf y line)
                (setf tx (+ x (draw-label "Sélection " x y size :lightgray)))
                (destructuring-bind (x0 y0 z0 x1 y1 z1) box
                  (incf tx (draw-number (- x1 x0 -1) (buffer-a buffers) tx y size :white))
                  (incf tx (draw-label "×" tx y size :white))
                  (incf tx (draw-number (- y1 y0 -1) (buffer-b buffers) tx y size :white))
                  (incf tx (draw-label "×" tx y size :white))
                  (incf tx (draw-number (- z1 z0 -1) (buffer-c buffers) tx y size :white)))
                (when (doc-floating doc)
                  (draw-text "  flottante" tx y size :skyblue))))
            ;; Message.
            (when (scene-message scene)
              (incf y (+ line 4))
              (draw-text (scene-message scene) x y size :yellow))))))))
