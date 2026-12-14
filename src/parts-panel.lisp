(in-package #:voxelite)

;;; Panneau de gauche : les pièces. L'arbre (une ligne par pièce, indentée
;;; selon sa profondeur ; clic : pièce active ; « o » / « - » : montrer,
;;; cacher), des boutons (nouvelle racine, nouvel enfant, supprimer, isoler,
;;; parent, taille, outil pivot) et le décalage et le pivot de la pièce active.
;;; PARTS-PANEL-LAYOUT sert au dessin et aux clics. Sans allocation.

(defparameter *parts-tree-rows* 10 "Lignes de l'arbre affichées au plus.")
(defparameter *tree-indent* 14 "Retrait par niveau de l'arbre, en points.")

(defparameter *parts-panel-rows*
  '(((:new-part) (:new-child))
    ((:delete-part) (:isolate))
    ((:label "Parent") (:parent -1) (:parent 1))
    ((:label "Largeur") (:size 0 -1) (:size-value 0) (:size 0 1))
    ((:label "Hauteur") (:size 1 -1) (:size-value 1) (:size 1 1))
    ((:label "Profondeur") (:size 2 -1) (:size-value 2) (:size 2 1))
    ((:label "Finesse") (:resolution 1) (:resolution 2) (:resolution 4) (:resolution 8))
    ((:shape :pivot))))

(defparameter *anim-panel-rows*
  '(((:animate))
    ((:clip -1) (:clip-name) (:clip 1))
    ((:new-clip) (:delete-clip))
    ((:label "Durée") (:duration -1) (:duration-value) (:duration 1))
    ((:loop) (:play))
    ((:label "Vitesse") (:speed -1) (:speed-value) (:speed 1))
    ((:set-key) (:delete-key))
    ((:interp :linear) (:interp :smooth) (:interp :step))
    ((:label "Tourner") (:key-rotate 0) (:key-rotate 1) (:key-rotate 2)))
  "Section Animation, sous la pièce active.")

(defun mouse-over-parts-panel-p ()
  (< (mouse-x) *parts-panel-width*))

(defun parts-panel-layout (model)
  "Positions du panneau des pièces : valeurs multiples x y-titre y-arbre
hauteur-ligne lignes-affichées y-boutons y-infos largeur taille-texte
y-animation (titre de la section, ses boutons dessous)."
  (let* ((x *panel-padding*)
         (size (max 12 (text-size 30)))
         (button (+ size 12))
         (y-title *panel-padding*)
         (y-tree (+ y-title size 14))
         (rows (min *parts-tree-rows* (voxel-model-part-count model)))
         (y-buttons (+ y-tree (* (1+ rows) (+ button 2)) 10))
         (y-info (+ y-buttons (* (length *parts-panel-rows*) (+ button 4)) 10))
         (y-anim (+ y-info (* 5 (+ size 8)) 10)))
    (values x y-title y-tree button rows y-buttons y-info
            (- *parts-panel-width* (* 2 *panel-padding*)) size y-anim)))

(defun tree-first-row (doc rows)
  "Première pièce affichée : l'arbre défile pour garder la pièce active visible."
  (max 0 (min (- (doc-active-part doc) (1- rows))
              (- (voxel-model-part-count (doc-model doc)) rows))))

(defun parts-panel-click (doc mx my)
  "Clic gauche sur le panneau des pièces. Renvoie vrai si le clic a servi."
  (let ((model (doc-model doc)))
    (multiple-value-bind (x y-title y-tree button rows y-buttons y-info width size y-anim)
        (parts-panel-layout model)
      (declare (ignore y-title y-info))
      (let ((first (tree-first-row doc rows)))
        (loop for i from first below (+ first rows)
              for y from y-tree by (+ button 2)
              when (point-in-rect-p mx my x y width button)
                do (if (>= mx (- (+ x width) button))
                       (let ((part (voxel-model-part model i)))
                         (doc-set-part-visible doc i (not (voxel-part-visible-p part))))
                       (doc-set-active-part doc i))
                   (return-from parts-panel-click t)))
      (do-button-rows (item bx by bw bh) (*parts-panel-rows* x y-buttons width button)
        (when (and (point-in-rect-p mx my bx by bw bh) (not (text-item-p item)))
          (panel-item-click doc item)
          (return-from parts-panel-click t)))
      (do-button-rows (item bx by bw bh) (*anim-panel-rows* x (+ y-anim size 8) width button)
        (when (and (point-in-rect-p mx my bx by bw bh) (not (text-item-p item)))
          (panel-item-click doc item)
          (return-from parts-panel-click t))))))

(defparameter *digit-labels* #("0" "1" "2" "3" "4" "5" "6" "7" "8" "9"))

(defun draw-half (value buffer x y size color)
  "Écrit VALUE arrondi au millième, sans zéros inutiles (12, -3.5, 0.0625…) ;
renvoie la largeur. Sans allocation."
  (let* ((scaled (round (* 10000 value)))
         (whole (truncate (abs scaled) 10000))
         (fraction (mod (abs scaled) 10000))
         (width 0))
    (when (minusp scaled)
      ;; -0.5 : le signe ne viendrait pas de la partie entière.
      (incf width (draw-label "-" x y size color)))
    (incf width (draw-number whole buffer (+ x width) y size color))
    (unless (zerop fraction)
      (incf width (draw-label "." (+ x width) y size color))
      (loop for unit = 1000 then (floor unit 10)
            while (and (plusp unit) (plusp fraction))
            do (multiple-value-bind (digit rest) (floor fraction unit)
                 (incf width (draw-label (svref *digit-labels* digit) (+ x width) y size color))
                 (setf fraction rest))))
    width))

(defun draw-triple (label a b c buffers x y size)
  "LABEL puis trois demi-nombres."
  (let ((tx (+ x (draw-label label x y size :lightgray))))
    (incf tx (draw-half a (buffer-a buffers) tx y size :white))
    (incf tx (draw-label " " tx y size :white))
    (incf tx (draw-half b (buffer-b buffers) tx y size :white))
    (incf tx (draw-label " " tx y size :white))
    (draw-half c (buffer-c buffers) tx y size :white)))

(defun draw-parts-panel (scene)
  (let* ((doc (scene-document scene))
         (model (doc-model doc))
         (buffers (scene-buffers scene))
         (mx (mouse-x)) (my (mouse-y)))
    (multiple-value-bind (x y-title y-tree button rows y-buttons y-info width size y-anim)
        (parts-panel-layout model)
      (draw-rectangle 0 0 *parts-panel-width* *window-height* '(30 32 38))
      (draw-text "Pièces" x y-title size :white)
      ;; L'arbre.
      (let ((first (tree-first-row doc rows))
            (count (voxel-model-part-count model)))
        (loop for i from first below (+ first rows)
              for y from y-tree by (+ button 2)
              for part = (voxel-model-part model i)
              for indent = (* *tree-indent* (part-depth model i))
              for hover = (point-in-rect-p mx my x y width button)
              do (draw-rectangle x y width button
                                 (cond ((= i (doc-active-part doc)) '(70 110 180))
                                       (hover '(62 66 76))
                                       (t '(48 51 59))))
                 (draw-text (voxel-part-name part) (+ x 8 indent) (+ y (floor (- button size) 2)) size
                            (if (voxel-part-visible-p part) :white :gray))
                 (draw-text (if (voxel-part-visible-p part) "o" "-")
                            (- (+ x width) button -8) (+ y (floor (- button size) 2)) size
                            (if (voxel-part-visible-p part) :white :gray)))
        (when (> count rows)
          (let ((y (+ y-tree (* rows (+ button 2)))))
            (incf y 2)
            (let ((tx (+ x (draw-number count (buffer-a buffers) x y size :gray))))
              (draw-text " pièces" tx y size :gray)))))
      ;; Boutons.
      (do-button-rows (item bx by bw bh) (*parts-panel-rows* x y-buttons width button)
        (if (text-item-p item)
            (draw-text (panel-item-label doc item) bx (+ by (floor (- bh size) 2)) size
                       (if (eq (first item) :label) :lightgray :white))
            (draw-button (panel-item-label doc item) bx by bw bh (panel-item-active-p doc item)
                         (point-in-rect-p mx my bx by bw bh) size)))
      ;; Animation.
      (draw-text "Animation" x y-anim size :white)
      (do-button-rows (item bx by bw bh) (*anim-panel-rows* x (+ y-anim size 8) width button)
        (if (text-item-p item)
            (draw-text (panel-item-label doc item) bx (+ by (floor (- bh size) 2)) size
                       (if (eq (first item) :label) :lightgray :white))
            (draw-button (panel-item-label doc item) bx by bw bh (panel-item-active-p doc item)
                         (point-in-rect-p mx my bx by bw bh) size)))
      ;; La pièce active.
      (let* ((part (doc-part doc))
             (line (+ size 8))
             (parent (voxel-part-parent part)))
        (let ((tx (+ x (draw-label "Parent " x y-info size :lightgray))))
          (draw-text (if (minusp parent) "aucun" (voxel-part-name (voxel-model-part model parent)))
                     tx y-info size :white))
        (draw-triple "Décalage " (voxel-part-offset-x part) (voxel-part-offset-y part)
                     (voxel-part-offset-z part) buffers x (+ y-info line) size)
        (draw-triple "Pivot " (voxel-part-pivot-x part) (voxel-part-pivot-y part)
                     (voxel-part-pivot-z part) buffers x (+ y-info (* 2 line)) size)
        (let ((r (float (voxel-part-resolution part) 1f0)))
          (draw-triple "En blocs " (/ (voxel-part-width part) r) (/ (voxel-part-height part) r)
                       (/ (voxel-part-depth part) r) buffers x (+ y-info (* 3 line)) size))
        (draw-text "Alt + flèches, Page : déplacer" x (+ y-info (* 4 line)) size :gray)))))
