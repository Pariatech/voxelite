(in-package #:voxelite)

;;; Sculpture : pinceau rond et passes qui changent la forme selon les voisins.
;;;
;;; - EDIT-BALL : une boule de rayon R (R = 1 : une case ; une case à distance
;;;   d du centre y est si d² ≤ R² − R), pour Poser, Effacer, Peindre.
;;; - Adoucir (:SMOOTH), une passe : un voxel plein qui a 9 voisins pleins ou
;;;   moins sur 26 est retiré (coins, bosses d'un voxel) ; une case vide qui en
;;;   a 17 ou plus est remplie de la couleur la plus présente autour (creux
;;;   d'un voxel, coins rentrants). Une face plane (17 pleins autour d'un voxel
;;;   de la surface, 9 autour d'une case vide devant) et une arête (11) ne
;;;   bougent pas. Règle symétrique : n pleins ↔ 26 − n vides.
;;; - Chanfreiner (:CHAMFER), une passe : un voxel plein qui a du vide sur deux
;;;   axes différents (une arête vive, un coin) est retiré. L passes font un
;;;   biseau à 45° de L voxels ; une face plane ne bouge pas.
;;; Une passe lit l'état d'avant la passe (pas d'effet de cascade), sur une
;;; région (une boîte, éventuellement réduite à une boule), avec ses images par
;;; la symétrie du document. Hors de la pièce : vide.

(deftype sculpt-kind () '(member :smooth :chamfer))

(defun sculpt-tool-p (tool) (member tool '(:smooth :chamfer)))

(declaim (inline in-ball-p))
(defun in-ball-p (dx dy dz radius)
  (declare (type fixnum dx dy dz radius))
  (<= (+ (* dx dx) (* dy dy) (* dz dz)) (- (* radius radius) radius)))

(defun edit-ball (doc part action index cx cy cz radius)
  "Boule de rayon RADIUS (1 : la case seule) centrée sur (CX CY CZ), avec la
symétrie du document. Dans l'entrée en cours."
  (let ((r (1- radius)))
    (loop for dy from (- r) to r
          do (loop for dz from (- r) to r
                   do (loop for dx from (- r) to r
                            when (in-ball-p dx dy dz radius)
                              do (edit-voxel doc part action index (+ cx dx) (+ cy dy) (+ cz dz)))))))

(defun full-voxel-p (part x y z)
  (and (voxel-part-in-bounds-p part x y z) (plusp (voxel-part-voxel part x y z))))

(defun smooth-value (part x y z counts)
  "La nouvelle valeur de (X Y Z) pour Adoucir, ou NIL. COUNTS : tableau de
256 entiers (couleurs des voisins), réutilisé."
  (let ((full 0)
        (value (voxel-part-voxel part x y z)))
    (fill counts 0)
    (loop for dy from -1 to 1
          do (loop for dz from -1 to 1
                   do (loop for dx from -1 to 1
                            unless (and (zerop dx) (zerop dy) (zerop dz))
                              do (let ((nx (+ x dx)) (ny (+ y dy)) (nz (+ z dz)))
                                   (when (full-voxel-p part nx ny nz)
                                     (incf full)
                                     (incf (aref counts (voxel-part-voxel part nx ny nz))))))))
    (cond ((and (plusp value) (<= full 9)) 0)
          ((and (zerop value) (>= full 17))
           (loop with best = 1 for i from 1 below 256
                 when (> (aref counts i) (aref counts best)) do (setf best i)
                 finally (return best))))))

(defun chamfer-value (part x y z)
  "0 si (X Y Z) est plein avec du vide sur deux axes différents, sinon NIL."
  (when (plusp (voxel-part-voxel part x y z))
    (let ((open-axes 0))
      (when (or (not (full-voxel-p part (1- x) y z)) (not (full-voxel-p part (1+ x) y z))) (incf open-axes))
      (when (or (not (full-voxel-p part x (1- y) z)) (not (full-voxel-p part x (1+ y) z))) (incf open-axes))
      (when (or (not (full-voxel-p part x y (1- z))) (not (full-voxel-p part x y (1+ z)))) (incf open-axes))
      (when (>= open-axes 2) 0))))

(defun sculpt-region (doc part x0 y0 z0 x1 y1 z1 &key center radius (symmetry (doc-symmetry doc)))
  "Les cases de la boîte (X0 Y0 Z0)–(X1 Y1 Z1) (bornes comprises, coupée à la
pièce), réduite à la boule CENTER (x y z) de rayon RADIUS si donnée, et leurs
images par SYMMETRY : une liste d'indices (x + w·(z + d·y)) sans doublon."
  (declare (ignorable doc))
  (let ((w (voxel-part-width part)) (h (voxel-part-height part)) (d (voxel-part-depth part))
        (seen (make-hash-table))
        (cells '()))
    (multiple-value-bind (x0 x1) (order x0 x1)
      (multiple-value-bind (y0 y1) (order y0 y1)
        (multiple-value-bind (z0 z1) (order z0 z1)
          (loop for y from (max y0 0) to (min y1 (1- h))
                do (loop for z from (max z0 0) to (min z1 (1- d))
                         do (loop for x from (max x0 0) to (min x1 (1- w))
                                  when (or (null center)
                                           (in-ball-p (- x (first center)) (- y (second center))
                                                      (- z (third center)) radius))
                                    do (dolist (sx (if (member 0 symmetry) '(nil t) '(nil)))
                                         (dolist (sy (if (member 1 symmetry) '(nil t) '(nil)))
                                           (dolist (sz (if (member 2 symmetry) '(nil t) '(nil)))
                                             (let ((index (+ (if sx (- w 1 x) x)
                                                             (* w (+ (if sz (- d 1 z) z)
                                                                     (* d (if sy (- h 1 y) y)))))))
                                               (unless (gethash index seen)
                                                 (setf (gethash index seen) t)
                                                 (push index cells))))))))))))
    cells))

(defun sculpt-cells (doc part kind cells &optional (passes 1))
  "PASSES passes de KIND (:SMOOTH, :CHAMFER) sur CELLS (indices de
SCULPT-REGION), chacune sur l'état d'avant la passe. Dans l'entrée en cours.
Renvoie le nombre de cases changées."
  (let ((w (voxel-part-width part)) (d (voxel-part-depth part))
        (counts (make-array 256 :element-type 'fixnum))
        (changed 0))
    (dotimes (pass passes)
      (let ((changes '()))
        (dolist (index cells)
          (multiple-value-bind (y rest) (floor index (* w d))
            (multiple-value-bind (z x) (floor rest w)
              (let ((new (ecase kind
                           (:smooth (smooth-value part x y z counts))
                           (:chamfer (chamfer-value part x y z)))))
                (when (and new (/= new (voxel-part-voxel part x y z)))
                  (push (list x y z new) changes))))))
        (when (null changes) (return))
        (loop for (x y z new) in changes
              do (doc-set-voxel doc part x y z new)
                 (incf changed))))
    changed))

(defun edit-sculpt (doc part kind x0 y0 z0 x1 y1 z1 &key (passes 1) (symmetry (doc-symmetry doc)))
  "PASSES passes de KIND dans la boîte (X0 Y0 Z0)–(X1 Y1 Z1), avec SYMMETRY.
Renvoie le nombre de cases changées."
  (sculpt-cells doc part kind (sculpt-region doc part x0 y0 z0 x1 y1 z1 :symmetry symmetry) passes))

(defun sculpt-at (doc part kind x y z radius)
  "Une passe de KIND dans la boule de rayon RADIUS centrée sur (X Y Z)."
  (let ((r (1- radius)))
    (sculpt-cells doc part kind
                  (sculpt-region doc part (- x r) (- y r) (- z r) (+ x r) (+ y r) (+ z r)
                                 :center (list x y z) :radius radius))))

(defun sculpt-radius (doc)
  "Rayon de la boule d'Adoucir et de Chanfreiner à la souris : le pinceau, 2
au moins (un seul voxel ne voit pas assez de voisins)."
  (max 2 (doc-brush doc)))

(defun doc-sculpt-selection (doc kind &optional (passes 1))
  "PASSES passes de KIND sur la sélection, en une entrée d'historique."
  (let ((box (or (doc-selection doc) (error "Pas de sélection."))))
    (doc-commit-floating doc)
    (with-edit (doc (if (eq kind :smooth) "Adoucir la sélection" "Chanfreiner la sélection"))
      (apply #'edit-sculpt doc (doc-part doc) kind (append box (list :passes passes))))))
