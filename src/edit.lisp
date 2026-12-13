(in-package #:voxelite)

;;; Commandes d'édition : un voxel, boîte, ligne, sphère (ellipsoïde dans une
;;; boîte), remplissage. Toutes écrivent par EDIT-VOXEL, qui applique l'action
;;; (poser, effacer, peindre) et la symétrie du document : la souris, les
;;; raccourcis et les outils MCP ont donc les mêmes formes et la même symétrie.
;;;
;;; Action :
;;; - :PLACE : la couleur INDEX dans les cases vides (on ne recouvre pas) ;
;;; - :ERASE : vide les cases pleines ;
;;; - :PAINT : la couleur INDEX sur les cases pleines ;
;;; - :SET : la valeur INDEX partout (outils MCP, presse-papiers).
;;;
;;; Symétrie : axes X, Y, Z (liste de 0, 1, 2) ; le miroir de la coordonnée C
;;; sur un axe de taille N est N - 1 - C (autour du centre de la pièce).

(deftype action () '(member :place :erase :paint :set))

(defun action-value (action index old)
  "Nouvelle valeur d'une case qui vaut OLD sous ACTION, ou NIL pour ne pas y toucher."
  (ecase action
    (:place (when (zerop old) index))
    (:erase (unless (zerop old) 0))
    (:paint (unless (zerop old) index))
    (:set index)))

(defun set-one (doc part action index x y z)
  (when (voxel-part-in-bounds-p part x y z)
    (let ((new (action-value action index (voxel-part-voxel part x y z))))
      (when new (doc-set-voxel doc part x y z new)))))

(defun edit-voxel (doc part action index x y z &optional (symmetry (doc-symmetry doc)))
  "Applique ACTION (couleur INDEX) à la case (X Y Z) de PART et à ses images
par SYMMETRY. Dans l'entrée en cours."
  (let ((mx (if (member 0 symmetry) (- (voxel-part-width part) 1 x) x))
        (my (if (member 1 symmetry) (- (voxel-part-height part) 1 y) y))
        (mz (if (member 2 symmetry) (- (voxel-part-depth part) 1 z) z)))
    ;; Les huit combinaisons ; une image confondue avec une autre ne change rien
    ;; la deuxième fois (sauf :SET, idempotent aussi).
    (dolist (sx (if (= mx x) '(nil) '(nil t)))
      (dolist (sy (if (= my y) '(nil) '(nil t)))
        (dolist (sz (if (= mz z) '(nil) '(nil t)))
          (set-one doc part action index (if sx mx x) (if sy my y) (if sz mz z)))))))

(defun order (a b) (if (<= a b) (values a b) (values b a)))

(defun edit-box (doc part action index x0 y0 z0 x1 y1 z1 &key hollow)
  "Boîte de (X0 Y0 Z0) à (X1 Y1 Z1), bornes comprises, dans n'importe quel
ordre ; HOLLOW : seulement les faces."
  (multiple-value-bind (x0 x1) (order x0 x1)
    (multiple-value-bind (y0 y1) (order y0 y1)
      (multiple-value-bind (z0 z1) (order z0 z1)
        (loop for y from (max y0 0) to (min y1 (1- (voxel-part-height part)))
              do (loop for z from (max z0 0) to (min z1 (1- (voxel-part-depth part)))
                       do (loop for x from (max x0 0) to (min x1 (1- (voxel-part-width part)))
                                when (or (not hollow) (= x x0) (= x x1) (= y y0) (= y y1) (= z z0) (= z z1))
                                  do (edit-voxel doc part action index x y z))))))))

(defun edit-line (doc part action index x0 y0 z0 x1 y1 z1)
  "Segment de cases de (X0 Y0 Z0) à (X1 Y1 Z1) (Bresenham 3D : une case par pas
le long de l'axe le plus long)."
  (let* ((dx (- x1 x0)) (dy (- y1 y0)) (dz (- z1 z0))
         (steps (max (abs dx) (abs dy) (abs dz))))
    (if (zerop steps)
        (edit-voxel doc part action index x0 y0 z0)
        (loop for i from 0 to steps
              do (edit-voxel doc part action index
                             (+ x0 (round (* i dx) steps))
                             (+ y0 (round (* i dy) steps))
                             (+ z0 (round (* i dz) steps)))))))

(defun edit-sphere (doc part action index x0 y0 z0 x1 y1 z1 &key hollow)
  "Ellipsoïde inscrit dans la boîte (X0 Y0 Z0)–(X1 Y1 Z1), bornes comprises.
HOLLOW : seulement la coquille (cases pleines qui touchent l'extérieur)."
  (multiple-value-bind (x0 x1) (order x0 x1)
    (multiple-value-bind (y0 y1) (order y0 y1)
      (multiple-value-bind (z0 z1) (order z0 z1)
        (let ((cx (/ (+ x0 x1 1) 2)) (cy (/ (+ y0 y1 1) 2)) (cz (/ (+ z0 z1 1) 2))
              (rx (/ (- x1 x0 -1) 2)) (ry (/ (- y1 y0 -1) 2)) (rz (/ (- z1 z0 -1) 2)))
          (flet ((inside (x y z)
                   ;; Le centre de la case dans l'ellipsoïde (calcul exact en rationnels).
                   (<= (+ (expt (/ (- (+ x 1/2) cx) rx) 2)
                          (expt (/ (- (+ y 1/2) cy) ry) 2)
                          (expt (/ (- (+ z 1/2) cz) rz) 2))
                       1)))
            (loop for y from y0 to y1
                  do (loop for z from z0 to z1
                           do (loop for x from x0 to x1
                                    when (and (inside x y z)
                                              (or (not hollow)
                                                  (not (and (inside (1- x) y z) (inside (1+ x) y z)
                                                            (inside x (1- y) z) (inside x (1+ y) z)
                                                            (inside x y (1- z)) (inside x y (1+ z))))))
                                      do (edit-voxel doc part action index x y z))))))))))

(defun fill-region (part x y z &optional axis)
  "Cases connexes (par les faces) à (X Y Z) qui ont sa valeur, dans la couche
perpendiculaire à AXIS (0, 1, 2) qui la contient si AXIS est donné, sinon dans
toute la pièce. Renvoie une liste d'indices linéaires (X + W·(Z + D·Y))."
  (let* ((w (voxel-part-width part)) (h (voxel-part-height part)) (d (voxel-part-depth part))
         (voxels (voxel-part-voxels part))
         (value (voxel-part-voxel part x y z))
         (seen (make-array (* w h d) :element-type 'bit :initial-element 0))
         (stack (list (+ x (* w (+ z (* d y))))))
         (region '()))
    (setf (sbit seen (first stack)) 1)
    (loop while stack
          do (let ((i (pop stack)))
               (push i region)
               (multiple-value-bind (rest cx) (floor i w)
                 (multiple-value-bind (cy cz) (floor rest d)
                   (flet ((visit (nx ny nz)
                            (when (and (< -1 nx w) (< -1 ny h) (< -1 nz d))
                              (let ((j (+ nx (* w (+ nz (* d ny))))))
                                (when (and (zerop (sbit seen j)) (= value (aref voxels j)))
                                  (setf (sbit seen j) 1)
                                  (push j stack))))))
                     (unless (eql axis 0) (visit (1- cx) cy cz) (visit (1+ cx) cy cz))
                     (unless (eql axis 1) (visit cx (1- cy) cz) (visit cx (1+ cy) cz))
                     (unless (eql axis 2) (visit cx cy (1- cz)) (visit cx cy (1+ cz))))))))
    region))

(defun edit-fill (doc part action index x y z &optional axis)
  "Remplit la région connexe de même valeur que (X Y Z) (voir FILL-REGION)."
  (when (voxel-part-in-bounds-p part x y z)
    (let ((w (voxel-part-width part)) (d (voxel-part-depth part)))
      (dolist (i (fill-region part x y z axis))
        (multiple-value-bind (rest cx) (floor i w)
          (multiple-value-bind (cy cz) (floor rest d)
            (edit-voxel doc part action index cx cy cz)))))))

(defun edit-shape (doc part shape action index x0 y0 z0 x1 y1 z1 &key hollow axis)
  "Forme SHAPE (:VOXEL, :LINE, :BOX, :SPHERE, :FILL) de (X0 Y0 Z0) à
(X1 Y1 Z1) ; :VOXEL et :FILL n'utilisent que le premier point."
  (ecase shape
    (:voxel (edit-voxel doc part action index x0 y0 z0))
    (:line (edit-line doc part action index x0 y0 z0 x1 y1 z1))
    (:box (edit-box doc part action index x0 y0 z0 x1 y1 z1 :hollow hollow))
    (:sphere (edit-sphere doc part action index x0 y0 z0 x1 y1 z1 :hollow hollow))
    (:fill (edit-fill doc part action index x0 y0 z0 axis))))
