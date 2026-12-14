(in-package #:voxelite)

;;; Outils de la souris. L'action (poser, effacer, peindre) et la forme (voxel,
;;; ligne, boîte, sphère, remplissage) se combinent ; la symétrie du document
;;; s'applique à tout (EDIT-VOXEL). Un glisser du clic gauche est une seule
;;; entrée d'historique.
;;;
;;; - Voxel (un trait) : poser commence devant la face visée et continue sur le
;;;   plan de cette face (pas d'empilement vers la caméra) ; effacer reste dans
;;;   la couche du premier voxel (pour ne pas creuser) ; peindre suit la souris.
;;; - Ligne, boîte, sphère : du point de départ au point sous la souris, sur le
;;;   plan de la face visée au départ ; la molette pendant le glisser donne
;;;   l'épaisseur le long de la normale (vers l'extérieur pour poser, vers
;;;   l'intérieur sinon) ; une sphère est ronde d'office (épaisseur = le plus
;;;   petit côté du rectangle), la molette corrige. L'aperçu est la forme elle-même : à chaque changement,
;;;   l'entrée en cours est défaite puis refaite (DOC-REVERT-EDIT).
;;; - Remplissage (un clic) : poser remplit une zone vide fermée, dans le plan
;;;   de la face visée : celle de la case visée (le sol au milieu d'un
;;;   contour), sinon l'intérieur du cadre dont on vise le dessus
;;;   (EDIT-FILL-ENCLOSED) ; jamais un plan ouvert. Effacer et peindre agissent
;;;   sur les voxels connexes de la même couleur, en 3D.
;;; - Sélection : comme une boîte (glisser, molette pour l'épaisseur, vers
;;;   l'intérieur), mais sans rien modifier ; un clic dans le vide désélectionne.
;;; - Rond : la boule du pinceau (rayon = taille du pinceau) sur la case visée,
;;;   le long du trait, qui suit la surface (comme peindre) : poser ajoute
;;;   devant la face visée, effacer creuse, peindre colore.
;;; - Adoucir, Chanfreiner (actions, quelle que soit la forme, sauf Sélection
;;;   et Pivot) : une passe dans la boule du pinceau (rayon 2 au moins) autour
;;;   du voxel visé, le long du trait (sculpt.lisp).
;;; - Pivot : un clic pose le pivot de la pièce active au centre de la face
;;;   visée (une case du sol : au centre de la case, au sol).
;;; - Pipette (Alt + clic, ou I) : la couleur du voxel visé devient la couleur
;;;   active.

(defclass stroke ()
  ((tool :initarg :tool :reader stroke-tool)
   (shape :initarg :shape :reader stroke-shape)
   (axis :initarg :axis :reader stroke-axis :type fixnum)
   (coordinate :initarg :coordinate :reader stroke-coordinate :type fixnum
               :documentation "Indice des cases du départ le long de AXIS.")
   (plane :initarg :plane :initform 0f0 :reader stroke-plane :type single-float
          :documentation "Le plan de la face visée au départ, le long de AXIS.")
   (direction :initarg :direction :initform 1 :reader stroke-direction :type fixnum
              :documentation "Sens de l'épaisseur le long de AXIS (formes).")
   (start-x :initarg :x :reader stroke-start-x :type fixnum)
   (start-y :initarg :y :reader stroke-start-y :type fixnum)
   (start-z :initarg :z :reader stroke-start-z :type fixnum)
   (thickness :initform 0 :accessor stroke-thickness :type fixnum
              :documentation "Cases ajoutées le long de AXIS (molette), formes seulement.")
   (last-x :initform most-negative-fixnum :accessor stroke-last-x)
   (last-y :initform 0 :accessor stroke-last-y)
   (last-z :initform 0 :accessor stroke-last-z)
   (last-thickness :initform -1 :accessor stroke-last-thickness))
  (:documentation "Un glisser en cours."))

(defparameter *tool-labels* '(:place "Poser" :erase "Effacer" :paint "Peindre"
                              :smooth "Adoucir" :chamfer "Chanfrein"))
(defparameter *shape-labels* '(:voxel "Voxel" :line "Ligne" :box "Boîte" :sphere "Sphère"
                               :fill "Remplir" :round "Rond" :select "Sélection"
                               :pivot "Pivot (clic)"))

(defun tool-label (tool) (getf *tool-labels* tool))
(defun shape-label (shape) (getf *shape-labels* shape))

(defun stroke-visit (stroke x y z)
  "Vrai si (X Y Z) n'est pas la dernière case du trait ; la note."
  (unless (and (= x (stroke-last-x stroke)) (= y (stroke-last-y stroke)) (= z (stroke-last-z stroke))
               (= (stroke-thickness stroke) (stroke-last-thickness stroke)))
    (setf (stroke-last-x stroke) x (stroke-last-y stroke) y (stroke-last-z stroke) z
          (stroke-last-thickness stroke) (stroke-thickness stroke))
    t))

(defparameter *max-brush* 16)

(defun brush-box (size axis direction x y z)
  "Le cube du pinceau de côté SIZE pour la case (X Y Z) : centré sur elle
dans le plan de la face, et partant d'elle le long de AXIS dans le sens
DIRECTION (vers l'extérieur pour poser, vers l'intérieur sinon). Valeurs
X0 Y0 Z0 X1 Y1 Z1, bornes comprises."
  (let* ((lo (- (floor (1- size) 2))) (hi (+ lo size -1))
         (along (* direction (1- size))))
    (flet ((range (c on-axis)
             (if on-axis
                 (if (minusp along) (values (+ c along) c) (values c (+ c along)))
                 (values (+ c lo) (+ c hi)))))
      (multiple-value-bind (x0 x1) (range x (= axis 0))
        (multiple-value-bind (y0 y1) (range y (= axis 1))
          (multiple-value-bind (z0 z1) (range z (= axis 2))
            (values x0 y0 z0 x1 y1 z1)))))))

(defun apply-tool (doc tool part x y z &optional (axis 1) (direction 1))
  "Applique TOOL (avec la couleur, le pinceau et la symétrie du document) à la
case (X Y Z) de PART, dans l'entrée en cours : une passe de sculpture, la
boule de la forme Rond, le cube du pinceau, ou la case."
  (cond ((sculpt-tool-p tool) (sculpt-at doc part tool x y z (sculpt-radius doc)))
        ((eq (doc-shape doc) :round) (edit-ball doc part tool (doc-color doc) x y z (doc-brush doc)))
        ((= 1 (doc-brush doc)) (edit-voxel doc part tool (doc-color doc) x y z))
        (t (multiple-value-call #'edit-box doc part tool (doc-color doc)
             (brush-box (doc-brush doc) axis direction x y z)))))

(defun brush-shape (tool shape)
  "La forme d'un trait : Rond pour la sculpture (sauf Sélection, Pivot)."
  (if (and (sculpt-tool-p tool) (not (member shape '(:select :pivot)))) :round shape))

(defun surface-shape-p (shape)
  "Les traits qui suivent la surface sous la souris (et pas le plan du départ)."
  (eq shape :round))

(defun stroke-label (tool shape)
  (if (or (eq shape :voxel) (sculpt-tool-p tool))
      (tool-label tool)
      (format nil "~a : ~(~a~)" (tool-label tool) (shape-label shape))))

(defun start-cell (tool shape pick)
  "Case de départ : le voxel visé pour sélectionner (la case du sol sinon),
devant la face visée pour poser, le voxel visé sinon."
  (if (if (eq shape :select) (not (eq (pick-kind pick) :voxel)) (eq tool :place))
      (pick-target pick)
      (values (pick-x pick) (pick-y pick) (pick-z pick))))

(defun face-center (pick &optional (resolution 1))
  "Centre de la face visée par PICK, dans le repère de la pièce : en blocs
pour une pièce de finesse RESOLUTION (en voxels pour 1)."
  (let ((k (/ 1f0 resolution)))
    (values (* k (+ (pick-x pick) 0.5f0 (* 0.5f0 (pick-nx pick))))
            (* k (+ (pick-y pick) 0.5f0 (* 0.5f0 (pick-ny pick))))
            (* k (+ (pick-z pick) 0.5f0 (* 0.5f0 (pick-nz pick)))))))

(defun begin-stroke (doc pick)
  "Commence un trait de l'outil et de la forme du document là où vise PICK.
Renvoie le trait (ou NIL : rien à faire, ou remplissage déjà fait)."
  (let* ((tool (doc-tool doc))
         (shape (brush-shape tool (doc-shape doc)))
         (part (doc-part doc)))
    (when (and (eq shape :select) (null (pick-kind pick)))
      (doc-deselect doc))
    (when (eq shape :pivot)
      (when (pick-kind pick)
        (multiple-value-call #'doc-set-part-pivot doc (doc-active-part doc)
          (face-center pick (voxel-part-resolution part))))
      (return-from begin-stroke nil))
    (when (and (pick-kind pick) (or (eq tool :place) (eq shape :select) (eq (pick-kind pick) :voxel)))
      (let ((axis (normal-axis (pick-nx pick) (pick-ny pick) (pick-nz pick))))
        (multiple-value-bind (x y z) (start-cell tool shape pick)
          (when (voxel-part-in-bounds-p part x y z)
            (let* ((coordinate (case axis (0 x) (1 y) (t z)))
                   (normal (case axis (0 (pick-nx pick)) (1 (pick-ny pick)) (t (pick-nz pick))))
                   ;; La face visée : le plan entre le voxel touché et la case devant.
                   (face (case axis (0 (+ (pick-x pick) (max normal 0)))
                           (1 (+ (pick-y pick) (max normal 0)))
                           (t (+ (pick-z pick) (max normal 0))))))
              (if (eq shape :fill)
                  (progn
                    (with-edit (doc (stroke-label tool shape))
                      (if (eq tool :place)
                          (let ((voxel (eq (pick-kind pick) :voxel)))
                            (edit-fill-enclosed doc part (doc-color doc)
                                                (and voxel (pick-x pick)) (pick-y pick) (pick-z pick)
                                                axis x y z))
                          (edit-fill doc part tool (doc-color doc) x y z)))
                    nil)
                  (let ((stroke (make-instance 'stroke :tool tool :shape shape :axis axis
                                                       :coordinate coordinate
                                                       :plane (float face 1f0)
                                                       :direction (if (and (eq tool :place)
                                                                               (not (eq shape :select)))
                                                                          normal
                                                                          (- normal))
                                                       :x x :y y :z z)))
                    (if (eq shape :select)
                        (doc-deselect doc)
                        (begin-edit doc (stroke-label tool shape)))
                    (stroke-visit stroke x y z)
                    (draw-stroke-shape doc stroke part x y z)
                    stroke)))))))))

(defun sphere-depth (stroke x y z)
  "Épaisseur ajoutée d'office à une sphère tirée jusqu'à (X Y Z) : le plus
petit côté du rectangle dans le plan, pour qu'elle soit ronde."
  (let ((dx (abs (- x (stroke-start-x stroke))))
        (dy (abs (- y (stroke-start-y stroke))))
        (dz (abs (- z (stroke-start-z stroke)))))
    (case (stroke-axis stroke)
      (0 (min dy dz))
      (1 (min dx dz))
      (t (min dx dy)))))

(defun stroke-extra (stroke x y z)
  "Cases ajoutées le long de l'axe du trait pour une forme tirée jusqu'à
(X Y Z) : la molette, plus la profondeur d'une sphère ronde."
  (max 0 (+ (stroke-thickness stroke)
            (if (eq (stroke-shape stroke) :sphere) (sphere-depth stroke x y z) 0))))

(defun draw-stroke-shape (doc stroke part x y z)
  "Voxel : applique l'outil à (X Y Z). Forme : refait l'aperçu du départ à
(X Y Z), épaissi le long de l'axe du trait."
  (let ((tool (stroke-tool stroke)))
    (if (member (stroke-shape stroke) '(:voxel :round))
        (apply-tool doc tool part x y z (stroke-axis stroke) (stroke-direction stroke))
        (let ((extra (* (stroke-extra stroke x y z) (stroke-direction stroke)))
              (select (eq (stroke-shape stroke) :select)))
          (unless select (doc-revert-edit doc))
          (multiple-value-bind (ex ey ez)
              (case (stroke-axis stroke)
                (0 (values (+ x extra) y z))
                (1 (values x (+ y extra) z))
                (t (values x y (+ z extra))))
            (if select
                (setf (doc-selection doc)
                      (clamp-box part (stroke-start-x stroke) (stroke-start-y stroke)
                                 (stroke-start-z stroke) ex ey ez))
                (edit-shape doc part (stroke-shape stroke) tool (doc-color doc)
                            (stroke-start-x stroke) (stroke-start-y stroke) (stroke-start-z stroke)
                            ex ey ez :hollow (doc-hollow-p doc))))))))

(defun stroke-thicken (doc stroke steps)
  "Molette pendant une forme : épaisseur + STEPS (jamais sous une épaisseur
nulle), aperçu refait. Pour une sphère, la molette corrige sa profondeur ronde."
  (unless (member (stroke-shape stroke) '(:voxel :round))
    (setf (stroke-thickness stroke)
          (max (if (eq (stroke-shape stroke) :sphere)
                   (- (sphere-depth stroke (stroke-last-x stroke) (stroke-last-y stroke)
                                    (stroke-last-z stroke)))
                   0)
               (+ (stroke-thickness stroke) steps)))
    (when (/= (stroke-thickness stroke) (stroke-last-thickness stroke))
      (setf (stroke-last-thickness stroke) (stroke-thickness stroke))
      (draw-stroke-shape doc stroke (doc-part doc)
                         (stroke-last-x stroke) (stroke-last-y stroke) (stroke-last-z stroke)))))

(defun continue-stroke (doc stroke pick part-matrix ox oy oz dx dy dz)
  "Prolonge STROKE sous le rayon de la souris (repère du modèle)."
  (let ((part (doc-part doc))
        (tool (stroke-tool stroke)))
    (cond
      ((surface-shape-p (stroke-shape stroke))
       ;; Rond et sculpture : la surface sous la souris (devant elle pour poser).
       (when (eq :voxel (pick-ray pick part part-matrix ox oy oz dx dy dz))
         (multiple-value-bind (x y z) (if (eq tool :place)
                                          (pick-target pick)
                                          (values (pick-x pick) (pick-y pick) (pick-z pick)))
           (when (stroke-visit stroke x y z)
             (draw-stroke-shape doc stroke part x y z)))))
      ((or (eq tool :place) (not (eq (stroke-shape stroke) :voxel)))
        ;; Poser, et toutes les formes : sur le plan de la face de départ.
        (multiple-value-bind (x y z) (plane-cell pick part-matrix ox oy oz dx dy dz
                                                 (stroke-axis stroke) (stroke-plane stroke)
                                                 (stroke-coordinate stroke))
          (when (and x (stroke-visit stroke x y z))
            (draw-stroke-shape doc stroke part x y z))))
      (t
        (when (eq :voxel (pick-ray pick part part-matrix ox oy oz dx dy dz))
          (let ((x (pick-x pick)) (y (pick-y pick)) (z (pick-z pick)))
            (when (and (or (eq tool :paint)
                           (= (stroke-coordinate stroke) (case (stroke-axis stroke) (0 x) (1 y) (t z))))
                       (stroke-visit stroke x y z))
              (apply-tool doc tool part x y z (stroke-axis stroke) (stroke-direction stroke)))))))))

(defun end-stroke (doc)
  "Ferme l'entrée du trait (une sélection n'en ouvre pas)."
  (when (and (doc-edit doc) (not (doc-floating doc)))
    (end-edit doc)))

(defun pick-color (doc pick)
  "Pipette : la couleur du voxel visé devient la couleur active. Renvoie
l'index, ou NIL."
  (when (eq (pick-kind pick) :voxel)
    (let ((index (voxel-part-voxel (doc-part doc) (pick-x pick) (pick-y pick) (pick-z pick))))
      (unless (zerop index)
        (setf (doc-color doc) index)))))
