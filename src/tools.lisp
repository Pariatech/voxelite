(in-package #:voxelite)

;;; Outils de la souris : poser, effacer, peindre, pipette.
;;;
;;; Un glisser du clic gauche est une seule entrée d'historique (un trait).
;;; - Poser : la première case est celle devant la face visée ; en glissant, on
;;;   pose sur le plan de cette case (perpendiculaire à la face visée), pour
;;;   ne pas s'empiler vers la caméra.
;;; - Effacer : le voxel visé ; en glissant, seulement dans la couche du
;;;   premier (même coordonnée le long de la normale), pour ne pas creuser.
;;; - Peindre : le voxel visé, partout où passe la souris.
;;; - Pipette (Alt + clic, ou I) : la couleur du voxel visé devient la couleur
;;;   active.

(defclass stroke ()
  ((tool :initarg :tool :reader stroke-tool)
   (axis :initarg :axis :reader stroke-axis :type fixnum)
   (coordinate :initarg :coordinate :reader stroke-coordinate :type fixnum
               :documentation "Indice des cases du trait le long de AXIS.")
   (plane :initarg :plane :initform 0f0 :reader stroke-plane :type single-float
          :documentation "Poser : le plan de la face visée au départ, le long de AXIS.")
   (last-x :initform most-negative-fixnum :accessor stroke-last-x)
   (last-y :initform 0 :accessor stroke-last-y)
   (last-z :initform 0 :accessor stroke-last-z))
  (:documentation "Un glisser en cours."))

(defparameter *tool-labels* '(:place "Poser" :erase "Effacer" :paint "Peindre"))

(defun tool-label (tool) (getf *tool-labels* tool))

(defun stroke-visit (stroke x y z)
  "Vrai si (X Y Z) n'est pas la dernière case du trait ; la note."
  (unless (and (= x (stroke-last-x stroke)) (= y (stroke-last-y stroke)) (= z (stroke-last-z stroke)))
    (setf (stroke-last-x stroke) x (stroke-last-y stroke) y (stroke-last-z stroke) z)
    t))

(defun apply-tool (doc tool part x y z)
  "Applique TOOL à la case (X Y Z) de PART, dans l'entrée en cours."
  (ecase tool
    (:place (when (zerop (voxel-part-voxel part x y z))
              (doc-set-voxel doc part x y z (doc-color doc))))
    (:erase (doc-set-voxel doc part x y z 0))
    (:paint (unless (zerop (voxel-part-voxel part x y z))
              (doc-set-voxel doc part x y z (doc-color doc))))))

(defun begin-stroke (doc pick)
  "Commence un trait de l'outil du document là où vise PICK. Renvoie le trait,
ou NIL s'il n'y a rien à faire."
  (let ((tool (doc-tool doc))
        (part (doc-part doc)))
    (when (and (pick-kind pick) (or (eq tool :place) (eq (pick-kind pick) :voxel)))
      (let* ((axis (normal-axis (pick-nx pick) (pick-ny pick) (pick-nz pick))))
        (multiple-value-bind (x y z) (if (eq tool :place)
                                         (pick-target pick)
                                         (values (pick-x pick) (pick-y pick) (pick-z pick)))
          (when (voxel-part-in-bounds-p part x y z)
           (let* ((coordinate (case axis (0 x) (1 y) (t z)))
                 (normal (case axis (0 (pick-nx pick)) (1 (pick-ny pick)) (t (pick-nz pick))))
                 ;; La face visée est le côté de la case tourné vers le voxel touché.
                 (stroke (make-instance 'stroke :tool tool :axis axis :coordinate coordinate
                                                :plane (float (if (plusp normal) coordinate (1+ coordinate))
                                                              1f0))))
            (begin-edit doc (tool-label tool))
            (stroke-visit stroke x y z)
            (apply-tool doc tool part x y z)
            stroke)))))))

(defun continue-stroke (doc stroke pick part-matrix ox oy oz dx dy dz)
  "Prolonge STROKE sous le rayon de la souris (repère du modèle)."
  (let ((part (doc-part doc))
        (tool (stroke-tool stroke)))
    (if (eq tool :place)
        (multiple-value-bind (x y z) (plane-cell pick part-matrix ox oy oz dx dy dz
                                                 (stroke-axis stroke) (stroke-plane stroke)
                                                 (stroke-coordinate stroke))
          (when (and x (stroke-visit stroke x y z))
            (apply-tool doc tool part x y z)))
        (when (eq :voxel (pick-ray pick part part-matrix ox oy oz dx dy dz))
          (let ((x (pick-x pick)) (y (pick-y pick)) (z (pick-z pick)))
            (when (and (or (eq tool :paint)
                           (= (stroke-coordinate stroke) (case (stroke-axis stroke) (0 x) (1 y) (t z))))
                       (stroke-visit stroke x y z))
              (apply-tool doc tool part x y z)))))))

(defun end-stroke (doc)
  (end-edit doc))

(defun pick-color (doc pick)
  "Pipette : la couleur du voxel visé devient la couleur active. Renvoie
l'index, ou NIL."
  (when (eq (pick-kind pick) :voxel)
    (let ((index (voxel-part-voxel (doc-part doc) (pick-x pick) (pick-y pick) (pick-z pick))))
      (unless (zerop index)
        (setf (doc-color doc) index)))))
