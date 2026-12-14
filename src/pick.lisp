(in-package #:voxelite)

;;; Viser : le rayon de la souris, ramené dans le repère de la pièce active.
;;;
;;; Le résultat (PICK) dit quel voxel est sous la souris et par quelle face :
;;; - :VOXEL : un voxel plein (X Y Z), touché par la face de normale N ;
;;; - :FLOOR : le rayon ne touche rien mais tombe sur le sol de la pièce
;;;   (Y = 0) dans ses limites : (X Y Z) est la case virtuelle sous le sol
;;;   (Y = -1), N vaut +Y, et la case à remplir est (X 0 Z) ;
;;; - NIL : rien.
;;; Dans les deux premiers cas, la case où poser est (X Y Z) + N.
;;;
;;; Sans allocation par image : le PICK et les matrices sont préalloués.

(defparameter *pick-distance* 4000f0)

(defclass pick ()
  ((kind :initform nil :accessor pick-kind :type (member nil :voxel :floor))
   (x :initform 0 :accessor pick-x :type fixnum)
   (y :initform 0 :accessor pick-y :type fixnum)
   (z :initform 0 :accessor pick-z :type fixnum)
   (nx :initform 0 :accessor pick-nx :type fixnum)
   (ny :initform 0 :accessor pick-ny :type fixnum)
   (nz :initform 0 :accessor pick-nz :type fixnum)
   (inverse :initform (make-mat4) :reader pick-inverse)))

(defun make-pick () (make-instance 'pick))

(defun pick-target (pick)
  "La case où poser : (X Y Z) + N."
  (values (+ (pick-x pick) (pick-nx pick)) (+ (pick-y pick) (pick-ny pick))
          (+ (pick-z pick) (pick-nz pick))))

(defun ray-to-part (pick part-matrix ox oy oz dx dy dz)
  "Le rayon (O, D) du repère du modèle dans celui des voxels de la pièce
(PART-MATRIX : voxel-pose-matrix, avec l'échelle de sa finesse). D garde le
paramètre du modèle : les distances touchées restent comparables d'une pièce
à l'autre."
  (let ((inverse (mat4-similarity-inverse! (pick-inverse pick) part-matrix)))
    (multiple-value-bind (px py pz) (mat4-transform-point inverse ox oy oz)
      (multiple-value-bind (qx qy qz) (mat4-transform-point inverse (+ ox dx) (+ oy dy) (+ oz dz))
        (values px py pz (- qx px) (- qy py) (- qz pz))))))

(defun pick-ray (pick part part-matrix ox oy oz dx dy dz)
  "Remplit PICK pour le rayon (O, D) du repère du modèle, sur PART placée par
PART-MATRIX. Renvoie PICK-KIND."
  (multiple-value-bind (px py pz rx ry rz) (ray-to-part pick part-matrix ox oy oz dx dy dz)
    (multiple-value-bind (hit distance x y z nx ny nz)
        (voxel-part-raycast part px py pz rx ry rz *pick-distance*)
      (declare (ignore distance))
      (flet ((set-pick (kind x y z nx ny nz)
               (setf (pick-kind pick) kind (pick-x pick) x (pick-y pick) y (pick-z pick) z
                     (pick-nx pick) nx (pick-ny pick) ny (pick-nz pick) nz)
               kind))
        (cond (hit
               ;; Origine dans un voxel (normale nulle) : on pose vers la caméra.
               (if (and (zerop nx) (zerop ny) (zerop nz))
                   (set-pick :voxel x y z 0 1 0)
                   (set-pick :voxel x y z nx ny nz)))
              ((and (< ry -1f-6) (> py 0f0))
               (let* ((distance (/ (- py) ry))
                      (fx (floor (+ px (* rx distance))))
                      (fz (floor (+ pz (* rz distance)))))
                 (if (and (< -1 fx (voxel-part-width part)) (< -1 fz (voxel-part-depth part)))
                     (set-pick :floor fx -1 fz 0 1 0)
                     (set-pick nil 0 0 0 0 0 0))))
              (t (set-pick nil 0 0 0 0 0 0)))))))

(defun plane-cell (pick part-matrix ox oy oz dx dy dz axis plane coordinate)
  "Case d'indice COORDINATE sur l'axe AXIS (0 X, 1 Y, 2 Z) sous le point où le
rayon (O, D) du repère du modèle coupe le plan AXIS = PLANE de la pièce : X Y
Z, ou NIL si le rayon ne coupe pas le plan devant lui. Pour poser en glissant
sur le plan de la face visée au début du trait."
  (multiple-value-bind (px py pz rx ry rz) (ray-to-part pick part-matrix ox oy oz dx dy dz)
    (let ((origin (case axis (0 px) (1 py) (t pz)))
          (direction (case axis (0 rx) (1 ry) (t rz))))
      (when (> (abs direction) 1f-6)
        (let ((distance (/ (- plane origin) direction)))
          (when (plusp distance)
            (let ((x (floor (+ px (* rx distance))))
                  (y (floor (+ py (* ry distance))))
                  (z (floor (+ pz (* rz distance)))))
              (case axis
                (0 (values coordinate y z))
                (1 (values x coordinate z))
                (t (values x y coordinate))))))))))

(defun normal-axis (nx ny nz)
  (declare (ignore nz))
  (cond ((/= nx 0) 0) ((/= ny 0) 1) (t 2)))
