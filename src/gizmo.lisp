(in-package #:voxelite)

;;; Gizmo de la pièce active : trois anneaux pour la tourner (X rouge, Y vert,
;;; Z bleu) et trois flèches pour la déplacer, autour de son pivot, orientés
;;; comme le repère de son parent (les rotations et décalages des pièces sont
;;; dans ce repère). Taille constante à l'écran (proportionnelle à la distance
;;; de la caméra), dessiné par-dessus le modèle.
;;;
;;; En mode Animer, tirer une poignée pose une clé à l'image courante ; au
;;; repos (outil Pivot), elle change la rotation ou le décalage de repos. Crans
;;; de 15° et d'un voxel, Maj : libre. Échap annule le glisser. Tout le glisser
;;; est une entrée d'historique (instantané de structure, comme les pièces).
;;;
;;; Visée et dessin sans allocation : le gizmo (matrices, poignée survolée) est
;;; préalloué, le maillage dynamique est refait à chaque image.

(defparameter *gizmo-screen-size* 0.12f0 "Rayon des anneaux, en fraction de la distance à la caméra.")
(defparameter *gizmo-tolerance* 0.1f0 "Distance de visée d'une poignée, en fraction du rayon.")
(defparameter *gizmo-ring-thickness* 0.035f0 "Épaisseur des anneaux, en fraction du rayon.")
(defparameter *gizmo-arrow-start* 1.15f0 "Début des flèches, en rayons.")
(defparameter *gizmo-arrow-end* 1.75f0 "Bout des flèches, en rayons.")
(defparameter *gizmo-snap-degrees* 15)
(defconstant +gizmo-segments+ 32)
(defconstant +gizmo-quads+ (+ (* 3 +gizmo-segments+ 4) (* 3 12) 6)
  "Anneaux (4 faces par segment), flèches (tige et pointe), centre.")

(defvar *ring-cos*
  (let ((v (make-array (1+ +gizmo-segments+) :element-type 'single-float)))
    (dotimes (i (length v) v) (setf (aref v i) (float (cos (/ (* 2 pi i) +gizmo-segments+)) 1f0)))))
(defvar *ring-sin*
  (let ((v (make-array (1+ +gizmo-segments+) :element-type 'single-float)))
    (dotimes (i (length v) v) (setf (aref v i) (float (sin (/ (* 2 pi i) +gizmo-segments+)) 1f0)))))

(defclass gizmo ()
  ((frame :initform (mat4-identity! (make-mat4)) :reader gizmo-frame
          :documentation "Repère du gizmo (pivot, axes du parent) → modèle.")
   (inverse :initform (mat4-identity! (make-mat4)) :reader gizmo-inverse)
   (radius :initform 1f0 :accessor gizmo-radius :type single-float)
   (hover :initform nil :accessor gizmo-hover
          :documentation "Poignée sous la souris : 0 à 2, anneau de l'axe X Y Z ; 3 à 5, flèche ; NIL.")))

(defun make-gizmo () (make-instance 'gizmo))

(defun ring-handle-p (handle) (< handle 3))
(defun handle-axis (handle) (mod handle 3))

(defun gizmo-place (gizmo parent-matrix wx wy wz radius)
  "Le gizmo en (WX WY WZ) du modèle, aux axes de PARENT-MATRIX (une pose de
pièce, ou NIL : les axes du modèle), de rayon RADIUS. Sans allocation."
  (declare (type single-float wx wy wz radius))
  (let ((frame (gizmo-frame gizmo)))
    (if parent-matrix
        (replace frame parent-matrix)
        (mat4-identity! frame))
    (setf (aref frame 12) wx (aref frame 13) wy (aref frame 14) wz
          (gizmo-radius gizmo) radius)
    (mat4-rigid-inverse! (gizmo-inverse gizmo) frame))
  gizmo)

(defun gizmo-local-ray (gizmo ox oy oz dx dy dz)
  "Le rayon (O, D) du modèle dans le repère du gizmo."
  (let ((inverse (gizmo-inverse gizmo)))
    (multiple-value-bind (px py pz) (mat4-transform-point inverse ox oy oz)
      (multiple-value-bind (qx qy qz) (mat4-transform-point inverse (+ ox dx) (+ oy dy) (+ oz dz))
        (values px py pz (- qx px) (- qy py) (- qz pz))))))

(declaim (inline axis-of))
(defun axis-of (axis x y z)
  (case axis (0 x) (1 y) (t z)))

(defun ring-plane-point (gizmo axis ox oy oz dx dy dz)
  "Où le rayon (repère du modèle) coupe le plan de l'anneau AXIS : x y z dans le
repère du gizmo et la distance sur le rayon, ou NIL (parallèle, ou derrière)."
  (multiple-value-bind (px py pz rx ry rz) (gizmo-local-ray gizmo ox oy oz dx dy dz)
    (let ((o (axis-of axis px py pz)) (d (axis-of axis rx ry rz)))
      (when (> (abs d) 1f-6)
        (let ((tt (/ (- o) d)))
          (when (plusp tt)
            (values (+ px (* tt rx)) (+ py (* tt ry)) (+ pz (* tt rz)) tt)))))))

(defun axis-param (gizmo axis ox oy oz dx dy dz)
  "Sur l'axe AXIS du gizmo, le point le plus proche du rayon : sa coordonnée sur
l'axe, la distance entre les deux droites et la distance sur le rayon ; NIL si
le rayon est parallèle à l'axe."
  (multiple-value-bind (px py pz rx ry rz) (gizmo-local-ray gizmo ox oy oz dx dy dz)
    (let* ((a (+ (* rx rx) (* ry ry) (* rz rz)))
           (b (axis-of axis rx ry rz))
           (d (+ (* rx px) (* ry py) (* rz pz)))
           (e (axis-of axis px py pz))
           (denominator (- a (* b b))))
      (when (> denominator 1f-8)
        (let* ((tt (/ (- (* b e) d) denominator))
               (s (/ (- (* a e) (* b d)) denominator))
               (cx (- (+ px (* tt rx)) (if (= axis 0) s 0f0)))
               (cy (- (+ py (* tt ry)) (if (= axis 1) s 0f0)))
               (cz (- (+ pz (* tt rz)) (if (= axis 2) s 0f0))))
          (values s (sqrt (+ (* cx cx) (* cy cy) (* cz cz))) tt))))))

(defun gizmo-hit (gizmo ox oy oz dx dy dz)
  "La poignée la plus proche sous le rayon (repère du modèle), ou NIL. Sans allocation."
  (let ((radius (gizmo-radius gizmo))
        (best nil) (best-distance 0f0))
    (let ((tolerance (* *gizmo-tolerance* radius)))
      (dotimes (axis 3)
        (multiple-value-bind (x y z distance) (ring-plane-point gizmo axis ox oy oz dx dy dz)
          (when x
            (let ((r (sqrt (- (+ (* x x) (* y y) (* z z)) (let ((c (axis-of axis x y z))) (* c c))))))
              (when (and (< (abs (- r radius)) tolerance)
                         (or (null best) (< distance best-distance)))
                (setf best axis best-distance distance)))))
        (multiple-value-bind (s gap distance) (axis-param gizmo axis ox oy oz dx dy dz)
          (when (and s (plusp distance) (< gap (* 1.4f0 tolerance))
                     (<= (* *gizmo-arrow-start* radius) s (* (+ *gizmo-arrow-end* 0.1f0) radius))
                     (or (null best) (< distance best-distance)))
            (setf best (+ 3 axis) best-distance distance)))))
    best))

;;; Dessin

(defun oriented-quad (builder x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 nx ny nz r g b)
  "Un quad tourné vers la normale (NX NY NZ), quel que soit l'ordre des coins."
  (declare (type single-float x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 nx ny nz r g b))
  (multiple-value-bind (cx cy cz) (vec3-cross (- x1 x0) (- y1 y0) (- z1 z0) (- x2 x0) (- y2 y0) (- z2 z0))
    (if (>= (+ (* cx nx) (* cy ny) (* cz nz)) 0f0)
        (builder-quad builder x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 0f0 0f0 1f0 1f0 r g b)
        (builder-quad builder x0 y0 z0 x3 y3 z3 x2 y2 z2 x1 y1 z1 0f0 0f0 1f0 1f0 r g b))))

(defun handle-color (handle hover active)
  "Couleur d'une poignée : jaune si survolée ou tirée, sinon celle de son axe."
  (cond ((or (eql handle active) (and (null active) (eql handle hover))) (values 1f0 0.88f0 0.25f0))
        (t (case (handle-axis handle)
             (0 (values 0.95f0 0.3f0 0.3f0))
             (1 (values 0.35f0 0.9f0 0.35f0))
             (t (values 0.35f0 0.5f0 1f0))))))

(defun build-ring (builder axis radius thickness r g b)
  "L'anneau autour de AXIS : un tube carré de +GIZMO-SEGMENTS+ segments."
  (declare (type single-float radius thickness r g b))
  (let ((h (* 0.5f0 thickness)))
    (dotimes (i +gizmo-segments+)
      (let ((c0 (aref *ring-cos* i)) (s0 (aref *ring-sin* i))
            (c1 (aref *ring-cos* (1+ i))) (s1 (aref *ring-sin* (1+ i))))
        ;; Dans le plan de l'anneau : u = c, v = s ; l'axe le traverse.
        (macrolet ((point (c s radial along)
                     ;; Le point à RADIAL du centre dans la direction (C S), à
                     ;; ALONG sur l'axe : x y z.
                     `(let ((u (* ,radial ,c)) (v (* ,radial ,s)))
                        (case axis
                          (0 (values ,along u v))
                          (1 (values v ,along u))
                          (t (values u v ,along))))))
          (flet ((face (ra aa rb ab nr na)
                   ;; Une face du tube, de (RA, AA) à (RB, AB) en rayon et le long de
                   ;; l'axe, sur le segment ; normale NR (radiale) + NA (axe).
                   (multiple-value-bind (x0 y0 z0) (point c0 s0 ra aa)
                     (multiple-value-bind (x1 y1 z1) (point c1 s1 ra aa)
                       (multiple-value-bind (x2 y2 z2) (point c1 s1 rb ab)
                         (multiple-value-bind (x3 y3 z3) (point c0 s0 rb ab)
                           (multiple-value-bind (nx ny nz) (point (* 0.5f0 (+ c0 c1)) (* 0.5f0 (+ s0 s1)) nr na)
                             (oriented-quad builder x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 nx ny nz r g b))))))))
            (let ((in (- radius h)) (out (+ radius h)))
              (face out (- h) out h 1f0 0f0)       ; dehors
              (face in (- h) in h -1f0 0f0)        ; dedans
              (face in h out h 0f0 1f0)            ; dessus (le long de l'axe)
              (face in (- h) out (- h) 0f0 -1f0)))))))) ; dessous

(defun build-arrow (builder axis radius thickness r g b)
  "La flèche de AXIS : une tige et une pointe carrée (12 quads)."
  (declare (type single-float radius thickness r g b))
  (let* ((start (* *gizmo-arrow-start* radius))
         (tip (* *gizmo-arrow-end* radius))
         (head (- tip (* 0.25f0 radius)))
         (h (* 0.5f0 thickness))
         (w (* 2.2f0 thickness)))
    (macrolet ((along (a0 a1 half)
                 `(case axis
                    (0 (box-quads builder ,a0 (- ,half) (- ,half) ,a1 ,half ,half r g b))
                    (1 (box-quads builder (- ,half) ,a0 (- ,half) ,half ,a1 ,half r g b))
                    (t (box-quads builder (- ,half) (- ,half) ,a0 ,half ,half ,a1 r g b)))))
      (along start head h)
      (along head tip w))))

(defun build-gizmo-handles (builder gizmo active)
  "Remplit BUILDER (vidé d'abord) : anneaux, flèches et centre, dans le repère
du gizmo ; ACTIVE : la poignée tirée, ou NIL. +GIZMO-QUADS+ quads, sans allocation."
  (builder-reset builder)
  (let* ((radius (gizmo-radius gizmo))
         (thickness (* *gizmo-ring-thickness* radius))
         (hover (gizmo-hover gizmo)))
    (dotimes (axis 3)
      (multiple-value-bind (r g b) (handle-color axis hover active)
        (build-ring builder axis radius thickness r g b))
      (multiple-value-bind (r g b) (handle-color (+ 3 axis) hover active)
        (build-arrow builder axis radius thickness r g b)))
    (let ((c (* 1.2f0 thickness)))
      (box-quads builder (- c) (- c) (- c) c c c 1f0 1f0 1f0)))
  builder)

;;; Glisser une poignée

(defclass gizmo-drag ()
  ((handle :initarg :handle :reader drag-handle)
   (part :initarg :part :reader drag-part :documentation "Index de la pièce.")
   (animating :initarg :animating :reader drag-animating-p)
   (frame :initarg :frame :reader drag-frame)
   (before :initarg :before :reader drag-before :documentation "Instantané de structure du début.")
   (clip :initarg :clip :initform nil :reader drag-clip :documentation "Le clip au début (une valeur).")
   (clip-index :initarg :clip-index :initform nil :reader drag-clip-index)
   (rotation :initarg :rotation :reader drag-rotation :documentation "Rotation de départ (quaternion).")
   (offset :initarg :offset :reader drag-offset :documentation "Déplacement (animé) ou décalage (repos) de départ.")
   (interpolation :initarg :interpolation :initform :linear :reader drag-interpolation)
   (start :initarg :start :reader drag-start
          :documentation "Anneau : (x y z) dans son plan au départ ; flèche : la coordonnée sur l'axe.")
   (amount :initform 0f0 :accessor drag-amount :documentation "Angle (degrés) ou distance (voxels) actuels.")))

(defun drag-label (drag part)
  (format nil "~:[~;Clé : ~]~:[Déplacer~;Tourner~] ~a" (drag-animating-p drag)
          (ring-handle-p (drag-handle drag)) (voxel-part-name part)))

(defun begin-gizmo-drag (doc gizmo handle ox oy oz dx dy dz)
  "Commence à tirer la poignée HANDLE de GIZMO avec le rayon (O, D). Ouvre une
entrée d'historique (fermée par END-GIZMO-DRAG). Renvoie le glisser, ou NIL
si le rayon ne donne pas de point de départ."
  (let* ((index (doc-active-part doc))
         (animating (doc-animating-p doc))
         (axis (handle-axis handle))
         (start (if (ring-handle-p handle)
                    (multiple-value-bind (x y z) (ring-plane-point gizmo axis ox oy oz dx dy dz)
                      (and x (list x y z)))
                    (axis-param gizmo axis ox oy oz dx dy dz))))
    (when start
      (when animating (ensure-clip doc))
      (let* ((part (voxel-model-part (doc-model doc) index))
             (frame (doc-frame doc)))
        (multiple-value-bind (q x y z)
            (if animating
                (part-sample doc index)
                (values (copy-seq (voxel-part-rotation part)) (voxel-part-offset-x part)
                        (voxel-part-offset-y part) (voxel-part-offset-z part)))
          (let ((drag (make-instance 'gizmo-drag
                                     :handle handle :part index :animating animating :frame frame
                                     :before (structure-snapshot (doc-model doc))
                                     :clip (and animating (doc-clip doc))
                                     :clip-index (and animating (doc-clip-index doc))
                                     :interpolation (or (and animating (segment-interpolation doc index frame))
                                                        :linear)
                                     :rotation q :offset (list x y z) :start start)))
            (setf (doc-playing-p doc) nil)
            (begin-edit doc (drag-label drag part))
            drag))))))

(defun drag-apply (doc drag rotation offset)
  "Pose la rotation ROTATION et le déplacement OFFSET (liste) de la pièce du
glisser : une clé (depuis le clip du départ) ou les valeurs de repos."
  (let* ((model (doc-model doc))
         (part (voxel-model-part model (drag-part drag))))
    (if (drag-animating-p drag)
        (let ((clips (voxel-model-clips model))
              (index (drag-clip-index drag)))
          (when (and index (< index (length clips)))
            (setf (aref clips index)
                  (clip-with-key (drag-clip drag) (voxel-part-name part)
                                 (make-voxel-key (frame-time (drag-frame drag)) :offset offset :rotation rotation
                                                 :interpolation (drag-interpolation drag))))))
        (progn (replace (voxel-part-rotation part) rotation)
               (setf (voxel-part-offset-x part) (float (first offset) 1f0)
                     (voxel-part-offset-y part) (float (second offset) 1f0)
                     (voxel-part-offset-z part) (float (third offset) 1f0))))))

(defun update-gizmo-drag (doc drag gizmo ox oy oz dx dy dz &key free)
  "Suit le rayon (O, D) : tourne ou déplace la pièce depuis son état de départ.
Crans de *GIZMO-SNAP-DEGREES* et d'un voxel, sauf FREE."
  (let* ((handle (drag-handle drag))
         (axis (handle-axis handle)))
    (if (ring-handle-p handle)
        (multiple-value-bind (x y z) (ring-plane-point gizmo axis ox oy oz dx dy dz)
          (when x
            (destructuring-bind (sx sy sz) (drag-start drag)
              ;; Angle de S à P autour de l'axe : atan2((S × P)·axe, S·P).
              (multiple-value-bind (cx cy cz) (vec3-cross sx sy sz x y z)
                (let* ((degrees (* (/ 180 pi) (atan (axis-of axis cx cy cz) (vec3-dot sx sy sz x y z))))
                       (degrees (if free degrees (* *gizmo-snap-degrees* (round degrees *gizmo-snap-degrees*))))
                       (r (make-quat))
                       (q (copy-seq (drag-rotation drag))))
                  (setf (drag-amount drag) (float degrees 1f0))
                  (quat-from-axis-angle! r (if (= axis 0) 1f0 0f0) (if (= axis 1) 1f0 0f0) (if (= axis 2) 1f0 0f0)
                                         (float (* degrees (/ pi 180)) 1f0))
                  (drag-apply doc drag (quat-normalize! (quat-mul! q r q)) (drag-offset drag)))))))
        (let ((s (axis-param gizmo axis ox oy oz dx dy dz)))
          (when s
            (let* ((distance (- s (drag-start drag)))
                   ;; Crans d'un voxel de la pièce (1/finesse de bloc).
                   (r (float (voxel-part-resolution (doc-part doc)) 1f0))
                   (distance (if free distance (/ (fround (* r distance)) r)))
                   (offset (copy-list (drag-offset drag))))
              (setf (drag-amount drag) (float distance 1f0))
              (incf (nth axis offset) distance)
              (drag-apply doc drag (drag-rotation drag) offset)))))))

(defun end-gizmo-drag (doc drag &key cancel)
  "Fin du glisser : l'entrée d'historique se ferme (vide si rien n'a changé) ;
CANCEL remet l'état du départ."
  (let ((model (doc-model doc)))
    (when cancel
      (restore-structure model (drag-before drag)))
    (let ((after (structure-snapshot model)))
      (unless (structure-equal-p (drag-before drag) after)
        (setf (edit-structure (doc-edit doc)) (cons (drag-before drag) after))))
    (end-edit doc)
    (doc-fix-active-part doc)
    (doc-fix-active-clip doc)))
