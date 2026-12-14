(in-package #:voxelite)

;;; Curseur 3D et contour de la pièce active : les arêtes d'une boîte, en
;;; baguettes fines, dans des maillages dynamiques refaits à chaque image (72
;;; quads, toujours le même motif d'indices, sans allocation).

(defparameter *cursor-thickness* 0.06f0)
(defparameter *cursor-grow* 0.02f0 "Le curseur déborde un peu de la case, pour rester visible.")
(defparameter *outline-thickness* 0.08f0 "Épaisseur du contour de la pièce active, en blocs.")
(declaim (type single-float *line-scale*))
(defparameter *line-scale* 1f0
  "Voxels par bloc de la pièce active : les traits construits dans le repère de
ses voxels (curseur, contour, sélection) gardent leur épaisseur en blocs.")

(defun box-quads (builder x0 y0 z0 x1 y1 z1 r g b)
  "Les six faces de la boîte (X0 Y0 Z0)–(X1 Y1 Z1), tournées vers l'extérieur."
  (declare (type single-float x0 y0 z0 x1 y1 z1 r g b))
  (macrolet ((face (&rest corners)
               `(builder-quad builder ,@corners 0f0 0f0 1f0 1f0 r g b)))
    (face x1 y0 z1 x1 y0 z0 x1 y1 z0 x1 y1 z1)   ; +X
    (face x0 y0 z0 x0 y0 z1 x0 y1 z1 x0 y1 z0)   ; -X
    (face x0 y1 z1 x1 y1 z1 x1 y1 z0 x0 y1 z0)   ; +Y
    (face x0 y0 z0 x1 y0 z0 x1 y0 z1 x0 y0 z1)   ; -Y
    (face x0 y0 z1 x1 y0 z1 x1 y1 z1 x0 y1 z1)   ; +Z
    (face x1 y0 z0 x0 y0 z0 x0 y1 z0 x1 y1 z0))) ; -Z

(defun build-box-edges (builder x0 y0 z0 x1 y1 z1 thickness r g b)
  "Remplit BUILDER (vidé d'abord) avec les 12 arêtes de la boîte
(X0 Y0 Z0)–(X1 Y1 Z1), en baguettes d'épaisseur THICKNESS : 72 quads. Sans
allocation."
  (declare (type single-float x0 y0 z0 x1 y1 z1 thickness r g b))
  (builder-reset builder)
  (let ((h (* 0.5f0 thickness)))
    (macrolet ((along-x (y z) `(box-quads builder (- x0 h) (- ,y h) (- ,z h) (+ x1 h) (+ ,y h) (+ ,z h) r g b))
               (along-y (x z) `(box-quads builder (- ,x h) (- y0 h) (- ,z h) (+ ,x h) (+ y1 h) (+ ,z h) r g b))
               (along-z (x y) `(box-quads builder (- ,x h) (- ,y h) (- z0 h) (+ ,x h) (+ ,y h) (+ z1 h) r g b)))
      (along-x y0 z0) (along-x y0 z1) (along-x y1 z0) (along-x y1 z1)
      (along-y x0 z0) (along-y x0 z1) (along-y x1 z0) (along-y x1 z1)
      (along-z x0 y0) (along-z x0 y1) (along-z x1 y0) (along-z x1 y1)))
  builder)

(defun build-cursor (builder x y z r g b)
  "Les arêtes de la case (X Y Z) (entiers), un peu agrandie, couleur R G B."
  (let ((grow (* *line-scale* *cursor-grow*)))
    (build-box-edges builder (- (float x 1f0) grow) (- (float y 1f0) grow) (- (float z 1f0) grow)
                     (+ (float x 1f0) 1f0 grow) (+ (float y 1f0) 1f0 grow) (+ (float z 1f0) 1f0 grow)
                     (* *line-scale* *cursor-thickness*) r g b)))

(defun build-cursor-box (builder x0 y0 z0 x1 y1 z1 r g b)
  "Les arêtes des cases (X0 Y0 Z0) à (X1 Y1 Z1) (entiers, bornes comprises),
un peu agrandies, couleur R G B."
  (let ((grow (* *line-scale* *cursor-grow*)))
    (build-box-edges builder (- (float x0 1f0) grow) (- (float y0 1f0) grow) (- (float z0 1f0) grow)
                     (+ (float x1 1f0) 1f0 grow) (+ (float y1 1f0) 1f0 grow) (+ (float z1 1f0) 1f0 grow)
                     (* *line-scale* *cursor-thickness*) r g b)))

(defun build-part-outline (builder part)
  "Les arêtes de la boîte de PART, dans son repère."
  (build-box-edges builder 0f0 0f0 0f0 (float (voxel-part-width part) 1f0)
                   (float (voxel-part-height part) 1f0) (float (voxel-part-depth part) 1f0)
                   (* *line-scale* *outline-thickness*) 0.45f0 0.47f0 0.52f0))

(defparameter *gizmo-thickness* 0.14f0)

(defun build-gizmo (builder px py pz length)
  "Le repère du pivot (PX PY PZ) : un cube blanc et trois baguettes de LENGTH,
X rouge, Y verte, Z bleue (24 quads). Sans allocation."
  (declare (type single-float px py pz length))
  (builder-reset builder)
  (let ((h (* 0.5f0 *gizmo-thickness*))
        (c (* 1.6f0 *gizmo-thickness*)))
    (box-quads builder (- px c) (- py c) (- pz c) (+ px c) (+ py c) (+ pz c) 1f0 1f0 1f0)
    (box-quads builder px (- py h) (- pz h) (+ px length) (+ py h) (+ pz h) 0.95f0 0.3f0 0.3f0)
    (box-quads builder (- px h) py (- pz h) (+ px h) (+ py length) (+ pz h) 0.35f0 0.9f0 0.35f0)
    (box-quads builder (- px h) (- py h) pz (+ px h) (+ py h) (+ pz length) 0.35f0 0.5f0 1f0))
  builder)
