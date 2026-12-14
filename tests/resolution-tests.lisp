(in-package #:voxelite/tests)

(def-suite resolution :in :voxelite :description "Finesse par pièce : Subdiviser, Simplifier, visée, exports.")
(in-suite resolution)

(defun frame-point (doc index x y z)
  "Le point (X Y Z) du repère de la pièce INDEX (en blocs), dans le modèle."
  (let ((pose (voxelite::rest-pose (voxelite::doc-model doc))))
    (multiple-value-list (mat4-transform-point (voxel-pose-frame pose index)
                                               (float x 1f0) (float y 1f0) (float z 1f0)))))

(defun glb-json (path)
  (let* ((glb (read-octets path))
         (json-length (u32-at glb 12)))
    (yason:parse (sb-ext:octets-to-string (subseq glb 20 (+ 20 json-length)) :external-format :utf-8))))

(defun position-bounds (json)
  "Les bornes min et max des positions de tous les maillages, dans leur nœud."
  (loop for mesh in (gethash "meshes" json)
        for accessor = (nth (gethash "POSITION" (gethash "attributes" (first (gethash "primitives" mesh))))
                            (gethash "accessors" json))
        collect (list (gethash "min" accessor) (gethash "max" accessor))))

(test subdivide-keeps-the-shape
  (let* ((doc (small-doc)) (old (voxelite::doc-part doc)))
    (setf (voxel-part-voxel old 2 3 4) 9
          (voxel-part-voxel old 7 7 7) 5)
    (voxelite::doc-set-part-pivot doc 0 4 0 4)
    (voxelite::doc-set-part-rotation doc 0 0 (sin (/ pi 8)) 0 (cos (/ pi 8)))
    (voxelite::doc-add-part doc :name "enfant" :size '(2 2 2) :parent 0 :offset '(1 8 1))
    (is (= 1 (voxel-part-resolution (voxelite::doc-part doc 1))))
    (let ((corner (world-point doc 0 2 3 4))
          (child (world-point doc 1 0 0 0))
          (new (voxelite::doc-set-part-resolution doc 0 4)))
      (is (= 4 (voxel-part-resolution new)))
      (is (equal '(32 32 32) (list (voxel-part-width new) (voxel-part-height new) (voxel-part-depth new))))
      (is (= (* 2 64) (voxel-part-count new)) "Chaque voxel devient 4³ voxels.")
      (is (= 9 (voxel-part-voxel new 8 12 16)))
      (is (= 9 (voxel-part-voxel new 11 15 19)))
      (is (= 0 (voxel-part-voxel new 12 15 19)))
      (is (points-near-p corner (world-point doc 0 8 12 16)) "La forme ne bouge pas.")
      (is (points-near-p child (world-point doc 1 0 0 0)) "L'enfant ne bouge pas.")
      (is (= 1 (voxel-part-resolution (voxelite::doc-part doc 1))) "La finesse ne passe pas aux enfants.")
      (is (null (voxelite::doc-set-part-resolution doc 0 4)) "Même finesse : rien.")
      ;; Un nouvel enfant prend la finesse de son parent ; le pivot est en blocs.
      (voxelite::doc-add-part doc :name "fin" :size '(4 4 4) :parent 0)
      (is (= 4 (voxel-part-resolution (voxelite::doc-part doc))))
      (voxelite::doc-undo doc)
      (voxelite::doc-undo doc)
      (is (eq old (voxelite::doc-part doc 0)) "L'annulation rend la pièce.")
      (is (points-near-p corner (world-point doc 0 2 3 4))))))

(test simplify-keeps-the-majority
  (let* ((doc (small-doc)))
    (voxelite::doc-set-part-resolution doc 0 2)
    (let ((part (voxelite::doc-part doc)))
      ;; Cellule (0 0 0) : 5 voxels sur 8, trois de 7 et deux de 3 → 7.
      (setf (voxel-part-voxel part 0 0 0) 7 (voxel-part-voxel part 1 0 0) 7 (voxel-part-voxel part 0 1 0) 7
            (voxel-part-voxel part 0 0 1) 3 (voxel-part-voxel part 1 1 1) 3)
      ;; Cellule (1 0 0) : 3 voxels sur 8 → vide.
      (setf (voxel-part-voxel part 2 0 0) 4 (voxel-part-voxel part 3 0 0) 4 (voxel-part-voxel part 2 1 0) 4)
      ;; Cellule (2 0 0) : 4 sur 8, la moitié → pleine.
      (dotimes (y 2) (dotimes (z 2) (setf (voxel-part-voxel part 4 y z) 6))))
    (let ((new (voxelite::doc-set-part-resolution doc 0 1)))
      (is (= 8 (voxel-part-width new)))
      (is (= 7 (voxel-part-voxel new 0 0 0)))
      (is (= 0 (voxel-part-voxel new 1 0 0)))
      (is (= 6 (voxel-part-voxel new 2 0 0)))
      (is (= 2 (voxel-part-count new))))))

(test resolution-limits
  (let ((doc (voxelite::make-document :model (voxelite::make-new-model '(40 8 8)))))
    (signals error (voxelite::doc-set-part-resolution doc 0 8) "320 voxels : trop.")
    (signals error (voxelite::doc-set-part-resolution doc 0 3))
    (is (voxelite::doc-set-part-resolution doc 0 4))
    ;; Simplifier une taille qui ne tombe pas juste : arrondi au-dessus.
    (voxelite::doc-resize-part doc 0 161 32 32 '(:low :low :low))
    (is (= 41 (voxel-part-width (voxelite::doc-set-part-resolution doc 0 1))))))

(test fine-part-moves-and-resizes-in-blocks
  (let* ((doc (small-doc)))
    (voxelite::doc-set-part-resolution doc 0 2)
    (voxelite::doc-add-part doc :name "enfant" :size '(2 2 2) :parent 0 :offset '(1 8 1))
    (setf (voxel-part-voxel (voxelite::doc-part doc 0) 3 3 3) 9)
    (let ((voxel (world-point doc 0 3 3 3))
          (child (world-point doc 1 0 0 0)))
      ;; Grandir de 4 voxels en X, centré : 2 voxels de chaque côté = 1 bloc.
      (let ((new (voxelite::doc-resize-part doc 0 20 16 16)))
        (is (= 9 (voxel-part-voxel new 5 3 3)))
        (is (points-near-p voxel (world-point doc 0 5 3 3)))
        (is (points-near-p child (world-point doc 1 0 0 0)) "L'enfant ne bouge pas.")))
    ;; Le pivot au centre de la pièce, en blocs, puis changer de parent.
    (voxelite::doc-set-part-pivot doc 0 5 4 4)
    (voxelite::doc-set-part-rotation doc 0 0 (sin (/ pi 6)) 0 (cos (/ pi 6)))
    (let ((child (frame-point doc 1 0 0 0)))
      (voxelite::doc-set-part-parent doc 1 nil)
      (is (points-near-p child (frame-point doc 1 0 0 0)) "Changer de parent garde le pivot en place."))
    (let ((x (voxel-part-offset-x (voxelite::doc-part doc 0))))
      (voxelite::doc-move-part doc 0 0.5 0 0)
      (is (= (+ x 0.5) (voxel-part-offset-x (voxelite::doc-part doc 0))) "Décalage en blocs."))))

(test pick-a-fine-part
  (let* ((doc (small-doc))
         (pick (voxelite::make-pick)))
    (voxelite::doc-set-part-resolution doc 0 4)
    (setf (voxel-part-voxel (voxelite::doc-part doc) 9 0 13) 2)
    ;; La pièce 8³ est centrée : blocs (-4 0 -4)–(4 8 4). Le voxel (9 0 13)
    ;; occupe les blocs (2.25 0 3.25)–(2.5 0.25 3.5) de la pièce, (-1.75 0 -0.75)… du modèle.
    (let ((matrix (voxel-pose-matrix (voxelite::rest-pose (voxelite::doc-model doc)) 0)))
      (is (eq :voxel (voxelite::pick-ray pick (voxelite::doc-part doc) matrix -1.6 5.0 -0.6 0.0 -1.0 0.0)))
      (is (equal '(9 0 13 0 1 0) (list (voxelite::pick-x pick) (voxelite::pick-y pick) (voxelite::pick-z pick)
                                       (voxelite::pick-nx pick) (voxelite::pick-ny pick) (voxelite::pick-nz pick))))
      ;; À côté, le sol de la pièce : la case du voxel fin sous le rayon.
      (is (eq :floor (voxelite::pick-ray pick (voxelite::doc-part doc) matrix -1.9 5.0 -0.6 0.0 -1.0 0.0)))
      (is (equal '(8 13) (list (voxelite::pick-x pick) (voxelite::pick-z pick)))))))

(test gltf-of-a-fine-part
  (let* ((doc (small-doc))
         (path (scratch-path "fin.glb")))
    (shape doc :box :set 3 '(1 0 2) '(5 3 6))
    (voxelite::doc-set-part-pivot doc 0 4 0 4)
    (voxelite::export-gltf (voxelite::doc-model doc) path)
    (let ((coarse (glb-json path)))
      (voxelite::doc-set-part-resolution doc 0 8)
      (voxelite::export-gltf (voxelite::doc-model doc) path)
      (let ((fine (glb-json path)))
        (is (equalp (position-bounds coarse) (position-bounds fine)) "Mêmes bornes, en blocs.")
        (is (equalp (gethash "translation" (first (gethash "nodes" coarse)))
                    (gethash "translation" (first (gethash "nodes" fine)))))))))

(test fine-part-file-round-trip
  (let* ((doc (small-doc))
         (path (scratch-path "fin.vxl")))
    (voxelite::doc-set-part-resolution doc 0 2)
    (setf (voxel-part-voxel (voxelite::doc-part doc) 15 15 15) 4)
    (write-voxel-model (voxelite::doc-model doc) path)
    (let ((part (voxel-model-part (read-voxel-model path) 0)))
      (is (= 2 (voxel-part-resolution part)))
      (is (= 4 (voxel-part-voxel part 15 15 15))))))
