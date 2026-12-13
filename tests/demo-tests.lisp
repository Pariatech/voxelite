(in-package #:voxelite/tests)

(def-suite demo :in :voxelite :description "Modèle de démonstration.")
(in-suite demo)

(test demo-model-is-a-hierarchy
  (let ((model (voxelite::make-demo-model))
        (pose (make-voxel-pose)))
    (is (= 3 (voxel-model-part-count model)))
    (is (equal '(-1 0 1) (map 'list #'voxel-part-parent (voxel-model-parts model))))
    (is (every (lambda (part) (plusp (voxel-part-count part))) (voxel-model-parts model)))
    (voxel-pose-rest! pose model)
    (multiple-value-bind (x0 y0 z0 x1 y1 z1) (voxel-model-bounds model pose)
      (declare (ignore y0))
      (is (= -8f0 x0)) (is (= -8f0 z0)) (is (= 8f0 x1)) (is (= 8f0 z1))
      ;; Le drapeau dépasse du haut de la tour (2 + 2 + 13).
      (is (> y1 17f0)))))
