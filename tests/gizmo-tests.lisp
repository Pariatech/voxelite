(in-package #:voxelite/tests)

(def-suite gizmo :in :voxelite :description "Gizmo : visée des poignées, tourner et déplacer en glissant.")
(in-suite gizmo)

(defun placed-gizmo (&optional (x 0f0) (y 0f0) (z 0f0))
  "Un gizmo de rayon 10 en (X Y Z), aux axes du modèle."
  (voxelite::gizmo-place (voxelite::make-gizmo) nil x y z 10f0))

(defun down-ray (x z)
  "Un rayon qui descend à la verticale sur (X, Z)."
  (list (float x 1f0) 50f0 (float z 1f0) 0f0 -1f0 0f0))

(test handles-are-hit
  (let ((gizmo (placed-gizmo)))
    (is (= 1 (apply #'voxelite::gizmo-hit gizmo (down-ray 10 0))) "L'anneau de Y, vu d'en haut.")
    (is (= 1 (apply #'voxelite::gizmo-hit gizmo (down-ray 0 -9.5))))
    (is (= 3 (apply #'voxelite::gizmo-hit gizmo (down-ray 14 0))) "La flèche de X.")
    (is (= 5 (apply #'voxelite::gizmo-hit gizmo (down-ray 0 16))) "La flèche de Z.")
    (is (null (apply #'voxelite::gizmo-hit gizmo (down-ray 5 0))) "Dans l'anneau : rien.")
    (is (null (apply #'voxelite::gizmo-hit gizmo (down-ray 30 0))))
    ;; De face (le long de -Z), l'anneau de Z.
    (is (= 2 (voxelite::gizmo-hit gizmo 0f0 10f0 50f0 0f0 0f0 -1f0)))))

(test handles-build-without-allocating
  (let ((gizmo (placed-gizmo))
        (builder (make-mesh-builder voxelite::+gizmo-quads+)))
    (voxelite::build-gizmo-handles builder gizmo nil)
    (is (= (* 4 voxelite::+gizmo-quads+) (builder-vertex-count builder)))
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 100)
        (voxelite::build-gizmo-handles builder gizmo 1)
        (apply #'voxelite::gizmo-hit gizmo (down-ray 10 0)))
      (is (< (- (sb-ext:get-bytes-consed) before) 65536)))))

(test drag-a-ring-at-rest
  (let* ((doc (small-doc))
         (gizmo (placed-gizmo))
         (entries (length (voxelite::history-undo (voxelite::doc-history doc)))))
    (let ((drag (apply #'voxelite::begin-gizmo-drag doc gizmo 1 (down-ray 10 0))))
      ;; De +X à +Z autour de Y : -90°.
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (down-ray 0 10))
      (is (= -90f0 (voxelite::drag-amount drag)))
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (down-ray 7 8))
      (is (= -45f0 (voxelite::drag-amount drag)) "Crans de 15° : 48,8° → 45°.")
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (append (down-ray 0 10) '(:free t)))
      (voxelite::end-gizmo-drag doc drag))
    (is (points-near-p (list 0 (- (sqrt 0.5)) 0 (sqrt 0.5))
                       (coerce (voxel-part-rotation (voxelite::doc-part doc)) 'list)))
    (is (= (1+ entries) (length (voxelite::history-undo (voxelite::doc-history doc)))) "Une entrée.")
    (voxelite::doc-undo doc)
    (is (points-near-p '(0 0 0 1) (coerce (voxel-part-rotation (voxelite::doc-part doc)) 'list)))))

(test drag-an-arrow-snaps-and-cancels
  (let* ((doc (small-doc))
         (gizmo (placed-gizmo))
         (x0 (voxel-part-offset-x (voxelite::doc-part doc))))
    (let ((drag (apply #'voxelite::begin-gizmo-drag doc gizmo 3 (down-ray 14 0))))
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (down-ray 16.4 0))
      (is (= (+ x0 2) (voxel-part-offset-x (voxelite::doc-part doc))) "Un voxel par cran.")
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (append (down-ray 16.4 0) '(:free t)))
      (is (< (abs (- (+ x0 2.4) (voxel-part-offset-x (voxelite::doc-part doc)))) 1e-4))
      (voxelite::end-gizmo-drag doc drag :cancel t))
    (is (= x0 (voxel-part-offset-x (voxelite::doc-part doc))) "Échap : rien n'a bougé.")
    (is (null (voxelite::history-undo (voxelite::doc-history doc))) "Et pas d'entrée.")))

(test drag-a-ring-sets-a-key
  (let* ((doc (arm-doc))
         (gizmo (placed-gizmo)))
    (voxelite::doc-add-clip doc)
    (voxelite::doc-set-frame doc 6)
    (voxelite::doc-set-interpolation doc 1 6 :step)
    (let ((drag (apply #'voxelite::begin-gizmo-drag doc gizmo 1 (down-ray 10 0))))
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (down-ray 0 10))
      (apply #'voxelite::update-gizmo-drag doc drag gizmo (down-ray 0 -10))
      (voxelite::end-gizmo-drag doc drag))
    (is (equal '(6) (clip-keys doc "bras")))
    (let ((key (voxelite::key-at-frame doc 1 6)))
      (is (eq :step (voxel-key-interpolation key)) "Le mode de la clé est gardé.")
      ;; +X vers -Z autour de Y : +90°.
      (is (points-near-p (list 0 (sqrt 0.5) 0 (sqrt 0.5)) (coerce (voxel-key-rotation key) 'list))))
    (voxelite::doc-undo doc)
    (is (points-near-p '(0 0 0 1) (coerce (voxel-key-rotation (voxelite::key-at-frame doc 1 6)) 'list)))))
