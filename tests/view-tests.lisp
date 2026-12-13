(in-package #:voxelite/tests)

(def-suite view :in :voxelite :description "Vue de l'éditeur : orbite, déplacement, zoom, vol libre.")
(in-suite view)

(defun near-p (a b &optional (epsilon 1f-3))
  (< (abs (- a b)) epsilon))

(defun camera-distance-to-target (view)
  (let ((camera (voxelite::view-camera view)))
    (vec3-length (- (camera-x camera) (view-target-x view))
                 (- (camera-y camera) (view-target-y view))
                 (- (camera-z camera) (view-target-z view)))))

(test orbit-keeps-distance
  (let ((view (make-view :target-x 1f0 :target-y 2f0 :target-z 3f0 :distance 10f0)))
    (is (near-p 10f0 (camera-distance-to-target view)))
    (view-orbit view 150 -40)
    (is (near-p 10f0 (camera-distance-to-target view)))
    (is (= 1f0 (view-target-x view)))))

(test zoom-is-clamped
  (let ((view (make-view :distance 10f0)))
    (view-zoom view 1)
    (is (< (view-distance view) 10f0))
    (view-zoom view 1000)
    (is (= voxelite::*min-distance* (view-distance view)))
    (view-zoom view -10000)
    (is (= voxelite::*max-distance* (view-distance view)))
    (is (near-p (view-distance view) (camera-distance-to-target view) 0.1f0))))

(test pan-moves-target-across-the-screen
  "Glisser vers la droite déplace la cible vers la gauche de l'écran ; la
direction du regard ne change pas."
  (let* ((view (make-view :distance 10f0))
         (camera (voxelite::view-camera view))
         (yaw (camera-yaw camera)))
    (view-pan view 100 0)
    (multiple-value-bind (rx rz) (camera-right camera)
      (is (< (vec3-dot (view-target-x view) (view-target-y view) (view-target-z view)
                       rx 0f0 rz)
             0f0)))
    (is (= yaw (camera-yaw camera)))
    (is (near-p 10f0 (camera-distance-to-target view)))))

(test fly-and-back-does-not-jump
  (let* ((view (make-view :target-x 4f0 :distance 12f0))
         (camera (voxelite::view-camera view)))
    (is (eq :fly (view-toggle-fly view)))
    (view-fly view 1f0 0f0 0f0 0.5f0 10f0)  ; 5 voxels vers l'avant
    (let ((x (camera-x camera)) (y (camera-y camera)) (z (camera-z camera)))
      (is (eq :orbit (view-toggle-fly view)))
      ;; La caméra reste où elle est ; la cible revient sur l'axe, à sa hauteur.
      (is (near-p x (camera-x camera)))
      (is (near-p y (camera-y camera)))
      (is (near-p z (camera-z camera)))
      (is (= 0f0 (view-target-x view)))
      (is (= 0f0 (view-target-z view)))
      (is (near-p y (view-target-y view)))
      (is (near-p (vec3-length x 0f0 z) (camera-distance-to-target view))))))

(test frame-shows-the-box
  (let ((view (make-view)))
    (view-toggle-fly view)
    (view-pan view 300 0)
    (view-raise view 2f0)
    (view-frame view 0f0 0f0 0f0 8f0 4f0 8f0)
    (is (eq :orbit (view-mode view)))
    (is (= 0f0 (view-target-x view)) "Retour sur l'axe de l'origine…")
    (is (= 0f0 (view-target-z view)))
    (is (near-p 2f0 (view-target-y view)) "… à la même hauteur.")
    (is (> (view-distance view) 12f0))))

(test raise-moves-the-camera-with-the-target
  (let* ((view (make-view :distance 10f0))
         (camera (voxelite::view-camera view))
         (y (camera-y camera)))
    (view-raise view 3f0)
    (is (= 3f0 (view-target-y view)))
    (is (near-p (+ y 3f0) (camera-y camera)))
    (is (near-p 10f0 (camera-distance-to-target view)))))
