(in-package #:voxelite)

;;; Scène de l'éditeur : la vue en orbite ou en vol libre, une grille au sol et
;;; le modèle voxel (VOXEL-MODEL de game-kit ; pour l'instant celui de
;;; MAKE-DEMO-MODEL), dessinés par le shader propre de game-kit en pleine
;;; résolution. Les chunks sales du modèle sont remaillés avant chaque dessin.
;;;
;;; Commandes : clic droit glissé : tourner ; clic du milieu ou Maj + clic
;;; droit glissé : déplacer la vue ; molette : zoom ; F : cadrer ; Tab : vol
;;; libre (souris pour regarder, ZQSD/WASD, E monter, A/Q descendre, Maj vite),
;;; Tab ou Échap pour revenir.
;;;
;;; Après un changement du code des maillages : (reload-meshes (current-scene *state*)) ;
;;; après un changement de MAKE-DEMO-MODEL : (reset-demo (current-scene *state*)).

(defparameter *background* '(38 40 46) "Fond de la vue 3D (0 à 255).")
(defparameter *light-direction* '(0.45f0 1f0 0.3f0) "Vers la lumière.")
(defparameter *light* 0.7f0)
(defparameter *ambient* 0.38f0)
(defparameter *grid-half-size* 32 "La grille au sol va de -N à N voxels.")

(defclass editor-scene (scene)
  ((view :initform (make-view :target-y 6f0 :distance 40f0) :accessor scene-view)
   (target :initform (make-instance 'render-target) :reader scene-target)
   (grid-mesh :initform nil :accessor scene-grid-mesh)
   (model :initform (make-demo-model) :accessor scene-model)
   (renderer :initform (make-voxel-renderer) :reader scene-renderer)
   (pose :initform (make-voxel-pose) :reader scene-pose)
   (dragging :initform nil :accessor scene-dragging
             :documentation "NIL, :ORBIT ou :PAN pendant un glisser.")))

;;; Maillages

(defun build-grid-mesh ()
  "Lignes de la grille au sol (Y = 0), en quads fins tournés vers le haut : une
ligne sur 8 plus claire, l'axe X en rouge, l'axe Z en bleu."
  (let* ((n *grid-half-size*)
         (builder (make-mesh-builder (* 2 (1+ (* 2 n)))))
         (y -0.002f0)
         (half 0.025f0)
         (extent (float n 1f0)))
    (loop for i from (- n) to n
          for c = (float i 1f0)
          do (multiple-value-bind (xr xg xb zr zg zb)
                 (cond ((zerop i) (values 0.85 0.3 0.3 0.3 0.45 0.9))
                       ((zerop (mod i 8)) (values 0.4 0.42 0.46 0.4 0.42 0.46))
                       (t (values 0.26 0.27 0.3 0.26 0.27 0.3)))
               ;; Ligne parallèle à X, en Z = C (l'axe X quand C = 0).
               (builder-quad builder (- extent) y (+ c half) extent y (+ c half)
                             extent y (- c half) (- extent) y (- c half)
                             0f0 0f0 1f0 1f0 (float xr 1f0) (float xg 1f0) (float xb 1f0))
               ;; Ligne parallèle à Z, en X = C (l'axe Z quand C = 0).
               (builder-quad builder (- c half) y extent (+ c half) y extent
                             (+ c half) y (- extent) (- c half) y (- extent)
                             0f0 0f0 1f0 1f0 (float zr 1f0) (float zg 1f0) (float zb 1f0))))
    (load-mesh builder)))

(defun ensure-meshes (scene)
  "Charge la grille au premier dessin (thread principal, contexte GL) et refait
les chunks sales du modèle."
  (unless (scene-grid-mesh scene)
    (setf (scene-grid-mesh scene) (build-grid-mesh)))
  (voxel-renderer-sync (scene-renderer scene) (scene-model scene))
  (voxel-pose-rest! (scene-pose scene) (scene-model scene)))

(defun unload-meshes (scene)
  (when (scene-grid-mesh scene)
    (unload-mesh (scene-grid-mesh scene))
    (setf (scene-grid-mesh scene) nil))
  (unload-voxel-renderer (scene-renderer scene)))

(defun reload-meshes (scene)
  "Refait tous les maillages, après un changement de leur code."
  (unload-meshes scene)
  (ensure-meshes scene)
  scene)

(defun reset-demo (scene)
  "Remplace le modèle par un modèle de démonstration neuf."
  (setf (scene-model scene) (make-demo-model))
  scene)

(defun frame-model (scene)
  (voxel-pose-rest! (scene-pose scene) (scene-model scene))
  (multiple-value-call #'view-frame (scene-view scene)
    (voxel-model-bounds (scene-model scene) (scene-pose scene))))

;;; Saisie

(defun axis (positive negative)
  "1, -1 ou 0 selon les touches POSITIVE et NEGATIVE (listes de touches)."
  (flet ((down (keys) (some #'key-down-p keys)))
    (- (if (down positive) 1f0 0f0) (if (down negative) 1f0 0f0))))

(defun shift-down-p ()
  (or (key-down-p :key-left-shift) (key-down-p :key-right-shift)))

(defun enter-fly (scene)
  (setf (scene-dragging scene) nil)
  (view-toggle-fly (scene-view scene))
  (capture-mouse))

(defun leave-fly (scene)
  (view-toggle-fly (scene-view scene))
  (release-mouse)
  (setf (scene-dragging scene) nil))

(defun update-orbit (scene)
  (let ((view (scene-view scene)))
    ;; Début et fin d'un glisser : la souris est capturée pendant le glisser,
    ;; pour tourner sans buter sur les bords de l'écran.
    (cond ((mouse-button-pressed-p :mouse-button-middle)
           (setf (scene-dragging scene) :pan)
           (capture-mouse))
          ((mouse-button-pressed-p :mouse-button-right)
           (setf (scene-dragging scene) (if (shift-down-p) :pan :orbit))
           (capture-mouse)))
    (when (and (scene-dragging scene)
               (not (mouse-button-down-p :mouse-button-right))
               (not (mouse-button-down-p :mouse-button-middle)))
      (setf (scene-dragging scene) nil)
      (release-mouse))
    (let ((dx (mouse-delta-x)) (dy (mouse-delta-y)))
      (case (scene-dragging scene)
        (:orbit (view-orbit view dx dy))
        (:pan (view-pan view dx dy))))
    (let ((wheel (mouse-wheel-move)))
      (unless (zerop wheel) (view-zoom view wheel)))
    (when (key-pressed-p :key-f)
      (frame-model scene))
    (when (key-pressed-p :key-tab)
      (enter-fly scene))))

(defun update-fly (scene dt)
  (let ((view (scene-view scene)))
    (view-orbit view (mouse-delta-x) (mouse-delta-y))
    ;; Touches physiques (disposition QWERTY) : WASD en QWERTY, ZQSD en AZERTY.
    (view-fly view
              (axis '(:key-w :key-up) '(:key-s :key-down))
              (axis '(:key-d :key-right) '(:key-a :key-left))
              (axis '(:key-e :key-space) '(:key-q :key-left-control))
              (float dt 1f0)
              (if (shift-down-p) (* 4f0 *fly-speed*) *fly-speed*))
    (when (or (key-pressed-p :key-tab) (key-pressed-p :key-escape))
      (leave-fly scene))))

(defmethod scene-update ((scene editor-scene) dt)
  (if (eq (view-mode (scene-view scene)) :fly)
      (update-fly scene dt)
      (update-orbit scene)))

;;; Dessin

(defmethod scene-draw ((scene editor-scene))
  (ensure-meshes scene)
  (let ((view (scene-view scene))
        (target (scene-target scene)))
    (multiple-value-bind (width height) (window-pixel-size)
      (ensure-render-target target width height)
      (camera-update (view-camera view) (/ (float width 1f0) (float height 1f0))))
    (destructuring-bind (r g b) *background*
      (begin-3d target r g b))
    (destructuring-bind (lx ly lz) *light-direction*
      (let ((shader (use-flat-shader (view-camera view) lx ly lz *light* *ambient*))
            (white (white-texture)))
        (draw-mesh shader (scene-grid-mesh scene) white)
        (draw-voxel-model shader (scene-renderer scene) (scene-pose scene))))
    (end-3d)
    (blit-render-target target 0 0 *window-width* *window-height*)
    (draw-hud scene)))

(defun draw-hud (scene)
  (let ((size (text-size 20))
        (fly (eq (view-mode (scene-view scene)) :fly)))
    (draw-text (if fly "Vol libre" "Orbite") 12 10 (text-size 24) :white)
    (draw-text (if fly
                   "Souris : regarder   WASD/ZQSD : avancer   E/Q : monter/descendre   Maj : vite   Tab/Échap : orbite"
                   "Clic droit : tourner   Milieu ou Maj + droit : déplacer   Molette : zoom   F : cadrer   Tab : vol libre")
               12 (- *window-height* size 10) size :lightgray)))

(defmethod scene-exit ((scene editor-scene))
  (unload-meshes scene)
  (release-render-target (scene-target scene)))

(defmethod scene-snapshot ((scene editor-scene))
  (let* ((view (scene-view scene))
         (camera (view-camera view)))
    (ht "type" "editor"
        "mode" (string-downcase (view-mode view))
        "target" (list (view-target-x view) (view-target-y view) (view-target-z view))
        "distance" (view-distance view)
        "camera" (ht "x" (camera-x camera) "y" (camera-y camera) "z" (camera-z camera)
                     "yaw" (camera-yaw camera) "pitch" (camera-pitch camera)))))
