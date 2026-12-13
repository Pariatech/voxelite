(in-package #:voxelite)

;;; La vue de l'éditeur : une caméra en orbite autour d'une cible, ou en vol
;;; libre. Sans raylib (testée sans fenêtre) : la scène lit la saisie et appelle
;;; ces fonctions.
;;;
;;; En orbite, la caméra regarde la cible depuis VIEW-DISTANCE. En vol libre,
;;; elle se déplace seule ; au retour en orbite, la cible est replacée devant
;;; elle, à la même distance, pour ne pas sauter.

(defparameter *orbit-sensitivity* 0.006f0 "Radians par pixel de souris.")
(defparameter *pan-sensitivity* 0.0015f0 "Déplacement de la cible par pixel, × la distance.")
(defparameter *zoom-step* 0.12f0 "Part de la distance gagnée ou perdue par cran de molette.")
(defparameter *min-distance* 1f0)
(defparameter *max-distance* 1000f0)
(defparameter *fly-speed* 12f0 "Vitesse du vol libre, en voxels par seconde.")

(defclass view ()
  ((camera :initform (make-instance 'camera3d :yaw -0.6f0 :pitch -0.45f0
                                              :near 0.1f0 :far 4000f0 :fov 0.9f0)
           :reader view-camera)
   (mode :initform :orbit :accessor view-mode :type (member :orbit :fly))
   (target-x :initform 0f0 :accessor view-target-x :type single-float)
   (target-y :initform 0f0 :accessor view-target-y :type single-float)
   (target-z :initform 0f0 :accessor view-target-z :type single-float)
   (distance :initform 24f0 :accessor view-distance :type single-float))
  (:documentation "Caméra de l'éditeur et sa cible."))

(defun make-view (&key (target-x 0f0) (target-y 0f0) (target-z 0f0) (distance 24f0))
  (let ((view (make-instance 'view)))
    (setf (view-target-x view) target-x (view-target-y view) target-y
          (view-target-z view) target-z (view-distance view) distance)
    (view-apply view)))

(defun view-apply (view)
  "En orbite, place la caméra devant la cible. Renvoie VIEW."
  (when (eq (view-mode view) :orbit)
    (camera-orbit (view-camera view) (view-target-x view) (view-target-y view)
                  (view-target-z view) (view-distance view)))
  view)

(defun view-orbit (view dx dy)
  "Tourne la vue d'un déplacement de souris DX DY (pixels) : autour de la cible
en orbite, sur place en vol libre."
  (camera-look (view-camera view) dx dy *orbit-sensitivity*)
  (view-apply view))

(defun view-pan (view dx dy)
  "Fait glisser la cible dans le plan de l'écran, pour un déplacement de souris
DX DY (pixels) : le modèle suit la souris."
  (let ((camera (view-camera view))
        (k (* *pan-sensitivity* (view-distance view))))
    (multiple-value-bind (rx rz) (camera-right camera)
      (multiple-value-bind (ux uy uz) (camera-up camera)
        (decf (view-target-x view) (* k (- (* dx rx) (* dy ux))))
        (decf (view-target-y view) (* k (- (* dy uy))))
        (decf (view-target-z view) (* k (- (* dx rz) (* dy uz)))))))
  (view-apply view))

(defun view-zoom (view steps)
  "Rapproche (STEPS > 0) ou éloigne la caméra de la cible, par crans de molette."
  (setf (view-distance view)
        (max *min-distance*
             (min *max-distance*
                  (* (view-distance view) (expt (- 1f0 *zoom-step*) steps)))))
  (view-apply view))

(defun view-toggle-fly (view)
  "Passe de l'orbite au vol libre et inversement. Renvoie le nouveau mode."
  (if (eq (view-mode view) :orbit)
      (setf (view-mode view) :fly)
      (let ((camera (view-camera view)))
        (multiple-value-bind (fx fy fz) (yaw-pitch-forward (camera-yaw camera) (camera-pitch camera))
          (let ((d (view-distance view)))
            (setf (view-target-x view) (+ (camera-x camera) (* d fx))
                  (view-target-y view) (+ (camera-y camera) (* d fy))
                  (view-target-z view) (+ (camera-z camera) (* d fz))
                  (view-mode view) :orbit)))
        (view-apply view)
        :orbit)))

(defun view-fly (view forward strafe rise dt &optional (speed *fly-speed*))
  "Vol libre : avance de FORWARD (selon le regard, tangage compris), STRAFE vers
la droite et RISE vers le haut (-1 à 1 chacun) pendant DT secondes."
  (let ((camera (view-camera view))
        (step (* speed dt)))
    (multiple-value-bind (fx fy fz) (yaw-pitch-forward (camera-yaw camera) (camera-pitch camera))
      (multiple-value-bind (rx rz) (camera-right camera)
        (incf (camera-x camera) (* step (+ (* forward fx) (* strafe rx))))
        (incf (camera-y camera) (* step (+ (* forward fy) rise)))
        (incf (camera-z camera) (* step (+ (* forward fz) (* strafe rz)))))))
  view)

(defun view-frame (view min-x min-y min-z max-x max-y max-z)
  "Cadre la boîte : la cible au centre, à une distance qui la montre entière.
Repasse en orbite."
  (setf (view-mode view) :orbit
        (view-target-x view) (* 0.5f0 (+ min-x max-x))
        (view-target-y view) (* 0.5f0 (+ min-y max-y))
        (view-target-z view) (* 0.5f0 (+ min-z max-z)))
  (let ((radius (* 0.5f0 (vec3-length (- max-x min-x) (- max-y min-y) (- max-z min-z))))
        (fov (camera-fov (view-camera view))))
    (setf (view-distance view)
          (max *min-distance* (min *max-distance* (/ (* 1.1f0 radius) (sin (* 0.5f0 fov)))))))
  (view-apply view))
