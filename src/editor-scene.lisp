(in-package #:voxelite)

;;; Scène de l'éditeur : la vue (orbite ou vol libre), la grille au sol, le
;;; modèle du document (DOCUMENT : modèle, fichier, outil, couleur,
;;; historique), le curseur 3D et le panneau de droite. Rendu en pleine
;;; résolution par le shader propre de game-kit ; les chunks sales du modèle
;;; sont remaillés avant chaque dessin.
;;;
;;; Vue : clic droit glissé : tourner autour de l'axe vertical de l'origine ;
;;; Espace / Maj + Espace : monter / descendre ; clic du milieu ou Maj + clic
;;; droit glissé : déplacer ; molette : zoom ; F : cadrer (retour sur l'axe) ; Tab : vol libre (souris
;;; pour regarder, WASD/ZQSD, E monter, Q/A descendre, Maj vite), Tab ou Échap
;;; pour revenir.
;;; Édition : clic gauche (glisser : un trait) avec l'outil actif ; B poser,
;;; E effacer, P peindre ; 1 à 5 : voxel, ligne, boîte, sphère, remplissage ;
;;; - et = (ou pavé - +) : taille du pinceau Voxel ; H : formes creuses ; X, Y, Z : symétrie ; molette pendant une forme :
;;; épaisseur ; 6 : sélection (glisser une boîte) ; Ctrl/Cmd + A (ou + Q) :
;;; tout, + C copier, + X couper, + V coller (sous la souris), + D ou Échap :
;;; désélectionner ; flèches : déplacer (selon la vue ; Page haut/bas : Y ;
;;; Maj : × 8) ; R : tourner autour de Y (Maj : l'autre sens) ; Suppr ou
;;; Retour arrière : effacer ; Entrée : poser la sélection flottante ;
;;; Alt + clic ou I : pipette ; [ et ] : couleur
;;; précédente, suivante ; Ctrl/Cmd + Z : annuler ; Ctrl/Cmd + Maj + Z ou
;;; Ctrl/Cmd + Y : rétablir ; Ctrl/Cmd + S : enregistrer ; Ctrl/Cmd + N : nouveau
;;; modèle (+ Maj : abandonner les modifications) ; Ctrl/Cmd + E : exporter
;;; en OBJ et glTF dans exports/. Les touches sont
;;; physiques (disposition QWERTY) : Ctrl + W, à la place du Z en AZERTY,
;;; annule aussi.
;;;
;;; Après un changement du code des maillages : (reload-meshes (current-scene *state*)) ;
;;; après un changement de MAKE-DEMO-MODEL : (reset-demo (current-scene *state*)).

(defparameter *background* '(38 40 46) "Fond de la vue 3D (0 à 255).")
(defparameter *light-direction* '(0.45f0 1f0 0.3f0) "Vers la lumière.")
(defparameter *light* 0.7f0)
(defparameter *ambient* 0.38f0)
(defparameter *grid-half-size* 32 "La grille au sol va de -N à N voxels.")
(defparameter *message-seconds* 4f0 "Durée d'affichage d'un message.")

(defclass editor-scene (scene)
  ((view :initform (make-view :distance 40f0) :accessor scene-view)
   (target :initform (make-instance 'render-target) :reader scene-target)
   (grid-mesh :initform nil :accessor scene-grid-mesh)
   (document :initform (make-document :model (make-demo-model)) :accessor scene-document)
   (renderer :initform (make-voxel-renderer) :reader scene-renderer)
   (pose :initform (make-voxel-pose) :reader scene-pose)
   (pick :initform (make-pick) :reader scene-pick)
   (stroke :initform nil :accessor scene-stroke)
   (cursor-builder :initform (make-mesh-builder 72) :reader scene-cursor-builder)
   (cursor-mesh :initform nil :accessor scene-cursor-mesh)
   (outline-mesh :initform nil :accessor scene-outline-mesh)
   (selection-mesh :initform nil :accessor scene-selection-mesh)
   (gizmo-mesh :initform nil :accessor scene-gizmo-mesh)
   (symmetry-meshes :initform (vector nil nil nil) :reader scene-symmetry-meshes
                    :documentation "Un maillage dynamique par plan de symétrie.")
   (buffers :initform (make-instance 'panel-buffers) :reader scene-buffers)
   (message :initform nil :accessor scene-message)
   (message-time :initform 0f0 :accessor scene-message-time :type single-float)
   (dragging :initform nil :accessor scene-dragging
             :documentation "NIL, :ORBIT ou :PAN pendant un glisser de la vue.")))

(defun scene-model (scene) (doc-model (scene-document scene)))

(defun say (scene format-control &rest arguments)
  "Affiche un message dans le panneau pendant *MESSAGE-SECONDS*."
  (setf (scene-message scene) (apply #'format nil format-control arguments)
        (scene-message-time scene) *message-seconds*))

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
               (builder-quad builder (- extent) y (+ c half) extent y (+ c half)
                             extent y (- c half) (- extent) y (- c half)
                             0f0 0f0 1f0 1f0 (float xr 1f0) (float xg 1f0) (float xb 1f0))
               (builder-quad builder (- c half) y extent (+ c half) y extent
                             (+ c half) y (- extent) (- c half) y (- extent)
                             0f0 0f0 1f0 1f0 (float zr 1f0) (float zg 1f0) (float zb 1f0))))
    (load-mesh builder)))

(defun ensure-meshes (scene)
  "Charge la grille et le curseur au premier dessin (thread principal, contexte
GL) et refait les chunks sales du modèle."
  (unless (scene-grid-mesh scene)
    (setf (scene-grid-mesh scene) (build-grid-mesh)))
  ;; Les indices d'un maillage dynamique partent au chargement : le
  ;; constructeur doit déjà être plein (72 quads, toujours le même motif).
  (unless (and (scene-cursor-mesh scene) (scene-outline-mesh scene))
    (build-cursor (scene-cursor-builder scene) 0 0 0 1f0 1f0 1f0))
  (unless (scene-cursor-mesh scene)
    (setf (scene-cursor-mesh scene) (load-mesh (scene-cursor-builder scene) :dynamic t)))
  (unless (scene-outline-mesh scene)
    (setf (scene-outline-mesh scene) (load-mesh (scene-cursor-builder scene) :dynamic t)))
  (unless (scene-selection-mesh scene)
    (setf (scene-selection-mesh scene) (load-mesh (scene-cursor-builder scene) :dynamic t)))
  (unless (scene-gizmo-mesh scene)
    (setf (scene-gizmo-mesh scene) (load-mesh (scene-cursor-builder scene) :dynamic t)))
  (let ((meshes (scene-symmetry-meshes scene)))
    (dotimes (i 3)
      (unless (aref meshes i)
        (setf (aref meshes i) (load-mesh (scene-cursor-builder scene) :dynamic t)))))
  (voxel-renderer-sync (scene-renderer scene) (scene-model scene))
  (voxel-pose-rest! (scene-pose scene) (scene-model scene)))

(defun unload-meshes (scene)
  (when (scene-grid-mesh scene)
    (unload-mesh (scene-grid-mesh scene))
    (setf (scene-grid-mesh scene) nil))
  (when (scene-cursor-mesh scene)
    (unload-mesh (scene-cursor-mesh scene))
    (setf (scene-cursor-mesh scene) nil))
  (when (scene-outline-mesh scene)
    (unload-mesh (scene-outline-mesh scene))
    (setf (scene-outline-mesh scene) nil))
  (when (scene-selection-mesh scene)
    (unload-mesh (scene-selection-mesh scene))
    (setf (scene-selection-mesh scene) nil))
  (when (scene-gizmo-mesh scene)
    (unload-mesh (scene-gizmo-mesh scene))
    (setf (scene-gizmo-mesh scene) nil))
  (let ((meshes (scene-symmetry-meshes scene)))
    (dotimes (i 3)
      (when (aref meshes i)
        (unload-mesh (aref meshes i))
        (setf (aref meshes i) nil))))
  (unload-voxel-renderer (scene-renderer scene)))

(defun reload-meshes (scene)
  "Refait tous les maillages, après un changement de leur code."
  (unload-meshes scene)
  (ensure-meshes scene)
  scene)

(defun set-document (scene doc)
  "Remplace le document ouvert (le renderer suit les nouvelles pièces)."
  (doc-commit-floating (scene-document scene))
  (when (doc-edit (scene-document scene)) (end-edit (scene-document scene)))
  (setf (scene-stroke scene) nil
        (scene-document scene) doc)
  (frame-model scene)
  doc)

(defun reset-demo (scene)
  "Ouvre un modèle de démonstration neuf."
  (set-document scene (make-document :model (make-demo-model))))

(defun frame-model (scene)
  (voxel-pose-rest! (scene-pose scene) (scene-model scene))
  (multiple-value-call #'view-frame (scene-view scene)
    (voxel-model-bounds (scene-model scene) (scene-pose scene))))

;;; Saisie

(defun axis (positive negative)
  "1, -1 ou 0 selon les touches POSITIVE et NEGATIVE (listes de touches)."
  (flet ((down (keys) (some #'key-down-p keys)))
    (- (if (down positive) 1f0 0f0) (if (down negative) 1f0 0f0))))

(defun enter-fly (scene)
  (setf (scene-dragging scene) nil)
  (view-toggle-fly (scene-view scene))
  (capture-mouse))

(defun leave-fly (scene)
  (view-toggle-fly (scene-view scene))
  (release-mouse)
  (setf (scene-dragging scene) nil))

(defun mouse-ray (scene)
  "Rayon de la souris dans le repère du modèle : origine et direction."
  (multiple-value-bind (width height) (window-pixel-size)
    (camera-ray (view-camera (scene-view scene))
                (/ (float width 1f0) (float height 1f0))
                (/ (float (mouse-x) 1f0) (float (max 1 *window-width*) 1f0))
                (/ (float (mouse-y) 1f0) (float (max 1 *window-height*) 1f0)))))

(defun active-part-matrix (scene)
  (voxel-pose-matrix (scene-pose scene) (doc-active-part (scene-document scene))))

(defun update-pick (scene)
  "Vise sous la souris (la pièce active), sauf au-dessus du panneau."
  (let ((pick (scene-pick scene)))
    (if (or (mouse-over-panel-p) (scene-dragging scene))
        (setf (pick-kind pick) nil)
        (multiple-value-call #'pick-ray pick (doc-part (scene-document scene))
          (active-part-matrix scene) (mouse-ray scene)))))

(defun update-editing (scene)
  "Clic gauche : panneau, pipette ou trait de l'outil actif."
  (let ((doc (scene-document scene))
        (pick (scene-pick scene)))
    (cond ((scene-stroke scene)
           (if (mouse-button-down-p :mouse-button-left)
               (multiple-value-call #'continue-stroke doc (scene-stroke scene) pick
                 (active-part-matrix scene) (mouse-ray scene))
               (progn (end-stroke doc)
                      (setf (scene-stroke scene) nil))))
          ((mouse-button-pressed-p :mouse-button-left)
           (cond ((mouse-over-panel-p)
                  (handler-case (if (mouse-over-parts-panel-p)
                                    (parts-panel-click doc (mouse-x) (mouse-y))
                                    (panel-click doc (mouse-x) (mouse-y)))
                    (error (e) (say scene "~a" e))))
                 ((alt-down-p) (pick-color doc pick))
                 ((and (eq (doc-shape doc) :fill) (eq (doc-tool doc) :place) (pick-kind pick))
                  (let ((before (history-undo (doc-history doc))))
                    (begin-stroke doc pick)
                    (when (eq before (history-undo (doc-history doc)))
                      (say scene "Pas de zone fermée à remplir ici."))))
                 (t (setf (scene-stroke scene) (begin-stroke doc pick))
                    (when (and (null (scene-stroke scene)) (pick-kind pick)
                               (eq (doc-tool doc) :place))
                      (say scene "Hors de la pièce ~a." (voxel-part-name (doc-part doc))))))))))

(defun update-shortcuts (scene)
  (let ((doc (scene-document scene)))
    (if (command-down-p)
        (cond ((or (and (or (key-pressed-p :key-z :repeat t) (key-pressed-p :key-w :repeat t))
                        (shift-down-p))
                   (key-pressed-p :key-y :repeat t))
               (unless (scene-stroke scene)
                 (let ((label (doc-redo doc)))
                   (say scene (if label "Rétabli : ~a" "Rien à rétablir.") label))))
              ((or (key-pressed-p :key-z :repeat t) (key-pressed-p :key-w :repeat t))
               (unless (scene-stroke scene)
                 (let ((label (doc-undo doc)))
                   (say scene (if label "Annulé : ~a" "Rien à annuler.") label))))
              ((key-pressed-p :key-s)
               (handler-case (say scene "Enregistré : ~a" (file-namestring (doc-save doc)))
                 (error (e) (say scene "Échec de l'enregistrement : ~a" e))))
              ((scene-stroke scene))
              ((key-pressed-p :key-n) (new-model scene (shift-down-p)))
              ((key-pressed-p :key-e)
               (handler-case
                   (let ((files (append (doc-export (scene-document scene) :obj)
                                        (doc-export (scene-document scene) :gltf))))
                     (say scene "Exporté : ~a, ~a" (file-namestring (first files))
                          (file-namestring (car (last files)))))
                 (error (e) (say scene "Échec de l'export : ~a" e))))
              ((or (key-pressed-p :key-a) (key-pressed-p :key-q))
               (doc-select-all doc)
               (setf (doc-shape doc) :select))
              ((key-pressed-p :key-d) (doc-deselect doc))
              ((key-pressed-p :key-c)
               (let ((count (doc-copy doc)))
                 (say scene (if count "Copié : ~d voxel~:p." "Rien de sélectionné.") count)))
              ((key-pressed-p :key-x)
               (let ((count (doc-cut doc)))
                 (say scene (if count "Coupé : ~d voxel~:p." "Rien de sélectionné.") count)))
              ((key-pressed-p :key-v) (paste-here scene)))
        (progn
          (when (key-pressed-p :key-b) (setf (doc-tool doc) :place))
          (when (key-pressed-p :key-e) (setf (doc-tool doc) :erase))
          (when (key-pressed-p :key-p) (setf (doc-tool doc) :paint))
          (unless (scene-stroke scene)
            (update-selection-keys scene)
            (when (key-pressed-p :key-six) (setf (doc-shape doc) :select))
            (when (or (key-pressed-p :key-equal :repeat t) (key-pressed-p :key-kp-add :repeat t))
              (setf (doc-brush doc) (min *max-brush* (1+ (doc-brush doc)))))
            (when (or (key-pressed-p :key-minus :repeat t) (key-pressed-p :key-kp-subtract :repeat t))
              (setf (doc-brush doc) (max 1 (1- (doc-brush doc)))))
            (when (key-pressed-p :key-one) (setf (doc-shape doc) :voxel))
            (when (key-pressed-p :key-two) (setf (doc-shape doc) :line))
            (when (key-pressed-p :key-three) (setf (doc-shape doc) :box))
            (when (key-pressed-p :key-four) (setf (doc-shape doc) :sphere))
            (when (key-pressed-p :key-five) (setf (doc-shape doc) :fill))
            (when (key-pressed-p :key-h) (setf (doc-hollow-p doc) (not (doc-hollow-p doc))))
            (when (key-pressed-p :key-x) (doc-toggle-symmetry doc 0))
            (when (key-pressed-p :key-y) (doc-toggle-symmetry doc 1))
            (when (key-pressed-p :key-z) (doc-toggle-symmetry doc 2)))
          (when (key-pressed-p :key-i) (pick-color doc (scene-pick scene)))
          (when (key-pressed-p :key-left-bracket :repeat t)
            (setf (doc-color doc) (1+ (mod (- (doc-color doc) 2) 255))))
          (when (key-pressed-p :key-right-bracket :repeat t)
            (setf (doc-color doc) (1+ (mod (doc-color doc) 255))))))))

(defun new-model (scene force)
  "Ctrl + N : nouveau modèle d'une pièce de *DEFAULT-PART-SIZE* ; refuse
d'abandonner des modifications sauf si FORCE (Ctrl + Maj + N)."
  (let ((doc (scene-document scene)))
    (if (and (doc-modified-p doc) (not force))
        (say scene "Modifications non enregistrées : Ctrl+S, ou Ctrl+Maj+N pour les abandonner.")
        (progn (set-document scene (make-document))
               (say scene "Nouveau modèle : ~{~d~^×~}." *default-part-size*)))))

(defun paste-here (scene)
  "Colle sous la souris (la case visée), sinon au coin de la sélection, sinon
à l'origine de la pièce."
  (let* ((doc (scene-document scene))
         (pick (scene-pick scene))
         (box (doc-selection doc)))
    (multiple-value-bind (x y z)
        (cond ((pick-kind pick) (start-cell :place :voxel pick))
              (box (values (first box) (second box) (third box)))
              (t (values 0 0 0)))
      (if (doc-paste doc x y z)
          (setf (doc-shape doc) :select)
          (say scene "Presse-papiers vide.")))))

(defun view-axes (view)
  "Axes de la pièce les plus proches de l'avant et de la droite de la vue, sur
le sol : valeurs FX FZ RX RZ (chacun -1, 0 ou 1)."
  (multiple-value-bind (fx fy fz) (yaw-pitch-forward (camera-yaw (view-camera view)) 0f0)
    (declare (ignore fy))
    (if (> (abs fx) (abs fz))
        (let ((s (if (plusp fx) 1 -1))) (values s 0 0 s))
        (let ((s (if (plusp fz) 1 -1))) (values 0 s (- s) 0)))))

(defun update-part-keys (scene)
  "Alt + flèches (selon la vue), Alt + Page haut/bas : déplacer la pièce active
(Maj : × 8)."
  (let ((doc (scene-document scene))
        (step (if (shift-down-p) 8 1)))
    (multiple-value-bind (fx fz rx rz) (view-axes (scene-view scene))
      (flet ((move (dx dy dz)
               (doc-move-part doc (doc-active-part doc) (* step dx) (* step dy) (* step dz))))
        (when (key-pressed-p :key-up :repeat t) (move fx 0 fz))
        (when (key-pressed-p :key-down :repeat t) (move (- fx) 0 (- fz)))
        (when (key-pressed-p :key-right :repeat t) (move rx 0 rz))
        (when (key-pressed-p :key-left :repeat t) (move (- rx) 0 (- rz)))
        (when (key-pressed-p :key-page-up :repeat t) (move 0 1 0))
        (when (key-pressed-p :key-page-down :repeat t) (move 0 -1 0))))))

(defun update-selection-keys (scene)
  "Flèches, Page haut/bas, R, Suppr, Entrée, Échap, pour la sélection ; avec
Alt, les flèches déplacent la pièce."
  (let ((doc (scene-document scene)))
    (when (alt-down-p)
      (update-part-keys scene)
      (return-from update-selection-keys))
    (when (doc-selection doc)
      (let ((step (if (shift-down-p) 8 1)))
        (multiple-value-bind (fx fz rx rz) (view-axes (scene-view scene))
          (flet ((move (dx dy dz) (doc-move-selection doc (* step dx) (* step dy) (* step dz))))
            (when (key-pressed-p :key-up :repeat t) (move fx 0 fz))
            (when (key-pressed-p :key-down :repeat t) (move (- fx) 0 (- fz)))
            (when (key-pressed-p :key-right :repeat t) (move rx 0 rz))
            (when (key-pressed-p :key-left :repeat t) (move (- rx) 0 (- rz)))
            (when (key-pressed-p :key-page-up :repeat t) (move 0 1 0))
            (when (key-pressed-p :key-page-down :repeat t) (move 0 -1 0)))))
      (when (key-pressed-p :key-r) (doc-rotate-selection doc 1 (if (shift-down-p) -1 1)))
      (when (or (key-pressed-p :key-delete) (key-pressed-p :key-backspace))
        (doc-delete-selection doc))
      (when (or (key-pressed-p :key-enter) (key-pressed-p :key-kp-enter))
        (doc-commit-floating doc))
      (when (key-pressed-p :key-escape) (doc-deselect doc)))))

(defun update-orbit (scene dt)
  (let ((view (scene-view scene)))
    ;; Début et fin d'un glisser de la vue : la souris est capturée pendant le
    ;; glisser, pour tourner sans buter sur les bords de l'écran.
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
      (cond ((zerop wheel))
            ;; Pendant une forme, la molette donne l'épaisseur.
            ((and (scene-stroke scene) (not (eq (stroke-shape (scene-stroke scene)) :voxel)))
             (stroke-thicken (scene-document scene) (scene-stroke scene) (if (plusp wheel) 1 -1)))
            ((not (mouse-over-panel-p)) (view-zoom view wheel))))
    (voxel-pose-rest! (scene-pose scene) (scene-model scene))
    (update-pick scene)
    (update-editing scene)
    (update-shortcuts scene)
    ;; Espace : monter la cible ; Maj + Espace : la descendre.
    (when (key-down-p :key-space)
      (view-raise view (* (if (shift-down-p) -1f0 1f0) *raise-speed* (view-distance view)
                          (float dt 1f0))))
    (when (and (key-pressed-p :key-f) (not (command-down-p)))
      (frame-model scene))
    (when (and (key-pressed-p :key-tab) (not (scene-stroke scene)))
      (setf (pick-kind (scene-pick scene)) nil)
      (enter-fly scene))))

(defun update-fly (scene dt)
  (let ((view (scene-view scene)))
    (view-orbit view (mouse-delta-x) (mouse-delta-y))
    (view-fly view
              (axis '(:key-w :key-up) '(:key-s :key-down))
              (axis '(:key-d :key-right) '(:key-a :key-left))
              (axis '(:key-e :key-space) '(:key-q :key-left-control))
              (float dt 1f0)
              (if (shift-down-p) (* 4f0 *fly-speed*) *fly-speed*))
    (when (or (key-pressed-p :key-tab) (key-pressed-p :key-escape))
      (leave-fly scene))))

(defmethod scene-update ((scene editor-scene) dt)
  (when (plusp (scene-message-time scene))
    (when (<= (decf (scene-message-time scene) (float dt 1f0)) 0f0)
      (setf (scene-message scene) nil)))
  (if (eq (view-mode (scene-view scene)) :fly)
      (update-fly scene dt)
      (update-orbit scene dt)))

;;; Dessin

(defun cursor-color (doc)
  (if (eq (doc-shape doc) :select)
      (values 1f0 0.85f0 0.2f0)
      (tool-cursor-color doc)))

(defun tool-cursor-color (doc)
  (ecase (doc-tool doc)
    (:place (values 1f0 1f0 1f0))
    (:erase (values 1f0 0.3f0 0.25f0))
    (:paint (palette-rgb (aref (voxel-model-palette (doc-model doc)) (doc-color doc))))))

(defun draw-cursor (scene shader)
  (let ((pick (scene-pick scene))
        (doc (scene-document scene)))
    (when (and (pick-kind pick) (not (scene-dragging scene))
               (or (eq (doc-tool doc) :place) (eq (doc-shape doc) :select) (eq (pick-kind pick) :voxel)))
      (multiple-value-bind (x y z) (start-cell (doc-tool doc) (doc-shape doc) pick)
       (when (voxel-part-in-bounds-p (doc-part doc) x y z)
        (multiple-value-bind (r g b) (cursor-color doc)
          (if (and (eq (doc-shape doc) :voxel) (> (doc-brush doc) 1))
              ;; Le cube du pinceau, comme APPLY-TOOL le posera.
              (let* ((axis (normal-axis (pick-nx pick) (pick-ny pick) (pick-nz pick)))
                     (normal (case axis (0 (pick-nx pick)) (1 (pick-ny pick)) (t (pick-nz pick)))))
                (multiple-value-call #'build-cursor-box (scene-cursor-builder scene)
                  (brush-box (doc-brush doc) axis (if (eq (doc-tool doc) :place) normal (- normal)) x y z)
                  r g b))
              (build-cursor (scene-cursor-builder scene) x y z r g b)))
        (update-mesh (scene-cursor-mesh scene) (scene-cursor-builder scene))
        (draw-mesh shader (scene-cursor-mesh scene) (white-texture) (active-part-matrix scene)))))))

(defun draw-outline (scene shader)
  "Contour de la pièce active : où l'on peut poser."
  (build-part-outline (scene-cursor-builder scene) (doc-part (scene-document scene)))
  (update-mesh (scene-outline-mesh scene) (scene-cursor-builder scene))
  (draw-mesh shader (scene-outline-mesh scene) (white-texture) (active-part-matrix scene)))

(defun draw-selection (scene shader)
  "La boîte sélectionnée : jaune, bleu ciel si elle flotte."
  (let* ((doc (scene-document scene))
         (box (doc-selection doc)))
    (when box
      (destructuring-bind (x0 y0 z0 x1 y1 z1) box
        (let ((grow *cursor-grow*)
              (floating (doc-floating doc)))
          (build-box-edges (scene-cursor-builder scene)
                           (- (float x0 1f0) grow) (- (float y0 1f0) grow) (- (float z0 1f0) grow)
                           (+ (float x1 1f0) 1f0 grow) (+ (float y1 1f0) 1f0 grow)
                           (+ (float z1 1f0) 1f0 grow)
                           *outline-thickness*
                           (if floating 0.4f0 1f0) (if floating 0.8f0 0.85f0) (if floating 1f0 0.2f0))))
      (update-mesh (scene-selection-mesh scene) (scene-cursor-builder scene))
      (draw-mesh shader (scene-selection-mesh scene) (white-texture) (active-part-matrix scene)))))

(defun draw-gizmo (scene shader)
  "Le repère du pivot de la pièce active, par-dessus le modèle."
  (let* ((part (doc-part (scene-document scene)))
         (length (max 2f0 (min 8f0 (* 0.3f0 (float (max (voxel-part-width part) (voxel-part-height part)
                                                         (voxel-part-depth part))
                                                    1f0))))))
    (build-gizmo (scene-cursor-builder scene) (voxel-part-pivot-x part) (voxel-part-pivot-y part)
                 (voxel-part-pivot-z part) length)
    (update-mesh (scene-gizmo-mesh scene) (scene-cursor-builder scene))
    (set-depth-test nil)
    (draw-mesh shader (scene-gizmo-mesh scene) (white-texture) (active-part-matrix scene))
    (set-depth-test t)))

(defun draw-symmetry (scene shader)
  "Les plans de symétrie actifs, au milieu de la pièce active."
  (let* ((doc (scene-document scene))
         (part (doc-part doc))
         (w (float (voxel-part-width part) 1f0))
         (h (float (voxel-part-height part) 1f0))
         (d (float (voxel-part-depth part) 1f0))
         (builder (scene-cursor-builder scene)))
    (dotimes (axis 3)
      (when (member axis (doc-symmetry doc))
        (case axis
          (0 (build-box-edges builder (* 0.5f0 w) 0f0 0f0 (* 0.5f0 w) h d *outline-thickness* 0.95f0 0.4f0 0.4f0))
          (1 (build-box-edges builder 0f0 (* 0.5f0 h) 0f0 w (* 0.5f0 h) d *outline-thickness* 0.4f0 0.95f0 0.4f0))
          (t (build-box-edges builder 0f0 0f0 (* 0.5f0 d) w h (* 0.5f0 d) *outline-thickness* 0.4f0 0.55f0 1f0)))
        (let ((mesh (aref (scene-symmetry-meshes scene) axis)))
          (update-mesh mesh builder)
          (draw-mesh shader mesh (white-texture) (active-part-matrix scene)))))))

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
      (let ((shader (use-flat-shader (view-camera view) lx ly lz *light* *ambient*)))
        (draw-mesh shader (scene-grid-mesh scene) (white-texture))
        (if (doc-isolated-p (scene-document scene))
            (draw-voxel-part shader (scene-renderer scene) (scene-pose scene)
                             (doc-active-part (scene-document scene)))
            (draw-voxel-model shader (scene-renderer scene) (scene-pose scene)))
        (draw-outline scene shader)
        (draw-symmetry scene shader)
        (draw-selection scene shader)
        (draw-gizmo scene shader)
        (draw-cursor scene shader)))
    (end-3d)
    (blit-render-target target 0 0 *window-width* *window-height*)
    (draw-hud scene)
    (draw-parts-panel scene)
    (draw-panel scene)))

(defun draw-hud (scene)
  (let ((size (text-size 20))
        (fly (eq (view-mode (scene-view scene)) :fly)))
    (draw-text (if fly "Vol libre" "Orbite") (+ *parts-panel-width* 12) 10 (text-size 24) :white)
    (draw-text (if fly
                   "Souris : regarder   WASD/ZQSD : avancer   E/Q : monter/descendre   Maj : vite   Tab/Echap : orbite"
                   "Clic : outil   Alt+clic : pipette   B E P : action   1-5 : forme   - = : pinceau   6 : selection   H : creux   X Y Z : symetrie   Droit : tourner   Espace/Maj+Espace : monter/descendre   Milieu : deplacer   Molette : zoom/epaisseur   F : cadrer   Tab : vol libre   Ctrl+Z/S/N/E")
               (+ *parts-panel-width* 12) (- *window-height* size 10) size :lightgray)))

(defmethod scene-exit ((scene editor-scene))
  (unload-meshes scene)
  (release-render-target (scene-target scene)))

(defmethod scene-snapshot ((scene editor-scene))
  (let* ((view (scene-view scene))
         (camera (view-camera view))
         (doc (scene-document scene))
         (pick (scene-pick scene)))
    (ht "type" "editor"
        "file" (or (doc-path doc) nil)
        "modified" (json-value (doc-modified-p doc))
        "tool" (string-downcase (doc-tool doc))
        "color" (doc-color doc)
        "shape" (string-downcase (doc-shape doc))
        "brush" (doc-brush doc)
        "hollow" (json-value (doc-hollow-p doc))
        "symmetry" (mapcar (lambda (a) (string (char "xyz" a))) (doc-symmetry doc))
        "active_part" (voxel-part-name (doc-part doc))
        "pick" (if (pick-kind pick)
                   (ht "kind" (string-downcase (pick-kind pick))
                       "voxel" (list (pick-x pick) (pick-y pick) (pick-z pick))
                       "normal" (list (pick-nx pick) (pick-ny pick) (pick-nz pick)))
                   nil)
        "undo" (length (history-undo (doc-history doc)))
        "redo" (length (history-redo (doc-history doc)))
        "mode" (string-downcase (view-mode view))
        "target" (list (view-target-x view) (view-target-y view) (view-target-z view))
        "distance" (view-distance view)
        "camera" (ht "x" (camera-x camera) "y" (camera-y camera) "z" (camera-z camera)
                     "yaw" (camera-yaw camera) "pitch" (camera-pitch camera)))))
