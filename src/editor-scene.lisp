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
;;; en OBJ et glTF dans exports/.
;;; Animation : T (ou le bouton Animer) : la vue montre la pose du clip actif ;
;;; clic : pièce sous la souris, ou image sur la timeline (glisser) ;
;;; flèches : tourner la pièce active à l'image courante (gauche/droite : Y,
;;; haut/bas : X, Page : Z ; Maj : 5°), Alt + flèches / Page : la déplacer ;
;;; K : poser une clé, Maj + K : la retirer ; , et . : image précédente,
;;; suivante (Maj : clé) ; I : interpolation de la clé (linéaire, douce,
;;; palier) ; Début / Fin ; Entrée : lecture. Les touches sont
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
   (document :initform (make-document :model (make-demo-model)) :accessor scene-document
             :documentation "Le document de l'onglet actif.")
   (open-dialog :initform nil :accessor scene-open-dialog
                :documentation "La fenêtre Ouvrir (FILE-DIALOG), ou NIL.")
   (title-edit :initform nil :accessor scene-title-edit
               :documentation "Le nom en cours de saisie (chaîne à pointeur de remplissage), ou NIL.")
   (tabs :initform nil :accessor %scene-tabs
         :documentation "Les onglets (TAB-SET), créés au premier usage avec le document ouvert.")
   (renderer :initform (make-voxel-renderer) :reader scene-renderer)
   (pose :initform (make-voxel-pose) :reader scene-pose)
   (pick :initform (make-pick) :reader scene-pick)
   (stroke :initform nil :accessor scene-stroke)
   (cursor-builder :initform (make-mesh-builder 72) :reader scene-cursor-builder)
   (cursor-mesh :initform nil :accessor scene-cursor-mesh)
   (outline-mesh :initform nil :accessor scene-outline-mesh)
   (selection-mesh :initform nil :accessor scene-selection-mesh)
   (gizmo-mesh :initform nil :accessor scene-gizmo-mesh)
   (gizmo :initform (make-gizmo) :reader scene-gizmo)
   (gizmo-drag :initform nil :accessor scene-gizmo-drag
               :documentation "Le glisser d'une poignée du gizmo (GIZMO-DRAG), ou NIL.")
   (handles-builder :initform (make-mesh-builder +gizmo-quads+) :reader scene-handles-builder)
   (handles-mesh :initform nil :accessor scene-handles-mesh)
   (symmetry-meshes :initform (vector nil nil nil) :reader scene-symmetry-meshes
                    :documentation "Un maillage dynamique par plan de symétrie.")
   (buffers :initform (make-instance 'panel-buffers) :reader scene-buffers)
   (message :initform nil :accessor scene-message)
   (message-time :initform 0f0 :accessor scene-message-time :type single-float)
   (scrubbing :initform nil :accessor scene-scrubbing
              :documentation "Vrai pendant un glisser sur la timeline.")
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
  (unless (scene-handles-mesh scene)
    ;; Plein au chargement (+GIZMO-QUADS+, toujours le même motif d'indices).
    (build-gizmo-handles (scene-handles-builder scene) (scene-gizmo scene) nil)
    (setf (scene-handles-mesh scene) (load-mesh (scene-handles-builder scene) :dynamic t)))
  (let ((meshes (scene-symmetry-meshes scene)))
    (dotimes (i 3)
      (unless (aref meshes i)
        (setf (aref meshes i) (load-mesh (scene-cursor-builder scene) :dynamic t)))))
  (voxel-renderer-sync (scene-renderer scene) (scene-model scene))
  (update-pose scene))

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
  (when (scene-handles-mesh scene)
    (unload-mesh (scene-handles-mesh scene))
    (setf (scene-handles-mesh scene) nil))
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

(defun scene-tabs (scene)
  (or (%scene-tabs scene)
      (setf (%scene-tabs scene) (make-tab-set (scene-document scene) (scene-view scene)))))

(defun leave-document (scene)
  "Avant de quitter le document actif : pose la sélection flottante, ferme
l'entrée ouverte, oublie le trait et les glisser en cours."
  (let ((doc (scene-document scene)))
    (doc-commit-floating doc)
    (when (doc-edit doc) (end-edit doc)))
  (when (scene-dragging scene) (release-mouse))
  (setf (scene-stroke scene) nil (scene-scrubbing scene) nil (scene-dragging scene) nil))

(defun show-current-tab (scene)
  "La scène montre l'onglet actif : son document et sa vue (le renderer suit
les pièces du modèle)."
  (let ((tab (current-tab (scene-tabs scene))))
    (setf (scene-document scene) (tab-document tab)
          (scene-view scene) (tab-view tab))
    (update-pose scene)
    tab))

(defun set-document (scene doc)
  "Remplace le document de l'onglet actif."
  (scene-tabs scene)
  (leave-document scene)
  (setf (tab-document (current-tab (scene-tabs scene))) doc)
  (show-current-tab scene)
  (frame-model scene)
  doc)

(defun open-tab (scene doc)
  "Ouvre DOC dans un nouvel onglet, qui devient l'actif."
  (scene-tabs scene)
  (leave-document scene)
  (tab-add (scene-tabs scene) doc)
  (show-current-tab scene)
  (frame-model scene)
  doc)

(defun switch-tab (scene index)
  "L'onglet INDEX devient l'actif."
  (unless (= index (tab-set-active (scene-tabs scene)))
    (leave-document scene)
    (tab-select (scene-tabs scene) index)
    (show-current-tab scene))
  (scene-document scene))

(defun close-tab (scene index &key force)
  "Ferme l'onglet INDEX (refuse un modèle modifié sans FORCE)."
  (let* ((tabs (scene-tabs scene))
         (closing (tab-at tabs index)))
    (when (eq closing (current-tab tabs))
      (leave-document scene))
    (let ((title (doc-title (tab-document closing)))
          (fresh (= 1 (tab-count tabs))))
      (tab-remove tabs index :force force)
      (show-current-tab scene)
      (when fresh (frame-model scene))
      title)))

(defun reset-demo (scene)
  "Ouvre un modèle de démonstration neuf."
  (set-document scene (make-document :model (make-demo-model))))

(defun frame-model (scene)
  (update-pose scene)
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

(defun gizmo-mode-p (doc)
  "Le gizmo à poignées : en mode Animer, ou avec l'outil Pivot."
  (or (doc-animating-p doc) (eq (doc-shape doc) :pivot)))

(defun update-gizmo (scene)
  "Place le gizmo sur le pivot de la pièce active (sauf pendant un glisser) et
note la poignée sous la souris. Sans allocation."
  (let* ((doc (scene-document scene))
         (gizmo (scene-gizmo scene)))
    (cond ((not (gizmo-mode-p doc)) (setf (gizmo-hover gizmo) nil))
          ((scene-gizmo-drag scene))
          (t
           (let* ((index (doc-active-part doc))
                  (part (doc-part doc))
                  (pose (scene-pose scene))
                  (parent (voxel-part-parent part))
                  (camera (view-camera (scene-view scene))))
             (multiple-value-bind (wx wy wz)
                 (mat4-transform-point (voxel-pose-frame pose index) (voxel-part-pivot-x part)
                                       (voxel-part-pivot-y part) (voxel-part-pivot-z part))
               (gizmo-place gizmo (if (minusp parent) nil (voxel-pose-frame pose parent)) wx wy wz
                            (* *gizmo-screen-size*
                               (max 1f0 (vec3-length (- (camera-x camera) wx) (- (camera-y camera) wy)
                                                     (- (camera-z camera) wz))))))
             (setf (gizmo-hover gizmo)
                   (if (or (mouse-over-panel-p) (scene-dragging scene) (scene-stroke scene))
                       nil
                       (multiple-value-call #'gizmo-hit gizmo (mouse-ray scene)))))))))

(defun update-gizmo-mouse (scene)
  "Glisser une poignée du gizmo. Renvoie vrai si la souris a servi au gizmo."
  (let ((doc (scene-document scene))
        (gizmo (scene-gizmo scene))
        (drag (scene-gizmo-drag scene)))
    (cond (drag
           (cond ((key-pressed-p :key-escape)
                  (end-gizmo-drag doc drag :cancel t)
                  (setf (scene-gizmo-drag scene) nil)
                  (say scene "Annulé."))
                 ((mouse-button-down-p :mouse-button-left)
                  (multiple-value-call #'update-gizmo-drag doc drag gizmo (mouse-ray scene)
                    :free (shift-down-p)))
                 (t
                  (end-gizmo-drag doc drag)
                  (setf (scene-gizmo-drag scene) nil)
                  (say scene (if (ring-handle-p (drag-handle drag)) "Tourné de ~,1f°." "Déplacé de ~,1f.")
                       (drag-amount drag))))
           t)
          ((and (gizmo-hover gizmo) (mouse-button-pressed-p :mouse-button-left) (not (alt-down-p)))
           (handler-case
               (setf (scene-gizmo-drag scene)
                     (multiple-value-call #'begin-gizmo-drag doc gizmo (gizmo-hover gizmo) (mouse-ray scene)))
             (error (e) (say scene "~a" e)))
           t))))

(defun update-pick (scene)
  "Vise sous la souris (la pièce active), sauf au-dessus du panneau."
  (let ((pick (scene-pick scene)))
    (if (or (mouse-over-panel-p) (scene-dragging scene) (doc-animating-p (scene-document scene))
            (gizmo-hover (scene-gizmo scene)) (scene-gizmo-drag scene))
        (setf (pick-kind pick) nil)
        (multiple-value-call #'pick-ray pick (doc-part (scene-document scene))
          (active-part-matrix scene) (mouse-ray scene)))))

(defun part-under-mouse (scene)
  "Index de la pièce visible sous la souris, dans la pose affichée, ou NIL."
  (let* ((doc (scene-document scene))
         (model (doc-model doc))
         (pick (scene-pick scene))
         (best nil) (best-distance 0f0))
    (multiple-value-bind (ox oy oz dx dy dz) (mouse-ray scene)
      (dotimes (i (voxel-model-part-count model))
        (let ((part (voxel-model-part model i)))
          (when (if (doc-isolated-p doc) (= i (doc-active-part doc)) (voxel-part-visible-p part))
            (multiple-value-bind (px py pz rx ry rz)
                (ray-to-part pick (voxel-pose-matrix (scene-pose scene) i) ox oy oz dx dy dz)
              (multiple-value-bind (hit distance) (voxel-part-raycast part px py pz rx ry rz *pick-distance*)
                (when (and hit (or (null best) (< distance best-distance)))
                  (setf best i best-distance distance))))))))
    best))

(defun timeline-layout ()
  "Case de la timeline, en bas de la vue : x y largeur hauteur taille-texte."
  (let* ((size (max 12 (text-size 30)))
         (hud (text-size 20))
         (height (+ size 8))
         (x (+ (parts-panel-width) 16))
         (width (- (panel-x) x 16))
         (y (- *window-height* hud 20 height)))
    (values x y width height size)))

(defun mouse-over-timeline-p ()
  (multiple-value-bind (x y width height) (timeline-layout)
    (point-in-rect-p (mouse-x) (mouse-y) (- x 6) (- y 4) (+ width 12) (+ height 8))))

(defun timeline-frame (clip mx)
  (multiple-value-bind (x y width) (timeline-layout)
    (declare (ignore y))
    (round (* (/ (float (- mx x) 1f0) (max 1 width)) (clip-frames clip)))))

(defun update-animation-mouse (scene)
  "Mode Animer : clic sur le panneau, la timeline (glisser) ou une pièce."
  (let ((doc (scene-document scene)))
    (cond ((scene-scrubbing scene)
           (if (and (mouse-button-down-p :mouse-button-left) (doc-clip doc))
               (doc-set-frame doc (timeline-frame (doc-clip doc) (mouse-x)))
               (setf (scene-scrubbing scene) nil)))
          ((mouse-button-pressed-p :mouse-button-left)
           (cond ((mouse-over-panel-p)
                  (handler-case (if (mouse-over-parts-panel-p)
                                    (parts-panel-click doc (mouse-x) (mouse-y))
                                    (panel-click doc (mouse-x) (mouse-y)))
                    (error (e) (say scene "~a" e))))
                 ((and (doc-clip doc) (mouse-over-timeline-p))
                  (setf (scene-scrubbing scene) t)
                  (doc-set-frame doc (timeline-frame (doc-clip doc) (mouse-x))))
                 (t (let ((index (part-under-mouse scene)))
                      (when index (doc-set-active-part doc index)))))))))

(defun update-editing (scene)
  "Clic gauche : panneau, pipette ou trait de l'outil actif."
  (let ((doc (scene-document scene))
        (pick (scene-pick scene)))
    (cond ((and (not (scene-stroke scene)) (update-gizmo-mouse scene)))
          ((and (doc-animating-p doc) (not (scene-stroke scene)))
           (update-animation-mouse scene))
          ((scene-stroke scene)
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
  (when (scene-gizmo-drag scene)
    (return-from update-shortcuts))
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
              ((and (key-pressed-p :key-s) (or (shift-down-p) (null (doc-path doc))))
               ;; Maj, ou modèle sans fichier : Enregistrer sous.
               (unless (scene-stroke scene) (begin-save-dialog scene)))
              ((key-pressed-p :key-s)
               (handler-case (say scene "Enregistré : ~a" (file-namestring (doc-save doc)))
                 (error (e) (say scene "Échec de l'enregistrement : ~a" e))))
              ((scene-stroke scene))
              ((key-pressed-p :key-n) (new-model scene))
              ((key-pressed-p :key-o) (begin-open-dialog scene))
              ((or (key-pressed-p :key-tab) (key-pressed-p :key-page-down) (key-pressed-p :key-page-up))
               (switch-tab scene (tab-step (scene-tabs scene)
                                           (if (or (key-pressed-p :key-page-up)
                                                   (and (key-pressed-p :key-tab) (shift-down-p)))
                                               -1 1)))
               (say scene "~a" (doc-title (scene-document scene))))
              ((key-pressed-p :key-f4)
               (close-tab-saying scene (tab-set-active (scene-tabs scene)) (shift-down-p)))
              ((and (key-pressed-p :key-e) (shift-down-p))
               ;; Planche de sprites (export/sprites.lisp, chargé après).
               (handler-case
                   (say scene "Planche : ~a" (file-namestring (first (funcall 'scene-export-sprites scene))))
                 (error (e) (say scene "Échec de la planche : ~a" e))))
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
        (if (doc-animating-p doc)
            (update-animation-keys scene)
            (update-edit-keys scene)))
    (when (and (key-pressed-p :key-t) (not (command-down-p)) (not (scene-stroke scene)))
      (doc-toggle-animate doc)
      (say scene (if (doc-animating-p doc) "Animation : T pour revenir au repos." "Pose de repos.")))))

(defun update-animation-keys (scene)
  "Mode Animer : image, lecture, clés, tourner et déplacer la pièce active."
  (let ((doc (scene-document scene)))
    (handler-case
        (let ((degrees (if (shift-down-p) 5 *key-rotation-step*)))
          (when (or (key-pressed-p :key-enter) (key-pressed-p :key-kp-enter))
            (if (doc-clip doc) (doc-toggle-play doc) (say scene "Pas de clip : K pose une clé et en crée un.")))
          (when (key-pressed-p :key-escape) (setf (doc-playing-p doc) nil))
          (when (key-pressed-p :key-comma :repeat t)
            (if (shift-down-p) (doc-jump-key doc -1) (doc-set-frame doc (1- (doc-frame doc)))))
          (when (key-pressed-p :key-period :repeat t)
            (if (shift-down-p) (doc-jump-key doc 1) (doc-set-frame doc (1+ (doc-frame doc)))))
          (when (key-pressed-p :key-home) (doc-set-frame doc 0))
          (when (and (key-pressed-p :key-end) (doc-clip doc)) (doc-set-frame doc (clip-frames (doc-clip doc))))
          (when (key-pressed-p :key-i)
            (let ((key (doc-cycle-interpolation doc)))
              (say scene "Interpolation : ~a." (case (voxel-key-interpolation key)
                                                  (:linear "linéaire") (:smooth "douce") (t "palier")))))
          (when (key-pressed-p :key-k)
            (if (shift-down-p)
                (unless (doc-delete-key doc (doc-active-part doc) (doc-frame doc))
                  (say scene "Pas de clé ici pour ~a." (voxel-part-name (doc-part doc))))
                (doc-set-key doc (doc-active-part doc) (doc-frame doc))))
          (if (alt-down-p)
              (let ((step (part-step doc)))
                (multiple-value-bind (fx fz rx rz) (view-axes (scene-view scene))
                  (flet ((move (dx dy dz) (doc-key-move doc (* step dx) (* step dy) (* step dz))))
                    (when (key-pressed-p :key-up :repeat t) (move fx 0 fz))
                    (when (key-pressed-p :key-down :repeat t) (move (- fx) 0 (- fz)))
                    (when (key-pressed-p :key-right :repeat t) (move rx 0 rz))
                    (when (key-pressed-p :key-left :repeat t) (move (- rx) 0 (- rz)))
                    (when (key-pressed-p :key-page-up :repeat t) (move 0 1 0))
                    (when (key-pressed-p :key-page-down :repeat t) (move 0 -1 0)))))
              (progn
                (when (key-pressed-p :key-left :repeat t) (doc-key-rotate doc 1 (- degrees)))
                (when (key-pressed-p :key-right :repeat t) (doc-key-rotate doc 1 degrees))
                (when (key-pressed-p :key-up :repeat t) (doc-key-rotate doc 0 (- degrees)))
                (when (key-pressed-p :key-down :repeat t) (doc-key-rotate doc 0 degrees))
                (when (key-pressed-p :key-page-up :repeat t) (doc-key-rotate doc 2 degrees))
                (when (key-pressed-p :key-page-down :repeat t) (doc-key-rotate doc 2 (- degrees))))))
      (error (e) (say scene "~a" e)))))

(defun update-edit-keys (scene)
  "Hors du mode Animer : action, forme, pinceau, symétrie, sélection, couleur."
  (let ((doc (scene-document scene)))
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
            (when (key-pressed-p :key-seven) (setf (doc-shape doc) :round))
            (when (key-pressed-p :key-h) (setf (doc-hollow-p doc) (not (doc-hollow-p doc))))
            (when (key-pressed-p :key-x) (doc-toggle-symmetry doc 0))
            (when (key-pressed-p :key-y) (doc-toggle-symmetry doc 1))
            (when (key-pressed-p :key-z) (doc-toggle-symmetry doc 2)))
          (when (key-pressed-p :key-i) (pick-color doc (scene-pick scene)))
          (when (key-pressed-p :key-left-bracket :repeat t)
            (setf (doc-color doc) (1+ (mod (- (doc-color doc) 2) 255))))
          (when (key-pressed-p :key-right-bracket :repeat t)
            (setf (doc-color doc) (1+ (mod (doc-color doc) 255)))))))

(defun new-model (scene)
  "Ctrl + N : nouveau modèle d'une pièce de *DEFAULT-PART-SIZE*, dans un nouvel onglet."
  (open-tab scene (make-document))
  (say scene "Nouveau modèle : ~{~d~^×~}." *default-part-size*))

(defun close-tab-saying (scene index force)
  (handler-case (say scene "Fermé : ~a" (close-tab scene index :force force))
    (error (e) (say scene "~a" e))))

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

(defun part-step (doc)
  "Pas d'Alt + flèches, en blocs : un voxel de la pièce active ; Maj : un bloc,
ou 8 blocs pour une pièce de finesse 1."
  (let ((r (voxel-part-resolution (doc-part doc))))
    (cond ((not (shift-down-p)) (/ 1f0 r))
          ((= r 1) 8)
          (t 1))))

(defun update-part-keys (scene)
  "Alt + flèches (selon la vue), Alt + Page haut/bas : déplacer la pièce active
d'un voxel (Maj : d'un bloc, ou de 8 si elle est à la finesse 1)."
  (let* ((doc (scene-document scene))
         (step (part-step doc)))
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
            ((and (scene-stroke scene) (not (member (stroke-shape (scene-stroke scene)) '(:voxel :round))))
             (stroke-thicken (scene-document scene) (scene-stroke scene) (if (plusp wheel) 1 -1)))
            ((not (mouse-over-panel-p)) (view-zoom view wheel))))
    (update-gizmo scene)
    (update-pick scene)
    (update-editing scene)
    (update-shortcuts scene)
    ;; Espace : monter la cible ; Maj + Espace : la descendre.
    (when (key-down-p :key-space)
      (view-raise view (* (if (shift-down-p) -1f0 1f0) *raise-speed* (view-distance view)
                          (float dt 1f0))))
    (when (and (key-pressed-p :key-f) (not (command-down-p)))
      (frame-model scene))
    (when (and (key-pressed-p :key-tab) (not (command-down-p)) (not (scene-stroke scene)))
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

(defun update-pose (scene)
  "La pose affichée : celle du clip actif à l'image courante en mode Animer,
sinon le repos. Sans allocation."
  (let ((doc (scene-document scene)))
    (voxel-pose-evaluate! (scene-pose scene) (doc-model doc) (doc-pose-clip doc) (doc-time doc))))

(defmethod scene-update ((scene editor-scene) dt)
  (when (plusp (scene-message-time scene))
    (when (<= (decf (scene-message-time scene) (float dt 1f0)) 0f0)
      (setf (scene-message scene) nil)))
  (doc-advance (scene-document scene) dt)
  (update-pose scene)
  (cond ((scene-open-dialog scene)
         (update-open-dialog scene))
        ((scene-title-edit scene)
         (update-title-edit scene))
        ((eq (view-mode (scene-view scene)) :fly)
         (update-fly scene dt))
        ((and (mouse-over-title-p) (mouse-button-pressed-p :mouse-button-left)
              (not (scene-stroke scene)) (not (scene-gizmo-drag scene)))
         (begin-title-edit scene))
        ((and (mouse-over-tab-bar-p) (not (scene-stroke scene)) (not (scene-gizmo-drag scene))
              (not (scene-dragging scene))
              (or (mouse-button-pressed-p :mouse-button-left)
                  (mouse-button-pressed-p :mouse-button-middle)))
         (tab-bar-click scene))
        (t (update-orbit scene dt))))

;;; Nom du modèle : clic sur le titre du panneau de droite, saisie, Entrée

(defun mouse-over-title-p ()
  (multiple-value-bind (x y-title) (panel-layout)
    (declare (ignore x))
    (and (>= (mouse-x) (panel-x))
         (<= y-title (mouse-y) (+ y-title (max 12 (text-size 30)) 6)))))

(defun begin-title-edit (scene)
  "Saisie du nom du modèle, depuis son nom actuel (vide s'il n'a pas de fichier)."
  (loop while (next-char))                ; les lettres tapées avant ne comptent pas
  (let* ((path (doc-path (scene-document scene)))
         (name (if path (pathname-name path) ""))
         (buffer (make-array 64 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop for char across name do (vector-push-extend char buffer))
    (setf *game-text-input* t                ; la console fermée laisse les lettres
          (scene-title-edit scene) buffer)))

(defun end-title-edit (scene)
  (setf *game-text-input* nil
        (scene-title-edit scene) nil))

(defun commit-title-edit (scene)
  "Renomme le modèle (et son fichier) au nom saisi."
  (let ((name (coerce (scene-title-edit scene) 'simple-string))
        (doc (scene-document scene)))
    (end-title-edit scene)
    (handler-case
        (let ((target (namestring (resolve-model-path (string-trim " " name))))
              (tabs (scene-tabs scene)))
          (let ((other (tab-find tabs target)))
            (when (and other (not (eq (tab-document (tab-at tabs other)) doc)))
              (error "~a est ouvert dans un autre onglet." (file-namestring target))))
          (doc-rename doc name)
          (say scene "Renommé : ~a" (doc-title doc)))
      (error (e) (say scene "~a" e)))))

(defun update-title-edit (scene)
  "Lettres, chiffres, - _ et espace ; Retour arrière ; Entrée ou un clic
ailleurs : renommer ; Échap : annuler."
  (let ((buffer (scene-title-edit scene)))
    (loop for char = (next-char)
          while char
          when (and (model-name-char-p char) (< (length buffer) 60))
            do (vector-push-extend char buffer))
    (when (and (key-pressed-p :key-backspace :repeat t) (plusp (fill-pointer buffer)))
      (decf (fill-pointer buffer)))
    (cond ((key-pressed-p :key-escape) (end-title-edit scene))
          ((or (key-pressed-p :key-enter) (key-pressed-p :key-kp-enter)
               (and (mouse-button-pressed-p :mouse-button-left) (not (mouse-over-title-p))))
           (commit-title-edit scene)))))

;;; Fenêtre Ouvrir (Ctrl + O) : naviguer dans les dossiers, filtrer par la saisie

(defclass file-dialog ()
  ((mode :initform :open :initarg :mode :accessor file-dialog-mode
         :documentation ":open (Ouvrir) ou :save (Enregistrer sous : la saisie est le nom).")
   (confirm :initform nil :accessor file-dialog-confirm
            :documentation "Enregistrer sous : le fichier existant à remplacer si Entrée est refaite.")
   (note :initform nil :accessor file-dialog-note
         :documentation "Message en bas de la fenêtre (refus, confirmation), ou NIL.")
   (directory :initform nil :accessor file-dialog-directory :documentation "Dossier affiché (absolu).")
   (title :initform "" :accessor file-dialog-title :documentation "Son chemin, raccourci pour l'affichage.")
   (names :initform nil :accessor file-dialog-names :documentation "Entrées du dossier (DIRECTORY-ENTRIES).")
   (filter :initform (make-array 32 :element-type 'character :fill-pointer 0 :adjustable t)
           :accessor file-dialog-filter)
   (matches :initform #() :accessor file-dialog-matches :documentation "Entrées qui contiennent le filtre.")
   (opened :initform #() :accessor file-dialog-opened :documentation "Vrai si déjà ouvert dans un onglet.")
   (selected :initform 0 :accessor file-dialog-selected)
   (scroll :initform 0 :accessor file-dialog-scroll))
  (:documentation "La fenêtre Ouvrir ou Enregistrer sous (une classe : se redéfinit à chaud)."))

(defparameter *open-dialog-rows* 12 "Lignes visibles de la fenêtre Ouvrir.")

(defun open-dialog-refilter (scene dialog)
  "Recalcule la liste depuis le filtre (pas à chaque image : à chaque saisie)."
  (let* ((matches (filter-entries (file-dialog-names dialog)
                                  ;; Enregistrer sous : la saisie est le nom, pas un filtre.
                                  (if (eq (file-dialog-mode dialog) :save) "" (file-dialog-filter dialog))))
         (tabs (scene-tabs scene)))
    (setf (file-dialog-matches dialog) matches
          (file-dialog-opened dialog)
          (map 'simple-vector
               (lambda (entry) (and (eq (second entry) :file)
                                    (tab-find tabs (namestring (third entry)))
                                    t))
               matches)
          ;; Le premier dossier ou fichier plutôt que « .. ».
          (file-dialog-selected dialog) (if (and (> (length matches) 1)
                                                 (eq (second (svref matches 0)) :parent))
                                            1 0)
          (file-dialog-scroll dialog) 0)))

(defun short-directory-title (directory width size)
  "Le chemin de DIRECTORY, ~ pour le dossier personnel, coupé à gauche (…)
pour tenir dans WIDTH pixels."
  (let* ((path (namestring directory))
         (home (namestring (user-homedir-pathname)))
         (path (if (and (> (length path) (length home)) (string= home path :end2 (length home)))
                   (concatenate 'string "~/" (subseq path (length home)))
                   path)))
    (loop while (and (> (length path) 4) (> (measure-text path size) width))
          do (setf path (concatenate 'string "..." (subseq path 4))))
    path))

(defun open-dialog-enter (scene dialog directory)
  "Affiche DIRECTORY ; le filtre est vidé."
  (handler-case
      (let ((entries (directory-entries directory)))
        (setf (file-dialog-directory dialog) (uiop:ensure-directory-pathname directory)
              (file-dialog-names dialog) entries
              (file-dialog-confirm dialog) nil)
        (when (eq (file-dialog-mode dialog) :open)  ; Enregistrer sous garde le nom
          (setf (fill-pointer (file-dialog-filter dialog)) 0))
        (multiple-value-bind (x y width height row size) (open-dialog-layout)
          (declare (ignore x y height row))
          (setf (file-dialog-title dialog) (short-directory-title directory (- width 24) size)))
        (open-dialog-refilter scene dialog))
    (error (e) (say scene "Dossier illisible : ~a" e))))

(defun set-dialog-name (dialog name)
  (let ((buffer (file-dialog-filter dialog)))
    (setf (fill-pointer buffer) 0
          (file-dialog-confirm dialog) nil
          (file-dialog-note dialog) nil)
    (loop for char across name do (vector-push-extend char buffer))))

(defun open-dialog-choose (scene dialog entry)
  "Entre dans un dossier ; un modèle : l'ouvre (la fenêtre se ferme), ou, pour
Enregistrer sous, prend son nom."
  (cond ((not (eq (second entry) :file))
         (open-dialog-enter scene dialog (third entry)))
        ((eq (file-dialog-mode dialog) :save)
         (set-dialog-name dialog (first entry)))
        (t
         (end-open-dialog scene)
         (open-model scene (namestring (third entry))))))

(defun save-dialog-commit (scene dialog)
  "Enregistre le modèle actif sous le nom saisi, dans le dossier affiché. Un
fichier existant : demande d'abord confirmation (Entrée à nouveau) ; refuse un
fichier ouvert dans un autre onglet."
  (let ((doc (scene-document scene)))
    (handler-case
        (let* ((target (model-file-in (file-dialog-directory dialog) (file-dialog-filter dialog)))
               (name (namestring target))
               (tabs (scene-tabs scene))
               (other (tab-find tabs name)))
          (cond ((and other (not (eq (tab-document (tab-at tabs other)) doc)))
                 (setf (file-dialog-note dialog)
                       (format nil "~a est ouvert dans un autre onglet." (file-namestring target))))
                ((and (probe-file target)
                      (not (equal name (doc-path doc)))
                      (not (equal name (file-dialog-confirm dialog))))
                 (setf (file-dialog-confirm dialog) name
                       (file-dialog-note dialog)
                       (format nil "~a existe : Entrée pour le remplacer." (file-namestring target))))
                (t
                 (end-open-dialog scene)
                 (doc-save doc target)
                 (say scene "Enregistré : ~a" (doc-title doc)))))
      (error (e) (setf (file-dialog-note dialog) (princ-to-string e))))))

(defun begin-file-dialog (scene mode)
  (when (scene-title-edit scene) (commit-title-edit scene))
  (loop while (next-char))                ; la lettre du raccourci ne compte pas
  (let* ((dialog (make-instance 'file-dialog :mode mode))
         (path (doc-path (scene-document scene)))
         (start (or (and path (uiop:pathname-directory-pathname path))
                    (models-directory))))
    (when (and (eq mode :save) path)
      (set-dialog-name dialog (pathname-name path)))
    (open-dialog-enter scene dialog (if (uiop:directory-exists-p start) start (models-directory)))
    (setf *game-text-input* t
          (scene-open-dialog scene) dialog)))

(defun begin-open-dialog (scene)
  (begin-file-dialog scene :open))

(defun begin-save-dialog (scene)
  "Enregistrer sous : même fenêtre ; la saisie est le nom du fichier."
  (begin-file-dialog scene :save))

(defun end-open-dialog (scene)
  (setf *game-text-input* nil
        (scene-open-dialog scene) nil))

(defun open-model (scene name)
  "Ouvre le modèle NAME (chemin absolu, ou nom dans models/) dans un nouvel
onglet, ou active son onglet."
  (handler-case
      (let* ((path (namestring (resolve-model-path name)))
             (index (tab-find (scene-tabs scene) path)))
        (if index
            (switch-tab scene index)
            (open-tab scene (open-document path)))
        (say scene "Ouvert : ~a" (doc-title (scene-document scene))))
    (error (e) (say scene "Échec de l'ouverture : ~a" e))))

(defun open-dialog-layout ()
  "Valeurs : x, y, largeur, hauteur de la fenêtre, hauteur d'une ligne, taille
du texte, ordonnée de la première ligne de la liste."
  (let* ((size (max 12 (text-size 30)))
         (row (+ size 10))
         (width (min (- *window-width* 40) (* 28 size)))
         (height (+ (* row (+ *open-dialog-rows* 3)) 24))
         (x (floor (- *window-width* width) 2))
         (y (max 10 (floor (- *window-height* height) 2))))
    (values x y width height row size (+ y (* 2 row) 16))))

(defun open-dialog-row-at (mx my)
  "Ligne visible sous (MX, MY), ou NIL."
  (multiple-value-bind (x y width height row size list-y) (open-dialog-layout)
    (declare (ignore y height size))
    (when (and (<= x mx (+ x width)) (<= list-y my))
      (let ((index (floor (- my list-y) row)))
        (when (< index *open-dialog-rows*) index)))))

(defun open-dialog-keep-visible (dialog)
  (let ((selected (file-dialog-selected dialog)))
    (setf (file-dialog-scroll dialog)
          (max (- selected (1- *open-dialog-rows*))
               (min selected (file-dialog-scroll dialog))))))

(defun update-open-dialog (scene)
  "Saisie : filtre ; flèches, Page haut/bas : choisir ; Entrée ou clic : ouvrir ;
molette : défiler ; Échap ou clic dehors : fermer."
  (let* ((dialog (scene-open-dialog scene))
         (filter (file-dialog-filter dialog))
         (count (length (file-dialog-matches dialog)))
         (changed nil))
    (loop for char = (next-char)
          while char
          when (and (model-name-char-p char) (< (length filter) 30))
            do (vector-push-extend char filter) (setf changed t))
    (when (key-pressed-p :key-backspace :repeat t)
      (if (plusp (fill-pointer filter))
          (progn (decf (fill-pointer filter)) (setf changed t))
          ;; Filtre vide : remonter d'un dossier.
          (let ((dir (file-dialog-directory dialog)))
            (unless (equal dir (uiop:pathname-parent-directory-pathname dir))
              (open-dialog-enter scene dialog (uiop:pathname-parent-directory-pathname dir))
              (return-from update-open-dialog)))))
    (when changed
      (setf (file-dialog-confirm dialog) nil
            (file-dialog-note dialog) nil)
      (open-dialog-refilter scene dialog)
      (setf count (length (file-dialog-matches dialog))))
    (flet ((move (delta)
             (when (plusp count)
               (setf (file-dialog-selected dialog)
                     (max 0 (min (1- count) (+ (file-dialog-selected dialog) delta))))
               (open-dialog-keep-visible dialog))))
      (when (key-pressed-p :key-down :repeat t) (move 1))
      (when (key-pressed-p :key-up :repeat t) (move -1))
      (when (key-pressed-p :key-page-down :repeat t) (move *open-dialog-rows*))
      (when (key-pressed-p :key-page-up :repeat t) (move (- *open-dialog-rows*)))
      (let ((wheel (mouse-wheel-move)))
        (unless (zerop wheel)
          (setf (file-dialog-scroll dialog)
                (max 0 (min (max 0 (- count *open-dialog-rows*))
                            (- (file-dialog-scroll dialog) (round (* 3 wheel)))))))))
    (let ((row (open-dialog-row-at (mouse-x) (mouse-y))))
      (multiple-value-bind (x y width height) (open-dialog-layout)
        (cond ((key-pressed-p :key-escape) (end-open-dialog scene))
              ((or (key-pressed-p :key-enter) (key-pressed-p :key-kp-enter))
               (cond ((and (eq (file-dialog-mode dialog) :save)
                           (plusp (length (string-trim " " (file-dialog-filter dialog)))))
                      (save-dialog-commit scene dialog))
                     ((plusp count)
                      (open-dialog-choose scene dialog
                                          (svref (file-dialog-matches dialog) (file-dialog-selected dialog))))))
              ((mouse-button-pressed-p :mouse-button-left)
               (cond ((not (and (<= x (mouse-x) (+ x width)) (<= y (mouse-y) (+ y height))))
                      (end-open-dialog scene))
                     ((and row (< (+ row (file-dialog-scroll dialog)) count))
                      (open-dialog-choose scene dialog
                                          (svref (file-dialog-matches dialog)
                                                 (+ row (file-dialog-scroll dialog))))))))))))

(defun draw-open-dialog (scene)
  "La fenêtre Ouvrir, par-dessus tout. Sans allocation."
  (let ((dialog (scene-open-dialog scene)))
    (multiple-value-bind (x y width height row size list-y) (open-dialog-layout)
      (let* ((pad 12)
             (matches (file-dialog-matches dialog))
             (count (length matches))
             (scroll (file-dialog-scroll dialog))
             (hover (open-dialog-row-at (mouse-x) (mouse-y))))
        (draw-rectangle 0 0 *window-width* *window-height* '(0 0 0 120))
        (draw-rectangle x y width height '(36 39 47))
        (draw-text (file-dialog-title dialog) (+ x pad) (+ y pad) size :white)
        ;; Filtre.
        (let ((fy (+ y row 8))
              (filter (file-dialog-filter dialog)))
          (draw-rectangle (+ x pad -4) (- fy 3) (- width (* 2 pad) -8) (+ size 6) '(55 60 72))
          (cond ((eq (file-dialog-mode dialog) :save)
                 ;; Le nom du fichier, suivi de son extension en gris.
                 (draw-text filter (+ x pad) fy size :white)
                 (draw-text (if (zerop (length filter)) "Nom du modèle" ".vxl")
                            (+ x pad (measure-text filter size) 6) fy size '(140 145 160)))
                ((zerop (length filter))
                 (draw-text "Filtrer : taper une partie du nom" (+ x pad) fy size '(140 145 160)))
                (t (draw-text filter (+ x pad) fy size :white)))
          (when (< (mod *frame* 60) 36)
            (draw-rectangle (+ x pad (measure-text filter size) 2) fy 2 size '(230 230 230))))
        ;; Liste.
        (if (zerop count)
            (draw-text "Aucun dossier ni modèle." (+ x pad) list-y size '(160 160 170))
            (loop for i from 0 below *open-dialog-rows*
                  for index = (+ i scroll)
                  while (< index count)
                  do (let ((ry (+ list-y (* i row))))
                       (cond ((and (= index (file-dialog-selected dialog))
                                   ;; Enregistrer sous avec un nom : Entrée enregistre.
                                   (not (and (eq (file-dialog-mode dialog) :save)
                                             (plusp (length (file-dialog-filter dialog))))))
                              (draw-rectangle (+ x 4) ry (- width 8) row '(68 110 180)))
                             ((eql hover i)
                              (draw-rectangle (+ x 4) ry (- width 8) row '(52 56 68))))
                       (let ((entry (svref matches index)))
                         (draw-text (first entry) (+ x pad) (+ ry 5) size
                                    (if (eq (second entry) :file) :white '(150 190 240))))
                       (when (svref (file-dialog-opened dialog) index)
                         (draw-text "ouvert" (- (+ x width) pad (measure-text "ouvert" size))
                                    (+ ry 5) size '(150 200 150))))))
        ;; Barre de défilement.
        (when (> count *open-dialog-rows*)
          (let* ((track (* row *open-dialog-rows*))
                 (thumb (max 12 (floor (* track *open-dialog-rows*) count)))
                 (ty (+ list-y (floor (* (- track thumb) scroll) (- count *open-dialog-rows*)))))
            (draw-rectangle (- (+ x width) 6) ty 3 thumb '(120 125 140))))
        (let ((small (max 10 (floor (* size 3) 4)))
              (fy (- (+ y height) size pad)))
          (cond ((file-dialog-note dialog)
                 (draw-text (file-dialog-note dialog) (+ x pad) fy small :orange))
                ((eq (file-dialog-mode dialog) :save)
                 (draw-text "Enregistrer sous : Entrée   Retour arrière (vide) : dossier parent   Échap : fermer"
                            (+ x pad) fy small '(150 150 160)))
                (t
                 (draw-text "Entrée : ouvrir   Retour arrière : dossier parent   Échap : fermer"
                            (+ x pad) fy small '(150 150 160)))))))))

;;; Barre d'onglets, en haut de la vue, entre les panneaux

(defun tab-bar-layout (count)
  "Valeurs multiples : x de départ, hauteur, largeur d'un onglet, x du bouton +,
taille du texte."
  (let* ((height (tab-bar-height))
         (x0 (parts-panel-width))
         (available (- (panel-x) x0 height 8))
         (width (max height (min (ui 210) (floor available (max 1 count))))))
    (values x0 height width (+ x0 (* count width)) (max 12 (text-size 30)))))

(defun tab-bar-hit (count mx)
  "Ce qui est sous la souris en MX dans la barre : (values :tab i), (values
:close i), :new ou NIL."
  (multiple-value-bind (x0 height width plus-x) (tab-bar-layout count)
    (cond ((<= plus-x mx (+ plus-x height)) :new)
          ((and (<= x0 mx) (< mx plus-x))
           (let* ((index (floor (- mx x0) width))
                  (right (+ x0 (* (1+ index) width))))
             (values (if (>= mx (- right height)) :close :tab) index))))))

(defun tab-bar-click (scene)
  "Clic gauche : activer un onglet, le fermer (×, Maj : sans enregistrer) ou en
ouvrir un (+). Clic du milieu : fermer."
  (let ((tabs (scene-tabs scene))
        (middle (mouse-button-pressed-p :mouse-button-middle)))
    (multiple-value-bind (what index) (tab-bar-hit (tab-count tabs) (mouse-x))
      (case what
        (:new (unless middle (new-model scene)))
        ((:tab :close)
         (if (or middle (eq what :close))
             (close-tab-saying scene index (shift-down-p))
             (switch-tab scene index)))))))

(defun draw-tab-bar (scene)
  "Les onglets : le nom du modèle (* s'il est modifié), × pour fermer ; + pour
un nouveau modèle. Sans allocation."
  (let ((tabs (scene-tabs scene)))
    (multiple-value-bind (x0 height width plus-x size) (tab-bar-layout (tab-count tabs))
      (let ((ty (floor (- height size) 2))
            (hover (and (mouse-over-tab-bar-p) (mouse-x))))
        (draw-rectangle x0 0 (- (panel-x) x0) height '(24 26 31))
        (dotimes (i (tab-count tabs))
          (let* ((doc (tab-document (tab-at tabs i)))
                 (x (+ x0 (* i width)))
                 (active (= i (tab-set-active tabs)))
                 (close-x (- (+ x width) height)))
            (draw-rectangle x 0 (- width 2) height
                            (cond (active '(52 56 66)) ((and hover (<= x hover (+ x width))) '(42 45 53))
                                  (t '(34 36 43))))
            (when active (draw-rectangle x (- height 3) (- width 2) 3 '(70 110 180)))
            (let ((w (draw-label (doc-title doc) (+ x 8) ty size (if active :white :lightgray))))
              (when (doc-modified-p doc)
                (draw-text " *" (+ x 8 w) ty size :orange)))
            (draw-text "x" (+ close-x (floor (- height (measure-text "x" size)) 2)) ty size
                       (if (and hover (<= close-x hover (+ close-x height))) :white :gray))))
        (draw-text "+" (+ plus-x (floor (- height (measure-text "+" size)) 2)) ty size
                   (if (and hover (<= plus-x hover (+ plus-x height))) :white :lightgray))))))

;;; Dessin

(defun cursor-color (doc)
  (if (eq (doc-shape doc) :select)
      (values 1f0 0.85f0 0.2f0)
      (tool-cursor-color doc)))

(defun tool-cursor-color (doc)
  (ecase (doc-tool doc)
    (:place (values 1f0 1f0 1f0))
    (:erase (values 1f0 0.3f0 0.25f0))
    (:paint (palette-rgb (aref (voxel-model-palette (doc-model doc)) (doc-color doc))))
    (:smooth (values 0.45f0 0.85f0 1f0))
    (:chamfer (values 1f0 0.6f0 0.2f0))))

(defun draw-cursor (scene shader)
  (let ((pick (scene-pick scene))
        (doc (scene-document scene)))
    (when (and (pick-kind pick) (not (scene-dragging scene))
               (or (eq (doc-tool doc) :place) (eq (doc-shape doc) :select) (eq (pick-kind pick) :voxel)))
      (multiple-value-bind (x y z) (start-cell (doc-tool doc) (doc-shape doc) pick)
       (when (voxel-part-in-bounds-p (doc-part doc) x y z)
        (multiple-value-bind (r g b) (cursor-color doc)
          (cond
            ((eq (brush-shape (doc-tool doc) (doc-shape doc)) :round)
             ;; La boîte de la boule du pinceau.
             (let ((k (1- (if (sculpt-tool-p (doc-tool doc)) (sculpt-radius doc) (doc-brush doc)))))
               (build-cursor-box (scene-cursor-builder scene) (- x k) (- y k) (- z k) (+ x k) (+ y k) (+ z k)
                                 r g b)))
            ((and (eq (doc-shape doc) :voxel) (> (doc-brush doc) 1))
              ;; Le cube du pinceau, comme APPLY-TOOL le posera.
              (let* ((axis (normal-axis (pick-nx pick) (pick-ny pick) (pick-nz pick)))
                     (normal (case axis (0 (pick-nx pick)) (1 (pick-ny pick)) (t (pick-nz pick)))))
                (multiple-value-call #'build-cursor-box (scene-cursor-builder scene)
                  (brush-box (doc-brush doc) axis (if (eq (doc-tool doc) :place) normal (- normal)) x y z)
                  r g b)))
            (t (build-cursor (scene-cursor-builder scene) x y z r g b))))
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
        (let ((grow (* *line-scale* *cursor-grow*))
              (floating (doc-floating doc)))
          (build-box-edges (scene-cursor-builder scene)
                           (- (float x0 1f0) grow) (- (float y0 1f0) grow) (- (float z0 1f0) grow)
                           (+ (float x1 1f0) 1f0 grow) (+ (float y1 1f0) 1f0 grow)
                           (+ (float z1 1f0) 1f0 grow)
                           (* *line-scale* *outline-thickness*)
                           (if floating 0.4f0 1f0) (if floating 0.8f0 0.85f0) (if floating 1f0 0.2f0))))
      (update-mesh (scene-selection-mesh scene) (scene-cursor-builder scene))
      (draw-mesh shader (scene-selection-mesh scene) (white-texture) (active-part-matrix scene)))))

(defun draw-gizmo (scene shader)
  "Le repère du pivot de la pièce active, par-dessus le modèle."
  (let* ((part (doc-part (scene-document scene)))
         (length (max 2f0 (min 8f0 (* 0.3f0 (/ (float (max (voxel-part-width part) (voxel-part-height part)
                                                            (voxel-part-depth part))
                                                       1f0)
                                                (float (voxel-part-resolution part) 1f0)))))))
    (build-gizmo (scene-cursor-builder scene) (voxel-part-pivot-x part) (voxel-part-pivot-y part)
                 (voxel-part-pivot-z part) length)
    (update-mesh (scene-gizmo-mesh scene) (scene-cursor-builder scene))
    (set-depth-test nil)
    ;; Le pivot est en blocs : le repère de la pièce, sans l'échelle de sa finesse.
    (draw-mesh shader (scene-gizmo-mesh scene) (white-texture)
               (voxel-pose-frame (scene-pose scene) (doc-active-part (scene-document scene))))
    (set-depth-test t)))

(defun draw-handles (scene shader)
  "Le gizmo à poignées (anneaux, flèches), par-dessus le modèle."
  (let ((drag (scene-gizmo-drag scene)))
    (build-gizmo-handles (scene-handles-builder scene) (scene-gizmo scene) (and drag (drag-handle drag)))
    (update-mesh (scene-handles-mesh scene) (scene-handles-builder scene))
    (set-depth-test nil)
    (draw-mesh shader (scene-handles-mesh scene) (white-texture) (gizmo-frame (scene-gizmo scene)))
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
          (0 (build-box-edges builder (* 0.5f0 w) 0f0 0f0 (* 0.5f0 w) h d (* *line-scale* *outline-thickness*) 0.95f0 0.4f0 0.4f0))
          (1 (build-box-edges builder 0f0 (* 0.5f0 h) 0f0 w (* 0.5f0 h) d (* *line-scale* *outline-thickness*) 0.4f0 0.95f0 0.4f0))
          (t (build-box-edges builder 0f0 0f0 (* 0.5f0 d) w h (* 0.5f0 d) (* *line-scale* *outline-thickness*) 0.4f0 0.55f0 1f0)))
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
        (setf *line-scale* (float (voxel-part-resolution (doc-part (scene-document scene))) 1f0))
        (draw-outline scene shader)
        (unless (doc-animating-p (scene-document scene))
          (draw-symmetry scene shader)
          (draw-selection scene shader))
        (if (gizmo-mode-p (scene-document scene))
            (draw-handles scene shader)
            (draw-gizmo scene shader))
        (draw-cursor scene shader)))
    (end-3d)
    (blit-render-target target 0 0 *window-width* *window-height*)
    (draw-hud scene)
    (draw-tab-bar scene)
    (when (doc-animating-p (scene-document scene))
      (draw-timeline scene))
    (draw-parts-panel scene)
    (draw-panel scene)
    (when (scene-open-dialog scene)
      (draw-open-dialog scene))))

(defun draw-hud (scene)
  (let ((size (text-size 20))
        (fly (eq (view-mode (scene-view scene)) :fly)))
    (draw-text (if fly "Vol libre" "Orbite") (+ (parts-panel-width) 12) (+ (tab-bar-height) 8)
               (text-size 24) :white)
    (when (doc-animating-p (scene-document scene))
      (draw-text "Animation" (+ (parts-panel-width) 12) (+ (tab-bar-height) 12 (text-size 24))
                 (text-size 24) :yellow))
    (draw-text (cond (fly
                   "Souris : regarder   WASD/ZQSD : avancer   E/Q : monter/descendre   Maj : vite   Tab/Echap : orbite")
                     ((doc-animating-p (scene-document scene))
                      "Clic : piece / timeline   Fleches : tourner (Maj : 5)   Alt+fleches : deplacer   K : cle   Maj+K : retirer   I : courbe   , . : image (Maj : cle)   Entree : lecture   T : repos   Ctrl+Z/S/E")
                     (t
                   "Clic : outil   Alt+clic : pipette   B E P : action   1-5 : forme   - = : pinceau   6 : selection   H : creux   X Y Z : symetrie   Droit : tourner   Espace/Maj+Espace : monter/descendre   Milieu : deplacer   Molette : zoom/epaisseur   F : cadrer   Tab : vol libre   T : animer   Ctrl+Z/S/N/E   Ctrl+Tab : onglet   Ctrl+F4 : fermer"))
               (+ (parts-panel-width) 12) (- *window-height* size 10) size :lightgray)))

(defun draw-timeline (scene)
  "La timeline du clip actif, en bas de la vue : une graduation par image (une
plus haute par seconde), les clés de toutes les pièces (grises) et de la
pièce active (jaunes), la tête de lecture. Au-dessus : le clip, l'image et la
durée. Sans allocation."
  (let* ((doc (scene-document scene))
         (clip (doc-clip doc))
         (buffers (scene-buffers scene)))
    (multiple-value-bind (x y width height size) (timeline-layout)
      (if (null clip)
          (draw-text "Pas de clip : Nouveau (panneau de gauche), ou K pour poser une clé."
                     x (+ y (floor (- height size) 2)) size :lightgray)
          (let* ((frames (clip-frames clip))
                 (step (/ (float width 1f0) frames))
                 (active-name (voxel-part-name (doc-part doc)))
                 (ty (- y size 6)))
            (draw-rectangle x y width height '(30 32 38))
            ;; Graduations : chaque image si elles sont assez espacées.
            (loop for f from 0 to frames
                  for fx = (+ x (round (* f step)))
                  for second = (zerop (mod f *animation-fps*))
                  when (or second (>= step 4f0))
                    do (draw-rectangle fx (if second y (+ y (floor height 2)))
                                       1 (if second height (- height (floor height 2)))
                                       (if second '(110 114 126) '(62 66 76))))
            ;; Les clés.
            (loop for track across (voxel-clip-tracks clip)
                  for active = (string= (voxel-track-part track) active-name)
                  do (loop for key across (voxel-track-keys track)
                           for kx = (+ x (round (* (time-frame (voxel-key-time key)) step)))
                           do (if active
                                  ;; Jaune : linéaire ; vert : doux ; orange : palier.
                                  (draw-rectangle (- kx 5) (+ y (floor height 2) -5) 11 11
                                                  (case (voxel-key-interpolation key)
                                                    (:smooth '(140 220 120))
                                                    (:step '(240 140 60))
                                                    (t '(250 210 70))))
                                  (draw-rectangle (- kx 2) (+ y height -8) 5 5 '(150 154 166)))))
            ;; La tête de lecture.
            (draw-rectangle (+ x (round (* (/ (doc-time doc) (voxel-clip-duration clip)) width)) -1)
                            (- y 4) 3 (+ height 8) '(235 90 80))
            ;; Le clip, l'image courante / la durée, la lecture.
            (let ((tx (+ x (draw-label (voxel-clip-name clip) x ty size :white))))
              (incf tx (draw-label "   image " tx ty size :lightgray))
              (incf tx (draw-number (doc-frame doc) (buffer-a buffers) tx ty size :white))
              (incf tx (draw-label " / " tx ty size :lightgray))
              (incf tx (draw-number frames (buffer-b buffers) tx ty size :white))
              (incf tx (draw-label (if (voxel-clip-loop-p clip) "   boucle" "") tx ty size :lightgray))
              (when (doc-playing-p doc)
                (incf tx (draw-label "   lecture " tx ty size :yellow))
                (draw-label (svref *speed-labels* (doc-speed doc)) tx ty size :yellow))))))))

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
        "animating" (json-value (doc-animating-p doc))
        "clip" (let ((clip (doc-clip doc))) (if clip (voxel-clip-name clip) nil))
        "frame" (doc-frame doc)
        "playing" (json-value (doc-playing-p doc))
        "undo" (length (history-undo (doc-history doc)))
        "redo" (length (history-redo (doc-history doc)))
        "mode" (string-downcase (view-mode view))
        "target" (list (view-target-x view) (view-target-y view) (view-target-z view))
        "distance" (view-distance view)
        "camera" (ht "x" (camera-x camera) "y" (camera-y camera) "z" (camera-z camera)
                     "yaw" (camera-yaw camera) "pitch" (camera-pitch camera)))))
