(in-package #:voxelite)

;;; Planches de sprites : le modèle rendu hors écran sous 5 directions × les
;;; images de ses clips, dans un PNG, avec un fichier .lisp qui la décrit.
;;;
;;; Convention de rogue-dungeon-crawler (src/sprite-sheet.lisp) : une rangée
;;; par direction, de la face (la créature regarde la caméra) au dos en passant
;;; par sa droite : sud, sud-est, est, nord-est, nord ; le jeu reprend les
;;; trois autres en miroir. Une colonne par image ; les clips sont mis bout à
;;; bout, chacun devient une animation (première colonne, nombre d'images,
;;; images de jeu par image).
;;;
;;; Le modèle regarde vers +Z (FACING change cela). Il tourne autour de l'axe
;;; vertical du centre de sa boîte de repos ; le bas de sa boîte de repos est
;;; le sol, au bas des cases (base du billboard). Vue orthographique, de face
;;; (PITCH 0, la caméra à hauteur du modèle) ou d'un peu au-dessus (PITCH en
;;; degrés). Toutes les cases ont le même cadrage, assez grand pour toutes les
;;; images : le modèle ne saute pas d'une image à l'autre. Lumière fixe par
;;; rapport à la caméra (haut gauche, devant), comme un sprite dessiné.
;;;
;;; Planche serrée (PACK) : chaque image est rognée à ses pixels visibles, les
;;; images identiques ne sont gardées qu'une fois, et toutes sont rangées par
;;; étagères dans un atlas ; la description donne, pour chaque case de la grille
;;; d'origine, son rectangle dans l'atlas et sa place dans la case (voir
;;; SPRITE-PACKED-DESCRIPTION). Ce format n'est pas lu par rogue-dungeon-crawler.

(defparameter *sprite-directions* 8
  "Rangées de directions par défaut : 8 (tout le tour, sans miroir : une arme
reste dans la bonne main), 16 (tout le tour, de 22,5° en 22,5°, sans miroir) ou
5 (de face à dos par la droite ; le jeu fait les 3 autres en miroir).")

(defun direction-step (directions)
  "Angle entre deux rangées : 22,5° pour 16 directions, 45° sinon."
  (if (= directions 16) (/ pi 8) (/ pi 4)))

(defun direction-names (directions)
  (if (= directions 16)
      (cons "face" (loop for k from 1 below 16
                         collect (format nil "~a° par la droite"
                                         (substitute #\, #\. (format nil "~,1f" (* k 22.5)))))) 
      (subseq '("face" "trois quarts droit" "droite" "trois quarts dos" "dos"
                "trois quarts dos gauche" "gauche" "trois quarts gauche")
              0 directions)))
(defparameter *sprite-game-fps* 60 "Images par seconde du jeu (pour les ticks par image).")
(defparameter *sprite-light* '(-0.45f0 1f0 0.6f0)
  "Vers la lumière, dans le repère de la caméra (droite, haut, vers la caméra).")

(defun facing-angle (facing)
  "Angle dans le plan XZ (x = cos, z = sin) de l'avant du modèle."
  (ecase facing
    (:+z (/ pi 2)) (:-z (- (/ pi 2))) (:+x 0) (:-x pi)))

(defun sprite-plan (model &key clips (step 2))
  "Les animations de la planche : une liste de (nom clip images ticks première-colonne),
où images est la liste des images de l'éditeur rendues. Un clip sur STEP images
(une image de la planche toutes les STEP images à *ANIMATION-FPS*) ; un clip
qui ne boucle pas garde sa dernière image. Sans clip : une seule image de repos."
  (let ((clips (or (if clips
                       (mapcar (lambda (name)
                                 (or (voxel-model-clip model name) (error "Pas de clip ~s." name)))
                               clips)
                       (coerce (voxel-model-clips model) 'list))
                   (list nil)))
        (column 0))
    (loop for clip in clips
          collect (let* ((frames (if clip (clip-frames clip) 1))
                         (images (loop for f from 0 below frames by step collect f)))
                    (when (and clip (not (voxel-clip-loop-p clip)) (/= frames (car (last images))))
                      (setf images (append images (list frames))))
                    (prog1 (list (if clip (voxel-clip-name clip) "repos") clip images
                                 (max 1 (round (* *sprite-game-fps* step) *animation-fps*))
                                 column)
                      (incf column (length images)))))))

(defun sprite-columns (plan)
  (reduce #'+ plan :key (lambda (entry) (length (third entry)))))

(defun sprite-camera-basis (row facing pitch &optional (directions *sprite-directions*))
  "Pour la rangée ROW (sur DIRECTIONS) : la direction vers la caméra (x y z), la
droite et le haut de l'image, en valeurs multiples (9 nombres)."
  (let* ((a (+ (facing-angle facing) (* row (direction-step directions))))
         (p (* pitch (/ pi 180)))
         (bx (float (* (cos a) (cos p)) 1f0)) (by (float (sin p) 1f0)) (bz (float (* (sin a) (cos p)) 1f0)))
    ;; Droite = regard × haut du monde ; haut = droite × regard.
    (multiple-value-bind (rx ry rz) (vec3-normalize bz 0f0 (- bx))
      (multiple-value-bind (ux uy uz) (vec3-cross rx ry rz (- bx) (- by) (- bz))
        (values bx by bz rx ry rz ux uy uz)))))

(defun sprite-framing (model plan &key (facing :+z) (pitch 0) (margin 1)
                                       (directions *sprite-directions*))
  "Le cadrage commun des cases : le centre (x y z, au sol, sur l'axe de
rotation) et le côté de la case, en voxels. MARGIN : voxels de marge."
  (let ((pose (make-voxel-pose)))
    (multiple-value-bind (x0 y0 z0 x1 y1 z1) (voxel-model-bounds model (voxel-pose-rest! pose model))
      (declare (ignore y1))
      (let ((cx (* 0.5f0 (+ x0 x1))) (cy y0) (cz (* 0.5f0 (+ z0 z1)))
            (half-width 0f0) (top 0f0) (bottom 0f0))
        (dolist (entry plan)
          (destructuring-bind (name clip images &rest rest) entry
            (declare (ignore name rest))
            (dolist (frame images)
              (voxel-pose-evaluate! pose model clip (frame-time frame))
              (multiple-value-bind (a0 b0 c0 a1 b1 c1) (voxel-model-bounds model pose)
                (dotimes (row directions)
                  (multiple-value-bind (bx by bz rx ry rz ux uy uz) (sprite-camera-basis row facing pitch directions)
                    (declare (ignore bx by bz))
                    (dolist (x (list a0 a1))
                      (dolist (y (list b0 b1))
                        (dolist (z (list c0 c1))
                          (let ((dx (- x cx)) (dy (- y cy)) (dz (- z cz)))
                            (setf half-width (max half-width (abs (vec3-dot dx dy dz rx ry rz)))
                                  top (max top (vec3-dot dx dy dz ux uy uz))
                                  bottom (min bottom (vec3-dot dx dy dz ux uy uz)))))))))))))
        (values cx cy cz
                (+ (* 2 margin) (max (* 2 half-width) (- top bottom)))
                bottom)))))

(defun ortho-view-projection! (out view left right bottom top near far)
  "OUT = projection orthographique × VIEW."
  (let ((projection (make-mat4)))
    (mat4-identity! projection)
    (setf (aref projection 0) (/ 2f0 (- right left))
          (aref projection 5) (/ 2f0 (- top bottom))
          (aref projection 10) (/ -2f0 (- far near))
          (aref projection 12) (- (/ (+ right left) (- right left)))
          (aref projection 13) (- (/ (+ top bottom) (- top bottom)))
          (aref projection 14) (- (/ (+ far near) (- far near))))
    (mat4-mul! out projection view)))

(defun sprite-description (plan file columns size voxel-size &optional (directions *sprite-directions*))
  "Le texte du fichier .lisp qui décrit la planche, pour MAKE-SPRITE-SHEET."
  (let ((meters (* size voxel-size)))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (format nil ";; Planche de sprites exportée par voxelite : ~a.~%;; Rangées : ~{~a~^, ~}.~%(:file ~s~% :columns ~d~% :rows ~d~% :width ~,3f~% :height ~,3f~% :animations (~{~a~^~%              ~}))~%"
                file (direction-names directions) file columns directions meters meters
                (loop for (name nil images ticks first) in plan
                      collect (format nil "(~s ~d ~d ~d)"
                                      (intern (string-upcase (safe-name name)) :keyword)
                                      first (length images) ticks)))))))

(defun sprite-trim (pixels cell)
  "Le rectangle des pixels visibles (alpha non nul) d'une case CELL × CELL en
RGBA : x, y (en haut à gauche), largeur, hauteur ; NIL si la case est vide."
  (let ((x0 cell) (y0 cell) (x1 -1) (y1 -1))
    (dotimes (y cell)
      (dotimes (x cell)
        (when (plusp (aref pixels (+ 3 (* 4 (+ x (* y cell))))))
          (setf x0 (min x0 x) y0 (min y0 y) x1 (max x1 x) y1 (max y1 y)))))
    (when (>= x1 0)
      (values x0 y0 (1+ (- x1 x0)) (1+ (- y1 y0))))))

(defun pack-shelves (sizes &key (padding 1))
  "Range des rectangles SIZES ((largeur hauteur) …) par étagères, les plus hauts
d'abord, PADDING pixels entre eux. Renvoie la liste des places (x y), dans
l'ordre de SIZES, puis la largeur et la hauteur de l'atlas."
  (let* ((area (reduce #'+ sizes :key (lambda (s) (* (+ padding (first s)) (+ padding (second s))))))
         (widest (reduce #'max sizes :key #'first :initial-value 1))
         (width (max (+ widest padding) (ceiling (* 1.1 (sqrt area)))))
         (order (sort (loop for i from 0 for size in sizes collect (cons i size))
                      #'> :key #'third))
         (places (make-array (length sizes)))
         (x 0) (y 0) (shelf 0))
    (dolist (entry order)
      (destructuring-bind (i w h) entry
        (when (> (+ x w) width)
          (setf x 0 y (+ y shelf padding) shelf 0))
        (setf (aref places i) (list x y)
              x (+ x w padding)
              shelf (max shelf h))))
    (values (coerce places 'list) width (+ y shelf))))

(defun sprite-packed-description (plan file columns directions cell size voxel-size anchor frames)
  "Le texte du fichier .lisp d'une planche serrée. FRAMES : pour chaque case
(colonne × DIRECTIONS + rangée), (x y largeur hauteur dx dy) : le rectangle de
l'image dans l'atlas, puis sa place dans la case d'origine (CELL pixels de
côté, SIZE × VOXEL-SIZE mètres) ; (0 0 0 0 0 0) pour une case vide. ANCHOR :
le pixel de la case où le sol croise l'axe de rotation du modèle."
  (let ((meters (* size voxel-size)))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (format nil ";; Planche serrée exportée par voxelite : ~a.~%;; Rangées : ~{~a~^, ~}.~%;; :frames : pour la case (colonne × :rows + rangée), (x y largeur hauteur dx dy) :~%;; le rectangle dans l'atlas, puis sa place dans une case de :cell pixels.~%(:file ~s~% :format :packed~% :columns ~d~% :rows ~d~% :cell ~d~% :width ~,3f~% :height ~,3f~% :anchor (~{~d~^ ~})~% :animations (~{~a~^~%              ~})~% :frames #(~{~a~^~%           ~}))~%"
                file (direction-names directions) file columns directions cell meters meters anchor
                (loop for (name nil images ticks first) in plan
                      collect (format nil "(~s ~d ~d ~d)"
                                      (intern (string-upcase (safe-name name)) :keyword)
                                      first (length images) ticks))
                (mapcar (lambda (f) (format nil "(~{~d~^ ~})" f)) frames))))))

(defun export-sprite-sheet (model renderer path &key clips (step 2) (cell 64) (pitch 0)
                                                     (facing :+z) (voxel-size 0.0625)
                                                     (directions *sprite-directions*) pack)
  "Rend MODEL (ses maillages : RENDERER, déjà à jour par VOXEL-RENDERER-SYNC) en
planche de sprites PNG dans PATH, et sa description dans le même nom en .lisp.
CLIPS : noms des clips (tous par défaut) ; STEP : une image de la planche toutes
les STEP images ; CELL : côté d'une case en pixels ; PITCH : degrés au-dessus
de l'horizon ; FACING : :+Z :-Z :+X :-X, l'avant du modèle ; VOXEL-SIZE :
taille d'un voxel en mètres dans le jeu ; DIRECTIONS : 8 ou 16 rangées (tout le
tour) ou 5 (de face à dos par la droite, le jeu fait le reste en miroir) ; PACK :
planche serrée (images rognées, sans doublons, rangées en atlas). Thread
principal (GPU). Renvoie les deux chemins."
  (assert (member directions '(5 8 16)) () "Directions : 5, 8 ou 16, pas ~a." directions)
  (let* ((plan (sprite-plan model :clips clips :step step))
         (columns (sprite-columns plan))
         (sheet-width (* columns cell))
         (sheet-height (* directions cell))
         (sheet (unless pack
                  (make-array (* 4 sheet-width sheet-height) :element-type '(unsigned-byte 8)
                                                             :initial-element 0)))
         (cuts '())                     ; serrée : (colonne rangée x y w h pixels)
         (target (make-instance 'render-target))
         (camera (make-instance 'camera3d))
         (view (make-mat4))
         (pose (make-voxel-pose)))
    (when (and (not pack) (> (max sheet-width sheet-height) 16384))
      (error "Planche de ~d × ~d pixels : trop grande (moins d'images, STEP plus grand ou CELL plus petit)."
             sheet-width sheet-height))
    (multiple-value-bind (cx cy cz size bottom) (sprite-framing model plan :facing facing :pitch pitch
                                                                    :directions directions)
      (unwind-protect
           (progn
             (ensure-render-target target cell cell)
             (dolist (entry plan)
               (destructuring-bind (name clip images ticks first) entry
                 (declare (ignore name ticks))
                 (loop for frame in images
                       for column from first
                       do (voxel-pose-evaluate! pose model clip (frame-time frame))
                          (dotimes (row directions)
                            (multiple-value-bind (bx by bz rx ry rz ux uy uz)
                                (sprite-camera-basis row facing pitch directions)
                              (let ((distance (* 4 size)))
                                (mat4-look-at! view (+ cx (* distance bx)) (+ cy (* distance by))
                                               (+ cz (* distance bz)) cx cy cz 0f0 1f0 0f0))
                              (ortho-view-projection! (camera-view-projection camera) view
                                                      (* -0.5f0 size) (* 0.5f0 size)
                                                      bottom (+ bottom size) 0.1f0 (* 8 size))
                              (begin-3d target 0 0 0 0)
                              (destructuring-bind (lr lu lb) *sprite-light*
                                (let ((shader (use-flat-shader camera
                                                               (+ (* lr rx) (* lu ux) (* lb bx))
                                                               (+ (* lr ry) (* lu uy) (* lb by))
                                                               (+ (* lr rz) (* lu uz) (* lb bz))
                                                               *light* *ambient*)))
                                  (draw-voxel-model shader renderer pose)))
                              (end-3d)
                              (let ((pixels (read-render-target-rgba target)))
                                (if pack
                                    (multiple-value-bind (x y w h) (sprite-trim pixels cell)
                                      (when x
                                        (let ((cut (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
                                          (dotimes (j h)
                                            (replace cut pixels :start1 (* 4 j w)
                                                                :start2 (* 4 (+ x (* (+ y j) cell)))
                                                                :end2 (* 4 (+ x w (* (+ y j) cell)))))
                                          (push (list column row x y w h cut) cuts))))
                                    (dotimes (y cell)
                                      (replace sheet pixels
                                               :start1 (* 4 (+ (* (+ (* row cell) y) sheet-width) (* column cell)))
                                               :start2 (* 4 y cell) :end2 (* 4 (1+ y) cell)))))))))))
        (release-render-target target))
      (let ((description (make-pathname :type "lisp" :defaults path)))
        (ensure-directories-exist path)
        (if pack
            (write-packed-sprites plan path description cuts columns directions cell size bottom voxel-size)
            (progn
              (write-octets (png-octets sheet-width sheet-height sheet) path)
              (with-open-file (out description :direction :output :if-exists :supersede :external-format :utf-8)
                (write-string (sprite-description plan (file-namestring path) columns size voxel-size directions)
                              out))))
        (list (namestring path) (namestring description))))))

(defun write-packed-sprites (plan path description images columns directions cell size bottom voxel-size)
  "Atlas et description d'une planche serrée : IMAGES ((colonne rangée x y w h
pixels) …), les images rognées ; les doublons exacts partagent leur rectangle."
  (let ((unique (make-hash-table :test 'equalp))
        (distinct '()))
    (dolist (image images)
      (let ((key (list (fifth image) (sixth image) (seventh image))))
        (unless (gethash key unique)
          (setf (gethash key unique) image)
          (push image distinct))))
    (setf distinct (nreverse distinct))
    (multiple-value-bind (places width height)
        (pack-shelves (mapcar (lambda (image) (list (fifth image) (sixth image))) distinct))
      (when (> (max width height) 16384)
        (error "Atlas de ~d × ~d pixels : trop grand." width height))
      (let ((atlas (make-array (* 4 (max 1 width) (max 1 height)) :element-type '(unsigned-byte 8)
                                                                   :initial-element 0))
            (where (make-hash-table :test 'eq))
            (frames (make-array (* columns directions) :initial-element '(0 0 0 0 0 0))))
        (loop for image in distinct
              for (ax ay) in places
              do (destructuring-bind (column row x y w h pixels) image
                   (declare (ignore column row x y))
                   (setf (gethash image where) (list ax ay))
                   (dotimes (j h)
                     (replace atlas pixels :start1 (* 4 (+ ax (* (+ ay j) width)))
                                           :start2 (* 4 j w) :end2 (* 4 (1+ j) w)))))
        (dolist (image images)
          (destructuring-bind (column row x y w h pixels) image
            (destructuring-bind (ax ay) (gethash (gethash (list w h pixels) unique) where)
              (setf (aref frames (+ (* column directions) row)) (list ax ay w h x y)))))
        (write-octets (png-octets (max 1 width) (max 1 height) atlas) path)
        (with-open-file (out description :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string (sprite-packed-description
                         plan (file-namestring path) columns directions cell size voxel-size
                         ;; Le sol (hauteur 0 dans la vue) est à -BOTTOM au-dessus du bas de la case.
                         (list (floor cell 2) (round (* cell (/ (+ bottom size) size))))
                         (coerce frames 'list))
                        out))))))

(defun scene-export-sprites (scene &rest options &key name &allow-other-keys)
  "Planche de sprites du document de SCENE dans exports/ (nom : NAME, sinon
celui du fichier), avec les maillages de la scène. OPTIONS : celles de
EXPORT-SPRITE-SHEET. Renvoie les chemins écrits."
  (let* ((doc (scene-document scene))
         (name (or name (if (doc-path doc) (pathname-name (doc-path doc)) "sans-titre"))))
    (ensure-meshes scene)
    (apply #'export-sprite-sheet (doc-model doc) (scene-renderer scene)
           (export-path (format nil "~a-sprites" name) "png")
           (loop for (key value) on options by #'cddr
                 unless (eq key :name) append (list key value)))))
