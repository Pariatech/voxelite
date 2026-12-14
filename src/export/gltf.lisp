(in-package #:voxelite)

;;; Export glTF 2.0 binaire (.glb) : un nœud par pièce, la hiérarchie des
;;; pièces gardée. L'origine d'un nœud est le pivot de sa pièce, pour que ses
;;; rotations (pose de repos, puis animation) tournent autour du pivot :
;;; - translation du nœud = décalage + pivot − pivot du parent ;
;;; - rotation du nœud = rotation de repos ;
;;; - sommets du maillage = coordonnées de la pièce (en blocs : voxel / finesse) − pivot.
;;; On retrouve ainsi le placement de game-kit : R·(P − pivot) + pivot + décalage.
;;; Un maillage glouton par pièce non vide, une matière dont la couleur de base
;;; est la texture palette (256 × 1, filtrage au plus proche), dans le fichier.
;;; SCALE : taille d'un voxel. Les pièces cachées sont exportées, cachées
;;; seulement dans l'éditeur.
;;; Chaque clip devient une animation : par pièce animée, deux canaux
;;; (translation et rotation du nœud) qui partagent les mêmes temps. Une piste
;;; toute linéaire (ou toute en paliers) garde ses clés, en LINEAR (ou STEP) ;
;;; une clé est ajoutée en 0 et à la fin du clip s'il n'y en a pas, pour que
;;; l'animation dure tout le clip. Une piste qui mêle les modes, ou en a de
;;; doux (que glTF ne connaît pas), est échantillonnée à chaque image
;;; (*ANIMATION-FPS*), en LINEAR, avec un échantillon juste avant chaque fin de
;;; palier. La boucle va dans « extras ».

(defparameter *step-epsilon* 1f-3 "Avance, en secondes, de l'échantillon qui termine un palier.")

(defun track-export-samples (track duration)
  "Échantillons d'une piste pour glTF : l'interpolation (\"LINEAR\" ou \"STEP\")
et une liste de (temps dx dy dz qx qy qz qw)."
  (let* ((keys (coerce (voxel-track-keys track) 'list))
         (modes (remove-duplicates (mapcar #'voxel-key-interpolation (butlast keys))))
         (q (make-quat)))
    (flet ((sample (time)
             (multiple-value-bind (x y z) (voxel-track-sample track (float time 1f0) q)
               (list* (float time 1f0) x y z (coerce q 'list))))
           (key-sample (time key)
             (list* (float time 1f0) (voxel-key-x key) (voxel-key-y key) (voxel-key-z key)
                    (coerce (voxel-key-rotation key) 'list))))
      (if (or (null modes) (equal modes '(:linear)) (equal modes '(:step)))
          (values (if (equal modes '(:step)) "STEP" "LINEAR")
                  (append (and (plusp (voxel-key-time (first keys)))
                               (list (key-sample 0f0 (first keys))))
                          (mapcar (lambda (k) (key-sample (voxel-key-time k) k)) keys)
                          (and (< (voxel-key-time (car (last keys))) duration)
                               (list (key-sample duration (car (last keys)))))))
          (let ((times (loop for f from 0 to (max 1 (time-frame duration))
                             collect (min duration (frame-time f)))))
            ;; Fin d'un palier : la valeur d'avant tient jusqu'à juste avant la clé.
            (loop for (a b) on keys
                  when (and b (eq (voxel-key-interpolation a) :step))
                    do (push (- (voxel-key-time b) *step-epsilon*) times))
            (values "LINEAR"
                    (mapcar #'sample (remove-duplicates (sort times #'<)
                                                        :test (lambda (u v) (< (abs (- u v)) 1f-5))))))))))

(defun float-octets (values)
  "Les flottants VALUES en float32 petit-boutiste."
  (let ((out (make-array (* 4 (length values)) :element-type '(unsigned-byte 8))))
    (loop for v in values
          for i from 0 by 4
          do (let ((bits (ldb (byte 32 0) (sb-kernel:single-float-bits (float v 1f0)))))
               (dotimes (k 4) (setf (aref out (+ i k)) (ldb (byte 8 (* 8 k)) bits)))))
    out))

(defun u32-octets (values)
  (let ((out (make-array (* 4 (length values)) :element-type '(unsigned-byte 8))))
    (loop for v in values
          for i from 0 by 4
          do (dotimes (k 4) (setf (aref out (+ i k)) (ldb (byte 8 (* 8 k)) v))))
    out))

(defun u32-le (n) (u32-octets (list n)))

(defun pad-octets (octets multiple &optional (fill 0))
  (let ((extra (mod (- (length octets)) multiple)))
    (if (zerop extra)
        octets
        (concat-octets octets (make-array extra :element-type '(unsigned-byte 8) :initial-element fill)))))

(defun part-mesh-data (part scale)
  "Sommets du maillage glouton de PART, relatifs à son pivot et mis à l'échelle :
positions, normales, coordonnées de texture (listes à plat), indices, et les
bornes des positions (min max, listes de 3)."
  (let ((px (voxel-part-pivot-x part)) (py (voxel-part-pivot-y part)) (pz (voxel-part-pivot-z part))
        (k (/ 1f0 (voxel-part-resolution part)))  ; voxels → blocs
        (positions '()) (normals '()) (uvs '()) (indices '())
        (lo (list most-positive-single-float most-positive-single-float most-positive-single-float))
        (hi (list most-negative-single-float most-negative-single-float most-negative-single-float))
        (n 0))
    (let ((quads (greedy-quads part)))
      (loop for q in quads
            for polygon in (quad-polygons quads)
            for count = (length polygon)
            do (dolist (c (if (= count 4) polygon (append polygon (list (polygon-center polygon)))))
                 (let ((p (list (* scale (- (* k (first c)) px)) (* scale (- (* k (second c)) py))
                                (* scale (- (* k (third c)) pz)))))
                   (setf lo (mapcar #'min lo p) hi (mapcar #'max hi p))
                   (push p positions))
                 (push (list (quad-nx q) (quad-ny q) (quad-nz q)) normals)
                 (push (list (palette-u (quad-color q)) 0.5d0) uvs))
               ;; Les triangles, retournés : sens direct vu de l'extérieur.
               (dolist (triangle (polygon-triangles count))
                 (destructuring-bind (a b c) triangle
                   (setf indices (list* (+ n c) (+ n b) (+ n a) indices))))
               (incf n (if (= count 4) 4 (1+ count)))))
    (values (apply #'append (nreverse positions)) (apply #'append (nreverse normals))
            (apply #'append (nreverse uvs)) (nreverse indices) lo hi)))

(defun export-gltf (model path &key (scale 1))
  "Écrit MODEL en glTF binaire (.glb) dans PATH. Renvoie le chemin."
  (let* ((scale (float scale 1f0))
         (parts (voxel-model-parts model))
         (bin (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (buffer-views '()) (accessors '()) (meshes '()) (nodes '()))
    (labels ((add-view (octets &optional target)
               ;; Chaque vue commence sur 4 octets.
               (loop while (plusp (mod (length bin) 4)) do (vector-push-extend 0 bin))
               (let ((offset (length bin)))
                 (loop for o across octets do (vector-push-extend o bin))
                 (push (apply #'ht "buffer" 0 "byteOffset" offset "byteLength" (length octets)
                              (and target (list "target" target)))
                       buffer-views)
                 (1- (length buffer-views))))
             (add-accessor (view component count type &rest more)
               (push (apply #'ht "bufferView" view "componentType" component "count" count "type" type more)
                     accessors)
               (1- (length accessors))))
      ;; Les maillages.
      (let ((mesh-of (make-array (length parts) :initial-element nil)))
        (loop for part across parts
              for i from 0
              do (multiple-value-bind (positions normals uvs indices lo hi) (part-mesh-data part scale)
                   (when indices
                     (let* ((count (/ (length positions) 3))
                            (position (add-accessor (add-view (float-octets positions) 34962) 5126 count "VEC3"
                                                    "min" lo "max" hi))
                            (normal (add-accessor (add-view (float-octets normals) 34962) 5126 count "VEC3"))
                            (uv (add-accessor (add-view (float-octets uvs) 34962) 5126 count "VEC2"))
                            (index (add-accessor (add-view (u32-octets indices) 34963) 5125
                                                 (length indices) "SCALAR")))
                       (push (ht "name" (voxel-part-name part)
                                 "primitives" (list (ht "attributes" (ht "POSITION" position "NORMAL" normal
                                                                         "TEXCOORD_0" uv)
                                                        "indices" index "material" 0)))
                             meshes)
                       (setf (aref mesh-of i) (1- (length meshes)))))))
        ;; Les nœuds, dans l'ordre des pièces (un nœud par pièce, même vide).
        (loop for part across parts
              for i from 0
              for parent = (voxel-part-parent part)
              for parent-part = (and (>= parent 0) (aref parts parent))
              for children = (loop for j from 0 below (length parts)
                                   when (= i (voxel-part-parent (aref parts j))) collect j)
              do (flet ((pivot-of (p axis)
                          (if p (ecase axis
                                  (0 (voxel-part-pivot-x p)) (1 (voxel-part-pivot-y p)) (2 (voxel-part-pivot-z p)))
                              0f0)))
                   (push (apply #'ht "name" (voxel-part-name part)
                                "translation"
                                (list (* scale (- (+ (voxel-part-offset-x part) (pivot-of part 0)) (pivot-of parent-part 0)))
                                      (* scale (- (+ (voxel-part-offset-y part) (pivot-of part 1)) (pivot-of parent-part 1)))
                                      (* scale (- (+ (voxel-part-offset-z part) (pivot-of part 2)) (pivot-of parent-part 2))))
                                "rotation" (coerce (voxel-part-rotation part) 'list)
                                (append (and children (list "children" children))
                                        (and (aref mesh-of i) (list "mesh" (aref mesh-of i)))))
                         nodes))))
      ;; Les animations.
      (let ((animations '()))
        (loop for clip across (voxel-model-clips model)
              do (let ((channels '()) (samplers '()))
                   (loop for track across (voxel-clip-tracks clip)
                         for node = (position (voxel-track-part track) parts
                                              :key #'voxel-part-name :test #'string=)
                         when node
                           do (let* ((part (aref parts node))
                                     (parent (voxel-part-parent part))
                                     (parent-part (and (>= parent 0) (aref parts parent)))
                                     (duration (voxel-clip-duration clip))
                                     (interpolation nil)
                                     (samples (multiple-value-bind (mode list) (track-export-samples track duration)
                                                (setf interpolation mode)
                                                list))
                                     (times (mapcar #'first samples))
                                     (base (list (- (+ (voxel-part-offset-x part) (voxel-part-pivot-x part))
                                                    (if parent-part (voxel-part-pivot-x parent-part) 0f0))
                                                 (- (+ (voxel-part-offset-y part) (voxel-part-pivot-y part))
                                                    (if parent-part (voxel-part-pivot-y parent-part) 0f0))
                                                 (- (+ (voxel-part-offset-z part) (voxel-part-pivot-z part))
                                                    (if parent-part (voxel-part-pivot-z parent-part) 0f0))))
                                     (input (add-accessor (add-view (float-octets times)) 5126 (length times)
                                                          "SCALAR" "min" (list (first times))
                                                          "max" (list (car (last times)))))
                                     (translation
                                       (add-accessor (add-view (float-octets
                                                                (loop for (nil x y z) in samples
                                                                      append (list (* scale (+ (first base) x))
                                                                                   (* scale (+ (second base) y))
                                                                                   (* scale (+ (third base) z))))))
                                                     5126 (length times) "VEC3"))
                                     (rotation
                                       (add-accessor (add-view (float-octets
                                                                (loop for sample in samples
                                                                      append (nthcdr 4 sample))))
                                                     5126 (length times) "VEC4")))
                                (push (ht "input" input "output" translation "interpolation" interpolation) samplers)
                                (push (ht "sampler" (1- (length samplers))
                                          "target" (ht "node" node "path" "translation"))
                                      channels)
                                (push (ht "input" input "output" rotation "interpolation" interpolation) samplers)
                                (push (ht "sampler" (1- (length samplers))
                                          "target" (ht "node" node "path" "rotation"))
                                      channels)))
                   (when channels
                     (push (ht "name" (voxel-clip-name clip)
                               "channels" (reverse channels)
                               "samplers" (reverse samplers)
                               "extras" (ht "loop" (json-value (voxel-clip-loop-p clip))
                                            "duration" (voxel-clip-duration clip)))
                           animations))))
        (setf animations (reverse animations))
      ;; La texture palette.
      (let ((image-view (add-view (palette-png (voxel-model-palette model)))))
        (let* ((json (ht "asset" (ht "version" "2.0" "generator" "voxelite")
                         "scene" 0
                         "scenes" (list (ht "nodes" (loop for part across parts for i from 0
                                                         when (minusp (voxel-part-parent part)) collect i)))
                         "nodes" (reverse nodes)
                         "meshes" (reverse meshes)
                         "materials" (list (ht "name" "palette"
                                               "pbrMetallicRoughness"
                                               (ht "baseColorTexture" (ht "index" 0)
                                                   "metallicFactor" 0 "roughnessFactor" 1)))
                         "textures" (list (ht "sampler" 0 "source" 0))
                         "samplers" (list (ht "magFilter" 9728 "minFilter" 9728 "wrapS" 33071 "wrapT" 33071))
                         "images" (list (ht "bufferView" image-view "mimeType" "image/png"))
                         "accessors" (reverse accessors)
                         "bufferViews" (reverse buffer-views)
                         "buffers" (list (ht "byteLength" (length bin)))))
               (json (progn (when animations (setf (gethash "animations" json) animations))
                            json))
               (json-octets (pad-octets (sb-ext:string-to-octets
                                         (with-output-to-string (s) (yason:encode json s))
                                         :external-format :utf-8)
                                        4 32))
               (bin-octets (pad-octets (coerce bin '(vector (unsigned-byte 8))) 4))
               (total (+ 12 8 (length json-octets) 8 (length bin-octets))))
          (write-octets (concat-octets (u32-le #x46546c67) (u32-le 2) (u32-le total)
                                       (u32-le (length json-octets)) (u32-le #x4e4f534a) json-octets
                                       (u32-le (length bin-octets)) (u32-le #x004e4942) bin-octets)
                        path)))))
    (namestring path)))

(defun doc-export (doc format &optional name (scale 1))
  "Exporte le modèle du document en FORMAT (:OBJ ou :GLTF) dans exports/ (nom :
celui du fichier, sinon sans-titre). Renvoie les chemins écrits."
  (let* ((name (or name (if (doc-path doc) (pathname-name (doc-path doc)) "sans-titre")))
         (model (doc-model doc)))
    (ecase format
      (:obj (export-obj model (export-path name "obj") :scale scale))
      (:gltf (list (export-gltf model (export-path name "glb") :scale scale))))))
