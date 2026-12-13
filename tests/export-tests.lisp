(in-package #:voxelite/tests)

(def-suite export :in :voxelite :description "Maillage glouton, PNG, OBJ, glTF.")
(in-suite export)

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun u32-at (octets i)
  (loop for k below 4 sum (ash (aref octets (+ i k)) (* 8 k))))

(defun scratch-path (name)
  (merge-pathnames name (uiop:ensure-directory-pathname
                         (uiop:merge-pathnames* "voxelite-tests/" (uiop:temporary-directory)))))

(test greedy-merges-same-colors
  (let* ((doc (small-doc)) (part (voxelite::doc-part doc)))
    (shape doc :box :set 3 '(0 0 0) '(1 1 1))
    (is (= 6 (length (voxelite::greedy-quads part))) "Un cube 2³ d'une couleur : 6 faces.")
    (setf (voxel-part-voxel part 0 1 0) 4)
    ;; Le dessus, l'avant… se coupent autour du voxel de l'autre couleur.
    (let ((quads (voxelite::greedy-quads part)))
      (is (= 3 (count 4 quads :key #'voxelite::quad-color)) "Le voxel 4, en coin, montre trois faces.")
      (is (> (length quads) 6)))
    ;; Les quads tournent dans le sens direct vu de l'extérieur.
    (dolist (q (voxelite::greedy-quads part))
      (destructuring-bind (a b c d) (voxelite::quad-corners q)
        (declare (ignore d))
        (let ((u (mapcar #'- b a)) (v (mapcar #'- c a)))
          (is (plusp (+ (* (voxelite::quad-nx q) (- (* (second u) (third v)) (* (third u) (second v))))
                        (* (voxelite::quad-ny q) (- (* (third u) (first v)) (* (first u) (third v))))
                        (* (voxelite::quad-nz q) (- (* (first u) (second v)) (* (second u) (first v))))))))))))

(test png-is-well-formed
  (let ((png (voxelite::palette-png (voxel-model-palette (voxelite::doc-model (small-doc))))))
    (is (equalp #(137 80 78 71 13 10 26 10) (subseq png 0 8)))
    (is (string= "IHDR" (map 'string #'code-char (subseq png 12 16))))
    ;; La somme de contrôle de IHDR.
    (is (= (voxelite::crc32 (subseq png 12 29))
           (loop for k below 4 sum (ash (aref png (+ 29 k)) (* 8 (- 3 k))))))
    (is (string= "IEND" (map 'string #'code-char (subseq png (- (length png) 8) (- (length png) 4)))))))

(test obj-export
  (let* ((doc (small-doc))
         (path (scratch-path "modele.obj")))
    (shape doc :box :set 3 '(0 0 0) '(1 1 1))
    (voxelite::doc-add-part doc :name "tête" :size '(2 2 2) :parent 0 :offset '(0 2 0))
    (voxelite::with-edit (doc "t") (voxelite::doc-set-voxel doc (voxelite::doc-part doc) 0 0 0 5))
    (let* ((files (voxelite::export-obj (voxelite::doc-model doc) path :scale 0.5))
           (lines (uiop:read-file-lines path)))
      (is (= 3 (length files)))
      (is (every #'probe-file files))
      (is (= 2 (count-if (lambda (l) (uiop:string-prefix-p "o " l)) lines)))
      (is (= (* 4 (+ 6 6)) (count-if (lambda (l) (uiop:string-prefix-p "v " l)) lines)))
      (is (= 12 (count-if (lambda (l) (uiop:string-prefix-p "f " l)) lines)))
      ;; Le voxel de la tête, en (0 2 0) du corps décalé de (-4 0 -4), à l'échelle 0.5.
      (is (find "v -2.000000 1.000000 -2.000000" lines :test #'string=))
      (is (search "map_Kd modele-palette.png" (uiop:read-file-string (second files)))))))

(test gltf-export
  (let* ((doc (small-doc))
         (path (scratch-path "modele.glb")))
    (shape doc :box :set 3 '(0 0 0) '(1 1 1))
    (voxelite::doc-set-part-pivot doc 0 1 0 1)
    (voxelite::doc-add-part doc :name "tête" :size '(2 2 2) :parent 0 :offset '(0 2 0))
    (voxelite::doc-set-part-pivot doc 1 1 0 1)
    (voxelite::doc-add-part doc :name "vide" :size '(2 2 2))
    (voxelite::with-edit (doc "t") (voxelite::doc-set-voxel doc (voxelite::doc-part doc 1) 0 0 0 5))
    (voxelite::export-gltf (voxelite::doc-model doc) path)
    (let* ((glb (read-octets path))
           (json-length (u32-at glb 12))
           (json (yason:parse (sb-ext:octets-to-string (subseq glb 20 (+ 20 json-length))
                                                       :external-format :utf-8)))
           (bin-start (+ 20 json-length))
           (bin-length (u32-at glb bin-start)))
      (is (= #x46546c67 (u32-at glb 0)) "glTF")
      (is (= (length glb) (u32-at glb 8)))
      (is (= #x004e4942 (u32-at glb (+ bin-start 4))) "BIN")
      ;; Le morceau BIN est complété à 4 octets : 3 de plus que le tampon au plus.
      (is (<= 0 (- bin-length (gethash "byteLength" (first (gethash "buffers" json)))) 3))
      (let ((nodes (gethash "nodes" json)))
        (is (= 3 (length nodes)))
        (is (equal '(0 2) (gethash "nodes" (first (gethash "scenes" json)))) "Deux racines.")
        (is (equal '(1) (gethash "children" (first nodes))))
        (is (null (gethash "mesh" (third nodes))) "Pièce vide : pas de maillage.")
        (is (= 2 (length (gethash "meshes" json))))
        ;; Le corps : décalage (-4 0 -4) + pivot (1 0 1). La tête : (0 2 0) + (1 0 1) − (1 0 1).
        (is (equalp '(-3 0 -3) (mapcar #'round (gethash "translation" (first nodes)))))
        (is (equalp '(0 2 0) (mapcar #'round (gethash "translation" (second nodes))))))
      ;; Toutes les vues tiennent dans le tampon.
      (dolist (view (gethash "bufferViews" json))
        (is (<= (+ (gethash "byteOffset" view) (gethash "byteLength" view)) bin-length)))
      (dolist (accessor (gethash "accessors" json))
        (let ((view (nth (gethash "bufferView" accessor) (gethash "bufferViews" json))))
          (is (= (gethash "byteLength" view)
                 (* 4 (gethash "count" accessor)
                    (cdr (assoc (gethash "type" accessor) '(("SCALAR" . 1) ("VEC2" . 2) ("VEC3" . 3))
                                :test #'string=))))))))))
