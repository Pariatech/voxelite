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

(test sprite-sheet-plan-and-framing
  (let* ((doc (arm-doc))
         (model (voxelite::doc-model doc)))
    ;; Sans clip : une image de repos.
    (is (equal '(("repos" nil (0) 5 0)) (voxelite::sprite-plan model)))
    (voxelite::doc-add-clip doc :name "marche" :frames 24 :loop t)
    (voxelite::doc-add-clip doc :name "mort" :frames 10 :loop nil)
    (let ((plan (voxelite::sprite-plan model :step 4)))
      (is (equal '("marche" "mort") (mapcar #'first plan)))
      (is (equal '(0 4 8 12 16 20) (third (first plan))) "Une boucle ne répète pas sa première image.")
      (is (equal '(0 4 8 10) (third (second plan))) "Sans boucle : la dernière image en plus.")
      (is (= 10 (fourth (first plan))) "4 images à 24/s : 10 images de jeu à 60/s.")
      (is (= 6 (fifth (second plan))))
      (is (= 10 (voxelite::sprite-columns plan)))
      (let ((text (voxelite::sprite-description plan "a.png" 10 16 0.0625)))
        (is (search ":columns 10" text))
        (is (search "(:MARCHE 0 6 10)" text))
        (is (search ":width 1.000" text))
        (is (search ":rows 8" text) "Par défaut, 8 directions : pas de miroir.")
        (is (search "trois quarts gauche" text)))
      (let ((text (voxelite::sprite-description plan "a.png" 10 16 0.0625 5)))
        (is (search ":rows 5" text))
        (is (not (search "gauche" text)))))
    ;; Cadrage : le corps 8³ et le bras (x de 8 à 10) ; centre au sol, sur l'axe.
    (multiple-value-bind (cx cy cz size bottom)
        (voxelite::sprite-framing model (voxelite::sprite-plan model :clips '("marche")) :margin 0)
      (is (equal '(1.0 0.0 0.0) (list cx cy cz)))
      (is (< (abs bottom) 1e-5) "De face : le sol au bas de la case.")
      ;; De côté (rangée 2), la largeur vue est la profondeur 8 ; de face, 10 ;
      ;; en trois quarts, la diagonale : (10 + 8) / √2 ≈ 12,7.
      (is (< 12.6 size 12.8)))
    ;; Les directions : rangée 0 de face (caméra vers +Z), 2 à la droite du modèle (-X).
    (is (every (lambda (a b) (< (abs (- a b)) 1e-5))
               '(0 0 1) (multiple-value-list (voxelite::sprite-camera-basis 0 :+z 0))))
    (multiple-value-bind (bx by bz rx) (voxelite::sprite-camera-basis 2 :+z 0)
      (is (< (abs (- bx -1)) 1e-5))
      (is (< (abs by) 1e-5))
      (is (< (abs bz) 1e-5))
      (is (< (abs (- rx 0)) 1e-5)))))

(test exported-mesh-is-watertight
  ;; Une dalle 4 × 2 × 3, une case d'une autre couleur au milieu du dessus et
  ;; un voxel posé dessus : les rectangles gloutons ont des jonctions en T.
  (let* ((doc (voxelite::make-document :model (voxelite::make-new-model '(4 3 3))))
         (part (voxelite::doc-part doc)))
    (voxelite::with-edit (doc "dalle")
      (voxelite::edit-box doc part :set 5 0 0 0 3 1 2)
      (voxelite::doc-set-voxel doc part 1 1 1 9)
      (voxelite::doc-set-voxel doc part 2 2 1 7))
    (multiple-value-bind (positions normals uvs indices) (voxelite::part-mesh-data part 1)
      (declare (ignore normals uvs))
      (let ((points (coerce positions 'vector))
            (edges (make-hash-table :test 'equal)))
        (flet ((point (i) (list (aref points (* 3 i)) (aref points (+ 1 (* 3 i)))
                                (aref points (+ 2 (* 3 i))))))
          ;; Chaque arête orientée une fois, et son inverse une fois.
          (loop for (a b c) on indices by #'cdddr
                do (loop for (p q) in (list (list a b) (list b c) (list c a))
                         do (incf (gethash (list (point p) (point q)) edges 0))))
          (is (plusp (hash-table-count edges)))
          (is (loop for (p q) being the hash-keys of edges using (hash-value count)
                    always (and (= 1 count) (eql 1 (gethash (list q p) edges))))
              "Étanche : chaque arête est partagée par deux triangles en sens opposés."))))
    ;; Sans la correction, les quatre coins seuls laissent des jonctions en T.
    (let* ((quads (voxelite::greedy-quads part))
           (polygons (voxelite::quad-polygons quads)))
      (is (some (lambda (polygon) (> (length polygon) 4)) polygons)))))
