(in-package #:voxelite/tests)

(def-suite edit :in :voxelite :description "Document, historique, visée, outils, fichiers.")
(in-suite edit)

(defun small-doc ()
  (voxelite::make-document :model (voxelite::make-new-model '(8 8 8))))

(defun voxel-at (doc x y z)
  (voxel-part-voxel (voxelite::doc-part doc) x y z))

(test undo-and-redo
  (let* ((doc (small-doc)) (part (voxelite::doc-part doc)))
    (voxelite::with-edit (doc "un")
      (voxelite::doc-set-voxel doc part 1 2 3 5)
      (voxelite::doc-set-voxel doc part 1 2 3 6)   ; deux fois le même voxel
      (voxelite::doc-set-voxel doc part 4 4 4 7))
    (voxelite::with-edit (doc "deux")
      (voxelite::doc-set-voxel doc part 1 2 3 0))
    (voxelite::with-edit (doc "vide"))              ; rien changé : pas d'entrée
    (is (= 2 (length (voxelite::history-undo (voxelite::doc-history doc)))))
    (is (voxelite::doc-modified-p doc))
    (is (string= "deux" (voxelite::doc-undo doc)))
    (is (= 6 (voxel-at doc 1 2 3)))
    (is (string= "un" (voxelite::doc-undo doc)))
    (is (= 0 (voxel-at doc 1 2 3)) "Le premier ancien revient.")
    (is (= 0 (voxel-at doc 4 4 4)))
    (is (null (voxelite::doc-undo doc)))
    (is (string= "un" (voxelite::doc-redo doc)))
    (is (= 6 (voxel-at doc 1 2 3)))
    (is (= 7 (voxel-at doc 4 4 4)))
    ;; Une nouvelle modification vide ce qui restait à rétablir.
    (voxelite::with-edit (doc "trois") (voxelite::doc-set-voxel doc part 0 0 0 9))
    (is (null (voxelite::doc-redo doc)))))

(test edits-need-an-entry
  (let ((doc (small-doc)))
    (signals error (voxelite::doc-set-voxel doc (voxelite::doc-part doc) 0 0 0 1))
    (voxelite::begin-edit doc "a")
    (signals error (voxelite::begin-edit doc "b"))
    (voxelite::end-edit doc)
    (voxelite::with-edit (doc "dehors")
      (is (null (voxelite::doc-set-voxel doc (voxelite::doc-part doc) 9 0 0 1)) "Hors de la pièce : rien."))))

(test palette-changes-are-undone
  (let* ((doc (small-doc))
         (palette (voxel-model-palette (voxelite::doc-model doc)))
         (before (aref palette 10)))
    (voxelite::with-edit (doc "couleur") (voxelite::doc-set-color doc 10 #xff112233))
    (is (= #xff112233 (aref palette 10)))
    (voxelite::doc-undo doc)
    (is (= before (aref palette 10)))))

(test history-is-capped
  (let ((voxelite::*history-byte-limit* 1000)
        (doc (small-doc)))
    (dotimes (i 50)
      (voxelite::with-edit (doc "pas")
        (voxelite::doc-set-voxel doc (voxelite::doc-part doc) (mod i 8) 0 0 (1+ i))))
    (let ((history (voxelite::doc-history doc)))
      (is (< (length (voxelite::history-undo history)) 50))
      (is (<= (voxelite::history-bytes history) 1000)))))

;;; Visée et outils

(defun posed (doc)
  (let ((pose (make-voxel-pose)))
    (voxel-pose-rest! pose (voxelite::doc-model doc))
    pose))

(test pick-voxel-and-floor
  ;; Pièce 8³ décalée de (-4 0 -4) : le voxel (4 0 4) est sous (0.5 y 0.5).
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (is (eq :floor (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)))
    (is (equal '(4 0 4) (multiple-value-list (voxelite::pick-target pick))))
    (setf (voxel-part-voxel part 4 0 4) 3)
    (is (eq :voxel (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)))
    (is (equal '(4 1 4) (multiple-value-list (voxelite::pick-target pick))))
    ;; Hors de la pièce, vers le ciel : rien.
    (is (null (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 1f0 0f0)))
    (is (null (voxelite::pick-ray pick part matrix 50f0 10f0 0.5f0 0f0 -1f0 0f0)))))

(test place-stroke-stays-on-its-plane
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (setf (voxelite::doc-color doc) 42)
    ;; Clic sur le sol en (4 0 4), puis glisser vers (6 0 4) en visant d'en haut.
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (let ((stroke (voxelite::begin-stroke doc pick)))
      (is (not (null stroke)))
      (loop for x in '(1.5f0 2.5f0 2.6f0)
            do (voxelite::continue-stroke doc stroke pick matrix x 10f0 0.5f0 0f0 -1f0 0f0))
      (voxelite::end-stroke doc))
    (is (equal '(42 42 42 0) (loop for x from 4 to 7 collect (voxel-at doc x 0 4))))
    (is (zerop (voxel-at doc 5 1 4)) "Rien d'empilé.")
    (is (= 1 (length (voxelite::history-undo (voxelite::doc-history doc)))) "Un trait, une entrée.")
    (voxelite::doc-undo doc)
    (is (zerop (voxel-part-count part)))))

(test erase-paint-and-eyedropper
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (dotimes (y 3) (setf (voxel-part-voxel part 4 y 4) 9))
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (is (= 9 (voxelite::pick-color doc pick)))
    (is (= 9 (voxelite::doc-color doc)))
    (setf (voxelite::doc-tool doc) :paint (voxelite::doc-color doc) 77)
    (voxelite::begin-stroke doc pick)
    (voxelite::end-stroke doc)
    (is (= 77 (voxel-at doc 4 2 4)))
    (setf (voxelite::doc-tool doc) :erase)
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (let ((stroke (voxelite::begin-stroke doc pick)))
      ;; Le glisser reste dans la couche Y = 2 : le voxel du dessous reste.
      (voxelite::continue-stroke doc stroke pick matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
      (voxelite::end-stroke doc))
    (is (equal '(9 9 0) (loop for y below 3 collect (voxel-at doc 4 y 4))))))

;;; Fichiers

(defun temporary-model-path ()
  (format nil "/private/tmp/voxelite-test-~d.vxl" (random 1000000000)))

(test save-and-open
  (let* ((doc (small-doc)) (path (temporary-model-path)))
    (voxelite::with-edit (doc "a") (voxelite::doc-set-voxel doc (voxelite::doc-part doc) 1 1 1 33))
    (unwind-protect
         (progn
           (is (string= path (voxelite::doc-save doc path)))
           (is (not (voxelite::doc-modified-p doc)))
           (let ((copy (voxelite::open-document path)))
             (is (= 33 (voxel-at copy 1 1 1)))
             (is (string= path (voxelite::doc-path copy)))))
      (uiop:delete-file-if-exists path))))

(test model-paths
  (let ((voxelite::*models-directory* "/models/"))
    (is (string= "/models/robot.vxl" (namestring (voxelite::resolve-model-path "robot"))))
    (is (string= "/a/b.vxl" (namestring (voxelite::resolve-model-path "/a/b.vxl"))))))

(test save-in-a-relative-models-directory
  ;; Le cas de l'éditeur : models/ relatif au dossier courant, sans nom (sans-titre),
  ;; puis enregistrer de nouveau le même document, puis l'ouvrir et l'enregistrer.
  (let* ((directory (format nil "voxelite-test-models-~d/" (random 1000000000)))
         (voxelite::*models-directory* directory)
         (doc (small-doc)))
    (unwind-protect
         (let ((path (voxelite::doc-save doc)))
           (is (uiop:absolute-pathname-p path))
           (is (probe-file path))
           (voxelite::with-edit (doc "a") (voxelite::doc-set-voxel doc (voxelite::doc-part doc) 0 0 0 9))
           (is (string= path (voxelite::doc-save doc)))
           (let ((copy (voxelite::open-document "sans-titre")))
             (is (= 9 (voxel-at copy 0 0 0)))
             (is (string= path (voxelite::doc-save copy)))))
      (uiop:delete-directory-tree (uiop:ensure-absolute-pathname directory (uiop:getcwd))
                                  :validate t :if-does-not-exist :ignore))))

;;; Outils MCP, sans le thread principal

(test slice-text
  (let* ((doc (small-doc)) (part (voxelite::doc-part doc)))
    (setf (voxel-part-voxel part 0 0 0) #x2a
          (voxel-part-voxel part 7 0 7) 1)
    (let ((lines (rest (uiop:split-string (string-right-trim '(#\Newline)
                                                             (voxelite::slice-text part :y 0))
                                          :separator '(#\Newline)))))
      (is (= 8 (length lines)))
      (is (string= "2A.............." (first lines)))
      (is (string= "..............01" (eighth lines))))
    (signals error (voxelite::slice-text part :y 8))))

(test place-stroke-starts-where-it-aims
  "Un clic en biais sur le sol : la deuxième image du trait, souris immobile,
retombe sur la même case."
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (multiple-value-bind (dx dy dz) (vec3-normalize 0.3f0 -1f0 0.45f0)
      (voxelite::pick-ray pick part matrix 0.1f0 6f0 0.1f0 dx dy dz)
      (is (eq :floor (voxelite::pick-kind pick)))
      (let ((stroke (voxelite::begin-stroke doc pick)))
        (voxelite::continue-stroke doc stroke pick matrix 0.1f0 6f0 0.1f0 dx dy dz)
        (voxelite::end-stroke doc)))
    (is (= 1 (voxel-part-count part)))))
