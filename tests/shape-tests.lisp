(in-package #:voxelite/tests)

(def-suite shapes :in :voxelite :description "Formes, remplissage, symétrie.")
(in-suite shapes)

(defun filled-count (doc)
  (voxel-part-count (voxelite::doc-part doc)))

(defun shape (doc shape action index from &optional (to from) &rest keys)
  (voxelite::with-edit (doc "forme")
    (apply #'voxelite::edit-shape doc (voxelite::doc-part doc) shape action index
           (append from to keys))))

(test box-and-hollow-box
  (let ((doc (small-doc)))
    (shape doc :box :set 3 '(5 1 1) '(1 3 2))   ; coins dans le désordre
    (is (= (* 5 3 2) (filled-count doc)))
    (voxelite::doc-undo doc)
    (is (= 0 (filled-count doc)) "Annuler défait toute la boîte.")
    (shape doc :box :set 3 '(0 0 0) '(4 4 4) :hollow t)
    (is (= (- 125 27) (filled-count doc)))
    (is (= 0 (voxel-at doc 2 2 2)))
    (shape doc :box :set 9 '(-3 -3 -3) '(20 0 20))
    (is (= 64 (count 9 (voxel-part-voxels (voxelite::doc-part doc)))) "Coupée aux bords de la pièce.")))

(test actions
  (let ((doc (small-doc)))
    (shape doc :box :set 3 '(0 0 0) '(1 0 0))
    (shape doc :box :place 4 '(0 0 0) '(3 0 0))
    (is (equal '(3 3 4 4) (loop for x below 4 collect (voxel-at doc x 0 0))) "Poser ne recouvre pas.")
    (shape doc :box :paint 5 '(0 0 0) '(7 0 1))
    (is (= 4 (filled-count doc)) "Peindre ne remplit pas le vide.")
    (is (= 5 (voxel-at doc 2 0 0)))
    (shape doc :box :erase 0 '(1 0 0) '(2 0 0))
    (is (equal '(5 0 0 5) (loop for x below 4 collect (voxel-at doc x 0 0))))))

(test line
  (let ((doc (small-doc)))
    (shape doc :line :set 1 '(0 0 0) '(7 3 0))
    (is (= 8 (filled-count doc)) "Une case par pas de l'axe le plus long.")
    (is (= 1 (voxel-at doc 0 0 0)))
    (is (= 1 (voxel-at doc 7 3 0)))))

(test sphere
  (let ((doc (small-doc)))
    (shape doc :sphere :set 2 '(0 0 0) '(6 6 6))
    (let ((part (voxelite::doc-part doc)))
      (is (= 2 (voxel-at doc 3 3 3)))
      (is (= 2 (voxel-at doc 0 3 3)) "Touche les faces de la boîte.")
      (is (= 0 (voxel-at doc 0 0 0)) "Pas les coins.")
      ;; Symétrique dans les trois axes.
      (is (loop for x below 7 always
                (loop for y below 7 always
                      (loop for z below 7 always
                            (= (voxel-part-voxel part x y z) (voxel-part-voxel part (- 6 x) y z)
                               (voxel-part-voxel part z x y)))))))
    (let ((full (filled-count doc)))
      (voxelite::doc-undo doc)
      (shape doc :sphere :set 2 '(0 0 0) '(6 6 6) :hollow t)
      (is (< 0 (filled-count doc) full))
      (is (= 0 (voxel-at doc 3 3 3)) "Creuse."))))

(test fill
  (let ((doc (small-doc)))
    ;; Un mur en X = 3 sépare la pièce en deux.
    (shape doc :box :set 1 '(3 0 0) '(3 7 7))
    (shape doc :fill :set 2 '(0 0 0))
    (is (= (* 3 8 8) (count 2 (voxel-part-voxels (voxelite::doc-part doc)))) "Arrêté par le mur.")
    (shape doc :fill :set 4 '(5 2 2) '(5 2 2) :axis 1)
    (is (= (* 4 8) (count 4 (voxel-part-voxels (voxelite::doc-part doc)))) "Une couche seulement.")
    (shape doc :fill :paint 6 '(3 0 0))
    (is (= 64 (count 6 (voxel-part-voxels (voxelite::doc-part doc)))) "Le mur entier, en 3D.")))

(test symmetry
  (let ((doc (small-doc)))
    (voxelite::doc-toggle-symmetry doc 0)
    (voxelite::doc-toggle-symmetry doc 2)
    (is (equal '(0 2) (voxelite::doc-symmetry doc)))
    (shape doc :voxel :set 1 '(1 2 0))
    (is (= 4 (filled-count doc)))
    (is (= 1 (voxel-at doc 6 2 7)))
    (is (= 1 (voxel-at doc 1 2 7)))
    (is (= 1 (voxel-at doc 6 2 0)))
    (voxelite::doc-toggle-symmetry doc 2)
    (is (equal '(0) (voxelite::doc-symmetry doc)))
    (shape doc :line :set 2 '(0 5 3) '(3 5 3))
    (is (= 8 (count 2 (voxel-part-voxels (voxelite::doc-part doc)))) "La ligne et son miroir.")
    (voxelite::doc-undo doc)
    (voxelite::doc-undo doc)
    (is (= 0 (filled-count doc)))))

(test revert-edit-for-previews
  (let* ((doc (small-doc)) (part (voxelite::doc-part doc)))
    (voxelite::with-edit (doc "avant") (voxelite::doc-set-voxel doc part 0 0 0 7))
    (voxelite::begin-edit doc "aperçu")
    (voxelite::edit-box doc part :set 3 0 0 0 7 0 0)
    (voxelite::doc-revert-edit doc)
    (is (= 7 (voxel-at doc 0 0 0)))
    (is (= 1 (filled-count doc)))
    (voxelite::edit-box doc part :set 3 0 0 0 1 0 0)
    (is (= 2 (voxelite::doc-edit-change-count doc)))
    (voxelite::end-edit doc)
    (voxelite::doc-undo doc)
    (is (= 7 (voxel-at doc 0 0 0)))
    (is (= 1 (filled-count doc)))))

(test mouse-box-preview-and-thickness
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (setf (voxelite::doc-shape doc) :box (voxelite::doc-color doc) 42)
    ;; Clic sur le sol en (4 0 4), glisser jusqu'en (6 0 5), puis revenir en (5 0 4).
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (let ((stroke (voxelite::begin-stroke doc pick)))
      (voxelite::continue-stroke doc stroke pick matrix 2.5f0 10f0 1.5f0 0f0 -1f0 0f0)
      (is (= 6 (voxel-part-count part)) "Aperçu 3 × 2.")
      (voxelite::continue-stroke doc stroke pick matrix 1.5f0 10f0 0.5f0 0f0 -1f0 0f0)
      (is (= 2 (voxel-part-count part)) "L'aperçu suit la souris, sans traces.")
      (voxelite::stroke-thicken doc stroke 2)
      (is (= 6 (voxel-part-count part)) "La molette épaissit vers le haut.")
      (is (= 42 (voxel-at doc 5 2 4)))
      (voxelite::stroke-thicken doc stroke -5)
      (is (= 2 (voxel-part-count part)) "Pas d'épaisseur négative.")
      (voxelite::end-stroke doc))
    (is (= 1 (length (voxelite::history-undo (voxelite::doc-history doc)))))
    (voxelite::doc-undo doc)
    (is (zerop (voxel-part-count part)))
    ;; Remplissage sur un sol ouvert : rien (pas tout le plan).
    (setf (voxelite::doc-shape doc) :fill)
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (is (null (voxelite::begin-stroke doc pick)))
    (is (zerop (voxel-part-count part)))
    (is (= 0 (length (voxelite::history-undo (voxelite::doc-history doc)))))))

(defun frame (doc y)
  "Un cadre de (1 Y 1) à (5 Y 5), vide au milieu (3 × 3)."
  (shape doc :box :set 7 (list 1 y 1) (list 5 y 5) :hollow t)
  (shape doc :box :erase 0 (list 2 y 2) (list 4 y 4)))

(test mouse-fill-enclosed
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (setf (voxelite::doc-shape doc) :fill (voxelite::doc-color doc) 9)
    ;; Dessus d'un cadre en Y = 3 (le rayon tombe sur le bord, en (1 3 1)) :
    ;; l'intérieur du cadre se remplit, dans sa couche.
    (frame doc 3)
    (is (= 16 (voxel-part-count part)))
    (voxelite::pick-ray pick part matrix -2.5f0 10f0 -2.5f0 0f0 -1f0 0f0)
    (is (eq :voxel (voxelite::pick-kind pick)))
    (voxelite::begin-stroke doc pick)
    (is (= 25 (voxel-part-count part)))
    (is (= 9 (voxel-at doc 3 3 3)))
    (is (zerop (voxel-at doc 3 4 3)) "Pas la couche du dessus.")
    (voxelite::doc-undo doc)
    ;; Flanc intérieur du cadre (le voxel (3 3 1), face +Z) : le plateau aussi.
    (voxelite::pick-ray pick part matrix -0.5f0 3.5f0 0f0 0f0 0f0 -1f0)
    (is (equal '(:voxel 3 3 1 1) (list (voxelite::pick-kind pick) (voxelite::pick-x pick)
                                       (voxelite::pick-y pick) (voxelite::pick-z pick)
                                       (voxelite::pick-nz pick))))
    (voxelite::begin-stroke doc pick)
    (is (= 25 (voxel-part-count part)))
    (is (= 9 (voxel-at doc 3 3 3)))
    (voxelite::doc-undo doc)
    ;; Sol au milieu d'un contour posé au sol : l'intérieur se remplit.
    (shape doc :box :erase 0 '(1 3 1) '(5 3 5))
    (frame doc 0)
    (voxelite::pick-ray pick part matrix -0.5f0 10f0 -0.5f0 0f0 -1f0 0f0)
    (is (eq :floor (voxelite::pick-kind pick)))
    (voxelite::begin-stroke doc pick)
    (is (= 25 (voxel-part-count part)))
    (is (= 9 (voxel-at doc 3 0 3)))))

(test brush-size
  (let* ((doc (small-doc)) (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (setf (voxelite::doc-brush doc) 3 (voxelite::doc-color doc) 5)
    ;; Clic sur le sol en (4 0 4) : un cube 3 × 3 × 3 posé dessus, centré.
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (voxelite::begin-stroke doc pick)
    (voxelite::end-stroke doc)
    (is (= 27 (voxel-part-count part)))
    (is (= 5 (voxel-at doc 3 0 3)))
    (is (= 5 (voxel-at doc 5 2 5)))
    (is (zerop (voxel-at doc 4 3 4)))
    ;; Effacer en 2 × 2 × 2 depuis le dessus : vers l'intérieur.
    (setf (voxelite::doc-tool doc) :erase (voxelite::doc-brush doc) 2)
    (voxelite::pick-ray pick part matrix 0.5f0 10f0 0.5f0 0f0 -1f0 0f0)
    (voxelite::begin-stroke doc pick)
    (voxelite::end-stroke doc)
    (is (= 19 (voxel-part-count part)))
    (is (zerop (voxel-at doc 4 1 4)))
    (is (= 5 (voxel-at doc 4 0 4)) "Deux couches seulement.")))

(test mouse-sphere-is-round
  (let* ((doc (voxelite::make-document :model (voxelite::make-new-model '(16 16 16))))
         (pose (posed doc))
         (pick (voxelite::make-pick))
         (part (voxelite::doc-part doc))
         (matrix (voxel-pose-matrix pose 0)))
    (setf (voxelite::doc-shape doc) :sphere (voxelite::doc-color doc) 2)
    ;; Du sol en (8 0 8) à (12 0 12) : une boule de 5, posée sur le sol.
    (voxelite::pick-ray pick part matrix 0.5f0 20f0 0.5f0 0f0 -1f0 0f0)
    (let ((stroke (voxelite::begin-stroke doc pick)))
      (voxelite::continue-stroke doc stroke pick matrix 4.5f0 20f0 4.5f0 0f0 -1f0 0f0)
      (is (= 2 (voxel-at doc 10 4 10)) "Haute de 5.")
      (is (zerop (voxel-at doc 10 5 10)))
      (voxelite::stroke-thicken doc stroke -2)
      (is (zerop (voxel-at doc 10 4 10)) "La molette l'aplatit.")
      (voxelite::stroke-thicken doc stroke -10)
      (is (= 2 (voxel-at doc 10 0 10)) "Jusqu'à un disque.")
      (voxelite::end-stroke doc))))
