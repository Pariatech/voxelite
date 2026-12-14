(in-package #:voxelite/tests)

(def-suite sculpt :in :voxelite :description "Sculpture : boule, Adoucir, Chanfreiner.")
(in-suite sculpt)

(defun doc-of-size (w h d)
  (voxelite::make-document :model (voxelite::make-new-model (list w h d))))

(defun fill-box (doc x0 y0 z0 x1 y1 z1 &optional (index 3))
  (voxelite::with-edit (doc "boîte")
    (voxelite::edit-box doc (voxelite::doc-part doc) :set index x0 y0 z0 x1 y1 z1)))

(test ball-sizes
  (loop for (radius count) in '((1 1) (2 19) (3 81) (4 179))
        do (let ((doc (doc-of-size 12 12 12)))
             (voxelite::with-edit (doc "boule")
               (voxelite::edit-ball doc (voxelite::doc-part doc) :place 4 6 6 6 radius))
             (is (= count (voxel-part-count (voxelite::doc-part doc))) "Rayon ~d." radius)))
  ;; Au bord, coupée ; avec la symétrie X, deux boules.
  (let ((doc (doc-of-size 12 12 12)))
    (setf (voxelite::doc-symmetry doc) '(0))
    (voxelite::with-edit (doc "boule")
      (voxelite::edit-ball doc (voxelite::doc-part doc) :place 4 2 6 6 2))
    (is (= 38 (voxel-part-count (voxelite::doc-part doc))))
    (is (= 4 (voxel-part-voxel (voxelite::doc-part doc) 9 6 6)))))

(test smooth-rounds-corners-and-fills-pits
  (let* ((doc (doc-of-size 12 12 12))
         (part (voxelite::doc-part doc)))
    (fill-box doc 2 2 2 9 9 9)
    (voxelite::with-edit (doc "adoucir")
      (is (= 8 (voxelite::edit-sculpt doc part :smooth 0 0 0 11 11 11)) "Les 8 coins, rien d'autre."))
    (is (= 0 (voxel-part-voxel part 2 2 2)))
    (is (= 3 (voxel-part-voxel part 3 2 2)) "Les arêtes restent.")
    (is (= 3 (voxel-part-voxel part 5 9 5)) "Les faces restent."))
  ;; Un creux d'un voxel dans une face se remplit ; une bosse d'un voxel s'en va.
  (let* ((doc (doc-of-size 12 12 12))
         (part (voxelite::doc-part doc)))
    (fill-box doc 0 0 0 11 4 11)
    (voxelite::with-edit (doc "trous")
      (voxelite::doc-set-voxel doc part 3 4 3 0)
      (voxelite::doc-set-voxel doc part 8 5 8 7))
    (voxelite::with-edit (doc "adoucir")
      (voxelite::edit-sculpt doc part :smooth 2 2 2 9 7 9))
    (is (= 3 (voxel-part-voxel part 3 4 3)) "Comblé de la couleur voisine.")
    (is (= 0 (voxel-part-voxel part 8 5 8)) "Bosse retirée.")
    (is (= (* 12 5 12) (voxel-part-count part)))))

(test chamfer-bevels-edges
  ;; Une barre de 6 × 6 le long de X ; dans X de 3 à 8, deux passes : chaque
  ;; arête perd 1 + 2 voxels par tranche (le sol de la pièce compte comme vide).
  (let* ((doc (doc-of-size 12 8 10))
         (part (voxelite::doc-part doc)))
    (fill-box doc 0 0 2 11 5 7)
    (let ((before (voxel-part-count part)))
      (voxelite::with-edit (doc "chanfrein")
        (is (= (* 6 4 3) (voxelite::edit-sculpt doc part :chamfer 3 0 0 8 7 9 :passes 2))))
      (is (= (- before 72) (voxel-part-count part))))
    (is (= 0 (voxel-part-voxel part 5 5 2)))
    (is (= 0 (voxel-part-voxel part 5 4 2)))
    (is (= 0 (voxel-part-voxel part 5 5 3)))
    (is (= 3 (voxel-part-voxel part 5 4 3)) "Biseau à 45° : ce voxel reste.")
    (is (= 3 (voxel-part-voxel part 5 5 4)) "Le milieu de la face reste.")
    (is (= 3 (voxel-part-voxel part 1 5 2)) "Hors de la région, l'arête reste.")))

(test sculpt-selection-is-one-entry
  (let* ((doc (doc-of-size 12 12 12))
         (part (voxelite::doc-part doc)))
    (fill-box doc 2 2 2 9 9 9)
    (setf (voxelite::doc-selection doc) (list 0 0 0 11 11 11))
    (let ((undo (length (voxelite::history-undo (voxelite::doc-history doc)))))
      (voxelite::doc-sculpt-selection doc :chamfer)
      (is (= (1+ undo) (length (voxelite::history-undo (voxelite::doc-history doc))))))
    (is (= 0 (voxel-part-voxel part 3 9 2)))
    (voxelite::doc-undo doc)
    (is (= 512 (voxel-part-count part)))
    (setf (voxelite::doc-selection doc) nil)
    (signals error (voxelite::doc-sculpt-selection doc :smooth))))

(test round-brush-and-sculpt-tools
  (let* ((doc (doc-of-size 12 12 12))
         (part (voxelite::doc-part doc)))
    (setf (voxelite::doc-shape doc) :round (voxelite::doc-brush doc) 2)
    (voxelite::with-edit (doc "rond")
      (voxelite::apply-tool doc :place part 6 6 6))
    (is (= 19 (voxel-part-count part)))
    (is (eq :round (voxelite::brush-shape :smooth :box)))
    (is (eq :select (voxelite::brush-shape :chamfer :select)))
    ;; Adoucir à la souris : la boule de rayon 2 autour de la case. Les huit
    ;; coins de la boule de 19 (diagonales de face) ont 7 voisins pleins.
    (voxelite::with-edit (doc "adoucir")
      (voxelite::apply-tool doc :smooth part 6 6 6))
    (is (< (voxel-part-count part) 19))))
