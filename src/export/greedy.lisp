(in-package #:voxelite)

;;; Maillage glouton pour les exports : les faces visibles d'une pièce, les
;;; faces voisines de même couleur fusionnées en rectangles. Sans occlusion
;;; ambiante (incompatible avec la fusion), dans le repère de la pièce.

(defstruct (quad (:constructor make-quad (corners nx ny nz color)))
  corners          ; quatre (x y z), dans le sens direct vu de l'extérieur
  nx ny nz         ; normale (entiers)
  color)           ; index de palette

(defun greedy-quads (part)
  "Les faces visibles de PART, fusionnées : liste de QUAD."
  (let ((dims (vector (voxel-part-width part) (voxel-part-height part) (voxel-part-depth part)))
        (quads '()))
    (dotimes (d 3)
      (let* ((u (mod (+ d 1) 3)) (v (mod (+ d 2) 3))
             (nu (aref dims u)) (nv (aref dims v))
             (mask (make-array (list nu nv) :element-type '(unsigned-byte 8))))
        (flet ((voxel (a b c)
                 ;; (A B C) le long de d, u, v.
                 (let ((p (make-array 3)))
                   (setf (aref p d) a (aref p u) b (aref p v) c)
                   (voxel-part-voxel part (aref p 0) (aref p 1) (aref p 2))))
               (point (a b c)
                 (let ((p (list 0 0 0)))
                   (setf (nth d p) a (nth u p) b (nth v p) c)
                   p)))
          (dolist (dir '(1 -1))
            (dotimes (s (aref dims d))
              ;; Le masque : la couleur des faces visibles de cette tranche.
              (dotimes (i nu)
                (dotimes (j nv)
                  (let ((c (voxel s i j)))
                    (setf (aref mask i j)
                          (if (and (plusp c) (zerop (voxel (+ s dir) i j))) c 0)))))
              ;; Rectangles gloutons : le plus large, puis le plus haut.
              (let ((plane (if (plusp dir) (1+ s) s)))
                (dotimes (j nv)
                  (dotimes (i nu)
                    (let ((c (aref mask i j)))
                      (unless (zerop c)
                        (let* ((w (loop for k from i below nu while (= c (aref mask k j)) count t))
                               (h (loop for l from j below nv
                                        while (loop for k from i below (+ i w) always (= c (aref mask k l)))
                                        count t)))
                          (loop for l from j below (+ j h)
                                do (loop for k from i below (+ i w) do (setf (aref mask k l) 0)))
                          (let ((corners (list (point plane i j) (point plane (+ i w) j)
                                               (point plane (+ i w) (+ j h)) (point plane i (+ j h))))
                                (n (point dir 0 0)))
                            (push (make-quad (if (plusp dir) corners (reverse corners))
                                             (first n) (second n) (third n) c)
                                  quads)))))))))))))
    (nreverse quads)))
