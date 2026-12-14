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

;;; Jonctions en T : le coin d'un rectangle peut tomber au milieu du bord d'un
;;; autre. Dans un moteur qui arrondit les sommets à l'écran (le shader PS1 de
;;; game-kit), le coin et le bord ne tombent pas au même pixel : une fente
;;; s'ouvre. QUAD-POLYGONS ajoute à chaque rectangle, dans l'ordre de ses
;;; coins, les coins des autres posés sur ses bords : les bords voisins ont
;;; alors les mêmes sommets, le maillage est étanche.

(defun quad-polygons (quads)
  "Pour chaque QUAD de QUADS (dans l'ordre), la liste de ses points : ses quatre
coins et, entre eux, les coins des autres rectangles posés sur ses bords."
  (let ((corners (make-hash-table :test 'equal)))
    (dolist (q quads)
      (dolist (c (quad-corners q)) (setf (gethash c corners) t)))
    (mapcar (lambda (q)
              (let ((points (quad-corners q)))
                (loop for (a b) on (append points (list (first points)))
                      while b
                      append (cons a
                                   ;; Le bord suit un axe : les points entiers entre A et B.
                                   (let* ((axis (position-if-not #'zerop (mapcar #'- b a)))
                                          (step (signum (- (nth axis b) (nth axis a)))))
                                     (loop for k = (+ (nth axis a) step) then (+ k step)
                                           until (= k (nth axis b))
                                           for p = (let ((p (copy-list a))) (setf (nth axis p) k) p)
                                           when (gethash p corners) collect p))))))
            quads)))

(defun polygon-triangles (count)
  "Triangles (indices dans le polygone, même sens que ses points) d'un polygone
convexe de COUNT points : deux pour un rectangle seul, sinon en éventail depuis
son centre (indice COUNT), sans triangle aplati par les points alignés."
  (if (= count 4)
      '((0 1 2) (0 2 3))
      (loop for i below count collect (list count i (mod (1+ i) count)))))

(defun polygon-center (points)
  (mapcar (lambda (k) (/ (reduce #'+ points :key (lambda (p) (nth k p))) (length points))) '(0 1 2)))
