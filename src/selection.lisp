(in-package #:voxelite)

;;; Sélection et presse-papiers.
;;;
;;; La sélection est une boîte de voxels de la pièce active (DOC-SELECTION).
;;; La déplacer, la tourner ou la retourner la soulève : ses voxels passent
;;; dans une sélection flottante (FLOATING, document.lisp), la boîte d'origine
;;; est vidée, et les voxels sont reposés à chaque changement dans une entrée
;;; d'historique ouverte, défaite puis refaite. Tant qu'elle flotte, elle
;;; traverse les autres voxels sans les abîmer ; elle est posée (une entrée
;;; d'historique) par Entrée, un clic, une autre modification, annuler ou
;;; enregistrer. Les cases vides de la sélection ne recouvrent rien.
;;;
;;; Le presse-papiers (*CLIPBOARD*) est partagé entre les documents : copier,
;;; couper, coller (le collage flotte aussi).
;;;
;;; La symétrie ne s'applique pas à la sélection.

(defvar *clipboard* nil "Voxels copiés : un FLOATING sans source, ou NIL.")

(defun clamp-box (part x0 y0 z0 x1 y1 z1)
  "La boîte (dans n'importe quel ordre) coupée aux limites de PART : liste
(x0 y0 z0 x1 y1 z1) triée, ou NIL si elle est hors de la pièce."
  (multiple-value-bind (x0 x1) (order x0 x1)
    (multiple-value-bind (y0 y1) (order y0 y1)
      (multiple-value-bind (z0 z1) (order z0 z1)
        (let ((box (list (max x0 0) (max y0 0) (max z0 0)
                         (min x1 (1- (voxel-part-width part)))
                         (min y1 (1- (voxel-part-height part)))
                         (min z1 (1- (voxel-part-depth part))))))
          (destructuring-bind (a b c d e f) box
            (when (and (<= a d) (<= b e) (<= c f)) box)))))))

(defun doc-select (doc x0 y0 z0 x1 y1 z1)
  "Sélectionne la boîte (coupée à la pièce active). Renvoie la sélection."
  (doc-commit-floating doc)
  (setf (doc-selection doc) (clamp-box (doc-part doc) x0 y0 z0 x1 y1 z1)))

(defun doc-set-active-part (doc index)
  "La pièce INDEX (modulo le nombre de pièces) devient active ; la sélection,
propre à une pièce, est posée puis oubliée. Renvoie l'index."
  (doc-deselect doc)
  (setf (doc-active-part doc) (mod index (voxel-model-part-count (doc-model doc)))))

(defun doc-select-all (doc)
  (let ((part (doc-part doc)))
    (doc-select doc 0 0 0 (1- (voxel-part-width part)) (1- (voxel-part-height part))
                (1- (voxel-part-depth part)))))

(defun doc-deselect (doc)
  (doc-commit-floating doc)
  (setf (doc-selection doc) nil))

(defun copy-box (part box)
  "Les voxels de la boîte BOX de PART, dans un FLOATING sans source placé à son coin."
  (destructuring-bind (x0 y0 z0 x1 y1 z1) box
    (let* ((w (1+ (- x1 x0))) (h (1+ (- y1 y0))) (d (1+ (- z1 z0)))
           (voxels (make-array (* w h d) :element-type '(unsigned-byte 8))))
      (dotimes (y h)
        (dotimes (z d)
          (dotimes (x w)
            (setf (aref voxels (+ x (* w (+ z (* d y)))))
                  (voxel-part-voxel part (+ x0 x) (+ y0 y) (+ z0 z))))))
      (make-instance 'floating :voxels voxels :width w :height h :depth d :x x0 :y y0 :z z0))))

(defun copy-floating (floating &key x y z source)
  (make-instance 'floating :voxels (copy-seq (floating-voxels floating))
                           :width (floating-width floating) :height (floating-height floating)
                           :depth (floating-depth floating)
                           :x (or x (floating-x floating)) :y (or y (floating-y floating))
                           :z (or z (floating-z floating)) :source source))

(defun floating-box (floating)
  (let ((x (floating-x floating)) (y (floating-y floating)) (z (floating-z floating)))
    (list x y z (+ x (floating-width floating) -1) (+ y (floating-height floating) -1)
          (+ z (floating-depth floating) -1))))

(defun floating-redraw (doc)
  "Refait l'entrée en cours : vide la source, pose les voxels flottants."
  (let ((floating (doc-floating doc))
        (part (doc-part doc)))
    (doc-revert-edit doc)
    (when (floating-source floating)
      (destructuring-bind (x0 y0 z0 x1 y1 z1) (floating-source floating)
        (loop for y from y0 to y1
              do (loop for z from z0 to z1
                       do (loop for x from x0 to x1
                                do (doc-set-voxel doc part x y z 0))))))
    (let ((w (floating-width floating)) (d (floating-depth floating))
          (voxels (floating-voxels floating)))
      (dotimes (y (floating-height floating))
        (dotimes (z d)
          (dotimes (x w)
            (let ((index (aref voxels (+ x (* w (+ z (* d y)))))))
              (unless (zerop index)
                (doc-set-voxel doc part (+ (floating-x floating) x) (+ (floating-y floating) y)
                               (+ (floating-z floating) z) index)))))))
    (setf (doc-selection doc) (floating-box floating))))

(defun start-floating (doc floating label)
  "Fait flotter FLOATING dans une nouvelle entrée LABEL."
  (begin-edit doc label)
  (setf (doc-floating doc) floating)
  (floating-redraw doc)
  floating)

(defun doc-lift (doc)
  "Soulève la sélection (si elle ne flotte pas déjà). Renvoie le FLOATING, ou
NIL sans sélection."
  (or (doc-floating doc)
      (let ((box (doc-selection doc)))
        (when box
          (let ((floating (copy-box (doc-part doc) box)))
            (start-floating doc (copy-floating floating :source box) "Déplacer la sélection"))))))

(defun doc-move-selection (doc dx dy dz)
  "Déplace la sélection de (DX DY DZ) cases. Renvoie vrai s'il y en a une."
  (let ((floating (doc-lift doc)))
    (when floating
      (incf (floating-x floating) dx)
      (incf (floating-y floating) dy)
      (incf (floating-z floating) dz)
      (floating-redraw doc)
      t)))

(defun transform-floating (floating new-w new-h new-d mapping)
  "Remplace les voxels de FLOATING par ceux d'une boîte NEW-W × NEW-H × NEW-D ;
MAPPING (x y z) → nouvelles coordonnées."
  (let ((w (floating-width floating)) (d (floating-depth floating))
        (old (floating-voxels floating))
        (new (make-array (* new-w new-h new-d) :element-type '(unsigned-byte 8))))
    (dotimes (y (floating-height floating))
      (dotimes (z d)
        (dotimes (x w)
          (multiple-value-bind (nx ny nz) (funcall mapping x y z)
            (setf (aref new (+ nx (* new-w (+ nz (* new-d ny)))))
                  (aref old (+ x (* w (+ z (* d y))))))))))
    ;; Garde le centre de la boîte (à une case près).
    (incf (floating-x floating) (floor (- w new-w) 2))
    (incf (floating-y floating) (floor (- (floating-height floating) new-h) 2))
    (incf (floating-z floating) (floor (- d new-d) 2))
    (setf (floating-voxels floating) new
          (floating-width floating) new-w (floating-height floating) new-h
          (floating-depth floating) new-d)
    floating))

(defun doc-rotate-selection (doc axis &optional (turns 1))
  "Tourne la sélection de TURNS quarts de tour autour de AXIS (0 X, 1 Y, 2 Z),
sens direct (de Y vers Z autour de X, de Z vers X autour de Y, de X vers Y
autour de Z). Renvoie vrai s'il y a une sélection."
  (let ((floating (doc-lift doc)))
    (when floating
      (dotimes (i (mod turns 4))
        (let ((w (floating-width floating)) (h (floating-height floating)) (d (floating-depth floating)))
          (ecase axis
            (0 (transform-floating floating w d h (lambda (x y z) (values x (- d 1 z) y))))
            (1 (transform-floating floating d h w (lambda (x y z) (values z y (- w 1 x)))))
            (2 (transform-floating floating h w d (lambda (x y z) (values (- h 1 y) x z)))))))
      (floating-redraw doc)
      t)))

(defun doc-flip-selection (doc axis)
  "Retourne la sélection le long de AXIS. Renvoie vrai s'il y a une sélection."
  (let ((floating (doc-lift doc)))
    (when floating
      (let ((w (floating-width floating)) (h (floating-height floating)) (d (floating-depth floating)))
        (transform-floating floating w h d
                            (ecase axis
                              (0 (lambda (x y z) (values (- w 1 x) y z)))
                              (1 (lambda (x y z) (values x (- h 1 y) z)))
                              (2 (lambda (x y z) (values x y (- d 1 z))))))
        (floating-redraw doc)
        t))))

(defun doc-copy (doc)
  "Copie la sélection (flottante ou non) dans le presse-papiers. Renvoie le
nombre de voxels pleins copiés, ou NIL sans sélection."
  (let ((source (cond ((doc-floating doc) (copy-floating (doc-floating doc)))
                      ((doc-selection doc) (copy-box (doc-part doc) (doc-selection doc))))))
    (when source
      (setf *clipboard* source)
      (count-if-not #'zerop (floating-voxels source)))))

(defun doc-delete-selection (doc &optional (label "Effacer la sélection"))
  "Vide la sélection (une entrée). Renvoie vrai s'il y en avait une."
  (cond ((doc-floating doc)
         ;; Les voxels flottants disparaissent, la source reste vide.
         (fill (floating-voxels (doc-floating doc)) 0)
         (floating-redraw doc)
         (doc-commit-floating doc)
         t)
        ((doc-selection doc)
         (let ((part (doc-part doc)))
           (with-edit (doc label)
             (destructuring-bind (x0 y0 z0 x1 y1 z1) (doc-selection doc)
               (loop for y from y0 to y1
                     do (loop for z from z0 to z1
                              do (loop for x from x0 to x1
                                       do (doc-set-voxel doc part x y z 0)))))))
         t)))

(defun doc-cut (doc)
  (let ((count (doc-copy doc)))
    (when count
      (doc-delete-selection doc "Couper")
      count)))

(defun doc-paste (doc x y z)
  "Colle le presse-papiers, coin bas en (X Y Z) ; il flotte. Renvoie vrai si
le presse-papiers n'était pas vide."
  (when *clipboard*
    (start-floating doc (copy-floating *clipboard* :x x :y y :z z) "Coller")
    t))
