(in-package #:voxelite)

;;; Annuler / rétablir.
;;;
;;; Une entrée (EDIT) garde, pour chaque pièce touchée, les voxels changés :
;;; indice dans la pièce, ancienne et nouvelle valeur, dans l'ordre des
;;; changements. Annuler rejoue à l'envers (le premier ancien d'un voxel touché
;;; deux fois revient en dernier), rétablir à l'endroit : pas besoin de
;;; dédoublonner. Les pièces sont gardées par objet, pas par index, pour rester
;;; justes quand des pièces sont ajoutées ou retirées.
;;;
;;; Une entrée peut aussi changer la structure du modèle (pièces ajoutées,
;;; retirées, remplacées, renommées, déplacées…) : elle garde alors un
;;; instantané de l'arbre avant et après (STRUCTURE-SNAPSHOT : les objets pièces
;;; et leurs propriétés, pas leurs voxels) et le restaure. Une pièce
;;; redimensionnée est un nouvel objet : l'ancien, avec ses voxels, reste dans
;;; l'instantané d'avant. Les clips d'animation sont dans le même instantané.
;;;
;;; L'historique est plafonné en octets (*HISTORY-BYTE-LIMIT*) : au-delà, les
;;; entrées les plus anciennes sont oubliées.

(defparameter *history-byte-limit* (* 256 1024 1024))

(defclass part-changes ()
  ((part :initarg :part :reader changes-part)
   (indices :initform (make-array 16 :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0)
            :reader changes-indices)
   (olds :initform (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
         :reader changes-olds)
   (news :initform (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
         :reader changes-news)))

(defclass edit ()
  ((label :initarg :label :reader edit-label)
   (changes :initform '() :accessor edit-changes
            :documentation "PART-CHANGES, la plus récente en tête.")
   (palette :initform '() :accessor edit-palette-changes
            :documentation "Couleurs changées : (index ancienne nouvelle), la plus récente en tête.")
   (structure :initform nil :accessor edit-structure
              :documentation "Changement de l'arbre des pièces : (avant . après), deux
STRUCTURE-SNAPSHOT, ou NIL."))
  (:documentation "Une modification annulable d'un coup."))

(defun structure-snapshot (model)
  "L'arbre des pièces de MODEL et ses clips : (pièces . clips). Pour chaque
pièce, l'objet et ses propriétés (nom, parent, pivot, décalage, rotation,
visibilité) ; les clips sont des valeurs (jamais changés en place) : la liste
des objets suffit."
  (cons (map 'vector (lambda (part)
                       (list part (voxel-part-name part) (voxel-part-parent part)
                             (voxel-part-pivot-x part) (voxel-part-pivot-y part) (voxel-part-pivot-z part)
                             (voxel-part-offset-x part) (voxel-part-offset-y part) (voxel-part-offset-z part)
                             (copy-seq (voxel-part-rotation part)) (voxel-part-visible-p part)))
             (voxel-model-parts model))
        (coerce (voxel-model-clips model) 'list)))

(defun restore-structure (model snapshot)
  "Remet l'arbre des pièces et les clips de MODEL dans l'état SNAPSHOT."
  (let ((parts (voxel-model-parts model))
        (clips (voxel-model-clips model)))
    (setf (fill-pointer parts) 0)
    (loop for (part name parent px py pz ox oy oz rotation visible) across (car snapshot)
          do (setf (voxel-part-name part) name (voxel-part-parent part) parent
                   (voxel-part-pivot-x part) px (voxel-part-pivot-y part) py (voxel-part-pivot-z part) pz
                   (voxel-part-offset-x part) ox (voxel-part-offset-y part) oy
                   (voxel-part-offset-z part) oz (voxel-part-visible-p part) visible)
             (replace (voxel-part-rotation part) rotation)
             (vector-push-extend part parts))
    (setf (fill-pointer clips) 0)
    (dolist (clip (cdr snapshot)) (vector-push-extend clip clips)))
  model)

(defun structure-equal-p (a b)
  (and (= (length (car a)) (length (car b)))
       (every (lambda (x y) (and (eq (first x) (first y)) (equalp (rest x) (rest y)))) (car a) (car b))
       (= (length (cdr a)) (length (cdr b)))
       (every #'eq (cdr a) (cdr b))))

(defun edit-change-count (edit)
  (+ (if (edit-structure edit) 1 0)
     (reduce #'+ (edit-changes edit) :key (lambda (c) (length (changes-indices c))))
     (length (edit-palette-changes edit))))

(defun edit-empty-p (edit)
  (zerop (edit-change-count edit)))

(defun edit-bytes (edit)
  "Taille approximative de l'entrée, pour le plafond de l'historique."
  (+ 64 (* 6 (edit-change-count edit))
     (let ((structure (edit-structure edit)))
       (if structure
           (+ (* 128 (length (car (car structure))))
              (* 256 (length (cdr (car structure))))
              ;; Les pièces d'un seul côté (retirées ou remplacées) gardent leurs voxels.
              (loop for side in (list (car (car structure)) (car (cdr structure)))
                    for other in (list (car (cdr structure)) (car (car structure)))
                    sum (loop for entry across side
                              unless (find (first entry) other :key #'first)
                                sum (length (voxel-part-voxels (first entry))))))
           0))))

(defun edit-record-voxel (edit part index old new)
  "Note que le voxel d'indice INDEX de PART passe de OLD à NEW."
  (let ((changes (let ((last (first (edit-changes edit))))
                   (if (and last (eq part (changes-part last)))
                       last
                       (or (find part (edit-changes edit) :key #'changes-part)
                           (let ((new (make-instance 'part-changes :part part)))
                             (push new (edit-changes edit))
                             new))))))
    (vector-push-extend index (changes-indices changes))
    (vector-push-extend old (changes-olds changes))
    (vector-push-extend new (changes-news changes))))

(defun set-voxel-at-index (part index value)
  "Donne VALUE au voxel d'indice linéaire INDEX (X + W·(Z + D·Y)) de PART."
  (multiple-value-bind (rest x) (floor index (voxel-part-width part))
    (multiple-value-bind (y z) (floor rest (voxel-part-depth part))
      (setf (voxel-part-voxel part x y z) value))))

(defun edit-apply (edit model direction)
  "Rejoue EDIT sur MODEL : DIRECTION :UNDO (anciennes valeurs, à l'envers) ou
:REDO (nouvelles, à l'endroit)."
  (let ((undo (eq direction :undo)))
    ;; L'arbre d'abord pour rétablir (les voxels visent les pièces d'après), en
    ;; dernier pour annuler.
    (when (and (edit-structure edit) (not undo))
      (restore-structure model (cdr (edit-structure edit))))
    (dolist (changes (if undo (edit-changes edit) (reverse (edit-changes edit))))
      (let ((part (changes-part changes))
            (indices (changes-indices changes))
            (values (if undo (changes-olds changes) (changes-news changes))))
        (if undo
            (loop for i from (1- (length indices)) downto 0
                  do (set-voxel-at-index part (aref indices i) (aref values i)))
            (loop for i from 0 below (length indices)
                  do (set-voxel-at-index part (aref indices i) (aref values i))))))
    (when (edit-palette-changes edit)
      (let ((palette (voxel-model-palette model)))
        (dolist (change (if undo (edit-palette-changes edit) (reverse (edit-palette-changes edit))))
          (destructuring-bind (index old new) change
            (setf (aref palette index) (if undo old new)))))
      (voxel-model-mark-all-dirty model))
    (when (and (edit-structure edit) undo)
      (restore-structure model (car (edit-structure edit))))))

(defclass history ()
  ((undo :initform '() :accessor history-undo)
   (redo :initform '() :accessor history-redo)
   (bytes :initform 0 :accessor history-bytes)))

(defun make-history () (make-instance 'history))

(defun history-push (history edit)
  "Ajoute EDIT, vide les entrées à rétablir et oublie les plus anciennes au-delà
du plafond."
  (push edit (history-undo history))
  (setf (history-redo history) '())
  (incf (history-bytes history) (edit-bytes edit))
  (loop while (and (> (history-bytes history) *history-byte-limit*)
                   (rest (history-undo history)))
        do (let ((oldest (car (last (history-undo history)))))
             (decf (history-bytes history) (edit-bytes oldest))
             (setf (history-undo history) (butlast (history-undo history)))))
  edit)

(defun history-step (history model direction)
  "Annule (:UNDO) ou rétablit (:REDO) une entrée ; renvoie son libellé, ou NIL
s'il n'y en a pas."
  (let ((from (if (eq direction :undo) (history-undo history) (history-redo history))))
    (when from
      (let ((edit (first from)))
        (edit-apply edit model direction)
        (if (eq direction :undo)
            (progn (pop (history-undo history)) (push edit (history-redo history)))
            (progn (pop (history-redo history)) (push edit (history-undo history))))
        (edit-label edit)))))
