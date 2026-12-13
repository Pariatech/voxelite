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
            :documentation "Couleurs changées : (index ancienne nouvelle), la plus récente en tête."))
  (:documentation "Une modification annulable d'un coup."))

(defun edit-change-count (edit)
  (+ (reduce #'+ (edit-changes edit) :key (lambda (c) (length (changes-indices c))))
     (length (edit-palette-changes edit))))

(defun edit-empty-p (edit)
  (zerop (edit-change-count edit)))

(defun edit-bytes (edit)
  "Taille approximative de l'entrée, pour le plafond de l'historique."
  (+ 64 (* 6 (edit-change-count edit))))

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
      (voxel-model-mark-all-dirty model))))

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
