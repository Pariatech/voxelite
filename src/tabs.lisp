(in-package #:voxelite)

;;; Onglets : plusieurs modèles ouverts à la fois. Chaque onglet garde son
;;; document (modèle, historique, outils, sélection) et sa vue (caméra). La
;;; scène montre l'onglet actif. Sans raylib : testé sans fenêtre.

(defparameter *tab-view-distance* 40f0 "Distance de la vue d'un nouvel onglet.")

(defstruct (tab (:constructor make-tab (document view)))
  document
  view)

(defclass tab-set ()
  ((items :initform (make-array 4 :adjustable t :fill-pointer 0) :reader tab-set-items)
   (active :initform 0 :accessor tab-set-active :type fixnum)))

(defun make-tab-set (document &optional (view (make-view :distance *tab-view-distance*)))
  "Onglets avec un seul onglet : DOCUMENT et VIEW."
  (let ((tabs (make-instance 'tab-set)))
    (vector-push-extend (make-tab document view) (tab-set-items tabs))
    tabs))

(declaim (inline tab-count tab-at))
(defun tab-count (tabs) (fill-pointer (tab-set-items tabs)))
(defun tab-at (tabs index) (aref (tab-set-items tabs) index))

(defun current-tab (tabs) (tab-at tabs (tab-set-active tabs)))

(defun tab-add (tabs document &optional (view (make-view :distance *tab-view-distance*)))
  "Ajoute un onglet pour DOCUMENT, à la fin ; il devient l'actif. Renvoie son index."
  (vector-push-extend (make-tab document view) (tab-set-items tabs))
  (setf (tab-set-active tabs) (1- (tab-count tabs))))

(defun tab-select (tabs index)
  "L'onglet INDEX devient l'actif. Renvoie l'onglet."
  (check-type index (integer 0))
  (unless (< index (tab-count tabs))
    (error "Pas d'onglet ~d (il y en a ~d)." index (tab-count tabs)))
  (setf (tab-set-active tabs) index)
  (tab-at tabs index))

(defun tab-step (tabs delta)
  "Index de l'onglet à DELTA de l'actif, en tournant."
  (mod (+ (tab-set-active tabs) delta) (tab-count tabs)))

(defun tab-find (tabs path)
  "Index de l'onglet dont le document est le fichier PATH, ou NIL."
  (let ((name (namestring path)))
    (position-if (lambda (tab) (equal name (doc-path (tab-document tab)))) (tab-set-items tabs))))

(defun tab-remove (tabs index &key force)
  "Ferme l'onglet INDEX. Refuse un modèle modifié sans FORCE. Le dernier fermé
laisse un onglet neuf (modèle vide). L'actif reste le même onglet s'il n'est
pas fermé, sinon son voisin. Renvoie le nouvel onglet actif."
  (let* ((items (tab-set-items tabs))
         (doc (tab-document (tab-at tabs index))))
    (when (and (doc-modified-p doc) (not force))
      (error "Non enregistré (Maj : fermer)."))
    (replace items items :start1 index :start2 (1+ index))
    (decf (fill-pointer items))
    (when (zerop (tab-count tabs))
      (vector-push-extend (make-tab (make-document) (make-view :distance *tab-view-distance*)) items))
    (let ((active (tab-set-active tabs)))
      (setf (tab-set-active tabs)
            (min (1- (tab-count tabs)) (if (< index active) (1- active) active))))
    (current-tab tabs)))
