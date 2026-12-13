(in-package #:voxelite)

;;; Le document ouvert : le modèle, son fichier, la pièce et la couleur actives,
;;; l'outil, l'historique.
;;;
;;; Toute modification passe par une entrée d'historique : WITH-EDIT l'ouvre,
;;; DOC-SET-VOXEL (et les commandes qui l'utilisent) y notent leurs changements.
;;; La souris, les raccourcis et les outils MCP passent par là : Claude et
;;; l'utilisateur partagent l'annulation.

(defparameter *default-part-size* '(32 32 32) "Taille de la pièce d'un nouveau modèle.")
(defparameter *models-directory* "models/" "Dossier des modèles, relatif au projet.")

(defclass document ()
  ((model :initarg :model :accessor doc-model)
   (path :initarg :path :initform nil :accessor doc-path
         :documentation "Fichier .vxl, ou NIL pour un modèle jamais enregistré.")
   (modified :initform nil :accessor doc-modified-p)
   (active-part :initform 0 :accessor doc-active-part :type fixnum)
   (color :initform 120 :accessor doc-color :type (integer 1 255))
   (tool :initform :place :accessor doc-tool :type (member :place :erase :paint))
   (history :initform (make-history) :reader doc-history)
   (edit :initform nil :accessor doc-edit
         :documentation "Entrée en cours (WITH-EDIT ou un glisser), ou NIL."))
  (:documentation "Un modèle ouvert dans l'éditeur."))

(defun make-new-model (&optional (size *default-part-size*))
  "Modèle vide d'une pièce, centrée sur l'origine, posée sur le sol."
  (destructuring-bind (w h d) size
    (let ((model (make-voxel-model)))
      (voxel-model-add-part model (make-voxel-part "corps" w h d
                                                   :offset (list (- (floor w 2)) 0 (- (floor d 2)))))
      model)))

(defun make-document (&key (model (make-new-model)) path)
  (make-instance 'document :model model :path path))

(defun doc-part (doc &optional designator)
  "La pièce DESIGNATOR (index ou nom) du modèle, la pièce active par défaut.
Erreur si elle n'existe pas."
  (let ((model (doc-model doc)))
    (or (voxel-model-part model (or designator (doc-active-part doc)))
        (error "Pas de pièce ~s (~d pièces)." designator (voxel-model-part-count model)))))

(defun doc-title (doc)
  (if (doc-path doc) (file-namestring (doc-path doc)) "sans titre"))

;;; Entrées d'historique

(defun begin-edit (doc label)
  "Ouvre une entrée d'historique (une seule à la fois)."
  (when (doc-edit doc)
    (error "Une modification est déjà en cours (~a)." (edit-label (doc-edit doc))))
  (setf (doc-edit doc) (make-instance 'edit :label label)))

(defun end-edit (doc)
  "Ferme l'entrée en cours : elle va dans l'historique si elle a changé quelque
chose. Renvoie le nombre de changements."
  (let ((edit (doc-edit doc)))
    (setf (doc-edit doc) nil)
    (if (and edit (not (edit-empty-p edit)))
        (progn (history-push (doc-history doc) edit)
               (setf (doc-modified-p doc) t)
               (edit-change-count edit))
        0)))

(defmacro with-edit ((doc label) &body body)
  "BODY dans une entrée d'historique LABEL ; fermée même en cas d'erreur (ce qui
a déjà changé reste annulable)."
  (let ((d (gensym "DOC")))
    `(let ((,d ,doc))
       (begin-edit ,d ,label)
       (unwind-protect (progn ,@body)
         (end-edit ,d)))))

(defun doc-set-voxel (doc part x y z index)
  "Donne la couleur INDEX (0 : vide) au voxel (X Y Z) de PART, dans l'entrée en
cours. Hors de la pièce : rien. Renvoie vrai si le voxel a changé."
  (let ((edit (or (doc-edit doc) (error "DOC-SET-VOXEL hors de WITH-EDIT."))))
    (when (voxel-part-in-bounds-p part x y z)
      (let ((old (voxel-part-voxel part x y z)))
        (unless (= old index)
          (edit-record-voxel edit part (+ x (* (voxel-part-width part) (+ z (* (voxel-part-depth part) y))))
                             old index)
          (setf (voxel-part-voxel part x y z) index)
          t)))))

(defun doc-set-color (doc index argb)
  "Change la couleur INDEX de la palette, dans l'entrée en cours."
  (let* ((edit (or (doc-edit doc) (error "DOC-SET-COLOR hors de WITH-EDIT.")))
         (model (doc-model doc))
         (palette (voxel-model-palette model))
         (old (aref palette index)))
    (unless (= old argb)
      (push (list index old argb) (edit-palette-changes edit))
      (setf (aref palette index) argb)
      (voxel-model-mark-all-dirty model)
      t)))

(defun doc-undo (doc)
  (let ((label (history-step (doc-history doc) (doc-model doc) :undo)))
    (when label (setf (doc-modified-p doc) t))
    label))

(defun doc-redo (doc)
  (let ((label (history-step (doc-history doc) (doc-model doc) :redo)))
    (when label (setf (doc-modified-p doc) t))
    label))

;;; Fichiers

(defun resolve-model-path (path)
  "PATH tel quel s'il est absolu, sinon dans *MODELS-DIRECTORY* ; extension .vxl
ajoutée au besoin."
  (let* ((pathname (pathname path))
         (pathname (if (pathname-type pathname) pathname
                       (make-pathname :type "vxl" :defaults pathname))))
    (if (uiop:absolute-pathname-p pathname)
        pathname
        (merge-pathnames pathname (uiop:ensure-directory-pathname *models-directory*)))))

(defun doc-save (doc &optional path)
  "Enregistre le modèle dans PATH (le fichier du document par défaut, sinon
models/sans-titre.vxl). Renvoie le chemin."
  (let ((target (resolve-model-path (or path (doc-path doc) "sans-titre"))))
    (ensure-directories-exist target)
    ;; Écrit à côté puis remplace : un fichier coupé ne remplace pas le bon.
    (let ((temporary (make-pathname :type "vxl-tmp" :defaults target)))
      (write-voxel-model (doc-model doc) temporary)
      (rename-file temporary target))
    (setf (doc-path doc) (namestring target)
          (doc-modified-p doc) nil)
    (doc-path doc)))

(defun open-document (path)
  "Document lu depuis le fichier .vxl PATH."
  (let ((target (resolve-model-path path)))
    (make-document :model (read-voxel-model target) :path (namestring target))))
