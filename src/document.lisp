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
   (title-cache :initform (cons nil "sans titre") :accessor doc-title-cache
                :documentation "Le dernier chemin vu par DOC-TITLE et son nom de fichier.")
   (active-part :initform 0 :accessor doc-active-part :type fixnum)
   (color :initform 120 :accessor doc-color :type (integer 1 255))
   (tool :initform :place :accessor doc-tool :type (member :place :erase :paint :smooth :chamfer)
         :documentation "L'action de la souris.")
   (shape :initform :voxel :accessor doc-shape :type (member :voxel :line :box :sphere :fill :round :select :pivot)
          :documentation "La forme de la souris : un voxel (trait), ligne, boîte, sphère,
remplissage, sélection d'une boîte, ou pivot (un clic le pose sur la face visée).")
   (brush :initform 1 :accessor doc-brush :type (integer 1 16)
          :documentation "Côté du pinceau de la forme Voxel : un cube N × N × N.")
   (hollow :initform nil :accessor doc-hollow-p :documentation "Boîtes et sphères creuses.")
   (symmetry :initform '() :accessor doc-symmetry
             :documentation "Axes de symétrie actifs : liste de 0 (X), 1 (Y), 2 (Z).")
   (selection :initform nil :accessor doc-selection
              :documentation "Boîte sélectionnée dans la pièce active : (x0 y0 z0 x1 y1 z1),
bornes comprises, x0 <= x1…, ou NIL.")
   (floating :initform nil :accessor doc-floating
             :documentation "Sélection flottante (FLOATING) en cours de déplacement, ou NIL.")
   (isolated :initform nil :accessor doc-isolated-p
             :documentation "Ne montrer que la pièce active (vue seulement, pas enregistré).")
   (clip :initform nil :accessor doc-clip-index
         :documentation "Index du clip actif, ou NIL (pas de clip).")
   (time :initform 0f0 :accessor doc-time :type single-float
         :documentation "Temps courant dans le clip actif, en secondes.")
   (playing :initform nil :accessor doc-playing-p)
   (animating :initform nil :accessor doc-animating-p
              :documentation "Mode Animer : la vue montre la pose du clip, la souris pose des clés.")
   (speed :initform 2 :accessor doc-speed :type fixnum :documentation "Index dans *SPEEDS*.")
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
  (let ((doc (make-instance 'document :model model :path path)))
    (when (plusp (length (voxel-model-clips model)))
      (setf (doc-clip-index doc) 0))
    doc))

(defun doc-part (doc &optional designator)
  "La pièce DESIGNATOR (index ou nom) du modèle, la pièce active par défaut.
Erreur si elle n'existe pas."
  (let ((model (doc-model doc)))
    (or (voxel-model-part model (or designator (doc-active-part doc)))
        (error "Pas de pièce ~s (~d pièces)." designator (voxel-model-part-count model)))))

(defun doc-title (doc)
  "Nom de fichier du document, ou « sans titre ». Gardé avec le chemin dont il
vient : le panneau et les onglets le demandent à chaque image, et
FILE-NAMESTRING alloue."
  (let ((path (doc-path doc))
        (cache (doc-title-cache doc)))
    (cond ((null path) "sans titre")
          ((eq path (car cache)) (cdr cache))
          (t (let ((title (file-namestring path)))
               (setf (doc-title-cache doc) (cons path title))
               title)))))

;;; Entrées d'historique

(defclass floating ()
  ((voxels :initarg :voxels :accessor floating-voxels
           :documentation "Les voxels soulevés, (UNSIGNED-BYTE 8), indice X + W·(Z + D·Y).")
   (width :initarg :width :accessor floating-width)
   (height :initarg :height :accessor floating-height)
   (depth :initarg :depth :accessor floating-depth)
   (x :initarg :x :accessor floating-x)
   (y :initarg :y :accessor floating-y)
   (z :initarg :z :accessor floating-z)
   (source :initarg :source :initform nil :reader floating-source
           :documentation "Boîte d'où les voxels ont été soulevés (vidée), ou NIL (collage)."))
  (:documentation "Une sélection qui flotte : ses voxels sont posés à chaque
déplacement dans l'entrée en cours, défaite puis refaite (DOC-REVERT-EDIT),
jusqu'à DOC-COMMIT-FLOATING."))

(defun doc-commit-floating (doc)
  "Pose la sélection flottante : son entrée d'historique se ferme."
  (when (doc-floating doc)
    (setf (doc-floating doc) nil)
    (end-edit doc)))

(defun begin-edit (doc label)
  "Ouvre une entrée d'historique (une seule à la fois) ; pose d'abord la
sélection flottante s'il y en a une."
  (doc-commit-floating doc)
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

(defun doc-fix-active-part (doc &optional part)
  "Garde la pièce active valide : PART si elle est encore dans le modèle, sinon
l'index actuel ramené dans les limites."
  (let* ((parts (voxel-model-parts (doc-model doc)))
         (index (and part (position part parts))))
    (setf (doc-active-part doc)
          (or index (max 0 (min (doc-active-part doc) (1- (length parts))))))))

(defun doc-edit-change-count (doc)
  "Changements notés jusqu'ici dans l'entrée en cours."
  (edit-change-count (or (doc-edit doc) (error "Pas d'entrée en cours."))))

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

(defun doc-step (doc direction)
  (doc-commit-floating doc)
  (let* ((active (voxel-model-part (doc-model doc) (doc-active-part doc)))
         (label (history-step (doc-history doc) (doc-model doc) direction)))
    (when label
      (setf (doc-modified-p doc) t)
      (doc-fix-active-part doc active)
      (doc-fix-active-clip doc)
      ;; La sélection visait peut-être une pièce changée : oubliée si elle
      ;; n'y tient plus.
      (let ((box (doc-selection doc))
            (part (doc-part doc)))
        (when (and box (not (and (voxel-part-in-bounds-p part (first box) (second box) (third box))
                                 (voxel-part-in-bounds-p part (fourth box) (fifth box) (sixth box)))))
          (setf (doc-selection doc) nil))))
    label))

(defun doc-undo (doc) (doc-step doc :undo))
(defun doc-redo (doc) (doc-step doc :redo))

(defun doc-revert-edit (doc)
  "Défait ce que l'entrée en cours a changé et la vide (elle reste ouverte) :
pour refaire l'aperçu d'une forme pendant un glisser."
  (let ((edit (or (doc-edit doc) (error "Pas d'entrée en cours."))))
    (edit-apply edit (doc-model doc) :undo)
    (setf (edit-changes edit) '()
          (edit-palette-changes edit) '())))

(defun doc-toggle-symmetry (doc axis)
  "Active ou coupe la symétrie sur AXIS (0, 1, 2)."
  (setf (doc-symmetry doc)
        (if (member axis (doc-symmetry doc))
            (remove axis (doc-symmetry doc))
            (sort (cons axis (copy-list (doc-symmetry doc))) #'<))))

;;; Fichiers

(defun resolve-model-path (path)
  "PATH tel quel s'il est absolu, sinon dans *MODELS-DIRECTORY* (relatif au
dossier courant) ; extension .vxl ajoutée au besoin. Toujours absolu :
RENAME-FILE résout un nom relatif depuis le fichier renommé, pas depuis le
dossier courant."
  (let* ((pathname (pathname path))
         (pathname (if (pathname-type pathname) pathname
                       (make-pathname :type "vxl" :defaults pathname))))
    (if (uiop:absolute-pathname-p pathname)
        pathname
        (merge-pathnames pathname (merge-pathnames (uiop:ensure-directory-pathname *models-directory*)
                                                   (uiop:getcwd))))))

(defun doc-save (doc &optional path)
  "Enregistre le modèle dans PATH (le fichier du document par défaut, sinon
models/sans-titre.vxl). Renvoie le chemin."
  (doc-commit-floating doc)
  (let ((target (resolve-model-path (or path (doc-path doc) "sans-titre"))))
    (ensure-directories-exist target)
    ;; Écrit à côté puis remplace : un fichier coupé ne remplace pas le bon.
    (let ((temporary (make-pathname :type "vxl-tmp" :defaults target)))
      (write-voxel-model (doc-model doc) temporary)
      (rename-file temporary target))
    (setf (doc-path doc) (namestring target)
          (doc-modified-p doc) nil)
    (doc-path doc)))

(defun models-directory ()
  "Le dossier des modèles, absolu."
  (uiop:ensure-directory-pathname
   (if (uiop:absolute-pathname-p *models-directory*)
       *models-directory*
       (merge-pathnames *models-directory* (uiop:getcwd)))))

(defun directory-entries (directory)
  "Contenu de DIRECTORY pour la fenêtre Ouvrir : listes (libellé genre chemin),
genre :parent (« .. », sauf à la racine), :directory (libellé « nom/ ») ou
:file (modèle .vxl, libellé sans extension). Dossiers puis fichiers, dans
l'ordre alphabétique ; les dossiers et fichiers cachés (point) sont omis."
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (parent (uiop:pathname-parent-directory-pathname dir))
         (dirs (loop for sub in (uiop:subdirectories dir)
                     for name = (car (last (pathname-directory sub)))
                     unless (and (stringp name) (plusp (length name)) (char= (char name 0) #\.))
                       collect (list (format nil "~a/" name) :directory sub)))
         (files (loop for file in (uiop:directory-files dir)
                      when (and (equalp (pathname-type file) "vxl")
                                (pathname-name file)
                                (char/= (char (pathname-name file) 0) #\.))
                        collect (list (pathname-name file) :file file))))
    (append (unless (equal parent dir) (list (list ".." :parent parent)))
            (sort dirs #'string-lessp :key #'first)
            (sort files #'string-lessp :key #'first))))

(defun filter-entries (entries filter)
  "Les entrées dont le libellé contient FILTER, sans tenir compte de la casse
(« .. » toujours), dans un vecteur simple."
  (coerce (remove-if-not (lambda (entry)
                           (or (eq (second entry) :parent)
                               (search filter (first entry) :test #'char-equal)))
                         entries)
          'simple-vector))

(defun model-name-char-p (char)
  "Caractère permis dans le nom d'un modèle : lettres, chiffres, - _ et espace."
  (or (alphanumericp char) (find char "-_ ")))

(defun model-file-in (directory name)
  "Chemin du modèle NAME (sans extension, espaces autour retirés) dans
DIRECTORY. Refuse un nom vide ou avec d'autres caractères que lettres,
chiffres, - _ et espace."
  (let ((name (string-trim " " name)))
    (when (zerop (length name))
      (error "Nom vide."))
    (unless (every #'model-name-char-p name)
      (error "Nom ~s : lettres, chiffres, - _ et espace seulement." name))
    (make-pathname :name name :type "vxl" :defaults (uiop:ensure-directory-pathname directory))))

(defun doc-rename (doc name)
  "Renomme le modèle en NAME (sans extension) : son fichier .vxl, s'il existe
déjà sur le disque, est renommé dans le même dossier ; sinon le prochain
enregistrement ira sous ce nom. Refuse un nom vide ou avec d'autres caractères
que lettres, chiffres, - _ et espace, et un fichier qui existe déjà. Renvoie le
nouveau chemin."
  (let ((name (string-trim " " name)))
    (when (zerop (length name))
      (error "Nom vide."))
    (unless (every #'model-name-char-p name)
      (error "Nom ~s : lettres, chiffres, - _ et espace seulement." name))
    (let* ((old (doc-path doc))
           (target (if old
                       (make-pathname :name name :type "vxl" :defaults (pathname old))
                       (resolve-model-path name))))
      (cond ((and old (equal (namestring target) old)))
            ((probe-file target)
             (error "~a existe déjà." (file-namestring target)))
            ((and old (probe-file old))
             (rename-file old target)))
      (setf (doc-path doc) (namestring target)))))

(defun open-document (path)
  "Document lu depuis le fichier .vxl PATH."
  (let ((target (resolve-model-path path)))
    (make-document :model (read-voxel-model target) :path (namestring target))))
