(in-package #:voxelite)

;;; Pièces : créer, supprimer, renommer, changer de parent, déplacer, régler le
;;; pivot et la rotation de repos, redimensionner, cacher, isoler.
;;;
;;; Chaque opération est une entrée d'historique (WITH-STRUCTURE-EDIT : l'arbre
;;; est photographié avant et après). Les pièces restent dans l'ordre « parent
;;; avant enfants » de game-kit ; changer de parent réordonne au besoin.
;;;
;;; Placement d'une pièce (game-kit) : le point P du repère de la pièce va en
;;; R·(P − pivot) + pivot + décalage dans le repère du parent. Régler le pivot
;;; ou la taille garde la pièce en place ; changer de parent garde le pivot à
;;; sa place dans le monde (l'orientation suit le nouveau parent).

(defparameter *new-part-size* '(16 16 16) "Taille d'une nouvelle pièce.")

(defmacro with-structure-edit ((doc label &key (deselect t)) &body body)
  "BODY change l'arbre des pièces (ajout, retrait, parent, pivot, taille…) ou
les clips dans une entrée d'historique LABEL : l'arbre et les clips sont
photographiés avant et après. La sélection est oubliée (elle appartient à une
pièce), sauf si DESELECT est NIL. Renvoie la valeur de BODY."
  (let ((d (gensym "DOC")) (before (gensym "BEFORE")))
    `(let ((,d ,doc))
       (if ,deselect (doc-deselect ,d) (doc-commit-floating ,d))
       (begin-edit ,d ,label)
       (let ((,before (structure-snapshot (doc-model ,d))))
         (unwind-protect (progn ,@body)
           (let ((after (structure-snapshot (doc-model ,d))))
             (unless (structure-equal-p ,before after)
               (setf (edit-structure (doc-edit ,d)) (cons ,before after))))
           (end-edit ,d)
           (doc-fix-active-part ,d)
           (doc-fix-active-clip ,d))))))

(defun part-index (doc designator)
  "Index de la pièce DESIGNATOR (index ou nom ; NIL : la pièce active)."
  (let ((model (doc-model doc)))
    (if (null designator)
        (doc-active-part doc)
        (or (voxel-model-part-index model (doc-part doc designator))
            (error "Pas de pièce ~s." designator)))))

(defun part-depth (model index)
  "Profondeur de la pièce INDEX dans l'arbre (0 pour une racine)."
  (loop for i = (voxel-part-parent (voxel-model-part model index))
          then (voxel-part-parent (voxel-model-part model i))
        while (>= i 0) count t))

(defun part-descendant-p (model index ancestor)
  "Vrai si la pièce INDEX est ANCESTOR ou l'une de ses descendantes."
  (loop for i = index then (voxel-part-parent (voxel-model-part model i))
        while (>= i 0)
        thereis (= i ancestor)))

(defun unique-part-name (model base)
  "BASE, ou BASE suivi d'un numéro, sans doublon dans MODEL."
  (if (not (voxel-model-part model base))
      base
      (loop for n from 2
            for name = (format nil "~a ~d" base n)
            unless (voxel-model-part model name) return name)))

(defun rebuild-parts (model parts parents)
  "Remet dans MODEL les pièces PARTS (objets), PARENTS donnant pour chacune
l'objet parent ou NIL, dans un ordre où chaque parent précède ses enfants
(l'ordre de PARTS est gardé autant que possible)."
  (let ((vector (voxel-model-parts model))
        (placed '())
        (remaining (copy-list parts)))
    (setf (fill-pointer vector) 0)
    (loop while remaining
          do (let ((next (or (find-if (lambda (p)
                                        (let ((parent (cdr (assoc p parents))))
                                          (or (null parent) (member parent placed))))
                                      remaining)
                             (error "Cycle dans l'arbre des pièces."))))
               (setf remaining (remove next remaining))
               (push next placed)
               (let ((parent (cdr (assoc next parents))))
                 (setf (voxel-part-parent next)
                       (if parent (position parent vector) -1)))
               (vector-push-extend next vector)))
    model))

(defun parent-alist (model)
  (let ((parts (voxel-model-parts model)))
    (loop for part across parts
          collect (cons part (let ((p (voxel-part-parent part)))
                               (and (>= p 0) (aref parts p)))))))

(defun doc-add-part (doc &key name (size *new-part-size*) parent offset resolution)
  "Ajoute une pièce vide de taille SIZE (w h d, en voxels), enfant de PARENT
(index ; NIL : racine), décalée de OFFSET (en blocs ; par défaut : une racine
centrée sur l'origine, au sol ; un enfant au coin de son parent), de finesse
RESOLUTION (par défaut celle du parent, sinon 1). Elle devient active.
Renvoie son index."
  (destructuring-bind (w h d) size
    (let* ((model (doc-model doc))
           (name (unique-part-name model (or name "pièce")))
           (resolution (or resolution (if parent (voxel-part-resolution (voxel-model-part model parent)) 1)))
           (offset (or offset (if parent '(0 0 0) (list (- (floor w (* 2 resolution))) 0
                                                       (- (floor d (* 2 resolution)))))))
           (index (with-structure-edit (doc (format nil "Nouvelle pièce ~a" name))
                    (voxel-model-add-part model (make-voxel-part name w h d :offset offset
                                                                            :resolution resolution)
                                          parent))))
      (setf (doc-active-part doc) index))))

(defun doc-delete-part (doc index)
  "Supprime la pièce INDEX et ses descendantes ; refuse de vider le modèle.
Renvoie le nombre de pièces supprimées."
  (let* ((model (doc-model doc))
         (doomed (loop for i below (voxel-model-part-count model)
                       when (part-descendant-p model i index) collect (voxel-model-part model i))))
    (when (= (length doomed) (voxel-model-part-count model))
      (error "Un modèle garde au moins une pièce."))
    (with-structure-edit (doc (format nil "Supprimer ~a" (voxel-part-name (voxel-model-part model index))))
      (let ((alist (parent-alist model)))
        (rebuild-parts model (remove-if (lambda (p) (member p doomed)) (mapcar #'car alist)) alist))
      (remove-tracks model (mapcar #'voxel-part-name doomed)))
    (setf (doc-active-part doc) (max 0 (min (1- index) (1- (voxel-model-part-count model)))))
    (length doomed)))

(defun doc-rename-part (doc index name)
  (let ((model (doc-model doc)))
    (when (zerop (length name)) (error "Nom vide."))
    (let ((other (voxel-model-part model name)))
      (when (and other (not (eq other (voxel-model-part model index))))
        (error "Une autre pièce s'appelle déjà ~s." name)))
    (with-structure-edit (doc (format nil "Renommer en ~a" name))
      (rename-tracks model (voxel-part-name (voxel-model-part model index)) name)
      (setf (voxel-part-name (voxel-model-part model index)) name))))

(defun rest-pose (model)
  (voxel-pose-rest! (make-voxel-pose) model))

(defun doc-set-part-parent (doc index parent)
  "La pièce INDEX devient l'enfant de PARENT (index, ou NIL : racine). Son pivot
garde sa place dans le monde. Refuse un cycle. Renvoie le nouvel index."
  (let* ((model (doc-model doc))
         (part (voxel-model-part model index))
         (parent-part (and parent (voxel-model-part model parent))))
    (when (and parent (part-descendant-p model parent index))
      (error "~a ne peut pas être enfant de ~a, qui en descend."
             (voxel-part-name part) (voxel-part-name parent-part)))
    (with-structure-edit (doc (format nil "Parent de ~a : ~a" (voxel-part-name part)
                                      (if parent-part (voxel-part-name parent-part) "aucun")))
      (let* ((pose (rest-pose model))
             (px (voxel-part-pivot-x part)) (py (voxel-part-pivot-y part)) (pz (voxel-part-pivot-z part)))
        ;; Le pivot dans le monde, puis dans le repère du nouveau parent.
        ;; Pivot et décalages en blocs : les repères, sans l'échelle de la finesse.
        (multiple-value-bind (wx wy wz) (mat4-transform-point (voxel-pose-frame pose index) px py pz)
          (multiple-value-bind (lx ly lz)
              (if parent
                  (mat4-transform-point (mat4-rigid-inverse! (make-mat4) (voxel-pose-frame pose parent))
                                        wx wy wz)
                  (values wx wy wz))
            (setf (voxel-part-offset-x part) (- lx px)
                  (voxel-part-offset-y part) (- ly py)
                  (voxel-part-offset-z part) (- lz pz)))))
      (let ((alist (parent-alist model)))
        (setf (cdr (assoc part alist)) parent-part)
        (rebuild-parts model (mapcar #'car alist) alist)))
    (setf (doc-active-part doc) (voxel-model-part-index model part))))

(defun doc-move-part (doc index dx dy dz)
  "Déplace la pièce INDEX de (DX DY DZ) blocs dans le repère de son parent."
  (let ((part (voxel-model-part (doc-model doc) index)))
    (with-structure-edit (doc (format nil "Déplacer ~a" (voxel-part-name part)))
      (incf (voxel-part-offset-x part) (float dx 1f0))
      (incf (voxel-part-offset-y part) (float dy 1f0))
      (incf (voxel-part-offset-z part) (float dz 1f0)))))

(defun doc-set-part-offset (doc index x y z)
  (let ((part (voxel-model-part (doc-model doc) index)))
    (with-structure-edit (doc (format nil "Décalage de ~a" (voxel-part-name part)))
      (setf (voxel-part-offset-x part) (float x 1f0) (voxel-part-offset-y part) (float y 1f0)
            (voxel-part-offset-z part) (float z 1f0)))))

(defun shift-offset-for-pivot (part nx ny nz)
  "Nouveau pivot (NX NY NZ) sans bouger la pièce : décalage + (p − p') − R(p − p')."
  (let ((dx (- (voxel-part-pivot-x part) nx))
        (dy (- (voxel-part-pivot-y part) ny))
        (dz (- (voxel-part-pivot-z part) nz)))
    (multiple-value-bind (rx ry rz) (quat-rotate (voxel-part-rotation part) dx dy dz)
      (incf (voxel-part-offset-x part) (- dx rx))
      (incf (voxel-part-offset-y part) (- dy ry))
      (incf (voxel-part-offset-z part) (- dz rz)))
    (setf (voxel-part-pivot-x part) nx (voxel-part-pivot-y part) ny (voxel-part-pivot-z part) nz)))

(defun doc-set-part-pivot (doc index x y z)
  "Le pivot de la pièce INDEX va en (X Y Z) (en blocs, depuis le coin de la
pièce) ; la pièce reste en place."
  (let ((part (voxel-model-part (doc-model doc) index)))
    (with-structure-edit (doc (format nil "Pivot de ~a" (voxel-part-name part)))
      (let ((ox (voxel-part-pivot-x part)) (oy (voxel-part-pivot-y part)) (oz (voxel-part-pivot-z part)))
        (shift-offset-for-pivot part (float x 1f0) (float y 1f0) (float z 1f0))
        (shift-keys-for-pivot (doc-model doc) part ox oy oz)))))

(defun doc-set-part-rotation (doc index qx qy qz qw)
  "Rotation de repos de la pièce INDEX autour de son pivot (quaternion, normalisé)."
  (let ((part (voxel-model-part (doc-model doc) index)))
    (with-structure-edit (doc (format nil "Rotation de ~a" (voxel-part-name part)))
      (quat-normalize! (quat-set! (voxel-part-rotation part) (float qx 1f0) (float qy 1f0)
                                  (float qz 1f0) (float qw 1f0))))))

(defun euler-quat (x y z)
  "Quaternion des angles X, Y, Z (degrés), appliqués dans l'ordre X, Y puis Z."
  (let ((q (make-quat)) (r (make-quat)))
    (quat-from-axis-angle! q 1f0 0f0 0f0 (float (* x (/ pi 180)) 1f0))
    (quat-mul! q (quat-from-axis-angle! r 0f0 1f0 0f0 (float (* y (/ pi 180)) 1f0)) q)
    (quat-mul! q (quat-from-axis-angle! r 0f0 0f0 1f0 (float (* z (/ pi 180)) 1f0)) q)
    q))

(defun doc-set-part-visible (doc index visible)
  (let ((part (voxel-model-part (doc-model doc) index)))
    (with-structure-edit (doc (format nil "~:[Cacher~;Montrer~] ~a" visible (voxel-part-name part)))
      (setf (voxel-part-visible-p part) (and visible t)))))

(defun anchor-shift (anchor delta)
  "Décalage du contenu quand un axe grandit de DELTA, selon l'ancrage."
  (ecase anchor
    (:low 0)
    (:center (floor delta 2))
    (:high delta)))

(defun doc-resize-part (doc index w h d &optional (anchors '(:center :low :center)))
  "Change la taille de la pièce INDEX en W × H × D. ANCHORS (un par axe :
:LOW, :CENTER, :HIGH) dit quel côté reste en place : :LOW grandit vers les
coordonnées hautes. Le contenu ne bouge pas dans le monde ; ce qui sort est
perdu (l'annulation le rend). Renvoie la nouvelle pièce."
  (let* ((model (doc-model doc))
         (old (voxel-model-part model index))
         (ow (voxel-part-width old)) (oh (voxel-part-height old)) (od (voxel-part-depth old))
         (sx (anchor-shift (first anchors) (- w ow)))
         (sy (anchor-shift (second anchors) (- h oh)))
         (sz (anchor-shift (third anchors) (- d od)))
         (r (float (voxel-part-resolution old) 1f0))
         (new (make-voxel-part (voxel-part-name old) w h d :resolution (voxel-part-resolution old))))
    ;; Les voxels : X → X + SX…
    (dotimes (y oh)
      (dotimes (z od)
        (dotimes (x ow)
          (let ((v (voxel-part-voxel old x y z)))
            (when (and (plusp v) (voxel-part-in-bounds-p new (+ x sx) (+ y sy) (+ z sz)))
              (setf (voxel-part-voxel new (+ x sx) (+ y sy) (+ z sz)) v))))))
    (with-structure-edit (doc (format nil "Taille de ~a : ~d×~d×~d" (voxel-part-name old) w h d))
      ;; Pivot avec le contenu, décalage à l'inverse : la pièce reste en place.
      ;; S est en voxels, pivot et décalages en blocs.
      (setf (voxel-part-pivot-x new) (+ (voxel-part-pivot-x old) (/ sx r))
            (voxel-part-pivot-y new) (+ (voxel-part-pivot-y old) (/ sy r))
            (voxel-part-pivot-z new) (+ (voxel-part-pivot-z old) (/ sz r))
            (voxel-part-offset-x new) (- (voxel-part-offset-x old) (/ sx r))
            (voxel-part-offset-y new) (- (voxel-part-offset-y old) (/ sy r))
            (voxel-part-offset-z new) (- (voxel-part-offset-z old) (/ sz r))
            (voxel-part-visible-p new) (voxel-part-visible-p old)
            (voxel-part-parent new) (voxel-part-parent old))
      (replace (voxel-part-rotation new) (voxel-part-rotation old))
      ;; Les enfants suivent l'origine du parent, qui a bougé de −S dans son repère.
      (loop for child across (voxel-model-parts model)
            when (= index (voxel-part-parent child))
              do (incf (voxel-part-offset-x child) (/ sx r))
                 (incf (voxel-part-offset-y child) (/ sy r))
                 (incf (voxel-part-offset-z child) (/ sz r)))
      (setf (aref (voxel-model-parts model) index) new))
    new))

(defun resampled-part (old resolution)
  "Une copie de OLD à la finesse RESOLUTION, même place, même forme : plus
fine, chaque voxel devient k³ voxels de sa couleur ; moins fine, chaque
cellule de k³ voxels devient un voxel de la couleur la plus présente si elle
est au moins à moitié pleine, sinon vide (le détail est perdu)."
  (let* ((from (voxel-part-resolution old))
         (finer (> resolution from))
         (k (if finer (/ resolution from) (/ from resolution)))
         (size (mapcar (lambda (n) (if finer (* n k) (ceiling n k)))
                       (list (voxel-part-width old) (voxel-part-height old) (voxel-part-depth old)))))
    (when (some (lambda (n) (> n +voxel-max-size+)) size)
      (error "~a à la finesse ×~d ferait ~{~d~^ × ~} voxels : ~d au plus par axe."
             (voxel-part-name old) resolution size +voxel-max-size+))
    (let ((new (destructuring-bind (w h d) size
                 (make-voxel-part (voxel-part-name old) w h d :resolution resolution))))
      (if finer
          (dotimes (y (voxel-part-height new))
            (dotimes (z (voxel-part-depth new))
              (dotimes (x (voxel-part-width new))
                (let ((v (voxel-part-voxel old (floor x k) (floor y k) (floor z k))))
                  (when (plusp v) (setf (voxel-part-voxel new x y z) v))))))
          (let ((counts (make-array 256 :element-type 'fixnum))
                (half (/ (* k k k) 2)))
            (dotimes (y (voxel-part-height new))
              (dotimes (z (voxel-part-depth new))
                (dotimes (x (voxel-part-width new))
                  (fill counts 0)
                  (let ((filled 0))
                    (dotimes (dy k)
                      (dotimes (dz k)
                        (dotimes (dx k)
                          (let ((ox (+ (* x k) dx)) (oy (+ (* y k) dy)) (oz (+ (* z k) dz)))
                            (when (voxel-part-in-bounds-p old ox oy oz)
                              (let ((v (voxel-part-voxel old ox oy oz)))
                                (when (plusp v) (incf filled) (incf (aref counts v)))))))))
                    (when (>= filled half)
                      (setf (voxel-part-voxel new x y z)
                            (loop with best = 1 for i from 1 below 256
                                  when (> (aref counts i) (aref counts best)) do (setf best i)
                                  finally (return best))))))))))
      ;; Même place : pivot, décalage, rotation en blocs, inchangés.
      (setf (voxel-part-pivot-x new) (voxel-part-pivot-x old)
            (voxel-part-pivot-y new) (voxel-part-pivot-y old)
            (voxel-part-pivot-z new) (voxel-part-pivot-z old)
            (voxel-part-offset-x new) (voxel-part-offset-x old)
            (voxel-part-offset-y new) (voxel-part-offset-y old)
            (voxel-part-offset-z new) (voxel-part-offset-z old)
            (voxel-part-visible-p new) (voxel-part-visible-p old)
            (voxel-part-parent new) (voxel-part-parent old))
      (replace (voxel-part-rotation new) (voxel-part-rotation old))
      new)))

(defun doc-set-part-resolution (doc index resolution)
  "Finesse RESOLUTION (1, 2, 4 ou 8 voxels par bloc) pour la pièce INDEX :
Subdiviser (plus fine, la forme est gardée) ou Simplifier (moins fine, le
détail est perdu ; l'annulation le rend). Une entrée d'historique. Renvoie
la nouvelle pièce, ou NIL si la finesse ne change pas."
  (unless (member resolution *voxel-resolutions*)
    (error "Finesse ~a : ~{×~d~^, ~} seulement." resolution *voxel-resolutions*))
  (let* ((model (doc-model doc))
         (old (voxel-model-part model index)))
    (unless (= resolution (voxel-part-resolution old))
      (let ((new (resampled-part old resolution)))
        (with-structure-edit (doc (format nil "~:[Simplifier~;Subdiviser~] ~a : ×~d"
                                          (> resolution (voxel-part-resolution old))
                                          (voxel-part-name old) resolution))
          (setf (aref (voxel-model-parts model) index) new))
        new))))

(defun doc-toggle-isolate (doc)
  (setf (doc-isolated-p doc) (not (doc-isolated-p doc))))

(defun part-size (part axis)
  (ecase axis
    (0 (voxel-part-width part))
    (1 (voxel-part-height part))
    (2 (voxel-part-depth part))))

(defun doc-step-size (doc axis delta)
  "Agrandit (DELTA > 0) ou réduit la pièce active de DELTA cases sur AXIS :
centrée en X et Z, le bas fixe en Y."
  (let* ((part (doc-part doc))
         (size (list (voxel-part-width part) (voxel-part-height part) (voxel-part-depth part)))
         (new (max 1 (min +voxel-max-size+ (+ (nth axis size) delta)))))
    (unless (= new (nth axis size))
      (setf (nth axis size) new)
      (apply #'doc-resize-part doc (doc-active-part doc) (append size (list '(:center :low :center)))))))

(defun doc-cycle-parent (doc step)
  "Parent suivant (STEP 1) ou précédent (-1) de la pièce active parmi les
possibles : aucun, puis les pièces qui n'en descendent pas."
  (let* ((model (doc-model doc))
         (index (doc-active-part doc))
         (options (cons nil (loop for i below (voxel-model-part-count model)
                                  unless (part-descendant-p model i index) collect i)))
         (current (let ((p (voxel-part-parent (doc-part doc)))) (and (>= p 0) p)))
         (next (nth (mod (+ (position current options) step) (length options)) options)))
    (doc-set-part-parent doc index next)))
