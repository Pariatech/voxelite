(in-package #:voxelite)

;;; Export OBJ : un objet (o) par pièce visible, en pose de repos dans le repère
;;; du modèle, maillage glouton ; la couleur vient de la texture palette
;;; (256 × 1, à côté : NOM-palette.png) par une coordonnée de texture par index.
;;; Avec NOM.mtl. SCALE : taille d'un voxel dans le fichier.

(defparameter *exports-directory* "exports/" "Dossier des exports, relatif au projet.")

(defun export-path (name type)
  "NAME tel quel s'il est absolu, sinon dans *EXPORTS-DIRECTORY* ; extension TYPE."
  (let ((pathname (make-pathname :type type :defaults (pathname name))))
    (if (uiop:absolute-pathname-p pathname)
        pathname
        (merge-pathnames pathname (uiop:ensure-directory-pathname *exports-directory*)))))

(defparameter *obj-normals* '((1 0 0) (-1 0 0) (0 1 0) (0 -1 0) (0 0 1) (0 0 -1)))

(defun palette-u (index)
  "Coordonnée U du texel de l'index INDEX dans la texture palette."
  (/ (+ index 0.5d0) 256))

(defun safe-name (name)
  (substitute-if #\_ (lambda (c) (or (char= c #\Space) (char= c #\Tab))) name))

(defun export-obj (model path &key (scale 1))
  "Écrit MODEL en OBJ dans PATH (+ .mtl et la texture palette à côté). Renvoie
les chemins écrits."
  (let* ((path (pathname path))
         (base (pathname-name path))
         (mtl (make-pathname :type "mtl" :defaults path))
         (png (make-pathname :name (format nil "~a-palette" base) :type "png" :defaults path))
         (pose (rest-pose model))
         (scale (float scale 1d0)))
    (ensure-directories-exist path)
    (write-octets (palette-png (voxel-model-palette model)) png)
    (with-open-file (s mtl :direction :output :if-exists :supersede)
      (format s "# voxelite~%newmtl palette~%Ka 1 1 1~%Kd 1 1 1~%Ks 0 0 0~%illum 1~%map_Kd ~a~%"
              (file-namestring png)))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (let ((vertex-base 0) (normal-base 0))
        (format s "# voxelite : ~d pièce~:p~%mtllib ~a~%" (voxel-model-part-count model) (file-namestring mtl))
        ;; Une coordonnée de texture par index de palette (vt i+1 pour l'index i).
        (dotimes (i 256) (format s "vt ~,6f 0.5~%" (palette-u i)))
        (loop for part across (voxel-model-parts model)
              for index from 0
              for matrix = (voxel-pose-matrix pose index)
              for quads = (greedy-quads part)
              when (and (voxel-part-visible-p part) quads)
                do (format s "o ~a~%usemtl palette~%" (safe-name (voxel-part-name part)))
                   ;; Les six normales (+X -X +Y -Y +Z -Z), tournées par la pose.
                   (multiple-value-bind (ox oy oz) (mat4-transform-point matrix 0f0 0f0 0f0)
                     (dolist (n *obj-normals*)
                       (multiple-value-bind (x y z) (apply #'mat4-transform-point matrix
                                                           (mapcar (lambda (c) (float c 1f0)) n))
                         (format s "vn ~,6f ~,6f ~,6f~%" (- x ox) (- y oy) (- z oz)))))
                   (dolist (polygon (quad-polygons quads))
                     (dolist (c polygon)
                       (multiple-value-bind (x y z)
                           (mat4-transform-point matrix (float (first c) 1f0) (float (second c) 1f0)
                                                 (float (third c) 1f0))
                         (format s "v ~,6f ~,6f ~,6f~%" (* scale x) (* scale y) (* scale z)))))
                   ;; Une face par polygone (ses points alignés compris : étanche).
                   (loop for q in quads
                         for polygon in (quad-polygons quads)
                         for n = (+ normal-base 1 (position (list (quad-nx q) (quad-ny q) (quad-nz q))
                                                            *obj-normals* :test #'equal))
                         do (format s "f~{ ~d/~d/~d~}~%"
                                    (loop for corner from 1 to (length polygon)
                                          append (list (+ vertex-base corner) (1+ (quad-color q)) n)))
                            (incf vertex-base (length polygon)))
                   (incf normal-base 6))))
    (list (namestring path) (namestring mtl) (namestring png))))
