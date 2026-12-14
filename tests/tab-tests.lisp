(in-package #:voxelite/tests)

(def-suite tabs :in :voxelite :description "Onglets : plusieurs modèles ouverts.")
(in-suite tabs)

(defun named-doc (path)
  (voxelite::make-document :model (voxelite::make-new-model '(4 4 4)) :path path))

(test tabs-add-select-and-step
  (let* ((a (named-doc "/m/a.vxl"))
         (tabs (voxelite::make-tab-set a)))
    (is (= 1 (voxelite::tab-count tabs)))
    (is (= 1 (voxelite::tab-add tabs (named-doc "/m/b.vxl"))) "Le nouvel onglet devient l'actif.")
    (voxelite::tab-add tabs (named-doc "/m/c.vxl"))
    (is (= 2 (voxelite::tab-set-active tabs)))
    (is (= 0 (voxelite::tab-step tabs 1)) "Après le dernier, le premier.")
    (is (= 1 (voxelite::tab-step tabs -1)))
    (is (eq a (voxelite::tab-document (voxelite::tab-select tabs 0))))
    (is (= 2 (voxelite::tab-find tabs "/m/c.vxl")))
    (is (null (voxelite::tab-find tabs "/m/d.vxl")))
    (signals error (voxelite::tab-select tabs 3))
    (is (not (eq (voxelite::tab-view (voxelite::tab-at tabs 0))
                 (voxelite::tab-view (voxelite::tab-at tabs 1))))
        "Chaque onglet a sa vue.")))

(test tabs-remove-keeps-the-active-tab
  (let ((tabs (voxelite::make-tab-set (named-doc "/m/a.vxl"))))
    (voxelite::tab-add tabs (named-doc "/m/b.vxl"))
    (voxelite::tab-add tabs (named-doc "/m/c.vxl"))
    (voxelite::tab-select tabs 2)
    ;; Fermer un onglet avant l'actif : l'actif reste c.
    (voxelite::tab-remove tabs 0)
    (is (equal "c.vxl" (voxelite::doc-title (voxelite::tab-document (voxelite::current-tab tabs)))))
    ;; Fermer l'actif (le dernier) : son voisin.
    (voxelite::tab-remove tabs 1)
    (is (equal "b.vxl" (voxelite::doc-title (voxelite::tab-document (voxelite::current-tab tabs)))))))

(test tabs-refuse-to-lose-changes
  (let* ((doc (named-doc "/m/a.vxl"))
         (tabs (voxelite::make-tab-set doc)))
    (setf (voxelite::doc-modified-p doc) t)
    (signals error (voxelite::tab-remove tabs 0))
    (is (= 1 (voxelite::tab-count tabs)))
    ;; Avec force : fermé ; le dernier laisse un modèle neuf.
    (voxelite::tab-remove tabs 0 :force t)
    (is (= 1 (voxelite::tab-count tabs)))
    (let ((fresh (voxelite::tab-document (voxelite::current-tab tabs))))
      (is (not (eq doc fresh)))
      (is (null (voxelite::doc-path fresh))))))

(test titles-are-kept-per-document
  "Deux documents : leurs titres ne s'évincent pas (pas d'allocation à chaque image)."
  (let ((a (named-doc "/m/a.vxl")) (b (named-doc "/m/b.vxl")))
    (voxelite::doc-title a) (voxelite::doc-title b)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 1000) (voxelite::doc-title a) (voxelite::doc-title b))
      (is (< (- (sb-ext:get-bytes-consed) before) 1000)))
    (is (equal "a.vxl" (voxelite::doc-title a)))
    (is (equal "b.vxl" (voxelite::doc-title b)))))

(test rename-moves-the-file
  (let* ((dir (uiop:ensure-directory-pathname
               (uiop:merge-pathnames* "voxelite-rename/" (uiop:temporary-directory))))
         (old (merge-pathnames "vieux.vxl" dir))
         (new (merge-pathnames "neuf nom.vxl" dir))
         (other (merge-pathnames "autre.vxl" dir)))
    (ensure-directories-exist dir)
    (dolist (f (list old new other)) (when (probe-file f) (delete-file f)))
    (let ((doc (named-doc (namestring old))))
      (voxelite::doc-save doc)
      (voxelite::doc-save (named-doc (namestring other)))
      (is (equal (namestring new) (voxelite::doc-rename doc " neuf nom ")))
      (is (probe-file new))
      (is (not (probe-file old)) "Le fichier est renommé, pas copié.")
      (is (equal "neuf nom.vxl" (voxelite::doc-title doc)))
      (signals error (voxelite::doc-rename doc "autre") "Un fichier qui existe déjà.")
      (signals error (voxelite::doc-rename doc "a/b"))
      (signals error (voxelite::doc-rename doc "  "))
      (is (equal (namestring new) (voxelite::doc-rename doc "neuf nom")) "Même nom : rien."))
    ;; Jamais enregistré : le nom vaut pour le prochain enregistrement.
    (let ((doc (voxelite::make-document)))
      (voxelite::doc-rename doc "brouillon")
      (is (equal "brouillon.vxl" (voxelite::doc-title doc))))
    (dolist (f (list new other)) (when (probe-file f) (delete-file f)))))

(test directories-are-listed-and-filtered
  (let* ((dir (uiop:ensure-directory-pathname
               (uiop:merge-pathnames* "voxelite-list/" (uiop:temporary-directory))))
         (sub (merge-pathnames "Héros/" dir))
         (hidden (merge-pathnames ".cache/" dir)))
    (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)
    (ensure-directories-exist sub)
    (ensure-directories-exist hidden)
    (dolist (name '("Gobelin" "chevalier" "coffre"))
      (voxelite::doc-save (named-doc (namestring (merge-pathnames (format nil "~a.vxl" name) dir)))))
    (with-open-file (out (merge-pathnames "notes.txt" dir) :direction :output :if-exists :supersede)
      (write-line "pas un modèle" out))
    (let ((entries (voxelite::directory-entries dir)))
      (is (equal '(".." "Héros/" "chevalier" "coffre" "Gobelin") (mapcar #'first entries))
          "Parent, dossiers, puis les .vxl ; ni caché ni autre fichier.")
      (is (equal '(:parent :directory :file :file :file) (mapcar #'second entries)))
      (is (equal (namestring sub) (namestring (third (second entries)))))
      (is (equalp '(".." "chevalier" "coffre")
                  (map 'list #'first (voxelite::filter-entries entries "C"))))
      (is (equalp '(".." "Héros/") (map 'list #'first (voxelite::filter-entries entries "hé")))))
    (is (equal '("..") (mapcar #'first (voxelite::directory-entries sub))))
    (uiop:delete-directory-tree dir :validate t)))

(test model-file-in-checks-the-name
  (is (equal "/tmp/a/orc rouge.vxl"
             (namestring (voxelite::model-file-in "/tmp/a/" " orc rouge "))))
  (is (equal "/tmp/a/orc.vxl" (namestring (voxelite::model-file-in "/tmp/a" "orc"))))
  (signals error (voxelite::model-file-in "/tmp/a/" ""))
  (signals error (voxelite::model-file-in "/tmp/a/" "../orc")))
