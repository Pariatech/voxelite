(in-package #:voxelite)

;;; Animation : clips, images clés, lecture.
;;;
;;; Les clips sont dans le modèle (game-kit : VOXEL-CLIP, pistes par nom de
;;; pièce). Une image clé donne la rotation de la pièce autour de son pivot
;;; (elle remplace la rotation de repos) et un déplacement ajouté à son
;;; décalage de repos. L'éditeur compte en images (*ANIMATION-FPS* par
;;; seconde) : les temps du fichier sont image / *ANIMATION-FPS*.
;;;
;;; Les clips sont des valeurs : chaque changement remplace le clip par un
;;; nouveau, dans WITH-STRUCTURE-EDIT (les clips sont dans l'instantané), pour
;;; annuler. Le document garde le clip actif, l'image courante, la lecture et
;;; le mode Animer (la vue montre la pose du clip ; les voxels s'éditent au
;;; repos, hors de ce mode).

(defparameter *animation-fps* 24 "Images par seconde de la timeline.")
(defparameter *speeds* #(0.25f0 0.5f0 1f0 2f0) "Vitesses de lecture.")
(defparameter *speed-labels* #("x0.25" "x0.5" "x1" "x2"))
(defparameter *key-rotation-step* 15 "Degrés par clic ou flèche (Maj : 5).")

(defun frame-time (frame)
  (/ (float frame 1f0) (float *animation-fps* 1f0)))

(defun time-frame (time)
  (round (* time *animation-fps*)))

(defun clip-frames (clip)
  "Durée de CLIP en images."
  (max 1 (time-frame (voxel-clip-duration clip))))

;;; Clips comme valeurs

(defun map-model-clips (model function)
  "Remplace chaque clip de MODEL par (FUNCTION clip)."
  (let ((clips (voxel-model-clips model)))
    (dotimes (i (length clips))
      (setf (aref clips i) (funcall function (aref clips i))))))

(defun clip-replace-tracks (clip function)
  "Nouveau clip dont les pistes sont (FUNCTION piste) : une piste, ou NIL pour
la retirer."
  (copy-voxel-clip clip :tracks (remove nil (map 'list function (voxel-clip-tracks clip)))))

(defun same-time-p (a b)
  (< (abs (- a b)) 1f-4))

(defun track-key-at (track time)
  (and track (find-if (lambda (key) (same-time-p (voxel-key-time key) time)) (voxel-track-keys track))))

(defun clip-with-key (clip part-name key)
  "CLIP avec KEY dans la piste de PART-NAME (remplace celle du même temps)."
  (let* ((track (voxel-clip-track clip part-name))
         (keys (cons key (and track (remove-if (lambda (k) (same-time-p (voxel-key-time k) (voxel-key-time key)))
                                                (coerce (voxel-track-keys track) 'list)))))
         (new (make-voxel-track part-name keys)))
    (copy-voxel-clip clip :tracks (cons new (remove track (coerce (voxel-clip-tracks clip) 'list))))))

(defun clip-without-key (clip part-name time)
  (clip-replace-tracks clip (lambda (track)
                              (if (string= part-name (voxel-track-part track))
                                  (make-voxel-track part-name
                                                    (remove-if (lambda (k) (same-time-p (voxel-key-time k) time))
                                                               (coerce (voxel-track-keys track) 'list)))
                                  track))))

(defun rename-tracks (model old new)
  "Les pistes de la pièce OLD s'appellent NEW."
  (map-model-clips model (lambda (clip)
                           (clip-replace-tracks clip (lambda (track)
                                                       (if (string= old (voxel-track-part track))
                                                           (make-voxel-track new (voxel-track-keys track))
                                                           track))))))

(defun remove-tracks (model names)
  "Retire les pistes des pièces NAMES."
  (map-model-clips model (lambda (clip)
                           (clip-replace-tracks clip (lambda (track)
                                                       (unless (member (voxel-track-part track) names
                                                                       :test #'string=)
                                                         track))))))

(defun shift-keys-for-pivot (model part old-x old-y old-z)
  "Le pivot de PART a bougé de OLD à son pivot actuel, son décalage corrigé
pour le repos (SHIFT-OFFSET-FOR-PIVOT) : corrige le déplacement de chaque
image clé pour que la pose animée ne bouge pas non plus :
déplacement + R0·(p − p') − Rk·(p − p')."
  (let ((dx (- old-x (voxel-part-pivot-x part)))
        (dy (- old-y (voxel-part-pivot-y part)))
        (dz (- old-z (voxel-part-pivot-z part)))
        (name (voxel-part-name part)))
    (multiple-value-bind (rx ry rz) (quat-rotate (voxel-part-rotation part) dx dy dz)
      (map-model-clips
       model (lambda (clip)
               (clip-replace-tracks
                clip (lambda (track)
                       (if (string= name (voxel-track-part track))
                           (make-voxel-track
                            name (map 'list (lambda (key)
                                              (multiple-value-bind (kx ky kz)
                                                  (quat-rotate (voxel-key-rotation key) dx dy dz)
                                                (make-voxel-key (voxel-key-time key)
                                                                :offset (list (+ (voxel-key-x key) (- rx kx))
                                                                              (+ (voxel-key-y key) (- ry ky))
                                                                              (+ (voxel-key-z key) (- rz kz)))
                                                                :rotation (voxel-key-rotation key)
                                                                :interpolation (voxel-key-interpolation key))))
                                      (voxel-track-keys track)))
                           track))))))))

(defun unique-clip-name (model base)
  (if (not (voxel-model-clip model base))
      base
      (loop for n from 2
            for name = (format nil "~a ~d" base n)
            unless (voxel-model-clip model name) return name)))

;;; Le clip actif

(defun doc-clip (doc)
  "Le clip actif, ou NIL."
  (let ((index (doc-clip-index doc)))
    (and index (voxel-model-clip (doc-model doc) index))))

(defun doc-fix-active-clip (doc)
  "Garde le clip actif valide (après une annulation…) et l'image dans sa durée."
  (let ((count (length (voxel-model-clips (doc-model doc)))))
    (setf (doc-clip-index doc)
          (cond ((zerop count) nil)
                ((null (doc-clip-index doc)) 0)
                (t (min (doc-clip-index doc) (1- count)))))
    (let ((clip (doc-clip doc)))
      (when clip
        (setf (doc-time doc) (min (doc-time doc) (voxel-clip-duration clip)))))))

(defun clip-index (doc designator)
  "Index du clip DESIGNATOR (index ou nom ; NIL : l'actif)."
  (let ((model (doc-model doc)))
    (cond ((null designator) (or (doc-clip-index doc) (error "Pas de clip.")))
          ((voxel-model-clip model designator)
           (position (voxel-model-clip model designator) (voxel-model-clips model)))
          (t (error "Pas de clip ~s." designator)))))

(defun doc-set-active-clip (doc index)
  (let ((count (length (voxel-model-clips (doc-model doc)))))
    (when (plusp count)
      (setf (doc-clip-index doc) (mod index count)
            (doc-time doc) 0f0
            (doc-playing-p doc) nil))))

(defun doc-add-clip (doc &key (name "clip") (frames *animation-fps*) (loop t))
  "Nouveau clip de FRAMES images, qui devient l'actif ; passe en mode Animer.
Renvoie son index."
  (let* ((model (doc-model doc))
         (name (unique-clip-name model name)))
    (with-structure-edit (doc (format nil "Nouveau clip ~a" name) :deselect nil)
      (voxel-model-add-clip model (make-voxel-clip name (frame-time (max 1 frames)) :loop loop)))
    (setf (doc-animating-p doc) t)
    (doc-set-active-clip doc (1- (length (voxel-model-clips model))))
    (doc-clip-index doc)))

(defun doc-delete-clip (doc &optional designator)
  (let* ((model (doc-model doc))
         (index (clip-index doc designator))
         (clip (voxel-model-clip model index)))
    (with-structure-edit (doc (format nil "Supprimer le clip ~a" (voxel-clip-name clip)) :deselect nil)
      (let ((clips (voxel-model-clips model)))
        (replace clips clips :start1 index :start2 (1+ index))
        (decf (fill-pointer clips))))
    (doc-fix-active-clip doc)
    (voxel-clip-name clip)))

(defun doc-set-clip (doc designator &key (name nil name-p) (frames nil frames-p) (loop nil loop-p))
  "Change le nom, la durée (en images) ou la boucle d'un clip. Raccourcir un
clip garde ses images clés (au-delà, elles ne se jouent plus)."
  (let* ((model (doc-model doc))
         (index (clip-index doc designator))
         (clip (voxel-model-clip model index)))
    (when name-p
      (when (zerop (length name)) (error "Nom vide."))
      (let ((other (voxel-model-clip model name)))
        (when (and other (not (eq other clip)))
          (error "Un autre clip s'appelle déjà ~s." name))))
    (with-structure-edit (doc (format nil "Clip ~a" (voxel-clip-name clip)) :deselect nil)
      (setf (aref (voxel-model-clips model) index)
            (copy-voxel-clip clip :name (if name-p name (voxel-clip-name clip))
                                  :duration (if frames-p (frame-time (max 1 frames)) (voxel-clip-duration clip))
                                  :loop (if loop-p loop (voxel-clip-loop-p clip)))))
    (doc-fix-active-clip doc)
    (aref (voxel-model-clips model) index)))

(defun doc-step-duration (doc delta)
  (let ((clip (or (doc-clip doc) (error "Pas de clip."))))
    (doc-set-clip doc nil :frames (max 1 (+ (clip-frames clip) delta)))))

;;; Temps et lecture

(defun doc-frame (doc)
  (time-frame (doc-time doc)))

(defun doc-set-frame (doc frame)
  "Va à l'image FRAME, bornée au clip ; arrête la lecture."
  (let ((clip (doc-clip doc)))
    (setf (doc-playing-p doc) nil
          (doc-time doc) (if clip (frame-time (max 0 (min frame (clip-frames clip)))) 0f0))))

(defun doc-toggle-play (doc)
  (let ((clip (doc-clip doc)))
    (when clip
      (setf (doc-animating-p doc) t)
      (when (and (not (doc-playing-p doc)) (not (voxel-clip-loop-p clip))
                 (>= (doc-time doc) (voxel-clip-duration clip)))
        ;; Relancer un clip fini : depuis le début.
        (setf (doc-time doc) 0f0))
      (setf (doc-playing-p doc) (not (doc-playing-p doc))))))

(defun doc-advance (doc dt)
  "Avance la lecture de DT secondes. Sans allocation."
  (let ((clip (doc-clip doc)))
    (when (and clip (doc-playing-p doc) (doc-animating-p doc))
      (let ((duration (voxel-clip-duration clip))
            (time (+ (doc-time doc) (* (float dt 1f0) (svref *speeds* (doc-speed doc))))))
        (declare (type single-float duration time))
        (cond ((< time duration) (setf (doc-time doc) time))
              ((voxel-clip-loop-p clip) (setf (doc-time doc) (mod time duration)))
              (t (setf (doc-time doc) duration (doc-playing-p doc) nil)))))))

(defun doc-toggle-animate (doc)
  (doc-commit-floating doc)
  (setf (doc-animating-p doc) (not (doc-animating-p doc))
        (doc-playing-p doc) nil))

(defun doc-pose-clip (doc)
  "Le clip à montrer : l'actif en mode Animer, sinon NIL (repos)."
  (and (doc-animating-p doc) (doc-clip doc)))

(defun key-frames (doc &optional part-index)
  "Images des clés du clip actif : de la pièce PART-INDEX, ou de toutes."
  (let ((clip (doc-clip doc)))
    (when clip
      (sort (remove-duplicates
             (loop for track across (voxel-clip-tracks clip)
                   when (or (null part-index)
                            (string= (voxel-track-part track)
                                     (voxel-part-name (voxel-model-part (doc-model doc) part-index))))
                     append (map 'list (lambda (k) (time-frame (voxel-key-time k))) (voxel-track-keys track))))
            #'<))))

(defun doc-jump-key (doc direction)
  "Va à la clé suivante (DIRECTION 1) ou précédente (-1), toutes pièces."
  (let* ((frame (doc-frame doc))
         (frames (key-frames doc))
         (target (if (plusp direction)
                     (find-if (lambda (f) (> f frame)) frames)
                     (find-if (lambda (f) (< f frame)) frames :from-end t))))
    (when target (doc-set-frame doc target))
    target))

;;; Images clés

(defun part-sample (doc index &optional (time (doc-time doc)))
  "Rotation (quaternion neuf) et déplacement de la pièce INDEX au temps TIME
du clip actif : sa piste, sinon le repos."
  (let* ((part (voxel-model-part (doc-model doc) index))
         (clip (doc-clip doc))
         (track (and clip (voxel-clip-track clip (voxel-part-name part))))
         (q (make-quat)))
    (if track
        (multiple-value-bind (x y z) (voxel-track-sample track (float time 1f0) q)
          (values q x y z))
        (progn (replace q (voxel-part-rotation part))
               (values q 0f0 0f0 0f0)))))

(defun ensure-clip (doc)
  "Le clip actif ; en crée un s'il n'y en a pas."
  (or (doc-clip doc)
      (progn (doc-add-clip doc) (doc-clip doc))))

(defun key-at-frame (doc index frame)
  "La clé de la pièce INDEX à l'image FRAME du clip actif, ou NIL."
  (let ((clip (doc-clip doc)))
    (and clip (track-key-at (voxel-clip-track clip (voxel-part-name (voxel-model-part (doc-model doc) index)))
                            (frame-time frame)))))

(defun segment-interpolation (doc index frame)
  "Le mode d'interpolation qui vaut à l'image FRAME pour la pièce INDEX : celui
de la clé à cette image ou de la précédente ; NIL sans clé avant."
  (let* ((clip (doc-clip doc))
         (track (and clip (voxel-clip-track clip (voxel-part-name (voxel-model-part (doc-model doc) index)))))
         (time (+ (frame-time frame) 1f-4))
         (mode nil))
    (when track
      (loop for key across (voxel-track-keys track)
            while (<= (voxel-key-time key) time)
            do (setf mode (voxel-key-interpolation key))))
    mode))

(defun doc-set-key (doc index frame &key rotation offset interpolation (label "Clé"))
  "Pose une image clé de la pièce INDEX à l'image FRAME du clip actif (créé au
besoin) : ROTATION (quaternion ou liste x y z w), OFFSET (déplacement x y z)
et INTERPOLATION (:LINEAR, :SMOOTH, :STEP, jusqu'à la clé suivante) ; ce qui
n'est pas donné garde la valeur courante de la pièce à cette image (le mode :
celui de la clé qui y est déjà, sinon celui qui vaut à cette image, sinon
linéaire). Renvoie la clé."
  (let* ((clip (ensure-clip doc))
         (model (doc-model doc))
         (part (voxel-model-part model index))
         (time (frame-time (max 0 frame))))
    (multiple-value-bind (q x y z) (part-sample doc index time)
      (let ((key (make-voxel-key time :offset (or offset (list x y z))
                                      :rotation (or rotation q)
                                      :interpolation (or interpolation
                                                         (segment-interpolation doc index frame)
                                                         :linear))))
        (with-structure-edit (doc (format nil "~a ~a (image ~d)" label (voxel-part-name part) frame)
                              :deselect nil)
          (setf (aref (voxel-model-clips model) (doc-clip-index doc))
                (clip-with-key clip (voxel-part-name part) key)))
        key))))

(defun doc-delete-key (doc index frame)
  "Retire l'image clé de la pièce INDEX à l'image FRAME. Renvoie vrai s'il y en avait une."
  (let* ((clip (doc-clip doc))
         (model (doc-model doc))
         (part (voxel-model-part model index))
         (time (frame-time frame)))
    (when (and clip (track-key-at (voxel-clip-track clip (voxel-part-name part)) time))
      (with-structure-edit (doc (format nil "Retirer la clé ~a (image ~d)" (voxel-part-name part) frame)
                            :deselect nil)
        (setf (aref (voxel-model-clips model) (doc-clip-index doc))
              (clip-without-key clip (voxel-part-name part) time)))
      t)))

(defun doc-key-rotate (doc axis degrees &optional (index (doc-active-part doc)))
  "Tourne la pièce INDEX de DEGREES autour de l'axe AXIS (0 X, 1 Y, 2 Z) de son
parent, à l'image courante : une clé posée ou changée."
  (multiple-value-bind (q) (part-sample doc index)
    (let ((r (make-quat)))
      (quat-from-axis-angle! r (if (= axis 0) 1f0 0f0) (if (= axis 1) 1f0 0f0) (if (= axis 2) 1f0 0f0)
                             (float (* degrees (/ pi 180)) 1f0))
      (doc-set-key doc index (doc-frame doc) :rotation (quat-normalize! (quat-mul! q r q))
                                             :label "Tourner"))))

(defun doc-key-move (doc dx dy dz &optional (index (doc-active-part doc)))
  "Déplace la pièce INDEX de (DX DY DZ) à l'image courante : une clé posée ou changée."
  (multiple-value-bind (q x y z) (part-sample doc index)
    (declare (ignore q))
    (doc-set-key doc index (doc-frame doc) :offset (list (+ x dx) (+ y dy) (+ z dz)) :label "Déplacer")))

(defun doc-set-interpolation (doc index frame mode)
  "Le mode MODE (:LINEAR, :SMOOTH, :STEP) pour la clé de la pièce INDEX à
l'image FRAME, posée au besoin : il vaut jusqu'à la clé suivante."
  (doc-set-key doc index frame :interpolation mode
                               :label (case mode (:step "Palier") (:smooth "Doux") (t "Linéaire"))))

(defparameter *interpolation-cycle* '(:linear :smooth :step))

(defun doc-cycle-interpolation (doc &optional (index (doc-active-part doc)))
  "Mode suivant (linéaire, doux, palier) pour la clé de l'image courante."
  (let* ((frame (doc-frame doc))
         (mode (or (segment-interpolation doc index frame) :linear)))
    (doc-set-interpolation doc index frame
                           (or (second (member mode *interpolation-cycle*)) (first *interpolation-cycle*)))))
