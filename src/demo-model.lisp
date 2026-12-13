(in-package #:voxelite)

;;; Modèle de démonstration, en attendant l'ouverture de fichiers (jalon 2) : un
;;; socle, une tour crénelée enfant du socle, un drapeau enfant de la tour,
;;; tourné autour de sa hampe. Couleurs de la palette par défaut (voir
;;; DEFAULT-VOXEL-PALETTE : 1 à 15 gris, puis 15 teintes de 16 nuances).

(defun palette-index (hue shade)
  "Index de la palette par défaut : teinte 0 à 14, nuance 0 (sombre) à 15."
  (+ 16 (* 16 hue) shade))

(defun fill-box (part x0 y0 z0 x1 y1 z1 color)
  "Remplit la boîte (X0 Y0 Z0)–(X1 Y1 Z1), bornes comprises."
  (loop for x from x0 to x1
        do (loop for y from y0 to y1
                 do (loop for z from z0 to z1
                          do (setf (voxel-part-voxel part x y z) color)))))

(defun make-demo-model ()
  (let* ((model (make-voxel-model))
         (base (make-voxel-part "socle" 16 2 16 :offset '(-8 0 -8)))
         (tower (make-voxel-part "tour" 6 13 6 :offset '(2 2 2)))
         (flag (make-voxel-part "drapeau" 6 7 1 :pivot '(0.5 0 0.5) :offset '(2.5 13 2.5))))
    ;; Socle : dalles en damier, herbe sur le dessus, un chemin.
    (fill-box base 0 0 0 15 0 15 8)
    (dotimes (x 16)
      (dotimes (z 16)
        (setf (voxel-part-voxel base x 1 z)
              (if (<= 9 x 11) (if (evenp (+ x z)) 10 11) (palette-index 5 (if (evenp (+ x z)) 6 7))))))
    ;; Tour : murs de pierre, porte, fenêtres, créneaux.
    (fill-box tower 0 0 0 5 10 5 9)
    (fill-box tower 1 0 1 4 10 4 0)
    (fill-box tower 1 0 0 4 0 4 7)                           ; sol
    (fill-box tower 2 0 5 3 2 5 0)                           ; porte (+Z)
    (fill-box tower 0 6 2 0 7 3 0)                           ; fenêtre (-X)
    (fill-box tower 5 6 2 5 7 3 0)                           ; fenêtre (+X)
    (fill-box tower 0 11 0 5 11 5 10)                        ; corniche
    (loop for (x z) in '((0 0) (2 0) (4 0) (5 1) (5 3) (5 5) (3 5) (1 5) (0 4) (0 2))
          do (setf (voxel-part-voxel tower x 12 z) 10))
    ;; Drapeau : hampe en X = 0, étoffe rouge à bande jaune.
    (fill-box flag 0 0 0 0 6 0 (palette-index 1 4))
    (fill-box flag 1 3 0 5 6 0 (palette-index 0 8))
    (fill-box flag 1 4 0 5 4 0 (palette-index 2 12))
    (voxel-model-add-part model base)
    (voxel-model-add-part model tower "socle")
    (voxel-model-add-part model flag "tour")
    (quat-from-axis-angle! (voxel-part-rotation flag) 0f0 1f0 0f0 0.6f0)
    model))
