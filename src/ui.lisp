(in-package #:voxelite)

;;; Petits outils d'interface, sans allocation : rectangles, boutons, nombres.
;;; L'interface est décrite par des fonctions de mise en page (positions en
;;; points de la fenêtre) que le dessin et les clics partagent.

(defun point-in-rect-p (px py x y width height)
  (and (<= x px) (< px (+ x width)) (<= y py) (< py (+ y height))))

(declaim (inline argb-color))
(defun argb-color (argb)
  "Couleur raylib (uint32, rouge dans l'octet bas) depuis #xAARRGGBB, opaque."
  (declare (type (unsigned-byte 32) argb))
  (logior (ldb (byte 8 16) argb) (ash (ldb (byte 8 8) argb) 8)
          (ash (ldb (byte 8 0) argb) 16) #xff000000))

(defun draw-frame (x y width height thickness color)
  "Contour d'un rectangle, vers l'intérieur."
  (draw-rectangle x y width thickness color)
  (draw-rectangle x (- (+ y height) thickness) width thickness color)
  (draw-rectangle x y thickness height color)
  (draw-rectangle (- (+ x width) thickness) y thickness height color))

(defun draw-button (label x y width height active hover size)
  (draw-rectangle x y width height (cond (active '(70 110 180)) (hover '(62 66 76)) (t '(48 51 59))))
  (draw-text label (+ x 8) (+ y (floor (- height size) 2)) size (if active :white :lightgray)))

(defun draw-number (number buffer x y size color)
  "Écrit NUMBER (un fixnum) en (X Y) par le tampon BUFFER (MAKE-TEXT-BUFFER).
Renvoie la largeur dessinée."
  (let ((text (write-integer-into number buffer)))
    (draw-text text x y size color)
    (measure-text text size)))

(defun draw-label (text x y size color)
  "Dessine TEXT ; renvoie sa largeur."
  (draw-text text x y size color)
  (measure-text text size))

;;; Touches de modification

(defun shift-down-p ()
  (or (key-down-p :key-left-shift) (key-down-p :key-right-shift)))

(defun command-down-p ()
  "Ctrl, ou Cmd sous macOS."
  (or (key-down-p :key-left-control) (key-down-p :key-right-control)
      (key-down-p :key-left-super) (key-down-p :key-right-super)))

(defun alt-down-p ()
  (or (key-down-p :key-left-alt) (key-down-p :key-right-alt)))
