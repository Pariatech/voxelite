(in-package #:voxelite)

;;; L'état et le lancement. La boucle, UPDATE et DRAW viennent de game-kit : son
;;; GAME-STATE délègue à la scène courante.
;;;
;;; DEFVAR pour que *STATE* survive au rechargement.

(defvar *state* (make-game-state 'editor-scene))

(defun main ()
  "Ouvre la fenêtre, avec le serveur MCP. Thread principal (scripts/run.lisp)."
  (run-game :title "voxelite" :system :voxelite :width 1600 :height 1000 :fullscreen nil))
