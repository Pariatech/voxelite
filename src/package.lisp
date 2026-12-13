(defpackage #:voxelite
  ;; Le noyau (boucle, serveur MCP, console, rendu 3D, maths) vient de game-kit
  ;; (../game-kit).
  (:use #:cl #:game-kit)
  (:export #:main #:editor-scene
           #:view #:make-view #:view-mode #:view-target-x #:view-target-y #:view-target-z
           #:view-distance #:view-orbit #:view-pan #:view-zoom #:view-raise #:view-toggle-fly
           #:view-fly #:view-frame #:view-apply))
