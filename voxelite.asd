(asdf:defsystem #:voxelite
  :description "Éditeur de modèles en voxels (Common Lisp, game-kit, raylib)."
  :author "Gabriel Pariat"
  :license "MIT"
  :depends-on (#:game-kit)
  :serial t
  :pathname "src"
  :in-order-to ((asdf:test-op (asdf:test-op #:voxelite/tests)))
  :components ((:file "package")
               (:file "view")
               (:file "demo-model")
               (:file "history")
               (:file "document")
               (:file "edit")
               (:file "sculpt")
               (:file "selection")
               (:file "parts")
               (:file "animation")
               (:file "export/png")
               (:file "export/greedy")
               (:file "export/obj")
               (:file "export/gltf")
               (:file "pick")
               (:file "tools")
               (:file "ui")
               (:file "panels")
               (:file "parts-panel")
               (:file "cursor")
               (:file "gizmo")
               (:file "editor-scene")
               (:file "export/sprites")
               (:file "mcp-tools")
               (:file "main")))

(asdf:defsystem #:voxelite/tests
  :depends-on (#:voxelite #:fiveam)
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "view-tests")
               (:file "demo-tests")
               (:file "edit-tests")
               (:file "shape-tests")
               (:file "selection-tests")
               (:file "part-tests")
               (:file "export-tests")
               (:file "animation-tests")
               (:file "gizmo-tests")
               (:file "resolution-tests")
               (:file "sculpt-tests"))
  :perform (asdf:test-op (o c)
             (unless (uiop:symbol-call :fiveam :run! :voxelite)
               (error "Des tests ont échoué."))))
