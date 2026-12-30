(in-package #:asdf-user)

(defsystem "mcclim-mezzano"
  :description "Native Mezzano compositor backend for McCLIM"
  :depends-on ("clim-core" "mcclim-render" "mcclim-fonts/truetype")
  :serial t
  :components ((:file "package")
               (:file "port")
               (:file "graft")
               (:file "mirror")
               (:file "medium")
               (:file "events")))
