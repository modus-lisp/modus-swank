;;;; modus-swank.asd -- the swank backend for Modus, for SLIME's swank and for micros (Lem's fork
;;;; of it).  Neither knows Modus; both pick a backend file by implementation feature and Modus
;;;; matches none, so they load their portable files only.  This supplies the rest from one source,
;;;; backend.lisp, read into whichever backend package is there (swank/backend or micros/backend).
;;;;
;;;; A backend function is found on its name's property list, so an implementation can be installed
;;;; before or after the interface is defined.  One is needed WHILE the host loads -- its gray.lisp
;;;; asks GRAY-PACKAGE-NAME at read time -- so each host has a prelude system that makes the backend
;;;; package and installs that one, and the full backend system depends on the prelude and the host.

(defsystem "modus-swank"
  :description "The swank backend for Modus, installed into micros (Lem's swank)."
  :depends-on ("modus-swank/micros"))

(defsystem "modus-swank/micros-prelude"
  :description "What micros asks of a backend while it loads.  Load before micros."
  :components ((:file "package") (:file "micros-prelude" :depends-on ("package"))))

(defsystem "modus-swank/micros"
  :description "Micros with the Modus backend."
  :depends-on ("modus-swank/micros-prelude" "micros")
  :components ((:file "backend")))
