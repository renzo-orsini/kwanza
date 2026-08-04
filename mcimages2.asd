;;;; mcimages2.asd

(asdf:defsystem #:mcimages2
  :description "Prototipo per il progetto mcimages"
  :author "Renzo Orsini <renzo.orsini@gmail.com>"
  :license  "MIT Licence"
  :version "0.0.1"
  :serial t
  :depends-on (#:hunchentoot #:cl-postgres #:postmodern
		      #:html-template #:zip #:cl-smtp)
  :components ((:file "package")
	       (:file "server-parameters")
	       (:file "utilities")
	       (:file "session")
	       (:file "queries")
	       (:file "dictionary")
	       (:file "users")
	       (:file "printer")
	       (:file "data")
	       (:file "parser")
	       (:file "parserb")
	       (:file "bases")
	       (:file "base-creation")
	       (:file "base-query")
	       (:file "artifacts")
	       (:file "files")
	       (:file "publish")
	       (:file "public")
               (:file "mcimages2")
	       (:file "lod")))
