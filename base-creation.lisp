;;;; bases.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(define-easy-handler (create-bas :uri "/create-bas")
    (name-bas voc-bas project-description prefix create-simple)
  (ensure-in-session)
  (when (caar (my-query "select is_base ($1)" name-bas))
    (redirect-to "operate-page"
		 (list "err" (format nil "Base ‘~a’ already existent." name-bas))))
  (destructuring-bind (voc-id voc-root)
      (car (my-query "select id, root from vocabularies where name = $1" voc-bas))
    (let ((unconnected (descriptors-not-connected voc-id voc-root)))
      (when unconnected
	(redirect-to "operate-page"
		     (list "err" (format nil "Base not created. The vocabulary has the
                           following descriptors not reachable from the root:
                           ~{~a~^, ~}. Please fix these first." unconnected)))))
    (cond (create-simple (create-simple name-bas voc-id project-description prefix))
	  (t (redirect-to "operate-page" (list "err" "Internal error 17"))))))

(defun create-simple (name-bas voc-id project-description prefix)
  (let* ((prefix-par (if (null-text-input prefix) :null prefix))
	 (new-bas-id (make-base voc-id name-bas project-description (get-current-user-id))))
    (if new-bas-id
	(progn
	  (set-current-base new-bas-id)
	  (redirect-to "operate-bas" (list "msg" "Base created")))
	(progn
	  (unset-current-base)
	  (redirect-to "operate-page" (list "err" "Internal error 19."))))))

;; " ("doc11":(n1: obj1
;;             n2: obj2)
;;   ("d1" - "doc1" "doc2")
;; "
