;;;; session.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3)
		   (compilation-speed 0)))

(defun ensure-in-session ()
  (start-session)
  (unless (session-value 'user)
    (redirect-to-front "Error. This site can be used only with valid username and password.
                       Please insert valid username and password.")))

(defun verify-session (sess)
  (session-value 'user sess))

(defun current-users-with-times ()
  (session-gc)
  (loop for (nil . s) in (session-db cur-acceptor)
	collect (list :user (caar (my-query "select email from users where id = $1" (session-value 'user s)))
		      :time (float (/ (session-max-time s) 60)))))

(define-easy-handler (do-frontpage :uri "/manage") (err)
  (when (and err *session*)
    (remove-session *session*))
  (let* ((tmpl-name (merge-pathnames +server-root+ "manage.tmpl"))
 	 (def-base (get-default-base-id))
	 (null-def-base (db-null def-base))
	 (na (length (session-db cur-acceptor))))
    (unless null-def-base
      (set-current-base def-base))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template 
       tmpl-name (list :err err :null_def_base null-def-base :def_base (get-current-base-name)
		       :base_desc (unless null-def-base (base-summary def-base))
		       :na na :mytable '())
       :stream stream))))

(define-easy-handler (do-logout :uri "/logout") ()
  (when *session*
    (remove-session *session*))
  (redirect-to-front nil))



