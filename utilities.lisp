;;;; utilities.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3)
		   (compilation-speed 0)))

(defun db-null (x)
  (declare (inline db-null))
  (or (eq x nil) (eq x :null)))

(defun web-null (x)
  (declare (inline web-null))
  (or (eq x nil) (string= (string-trim '(#\Space #\Tab #\Newline) x) "")))

(defun not-web-null (x)
  (declare (inline not-web-null))
  (and x (string/= (string-trim '(#\Space #\Tab #\Newline) x) "")))

(defun not-db-null (x)
  (declare (inline not-db-null))
  (and x (not (eq x :null))))

(defun verify-db ()
  "check if the database exists and it is working"
  (with-connection +connect+
    (caar (my-query "select count(*) from users"))))

(defun my-error (msg &rest other-args)
  (redirect-to-front
   (apply #'format nil (format nil "Internal error, please report the following message to
                                    the site developer: ~a~%~%<br><br>" msg) other-args)))

(defun my-msg (msg &rest other-args)
  (redirect-to-front
    (apply #'format nil (format nil "~a~%~%<br><br>" msg) other-args)))

(defun my-gen-msg (page msg &rest other-args)
  (redirect-to page
	       (list "msg" (apply #'format nil (format nil "~a~%~%<br><br>" msg) other-args))))

(defun redirect-to (page &optional parameters)
  (let ((string-to-redirect (if parameters
				(format nil "/~a?~{~a=~a~^&~}" page (loop for p in parameters collect (url-encode p)))
				(concatenate 'string "/" page))))
    (redirect string-to-redirect)))

(defun redirect-to-front (msg)
  (redirect-to "manage" (list "err" msg)))

(defun format-time(time)
  (multiple-value-bind (second minute hour date month year day-of-week dst-p tz)
      (decode-universal-time time)
    (declare (ignore tz dst-p day-of-week))
    (format nil "~a/~a/~a - ~2,'0d:~2,'0d:~2,'0d" date month year hour minute second)))

(defun make-download-link(link)
  (format nil "/download?content=~a" link))

(defun create-db ()
  (with-connection +connect+
    (execute-file (merge-pathnames +db-scripts+ "createdb.sql")))
  (insert-tree (with-open-file (s (merge-pathnames +db-scripts+ "datav.txt"))
		 (parse-vocabulary-tree "documento" s))
	       (caar (my-query "select id from vocabularies where name = $1" "voc1"))))

