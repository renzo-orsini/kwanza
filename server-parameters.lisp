(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defparameter +deploy+ (string= (machine-instance) "cammarosanoproject"))

(setf *DEFAULT-PATHNAME-DEFAULTS*
      (if +deploy+
	  #P"/home/cammarosano/.quicklisp/local-projects/mcimages2/"
	  #P"~/Projects/lisp/mcimages2/"))

(defparameter +db-port+ (if +deploy+ 5432 5433))

; (setf *DEFAULT-PATHNAME-DEFAULTS* (truename "./")) 

(defparameter +server-root+ (merge-pathnames "www/"))
(defparameter +server-errors+  (merge-pathnames "www/errors/"))
(defparameter +data-directories+ (merge-pathnames "www/data-directories/"))
(defparameter +raw-data-directories+ (merge-pathnames "data-directories/" ""))
(defparameter +server-port+ 9092)
(defparameter +db-scripts+ (merge-pathnames "sql/"))
(defparameter +connect+ (list "mcimages" +database-user+ +database-password+ "localhost" :port +db-port+))
(defparameter *log-sql-queries* (not +deploy+))

(defun my-query (query &rest args)
  (with-connection +connect+
    (when *log-sql-queries*
      (format *debug-io* "Query: ~a, with ~{~a ~}~%" query args))
    (eval `(query ,query ,@args))))

(defun my-direct-query (query)
  (with-connection +connect+
    (when *log-sql-queries*
      (format *debug-io* query))
    (eval `(query ,query))))

(defun my-simple-query (query &rest args)
  (when *log-sql-queries*
    (format *debug-io* "Query: ~a, with ~{~a ~}~%" query args))
  (eval `(query ,query ,@args)))

(defun my-simple-execute (query &rest args)
  (when *log-sql-queries*
    (format *debug-io* "Query: ~a, with ~{~a ~}~%" query args))
  (eval `(execute ,query ,@args)))

(defparameter +proj-names+ nil); (mapcar #'car (my-query "select name from projects")))
