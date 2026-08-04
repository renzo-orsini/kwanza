;;;; publish.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(define-easy-handler (publish :uri "/publish") (err msg)
  (ensure-in-session)
  (break "inside publish")
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (tmpl-name (merge-pathnames +server-root+ "publish.tmpl"))
	 (proj-name (caar (my-query "select name from projects where base = $1" base-id)))
	 (proj-created (not (db-null proj-name)))
	 (link (format nil "http://~a:9092/~a" (if +deploy+ "193.205.136.56" "127.0.0.1") proj-name))
	 (full-link (format nil "<a href=~a>Try it</a>" link)))
    (break (format nil "link = ~a; full link = ~a" link full-link))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :error err
	     :result msg
	     :proj-created proj-created
	     :proj-name proj-name
	     :server-link link
	     :full-link full-link
	     :base-name base-name)
       :stream stream))))

(define-easy-handler (unpublish :uri "/unpublish") ()
  (ensure-in-session)
  (let ((proj-id (caar (my-query "select id from projects where base = $1"
				 (get-current-base-id))))
	(reply (list "msg" "Operation successful")))
    (if proj-id
	(let ((proj-name (caar (my-query "select name from projects where id = $1" proj-id))))
	  (my-query "delete from projects where id = $1" proj-id)
	  (setf +proj-names+ (remove proj-name +proj-names+ :test #'string=)))
	(setf reply (list "err" "Internal error 2083. Base not unpublished.")))
    (redirect-to "publish" reply)))

(define-easy-handler (do-publish :uri "/do-publish") (identifier)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (reply (list "msg" "Operation successful"))
	 (list (car (my-query "select name, base from projects
                   where name = $1 or base = $2" identifier base-id))))
      (if (null list)
	  (progn
	    (my-query "select make_project($1, $2)" identifier base-id)
	    (push identifier +proj-names+))
	  (destructuring-bind (proj-name base) list
	    (if (string= identifier proj-name)
		(if (= base base-id)
		    (setf reply (list "err" "This project has been already published."))
		    (setf reply (list "err"
				      (format nil "The identifier ~a has been already used
                                                   to publish another Descritions Base" identifier))))
		(setf reply
		      (list "err"
			    (format nil "The base ~a has already been published
                                        with the identifier ~a." (get-current-base-name) proj-name))))))
    (redirect-to "publish" reply)))

(defun do-published-base (proj-name &optional err msg)
  (let ((base-id (caar (my-query "select base from projects where name = $1" proj-name))))
    (unless base-id
      (redirect-to-front "Integer error 711. Please report it to the web-site administrator"))
    (set-current-base base-id)
    (let* ((base-id (get-current-base-id))
	   (base-name (get-current-base-name))
	   (tmpl-name (merge-pathnames +server-root+ "operatemin-bas.tmpl"))
	   (ndesc (caar (my-query "select count(*) from descriptions where base = $1" base-id)))
	   (base-data (car (my-query "select kind, description, prefix from bases where id = $1" base-id)))
	   (datadesc (cond ((zerop ndesc) (format nil "no descriptions."))
			   ((= 1 ndesc) (format nil "just a unique description."))
			   ((> ndesc 1) (format nil "~d descriptions." ndesc))
			   (t "Internal Error. Please report this error to the website developer."))))
      (destructuring-bind (kind description prefix) base-data
	(with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :err err
		 :msg msg
		 :simple (= kind 1)
		 :linked (= kind 2)
		 :embedded (= kind 3)
		 :voc (voc-name-of-base base-id)
		 :description description
		 :prefix prefix
		 :datadesc datadesc
		 :selbas base-name)
	   :stream stream))))))

;;; To access the published bases. Note that user-page
;;; MUST be recompiled every time disp is modified and compiled.

(defun disp (req)
  (let* ((name (subseq (request-uri* req) 1))
	 (pos (position #\/ name :from-end t)))
    (when pos
      (setf name (subseq name 0 pos)))
    (when (member name +proj-names+ :test 'string=)
      (setf (session-value 'project) name))))

(define-easy-handler (user-page :uri #'disp) ()
  (do-published-base (session-value 'project)))


;; global operations for a published base

(define-easy-handler (do-op-baspub :uri "/op-baspublic")
	     (selbas visbase visdict dwl-baspub)
  (ensure-in-session)
  (when selbas ;;(string/= selbas (get-current-base-name))
    (set-current-base selbas))
  (let ((base-id (get-current-base-id))
	(base-name (get-current-base-name))
	(voc-id (get-current-voc-id))
	(voc-name (get-current-voc-name)))
    (cond (visbase (visualize-base base-name base-id :pub t))
	  (visdict (visualize voc-name voc-id nil :pub t))
	  (dwl-baspub (download-base base-id)))))
