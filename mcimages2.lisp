;;;; mcimages2.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defvar cur-acceptor)

(defun start-web-server()
  "start the web server"
  (setq html-template:*string-modifier* #'cl:identity)
  ;(setf (html-mode) :html5)
  (setf *catch-errors-p* +deploy+)            ; mettere a true per produzione
  (setf *show-lisp-errors-p* (not +deploy+))          ; mettere a true per debugging
  (setf *show-lisp-backtraces-p* (not +deploy+))      ; mettere a true per debugging
  (setf cur-acceptor (make-instance 'easy-acceptor :port +server-port+))
  (setf (acceptor-document-root cur-acceptor) +server-root+)
  (setf (acceptor-error-template-directory cur-acceptor) +server-errors+)
  (setq *dispatch-table* (list 'dispatch-easy-handlers))
  (start cur-acceptor))

(defun stop-web-server ()
  "stop the currently running web server"
  (hunchentoot:stop cur-acceptor))

(define-easy-handler (do-operate :uri "/operate-page") (err msg)
  "create the main page of the site after the login"
  (ensure-in-session)
  (let* ((user-id (session-value 'user))
	 (user-level (session-value 'level))
	 (voc-name (get-current-voc-name))
	 (bas-name (get-current-base-name))
	 (tmpl-name (merge-pathnames +server-root+ "operate-page.tmpl"))
	 (cur-voc (loop for (v o c) in (get-all-vocs (when (= user-level 2) user-id))
			collect (list :vocabulary v :owner o :count c)))
	 (cur-bas (loop for (b v o c) in (get-all-bases (when (= user-level 2) user-id))
			collect (list :base b :voc v :owner o :count c)))
	 (nvoc (length cur-voc))
	 (nbas (length cur-bas))
	 (hasvoc (> nvoc 0))
	 (hasbas (> nbas 0))
	 (cur-voc-selected (when hasvoc
			     (unless voc-name
			       (setf voc-name (second (first cur-voc)))
			       (set-current-vocabulary voc-name))
			     (mapcar (lambda (x) (string= (second x) voc-name)) cur-voc)))
	 (cur-bas-selected (when hasbas
			     (unless bas-name
			       (setf bas-name (second (first cur-bas)))
			       (set-current-base bas-name))
			     (mapcar (lambda (x) (string= (second x) bas-name)) cur-bas)))
	 (datavoc (cond ((zerop nvoc) "there are no Descriptors Dictionaries")
			((= 1 nvoc) "there is a  unique Descriptors Dictionary")
			(t (format nil "there are ~d Descriptors Dictionaries" nvoc))))
	 (databas (cond ((zerop nbas) "no Description Bases")
			((= 1 nbas) "a unique Descriptions Base")
			(t (format nil "and ~d Description Bases" nbas)))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :user user-id
	     :error err
	     :result msg
	     :hasvoc hasvoc
	     :hasbas hasbas
	     :datavoc datavoc
	     :databas databas
	     :nvoc nvoc
	     :vocs (loop for x in cur-voc
			 for y in cur-voc-selected
			 collect (cons :selected (cons y x)))
	     :nbas nbas
	     :bass (loop for x in cur-bas
			 for y in cur-bas-selected
			 collect (cons :selected (cons y x)))
	     :na (current-users-with-times))
       :stream stream))))
