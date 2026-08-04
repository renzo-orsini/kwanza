;;;; lod.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(define-easy-handler (do-get-obj-names :uri "/getobjnames") ()
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=objnames.csv"))
  (let* ((base-id (get-default-base-id))
	 (names (get-obj-names base-id)))
    (format nil "~{~a~%~}" (mapcar #'car names))))

(define-easy-handler (do-get-desc-names :uri "/getdescnames") ()
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=descnames.csv"))
  (let* ((base-id (get-default-base-id))
	 (names (get-desc-names base-id)))
    (format nil "~{~a~%~}" (mapcar #'car names))))

(define-easy-handler (do-get-dictionary :uri "/getdictionary") ()
  (let* ((base-id (get-default-base-id))
	 (voc-id (voc-id-of-base base-id)))
    (download voc-id)))

(define-easy-handler (do-get-file-names :uri "/getfilenamesandtypes") ()
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=filenames.csv"))
  (let* ((base-id (get-default-base-id))
	 (names (get-file-names base-id)))
    (format nil "~:{\"~a\", ~a~%~}" names)))

(define-easy-handler (do-get-object :uri "/getobject")  (obj-name)
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=~a.csv" obj-name))
  (let* ((base-id (get-default-base-id))
	 (obj-data (when base-id
		     (get-artifact-data base-id obj-name))))
    (cond ((not base-id) (format nil "The request cannot be fulfilled since no default Descriptions Base has been defined yet!"))
	  ((not obj-data) (format nil "The object with name `~d' is not present in the current Descriptions Base!" obj-name))
	  (t (format nil "\"~a\",\"~a\",\"~a\",\"~a\"~%" (nth 0 obj-data) (nth 1 obj-data) (nth 2 obj-data)
		     (nth 3 obj-data))))))

(define-easy-handler (do-get-description :uri "/getdescription")  (desc-name)
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=~a.csv" desc-name))
  (let* ((base-id (get-default-base-id))
	 (desc-data (when base-id
		      (load-all-description-trees base-id desc-name nil nil #'base-to-plain-string))))
    (cond ((not base-id) (format nil "The request cannot be fulfilled since no default Descriptions Base has been defined yet!"))
	  ((not desc-data) (format nil "The description with name `~d' is not present in the current Descriptions Base!" desc-name))
	  (t (format nil "~a~%" desc-data)))))

(define-easy-handler (do-get-file-names-for-obj :uri "/getfilenamesforobject") (obj-name)
  (setf (hunchentoot:content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=filenames.csv"))
  (let* ((base-id (get-default-base-id))
	 (names (when base-id
		  (get-file-names-for-object base-id obj-name))))
    (format nil "~{~a~%~}" (mapcar #'car names))))

(define-easy-handler (do-get-file :uri "/getfile") (file-name)
  (let* ((base-id (get-default-base-id)))
    (if base-id 
	(destructuring-bind (file-name file-type file-path) (car (get-file-data base-id file-name))
	  (declare (ignore file-name))
	  (setf file-path (merge-pathnames file-path +server-root+))
	  (handle-static-file file-path file-type))
        (format nil "The request cannot be fulfilled since no default Descriptions Base has been defined yet!"))))
