;;;; files.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun is-image (type)
  "given a file mime type, return true if it is an image"
  (eql (mismatch "image" type) 5))

(define-easy-handler (uploadfiledoc :uri "/uploadfiledoc") (file)
  "insert a document or a zipped file of documents in the current base"
  (ensure-in-session)
  (let ((base-id (get-current-base-id))
        (fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (unless (and fpath fname ftype)
      (redirect-to
       "operate-bas"
       (list "err"
	     (format nil
		     "You must select a file with a document or a zipped file with several documents."))))
    (let ((dir (merge-pathnames (format nil "~d/" base-id) +data-directories+)))
      (ensure-directories-exist dir)
      (if (string= ftype "application/zip")
	  (zip:unzip fpath dir :if-exists :supersede)
	  (uiop:copy-file fpath (merge-pathnames fname dir)))
      (redirect-to "operate-bas" (list "msg" "Document file acquired")))))

(defun insert-single-file (base-id art-id fileElem)
  "insert a file into the system under artifact identifier"
  (let* ((fpath (first fileElem))
	 (fname (second fileElem))
	 (ftype (third fileElem))
	 (dir (merge-pathnames (format nil "~d/" base-id) +data-directories+))
	 (wdir (merge-pathnames (format nil "~d/" base-id) +raw-data-directories+))
	 (new-path (merge-pathnames fname dir))
	 (new-wpath (merge-pathnames fname wdir)))
    (ensure-directories-exist dir)
    (uiop:copy-file fpath new-path)
    (let ((file-id (make-file fname new-wpath ftype base-id)))
      (make-file-artifact art-id file-id))))

(defun associate-single-file (base-id art-id filename)
  "insert a file into the system under artifact identifier"
  (let ((file-id (get-file-id filename base-id)))
    (make-file-artifact art-id file-id)))

(define-easy-handler (my-delete-file :uri "/remove-file") (file-name)
  "remove a single file given its name"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (file-path (get-file-path file-name base-id)))
    (if (file-exists file-name base-id)
	(progn
	  (delete-file-with-name file-name base-id)
	  (delete-file (merge-pathnames file-path "www/"))
          (redirect-to "list-files" (list "msg" "Removal successful")))
	(redirect-to "operate-artifacts" (list "err" "Internal error 932. No removal.")))))

(define-easy-handler (list-files :uri "/list-files") (object-name base-name list-one err msg)
  "list all files associated to an object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (tmpl-name (merge-pathnames +server-root+ "list-files.tmpl"))
	 (files (if list-one
		     (if (is-artifact object-name base-id)
			 (get-all-filenames-for-obj-name object-name base-id)
			 (redirect-to "operate-artifacts"
				      (list "err"
					    (format nil "The object with name “~a” does not exist" object-name))))
 		     (get-all-filenames base-id)))
	 (numfiles (length files))
	 (alldata (if list-one
		      (loop for (id name path type) in files
					 collect (list :id id :name name :path path :type type))
		      (loop for (id name path type objs) in files
					 collect (list :id id :name name :path path :type type
						       :objs (when (not (db-null objs))
							       (loop for o across objs
								     collect (list :oname o))))))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :err err
	     :msg msg
	     :list-one list-one
	     :datadesc alldata
	     :objname object-name
	     :nofiles (null files)
	     :numfiles numfiles
	     :selbas base-name)
       :stream stream))))

(define-easy-handler (insert-files :uri "/insert-files")
    (base-name (file :parameter-type (list 'list))) ;; object-names removed
  "insert a set of files associated to a set of objects"
  (ensure-in-session)
  (let (;; (obj-names (parse-text-area-in-lines object-names))
        (base-id (get-current-base-id)))
    (multiple-value-bind (f-not-ok f-ok)
	(loop for f in file
	      if (file-exists (second f) base-id)
		collect f into files-existing
	      else
		collect f into files-not-existing
	      end
	      finally (return (values files-existing files-not-existing)))
      (when f-not-ok
	(redirect-to "operate-artifacts"
		     (list "err"
			   (format nil "Files ~{~a~^, ~} already existing, nothing has been inserted." f-not-ok))))
      ;; (multiple-value-bind (o-not-ok o-ok)
      ;; 	  (loop for o in obj-names
      ;; 		for oid = (get-artifact-id o base-id)
      ;; 		if oid
      ;; 		  collect oid into ok
      ;; 		else
      ;; 		  collect o into not-ok
      ;; 		end
      ;; 		finally (return (values not-ok ok)))
      ;; 	(when o-not-ok
      ;; 	  (redirect-to "operate-artifacts"
      ;; 		       (list "err" (format nil "Objects ~{~a~^, ~} not existing, nothing has been inserted."
      ;; 					   o-not-ok))))
	(let ((fids (loop for (fpath fname ftype) in f-ok
			  collect (let* ((dir (merge-pathnames (format nil "~d/" base-id) +data-directories+))
					 (wdir (merge-pathnames (format nil "~d/" base-id) +raw-data-directories+))
					 (new-path (merge-pathnames fname dir))
					 (new-wpath (merge-pathnames fname wdir)))
				    (ensure-directories-exist dir)
				    (uiop:copy-file fpath new-path)
				    (make-file fname new-wpath ftype base-id)))))
	  ;; (loop for oid in o-ok
	  ;; 	do (loop for fid in fids
	  ;; 		 do (make-file-artifact oid fid)))
	  (redirect-to "operate-artifacts" (list "msg" "Operation successful"))))))

(define-easy-handler (do-clean-files :uri "/clean-files") ()
  "remove all the files that are not associated to any object"
  (ensure-in-session)
  (delete-orphaned-files (get-current-base-id))
  (redirect-to "operate-artifacts" (list "msg" "Operation successful")))
