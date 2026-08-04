;;;; artifacts.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun set-current-artifact (art)
  (let ((current-name (session-value 'artifact-name)))
    (unless (and current-name (string= art current-name))
      (setf (session-value 'artifact-name) art))))

(defun get-current-artifact-name ()
  (session-value 'artifact-name))

(defun unset-current-artifact ()
  (setf (session-value 'artifact-name) nil))

(define-easy-handler (do-op-objs :uri "/operate-artifacts") (err msg)
  (ensure-in-session)
  (let* ((user-level (get-current-user-level))
	 (base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (tmpl-name (merge-pathnames +server-root+ "operate-objs.tmpl"))
	 (description (caar (my-query "select description from bases where id = $1" base-id))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :err err
	     :msg msg
	     :voc (voc-name-of-base base-id)
	     :description description
	     :datadesc (base-summary base-id)
	     :selbas base-name)
       :stream stream))))

(define-easy-handler (do-activate-objs :uri "/object-action") (err msg)
  (do-op-objs err msg))

(define-easy-handler (do-op-obj1 :uri "/op-obj1") (visobj obj-name visall dwl-objs delobjs)
  (ensure-in-session)
  (let ((base-id (get-current-base-id))
	(base-name (get-current-base-name)))
    (cond (visobj (visualize-artifact base-id base-name obj-name))
	  (visall (visualize-all-artifacts base-id base-name nil nil))
	  (dwl-objs (download-objs base-id))
	  (delobjs (remove-all-the-objects base-id)))))

(defun wrap (str)
  (cond ((or (null str) (eql str :null) (string= str "")) "")
	((position #\; str) (concatenate 'string "\"" str "\""))
	(t str)))

(defun download-objs (base-id)
  (setf (hunchentoot::content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=objects.csv"))
  (with-output-to-string (s)
    (loop for (name desc ref cont-in) in (get-raw-objs  base-id)
	  do (format s "~a, ~a, ~a, ~a~%" (wrap name) (wrap desc) (wrap ref) (wrap cont-in)))
    s))

(defun no-op ()
  (redirect-to "operate-artifacts"
               (list "err" "Operation not yet implemented")))

(defun remove-all-the-objects (base-id)
  (my-query "delete from artifacts where base = $1" base-id)
  (redirect-to "operate-artifacts" (list "msg" "Removal successful")))

(define-easy-handler (do-object-search :uri "/object-search") (input-data)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (all-objects (filter-objects-with-files base-id input-data))
	 (tmpl-name (merge-pathnames +server-root+ "list-objects.tmpl")))
    (unless all-objects
      (redirect-to "operate-artifacts" (list "msg" "No object found")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :intro "This is the result of your search:"
	     :datadesc (loop for (name desc ref bdesc cont-id vfn vfp) in all-objects
			     for fpart = (when (and vfn (not (eql vfn :null)))
					   (apply
					    #'concatenate
					    'string
					    "with files:<br/>"
					    (loop for n across vfn
						  for p across vfp
						  collect (format nil "<a href=\"~a\">~a</a><br/>"
								  p n))))
			     collect (list :oname name
					   :odesc desc
					   :oref ref
					   :hasoref (not (db-null ref))
					   :bdesc bdesc
					   :hasdesc (not (db-null bdesc))
					   :cont-in (unless (db-null cont-id) (get-artifact-name-from-id cont-id))
					   :numf fpart
					   :hasfiles vfn))
	     :selbas base-name)
       :stream stream))))

(define-easy-handler (do-text-search :uri "/text-search") (input-data)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (all-objects (search-objects-with-files base-id input-data))
	 (tmpl-name (merge-pathnames +server-root+ "list-objects.tmpl")))
    (unless all-objects
      (redirect-to "operate-artifacts" (list "msg" "No object found")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :intro "This is the result of your search:"
	     :datadesc (loop for (name desc ref bdesc cont-id vfn vfp) in all-objects
			     for fpart = (when (and vfn (not (eql vfn :null)))
					   (apply
					    #'concatenate
					    'string
					    "with files:<br/>"
					    (loop for n across vfn
						  for p across vfp
						  collect (format nil "<a href=\"~a\">~a</a><br/>"
								  p n))))
			     collect (list :oname name
					   :odesc desc
					   :oref ref
					   :hasoref (not (db-null ref))
					   :bdesc bdesc
					   :hasdesc (not (db-null bdesc))
					   :cont-in (unless (db-null cont-id) (get-artifact-name-from-id cont-id))
					   :numf fpart
					   :hasfiles vfn))
	     :selbas base-name)
       :stream stream))))

(defun make-objects-insertion (objs super base-id)
  (unless super (setf super :null))
  (loop for (name desc code subs) in objs
	for o = (make-artifact base-id name desc code super)
	do (make-objects-insertion subs o base-id)))

(defun collect-names (objs)
  (loop for (name desc code subs) in objs
	nconc (cons name (collect-names subs))))

(defun insert-objects (objs base-id)
  (let ((names (collect-names objs)))
    (if (my-query (format nil "select 1 from artifacts where name in (~{'~a'~^,~})" names))
	"One or more name already used"
	(make-objects-insertion objs nil base-id))))

(define-easy-handler (uploadfileobjs :uri "/uploadfileobjs") (file)
  "esegue l'inserzione di un file di oggetti nella base corrente"
  (ensure-in-session)
  (let ((base-id (get-current-base-id))
        (fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "operate-artifacts"
		     (list "err" (format nil "You must select a file of objects.")))
	(let* ((data (with-open-file (s fpath) (parse-file-o s))))
	  (when (stringp data)
	    (redirect-to "operate-artifacts" (list "err" data)))
	  (let ((errors (insert-objects data base-id)))
	    (if errors
		(redirect-to "operate-artifacts" (list "err" (format nil "Insertion failed. The following
                                                          errors arised: </br>~a" errors)))
		(redirect-to "operate-artifacts" (list "msg" "Insertion successful."))))))))

(define-easy-handler (do-insert-object :uri "/insobj")
    (obj-name object-description superobj obj-link (file :parameter-type (list 'list)))
  (ensure-in-session)
  (let ((base-id (get-current-base-id))
	(fnames nil)
	(cont-id :NULL))
    (when (is-artifact obj-name base-id)
      (redirect-to "operate-artifacts"
		   (list "err" (format nil "Object ~a already existing,
                             nothing has been inserted." obj-name))))
    (when (not-web-null superobj)
      (setf cont-id (get-artifact-id superobj base-id))
      (when (db-null cont-id)
	(redirect-to "operate-artifacts"
		     (list "err" (format nil "The container object “~a” does not exists,
                            nothing has been inserted." superobj)))))
    (when (progn
	      (loop for f in file
		    when (file-exists (second f) base-id)
		      do (push (second f) fnames)
		    finally (return nil))
	      fnames)
      (redirect-to "operate-artifacts"
		   (list "err" (format nil "Files ~{~a~^, ~} already existing,
                             nothing has been inserted." fnames))))
    (let ((art-id (make-artifact base-id obj-name object-description obj-link cont-id)))
      (loop for f in file
	    do (insert-single-file base-id art-id f)))
    (redirect-to "operate-artifacts" (list "msg" "Insertion successful."))))

(defun interpret-code (ref)
  (if (or (= 7 (mismatch ref "http://"))
	  (= 8 (mismatch ref "https://")))
      (format nil "<a href=\"~a\">~a</a>" ref ref)
      ref))

(defun visualize-all-artifacts (base-id base-name err msg)
  (let ((tmpl-name (merge-pathnames +server-root+ "list-objects.tmpl"))
	(all-objs (get-all-objs base-id)))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :err err
	     :msg msg
	     :intro (format nil "These are all the ~d objects of the base:" (length all-objs))
	     :datadesc (loop for (name desc ref bdesc cont-id numf) in all-objs
			     collect (list :oname name
					   :odesc desc
					   :oref (interpret-code ref)
					   :hasoref (not (db-null ref))
					   :bdesc bdesc
					   :hasdesc (not (db-null bdesc))
					   :cont-in (when (not-db-null cont-id) (get-artifact-name-from-id cont-id))
					   :numf (format nil "with ~d file(s)." numf)
					   :listall t
					   :hasfiles (> numf 0)))
	     :selbas base-name)
       :stream stream))))

(defun present-artifact-files (vfn vfp vft)
  (when (and vfn (not (eql vfn :null)))
    (let ((parts (loop for name across vfn
		       for path across vfp
		       for type across vft
		       collect
		       (if (is-image type)
			   (format nil "<p>~a:<br><a href=\"~a\"><img src=\"~a\" width=\"300\" ></a></p>" name path path)
			   (format nil "<p><a href=\"~a\">~a<\a></p>" path name)))))
      (apply #'concatenate 'string "<p>Files:</p> " parts))))

(define-easy-handler (do-show-art :uri "/show-artifact")  (input-data err msg)
  (ensure-in-session)
  (when input-data
    (set-current-artifact input-data))
  (let* ((base-id (get-current-base-id))
	 (artifact-name (get-current-artifact-name))
	 (tmpl-name (merge-pathnames +server-root+ "show-artifact.tmpl")))
    (destructuring-bind (id des ref b-desc cont-id vfn vfp vft)
	(get-artifact-data-with-files base-id artifact-name)
      (let* ((has-files (and vfn (not (eql vfn :null))))
	     (file-names (when has-files (loop for name across vfn collect name)))
	     (is-contained (not (db-null cont-id)))
	     (cont-in (and is-contained (get-artifact-name-from-id cont-id))))
	(with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :err err
		 :msg msg
		 :name artifact-name
		 :des des
		 :ref (interpret-code ref)
		 :base-id base-id
		 :b-desc (unless (db-null b-desc) (get-des-name b-desc))
		 :cont-in cont-in
		 :all-cont (loop for aname in (get-artifact-contained-in id)
				 collect (list :aname (car aname)))
		 :rest (present-artifact-files vfn vfp vft)
		 :has-files has-files
		 :file-names (loop for f in file-names collect (list :file-name f))
		 :all-file-names (loop for x in (set-difference (get-all-file-names base-id) file-names :test #'string=)
				       collect (list :fn x))
		 :all-object-names (loop for x in (set-difference (get-all-object-names base-id) (list cont-in) :test #'string=)
					 collect (list :on x)))
		 :stream stream))))))

(defun visualize-artifact (base-id base-name object-name)
  (let ((all-objects (filter-objects-with-files base-id object-name))
	 (tmpl-name (merge-pathnames +server-root+ "list-objects.tmpl")))
    (unless all-objects
      (redirect-to "operate-artifacts" (list "msg" "No object found")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :intro (format nil "This is the result of your search (~d objects):" (length all-objects))
	     :datadesc (loop for (name desc ref bdesc cont-id vfn vfp) in all-objects
			     for fpart = (apply #'concatenate
						'string
						"with files:<br/>"
					  (loop for n across vfn
						for p across vfp
						collect (format nil "<a href=\"~a\">~a</a><br/>"
								p n)))
			     collect (list :oname name
					   :odesc desc
					   :oref (interpret-code ref)
					   :hasoref (not (or (string= ref "")
							     (string= ref :NULL)))
					   :bdesc bdesc
					   :hasdesc (not (db-null bdesc))
					   :cont-in (unless (db-null cont-id) (get-artifact-name-from-id cont-id))
					   :numf fpart
					   :hasfiles vfn))
	     :selbas base-name)
       :stream stream))))
  
(define-easy-handler (do-remove-object :uri "/delobj") (obj-to-remove)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-to-remove base-id)))
    (unless obj-id ;; ****** remove in the near future!
      (redirect-to "operate-artifacts"
		   (list "err" (format nil "Object ~a does not exits. Nothing has been removed" obj-to-remove))))
    (let ((contained-objects (objects-contained-in obj-id)))
      (when contained-objects
	(redirect-to "operate-artifacts"
		     (list "err" (format nil "Object “~a” cannot be removed since it contains the objects ~{~a~^, ~}"
					 obj-to-remove contained-objects))))
      (remove-artifact obj-id)
      (redirect-to "operate-artifacts"(list "msg" "Removal successful")))))

(define-easy-handler (do-update-hierarchy :uri "/updhier") (container contained)
  (ensure-in-session)
  (let ((base-id (get-current-base-id)))
    (if (is-artifact container base-id)
	(let* ((container-id (get-artifact-id container base-id))
	       (containeds (parse-object-identifiers contained)))
	  (multiple-value-bind (contained-ids non-contained)
	      (loop for c in containeds
		    for id = (get-artifact-id c base-id)
		    if id
		      collect id into oks
		    else
		      collect c into nos
		    end
		    finally (return (values oks nos)))
	    (loop for c-id in contained-ids
		  do (my-query "update artifacts set contained_in = $1 where id = $2" container-id c-id))
	    (cond ((and contained-ids (null non-contained))
		   (redirect-to "operate-artifacts" (list "msg" "Operation successful")))
		  ((and contained-ids non-contained)
		   (redirect-to "operate-artifacts" (list "msg" (format nil "The object(s) with
                                            identifier(s) ‘~{~a~^, ~}’ are not
                                            present in the database, the others have been updated" non-contained))))
		  (non-contained (redirect-to "operate-artifacts" (list "err" (format nil "No object contained is present
                                             in the database, nothing has been updated"))))
		  (t (redirect-to "operated-artifacts" (list "err" "no contained identifier(s) have been inserted"))))))
	(redirect-to "operate-artifacts" (list "err" (format nil "No object with identifier “~a” has been found" container))))))

(define-easy-handler (do-replace-object-description :uri "/replobjdesc") (obj-name object-description)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id)))
    (unless obj-id   ;;  ******* to remove in the near future!
      (redirect-to "operate-artifacts"
		   (list "err" (format nil "Object ~a does not exits." obj-name))))
    (replace-artifact-desc obj-id object-description)
    (redirect-to "show-artifact" (list "msg" "Replacement successful"))))

(define-easy-handler (do-replace-object-code :uri "/replobjcode") (obj-name object-code)
  (ensure-in-session)
  ; (break (format nil "Object name is ~a" obj-name))
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id)))
    (unless obj-id ;; ****** to remove in the near future
      (redirect-to "show-artifact"
		   (list "err" (format nil "Object ~a does not exits." obj-name))))
    (replace-artifact-reference obj-id object-code)
    (redirect-to "show-artifact"(list "msg" "Replacement successful"))))

(define-easy-handler (associateexisting :uri "/associateexisting") (obj-name (file-name :parameter-type 'list))
  "associate some existing files to the current object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id)))
    (loop for f in file-name
	  do (associate-single-file base-id obj-id f))
    (if file-name
	(redirect-to "show-artifact" (list "msg" "Association successful."))
	(redirect-to "show-artifact" (list "err" "You must select at least one file")))))

(define-easy-handler (unconnfile :uri "/unconnfile") (obj-name file-name)
  "disassociate a file connected to the current object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id))
	 (file-id (get-file-id file-name base-id)))
    (delete-file-artifact obj-id file-id)
    (redirect-to "show-artifact" (list "msg" "Operation successful."))))

(define-easy-handler (do-associatenew :uri "/associatenew")
    (obj-name (file :parameter-type (list 'list)))
  "load a set of new files and associate them to the current object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id))
	 (fnames nil))
    (when (progn
	      (loop for f in file
		    when (file-exists (second f) base-id)
		      do (push (second f) fnames)
		    finally (return nil))
	      fnames)
      (redirect-to "show-artifact"
		   (list "err" (format nil "Files ~{~a~^, ~} already existing,
                             nothing has been inserted." fnames))))
    (loop for f in file
	  do (insert-single-file base-id obj-id f)))
    (redirect-to "show-artifact" (list "msg" "Insertion successful.")))

(define-easy-handler (removefromcontainer :uri "/removefromcontainer") (obj-name)
  "disassociate a file connected to the current object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id)))
    (empty-container-id obj-id)
    (redirect-to "show-artifact" (list "msg" "Operation successful."))))

(define-easy-handler (addtocontainer :uri "/addtocontainer") (obj-name container-name)
  "disassociate a file connected to the current object"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (obj-id (get-artifact-id obj-name base-id))
	 (cont-id (get-artifact-id container-name base-id)))
    ; (break (format nil "OBJ_ID = ~a, base_id = ~a, cont-id = ~a" obj-id base-id cont-id))
    (set-container-id obj-id cont-id)
    (redirect-to "show-artifact" (list "msg" "Operation successful."))))
