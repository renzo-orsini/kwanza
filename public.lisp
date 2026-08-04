;;;; public.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(define-easy-handler (do-public-gensearch :uri "/public-gensearch") (input-data)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (voc-id (get-current-voc-id))
	 ; (voc-name (get-current-voc-name))
	 (tmpl-name (merge-pathnames +server-root+ "public-generic-results.tmpl"))
	 (all-descriptors (filter-descriptors voc-id input-data))
	 (all-descriptions-id-from-descriptors
	   (remove-duplicates
	    (loop for (id name) in all-descriptors
		  append (public-get-descriptions base-id voc-id (list name) nil 1))
	    :test #'equal))
	 (textual-objects (search-objects-with-files base-id input-data))
	 ; (textual-objects-id (loop for x in textual-objects collect (first x)))
	 (all-described-objects (loop for x in all-descriptions-id-from-descriptors
				      append (filter-objects-with-files base-id x)))
	 (all-objects (remove-duplicates (union all-described-objects textual-objects :test #'equal) :test #'equal))
	 (all-objects-with-a-description
	   (remove-if-not (lambda (x) (not (db-null (fourth x)))) all-objects))
	 (all-objects-without-descriptions
	   (remove-if (lambda (x) (not (db-null (fourth x)))) all-objects))
	 (all-descriptions-id-without-objects
	   (set-difference all-descriptions-id-from-descriptors (loop for x in all-objects collect (car x)) :test #'equal))
	 (all-descriptions-without-objects
	   (loop for x in all-descriptions-id-without-objects
		 collect (load-all-description-trees base-id x nil t))))
    ;; (break (format nil
    ;; 		   "All description id from descriptors:~s ~%Textual objects: ~s~%All objects ~s ~% All described objects ~5All-objects-with description ~s ~% All objects without desc ~s ~%All desc ~s"
    ;; 		   all-descriptions-id-from-descriptors
    ;; 		   textual-objects
    ;; 		   all-objects
    ;; 		   all-described-objects
    ;; 		   all-objects-with-a-description
    ;; 		   all-objects-without-descriptions
    ;; 		   all-descriptions-without-objects))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :descriptors (loop for (id name) in all-descriptors
			     collect (list :id id :name name))
	     :objdesc (loop for (name desc ref bdesc cont-id vfn vfp) in all-objects-with-a-description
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
	     :objnodesc (loop for (name desc ref bdesc cont-id vfn vfp) in all-objects-without-descriptions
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
	     :descs all-descriptions-without-objects; (loop for tr in all-descriptions-without-objects collect (list :result tr))
	     :has-descs all-descriptions-without-objects
	     :selbas base-name)
      :stream stream))))


(define-easy-handler (do-public-search-voc :uri "/public-search-voc") (input-data)
  (let* ((base-id (get-current-base-id))
	 (voc-id (voc-id-of-base base-id))
	 (voc-name (voc-name-of-base base-id))
	 (all-descriptors (filter-descriptors voc-id input-data))
	 (tmpl-name (merge-pathnames +server-root+ "public-list-descriptors.tmpl")))
    (unless all-descriptors
      (redirect-to-front "No descriptor found"))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :intro "This is the result of your search:"
	     :voc-name voc-name
	     :datadesc (loop for (id name) in all-descriptors
			     collect (list :id id :name name)))
       :stream stream))))

(defun public-perform-query (base-id voc-id ks mod num &optional filter)
  "execute a query for descriptors in ks, with at least num of them or all (string= mod all)
   in base base-id, that has vocabulary voc-id"
  (let* ((querystring (make-query ks mod num))
	 (docs (mapcar #'car (my-query querystring voc-id base-id))))
    (loop for d in docs
	  collect (load-all-description-trees base-id d filter t))))

(defun public-get-descriptions (base-id voc-id ks mod num)
  "execute a query for descriptors in ks, with at least num of them or all (string= mod all)
   in base base-id, that has vocabulary voc-id"
  (let* ((querystring (make-query ks mod num))
	 (docs (mapcar #'car (my-query querystring voc-id base-id))))
    docs))

(define-easy-handler (do-public-simple-search :uri "/public-simple-search")  (input-data mod numd)
  "Returns the descriptions with descriptors specified in the simple search input field"
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (descriptors (parse-descriptors input-data))
	 (voc-id (voc-id-of-base base-id))
	 (errors nil)
 	 (ks (loop for k in descriptors
		   if (is-descriptorv voc-id k)
		     collect k
		   else
		     do (push (format nil "The descriptor ‘~a’ is not present in the dictionary and has been ignored.<br/>" k)
			      errors)
		   end)))
    (unless ks
      (let ((page-to-return "manage"))	  
	(redirect-to page-to-return (list "err" "No descriptor present in the Dictionary. The search operation has not
                                              been performed."))))
    (let* ((num (parse-integer numd :junk-allowed t))
	   (trees (public-perform-query base-id voc-id ks mod num nil))
	   (tmpl-name (merge-pathnames +server-root+ "public-search-result.tmpl")))
      (with-output-to-string (stream)
	(html-template:fill-and-print-template
	 tmpl-name
	 (list :err (when errors (format nil "~{~a~%~}" errors))
	       :selbas base-name
	       :query (loop for k in ks collect (list :term k))
	       :terms num
	       :pub nil
	       :simple-search t
	       :ndocs (length ks)
	       :alltrees (loop for tr in trees collect (list :result tr))
	       :has-result ks)
	 :stream stream)))))

(define-easy-handler (do-public-advanced-search :uri "/public-advanced-search")  (search-input pub)
  "Ricerca le descrizioni e i documenti che contengono i descrittori specificati in ricerca"
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (structure (parse-search-input search-input))
	 (voc-id (voc-id-of-base base-id))
	 ;;(user-id (get-current-user-id))
	 ;;(user-level (get-current-level))
	 (page-to-return "manage")
	 errors)
    (cond ((or (stringp structure) (null structure))
	   (redirect-to page-to-return
			(list "err" "Syntax error or null field in the advanced search field"))))
    (let* ((dess (remove-duplicates
		  (if (atom (car structure)) (get-descriptors structure) (get-descriptors (car structure)))
		  :test #'my-string=))
	   (ks (loop for k in dess
		     if (is-descriptorv voc-id k)
		       collect k
		     else
		       do (push (format nil "The descriptor ‘~a’ is not present in the
                                             dictionary and has been ignored.<br/>" k)
				errors)
		     end)))
      ;; (break (format nil "Read: ~a~%. Accepted: ~a.~%Rejected: ~a" dess ks errors))
      (unless ks
	(redirect-to page-to-return (list "err" "No descriptor present in the Dictionary.
                                                The search operation has not been performed.")))
      (let* ((trees (public-perform-query base-id voc-id dess "all" (length dess) structure))
	     (numd (length trees))
	     (tmpl-name (merge-pathnames +server-root+ "public-search-result.tmpl")))
	(with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :err (when errors (format nil "~{~a~%~}" errors))
		 :selbas base-name
		 :query (loop for k in ks collect (list :term k))
		 :terms numd
		 :pub pub
		 :ndocs (length trees)
		 :alltrees (loop for tr in trees collect (list :result tr))
		 :has-result trees)
	   :stream stream))))))

(define-easy-handler (do-public-text-search :uri "/public-text-search") (input-data)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (all-objects (search-objects-with-files base-id input-data))
	 (tmpl-name (merge-pathnames +server-root+ "public-list-objects.tmpl")))
    (unless all-objects
      (redirect-to "manage" (list "err" "No object found")))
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


(define-easy-handler (do-public-show-desc :uri "/publicshowdes")  (input-data)
  (when (not (mismatch ")" input-data :start2 (1- (length input-data))))
    (setf input-data (subseq input-data 0 (- (length input-data) 4)))) 
  (let* ((voc-id (get-current-voc-id))
	 (tmpl-name (merge-pathnames +server-root+ "public-show-descriptor.tmpl"))
	 (des-id (parse-integer input-data :junk-allowed t))
	 (des-name input-data))
    (if des-id
	(setf des-name (descriptor-value-from-id des-id))
	(setf des-id (descriptor-to-id voc-id des-name)))
    (multiple-value-bind (supers direct-subs indirect-subs direct-conts indirect-conts
			  direct-ins indirect-ins)
	(get-descriptor-data-from-id-new des-id)
	(with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :val des-name
		 :supers supers
		 :direct-subs (sort direct-subs #'string<= :key #'cadr)
		 :no-direct-subs (length direct-subs)
		 :indirect-subs (sort indirect-subs #'string<= :key #'cadr)
		 :no-indirect-subs (length indirect-subs)
		 :direct-conts (sort direct-conts #'string<= :key #'cadr)
		 :no-direct-conts (length direct-conts)
		 :indirect-conts (sort indirect-conts #'string<= :key #'cadr)
		 :no-indirect-conts (length indirect-conts)
		 :direct-ins (sort direct-ins #'string<= :key #'cadr)
		 :no-direct-ins (length direct-ins)
		 :indirect-ins (sort indirect-ins #'string<= :key #'cadr)
		 :no-indirect-ins (length indirect-ins)
		 :selvoc voc-id)
	   :stream stream)))))

(define-easy-handler (do-public-show-descriptions :uri "/public-show-descriptions")  (input-data)
  (when (not (mismatch ")" input-data :start2 (1- (length input-data))))
    (setf input-data (subseq input-data 0 (- (length input-data) 4)))) 
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (voc-id (get-current-voc-id))
	 (des-id (parse-integer input-data :junk-allowed t))
	 (des-name input-data))
    (if des-id
	(setf des-name (descriptor-value-from-id des-id))
	(setf des-id (descriptor-to-id voc-id des-name)))
    (let* ((ks (list des-name))
	   (trees (public-perform-query base-id voc-id ks nil 1 nil))
	   (tmpl-name (merge-pathnames +server-root+ "public-search-result.tmpl")))
      (with-output-to-string (stream)
	(html-template:fill-and-print-template
	 tmpl-name
	 (list :err nil
	       :selbas base-name
	       :query (loop for k in ks collect (list :term k))
	       :terms 1
	       :pub nil
	       :simple-search t
	       :ndocs (length trees)
	       :alltrees (loop for tr in trees collect (list :result tr))
	       :has-result ks)
	 :stream stream)))))

(defun public-visualize-description (base-name base-id description)
  (let* ((tmpl-name (merge-pathnames +server-root+ "public-show-description.tmpl"))
	 (datadesc (get-desc-data base-id description)))
    (when (null-text-input description)
      (redirect-to "manage" (list "err" "Please fill the description identifier field.")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :selbas base-name
	     :description description
	     :alltree (load-all-description-trees base-id description nil t) ;
	     :docdata datadesc)
       :stream stream))))


(define-easy-handler (do-public-vis-base :uri "/public-vis-base")  (description)
  (let* ((base-id (get-current-base-id))
	 (datadesc (public-get-desc-data base-id description))
	 (tmpl-name (merge-pathnames +server-root+ "public-show-description.tmpl")))
    (with-output-to-string (stream)
     (html-template:fill-and-print-template
       tmpl-name
       (list :description description
	     :alltree (load-all-description-trees base-id description nil t)
	     :docdata datadesc)
       :stream stream))))

(defun public-get-desc-data (base-id desc-name)
  (let ((data (get-artifact-data-with-files base-id desc-name)))
    (when data
      (destructuring-bind (obj-id obj-desc obj-ref b-desc cont-in vfn vfp vft) data
	(public-present-extra-data-for-description obj-id desc-name obj-desc obj-ref b-desc cont-in vfn vfp vft)))))

(defun public-present-extra-data-for-description (obj-id desc-name obj-desc obj-ref b-desc cont-in vfn vfp vft)
  (declare (ignore b-desc obj-id))
  (let* ((supobj (when cont-in (get-artifact-name-from-id cont-in)))
	 (part1 (format nil "The associated object “<a href=\"/public-show-artifact?input-data=~a\">~a</a>” is described as:<p>~a</p>
                     <p>~a</p>~:[~;contained in “<a href=\"/public-show-artifact?input-data=~a\">~a</a>”~]" desc-name desc-name obj-desc
		     (interpret-code obj-ref) (not (db-null cont-in)) supobj supobj)))
    (let ((parts (if (not (db-null vfn))
		     (loop for name across vfn
			   for path across vfp
			   for type across vft
			   collect
			   (if (is-image type)
			       (format nil "<p><a href=\"~a\"><img src=\"~a\" width=\"300\" ></a></p>" path path)
			       (format nil "<p><a href=\"~a\">~a<\a></p>" path name)))
		     (list ""))))
	  (apply #'concatenate 'string part1 parts))))

(define-easy-handler (do-public-show-art :uri "/public-show-artifact")  (input-data err msg)
  (when input-data
    (set-current-artifact input-data))
  (let* ((base-id (get-current-base-id))
	 (artifact-name (get-current-artifact-name))
	 (tmpl-name (merge-pathnames +server-root+ "public-show-artifact.tmpl")))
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

