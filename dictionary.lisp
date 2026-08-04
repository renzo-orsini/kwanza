;;;; dictionary.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun set-current-vocabulary (voc)
  (let ((current-name (session-value 'vocabulary-name))
	(current-id (session-value 'vocabulary-id)))
    (if (stringp voc)
	(unless (and current-id current-name (string= voc current-name))
	  (setf (session-value 'vocabulary-name)
		voc
		(session-value 'vocabulary-id)
		(caar (my-query "select id from vocabularies where name = $1" voc)))
	  (unless (session-value 'vocabulary-id)
	    (redirect-to "operate-page" (list "err" "Internal error 1"))))
	(unless (and current-id (eql voc current-id))
	  (setf (session-value 'vocabulary-id)
		voc
		(session-value 'vocabulary-name)
		(caar (my-query "select name from vocabularies where id = $1" voc)))
	  (unless (session-value 'vocabulary-name)
	    (redirect-to "operate-page" (list "err" "Internal error 2")))))))

(defun get-current-voc-id ()
  (session-value 'vocabulary-id))

(defun get-current-voc-name ()
  (session-value 'vocabulary-name))

(defun unset-current-vocabulary ()
  (setf (session-value 'vocabulary-id) nil
	(session-value 'vocabulary-name) nil))

(defun clear-pg-agg (vid vval)
  (let ((table (make-hash-table :test 'equalp)))
    (loop for id across vid
	  for v across vval
	  do (setf (gethash id table) v))
    (loop for k being the hash-key of table
	    using (hash-value v)
	  unless (db-null k) collect (list :key k :value v))))

;; (define-easy-handler (do-show-desc :uri "/showdes")  (input-data)
;;   (ensure-in-session)
;;   (let* ((voc-id (get-current-voc-id))
;; 	 (tmpl-name (merge-pathnames +server-root+ "show-descriptor.tmpl")))
;;     (unless (parse-integer input-data :junk-allowed t) ;; if name and not id
;;       (setf input-data (descriptor-to-id voc-id input-data)))
;;     (destructuring-bind (val supid supval vsubid vsubval vcontid vcontval
;; 			 vinid vinval)
;; 	(get-descriptor-data-from-id input-data)
;;       (let ((lsub (clear-pg-agg vsubid vsubval))
;; 	    (lcont (clear-pg-agg vcontid vcontval))
;; 	    (lin (clear-pg-agg vinid vinval)))
;; 	(with-output-to-string (stream)
;; 	  (html-template:fill-and-print-template
;; 	   tmpl-name
;; 	   (list :val val
;; 		 :hassup (not (db-null supid))
;; 		 :idsup supid
;; 		 :valsup supval
;; 		 :lsub lsub
;; 		 :lcont lcont
;; 		 :lin lin
;; 		 :selvoc voc-id)
;; 	   :stream stream))))))

(defun check-dictionary (voc-id voc-name)
  (ensure-in-session)
  (let* ((root-id (caar (my-query "select root from vocabularies where id = $1" voc-id)))
	 (tmpl-name (merge-pathnames +server-root+ "check-voc.tmpl"))
	 (uncon (loop for (x) in (descriptors-not-connected voc-id root-id)
		      collect (list :desc x)))
	 (rsubs (loop for (x) in (recursive-subs voc-id)
		      collect (list :desc x)))
	 (rconts (loop for (x) in (recursive-conts voc-id)
		       collect (list :desc x))))
	(with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :voc-name voc-name
		 :uncon uncon
		 :rsubs rsubs
		 :rconts rconts
		 :selvoc voc-id)
	   :stream stream))))

(define-easy-handler (do-show-desc :uri "/showdes")  (input-data)
  (ensure-in-session)
  (when (not (mismatch ")" input-data :start2 (1- (length input-data))))
    (setf input-data (subseq input-data 0 (- (length input-data) 4)))) 
  (let* ((voc-id (get-current-voc-id))
	 (tmpl-name (merge-pathnames +server-root+ "show-descriptor.tmpl"))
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

(defun dictionary-summary (voc-id)
  (let ((ndesc (caar (my-query "select count(*) from descriptors where vocabulary = $1" voc-id)))
	(root-name (caar (my-query "select value from descriptors d join vocabularies v on v.root = d.id
                                     and v.id = $1" voc-id)))
	(bases (loop for (x) in (my-query "select name from bases where vocabulary = $1" voc-id)
		     collect x collect x)))
    (concatenate
     'string
     (format nil "~a."
	     (cond ((= 1 ndesc) (format nil "just a unique descriptor, the root ‘~a’" root-name))
		   (t (format nil "~d descriptors and root ‘~a’" ndesc root-name))))
     (if bases
	 (format nil " It is currently used by the following Description Bases: ~{<a href=\"
           operate-bas?selbas=~a\">~a</a>~^, ~}." bases)
	 " It is still no used by any base"))))

(define-easy-handler (do-operate-dictionary :uri "/operate-voc")  (selvoc err msg)
  (ensure-in-session)
  (when selvoc
    (set-current-vocabulary selvoc))
  (let* ((voc-id (get-current-voc-id))
	 (voc-name (get-current-voc-name))
	 (tmpl-name (merge-pathnames +server-root+ "operate-voc.tmpl")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :err err
	     :msg msg
	     :datadesc (dictionary-summary voc-id)
	     :selvoc voc-name)
       :stream stream))))

(defun rename (voc-id newname)
  (when (or (null newname) (string= "" (string-trim '(#\Space #\Tab) newname)))
    (redirect-to "operate-voc" (list "err" "You must insert a new name to perform the operation.")))
  (let ((duplicate-name (my-query "select id from vocabularies where name = $1" newname)))
    (if duplicate-name
	(redirect-to "operate-voc" (list "err" (format nil "The Dictionary ‘~a’ already exists!" newname)))
	(progn
	  (my-query "update vocabularies set name = $1 where id = $2" newname voc-id)
	  (set-current-vocabulary newname)
	  (redirect-to "operate-voc" (list "msg" "The rename operation succeeded."))))))

(defun copy-vocabulary (clone voc-id voc-name)
  (when (or (null clone) (string= "" (string-trim '(#\Space #\Tab) clone)))
    (redirect-to "operate-voc" (list "err" "You must insert a new name to perform the operation.")))
  (let* ((already-exists (my-query "select 1 from vocabularies where name = $1" clone)))
    (if already-exists
	(redirect-to "operate-voc" (list "err" (format nil "The Dictionary ‘~a’ already exists!" clone)))
	(progn
	  (my-query "select copy_vocabulary($1, $2)" clone voc-id);
	  (set-current-vocabulary clone)
	  (redirect-to "operate-voc" (list "msg" (format nil "Dictionary ‘~a’ cloned in ‘~a’" voc-name clone)))))))
      
(defun download (voc-id)
  (let ((root-name (caar (my-query "select value from vocabularies v join descriptors d on v.root = d.id where v.id = $1" voc-id))))
    (setf (hunchentoot::content-type*) "text/csv")
    (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	  (format nil "attachment ;filename=dictionary.csv"))
    (load-all-desc-tree voc-id root-name (lambda (x)
					   (with-output-to-string (s)
					     (tree-to-csv x s))))))

(defun deldesc (voc-id voc-name)
  (when (get-all-base-id-of-voc voc-id)
    (redirect-to "operate-voc" (list "err" (format nil "Error: the descriptors of the Dictionary ‘~a’ have not been removed
           since the Dictionary is used by at least one Description Base." voc-name))))
  (let ((ncanc (caar (my-query "select delete_descriptors($1)" voc-id))))
    (modified-data)
    (redirect-to "operate-voc" (list "msg" (format nil "~a descriptors successfully removed
                                                   from Dictionary ‘~a’" ncanc voc-name)))))

(defun delvoc (voc-id voc-name)
  (when (get-all-base-id-of-voc voc-id)
    (redirect-to "operate-voc" (list "err" (format nil "Error: the Dictionary ‘~a’ has not been removed
           since it is used by at least one Description Base." voc-name))))
  (my-query "delete from vocabularies where id = $1" voc-id)
  (modified-data)
  (unset-current-vocabulary)
  (redirect-to "operate-page" (list "msg" (format nil "Dictionary ‘~a’ successfully removed." voc-name))))

(defun over-voc (voc-id voc-name)
  (let ((overs (over-specified-descriptors voc-id)))
    (unless overs
      (redirect-to "operate-voc" (list "msg" "No overspecified descriptors")))
    (let ((tmpl-name (merge-pathnames +server-root+ "over-voc.tmpl"))
	  (over-vals (loop for (v1 v2 v3 v4) in overs
			   collect (list :v1 v1 :v2 v2 :v3 v3 :v4 v4))))
      (with-output-to-string (stream)
	(html-template:fill-and-print-template
	 tmpl-name
	 (list :allovers over-vals
	       :voc-name voc-name)
	 :stream stream)))))

(define-easy-handler (do-remove-over :uri "/removeover") (remove cancel)
  (ensure-in-session)
  (when cancel
    (redirect-to "operate-voc" (list "msg" "Overspecified containment relations not removed")))
  (remove-over (get-current-voc-id))
  (redirect-to "operate-voc" (list "msg" "Overspecified containment relations removed")))

(define-easy-handler (do-op-voc1 :uri "/op-voc1") (selvoc rename newname crea vissmart check-voc
						   clone inserisci visalfa vistree over-voc dwl-voc deldes delete)
  (ensure-in-session)
  (when (and selvoc (string/= selvoc (get-current-voc-name)))
    (set-current-vocabulary selvoc))
  (let ((voc-id (get-current-voc-id))
	(voc-name (get-current-voc-name)))
    (cond (rename (rename voc-id newname))
	  (crea (copy-vocabulary clone voc-id voc-name))
	  (inserisci (redirect-to "operate-voc"))
	  (visalfa (visualize voc-name voc-id t))
	  (vistree (visualize voc-name voc-id nil))
	  (vissmart (visualize voc-name voc-id nil :smart t))
	  (over-voc (over-voc voc-id voc-name))
	  (check-voc (check-dictionary voc-id voc-name))
	  (dwl-voc (download voc-id))
	  (deldes (deldesc voc-id voc-name))
	  (delete (delvoc voc-id voc-name)))))

(defun visualize (voc-name voc-id alphabetic &key pub smart)
  (let* ((tmpl-name (merge-pathnames +server-root+ "vis-voc1.tmpl"))
 	 (ndesc (caar (my-query "select count(*) from descriptors where vocabulary = $1" voc-id)))
	 (root-name (caar (my-query "select value from descriptors d join vocabularies v on v.root = d.id where v.id = $1" voc-id)))
	 (datadesc (cond ((= 1 ndesc) (format nil "just a unique descriptor, the root ‘~a’." root-name))
			 ((> ndesc 1) (format nil "~d descriptors and root ‘~a’." ndesc root-name))
			 (t "Internal error. Please report it to the website developer!"))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (if alphabetic
	   (list :alpha t
		 :datadesc datadesc
		 :selvoc voc-name
		 :alldescp (load-all-desc-alpha voc-id))
	   (list :datadesc datadesc
		 :pub pub
		 :selvoc voc-name
		 :alltree (if smart
			      (load-all-desc-tree-sep voc-id root-name)
			      (load-all-desc-tree voc-id root-name))))
       :stream stream))))

(define-easy-handler (do-search-voc :uri "/search-voc") (input-data)
  (ensure-in-session)
  (let* ((voc-id (get-current-voc-id))
	 (voc-name (get-current-voc-name))
	 (all-descriptors (filter-descriptors voc-id input-data))
	 (tmpl-name (merge-pathnames +server-root+ "list-descriptors.tmpl")))
    (unless all-descriptors
      (redirect-to "operate-voc" (list "msg" "No descriptor found")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :intro "This is the result of your search:"
	     :voc-name voc-name
	     :datadesc (loop for (id name) in all-descriptors
			     collect (list :id id :name name)))
      :stream stream))))
  

(define-easy-handler (create-voc :uri "/create-voc") (name-voc root-voc)
  (ensure-in-session)
  (let (reply new-voc-id)
    (if (and name-voc root-voc)
	(if (null (caar (my-query "select is_vocabulary ($1)" name-voc)))
	    (if (setf new-voc-id (caar (my-query "select make_vocabulary ($1, $2, $3)" name-voc root-voc (get-current-user-id))))
		(setf reply (list "msg" (format nil "The Dictionary ‘~a’ has been successfully created." name-voc)))
		(setf reply (list "err" (format nil "An error arised during the building of the Dictionary ~a." name-voc))))
	    (setf reply (list "err" (format nil "The Dictionary ‘~a’ is already existing." name-voc))))
	(setf reply (list "err" "You must insert both the name of the new Dictionary as well as the name
                                 of its root descriptor")))
    (if new-voc-id
	(progn (set-current-vocabulary new-voc-id) (redirect-to "operate-voc" reply))
	(progn (unset-current-vocabulary) (redirect-to "operate-page" reply)))))

(define-easy-handler (ins-part :uri "/inspart") (block-to-insert)
  (ensure-in-session)
  (let ((voc-id (get-current-voc-id)))
    (multiple-value-bind (results errors) (with-input-from-string (s block-to-insert) (parse-vocabulary-tree s))
      ;;(break (format nil "inside upload, after parse, with results = ~a, errors = ~a" results errors))
      ;;(break (format nil "Errors = \"~a\"; Results=\"~a\"" errors results))
      (if errors
	  (redirect-to "operate-voc"
		       (list "err" (format nil "~a" errors)))
	  (loop with errs = nil
		for data in results
		for err = (insert-tree data voc-id)
		when err
		  do (push err errs)
		end
		;;do (break (format nil "data = ~a, err = ~a" data err))
		finally (if errs
			    (redirect-to "operate-voc" (list "err" (apply #'concatenate 'string errs)))
			    (progn (modified-data) (redirect-to "operate-voc" (list "msg" "Insertion successful.")))))))))

(define-easy-handler (ins-comp :uri "/inscomp") (compdesc indesc)
  (ensure-in-session)
  (let ((voc-id (get-current-voc-id)))
    (if (and voc-id (caar (my-query "select is_descriptor ($1, $2)" voc-id compdesc)))
	(multiple-value-bind (good errors)
	    (loop for d in (parse-comma indesc)  ; for each descriptor
		  for e = (check-desc-syntax d)  ; check its syntax
		  for r = (caar (my-query "select already_in ($1, $2)" voc-id d)) ; already present?
		  if (and e (eq r :null)) collect e into good ; if no then collect it
		    else
		      collect (format nil "The descriptor ‘~a‘ is already present or has a wrong syntax." d) into errors
		  end
		  finally (return (values good errors)))
	  (if (null errors)
	      (loop for d in good do (my-query "select make_in_descriptor ($1, $2, get_descriptor($1, $3))" voc-id d compdesc)
		    finally (progn
			      (modified-data)
			      (redirect-to "operate-voc"
					 (list "msg"  (format nil "The following descriptors have been inserted:~%~{  ~a~%~}~%" good)))))
	      (redirect-to "operate-voc"
			   (list "err" (format nil "The following errors have been detected:~%~{  ~a~%~}~%" errors)))))
	(redirect-to "operate-voc"
		     (list "err" (format nil "The descriptor ~a does not exist." compdesc))))))

(define-easy-handler (rendes :uri "/rendes") (from to)
  (ensure-in-session)
  (let ((voc-id (get-current-voc-id)))
    (cond ((null voc-id) (redirect-to "operate-voc"
				      (list "err" "Internal error 702, please report this error to the website developer")))
	  ((null (caar (my-query "select is_descriptor ($1, $2)" voc-id from)))
	   (redirect-to "operate-voc"
			(list "err" (format nil "The descriptor ‘~a’ does not exist." from))))
	  ((caar (my-query  "select is_descriptor ($1, $2)" voc-id to))
	   (redirect-to "operate-voc"
			(list "err" (format nil "‘~a’ is the name of an already present descriptor." to))))
	  (t (my-query "update descriptors set value = $1 where value = $2" to from)
	     (redirect-to "operate-voc"
			  (list "msg" "Operation performed successfully"))))))
	     

(define-easy-handler (do-upload1 :uri "/upload1") (file)
  (ensure-in-session)
  (let ((voc-id (get-current-voc-id))
        (fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "operate-voc"
		     (list "err" (format nil "You must select a file of descriptors")))
	;;(let* ((root (caar (my-query "select value from vocabularies v
           ;;                           join descriptors d on d.id = v.root where v.id = $1" voc-id)))
	(multiple-value-bind (results errors) (with-open-file (s fpath) (parse-vocabulary-tree s))
	  ;;(break (format nil "inside upload, after parse, with results = ~a, errors = ~a" results errors))
	  (if errors
	      (redirect-to "operate-voc"
			   (list "err" (format nil "~a" errors)))
	      (loop with errs = nil
		    for data in results
		    for err = (insert-tree data voc-id)
		    when err
		      do (push err errs)
		    end
		    finally (if errs
				(redirect-to "operate-voc" (list "err" errs))
				(progn (modified-data) (redirect-to "operate-voc" (list "msg" "Insertion successful."))))))))))

(defun insert-tree (data voc-id &optional no-insert)
  (labels ((get-parts (d)
	     (if (atom d)
		 (cons (cons d nil) nil)
		 (let* ((des (first d))
			(subs (second d))
			(comps (third d))
			(dess (list des))
			(triples nil))
		   (loop for s in subs
			 for (desss . tripless) = (get-parts s)
			 do (setf dess (append desss dess)
				  triples (append tripless triples))
			    (push (list :sub des (if (atom s) s (car s))) triples))
		   (loop for c in comps
			 for (desss . tripless) = (get-parts c)
			 do (setf dess (append desss dess)
				  triples (append tripless triples))
			    (push (list :comp des (if (atom c) c (car c))) triples))
		   (cons dess triples)))))
    (let* ((splits (get-parts data))
	   ;; (dess (car splits))
	   (triples (cdr splits))
	   ;; (trip-des (union (mapcar #'second triples) (mapcar #'third triples) :test #'string=))
	   (table (make-hash-table :test 'equalp)))
      ;;(break (format nil "Insert tree: splits = ~a, triples = ~a" splits triples))
      (loop for (op father son) in triples
	    when (eq op :sub)
	      do (push father (gethash son table)))
      ;;(break (format nil "Insert tree 2: ~a" table))
      (let ((corretto (loop for v being the hash-value of table using (hash-key k)
			    never (> (length v) 1))))
	(when (and corretto (not no-insert))
	  (with-connection +connect+
	    (with-transaction ()
	      (loop for (op father son) in triples
		    if  (eq op :sub)
		      do (my-simple-query "select make_sub_descriptor_e ($1, $2, $3)" voc-id son father)
		    else
		      do (my-simple-query "select make_in_descriptor_e ($1, $2, $3)" voc-id son father)
		    end))))
	(unless corretto
	  (format nil "Error in descriptors: ~{~a~^, ~}.<br/>Maybe they have multiple superdescriptors?"
		  (loop for v being the hash-value of table using (hash-key k)
			when (> (length v) 1)
			  collect k)))))))

(define-easy-handler (do-area :uri "/do-area") (err msg)
  (ensure-in-session)
  (let* ((voc-name (get-current-voc-name))
	 (tmpl-name (merge-pathnames +server-root+ "staging-page.tmpl"))
	 (cur-voc (loop for (v c) in (get-all-vocs)
			collect (list :vocabulary v :count c)))
	 (cur-bas (loop for (b v c) in (get-all-bases)
			collect (list :base b :voc v :count c)))
	 ;(cur-voc (mapcar #'car (my-query "select name from vocabularies")))
	 ;(cur-bas (mapcar #'car (my-query "select name from bases")))
	 (nvoc (length cur-voc))
	 (nbas (length cur-bas))
	 (hasvoc (> nvoc 0))
	 (hasbas (> nbas 0))
	 (cur-voc-selected (when hasvoc
			     (unless voc-name
			       (setf voc-name (second (first cur-voc)))
			       (set-current-vocabulary voc-name))
			     (mapcar (lambda (x) (string= (second x) voc-name)) cur-voc))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :user (session-value 'user)
	     :error err
	     :result msg
	     :hasvoc hasvoc
	     :hasbas hasbas
	     :nvoc nvoc
	     :vocs (loop for x in cur-voc
			 for y in cur-voc-selected
			 collect (cons :selected (cons y x)))
	     :nbas nbas)
       :stream stream))))

;; (defun parse-for-check (root stream)
;;   (start-scanner stream)
;;   (let ((top (parse-descriptor-block stream)))
;;     (if (string= root (car top))
;; 	top
;; 	"The first descriptor must be the root ~a of the Dictionary" root)))

(define-easy-handler (check-voc :uri "/check-voc") (root-des file)
  (declare (ignore root-des))
  (ensure-in-session)
  (let ((fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "do-area"
		     (list "err" "You must select a file of descriptors"))
	(multiple-value-bind (results errors) (with-open-file (s fpath) (parse-vocabulary-tree s))
	  ;;(break (format nil "inside upload, after parse, with results = ~a, errors = ~a" results errors))
	  (if errors
	      (redirect-to "do-area"
			   (list "err" (format nil "~a" errors)))
	      (loop with errs = nil
		    for data in results
		    for err = (insert-tree data 0 t)
		    when err
		      do (push err errs)
		    end
		    finally (if errs
				(redirect-to "do-area" (list "err" (format nil "~{~a<br/>~}" errs)))
			        (redirect-to "do-area" (list "msg" "The file is correct. No check has been done about
                                   the connectivity of all the descriptors.")))))))))

(define-easy-handler (do-test :uri "/test") ()
  (ensure-in-session)
  (modified-data)
  (redirect-to "operate-voc"))
	  
(defun modified-data ()
  (refresh-views))
