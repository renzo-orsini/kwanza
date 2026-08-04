;;;; bases.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun set-current-base (bas)
  (let ((current-name (session-value 'base-name))
	(current-id (session-value 'base-id)))
    (if (stringp bas)
	(unless (and current-id current-name (string= bas current-name))
	  (let ((bas-info (car (my-query "select id, vocabulary from bases where name = $1" bas))))
	    (setf (session-value 'base-name) bas
		  (session-value 'base-id) (first bas-info))
	    (set-current-vocabulary (second bas-info))))
	(unless (and current-id (eql bas current-id))
	  (let ((bas-info (car (my-query "select name, vocabulary from bases where id = $1" bas))))
	    (setf (session-value 'base-id) bas
		  (session-value 'base-name) (first bas-info))
	    (set-current-vocabulary (second bas-info)))))))

(defun get-current-base-id ()
  (let ((sess-base (session-value 'base-id)))
    (if sess-base
	sess-base
	(progn (set-current-base (get-default-base-id))
	       (session-value 'base-id)))))
      

(defun get-current-base-name ()
  (session-value 'base-name))

(defun unset-current-base ()
  (setf (session-value 'base-id) nil
	(session-value 'base-name) nil))

(define-easy-handler (do-make-default-bas :uri "/make-default-bas")  (make-default unmake-default)
  (ensure-in-session)
  (if make-default
      (set-default-base-id)
      (null-default-base-id))
  (redirect-to "operate-bas" (list "msg" "Operation successful")))

(define-easy-handler (delete-description :uri "/deldesc") (deldoc)
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (des-id (caar (my-query "select id from descriptions where base = $1 and name = $2" base-id deldoc))))
    (when des-id
      (my-query "delete from descriptions where base = $1 and name = $2" base-id deldoc)
      (redirect-to "operate-bas" (list "msg" "Removal successful")))))

(define-easy-handler (do-op-bas1 :uri "/op-bas1") (selbas rename newname deldesc
            inserisci visdoc vistree search-by-name description dwl-bas dwl-bas-as-text delete)
  (ensure-in-session)
  (when selbas ;;(string/= selbas (get-current-base-name))
    (set-current-base selbas))
  (let ((base-id (get-current-base-id))
	(base-name (get-current-base-name)))
    (cond (rename (rename-base base-id newname))
	  (inserisci (redirect-to "operate-bas"))
	  (vistree (visualize-base base-name base-id))
	  (deldesc (delete-all-descriptions base-id))
	  (search-by-name (search-description-by-name base-name base-id description))
	  (visdoc (visualize-description base-name base-id description))
	  (dwl-bas (download-base base-id))
	  (dwl-bas-as-text (download-base-as-text base-id))
	  (delete (delbase base-id base-name)))))

(defun null-text-input (text)
  (or (null text) (string= "" (string-trim '(#\Space #\Tab) text))))

(defun rename-base (base-id newname)
  (when (null-text-input newname)
    (redirect-to "operate-page" (list "err" "You must insert a new name")))
  (let ((duplicate-name (my-query "select id from bases where name = $1" newname)))
    (if duplicate-name
	(redirect-to "operate-bas" (list "err" (format nil "The base ‘~a’ is already existent." newname)))
	(progn
	  (my-query "update bases set name = $1 where id = $2" newname base-id)
	  (set-current-base newname)
	  (redirect-to "operate-bas" (list "msg" "Rename successful."))))))

(defun download-base (base-id)
  (setf (hunchentoot::content-type*) "text/csv")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=results.csv"))
  (load-all-description-trees base-id nil nil nil (lambda (x y z)
						(declare (ignore y z))
						(with-output-to-string (s)
						  (base-tree-to-csv x s)))))

(defun download-base-as-text (base-id)
  (setf (hunchentoot::content-type*) "text/txt")
  (setf (hunchentoot::header-out 'hunchentoot::content-disposition)
	(format nil "attachment ;filename=results.txt"))
  (load-all-description-trees base-id nil nil (lambda (x y z)
						(declare (ignore y z))
						(with-output-to-string (s)
						  (base-to-string x base-id nil s t)))))

(defun delete-all-descriptions (base-id)
  (my-query "delete from descriptions where base = $1" base-id)
  (uiop:delete-directory-tree (merge-pathnames (format nil "~d/" base-id) +data-directories+)
			      :validate t :if-does-not-exist :ignore)
  (redirect-to "operate-bas" (list "msg" "Removal successful")))

(defun delbase (base-id base-name)
  (my-query "delete from bases where id = $1" base-id)
  (uiop:delete-directory-tree (merge-pathnames (format nil "~d/" base-id) +data-directories+)
			      :validate t :if-does-not-exist :ignore)
  (unset-current-base)
  (redirect-to "operate-page" (list "msg" (format nil "The Base ‘~a’ has been successfully removed." base-name))))

(defun base-summary (base-id)
  (let* ((totarts (caar (my-query "select count(*) from artifacts where base = $1" base-id)))
	 (totfiles (caar (my-query "select count(*) from files where base = $1" base-id)))
	 (descarts (caar (my-query "select count(*) from descriptions d join artifacts a on a.name = d.name where d.base = $1 and a.base= $1"
				    base-id)))
	 (artsdesc (if (= 0 totarts)
		       "no objects"
		       (if (= 0 descarts)
			   (format nil "~d object~p" totarts totarts)
			   (format nil "~d object~p, of which ~d associated to descriptions" totarts totarts descarts))))
	 (filesdesc (if (= 0 totfiles)
			"no files."
			(format nil "~d file~p associated to the ~d objects." totfiles totfiles totarts)))
	 (ndesc (caar (my-query "select count(*) from descriptions where base = $1" base-id)))
	 (datadesc (cond ((= 0 ndesc) (format nil "no descriptions"))
			 ((= 1 ndesc) (format nil "just a unique description"))
			 ((> ndesc 1) (format nil "~d descriptions" ndesc)))))
    (format nil "~a, ~a, and ~a" datadesc artsdesc filesdesc)))


(defun visualize-base (base-name base-id &key pub)
  (let* ((tmpl-name (merge-pathnames +server-root+ "vis-bas1.tmpl")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :datadesc (base-summary base-id)
	     :pub pub
	     :selbas base-name
	     :alltree (load-all-description-trees base-id))
       :stream stream))))

(defun search-description-by-name (base-name base-id description)
  (let* ((tmpl-name (merge-pathnames +server-root+ "vis-bas1.tmpl"))
	 (datadesc nil)
	 (all-descs  (load-all-description-trees base-id description))
	 (num-descs (length all-descs)))
    (when (null-text-input description)
      (redirect-to "operate-bas" (list "err" "Please fill the description identifier field.")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :datadesc datadesc
	     :selbas base-name
	     :description description
	     :alltree all-descs
	     :numdesc num-descs)
	     ;;:docdata (get-desc-data base-id description))
       :stream stream))))

(defun visualize-description (base-name base-id description)
  (let* ((tmpl-name (merge-pathnames +server-root+ "show-description.tmpl"))
	 (datadesc (get-desc-data base-id description)))
    (when (null-text-input description)
      (redirect-to "operate-bas" (list "err" "Please fill the description identifier field.")))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :selbas base-name
	     :description description
	     :alltree (load-all-description-trees base-id description) ;
	     :docdata datadesc)
       :stream stream))))

(defun present-extra-data-for-description (obj-id desc-name obj-desc obj-ref b-desc cont-in vfn vfp vft)
  (declare (ignore b-desc obj-id))
  (let* ((supobj (when cont-in (get-artifact-name-from-id cont-in)))
	 (part1 (format nil "The associated object “<a href=\"/show-artifact?input-data=~a\">~a</a>” is described as:<p>~a</p>
                     <p>~a</p>~:[~;contained in “<a href=\"/show-artifact?input-data=~a\">~a</a>”~]" desc-name desc-name obj-desc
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

(defun get-desc-data (base-id desc-name)
  (let ((data (get-artifact-data-with-files base-id desc-name)))
    (when data
      (destructuring-bind (obj-id obj-desc obj-ref b-desc cont-in vfn vfp vft) data
	(present-extra-data-for-description obj-id desc-name obj-desc obj-ref b-desc cont-in vfn vfp vft)))))

(defun expand-desc (desc all-descs)
  "expansion of desc on all-descs"
  (let* ((f1b (position #\* desc))
	 (subdesc (if (zerop f1b)
		      (subseq desc 1 (position #\* desc :start 1))
		      (subseq desc 0 f1b))))
    (delete-if-not (lambda (x) (search subdesc x)) all-descs)))

(defun exact-substring= (a b all-sup-sub)
  (or (string= a b)
      (let ((hh (gethash b all-sup-sub)))
	(and hh (gethash a hh)))))

(defun substring= (a b all-descs all-sup-sub)
  (if (find #\* b)
      (let ((allb (expand-desc b all-descs)))
	(loop for x in allb thereis (exact-substring= a x all-sup-sub)))
  (or (string= a b)
      (let ((hh (gethash b all-sup-sub)))
	(and hh (gethash a hh))))))
      
(defun is-compatible (tree structure all-descs all-sup-sub)
  "given a tree of descriptions, return t or nil if it matches with the structure"
  (let ((s1 (cons (cadr tree) (cons nil (cddr tree)))))
    (labels ((has-compatible-children (tree str)
	       (when tree
		 (let ((tree-childs (third tree)))
		   (when (consp tree-childs)
		     (or (loop for ch in str
			       always (loop for source in tree-childs
					      thereis (is-tree-compatible source ch)))
			 (loop for source in tree-childs
				 thereis (has-compatible-children source str)))))))
	     (is-tree-compatible (t1 t2)
	       (when (consp t1)
		 (or (and (substring= (car t1) (car t2) all-descs all-sup-sub)
			  (or (and (null (third t1)) (null (third t2)))
			      (has-compatible-children t1 (third t2))))
		     (has-compatible-children t1 (list t2))))))
      (if (atom (car structure))
	  (is-tree-compatible s1 structure)
	  (has-compatible-children s1 structure)))))

(defun load-all-description-trees (base-id &optional des-name filter public (printer #'base-to-html-string))
  "returns an html (by default) string containing all the descriptions of the specified base-id unless
   des-name is present. In such a casa returns only the description with the name specified.
   If filter is t des-name is taken only as pattern.
   If public is t the link to the public showing page is returned, otherwise to the inner page that
   allows modification of the description
   Printer is the printer of the tree: possible values are:
     - base-to-html-string (print in html format to be shown on a web page
     - base-tree-to-csv (print in csv format"
  (let* ((alldesc (load-all-descriptions-raw base-id des-name)) ; carica tutte le descrizioni
	 (synthetic (and (null des-name) (null filter)))
	 (destable (make-hash-table))) ; tabella per id
    (loop for (did ddoc droot eid svalue ecode epart eunc ciddescelcontext cord) in alldesc
	  for svalue1 = (if (coalesce eunc) (concatenate 'string svalue " ?") svalue) ;; for uncertain attributes
	  for cc = (coalesce ciddescelcontext 0) ;(if (eq ciddescelcontext :null) 0 ciddescelcontext)
	  for triple = (or (gethash did destable)
			   (setf (gethash did destable)
				 (list ddoc droot (make-hash-table))))
          for dtable = (third triple)
	  do (push  (list eid svalue1 (coalesce ecode) (coalesce epart) (coalesce cc) (coalesce cord))
		    (gethash cc dtable)))
    (labels ((get-tree (eid dtable)
	       (loop for (eid svalue ecode epart ciddescelcontext cord) in (sort (gethash eid dtable) #'<= :key #'sixth)
		     collect (list svalue ecode (get-tree eid dtable)))))
      (let* ((all-res (loop for did being the hash-key of destable
	 		      using (hash-value (ddoc droot dtable))
			    collect (list ddoc (cadar (gethash 0 dtable)) (get-tree droot dtable))))
	     (voc-id (caar (my-query "select vocabulary from bases where id = $1" base-id)))
	     (all-descs (loop for (x) in (my-query "select value from descriptors where vocabulary = $1" voc-id) collect x))
	     (all-sup-sub (when filter
			   (let ((couples (my-query "select p.value, b.value
                                                        from rec_subs r join descriptors p on p.id = r.idsup
                           join descriptors b on b.id = r.idsub"))
				 (ht (make-hash-table :test 'equalp)))
			     (loop for (k v) in couples
				   when (null (gethash k ht))
				     do (setf (gethash k ht) (make-hash-table :test 'equalp))
				   end
				   do (setf (gethash v (gethash k ht)) t))
			     ht))))
	(when filter
	  (setf all-res (delete-if-not (lambda (x) (is-compatible x filter all-descs all-sup-sub)) all-res)))
	(funcall printer all-res base-id synthetic public)))))
;;	(values (funcall printer all-res base-id synthetic) (length all-res))))))

(define-easy-handler (do-operate-bas :uri "/operate-bas")  (selbas err msg)
  "Create a page to insert data in a Description base and visualize it"
  (ensure-in-session)
  (when selbas
    (set-current-base selbas))
  (let* ((user-level (get-current-user-level))
	 (base-id (get-current-base-id))
	 (def-id (get-default-base-id))
	 (is-default (unless (or (db-null base-id) (db-null def-id)) (= def-id base-id)))
	 (base-name (get-current-base-name))
	 (tmpl-name (merge-pathnames +server-root+ "operate-bas.tmpl"))
	 (description (caar (my-query "select description from bases where id = $1" base-id))))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :err err
	     :msg msg
	     :is_default is-default
	     :voc (voc-name-of-base base-id)
	     :description description
	     :datadesc (base-summary base-id)
	     :selbas base-name)
       :stream stream))))

(defun insert-description (base-id doc desc obj-desc obj-link superobj fileElem &key replace)
  "insert a description into the database
   Parameters: base-id, the Description Base in which to insert the description
               doc,
               desc, the textual specification of the description (to be parsed)
               obj-desc, the natural language description of the (eventual) associated object
               obj-link, the link to the object, if exists,
               superobj, the code of the containing object, if it exist,
               fileElem, the (eventual) single file associated to the object
               replace, if this was a replacement and not a new description"
  (with-input-from-string (s desc)
    (let ((desp (catch 'parse-error (parse-descriptionb s))))
      (if (stringp desp)
	  (concatenate 'string desp " Failed operation.")
	  (let* ((voc-id (voc-id-of-base base-id))
	 	 (root-id (root-id-of-voc voc-id))
		 (cont-id :NULL))
	    (when (not-web-null superobj)
	      (setf cont-id (get-artifact-id superobj base-id))
	      (when (db-null cont-id)
		(redirect-to "operate-bas"
			     (list "err" (format nil "The container object “~a” does not exists,
                            nothing has been inserted." superobj)))))
	    (multiple-value-bind (datac errors) (translate-data voc-id root-id (list (list doc desp)))
	      (if errors
		  (format nil "~{~A ~}<br/>" errors)
		  (progn
		    (when replace
		      (my-query "delete from descriptions where base = $1 and name = $2" base-id doc))
		    (let ((des-id (make-description base-id doc)))
		      (if des-id
			  (progn
			    (insert-des-tree (second (first datac)) des-id)
			    (when (and (not replace)
				       (or (not-web-null obj-desc) (not-web-null obj-link)
					   (cdr fileElem)))
			      (let ((art-id (make-artifact base-id doc obj-desc obj-link cont-id)))
				(loop for f in fileElem
				      do (insert-single-file base-id art-id f)))))
			  (if replace
			      (format nil "‘~a’ has not been replaced" doc)
			      (format nil "Insertion of ‘~a’ failed." doc))))))))))))

(define-easy-handler (do-insdesc :uri "/insdesc")  (des-name description obj-desc obj-link superobj (file :parameter-type (list 'list)))
  "insert a new description for des-name (must be new) in the current Descriptions Base.
   des-name (the key of the description, and the key of the corresponding object if exists)
   description, the structure of the description
   obj-desc, the natural language description of the corresponding object, if it exists,
   obj-link, the link of the corresponding object, if it exists,
   superobject, the id of the container object, if it exists
   the files associated to the object, if it exists"
  "inserisce la descrizione di un des-name nella base corrente: il des-name non deve essere già presente"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name)))
    (if (caar (my-query "select 1 from descriptions where base = $1 and name = $2" base-id des-name))
	(redirect-to "operate-bas" (list "err" (format nil "The description ‘~a’ already exists in 
              ‘~a’." des-name base-name)))
	(let ((ins-errors (insert-description base-id des-name description obj-desc obj-link superobj file)))
	  (if ins-errors
	      (redirect-to "operate-bas" (list "err" ins-errors))
	      (redirect-to "operate-bas" (list "msg" "Insertion successful.")))))))

(define-easy-handler (do-repldesc :uri "/repldesc")  (des-name description)
  "replace a des-name in the current Description Base with a new description"
   (ensure-in-session)
  (let* ((base-id (get-current-base-id))
         (base-name (get-current-base-name)))
    (unless (my-query "select 1 from descriptions where base = $1 and name = $2" base-id des-name)
      (redirect-to "operate-bas" (list "err" (format nil "The description ‘~a’ does not exist
              in ‘~a’." des-name base-name))))
    (let ((ins-errors (insert-description base-id des-name description nil nil nil nil :replace t)))
      (if ins-errors
	  (redirect-to "operate-bas" (list "err" ins-errors))
	  (redirect-to "operate-bas" (list "msg" "Replacement successful."))))))

(define-easy-handler (uploadfilebas :uri "/uploadfilebas") (file)
  "insert a description file in the current Descriptions Base"
  (ensure-in-session)
  (let ((base-id (get-current-base-id))
        (fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "operate-bas"
		     (list "err" (format nil "You must select a file of descriptions.")))
	(let* ((voc-id (voc-id-of-base base-id))
	       (root-id (root-id-of-voc voc-id))
	       (data (with-open-file (s fpath) (parse-file-b s))))
					;(break (format nil "data parsed is = ~a" data))
	  (when (stringp data)
	    (redirect-to "operate-bas" (list "err" data)))
	  (let ((errors (insert-des-listb root-id data voc-id base-id)))
	    (if errors
		(redirect-to "operate-bas" (list "err" (format nil "Insertion failed. The following
                                                          errors arised: </br>~a" errors)))
		(redirect-to "operate-bas" (list "msg" "Insertion successful."))))))))

(define-easy-handler (checkbas :uri "/check-bas") (voc-bas file)
  "check the correctness of a description file in the current Description Base"
  (ensure-in-session)
  (unless voc-bas
    (redirect-to "do-area" (list "err" "You must select a dictionary to perform the check.")))
  (let ((voc-id (caar (my-query "select id from vocabularies where name = $1" voc-bas)))
        (fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "do-area"
		     (list "err" (format nil "You must select a file of descriptions and their descriptions.")))
	(let* ((root-id (root-id-of-voc voc-id))
	       (data (with-open-file (s fpath) (parse-file-b s))))
	  (when (stringp data)
	    (redirect-to "do-area" (list "err" data)))
	  (let ((errors (insert-des-listb root-id data voc-id 0 t)))
	    (if errors
		(redirect-to "do-area" (list "err" (format nil " The following
                                                          errors are present: </br>~a" errors)))
		(redirect-to "do-area" (list "msg" "No errors found in the file."))))))))

(define-easy-handler (checkdesbas :uri "/check-des-bas") (file)
  "check the syntactic correctness of a descriptions base"
  (ensure-in-session)
  (let ((fpath (first file))
	(fname (second file))
	(ftype (third file)))
    (if (not (and fpath fname ftype))
	(redirect-to "do-area"
		     (list "err" (format nil "You must select a file of descriptions.")))
	(let* ((data (with-open-file (s fpath) (parse-file-b s))))0
	  ;;(break (format nil "data is ~a" data))
	  (when (stringp data)
	    (redirect-to "do-area" (list "err" data)))
	  (let ((dess (sort (loop for x in data nconc (extract-identifiers (second x))) #'STRING<=)))
	    (redirect-to "do-area" (list "msg"
					 (format nil "No errors found in the file.<br/>
                                           List of descriptors found:<br/>~{  ~a<br/>~}" dess))))))))

(defun extract-identifiers (data)
  ;;(break "extract")
  (when (car data)
    (cons (car data)
	  (loop for x in (third data) nconc (extract-identifiers x)))))


(defun get-descriptors (block)
  "get all the descriptors of a block"
  (cons (car block)
	(loop for d in (third block)
	      nconc (get-descriptors d))))

(defun translate-childs (rootd root-id childs voc-id father-unc)
  "auxiliary function fro translate data"
  (let (errors
	translations)
    (loop for (des num ch unc) in childs
	  for des-id = (descriptor-to-id voc-id des)
	  do (cond ((null des-id)
		    (return-from translate-childs
		      (values nil (list (format nil "The descriptor ‘~a’ does not exists in the Dictionary<br/>" des)))))
		   ((not (is-rec-cont root-id des-id father-unc))
		    (return-from translate-childs
		      (values nil (list (format nil "The descriptor ‘~a’ cannot appear in the context
                                  of the descriptor ‘~a’ <br/>" des rootd)))))
		   (t (multiple-value-bind (tr err) (translate-childs des des-id ch voc-id unc)
			(if err
			    (setf errors (nconc errors err))
			    (push (list des-id num tr unc) translations))))))
    (values (nreverse translations) errors)))

(defun translate-data (voc-id root-id data)
  "convert a description tree with the names os the descriptors
   in a tree with the ids of them. Check if the descriptors are
   present in the vocabulary. Return the tree and the list of the
   (eventual) errors"
  (let (errors
	translations)
    (loop for (doc (rootd num childs unc)) in data
	  for de-id = (descriptor-to-id voc-id rootd)
	  do (unless de-id
	       (return-from translate-data
		 (values nil (list (format nil "The descriptor ‘~a’ does not exist in the Dictionary.<br/>" rootd)))))
	     
	     (unless (and de-id (is-rec-sub root-id de-id))
	       (return-from translate-data
		 (values nil (list (format nil "The descriptor ‘~a’ is not a subdescriptor of the root descriptor.<br/>" rootd)))))
	     (multiple-value-bind (tr err) (translate-childs rootd de-id childs voc-id unc)
	       (if err
		   (setf errors (nconc errors err))
		   (push (list doc (list de-id num tr unc)) translations))))
    (values (nreverse translations) errors)))

(defun insert-des-tree (tree des-id)
  "insert a description tree into the database"
  (labels ((insert-tree (des-tree father-id ord)
	     (let ((r (make-cont-des-element des-id (car des-tree) (second des-tree) (fourth des-tree)  father-id ord)))
	       (loop for c in (third des-tree)
		     for i from 0
		     do (insert-tree c r i))
	       r)))
    (destructuring-bind (d-id num ch unc) tree
      (let ((r (make-root-des-element des-id d-id num unc)))
	(loop for c in ch
	      for i from 0
	      do (insert-tree c r i))
	nil)))) ; nil segnala inserimento riuscito

(defun insert-des-listb (root-id data voc-id base-id &optional no-insert)
  "insert a list of description structure in the description base specified
   base-id: the identifier of the Description Base
   data: list of descriptions
   root-id: id of the description root
   voc-id: vocabulary of the Description base
   example of data:"
  ;; (("a1"
  ;;   ("image" NIL
  ;;    (("hunting scene: 1
  ;;       (("hunter" 1 NIL) ("hunter" 2 NIL) ("animal" NIL NIL)))
  ;;     ("hunting scene" 2 NIL) ("religious cerimony" NIL NIL))))
  ;;  ("a2"
  ;;   ("image" NIL
  ;;     ((religious cerimony 1 NIL) (religious cerimony 2 NIL)))))
  (multiple-value-bind (datac errors) (translate-data voc-id root-id data)
    (unless (or errors no-insert)
      (loop for (des-id tree) in datac
	    for did = (if (caar (my-query "select is_description ($1, $2)" base-id des-id))
			  (progn (push (format nil "Description ‘~a’ already present. " des-id) errors)
				 nil)
			  (make-description base-id des-id))
	    if des-id
	      do (insert-des-tree tree did)
	    else
	      do (push (format nil "Insertion of ‘~a’ failed." des-id) errors)
	    end))
    errors))

(defun how-many-names-existing (table column names)
  (caar (my-query (format nil "select count(*) from ~a where ~a in (~{'~a'~^,~})" table column names))))

(defun filenamep (value)
  "guess if value is the name of a file"
  (and (/= 4 (mismatch "http" value))
       (let* ((pos (position #\. value :from-end t))
	      (suffix-length (if pos (- (length value) pos) 0)))
	 (or (= suffix-length 4)
	     (= suffix-length 5)))))

