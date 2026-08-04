;;;; base-query.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun make-query (descriptors mod numd)
  "create a query string for searching descriptions giving descriptors
  mod = all if all are required, else numd is the minimun number
  of descriptors to be find"
  (let* ((n1 numd)
	 (newdesc (loop for d in descriptors
			if (find #\* d)
			  collect "like"
			  and collect (substitute #\% #\* d)
			else
			  collect "="
			  and collect d
			end))
	 (n2 (if (string= mod "all")
		 (truncate (length newdesc) 2)
		 (min n1 (truncate (length newdesc) 2)))))	  
    (format
     nil
     "with dd as (select id as did
                from descriptors
                where vocabulary = $1
                and (~{value ~a '~a' ~^or ~})),
         d0 as (select s.idsub as d0id
	        from rec_subs s join dd on dd.did = s.idsup
		    union
                select did from dd),
         d1 as (select e.description as descid, count(distinct d0.d0id) as num
		from description_elements e
                     join d0 on e.descriptor = d0.d0id
		group by e.description
		having count(distinct d0.d0id) >= ~d)
    select d.name
    from descriptions d
         join d1 on d1.descid = d.id
    where d.base = $2
    order by d1.num desc"
     newdesc n2)))

(defun perform-query (base-id voc-id ks mod num &optional filter public)
  "execute a query for descriptors in ks, with at least num of them or all (string= mod all)
   in base base-id, that has vocabulary voc-id"
  (let* ((querystring (make-query ks mod num))
	 (docs (mapcar #'car (my-query querystring voc-id base-id))))
    (loop for d in docs
	  collect (load-all-description-trees base-id d filter public))))
 
(define-easy-handler (do-simple-search :uri "/simple-search")  (input-data mod numd pub)
  "Returns the documents with descriptors specified in the simple search input field"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (descriptors (parse-descriptors input-data))
	 (voc-id (voc-id-of-base base-id))
	 errors
	 (ks (loop for k in descriptors
		   if (is-descriptorv voc-id k)
		     collect k
		   else
		     do (push (format nil "The descriptor ‘~a’ is not present in the dictionary and has been ignored.<br/>" k)
			      errors)
		   end)))
    (unless ks
      (let ((page-to-return (if pub pub "operate-bas")))	  
	(redirect-to page-to-return (list "err" "No descriptor present in the Dictionary. The search operation has not
                                              been performed."))))
    (let* ((num (parse-integer numd :junk-allowed t))
	   (trees (perform-query base-id voc-id ks mod num))
	   (tmpl-name (merge-pathnames +server-root+ "search-result.tmpl")))
      (with-output-to-string (stream)
	(html-template:fill-and-print-template
	 tmpl-name
	 (list :err (when errors (format nil "~{~a~%~}" errors))
	       :selbas base-name
	       :query (loop for k in ks collect (list :term k))
	       :terms num
	       :pub pub
	       :simple-search t
	       :ndocs (length ks)
	       :alltrees (loop for tr in trees collect (list :result tr))
	       :has-result ks)
	 :stream stream)))))

(defun my-string= (a b)
  (if (or (find #\* a) (find #\* b))
      nil
      (string= a b)))

(define-easy-handler (do-advanced-search :uri "/advanced-search")  (search-input pub)
  "Ricerca le descrizioni e i documenti che contengono i descrittori specificati in ricerca"
  (ensure-in-session)
  (let* ((base-id (get-current-base-id))
	 (base-name (get-current-base-name))
	 (structure (parse-search-input search-input))
	 (voc-id (voc-id-of-base base-id))
	 ;;(user-id (get-current-user-id))
	 ;;(user-level (get-current-level))
	 (page-to-return (if pub pub "operate-bas"))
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
      (let* ((trees (perform-query base-id voc-id dess "all" (length dess) structure))
	     (numd (length trees))
	     (tmpl-name (merge-pathnames +server-root+ "search-result.tmpl")))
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

