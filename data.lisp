;;;; data.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun load-all-desc-raw (voc-id)
  ;; returns all the descriptors of vocabulary voc-id
  ;; with the form (id valore idsup idconts)
  (my-query "select d.id, d.value, s.idsup, array_agg(c.idcont)
             from descriptors d left join subs s on d.id = s.idsub
                                left join conts c on d.id = c.idin
             where vocabulary = $1
             group by d.id, d.value, s.idsup" voc-id))

(defun load-all-desc-alpha (voc-id)
  ;; restituisce tutti i descrittori in ordine alfabetico
  ;; nella forma lista (:id id :val valore :idsup idsup
  ;;                    :vsup: valoresup :idcont idcont :vcont valorecont)
  (let* ((alldesc (load-all-desc-raw voc-id))
	 (table (make-hash-table)))
    (loop for x in alldesc
	  for (id . nil) = x
	  do (setf (gethash id table) x))
    (sort
     (loop for (id val idsup idcont) in alldesc
	   for vcont = (loop for i across idcont
			     collect (format nil "<a href=\"#id~d\">~a</a> " i (second (gethash i table))))
	   collect (list :id id :val val :idsup idsup :vsup (second (gethash idsup table))
			:vcont (when (not (equalp idcont #(:NULL)))
				 (apply #'concatenate 'string vcont))))
     #'string<= :key #'fourth)))

(defun load-all-desc-tree (voc-id root-name &optional (printer #'tree-to-html-string))
  ;; returns as string the tree of descriptors with the root specified
  ;; each node of the tree has the form: (descriptor subdescriptor-list component-list)
  (let ((alldesc (load-all-desc-raw voc-id)) ; load all the descriptors as a tablei
	(idtable (make-hash-table)) ; table id -> value
	(suptable (make-hash-table :test 'equalp)) ; table valsup -> valsub, ..., valsubN
	(contable (make-hash-table :test 'equalp)) ; table valcont -> valin1, ..., valinN
	(vistable (make-hash-table :test 'equalp))) ; table val -> has-been-already-visited
    ;; first pass, build the table id -> value
    (loop for (did dval nil nil) in alldesc
	  do (setf (gethash did idtable) dval))
    ;; second pass, build the other two tables
    (loop for (did dval supid contids) in alldesc
	  do (let ((supval (gethash supid idtable))
		   (contvals (loop for x across contids
				   when (not (eql x :null))
				     collect (gethash x idtable))))
	       (push dval (gethash supval suptable))
	       (loop for x in contvals
		     do (push dval (gethash x contable)))))
    (labels ((get-desc (val)
	       (if (gethash val vistable)
		   (list (decorate val) nil nil)
		   (list (setf (gethash val vistable) val)
			 (sort (loop for x in (gethash val suptable)
				     collect (get-desc x))
			       #'string<= :key #'car)
			 (sort (loop for x in (gethash val contable)
				     collect (get-desc x))
			       #'string<= :key #'car)))))
      (funcall printer (get-desc root-name)))))

(defun decorate (n)
  (concatenate 'string n " (*)"))

(defun load-all-desc-tree-sep (voc-id root-name &optional (printer #'tree-to-html-string-sep))
  ;; returns as string the tree of descriptors with the root specified
  ;; each node of the tree has the form: (descriptor list)
  (let ((alldesc (load-all-desc-raw voc-id)) ; load all the descriptors as a table
	(idtable (make-hash-table)) ; table id -> value
	(suptable (make-hash-table :test 'equalp)) ; table valsup -> valsub, ..., valsubN
	(contable (make-hash-table :test 'equalp)) ; table valcont -> valin1, ..., valinN
	(vistable (make-hash-table :test 'equalp)) ; table val -> has-been-already-visited
	(disttable (make-hash-table :test 'equalp)) ; table val -> min distance from root either by sub or cont
	(maxvalue 1000000)
	(root-id (root-id-of-voc voc-id)))
    ;; first pass, build the table id -> value
    (setf (gethash root-id disttable) 0)
    (loop for (did dval nil nil) in alldesc
	  do (setf (gethash did idtable) dval))
    ;; second pass, build the other two tables
    (loop for (did dval supid contids) in alldesc
	  do (let ((supval (gethash supid idtable))
		   (contvals (loop for x across contids
				   when (not (eql x :null))
				     collect (gethash x idtable)))
		   (distval (gethash dval disttable)))			     
	       (push dval (gethash supval suptable))
	       (when distval
		 (setf (gethash supval disttable) (min distval (gethash supval disttable maxvalue))))
	       (loop for x in contvals		     
		     do (push dval (gethash x contable)))))
    (labels ((get-desc-super (val)
	       (if (gethash (decorate val) vistable)
		   (list val nil nil)
		   (list (setf (gethash val vistable) val)
			 (sort (loop for x in (gethash val suptable)
				     collect (get-desc-super x))
			       #'string<= :key #'car))))
	     (get-desc-cont (val)
	       (if (gethash val vistable)
		   (list (decorate val) nil nil)
		   (list (setf (gethash val vistable) val)
			 (sort (loop for x in (gethash val contable)
				     collect (get-desc-cont x))
			       #'string<= :key #'car)))))
      (multiple-value-bind (no-with-super no-with-container)
	  (loop for (did dval supid contids) in alldesc
		when (db-null supid)
		  collect (list did dval) into no-with-super
		end
		when (equalp contids #(:null))
		  collect (list did dval) into no-with-container
		end
		finally (return (values no-with-super no-with-container)))
	(setf no-with-super (sort no-with-super #'string<= :key #'cadr)
	      no-with-container (sort no-with-container #'string<= :key #'cadr))
	(concatenate
	 'string
	 (apply #'concatenate 'string
		(loop for x in no-with-super
		      for z = (clrhash vistable)
		      for y = (get-desc-super (cadr x))
		      collect (funcall printer y)))
	 "<br>---------------<br>"
	 (apply #'concatenate 'string
		(loop for x in no-with-container
		      for z = (clrhash vistable)
		      for y = (get-desc-cont (cadr x))
		      collect (funcall printer y t))))))))
