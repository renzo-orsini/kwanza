;;;; printer.lisp
;;;; printing related functions (mostly for html, some of them for csv)

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun tree-to-string (tree &optional (stream t))
  "Emit a description tree in html format on a stream"
  (labels ((print-node (disp node stream)
	     (let ((root (first node))
		   (subs (second node))
		   (comps (third node)))
	       (format stream "~%~v@{~A~:*~}" disp #\Space)
	       (format stream "<a href=\"/showdes?input-data=~a\">~a</a>" root root)
	       (incf disp 3)
	       (when subs
		 (format stream "~%~v@{~A~:*~}{ " disp #\Space)
		 (incf disp)
		 (loop for s in subs
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}}" disp #\Space))
	       (when comps
		 (format stream "~%~v@{~A~:*~}[ " disp #\Space)
		 (incf disp)
		 (loop for s in comps
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}]" disp #\Space)))))
    (print-node 0 tree stream)))

(defun tree-to-string-in-level (tree &optional (stream t) (kind 1) (level 5))
  ;; kind 1 -> specialization, 2 -> containment
  (labels ((print-node (disp node stream kind level)
	     (let ((root (first node))
		   (childs (nth kind node)))
	       (format stream "~%~v@{~A~:*~}" disp #\Space)
	       (format stream "~a <a href=\"/showsubtree?input-data=~a&kind=~a&level=~a\">~a</a>"
		       root root kind level(if (= kind 1) "S" "C"))
	       (incf disp 3)
	       (when (> level 0)
		 (when childs
		   (format stream "~%~v@{~A~:*~}{ " disp #\Space)
		   (incf disp)
		   (loop for s in childs
			 do (print-node disp s stream kind (1- level)))
		   (decf disp)
		   (format stream "~%~v@{~A~:*~}}" disp #\Space))))))
    (print-node 0 tree stream kind level)))

(defun tree-to-string-sep (tree &optional (stream t) square)
  (labels ((print-node (disp node stream)
	     (let ((root (first node))
		   (subs (second node)))
	       (format stream "~%~v@{~A~:*~}" disp #\Space)
	       (format stream "<a href=\"/showdes?input-data=~a\">~a</a>" root root)
	       (incf disp 3)
	       (when subs
		 (format stream "~%~v@{~A~:*~}" disp #\Space)
		 (format stream "~c " (if square #\[ #\{))
		 (incf disp)
		 (loop for s in subs
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}" disp #\Space)
		 (format stream "~c" (if square #\] #\}))))))
    (print-node 0 tree stream)))

(defun tree-to-csv (tree &optional (stream t))
  (labels ((print-node (disp node stream)
	     (let ((root (first node))
		   (subs (second node))
		   (comps (third node)))
	       (format stream "~%~v@{~A~:*~}" disp #\,)
	       (format stream root)
	       (incf disp 1)
	       (when subs
		 (format stream "~%~v@{~A~:*~}{ " disp #\,)
		 (incf disp)
		 (loop for s in subs
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}}" disp #\,))
	       (when comps
		 (format stream "~%~v@{~A~:*~}[ " disp #\,)
		 (incf disp)
		 (loop for s in comps
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}]" disp #\,)))))
    (print-node 0 tree stream)))

(defun tree-to-html-string (tree)
  (with-output-to-string (s)
    (format s "<pre>")
    (tree-to-string tree s)
    (format s "~%</pre>")))

(defun tree-to-html-string-sep (tree &optional square)
  (with-output-to-string (s)
    (format s "<pre>")
    (tree-to-string-sep tree s square)
    (format s "~%</pre>")))

(defun base-tree-to-csv (tree &optional synthetic (stream t) simplyfied public)
  (declare (ignore synthetic simplyfied public))
  (labels ((print-node (disp node stream)
	     (let ((root (first node))
		   (num (second node))
		   (comps (third node)))
	       (format stream "~%~v@{~A~:*~}" disp #\,)
	       (format stream root)
	       (when (numberp num)
		 (format stream " (~a)" num))
	       (incf disp 1)
	       (when comps
		 (format stream "~%~v@{~A~:*~}[ " disp #\,)
		 (incf disp)
		 (loop for s in comps
		       do (print-node disp s stream))
		 (decf disp)
		 (format stream "~%~v@{~A~:*~}]" disp #\,)))))
    (loop for dd in tree
	  do (format stream "\"~A\"" (car dd))
	  do (print-node 1 (cons (cadr dd) (cons nil (cddr dd))) stream)
	  do (format stream "~%"))))

(defun base-to-string (trees base-id &optional synthetic (stream t) simplyfied public)
  "Visualize the descriptions of a base"
  (if synthetic
      (base-to-synthetic-string trees base-id stream public)
      (labels ((print-node (disp node stream)
		 (let ((root (first node))
		       (number (second node))
		       (children (third node)))
		   (format stream "~%~v@{~A~:*~}" disp #\Space)
		   (if (null number)
		       (format stream "~a  " root)
		       (format stream "~a (~a) " root number))
		   (incf disp 3)
		   (when children
		     (format stream "~%~v@{~A~:*~}[ " disp #\Space)
		     (incf disp)
		     (loop for s in children
			   do (print-node disp s stream))
		     (decf disp)
		     (format stream "~%~v@{~A~:*~}]" disp #\Space))))
	       (print-children (disp childs stream)
		 (loop for c in childs
		       do (print-node disp c stream)
		       )));;do (format stream "~%"))))
	(loop for (ddoc root childs) in trees
	      do (if simplyfied
		     (format stream "~%~%(\"~a\"  ~A ["
			   ddoc root)
		     (if public
			 (format stream "~%~%( <a href=\"/public-vis-base?&base-id=~a&description=~a\">\"~a\"</a>  ~A ["
			 base-id ddoc ddoc root)
			 (format stream "~%~%( <a href=\"/op-bas1?visdoc&base-id=~a&description=~a\">\"~a\"</a>  ~A ["
			 base-id ddoc ddoc root)))
	      do (print-children 2 childs stream)
	      do (format stream "~%   ]~%) ")))))
    
(defun base-to-synthetic-string (trees base-id stream public)
  "Visualize the descriptions of a base"
  (let ((counter 0))
    (labels ((print-node (node stream)
	       (let* ((root (first node))
		      (number (second node))
		      (children (third node))
		      (rootname (if (null number)
				    (format nil "~a " root)
				    (format nil "~a (~a) " root number))))
		 (incf counter (1+ (length rootname)))
		 (format stream "~a " rootname)
		 (when (and children (< counter 60))
		   (format stream "[")
		   (loop for s in children
			 do (print-node s stream))
		   (format stream "] " ))))
	     (print-children (childs stream)
	       (loop for c in childs
		     do (print-node c stream))))
      (loop for (ddoc root childs) in trees
	    do (if public
		   (format stream "~%( <a href=\"/public-vis-base?&base-id=~a&description=~a\">\"~a\"</a>  ~A ["
		       base-id ddoc ddoc root)
		   (format stream "~%( <a href=\"/op-bas1?visdoc&base-id=~a&description=~a\">\"~a\"</a>  ~A ["
		       base-id ddoc ddoc root))
	    do (print-children childs stream)
	    do (format stream " ...  ] ) ")))))

;; (let ((kind-of-base 1))
    ;;   (loop for (ddoc root childs) in trees
    ;; 	    do (cond ((= 1 kind-of-base)
    ;; 		      (format stream "~%~%( <a href=\"/op-bas1?visdoc&base-id=~a&description=~a\">\"~a\"</a>  ~A [" base-id ddoc ddoc root))
    ;; 		     ((= 2 kind-of-base) 
    ;; 		      (format stream "~%~%( <a target=\"_blank\" href=\"~a~a\">\"~a\"</a>  ~A ["
    ;; 			      prefix ddoc ddoc root))
    ;; 		     ((= 3 kind-of-base)
    ;; 		      (let ((docname (merge-pathnames (format nil "~d/~a" base-id ddoc) +data-directories+)))
    ;; 			(if (probe-file docname)
    ;; 			    (format stream "~%~%( <a target=\"_blank\" href=\"data-directories/~d/~a\">\"~a\"</a>  ~A ["
    ;; 			            base-id ddoc ddoc root)
    ;; 			    (format stream "~%~%( \"~a\"  ~A [" ddoc root)))))
    ;; 	    do (print-children 2 childs stream)
    ;; 	    do (format stream "~%   ]~%) ")))))

(defun base-to-html-string (tree base-id &optional synthetic public)
  (with-output-to-string (s)
    (format s "<br/><pre>")
    (base-to-string tree base-id synthetic s nil public)
    (format s "~%</pre><br/>")))

(defun base-to-plain-string (tree base-id &optional synthetic public)
  (declare (ignore base-id))
  (with-output-to-string (s)
    (base-tree-to-csv tree synthetic s nil public)))
