;;;; parser.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defparameter pars '( #\[ #\] #\{ #\}))
(defparameter separators '(#\Newline #\LineFeed #\Return #\, #\[ #\] #\{ #\}))
(defparameter lineseps  '(#\LineFeed #\Return))
(defparameter ignored '("," "
" #\LineFeed #\Return))
(defparameter spaces '(#\Space #\Tab))
(defparameter trimmed '(#\Space #\Tab \#Newline))

;;;; parser utilities

(defun parse-comma (string)
  "split string to all commas; returns all the substrings separated by comma"
  (loop for i = 0 then (1+ e)
	for j = (position #\, (subseq string i))
	for e = (or (and j (+ i j)) (length string))
	collect (subseq string i e)
	while j))

(defun parse-text-area-in-lines (text-area)
  (let ((pos (position-if (lambda (c) (member c lineseps)) text-area)))
    (if pos
	(cons (string-trim spaces (subseq text-area 0 pos))
	      (let ((newpos (position-if-not (lambda (c) (member c lineseps)) text-area :start pos)))
		(if newpos
		    (parse-text-area-in-lines (subseq text-area newpos))
		    nil)))
	(cons (string-trim spaces text-area) nil))))

;;;; scanner and parser

(defvar last-token)

(defun skip-spaces (stream)
  (loop for x = (peek-char nil stream nil nil)
	while (and x (member x spaces))
	do (read-char stream)
	finally (return x)))

(defun start-scanner (stream)
  (really-get-next-token stream))

(defun really-get-next-token (stream)
  (setf
   last-token
   (when (skip-spaces stream)
     (let ((first (read-char stream nil nil)))
       (cond ((null first) nil)
	     ((member first separators) (string first))
	     (t (string-right-trim
		 spaces
		 (concatenate
		  'string
		  (string first)
		  (loop for x = (peek-char nil stream nil nil)
			while (and x (not (member x separators)))
			do (read-char stream)
			collect x))))))))
  (when (member last-token ignored :test #'string=)
    (really-get-next-token stream)))

(defun peek-next-token (stream)
  (declare (ignore stream))
  last-token)

(defun consume-token (stream)
  (prog1 last-token
    (if last-token
	(really-get-next-token stream)
	nil)))

(defun next-token (stream)
  (peek-next-token stream)
  (consume-token stream))

(defun verify-and-normalize-descriptor (token)
  (when token
    (let* ((result (nsubstitute #\Space #\Tab token))
	   (len (length result))
	   (pieces (loop for i = 0 then (or (and j (position-if (lambda (c) (not (eql c #\Space))) result :start e)) len)
			 for j = (position #\Space (subseq result i))
			 for e = (and j (+ 1 i j))
			 collect (subseq result i e)
			 while j)))
      (apply #'concatenate 'string pieces))))

(defun check-desc-syntax (desc)
  "trim the descriptor and check it for syntactic correctens"
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) desc)))
    (if (loop for x across trimmed always (or (alpha-char-p x) (member x '(#\Space #\Tab #\Newline))))
	trimmed
	nil)))

(defun expect-descriptor (stream)
  (let* ((token (next-token stream))
	 (desc (verify-and-normalize-descriptor token)))
    (if desc
	(values desc nil)
	(values nil (format nil "Syntax error. Expecting a descriptor, found ~S"
			    (or desc ""))))))

(defun possibly-parse-for (stream open close)
  (when (string= (peek-next-token stream) open)
    (consume-token stream)
    (loop for tok = (peek-next-token stream)
	  while (and tok (string/= tok close))
	  collect (multiple-value-list (parse-descriptor-block stream)) into res
	  finally (let ((results (mapcar #'car res))
			(errors (mapcan #'second res)))
		    ;;(break (format nil "inside possible parse with results = ~a and errors = ~a" results errors))
		    (cond (errors (return-from possibly-parse-for (values nil errors)))
			  ((null tok)
			   (return-from possibly-parse-for (values nil (list (format nil "Expecting ‘~S‘ after:~%‘~S‘,
                                                                      but I did’nt find it.<br/>" close (caar results))))))
			  ((null results)
			   (return-from possibly-parse-for (values nil "Error, expecting descriptor, nothing found")))
			  (t (consume-token stream)
			     (return-from possibly-parse-for (values results nil))))))))

(defun possibly-parse-for-subs (stream)
  (possibly-parse-for stream "{" "}"))

(defun possibly-parse-for-comps (stream)
  (possibly-parse-for stream "[" "]"))

(defun parse-descriptor-block (stream)
  (multiple-value-bind (des err) (expect-descriptor stream)
    (when err (return-from parse-descriptor-block (values nil err)))
    (multiple-value-bind (res-subs err-subs) (possibly-parse-for stream "{" "}")
      (when err-subs (return-from parse-descriptor-block (values nil err-subs)))
      (multiple-value-bind (res-comps err-comps) (possibly-parse-for stream "[" "]")
	(when err-comps (return-from parse-descriptor-block (values nil err-comps)))
	(values (list des res-subs res-comps) nil)))))

(defun parse-multiple-blocks (stream)
  (let (results)
    (multiple-value-bind (res err) (parse-descriptor-block stream)
      ;;(break (format nil "in multiple ~a ; ~a " res err))
      (if err
	  (return-from parse-multiple-blocks (values nil err))
	  (push res results)))
    (loop for tok = (peek-next-token stream)
	  while (and tok (string= tok ";") (consume-token stream))
	  do (multiple-value-bind (res err) (parse-descriptor-block stream)
	       (if err
		   (return-from parse-multiple-blocks (values nil err))
		   (push res results)))
	  finally (when (and tok (string/= tok ";"))
		    (return-from parse-multiple-blocks (values nil (format nil "Expecting ‘;’, found ‘~a‘.<br/>" tok)))))
    (values (nreverse results) nil)))

(defun parse-vocabulary-tree (stream)
  (restart-case
      (progn
	(start-scanner stream)
	(parse-multiple-blocks stream))
    (stream-decoding-error () (values nil "Invalid stream. Maybe the encoding is not in UTF-8 format?"))))
