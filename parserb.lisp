;;;; parserb.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

;; (defparameter parsb '( #\( #\) #\[ #\]))
(defparameter separatorsb '(#\Newline #\, #\( #\) #\[ #\]) "Characters forming a single character token")
(defparameter blocks-separators '(#\Newline #\,) "Separators of blocks")				  
(defparameter ignoredb '("," "
") "Characters to ignore in a line")
(defparameter spacesb '(#\Space #\Tab) "Characters considered spaces INSIDE A LINE")
(defparameter trimmedb '(#\Space #\Tab #\Newline) "Characters to remove when contiguous (not used)")
(defparameter end-of-name '(#\Space #\Tab #\Newline #\: #\; #\( #\) #\[ #\] #\, #\{ #\}))

(defvar last-tokenb nil "Current token to be consumed")

(defun parse-number (stream)
  "Stato iniziale stream: a '('. Stato finale stream: a primo carattere dopo ')'"
  (read-char stream)   ; skip "("
  (peek-char t stream nil nil) ; skip white chars, if any
  (let* ((num (parse-integer
	       (concatenate 'string (loop for c = (peek-char nil stream nil nil)
					  while (and c (digit-char-p c))
					  do (read-char stream)
					  collect c))
	       :junk-allowed t))
	 (is-num (numberp num))
	 (next-is-close (eql (peek-char t stream nil nil) #\))))
    (cond ((not is-num)
	   (fail-parser (format nil "Expecting a number, found '~a' instead." num) stream))
	  ((not next-is-close)
	   (fail-parser
	    (format nil "Expecting ')', found '~a' instead." (peek-char nil stream nil "nothing"))
	    stream))
	  (t (read-char stream) num))))  ; correct: skip the close parenthesis

(defun fail-parser (msg stream)
  (throw 'parse-error
   (with-output-to-string (s)
     (format s "Error while reading the input.<br/>    ~a<br/>" msg)
     (when (peek-char t stream nil nil)
       (format s "The error is immediately before the rest of the input:<br><pre>" )
       (loop for c = (read-char stream nil nil)
	     for i to 150
	     while c do
	       (if (eql c #\Newline)
		   (progn (write-char #\< s)
			  (write-char #\b s)
			  (write-char #\r s)
			  (write-char #\> s))
		   (write-char c s)))
       (format s "...~%</pre>")))))

(defun parse-block (stream &key for-search)
  "Stato iniziale stream: a '['. Stato finale stream: a primo carattere dopo ']'"
  ;;(break "inside parse block")
  (read-char stream) ; skip "["
  (loop with terminate = nil
	for c = (peek-char t stream nil nil)  ; skip white chars, if any
	until (or (null c) terminate)
	for s = (parse-descriptorb stream :for-search for-search)
	collect s into elements
	do (let ((c1 (peek-char t stream nil nil)))
	     ;;(break "c1 in parse block")
	     (cond ((null c1) (fail-parser "Looking for a descriptor separator, found end of input" stream))
		   ((eql c1 #\]) (read-char stream) (setf terminate t))
		   ((alpha-char-p c1))
		   (t (fail-parser
		       (format nil "Looking for a descriptor separator, found the character ‘~c~%’." c1)
		       stream)))
	     (setf c c1))
	finally (return elements)))

(defun expect-descriptor-nameb (stream &key for-search)
  "Stato iniziale stream: eventuale spazi e nome descrittore seguito da altro.
   Stato finale stream: primo carattere dopo nome di descrittore"
  (let* ((extra-chars (if for-search
			  '(#\* #\Space #\Tab #\- #\_ #\. #\/)
			  '(#\Space #\Tab #\- #\_ #\. #\/)))
	 (des (string-right-trim
	      '(#\Space)
	      (concatenate
	       'string
	       (loop for c = (peek-char nil stream nil nil)
		     while (and c (or (alpha-char-p c) (member c extra-chars)))
		     collect c
		     do (read-char stream nil nil))))))
    (or (verify-and-normalize-descriptor des)
	(fail-parser
	 (format nil "Syntax Error. Looking for a descriptor, found ‘~S’" des)
	 stream))))

(defun parse-descriptorb (stream &key for-search)
  "Parse a description block. The first character is an alphabetic character (not consumed).
   Returns a quadruple (description (number or nil) (components or nil) uncertain)
   Initial state of stream: start of descriptor. final state: whitespace, null or start of next descriptor"
  (let* ((des (expect-descriptor-nameb stream :for-search for-search))
	 (ch (peek-char t stream nil nil))
	 (num nil)
	 (comps nil)
	 (uncertain (when (eql ch #\?)
		      (read-char stream nil)
		      (setf ch (peek-char t stream nil nil))
		      t)))
    (when (eql ch #\()
      (setf num (parse-number stream))
      (setf ch (peek-char t stream nil nil)))
    (when (eql ch #\[)
      (setf comps (parse-block stream :for-search t)))
    ;;(break (format nil "At end of parse-descriptorb, returning (~a, ~a, ~a ~a)" des num comps uncertain))
    (list des num comps uncertain)))

(defun parse-descriptionb (stream)
  "Parse stream come singola descrizione e ritorna o un messaggio d'errore (una string)
   oppure la struttura che corrisponde alla descrizione.
   Stato iniziale stream: tutto da leggere. Stato finale stream: tutto letto o caratteri estranei"
  (let ((ch (peek-char t stream nil nil)))  ;; skip blanks, if any
    (cond ((null ch) (fail-parser "Looking for at least a descriptor, but none has been found" stream))
	  ((not (alpha-char-p ch))
	   (fail-parser (format nil "Looking for a descriptor, found ‘~c’." ch) stream))
	  (t (parse-descriptorb stream)))))

(defun parse-string (stream)
  "Parse a string. A string is enclosed in double quotes.
   Each double quote in string is preceded by a '\'.
   Called when the double quote is encountered (but not consumed)"
  (read-char stream) ; remove starting double quote
  (let ((result
	  (concatenate
	   'string
	   (loop for c = (peek-char nil stream nil)
		 while (and c (char/= c #\"))
		 when (char= c #\\)
		   do (read-char stream)
		   and do (setf c (peek-char nil stream nil))
		   and unless c
			 do (fail-parser "termination not allowed with ‘\’" stream)
		 end
		 end
		 collect c
		 do (read-char stream)))))
    (read-char stream nil nil) ;; skip the double quote
    result))

(defun parse-no-string (stream)
  "Parse characters until next white character.
   Called when the first non white character is encountered (but not consumed)"
  (let ((result
	  (concatenate
	   'string
	   (loop for c = (peek-char nil stream nil)
		 while (and c (not (member c end-of-name :test #'eql)))
		 collect c
		 do (read-char stream)))))
    ;;(read-char stream nil nil)
    result))

(defun expect-char (stream c &optional or-nil)
  "deve esserci il carattere c (dopo eventuali spazi) su stream; non lo consuma"
  (let ((x (peek-char t stream nil nil)))
    (cond ((null x) (unless or-nil
		      (fail-parser (format nil "Looking for ‘~c’, nothing has been found." c) stream)))
	  ((not (char= c x)) (fail-parser (format nil "Looking for ‘~c’, found ‘~c’." c x) stream)))))

(defun expect-name (stream)
  "Expect a name possibly preceded by white characters"
  (if (eql (peek-char t stream nil nil) #\") ; if first non white is ‘"’
      (parse-string stream)
      (parse-no-string stream)))

(defun parse-connection (stream)
  "parse '- doc1 doc2 ... docn )' "
  (read-char stream)   ;; skip the "-"
  (loop for name = (expect-name stream)
	for ch = (peek-char t stream nil nil)
	collect name into names
	until (or (not ch) (char= ch #\)))
	finally (if ch (return names) (fail-parser "Unexpected end of input" stream))))

(defun parse-inner-struct (stream)
  "parse ' (name : struct ...) ' "
  (read-char stream) ;; skip the '('
  (let ((struct (loop with terminate = nil
		      while (not terminate)
		      for n = (expect-name stream)
		      for ch = (peek-char t stream nil nil)
		      while (and ch (eql ch #\:))
		      for s = (parse-struct stream)
		      collect (list n s) into elements
		      do (let ((c1 (peek-char t stream nil nil)))
			   (cond ((null c1) (fail-parser "Looking for a separator, found end of input" stream))
				 ((eql c1 #\)) (read-char stream) (setf terminate t))
				 ((or (alpha-char-p c1) (eql c1 #\")))
				 (t (fail-parser
				     (format nil "Looking for a separator, found the character '~c'~%." c1)
				     stream))))
		      finally (return (list terminate elements)))))
    (if (not (car struct))
	(let ((ch (peek-char nil stream nil nil)))
	  (if ch
	      (fail-parser (format nil "Expecting ':', found '~c'" ch) stream)
	      (fail-parser "unexpected end of input" stream)))
	(second struct))))

(defun parse-struct (stream)
  "parse ': ( name : struct ...)' or ': name' "
  (read-char stream)  ;; skip the ":"
  (let ((ch (peek-char t stream nil nil)))
    (unless ch (fail-parser "unexpect end of input" stream))
    (let* ((is-complex (eql ch #\())
	   (s (if is-complex
		  (parse-inner-struct stream)
		 (expect-name stream))))
      (let ((ch (peek-char nil stream nil nil)))
	(unless ch (fail-parser "unexpected end of input" stream))
	s))))

(defun parse-ext-b (stream)
  "Input format: (input-specification) (input-specification) ..."
  (expect-char stream #\()        ; expect a "("
  (read-char stream)              ; remove it
  (let ((ch (peek-char t stream nil nil)))    ; ch is next non whitespace (newline etc.) characters
    (unless ch (fail-parser "Unexpected end of input" stream))
    (let* ((name (expect-name stream))
	   (ch (peek-char t stream nil nil)))
      (unless ch  (fail-parser "Unexpected end of input" stream))
      (let ((p (case ch
		 (#\: (list 's name (parse-struct stream)))
		 (#\- (list 'c name (parse-connection stream)))
		 (otherwise (list 'd name (parse-descriptionb stream))))))
	(expect-char stream #\))
	(read-char stream)
	p))))

(defun parse-file-ext-b (stream)
  (catch      ;; if parse error returns immediately the string
      'parse-error
    (loop do (expect-char stream #\( t)
	  while (peek-char nil stream nil nil)
	  collect (parse-ext-b stream))))


;; parsing for search operators

(defun parse-descriptors (string)
  "Parsing of the simple search input field. Returns a list of descriptors.
   Simply split the descriptors separated by comma"
  (loop with s = 0
	for end = (position #\, string :start s)
	collect (verify-and-normalize-descriptor (string-trim '(#\Space #\Tab #\Newline) (subseq string s end)))
	while end
	do (setf s (1+ end))))

(defun parse-search-input (search-input)
  (catch 'parse-error
    (with-input-from-string (stream search-input)
      (let ((ch (peek-char t stream nil nil)))
	(cond ((eql ch #\[) (parse-block stream :for-search t))
	      (t (parse-descriptorb stream :for-search t)))))))


;;;  Old parser

(defun parse-base-tree-b (stream)
  "Formato input (stringa descrittore1) (string descrittore2) ..."
  (expect-char stream #\()
  (read-char stream)
  (expect-char stream #\")
  (let* ((s (parse-string stream))
	 (b (parse-descriptionb stream)))
    (expect-char stream #\))
    (read-char stream)
    (list s b)))

(defun parse-file-b (stream)
  (restart-case
      (catch      ;; if parse error returns immediately the string
	  'parse-error
	(loop do (expect-char stream #\( t)
	      while (peek-char nil stream nil nil)
	      collect (parse-base-tree-b stream)))
    (stream-decoding-error () (values nil "Invalid stream. Maybe the encoding is not in UTF-8 format?"))))

(defun parse-object (stream)
  "Parse a single object (without the name).
   Format: string string (string object1) (string object2) ..."
  (expect-char stream #\")
  (let* ((description (parse-string stream))    ;; parse the description
	 (code (progn (expect-char stream #\")  ;; parse the code
		      (parse-string stream)))
	 (subs nil)
	 (ch (peek-char t stream nil nil)))    ;; peek new char and assign to ch
    (loop while (eql ch #\()                   ;; while new char is '(' we have a subobject
	  do (push (parse-object-tree-b stream) subs)
	  do (setf ch (peek-char t stream nil nil)))  ;; prepare for next iteraction by peeking next char
    (list description code subs)))             ;; returns the object with all its subobjects

(defun parse-object-tree-b (stream)
  "Formato input: (stringa object1) (string object2) ...
   con object = stringa stringa (stringa subobject1) (stringa subobject2) ..."
  (expect-char stream #\()          ;; starts with an open parenthesis
  (read-char stream)                ;; consume it
  (expect-char stream #\")          ;; expect a string
  (let* ((s (parse-string stream))  ;; parse it: it is the name of the object
	 (b (parse-object stream))) ;; parse the object definition (description, code, subobjects)
    (expect-char stream #\))        ;; check and consume the closing parenthesis
    (read-char stream)
    (cons s b)))                    ;; returns the object found as list

(defun parse-file-o (stream)
  (restart-case
      (catch      ;; if parse error returns immediately the string
	  'parse-error
	(loop do (expect-char stream #\( t)        ;; expexct an open parenthesis
	      while (peek-char nil stream nil nil) ;; if there are other characters
	      collect (parse-object-tree-b stream)))  ;; continue parsing and collecting objects
    (stream-decoding-error () (values nil "Invalid stream. Maybe the encoding is not in UTF-8 format?"))))

(defun parse-object-identifiers (field)
  "parse a string as a list of object identifiers"
   (loop with s = 0
	 for end = (position #\return field :start s)
	 collect (string-trim '(#\Space #\Tab #\Return #\Linefeed #\Newline) (subseq field s end))
	 while end
	 do (setf s (1+ end))))


;; (defun parse-descriptionb (stream)
;;   "Parse stream come singola descrizione e ritorna o un messaggio d'errore (una string)
;;    oppure la struttura che corrisponde alla descrizione.
;;    Stato iniziale stream: tutto da leggere. Stato finale stream: tutto letto o caratteri estranei"
;;   (let ((ch (peek-char t stream nil nil)))  ;; skip blanks, if any
;;     (cond ((null ch) (fail-parser "Aspettavo almeno un descrittore, non ho trovato nulla" stream))
;; 	  ((not (alpha-char-p ch))
;; 	   (fail-parser (format nil "Aspettavo un descrittore, ho trovato ~c." ch) stream))
;; 	  (t (let* ((top (parse-descriptorb stream))
;; 		    (after (peek-char t stream nil nil)))
;; 	       ;;(break "E1")
;; 	       (or (when after
;; 		     (fail-parser
;; 		      (format nil "Dopo '~s', ci sono caratteri finali non riconosciuti: ~%" top)
;; 		      stream))
;; 		   top))))))

