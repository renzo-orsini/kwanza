;;;; users.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun get-current-user-id ()
  (session-value 'user))

(defun get-current-user-level ()
  (session-value 'level))

(defun check-password (user pwd)
  (with-connection +connect+
    (let ((user-id (caar (query "select check_user($1, $2)" user pwd))))
      (if (eql user-id :null)
	  nil
	  user-id))))

(define-easy-handler (do-login :uri "/login") (user pwd)
  (let (user-id)
    (cond ((or (null user) (null pwd)
	       (string= user "") (string= pwd ""))
	   (redirect-to-front "You can enter only with valid username and password!"))
	  ((and (string= user "renzo.orsini@gmail.com")
		(string= pwd "adopodomani"))
	   (create-db)
	   (setf (session-value 'user (start-session)) 1
		 ;; 1 is the id of 'renzo.orsini@gmail.com'
		 (session-value 'level (start-session)) 1)
	   (redirect-to "operate-page"))
	  ((db-null (setf user-id (check-password user pwd)))
	   (redirect-to-front "Error: username or password invalid."))
	  (t (setf (session-value 'user (start-session)) user-id)
	     (setf (session-value 'level (start-session))
		   (caar (my-query "select level from users where id = $1" user-id)))
	     (redirect-to "operate-page")))))

(define-easy-handler (chpassw :uri "/chpassw") (pwd1 pwd2)
  (ensure-in-session)
  (when (string/= pwd1 pwd2)
    (redirect-to "do-users" (list "err" "Password not changed. You have typed two different passwords.")))
  (my-query "select simple_chg_passwd ($1, $2)" (get-current-user-id) pwd1)
  (redirect-to "do-users" (list "msg" "Password changed")))
  
(define-easy-handler (logout :uri "/logout") ()
  (remove-session *session*)
  (redirect-to-front ""))

(define-easy-handler (do-users :uri "/do-users") (err msg)
  (ensure-in-session)
  (let* ((user-id (session-value 'user))
	 (user-level (session-value 'level))
	 (tmpl-name (merge-pathnames +server-root+ "user-management.tmpl")))
    (when (> user-level 2)
      (redirect-to-front "Error. Only administrators can perform these operations.
                            This incident will be reported to the administrators."))
    (let ((all-users (my-query "select id, email, level, registered from users order by email")))
      (multiple-value-bind (des ids names)
	  (loop for (id email level registered) in all-users
		collect (format
			 nil
			 "~a (~a)~a"
			 email
			 (case level (1 "administrator")(2 "regular")(3 "collaborator")
			       (otherwise "???"))
			 (if registered "" " (invited, but still not registered)"))
		  into des
		collect id into ids
		collect email into names
		finally (return (values des ids names)))
        (with-output-to-string (stream)
	  (html-template:fill-and-print-template
	   tmpl-name
	   (list :administration (= 1 user-level)
		 :users (loop for d in des for id in ids
			      collect (list :description d :id id))
		 :error err
		 :administrator user-id
		 :result msg
		 :names (loop for id in ids for name in names
			      collect (list :id id :name name)))
	   :stream stream))))))

(define-easy-handler (operate-user :uri "/operate-user")
    (selus delete promote demote email email-admin invite invite-admin)
  (ensure-in-session)
  (if selus
      (let* (reply
	     (user-data (car (my-query "select level, registered from users where id = $1" selus)))
	     (user-level (first user-data))
	     (user-is-registered (second user-data)))
	(if (and (= user-level 1) user-is-registered)
	    (setf reply (list "err" "Only regular users can be operated on"))
	    (handler-case
		(progn
		  (cond (delete (my-query "delete from users where id = $1" selus))
			(promote (my-query "update users set level = 1 where id = $1" selus))
			(demote (my-query "update users set level = (level + 1) where id = $1" selus)
				(my-query "delete from bases where owner = $1" selus)
				(my-query "delete from vocabularies where owner = $1" selus))
			(invite (perform-invitation email))
			(invite-admin (perform-invitation email-admin :admin t)))
		  (setf reply (list "msg" "Operation successful")))
	  (error (c)
	    (setf reply (list "err" (database-error-message c))))))
	(redirect-to "do-users" reply))
      (redirect-to "do-users" (list "err" "You must select a user before performing the operation"))))

(defun perform-invitation (email &key admin)
  (let ((already-present (car (my-query "select email, registered from users where email = $1" email))))
    (if already-present
	(redirect-to "do-users" (list "err" (format nil "User ~a already ~:[present~;invited~]" email (second already-present))))
	(let* ((code (make-invitation-code))
	       (user-id (caar (my-query "select make_invited ($1, $2, $3)" email (if admin 1 2) code))))
	  (compose-and-send-invitation-mail email admin code)
	  (redirect-to "do-users" (list "msg" "Invitation sent."))))))

(defun make-invitation-code ()
  (concatenate 'string (loop for i below 47 collect (code-char (+ (char-int #\a) (random 25))))))

(defun compose-and-send-invitation-mail (email admin code)
  (let ((subject "Invitation to partecipate to the Project Kwanzai!")
	(body (format
	       nil
	       "This mail has been sent from the Kwanzai Project. ~%
You have been invited to partecipate to the project as ~:[regular user~;administrator~]. ~%
If you agree, please click on the below link:~%
http://193.205.136.56:9092/registration?code=~a~%
to register as user with a new password.~%
Thanks." admin code)))
    (if +deploy+
	(cl-smtp:send-email "193.205.136.35" "kwanzai" email subject body)
	(format t "***** ~%To: ~a~%From: kwanzai.unior.it~%Subject: ~A~%~A~%~%" email subject body))))    		      

(define-easy-handler (create-user :uri "/create-user") (email)
  (ensure-in-session)
  (let ((reply (list "msg" "Operation successful")))
    (handler-case
	(perform-invitation email)
      (error (c)
	(setf reply (list "err" (database-error-message c)))))
    (redirect-to "do-users" reply)))

(define-easy-handler (create-admin :uri "/create-admin") (email-admin)
  (ensure-in-session)
  (let ((reply (list "msg" "Operation successful")))
    (handler-case
	(perform-invitation email-admin :admin t)
      (error (c)
	(setf reply (list "err" (database-error-message c)))))
    (redirect-to "do-users" reply)))

(define-easy-handler (registration :uri "/registration") (code err msg)
  (let* ((user-data (car (my-query "select id, email, level from users where invitation_code = $1" code)))
	 (tmpl-name (merge-pathnames +server-root+ "user-registration.tmpl"))
	 (user-id (when user-data (first user-data)))
	 (user-addr (when user-data (second user-data)))
	 (user-level (when user-data (third user-data))))
    (remove-session *session*)
    (when (and (null err) (null msg) (null user-id))
      (setf err "The registration code is invalid. Maybe you have already registered with a password?"))
    (with-output-to-string (stream)
      (html-template:fill-and-print-template
       tmpl-name
       (list :administration (and user-level (= 1 user-level))
	     :error err
	     :user-id user-id
	     :result msg
	     :addr user-addr)
       :stream stream))))

(define-easy-handler (do-registrate :uri "/do-registrate") (user-id code pwd1 pwd2)
  (cond ((and (web-null pwd1) (web-null pwd2))
	 (redirect-to "registration" (list "msg" "You must type a password")))
	((string/= pwd1 pwd2)
	 (redirect-to "registration" (list "msg" "The two passwords are different!" "code" code)))
	(t (my-query "update users set registered = true, invitation_code = null where id = $1" user-id)
	   (my-query "select simple_chg_passwd ($1, $2)" user-id pwd1)
	   (setf (session-value 'user (start-session)) user-id
		 (session-value 'level (start-session))
		   (caar (my-query "select level from users where id = $1" user-id)))
	     (redirect-to "operate-page"))))
      


