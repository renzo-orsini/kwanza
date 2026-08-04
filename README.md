# kwanza
Seamless representation and query of images and texts

How to create a Kwanza! installation on a linux machine.

Needed:
1. A Postgres Installation. It can be on the same server than the Kwanza web server.
2. A Common Lisp implementation. The development has been made on the SBCL Common Lisp, so the instructions are for this implementation.

Steps:
1. Create a new Postgres database called "mcimages", belonging to a user with a given name and password.
2. In the file config.lisp, insert the name and password of the database user and the name of the machine which will hold the server.
3. Create an executable file "hunchentoot.start" with the following content:
   #!/bin/bash
   nohup sbcl --dynamic-space-size 1024 --control-stack-size 16 --end-runtime-options --load initsb.lisp & 
4. Start the system with ./hunchentoot.start
5. Connect to the system by opening a browser over the server machine and port 9092
6. The first time you must create the initial database logging with user "renzo.orsini#gmail.com" and password "adopodomani". This is a once operation.
7. Close the browser, the system is ready. You must create user and passwords from the database side with the function make_password (email, password, level), with level = 1 (administrator) or 2 (normal user).
8. From this point on, you can access the system by giving the email and password of one user.
