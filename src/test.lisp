(in-package :cl-user)
(defpackage clack.test
  (:use :cl)
  (:import-from :clack
                :clackup
                :stop)
  (:import-from :dexador
                :*use-connection-pool*)
  (:import-from :rove
                :testing)
  (:import-from :usocket
                :socket-listen
                :socket-close
                :address-in-use-error
                :socket-error)
  (:export :*clack-test-handler*
           :*clack-test-port*
           :*clack-test-access-port*
           :*clackup-additional-args*
           :*enable-debug*
           :*use-https*
           :*random-port*
           :localhost
           :testing-app))
(in-package :clack.test)

(defvar *clack-test-handler* :hunchentoot
  "Backend Handler to run tests on. String or Symbol are allowed.")

(defvar *clack-test-port* 4242
  "HTTP port number of Handler.")

(defvar *clackup-additional-args* '()
  "Additional arguments for clackup.")

(defvar *clack-test-access-port* *clack-test-port*
  "Port of localhost to request.
Use if you want to set another port. The default is `*clack-test-port*`.")

(defvar *enable-debug* t)
(defvar *use-https* nil)

(defvar *random-port* t)

(defun port-available-p (port)
  (let (socket)
    (unwind-protect
         (handler-case (progn
                         (setq socket (usocket:socket-listen "127.0.0.1" port :reuse-address t))
                         t)
           (usocket:address-in-use-error () nil)
           #+(and sbcl win32)
           (sb-bsd-sockets:socket-error () nil)
           (usocket:socket-error (e)
             (warn "USOCKET:SOCKET-ERROR: ~A" e)
             nil))
      (when socket
        (usocket:socket-close socket)
        t))))

(defun server-running-p (port)
  (handler-case (let ((socket (usocket:socket-connect "127.0.0.1" port)))
                  (usocket:socket-close socket)
                  t)
    #+sbcl (sb-bsd-sockets:interrupted-error () nil)
    (usocket:socket-error () nil)
    (usocket:connection-refused-error () nil)
    (usocket:connection-reset-error () nil)))

(defun random-port ()
  "Return a port number not in use from 50000 to 60000."
  (loop for port from (+ 50000 (random 1000)) upto 60000
        if (port-available-p port)
          return port))

(defun localhost (&optional (path "/") (port *clack-test-access-port*))
  (check-type path string)
  (setf path
        (cond
          ((= 0 (length path)) "/")
          ((not (char= (aref path 0) #\/))
           (concatenate 'string "/" path))
          (t path)))
  (format nil "http~@[~*s~]://127.0.0.1:~D~A"
          *use-https*
          port path))

(defun wait-for-threads-to-settle ()
  "Wait until no new thread appears for a short while. A server opens its port
before it creates all of its threads, so a thread set read right after the port
opens can miss some of them."
  #+thread-support
  (let ((seen (bt2:all-threads)))
    (loop repeat 20
          do (sleep 0.1)
             (let ((now (bt2:all-threads)))
               (when (and (subsetp now seen) (subsetp seen now))
                 (return))
               (setf seen now)))))

(defun terminate-threads-started-since (threads &optional server-thread)
  "Destroy every live thread that is not in THREADS. Return true when none is left.
End SERVER-THREAD first and wait for it: it waits for the threads that it
started, and it fails when they die under it."
  #+thread-support
  (when (and server-thread (bt2:threadp server-thread))
    (loop repeat 20
          while (bt2:thread-alive-p server-thread)
          do (ignore-errors (bt2:destroy-thread server-thread))
             (sleep 0.1)))
  #+thread-support
  (loop repeat 20
        do (let ((new (remove-if-not
                       (lambda (thread)
                         (and (not (find thread threads))
                              (bt2:thread-alive-p thread)
                              (not (eq thread (bt2:current-thread)))))
                       (bt2:all-threads))))
             (when (null new)
               (return t))
             (dolist (thread new)
               (ignore-errors (bt2:destroy-thread thread)))
             (sleep 0.1))
        finally (return nil))
  #-thread-support t)

(defun %testing-app (app client)
  (let* ((*clack-test-port* (if *random-port*
                                (random-port)
                                *clack-test-port*))
         (*clack-test-access-port* (if *random-port*
                                       *clack-test-port*
                                       *clack-test-access-port*))
         (threads #+thread-support (bt2:all-threads)
                  #-thread-support '()))
    (loop repeat 5
          until (port-available-p *clack-test-port*)
          do (sleep 0.1)
          finally
             (unless (port-available-p *clack-test-port*)
               (error "Port ~D is already in use." *clack-test-port*)))
    (let ((acceptor (apply #'clackup app
                           :server *clack-test-handler*
                           :port *clack-test-port*
                           :debug *enable-debug*
                           :use-thread t
                           :silent t
                           *clackup-additional-args*))
          (dex:*use-connection-pool* nil))
      (loop until (server-running-p *clack-test-port*)
            do (sleep 0.1))
      ;; `server-running-p' only shows that the port is open. A server can
      ;; open its port before it creates its listener thread (Hunchentoot
      ;; does). A nested `testing-app' in the body reads its thread list at
      ;; its start; if the listener of this server is not in that list yet,
      ;; the inner cleanup destroys it, and this server's cleanup fails with
      ;; JOIN-THREAD-ERROR. Wait until no new thread appears.
      (wait-for-threads-to-settle)

      (multiple-value-prog1
          (unwind-protect (funcall client)
            ;; Stopping may fail or not finish. End the threads of this server
            ;; either way, so that none is left to leak.
            (ignore-errors (stop acceptor))
            (terminate-threads-started-since
             threads (clack.handler::handler-acceptor acceptor)))

        (loop repeat 100
              while (server-running-p *clack-test-port*)
              do (sleep 0.1))))))

(defmacro testing-app (desc app &body body)
  `(%testing-app ,app (lambda () (testing ,desc ,@body))))
