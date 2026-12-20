(in-package :cl-user)
(defpackage clack.util
  (:use :cl)
  (:import-from :lack.util
                :find-package-or-load)
  (:export :find-handler))
(in-package :clack.util)

(defun find-handler (server)
  (let* ((name (symbol-name server))
         (package-name (concatenate 'string #.(string '#:clack/handler/) name))
         (old-package-name (concatenate 'string #.(string '#:clack.handler.) name)))
    ;; Look for loaded packages first: loading needs the sources or Quicklisp,
    ;; which a built image may run without.
    (or (find-package package-name)
        (find-package old-package-name)
        (find-package-or-load package-name)
        (find-package-or-load old-package-name t)
        (error "~S is unknown handler." server))))
