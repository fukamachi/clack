(defpackage #:t-clack-util
  (:use #:cl
        #:rove)
  (:import-from #:clack.util
                #:find-handler))
(in-package #:t-clack-util)

(defpackage #:clack.handler.loaded-in-image
  (:use))

(deftest find-handler-returns-a-loaded-package-without-loading
  ;; A built image can run where no system definition can be read.
  (let ((asdf:*system-definition-search-functions*
          (list (lambda (name)
                  (error "Tried to load ~A" name)))))
    (ok (eq (find-handler :loaded-in-image)
            (find-package '#:clack.handler.loaded-in-image)))))
