(defsystem "t-clack-util"
  :depends-on ("clack"
               "rove")
  :components ((:file "t/util"))
  :perform (test-op (op c) (symbol-call '#:rove '#:run c)))
