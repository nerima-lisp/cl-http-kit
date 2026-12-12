(in-package #:http-kit/test)

#-sbcl
(deftest static-file-handler-unsupported
  (signals http-unsupported-feature
    (make-static-file-handler #p"./")))
