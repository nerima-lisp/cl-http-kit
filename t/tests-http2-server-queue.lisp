(in-package #:http-kit/test)

#+sbcl
(deftest http2-server-body-queue-returns-chunks-in-order-and-credits-on-read
  (let* ((credits '())
         (queue (http-kit/http2::%make-h2-server-body-queue
                 (lambda (amount) (push amount credits)))))
    (http-kit/http2::%h2-server-body-queue-push queue (ascii "abc"))
    (http-kit/http2::%h2-server-body-queue-push queue (ascii "de"))
    (http-kit/http2::%h2-server-body-queue-end queue)
    (ensure-equal nil credits)
    (ensure-equal "abc" (octets-as-string
                          (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal "de" (octets-as-string
                         (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal :end (http-kit/http2::%h2-server-body-queue-read queue))
    (ensure-equal '(3 2) (nreverse credits))))
