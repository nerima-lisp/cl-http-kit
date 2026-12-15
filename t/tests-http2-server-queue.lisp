(in-package #:http-kit/test)

#+sbcl
(deftest http2-server-body-queue-wakes-waiting-reader
  (let* ((waiting (sb-thread:make-semaphore))
         (queue (http-kit/http2::%make-h2-server-body-queue
                 (lambda (amount) (declare (ignore amount)))
                 (lambda (condition lock)
                   (sb-thread:signal-semaphore waiting)
                   (sb-thread:condition-wait condition lock))))
         (reader (sb-thread:make-thread
                  (lambda () (http-kit/http2::%h2-server-body-queue-read queue)))))
    (sb-thread:wait-on-semaphore waiting)
    (http-kit/http2::%h2-server-body-queue-push queue (ascii "ready"))
    (ensure-equal "ready" (octets-as-string (sb-thread:join-thread reader)))))

#+sbcl
(deftest http2-server-body-queue-enforces-capacity-and-end
  (let ((queue (http-kit/http2::%make-h2-server-body-queue (lambda (amount) (declare (ignore amount))))))
    (signals http-protocol-error
      (http-kit/http2::%h2-server-body-queue-push queue (make-array 65536 :element-type (quote (unsigned-byte 8)))))
    (http-kit/http2::%h2-server-body-queue-end queue)
    (signals http-protocol-error
      (http-kit/http2::%h2-server-body-queue-push queue (octets 1)))))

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
