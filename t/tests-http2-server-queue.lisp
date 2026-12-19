(in-package #:http-kit/test)

#+sbcl
(deftest http2-server-body-queue-preserves-failure-on-close
  (let ((queue (http-kit/http2::%make-h2-server-body-queue (lambda (amount) (declare (ignore amount))))))
    (http-kit/http2::%h2-server-body-queue-end queue (make-condition (quote simple-error) :format-control "closed"))
    (http-kit/http2::%h2-server-body-queue-end queue)
    (signals simple-error (http-kit/http2::%h2-server-body-queue-read queue))))

#+sbcl
(deftest http2-stream-io-default-not-cancelled
  (ensure-false (http-kit/http2:http2-stream-cancelled-p (http-kit/http2::make-http2-stream-io))))

#+sbcl
(deftest http2-server-body-queue-accepts-exact-capacity
  (let* ((queue (http-kit/http2::%make-h2-server-body-queue (lambda (amount) (declare (ignore amount)))))
         (chunk (make-array 65535 :element-type (quote (unsigned-byte 8)) :initial-element 65)))
    (http-kit/http2::%h2-server-body-queue-push queue chunk)
    (ensure-equal 65535 (http-kit/http2::%h2-server-body-queue-buffered queue))
    (ensure-true (eq chunk (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal 0 (http-kit/http2::%h2-server-body-queue-buffered queue))))

#+sbcl
(deftest http2-server-body-queue-preserves-state-after-cumulative-overflow
  (let* ((credits nil)
         (queue (http-kit/http2::%make-h2-server-body-queue (lambda (amount) (push amount credits))))
         (first (make-array 40000 :element-type (quote (unsigned-byte 8)) :initial-element 65))
         (second (make-array 30000 :element-type (quote (unsigned-byte 8)) :initial-element 66)))
    (http-kit/http2::%h2-server-body-queue-push queue first)
    (signals http-protocol-error (http-kit/http2::%h2-server-body-queue-push queue second))
    (ensure-equal 40000 (http-kit/http2::%h2-server-body-queue-buffered queue))
    (ensure-true (eq first (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal 0 (http-kit/http2::%h2-server-body-queue-buffered queue))
    (http-kit/http2::%h2-server-body-queue-push queue second)
    (ensure-equal 30000 (http-kit/http2::%h2-server-body-queue-buffered queue))
    (http-kit/http2::%h2-server-body-queue-end queue)
    (ensure-true (eq second (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal 0 (http-kit/http2::%h2-server-body-queue-buffered queue))
    (ensure-equal (list 40000 30000) (nreverse credits))))

#+sbcl
(deftest http2-server-body-queue-reuses-drained-tail
  (let* ((queue (http-kit/http2::%make-h2-server-body-queue (lambda (amount) (declare (ignore amount)))))
         (first (ascii "a")) (second (ascii "b")))
    (http-kit/http2::%h2-server-body-queue-push queue first)
    (ensure-true (eq first (http-kit/http2::%h2-server-body-queue-read queue)))
    (http-kit/http2::%h2-server-body-queue-push queue second)
    (http-kit/http2::%h2-server-body-queue-end queue)
    (ensure-true (eq second (http-kit/http2::%h2-server-body-queue-read queue)))
    (ensure-equal :end (http-kit/http2::%h2-server-body-queue-read queue))))

#+sbcl
(deftest http2-server-body-queue-end-wakes-waiting-reader
  (let* ((waiting (sb-thread:make-semaphore))
         (queue (http-kit/http2::%make-h2-server-body-queue
                 (lambda (amount) (declare (ignore amount)))
                 (lambda (condition lock)
                   (sb-thread:signal-semaphore waiting)
                   (sb-thread:condition-wait condition lock))))
         (reader (sb-thread:make-thread (lambda () (http-kit/http2::%h2-server-body-queue-read queue))))
         (result nil))
    (unwind-protect
         (progn
           (sb-thread:wait-on-semaphore waiting)
           (http-kit/http2::%h2-server-body-queue-end queue)
           (setf result (sb-thread:join-thread reader :timeout 2 :default :timed-out)))
      (when (sb-thread:thread-alive-p reader)
        (sb-thread:with-mutex ((http-kit/http2::%h2-server-body-queue-lock queue))
          (sb-thread:condition-broadcast (http-kit/http2::%h2-server-body-queue-ready queue)))
        (sb-thread:join-thread reader)))
    (ensure-equal :end result)))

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

#+sbcl
(deftest http2-stream-handler-enforces-per-stream-body-limit
  (let* ((chunks (list (ascii "abc") (ascii "de") :end))
         (io (http-kit/http2::make-http2-stream-io :reader (lambda () (pop chunks)))))
    (signals http-protocol-error (http-kit/http2:read-http2-stream-chunk io :max-body-bytes -1))
    (signals http-protocol-error (http-kit/http2:read-http2-stream-chunk io :max-body-bytes :invalid))
    (ensure-equal "abc" (octets-as-string (http-kit/http2:read-http2-stream-chunk io :max-body-bytes 4)))
    (signals http-size-limit-exceeded (http-kit/http2:read-http2-stream-chunk io :max-body-bytes 4))
    (ensure-equal :end (http-kit/http2:read-http2-stream-chunk io :max-body-bytes 4))))

#+sbcl
(deftest http2-stream-io-dispatches-operations
  (let* ((events nil) (chunks (list (ascii "x") :end))
         (io (http-kit/http2::make-http2-stream-io
              :reader (lambda () (pop chunks))
              :headers (lambda (status headers end-stream-p) (push (list status headers end-stream-p) events))
              :data (lambda (data) (push data events))
              :end (lambda (trailers) (push trailers events)))))
    (ensure-equal "x" (octets-as-string (http-kit/http2:read-http2-stream-chunk io)))
    (ensure-equal :end (http-kit/http2:read-http2-stream-chunk io))
    (http-kit/http2:write-http2-stream-headers io)
    (http-kit/http2:write-http2-stream-data io :data)
    (http-kit/http2:end-http2-stream io :trailers :trailers)
    (ensure-equal (list :trailers :data (list 200 nil nil)) events)))

