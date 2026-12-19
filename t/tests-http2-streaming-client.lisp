(in-package #:http-kit/test)

#+sbcl
(progn
(deftest http2-client-stream-receives-before-half-close
  (let* ((client (make-instance 'streaming-tls-pipe))
         (server (make-instance 'streaming-tls-pipe))
         (connection nil)
         (stream nil))
    (setf (streaming-tls-peer client) server
          (streaming-tls-peer server) client)
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         server
         (lambda (request io)
           (declare (ignore request))
           (let ((chunk (http-kit/http2:read-http2-stream-chunk io)))
             (http-kit/http2:write-http2-stream-headers io :status 200)
             (http-kit/http2:write-http2-stream-data io chunk)
             (http-kit/http2:read-http2-stream-chunk io)
             (http-kit/http2:end-http2-stream io))))
      (unwind-protect
           (sb-ext:with-timeout 10
             (setf connection (http-kit/http2:make-http2-connection :stream client))
             (setf stream (http-kit/http2:open-http2-client-stream
                           connection (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/"))))
             (http-kit/http2:write-http2-client-stream-data stream (ascii "a"))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (ensure-true (equalp (ascii "a") (http-kit/http2:read-http2-client-stream-chunk stream)))
             (http-kit/http2:end-http2-client-stream stream)
             (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk stream)))
        (when connection (ignore-errors (http-kit/http2:close-http2-connection connection)))
        (fed-session-close-input client)
        (fed-session-close-input server)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))

(deftest http2-client-stream-no-error-reset-after-trailers
  (let* ((stream (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream stream))
         (request (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))
         (first nil) (second nil))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed stream
             (concatenate-octets (h2-frame 4 0 0 (octets))
               (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))
               (h2-frame 0 0 1 (ascii "a"))
               (h2-frame 1 5 1 (h2-header-block (cons "grpc-status" "0")))
               (h2-frame 3 0 1 (octets 0 0 0 0))
               (h2-frame 1 5 3 (h2-header-block (cons ":status" "204")))))
           (setf first (http-kit/http2:open-http2-client-stream connection request)
                 second (http-kit/http2:open-http2-client-stream connection request))
           (ensure-equal 204 (http-kit/http2:read-http2-client-stream-headers second))
           (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers first))
           (ensure-true (equalp (ascii "a") (http-kit/http2:read-http2-client-stream-chunk first)))
           (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk first))
           (let ((trailers (http-kit/http2:read-http2-client-stream-trailers first)))
             (ensure-equal "grpc-status" (http-header-name (first trailers)))
             (ensure-equal "0" (http-header-content (first trailers)))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input stream))))

(deftest http2-client-stream-independent-streams
  (let* ((client (make-instance 'streaming-tls-pipe)) (server (make-instance 'streaming-tls-pipe))
         (connection nil))
    (setf (streaming-tls-peer client) server (streaming-tls-peer server) client)
    (multiple-value-bind (thread outcome)
        (start-streaming-session server
          (lambda (request io)
            (if (string= "/slow" (http-request-target request))
                (http-kit/http2:read-http2-stream-chunk io)
                (http-kit/http2:write-http2-stream-headers io :status 200))
            (unless (string= "/slow" (http-request-target request))
              (http-kit/http2:write-http2-stream-data io (ascii "fast"))
              (http-kit/http2:end-http2-stream io))))
      (unwind-protect
           (sb-ext:with-timeout 10
             (setf connection (http-kit/http2:make-http2-connection :stream client))
             (let* ((slow (http-kit/http2:open-http2-client-stream connection
                            (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/slow"))))
                    (fast (http-kit/http2:open-http2-client-stream connection
                            (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/fast")))))
               (http-kit/http2:end-http2-client-stream fast)
               (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers fast))
               (ensure-true (equalp (ascii "fast") (http-kit/http2:read-http2-client-stream-chunk fast)))
               (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk fast))
               (http-kit/http2:end-http2-client-stream slow)))
        (when connection (ignore-errors (http-kit/http2:close-http2-connection connection)))
        (fed-session-close-input client) (fed-session-close-input server)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-client-stream-default-response-limit-is-unbounded
  (let* ((client (make-instance 'streaming-tls-pipe)) (server (make-instance 'streaming-tls-pipe))
         (connection nil) (received 0) (watcher nil))
    (setf (streaming-tls-peer client) server (streaming-tls-peer server) client)
    (multiple-value-bind (thread outcome)
        (start-streaming-session server
          (lambda (request io)
            (declare (ignore request))
            (http-kit/http2:write-http2-stream-headers io)
            (let ((chunk (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 65)))
              (dotimes (index 1088) (http-kit/http2:write-http2-stream-data io chunk)))
            (http-kit/http2:end-http2-stream io)))
      (setf watcher (sb-thread:make-thread (lambda () (sb-thread:join-thread thread) (fed-session-close-input client))))
      (unwind-protect
           (progn
             (setf connection (http-kit/http2:make-http2-connection :stream client))
             (let ((response (http-kit/http2:open-http2-client-stream connection
                               (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
               (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers response))
               (loop for chunk = (http-kit/http2:read-http2-client-stream-chunk response)
                     until (eq chunk :end) do (incf received (length chunk)))
               (ensure-equal (* 17 1024 1024) received)))
        (when connection (ignore-errors (http-kit/http2:close-http2-connection connection)))
        (fed-session-close-input client) (fed-session-close-input server)
        (sb-thread:join-thread watcher :timeout 5 :default nil)
        (unless (= received (* 17 1024 1024))
          (format *error-output* "Client stream received ~D bytes; server outcome ~A~%" received (second outcome))))
      (ensure-equal :eof (second outcome)))))


(deftest http2-client-stream-cancel-signals-peer
  (let* ((client (make-instance 'streaming-tls-pipe)) (server (make-instance 'streaming-tls-pipe))
         (connection nil) (entered (sb-thread:make-semaphore)) (finished (sb-thread:make-semaphore))
         (reset nil))
    (setf (streaming-tls-peer client) server (streaming-tls-peer server) client)
    (multiple-value-bind (thread outcome)
        (start-streaming-session server
          (lambda (request io)
            (declare (ignore request))
            (sb-thread:signal-semaphore entered)
            (handler-case (http-kit/http2:read-http2-stream-chunk io)
              (http-protocol-error (condition) (setf reset condition)))
            (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (sb-ext:with-timeout 10
             (setf connection (http-kit/http2:make-http2-connection :stream client))
             (let ((stream (http-kit/http2:open-http2-client-stream connection
                             (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
               (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
               (http-kit/http2:cancel-http2-client-stream stream)
               (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
               (ensure-equal 8 (http-kit:http-protocol-error-http2-error-code reset))
               (signals http-connection-error (http-kit/http2:read-http2-client-stream-chunk stream))))
        (when connection (ignore-errors (http-kit/http2:close-http2-connection connection)))
        (fed-session-close-input client) (fed-session-close-input server)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-client-stream-explicit-response-limit
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire)))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed wire (concatenate-octets (h2-frame 4 0 0 (octets))
             (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))
             (h2-frame 0 0 1 (ascii "four"))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/"))
                           :max-body-bytes 3)))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (signals http-size-limit-exceeded (http-kit/http2:read-http2-client-stream-chunk stream))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))


(deftest http2-client-stream-half-close-with-trailers
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire)))
    (unwind-protect
         (sb-ext:with-timeout 10
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
             (http-kit/http2:write-http2-client-stream-data stream (ascii "x"))
             (http-kit/http2:end-http2-client-stream stream :trailers (list (cons "x-end" "yes")))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream (octets)))
             (let* ((frames (server-output-frames (subseq (fed-session-output-snapshot wire) (length (h2-preface)))))
                    (trailer (car (last frames))))
               (ensure-equal 1 (http-kit/http2::%h2-frame-type trailer))
               (ensure-equal 1 (logand 1 (http-kit/http2::%h2-frame-flags trailer)))
               (ensure-equal (list (cons "x-end" "yes"))
                 (http-kit/http2::%h2-decode-header-block
                   (http-kit/http2::%h2-frame-payload trailer) (http-kit/http2::%h2-make-hpack-context))))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))


(deftest http2-client-stream-validates-options-and-closed-writes
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire))
         (request (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/"))))
    (unwind-protect
         (sb-ext:with-timeout 10
           (signals http-protocol-error (http-kit/http2:open-http2-client-stream nil request))
           (signals http-protocol-error (http-kit/http2:open-http2-client-stream connection request :max-body-bytes -1))
           (let ((stream (http-kit/http2:open-http2-client-stream connection request)))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream nil))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream (make-array '(1 1))))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream "bad"))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream (vector 256)))
             (signals http-protocol-error (http-kit/http2:cancel-http2-client-stream stream :error-code -1))
             (http-kit/http2:end-http2-client-stream stream)
             (signals http-protocol-error (http-kit/http2:end-http2-client-stream stream))
             (signals http-protocol-error (http-kit/http2:write-http2-client-stream-data stream (ascii "bad")))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))


(deftest http2-client-stream-trailers-before-chunk-reads
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire)))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed wire (concatenate-octets (h2-frame 4 0 0 (octets))
             (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))
             (h2-frame 0 0 1 (ascii "a")) (h2-frame 0 0 1 (ascii "b"))
             (h2-frame 1 5 1 (h2-header-block (cons "x-end" "yes")))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
             (ensure-equal "yes" (http-header-content (first (http-kit/http2:read-http2-client-stream-trailers stream))))
             (ensure-true (equalp (ascii "a") (http-kit/http2:read-http2-client-stream-chunk stream)))
             (ensure-true (equalp (ascii "b") (http-kit/http2:read-http2-client-stream-chunk stream)))
             (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk stream))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))

(deftest http2-client-stream-write-waits-for-window
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire))
         (done (sb-thread:make-semaphore)) (failure nil) (writer nil))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed wire (concatenate-octets (h2-frame 4 0 0 (octets 0 4 0 0 0 0))
             (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (setf writer (sb-thread:make-thread
               (lambda () (handler-case (http-kit/http2:write-http2-client-stream-data stream (ascii "x"))
                            (error (condition) (setf failure condition)))
                          (sb-thread:signal-semaphore done))))
             (fed-session-feed wire (h2-frame 8 0 1 (octets 0 0 0 1)))
             (ensure-true (sb-thread:wait-on-semaphore done))
             (ensure-false failure)
             (http-kit/http2:end-http2-client-stream stream)))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire)
      (when writer (sb-thread:join-thread writer :timeout 5 :default nil)))))

(deftest http2-client-stream-rejects-retired-and-closed-writes
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire))
         (request (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/"))))
    (unwind-protect
         (sb-ext:with-timeout 10
           (let* ((stream (http-kit/http2:open-http2-client-stream connection request))
                  (entry (http-kit/http2::http2-client-stream-entry stream)))
             (http-kit/http2::%h2-with-scheduler-lock (connection)
               (http-kit/http2::%h2-scheduler-remove-entry connection entry))
             (http-kit/http2::%http2-client-stream-wait-for-window stream)
             (signals http-connection-error (http-kit/http2:write-http2-client-stream-data stream (ascii "x"))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection request)))
             (http-kit/http2:cancel-http2-client-stream stream)
             (signals http-connection-error (http-kit/http2:write-http2-client-stream-data stream (ascii "x")))
             (signals http-connection-error (http-kit/http2:end-http2-client-stream stream)))
           (let ((stream (http-kit/http2:open-http2-client-stream connection request)))
             (http-kit/http2:close-http2-connection connection)
             (signals http-connection-error (http-kit/http2:read-http2-client-stream-headers stream))
             (signals http-connection-error (http-kit/http2:write-http2-client-stream-data stream (ascii "x")))
             (signals http-connection-error (http-kit/http2:end-http2-client-stream stream))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))


(deftest http2-client-stream-no-error-reset-unblocks-writer-after-response
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire))
         (done (sb-thread:make-semaphore)) (failure nil) (writer nil))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed wire (concatenate-octets (h2-frame 4 0 0 (octets 0 4 0 0 0 0))
             (h2-frame 1 5 1 (h2-header-block (cons ":status" "200")))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (setf writer (sb-thread:make-thread
               (lambda () (handler-case (http-kit/http2:write-http2-client-stream-data stream (ascii "x"))
                            (error (condition) (setf failure condition)))
                          (sb-thread:signal-semaphore done))))
             (fed-session-feed wire (h2-frame 3 0 1 (octets 0 0 0 0)))
             (ensure-true (sb-thread:wait-on-semaphore done))
             (ensure-true (typep failure 'http-protocol-error))
             (http-kit/http2:end-http2-client-stream stream)
             (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk stream))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire)
      (when writer (sb-thread:join-thread writer :timeout 5 :default nil)))))

(deftest http2-client-stream-reads-while-writer-waits
  (let* ((wire (make-instance 'fed-session-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire))
         (done (sb-thread:make-semaphore)) (failure nil) (writer nil))
    (unwind-protect
         (sb-ext:with-timeout 10
           (fed-session-feed wire (concatenate-octets
             (h2-frame 4 0 0 (octets 0 4 0 0 0 0))
             (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))
             (h2-frame 0 1 1 (ascii "ready"))))
           (let ((stream (http-kit/http2:open-http2-client-stream connection
                           (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/")))))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (setf writer (sb-thread:make-thread
               (lambda () (handler-case (http-kit/http2:write-http2-client-stream-data stream (ascii "x"))
                            (error (condition) (setf failure condition)))
                          (sb-thread:signal-semaphore done))))
             (ensure-true (equalp (ascii "ready") (http-kit/http2:read-http2-client-stream-chunk stream)))
             (ensure-equal 0 (sb-thread:semaphore-count done))
             (fed-session-feed wire (h2-frame 8 0 1 (octets 0 0 0 1)))
             (ensure-true (sb-thread:wait-on-semaphore done))
             (ensure-false failure)
             (http-kit/http2:end-http2-client-stream stream)
             (ensure-equal :end (http-kit/http2:read-http2-client-stream-chunk stream))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire)
      (when writer (sb-thread:join-thread writer :timeout 5 :default nil)))))

(defclass credit-fed-stream (fed-session-stream) ())

(defmethod http-kit/http2::%h2-reader-read-available
    ((stream credit-fed-stream) count timeout)
  (declare (ignore timeout))
  (sb-thread:with-mutex ((fed-session-lock stream))
    (let* ((input (fed-session-input stream))
           (start (fed-session-input-position stream))
           (length (min count (- (length input) start)))
           (closed (fed-session-input-closed-p stream))
           (bytes (subseq input start (+ start length))))
      (incf (fed-session-input-position stream) length)
      (when (= (fed-session-input-position stream) (length input))
        (setf (fill-pointer input) 0
              (fed-session-input-position stream) 0))
      (values bytes (cond ((plusp length) :data) (closed :eof) (t :would-block))
              (and closed (zerop length))))))

(deftest http2-client-stream-batched-credit-accounting
  (let* ((wire (make-instance 'credit-fed-stream))
         (connection (http-kit/http2:make-http2-connection :stream wire :max-frame-size 1048576))
         (received 0)
         (chunk (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 65)))
    (unwind-protect
         (progn
           (fed-session-feed wire (concatenate-octets
             (h2-frame 4 0 0 (octets))
             (h2-frame 1 4 1 (h2-header-block (cons ":status" "200")))))
           (let* ((stream (http-kit/http2:open-http2-client-stream connection
                            (make-http-request :method "POST" :uri (parse-http-uri "http://localhost/"))))
                  (entry (http-kit/http2::http2-client-stream-entry stream)))
             (ensure-equal 200 (http-kit/http2:read-http2-client-stream-headers stream))
             (let ((frame (h2-frame 0 0 1 chunk)))
               (dotimes (index 17)
                 (fed-session-feed wire frame)
                 (incf received (length (http-kit/http2:read-http2-client-stream-chunk stream))))
               (fed-session-feed wire (h2-frame 0 0 1 (subseq chunk 0 123)))
               (incf received (length (http-kit/http2:read-http2-client-stream-chunk stream))))
             (let ((connection-credit 0) (stream-credit 0))
               (dolist (frame (server-output-frames (subseq (fed-session-output-snapshot wire) 24)))
                 (when (= 8 (http-kit/http2::%h2-frame-type frame))
                   (let ((amount (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload frame) 0)))
                     (case (http-kit/http2::%h2-frame-stream-id frame)
                       (0 (incf connection-credit amount))
                       (1 (incf stream-credit amount))))))
               (let ((initial-credit (- 2097152 65535)))
                 (decf connection-credit initial-credit)
                 (decf stream-credit initial-credit))
               (ensure-equal (* 17 1048576) connection-credit)
               (ensure-equal (* 17 1048576) stream-credit)
               (ensure-equal received (+ connection-credit (http-kit/http2::%http2-connection-pending-connection-credit connection)))
               (ensure-equal received (+ stream-credit (http-kit/http2::%h2-batch-entry-pending-credit entry))))))
      (ignore-errors (http-kit/http2:close-http2-connection connection))
      (fed-session-close-input wire))))
)
