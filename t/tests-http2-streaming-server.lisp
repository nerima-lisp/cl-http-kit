(in-package #:http-kit/test)

#+sbcl
(deftest http2-late-data-after-next-stream-headers
  (let ((stream (make-instance (quote fed-session-stream)))
        (first-finished (sb-thread:make-semaphore))
        (first-handler nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream
         (lambda (request io)
           (when (string= (http-request-target request) "/stream")
             (setf first-handler sb-thread:*current-thread*))
           (http-kit/http2:write-http2-stream-headers io :status 200 :end-stream-p t)
           (when (string= (http-request-target request) "/stream")
             (sb-thread:signal-semaphore first-finished))))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets
                                       (h2-preface) (h2-frame 4 0 0 (octets))
                                       (stream-request-headers-block)))
             (ensure-true (sb-thread:wait-on-semaphore first-finished :timeout 5))
             (sb-thread:join-thread first-handler :timeout 5)
             (fed-session-feed stream
                               (concatenate-octets
                                (h2-frame 1 5 3
                                          (h2-header-block (cons ":method" "POST")
                                                           (cons ":scheme" "https")
                                                           (cons ":authority" "example.com")
                                                           (cons ":path" "/next")))
                                (h2-frame 0 0 1 (octets))
                                (h2-frame 0 1 1 (octets 1 2 3 4 5))
                                (h2-frame 6 0 0 (octets 0 0 0 0 0 0 0 0))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread :timeout 5)
             (ensure-equal :eof (second outcome))
             (ensure-equal 1 (streaming-output-count stream 1 3))
             (ensure-true (streaming-output-has-frame-p stream 6 :stream-id 0 :flags 1))
             (let ((update (find-if (lambda (frame)
                                      (and (= 8 (http-kit/http2::%h2-frame-type frame))
                                           (= 0 (http-kit/http2::%h2-frame-stream-id frame))))
                                    (streaming-output-frames stream))))
               (ensure-true update)
               (ensure-equal 5 (http-kit/http2::%h2-u32
                                (http-kit/http2::%h2-frame-payload update) 0))))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-rejects-data-on-idle-client-stream
  (let ((stream (make-instance (quote fed-session-stream))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream (lambda (request io) (declare (ignore request io))))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets
                                       (h2-preface) (h2-frame 4 0 0 (octets))
                                       (h2-frame 0 0 1 (octets 1))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread :timeout 5)
             (ensure-true (typep (second outcome) (quote http-protocol-error))))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-early-response-replenishes-connection-window
  (let ((stream (make-instance (quote fed-session-stream)))
        (finished (sb-thread:make-semaphore))
        (chunk (make-array 16383 :element-type (quote (unsigned-byte 8)) :initial-element 1)))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream
         (lambda (request io)
           (declare (ignore request))
           (http-kit/http2:write-http2-stream-headers io :status 200 :end-stream-p t)
           (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets
                                       (h2-preface) (h2-frame 4 0 0 (octets))
                                       (stream-request-headers-block)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
             (fed-session-feed stream (h2-frame 0 0 1 (octets)))
             (dotimes (index 4)
               (declare (ignore index))
               (fed-session-feed stream (h2-frame 0 0 1 chunk)))
             (sb-thread:with-mutex ((fed-session-lock stream))
               (loop repeat 20
                     until (>= (count-if (lambda (frame)
                                           (and (= 8 (http-kit/http2::%h2-frame-type frame))
                                                (= 0 (http-kit/http2::%h2-frame-stream-id frame))))
                                         (server-output-frames (fed-session-output stream)))
                               4)
                     do (sb-thread:condition-wait (fed-session-condition stream)
                                                  (fed-session-lock stream) :timeout 0.25)))
             (ensure-equal 4 (streaming-output-count stream 8 0))
             (fed-session-feed stream
                               (concatenate-octets
                                (h2-frame 0 1 1 chunk)
                                (h2-frame 1 5 3
                                          (h2-header-block (cons ":method" "POST")
                                                           (cons ":scheme" "https")
                                                           (cons ":authority" "example.com")
                                                           (cons ":path" "/next")))))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread :timeout 5)
             (ensure-equal :eof (second outcome))
             (ensure-equal 1 (streaming-output-count stream 1 3))
             (let ((response (find-if (lambda (frame)
                                        (and (= 1 (http-kit/http2::%h2-frame-type frame))
                                             (= 3 (http-kit/http2::%h2-frame-stream-id frame))))
                                      (streaming-output-frames stream))))
               (ensure-equal "200" (cdr (assoc ":status" (server-response-fields response)
                                                :test #'string=))))
             (let ((updates (remove-if-not
                             (lambda (frame)
                               (and (= 8 (http-kit/http2::%h2-frame-type frame))
                                    (= 0 (http-kit/http2::%h2-frame-stream-id frame))))
                             (streaming-output-frames stream))))
               (ensure-equal 5 (length updates))
               (ensure-equal 81915
                             (reduce #'+ updates
                                     :key (lambda (frame)
                                            (http-kit/http2::%h2-u32
                                             (http-kit/http2::%h2-frame-payload frame) 0))))))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-response-rejects-data-after-ended-request
  (let ((stream (make-instance (quote fed-session-stream)))
        (finished (sb-thread:make-semaphore)))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream
         (lambda (request io)
           (declare (ignore request))
           (http-kit/http2:write-http2-stream-headers io :end-stream-p t)
           (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets
                                       (h2-preface) (h2-frame 4 0 0 (octets))
                                       (stream-request-headers-block t)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
             (fed-session-feed stream (h2-frame 0 0 1 (octets 1)))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread :timeout 5)
             (ensure-true (typep (second outcome) (quote http-protocol-error))))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-early-response-discards-in-flight-request-data
  (dolist (mode (list :headers :trailers))
    (let ((stream (make-instance (quote fed-session-stream)))
          (finished (sb-thread:make-semaphore)))
      (multiple-value-bind (thread outcome)
          (start-streaming-session
           stream
           (lambda (request io)
             (declare (ignore request))
             (if (eq mode :headers)
                 (http-kit/http2:write-http2-stream-headers io :end-stream-p t)
                 (progn (http-kit/http2:write-http2-stream-headers io)
                        (http-kit/http2:end-http2-stream io)))
             (sb-thread:signal-semaphore finished)))
        (unwind-protect
             (progn
               (fed-session-feed stream (concatenate-octets
                                         (h2-preface) (h2-frame 4 0 0 (octets))
                                         (stream-request-headers-block)))
               (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
               (fed-session-feed stream (concatenate-octets
                                         (h2-frame 0 1 1 (octets 1 2 3 4 5))
                                         (h2-frame 6 0 0 (octets 0 0 0 0 0 0 0 0))))
               (fed-session-close-input stream)
               (sb-thread:join-thread thread :timeout 5)
               (ensure-equal :eof (second outcome))
               (ensure-true (streaming-output-has-frame-p stream 6 :stream-id 0 :flags 1))
               (let ((updates (remove-if-not
                               (lambda (frame)
                                 (and (= 8 (http-kit/http2::%h2-frame-type frame))
                                      (= 0 (http-kit/http2::%h2-frame-stream-id frame))))
                               (streaming-output-frames stream))))
                 (ensure-true (some (lambda (frame)
                                      (= 5 (http-kit/http2::%h2-u32
                                            (http-kit/http2::%h2-frame-payload frame) 0)))
                                    updates))))
          (fed-session-close-input stream))))))

#+sbcl
(deftest http2-response-end-unblocks-request-reader
  (dolist (mode (list :headers :trailers))
    (let ((stream (make-instance (quote fed-session-stream)))
          (finished (sb-thread:make-semaphore))
          (condition nil))
      (multiple-value-bind (thread outcome)
          (start-streaming-session
           stream
           (lambda (request io)
             (declare (ignore request))
             (let* ((entered (sb-thread:make-semaphore))
                    (reader (sb-thread:make-thread
                             (lambda ()
                               (sb-thread:signal-semaphore entered)
                               (handler-case (http-kit/http2:read-http2-stream-chunk io)
                                 (http-protocol-error (caught) (setf condition caught)))))))
               (sb-thread:wait-on-semaphore entered :timeout 5)
               (if (eq mode :headers)
                   (http-kit/http2:write-http2-stream-headers io :end-stream-p t)
                   (progn (http-kit/http2:write-http2-stream-headers io)
                          (http-kit/http2:end-http2-stream io :trailers (list (cons "grpc-status" "4")))))
               (sb-thread:join-thread reader :timeout 5 :default nil)
               (sb-thread:signal-semaphore finished))))
        (unwind-protect
             (progn
               (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block)))
               (ensure-true (sb-thread:wait-on-semaphore finished :timeout 6))
               (ensure-true (typep condition (quote http-protocol-error)))
               (ensure-equal 0 (http-kit:http-protocol-error-http2-error-code condition))
               (ensure-equal 1 (streaming-output-count stream 3 1))
               (fed-session-close-input stream)
               (sb-thread:join-thread thread)
               (ensure-equal :eof (second outcome)))
          (fed-session-close-input stream))))))

#+sbcl
(deftest http2-stream-handler-cancellation-query
  (dolist (mode (list :peer :eof :shutdown :local))
    (let ((stream (make-instance (quote fed-session-stream)))
          (entered (sb-thread:make-semaphore))
          (release (sb-thread:make-semaphore))
          (finished (sb-thread:make-semaphore))
          (joining (sb-thread:make-semaphore))
          (stopping nil) (before nil) (result nil))
      (multiple-value-bind (thread outcome)
          (start-streaming-session
           stream
           (lambda (request io)
             (declare (ignore request))
             (setf before (multiple-value-list (http-kit/http2:http2-stream-cancelled-p io)))
             (sb-thread:signal-semaphore entered)
             (sb-thread:wait-on-semaphore release :timeout 5)
             (when (eq mode :local) (http-kit/http2:reset-http2-stream io 8))
             (setf result (multiple-value-list (http-kit/http2:http2-stream-cancelled-p io)))
             (sb-thread:signal-semaphore finished))
           :shutdown-p (when (eq mode :shutdown) (lambda () stopping))
           :scheduler (lambda (operation &rest arguments)
                        (ecase operation
                          (:start (sb-thread:make-thread (first arguments)))
                          (:join (sb-thread:signal-semaphore joining)
                                 (sb-thread:join-thread (first arguments))))))
        (unwind-protect
             (progn
               (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block)))
               (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
               (case mode
                 (:peer
                  (fed-session-feed stream (concatenate-octets (h2-frame 3 0 1 (octets 0 0 0 8)) (h2-frame 6 0 0 (octets 0 0 0 0 0 0 0 0))))
                  (fed-session-wait stream (lambda (output)
                    (some (lambda (frame) (and (= 6 (http-kit/http2::%h2-frame-type frame))
                                               (= 1 (http-kit/http2::%h2-frame-flags frame))))
                          (server-output-frames output)))))
                 (:eof (fed-session-close-input stream)
                       (ensure-true (sb-thread:wait-on-semaphore joining :timeout 5)))
                 (:shutdown (setf stopping t)))
               (sb-thread:signal-semaphore release)
               (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
               (ensure-equal (list nil nil) before)
               (ensure-equal (not (eq mode :local)) (first result))
               (if (eq mode :peer)
                   (ensure-equal 8 (http-kit:http-protocol-error-http2-error-code (second result)))
                   (ensure-false (second result)))
               (fed-session-close-input stream)
               (sb-thread:join-thread thread)
               (ensure-true (member (second outcome) (list :eof :goaway))))
          (fed-session-close-input stream))))))

#+sbcl
(deftest http2-stream-handler-headers-end-stream
  (dolist (request-ended-p (list t nil))
    (let ((stream (make-instance (quote fed-session-stream)))
          (finished (sb-thread:make-semaphore))
          (errors 0))
      (multiple-value-bind (thread outcome)
          (start-streaming-session
           stream (lambda (request io)
                    (declare (ignore request))
                    (http-kit/http2:write-http2-stream-headers
                     io :status 200 :headers (list (cons "grpc-status" "12")) :end-stream-p t)
                    (dolist (operation (list (lambda () (http-kit/http2:end-http2-stream io))
                                             (lambda () (http-kit/http2:write-http2-stream-data io (ascii "late")))
                                             (lambda () (http-kit/http2:write-http2-stream-headers io))))
                      (handler-case (funcall operation)
                        (http-protocol-error () (incf errors))))
                    (sb-thread:signal-semaphore finished)))
        (unwind-protect
             (progn
               (fed-session-feed stream (concatenate-octets
                                         (h2-preface) (h2-frame 4 0 0 (octets))
                                         (stream-request-headers-block request-ended-p)))
               (ensure-true (sb-thread:wait-on-semaphore finished :timeout 5))
               (ensure-equal 3 errors)
               (let* ((frames (server-output-frames (fed-session-output-snapshot stream)))
                      (headers (remove-if-not (lambda (frame)
                                                (and (= 1 (http-kit/http2::%h2-frame-type frame))
                                                     (= 1 (http-kit/http2::%h2-frame-stream-id frame)))) frames)))
                 (ensure-equal 1 (length headers))
                 (ensure-true (logbitp 0 (http-kit/http2::%h2-frame-flags (first headers))))
                 (ensure-equal 0 (streaming-output-count stream 0 1))
                 (ensure-equal (if request-ended-p 0 1) (streaming-output-count stream 3 1)))
               (fed-session-close-input stream)
               (sb-thread:join-thread thread)
               (ensure-equal :eof (second outcome)))
          (fed-session-close-input stream))))))

#+sbcl
(deftest http2-stream-handler-bidirectional-tls-chunks
  (let* ((material (%tls-server-test-material))
         (client-raw (make-instance (quote streaming-tls-pipe)))
         (server-raw (make-instance (quote streaming-tls-pipe)))
         (server-error nil) (server-thread nil) (connection nil)
         (sent 0) (received nil) (handled 0))
    (setf (streaming-tls-peer client-raw) server-raw (streaming-tls-peer server-raw) client-raw)
    (unwind-protect
         (progn
           (setf server-thread (sb-thread:make-thread
             (lambda () (handler-case
               (let* ((wrapper (http-kit/tls:make-http-tls-server-wrapper
                                :certificate-chain (getf material :certificate-chain)
                                :private-key (getf material :private-key)
                                :alpn-protocols (list "h2") :session-tickets-p nil))
                      (tls (funcall wrapper server-raw :timeout 20)))
                 (http-kit/http2:serve-http2-session tls nil :close-stream nil :max-control-frames 3000
                  :stream-handler (lambda (request io)
                    (declare (ignore request))
                    (http-kit/http2:write-http2-stream-headers io)
                    (loop for chunk = (http-kit/http2:read-http2-stream-chunk io)
                          until (eq chunk :end) do (incf handled)
                          (http-kit/http2:write-http2-stream-data io chunk))
                    (http-kit/http2:end-http2-stream io))))
               (error (condition) (setf server-error condition))))))
           (let* ((uri (parse-http-uri "https://localhost/stream"))
                  (upgrader (%https-listener-real-tls-upgrader material (list "h2")))
                  (tls (funcall upgrader client-raw uri :timeout 20)))
             (setf connection (http-kit/http2:make-http2-connection :stream tls))
             (handler-case
                 (http-kit/http2:send-http2-request-over-connection
              connection (make-http-request :method "POST" :uri uri) :timeout 30
              :request-body-length 1000
              :request-body-function (lambda (maximum) (declare (ignore maximum))
                                       (when (< sent 1000) (prog1 (octets (mod sent 256)) (incf sent))))
              :on-body-chunk (lambda (chunk) (push (aref chunk 0) received)))
               (http-connection-error (condition)
                 (error "Client cause: ~A; server: ~A" (http-connection-error-cause condition) server-error)))
             (ensure-equal 1000 handled)
             (ensure-equal (loop for i below 1000 collect (mod i 256)) (reverse received))
             (close tls)))
      (when connection (ignore-errors (http-kit/http2:close-http2-connection connection)))
      (fed-session-close-input client-raw) (fed-session-close-input server-raw)
      (when server-thread (sb-thread:join-thread server-thread :default nil :timeout 5))
      (%tls-server-test-remove-material material))
    (when server-error (error "Server: ~A" server-error))))

#+sbcl
(deftest http2-stream-handler-unblocks-writer-on-connection-close
  (let ((stream (make-instance (quote fed-session-stream)))
        (writing (sb-thread:make-semaphore :count 0))
        (failure nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream (lambda (request io)
                  (declare (ignore request))
                  (http-kit/http2:write-http2-stream-headers io)
                  (sb-thread:signal-semaphore writing)
                  (http-kit/http2:write-http2-stream-data io
                   (make-array 65536 :element-type (quote (unsigned-byte 8)) :initial-element 65)))
         :on-error (lambda (condition request)
                     (declare (ignore request))
                     (setf failure condition)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets
               (h2-preface) (h2-frame 4 0 0 (octets))
               (stream-request-headers-block t)))
             (sb-thread:wait-on-semaphore writing)
             (fed-session-wait stream (lambda (output)
               (= 4 (count 0 (server-output-frames output) :key (function http-kit/http2::%h2-frame-type)))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome))
             (ensure-true (typep failure (quote http-protocol-error))))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-stream-handler-rejects-data-for-unknown-stream
  (let ((stream (make-instance (quote binary-session-stream)
                              :input (concatenate-octets
                                      (h2-preface)
                                      (h2-frame 4 0 0 (octets))
                                      (h2-frame 0 0 1 (ascii "unexpected"))))))
    (signals http-protocol-error
      (http-kit/http2:serve-http2-session
       stream nil :stream-handler (lambda (request io) (declare (ignore request io)))
       :close-stream nil))))

#+sbcl
(deftest http2-stream-handler-releases-completed-stream
  (let* ((stream (make-instance (quote fed-session-stream)))
         (lock (sb-thread:make-mutex)) (ready (sb-thread:make-waitqueue))
         (completed 0) (started 0) (failed nil) (failed-io nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream (lambda (request io)
                  (declare (ignore request))
                  (when (= 2 (incf started)) (setf failed-io io) (error "handler failed"))
                  (http-kit/http2:write-http2-stream-headers io :status 200) (http-kit/http2:end-http2-stream io)
                  (sb-thread:with-mutex (lock)
                    (incf completed) (sb-thread:condition-broadcast ready)))
         :max-concurrent-streams 1
         :on-error (lambda (condition request) (declare (ignore request))
                     (sb-thread:with-mutex (lock) (setf failed condition) (sb-thread:condition-broadcast ready))))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block t)))
             (wait-for-streaming-state lock ready (lambda () (= completed 1)))
             (fed-session-feed stream
              (h2-frame 1 4 3 (h2-header-block (cons ":method" "GET") (cons ":scheme" "https") (cons ":authority" "example.com") (cons ":path" "/next"))))
             (wait-for-streaming-state lock ready (lambda () failed)) (signals simple-error (http-kit/http2:read-http2-stream-chunk failed-io))
             (let ((reset (find-if (lambda (f) (and (= 3 (http-kit/http2::%h2-frame-type f)) (= 3 (http-kit/http2::%h2-frame-stream-id f)))) (streaming-output-frames stream))))
               (ensure-true reset) (ensure-equal http-kit/http2::+http2-internal-error+ (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload reset) 0)))
             (fed-session-feed stream (h2-frame 1 5 5 (h2-header-block (cons ":method" "GET") (cons ":scheme" "https") (cons ":authority" "example.com") (cons ":path" "/next"))))
             (wait-for-streaming-state lock ready (lambda () (= completed 2)))
             (fed-session-close-input stream) (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-stream-handler-reads-request-trailers
  (let* ((stream (make-instance (quote fed-session-stream)))
         (lock (sb-thread:make-mutex))
         (ready (sb-thread:make-waitqueue))
         (done nil)
         (body nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream (lambda (request io)
                  (declare (ignore request))
                  (setf body (http-kit/http2:read-http2-stream-chunk io))
                  (unless (eq :end (http-kit/http2:read-http2-stream-chunk io))
                    (error "Expected end of body"))
                  (http-kit/http2:write-http2-stream-headers io :status 200)
                  (http-kit/http2:end-http2-stream io)
                  (sb-thread:with-mutex (lock)
                    (setf done t)
                    (sb-thread:condition-broadcast ready))))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block) (h2-frame 0 0 1 (ascii "abc")) (h2-frame 1 5 1 (h2-header-block (cons "x-end" "yes")))))
             (wait-for-streaming-state lock ready (lambda () done))
             (ensure-equal "abc" (octets-as-string body))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-stream-handler-rejects-out-of-order-response
  (let* ((stream (make-instance (quote fed-session-stream)))
         (lock (sb-thread:make-mutex))
         (ready (sb-thread:make-waitqueue))
         (done nil)
         (errors 0))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream (lambda (request io)
                  (declare (ignore request))
                  (flet ((check (thunk)
                           (handler-case (funcall thunk)
                             (http-protocol-error () (incf errors)))))
                    (check (lambda () (http-kit/http2:write-http2-stream-data io (ascii "bad"))))
                    (dolist (status (list nil 100 600))
                      (check (lambda () (http-kit/http2:write-http2-stream-headers io :status status))))
                    (http-kit/http2:write-http2-stream-headers io :status 200)
                    (check (lambda () (http-kit/http2:write-http2-stream-headers io :status 200)))
                    (http-kit/http2:end-http2-stream io)
                    (check (lambda () (http-kit/http2:write-http2-stream-data io (ascii "late"))))
                    (check (lambda () (http-kit/http2:end-http2-stream io))))
                  (error "handler failure"))
         :on-error (lambda (condition request)
                     (declare (ignore request))
                     (sb-thread:with-mutex (lock)
                       (setf done condition)
                       (sb-thread:condition-broadcast ready))))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block t)))
             (wait-for-streaming-state lock ready (lambda () done))
             (ensure-equal 0 (streaming-output-count stream 3 1))
             (ensure-equal 7 errors)
             (ensure-true (typep done (quote error)))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (fed-session-close-input stream)))))

#+sbcl
(deftest http2-stream-handler-receives-headers-before-end-stream
  (let* ((input (concatenate-octets
                 (h2-preface)
                 (h2-frame 4 0 0 (octets))
                 (h2-frame 1 4 1
                           (h2-header-block
                            (cons ":method" "POST")
                            (cons ":scheme" "https")
                            (cons ":authority" "example.com")
                            (cons ":path" "/stream")))))
         (stream (make-instance 'binary-session-stream :input input))
         (request-seen nil))
    (http-kit/http2:serve-http2-session
     stream nil
     :stream-handler (lambda (request stream-io)
                       (declare (ignore stream-io))
                       (setf request-seen request))
     :close-stream nil)
    (ensure-true request-seen)
    (ensure-equal "/stream" (http-request-target request-seen))
    (ensure-equal 0 (length (http-request-body request-seen)))))

#+sbcl
(deftest http2-stream-handler-reads-body-chunks-before-end-stream
  (let* ((stream (make-instance 'fed-session-stream))
         (lock (sb-thread:make-mutex :name "streaming body test"))
         (waitqueue (sb-thread:make-waitqueue :name "streaming body test"))
         (chunks nil)
         (handler-finished nil)
         (handler
           (lambda (request stream-io)
             (declare (ignore request))
             (loop for chunk = (http-kit/http2:read-http2-stream-chunk stream-io)
                   until (eq chunk :end)
                   do (sb-thread:with-mutex (lock)
                        (push (octets-as-string chunk) chunks)
                        (sb-thread:condition-broadcast waitqueue)))
             (http-kit/http2:write-http2-stream-headers
              stream-io
              :status 200
              :headers (list (cons "content-type" "text/plain")))
             (http-kit/http2:write-http2-stream-data stream-io (ascii "ok"))
             (http-kit/http2:end-http2-stream
              stream-io
              :trailers (list (cons "x-done" "yes")))
             (sb-thread:with-mutex (lock)
               (setf handler-finished t)
               (sb-thread:condition-broadcast waitqueue)))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream handler)
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets))
               (stream-request-headers-block)))
             (fed-session-feed stream (h2-frame 0 0 1 (ascii "abc")))
             (wait-for-streaming-state
              lock waitqueue (lambda () (= 1 (length chunks))))
             (ensure-equal '("abc") (reverse chunks))
             (fed-session-feed stream (h2-frame 0 8 1 (concatenate-octets (octets 2) (ascii "de") (octets 0 0))))
             (wait-for-streaming-state
              lock waitqueue (lambda () (= 2 (length chunks))))
             (ensure-equal 0 (streaming-output-count stream 8 1))
             (fed-session-feed stream (h2-frame 0 0 1 (ascii "fgh")))
             (wait-for-streaming-state
              lock waitqueue (lambda () (= 3 (length chunks))))
             (ensure-equal '("abc" "de" "fgh") (reverse chunks))
             (fed-session-feed stream (h2-frame 0 1 1 (octets)))
             (wait-for-streaming-state
              lock waitqueue (lambda () handler-finished))
             (let* ((frames (streaming-output-frames stream))
                    (stream-frames
                      (remove-if-not
                       (lambda (frame)
                         (and (= (http-kit/http2::%h2-frame-stream-id frame) 1)
                              (/= (http-kit/http2::%h2-frame-type frame) 8)))
                       frames))
                    (types (mapcar #'http-kit/http2::%h2-frame-type
                                   stream-frames)))
               (ensure-equal '(1 0 1) types)
               (ensure-equal "200"
                             (cdr (assoc ":status"
                                         (server-response-fields
                                          (first stream-frames))
                                         :test #'string=)))
               (ensure-equal "ok"
                             (octets-as-string
                              (http-kit/http2::%h2-frame-payload
                               (second stream-frames))))
               (ensure-true
                (= 1 (logand
                      (http-kit/http2::%h2-frame-flags
                       (third stream-frames))
                      http-kit/http2::+http2-end-stream-flag+)))
               (ensure-equal "yes"
                             (cdr (assoc "x-done"
                                         (server-response-fields
                                          (third stream-frames))
                                         :test #'string=))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (unless (eq (second outcome) :eof)
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(deftest http2-stream-handler-sends-data-before-returning-and-waits-for-window
  (let* ((stream (make-instance 'fed-session-stream))
         (lock (sb-thread:make-mutex :name "streaming response test"))
         (waitqueue
           (sb-thread:make-waitqueue :name "streaming response test"))
         (data-observed nil)
         (handler-finished nil)
         (handler
           (lambda (request stream-io)
             (declare (ignore request))
             (http-kit/http2:write-http2-stream-headers
              stream-io :status 200)
             (http-kit/http2:write-http2-stream-data stream-io (ascii "A"))
             (sb-thread:with-mutex (lock)
               (loop until data-observed
                     do (sb-thread:condition-wait waitqueue lock)))
             (http-kit/http2:write-http2-stream-data stream-io (ascii "B"))
             (http-kit/http2:end-http2-stream
              stream-io
              :trailers (list (cons "x-done" "yes")))
             (sb-thread:with-mutex (lock)
               (setf handler-finished t)
               (sb-thread:condition-broadcast waitqueue)))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream handler)
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets 0 4 0 0 0 0))
               (stream-request-headers-block t)))
             (fed-session-wait
              stream
              (lambda (output)
                (some (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 1)
                             (= (http-kit/http2::%h2-frame-stream-id frame) 1)))
                      (server-output-frames output))))
             (ensure-equal 0 (streaming-output-count stream 0 1))
             (fed-session-feed
              stream
              (h2-frame 6 0 0 (octets 0 0 0 0 0 0 0 0)))
             (fed-session-wait
              stream
              (lambda (output)
                (some (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 6)
                             (= (http-kit/http2::%h2-frame-flags frame) 1)))
                      (server-output-frames output))))
             (ensure-false handler-finished)
             (fed-session-feed stream (h2-frame 8 0 1 (octets 0 0 0 2)))
             (fed-session-wait
              stream
              (lambda (output)
                (some (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 0)
                             (= (http-kit/http2::%h2-frame-stream-id frame) 1)
                             (string= "A"
                                      (octets-as-string
                                       (http-kit/http2::%h2-frame-payload
                                        frame)))))
                      (server-output-frames output))))
             (ensure-false handler-finished)
             (sb-thread:with-mutex (lock)
               (setf data-observed t)
               (sb-thread:condition-broadcast waitqueue))
             (wait-for-streaming-state
              lock waitqueue (lambda () handler-finished))
             (let* ((frames (server-output-frames
                             (fed-session-output-snapshot stream)))
                    (data
                      (mapcar (lambda (frame)
                                (octets-as-string
                                 (http-kit/http2::%h2-frame-payload frame)))
                              (remove-if-not
                               (lambda (frame)
                                 (and (= (http-kit/http2::%h2-frame-type frame)
                                         0)
                                      (= (http-kit/http2::%h2-frame-stream-id
                                          frame)
                                         1)))
                               frames))))
               (ensure-equal '("A" "B") data))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (unless (eq (second outcome) :eof)
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(deftest http2-stream-handler-does-not-credit-stream-window-before-reading
  (let* ((stream (make-instance 'fed-session-stream))
         (launched nil)
         (reset-rejected nil)
         (scheduler
           (lambda (operation &rest arguments)
             (ecase operation
               (:start
                (push (first arguments) launched)
                :fake-thread)
               (:join nil))))
         (handler
           (lambda (request stream-io)
             (declare (ignore request))
             (setf reset-rejected
                   (handler-case (progn (http-kit/http2:reset-http2-stream stream-io 42) nil)
                     (http-protocol-error () t))))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream handler :scheduler scheduler)
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets))
               (stream-request-headers-block)))
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-frame 0 0 1 (octets))
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 65))
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 66))
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 67))
               (h2-frame 0 0 1 (make-array 16383
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 68))))
             (fed-session-wait
              stream
              (lambda (output)
                (>= (count-if
                     (lambda (frame)
                       (and (= (http-kit/http2::%h2-frame-type frame) 8)
                            (= (http-kit/http2::%h2-frame-stream-id frame) 0)))
                     (server-output-frames output))
                    4)))
             (ensure-equal 4 (streaming-output-count stream 8 0))
             (ensure-equal 0 (streaming-output-count stream 8 1))
             (ensure-equal 1 (length launched))
             (ensure-equal 0 (streaming-output-count stream 1 1))
             (fed-session-feed stream (h2-frame 0 0 1 (octets 65)))
             (fed-session-wait
              stream
              (lambda (output)
                (some (lambda (frame)
                        (= (http-kit/http2::%h2-frame-type frame) 3))
                      (server-output-frames output))))
             (let ((reset
                     (find-if
                      (lambda (frame)
                        (= (http-kit/http2::%h2-frame-type frame) 3))
                      (server-output-frames
                       (fed-session-output-snapshot stream)))))
               (ensure-equal
                http-kit/http2::+http2-flow-control-error+
                (http-kit/http2::%h2-u32
                 (http-kit/http2::%h2-frame-payload reset) 0)))
             (funcall (first launched))
             (ensure-true reset-rejected)
             (ensure-equal 65536 (reduce (function +) (remove-if-not (lambda (f) (and (= 8 (http-kit/http2::%h2-frame-type f)) (zerop (http-kit/http2::%h2-frame-stream-id f)))) (server-output-frames (fed-session-output-snapshot stream))) :key (lambda (f) (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload f) 0))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (when (sb-thread:thread-alive-p thread)
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(deftest http2-stream-handler-other-stream-proceeds-while-body-unread
  (let* ((stream (make-instance 'fed-session-stream))
         (lock (sb-thread:make-mutex :name "streaming multiplex test"))
         (waitqueue
           (sb-thread:make-waitqueue :name "streaming multiplex test"))
         (slow-started nil)
         (release-slow nil)
         (fast-finished nil)
         (handler
           (lambda (request stream-io)
             (if (string= (http-request-target request) "/slow")
                 (progn
                   (sb-thread:with-mutex (lock)
                     (setf slow-started t)
                     (sb-thread:condition-broadcast waitqueue))
                   (sb-thread:with-mutex (lock)
                     (loop until release-slow
                           do (sb-thread:condition-wait waitqueue lock))))
                 (progn
                   (http-kit/http2:write-http2-stream-headers
                    stream-io :status 200)
                   (http-kit/http2:write-http2-stream-data
                    stream-io (ascii "fast"))
                   (http-kit/http2:end-http2-stream stream-io)
                   (sb-thread:with-mutex (lock)
                     (setf fast-finished t)
                     (sb-thread:condition-broadcast waitqueue)))))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream handler)
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets))
               (h2-frame 1 4 1
                         (h2-header-block
                          (cons ":method" "POST")
                          (cons ":scheme" "https")
                          (cons ":authority" "example.com")
                          (cons ":path" "/slow")))))
             (wait-for-streaming-state
              lock waitqueue (lambda () slow-started))
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 65))
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 66))
               (h2-frame 0 0 1 (make-array 16384
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 67))
               (h2-frame 0 0 1 (make-array 16383
                                           :element-type '(unsigned-byte 8)
                                           :initial-element 68))))
             (fed-session-feed
              stream
              (h2-frame 1 5 3
                        (h2-header-block
                         (cons ":method" "POST")
                         (cons ":scheme" "https")
                         (cons ":authority" "example.com")
                         (cons ":path" "/fast"))))
             (wait-for-streaming-state
              lock waitqueue (lambda () fast-finished))
             (ensure-false release-slow)
             (let ((frames (server-output-frames
                            (fed-session-output-snapshot stream))))
               (ensure-true
                (some (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 0)
                             (= (http-kit/http2::%h2-frame-stream-id frame) 3)
                             (string= "fast"
                                      (octets-as-string
                                       (http-kit/http2::%h2-frame-payload
                                        frame)))))
                      frames)))
             (sb-thread:with-mutex (lock)
               (setf release-slow t)
               (sb-thread:condition-broadcast waitqueue))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (unless (eq (second outcome) :eof)
          (sb-thread:with-mutex (lock)
            (setf release-slow t)
            (sb-thread:condition-broadcast waitqueue))
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(deftest http2-stream-handler-resets-unfinished-request-when-response-ends
  (let* ((stream (make-instance 'fed-session-stream))
         (handler
           (lambda (request stream-io)
             (declare (ignore request))
             (http-kit/http2:write-http2-stream-headers
              stream-io :status 200)
             (http-kit/http2:end-http2-stream
              stream-io
              :trailers (list (cons "x-done" "yes"))))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream handler)
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets))
               (stream-request-headers-block)))
             (fed-session-wait
              stream
              (lambda (output)
                (some (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 3)
                             (= (http-kit/http2::%h2-frame-stream-id frame) 1)))
                      (server-output-frames output))))
             (let ((reset
                     (find-if
                      (lambda (frame)
                        (and (= (http-kit/http2::%h2-frame-type frame) 3)
                             (= (http-kit/http2::%h2-frame-stream-id frame) 1)))
                      (server-output-frames
                       (fed-session-output-snapshot stream)))))
               (ensure-equal
                http-kit/http2::+http2-no-error+
                (http-kit/http2::%h2-u32
                 (http-kit/http2::%h2-frame-payload reset) 0)))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (unless (eq (second outcome) :eof)
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(deftest http2-stream-handler-skips-request-timeout-and-body-limit
  (let* ((stream (make-instance 'fed-session-stream))
         (clock (list 0))
         (lock (sb-thread:make-mutex :name "streaming limit test"))
         (waitqueue (sb-thread:make-waitqueue :name "streaming limit test"))
         (received 0)
         (handler-finished nil)
         (handler
           (lambda (request stream-io)
             (declare (ignore request))
             (loop for chunk = (http-kit/http2:read-http2-stream-chunk stream-io)
                   until (eq chunk :end)
                   do (sb-thread:with-mutex (lock)
                        (incf received (length chunk))
                        (sb-thread:condition-broadcast waitqueue)))
             (http-kit/http2:write-http2-stream-headers
              stream-io :status 200)
             (http-kit/http2:write-http2-stream-data stream-io (ascii "ok"))
             (http-kit/http2:end-http2-stream stream-io)
             (sb-thread:with-mutex (lock)
               (setf handler-finished t)
               (sb-thread:condition-broadcast waitqueue)))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session
         stream handler
         :request-timeout 1
         :max-body-bytes 4
         :clock-function (lambda () (car clock)))
      (unwind-protect
           (progn
             (fed-session-feed
              stream
              (concatenate-octets
               (h2-preface)
               (h2-frame 4 0 0 (octets))
               (stream-request-headers-block)))
             (fed-session-feed stream (h2-frame 0 0 1 (ascii "01234")))
             (wait-for-streaming-state
              lock waitqueue (lambda () (>= received 5)))
             (setf (car clock) 31)
             (let ((chunk (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 65)))
               (dotimes (index 1088)
                 (fed-session-feed stream (h2-frame 0 0 1 chunk))
                 (wait-for-streaming-state lock waitqueue
                   (lambda () (>= received (+ 5 (* 16384 (1+ index))))))))
             (fed-session-feed stream (h2-frame 0 1 1 (octets)))
             (wait-for-streaming-state
              lock waitqueue (lambda () handler-finished))
             (ensure-equal (+ 5 (* 17 1024 1024)) received)
             (ensure-true
              (some (lambda (frame)
                      (and (= (http-kit/http2::%h2-frame-type frame) 0)
                           (= (http-kit/http2::%h2-frame-stream-id frame) 1)
                           (string= "ok"
                                    (octets-as-string
                                     (http-kit/http2::%h2-frame-payload
                                      frame)))))
                    (server-output-frames
                     (fed-session-output-snapshot stream))))
             (fed-session-close-input stream)
             (sb-thread:join-thread thread)
             (ensure-equal :eof (second outcome)))
        (unless (eq (second outcome) :eof)
          (fed-session-close-input stream)
          (ignore-errors
            (sb-thread:join-thread thread :default nil :timeout 5)))))))

#+sbcl
(progn
(deftest http2-stream-handler-preflight-rejects-invalid-server-options
  (let ((stream (make-instance 'binary-session-stream :input (octets))))
    (unwind-protect
         (progn
           (signals http-protocol-error
             (http-kit/http2:serve-http2-session stream nil :close-stream nil))
           (signals http-protocol-error
             (http-kit/http2:serve-http2-session stream #'identity :stream-handler #'identity :close-stream nil))
           (signals http-protocol-error
             (http-kit/http2:serve-http2-session stream nil :stream-handler #'identity :scheduler :invalid :close-stream nil))
           (dolist (handler (list nil #'identity))
             (signals program-error
               (apply #'http-kit/http2:serve-http2-session stream nil
                      (list :stream-handler #'identity :handler handler :close-stream nil))))
           (ensure-equal 0 (binary-session-input-position stream)))
      (when (open-stream-p stream) (close stream)))))

(deftest http2-stream-handler-peer-reset-signals-code
  (let* ((stream (make-instance (quote fed-session-stream)))
         (entered (sb-thread:make-semaphore)) (finished (sb-thread:make-semaphore))
         (caught nil) (write-caught nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (sb-thread:signal-semaphore entered)
            (handler-case (http-kit/http2:read-http2-stream-chunk io)
              (http-protocol-error (condition) (setf caught condition)))
            (handler-case (http-kit/http2:write-http2-stream-headers io)
              (http-protocol-error (condition) (setf write-caught condition)))
            (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets)) (stream-request-headers-block)))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
             (fed-session-feed stream (h2-frame 3 0 1 (octets 0 0 0 8)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
             (ensure-true (typep caught (quote http-protocol-error)))
             (ensure-equal 8 (http-kit:http-protocol-error-http2-error-code caught))
             (ensure-true (typep write-caught (quote http-protocol-error)))
             (ensure-equal 8 (http-kit:http-protocol-error-http2-error-code write-caught))
             (ensure-equal 0 (streaming-output-count stream 1 1)))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))

(deftest http2-stream-handler-connection-window-overflow-code
  (let* ((input (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                 (stream-request-headers-block)
                 (h2-frame 0 0 1 (make-array 65536 :element-type (quote (unsigned-byte 8))))))
         (stream (make-instance (quote binary-session-stream) :input input))
         (caught nil))
    (handler-case
        (http-kit/http2:serve-http2-session stream nil :close-stream nil :max-frame-size 131072
          :scheduler (lambda (operation &rest args) (declare (ignore args)) (if (eq operation :start) :fake nil))
          :stream-handler (lambda (request io) (declare (ignore request io))))
      (http-protocol-error (condition) (setf caught condition)))
    (ensure-true (typep caught (quote http-protocol-error)))
    (ensure-equal http-kit/http2::+http2-flow-control-error+
                  (http-kit:http-protocol-error-http2-error-code caught))
    (let ((frame (find 7 (server-output-frames (binary-session-output stream))
                       :key (function http-kit/http2::%h2-frame-type))))
      (ensure-true frame)
      (ensure-equal http-kit/http2::+http2-flow-control-error+
                    (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload frame) 4)))))
(deftest http2-stream-handler-limits-running-handlers
  (let* ((stream (make-instance 'fed-session-stream))
         (entered (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore))
         (finished (sb-thread:make-semaphore)) (started 0)
         (headers (h2-header-block (cons ":method" "GET") (cons ":scheme" "https")
                                   (cons ":authority" "example.com") (cons ":path" "/")))
         (scheduler (lambda (operation &rest arguments)
                      (ecase operation
                        (:start (sb-thread:make-thread
                                 (lambda () (unwind-protect (funcall (first arguments))
                                              (sb-thread:signal-semaphore finished)))))
                        (:join (sb-thread:join-thread (first arguments)))))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (incf started)
            (http-kit/http2:write-http2-stream-headers io)
            (http-kit/http2:end-http2-stream io)
            (when (= started 1)
              (sb-thread:signal-semaphore entered)
              (sb-thread:wait-on-semaphore release :timeout 5)))
          :scheduler scheduler :max-concurrent-streams 1)
      (unwind-protect
           (sb-ext:with-timeout 5
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (h2-frame 1 5 1 headers)))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 1))
             (fed-session-feed stream (concatenate-octets (h2-frame 1 5 3 headers)
                                                         (h2-frame 6 0 0 (octets 1 2 3 4 5 6 7 8))))
             (fed-session-wait stream (lambda (output) (find 6 (server-output-frames output)
                                                             :key #'http-kit/http2::%h2-frame-type)))
             (let* ((frames (streaming-output-frames stream))
                    (reset (find-if (lambda (frame) (and (= 3 (http-kit/http2::%h2-frame-type frame))
                                                         (= 3 (http-kit/http2::%h2-frame-stream-id frame)))) frames))
                    (ping (find 6 frames :key #'http-kit/http2::%h2-frame-type)))
               (ensure-true reset)
               (ensure-equal 7 (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload reset) 0))
               (ensure-equal 1 (http-kit/http2::%h2-frame-flags ping))
               (ensure-equal 1 started))
             (sb-thread:signal-semaphore release)
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
             (fed-session-feed stream (h2-frame 1 5 5 headers))
             (fed-session-wait stream (lambda (output)
                                        (find-if (lambda (frame) (and (= 1 (http-kit/http2::%h2-frame-type frame))
                                                                     (= 5 (http-kit/http2::%h2-frame-stream-id frame))))
                                                 (server-output-frames output))))
             (ensure-equal 2 started))
        (sb-thread:signal-semaphore release)
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-local-reset-signals-code
  (let* ((stream (make-instance 'fed-session-stream))
         (finished (sb-thread:make-semaphore))
         (caught nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (signals http-protocol-error (http-kit/http2:reset-http2-stream io -1))
            (signals http-protocol-error (http-kit/http2:reset-http2-stream io 4294967296))
            (http-kit/http2:reset-http2-stream io 42)
            (dolist (operation (list (lambda () (http-kit/http2:write-http2-stream-data io (ascii "x")))
                                     (lambda () (http-kit/http2:end-http2-stream io))
                                     (lambda () (http-kit/http2:reset-http2-stream io 0))))
              (let ((failure (handler-case (progn (funcall operation) nil)
                               (http-protocol-error (condition) condition))))
                (unless (and failure (= 42 (http-kit:http-protocol-error-http2-error-code failure)))
                  (error "Expected local reset code"))))
            (handler-case (http-kit/http2:read-http2-stream-chunk io)
              (http-protocol-error (condition) (setf caught condition)))
            (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (stream-request-headers-block)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
             (ensure-true (typep caught 'http-protocol-error))
             (ensure-equal 42 (http-kit:http-protocol-error-http2-error-code caught))
             (let ((reset (find 3 (streaming-output-frames stream) :key #'http-kit/http2::%h2-frame-type)))
               (ensure-true reset)
               (ensure-equal 1 (http-kit/http2::%h2-frame-stream-id reset))
               (ensure-equal 42 (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload reset) 0))))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-body-wait-allows-response-and-ping
  (let* ((stream (make-instance 'fed-session-stream))
         (entered (sb-thread:make-semaphore)) (read-result nil)
         (headers (lambda (path) (h2-header-block (cons ":method" "POST")
                                  (cons ":scheme" "https") (cons ":authority" "example.com")
                                  (cons ":path" path)))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (if (string= "/slow" (http-request-target request))
                (progn (sb-thread:signal-semaphore entered)
                       (setf read-result (http-kit/http2:read-http2-stream-chunk io)))
                (progn (http-kit/http2:write-http2-stream-headers io)
                       (http-kit/http2:end-http2-stream io))))
          :max-concurrent-streams 2)
      (unwind-protect
           (sb-ext:with-timeout 5
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (h2-frame 1 4 1 (funcall headers "/slow"))))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 1))
             (fed-session-feed stream (concatenate-octets (h2-frame 1 5 3 (funcall headers "/fast"))
                                                         (h2-frame 6 0 0 (octets 1 2 3 4 5 6 7 8))))
             (fed-session-wait stream
               (lambda (output)
                 (let ((frames (server-output-frames output)))
                   (and (find-if (lambda (f) (and (= 1 (http-kit/http2::%h2-frame-type f))
                                                  (= 3 (http-kit/http2::%h2-frame-stream-id f)))) frames)
                        (find-if (lambda (f) (and (= 0 (http-kit/http2::%h2-frame-type f))
                                                  (= 3 (http-kit/http2::%h2-frame-stream-id f))
                                                  (= 1 (logand 1 (http-kit/http2::%h2-frame-flags f))))) frames)
                        (find-if (lambda (f) (and (= 6 (http-kit/http2::%h2-frame-type f))
                                                  (= 1 (http-kit/http2::%h2-frame-flags f)))) frames)))))
             (ensure-false read-result)
             (fed-session-feed stream (h2-frame 0 1 1 (octets))))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-reset-keeps-handler-slot-until-return
  (let* ((stream (make-instance 'fed-session-stream))
         (entered (sb-thread:make-semaphore)) (reset-seen (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore)) (started 0)
         (headers (h2-header-block (cons ":method" "POST") (cons ":scheme" "https")
                                   (cons ":authority" "example.com") (cons ":path" "/"))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (incf started)
            (sb-thread:signal-semaphore entered)
            (handler-case (http-kit/http2:read-http2-stream-chunk io)
              (http-protocol-error () (sb-thread:signal-semaphore reset-seen)))
            (sb-thread:wait-on-semaphore release :timeout 5))
          :max-concurrent-streams 1)
      (unwind-protect
           (sb-ext:with-timeout 5
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (h2-frame 1 4 1 headers)))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 1))
             (fed-session-feed stream (h2-frame 3 0 1 (octets 0 0 0 8)))
             (ensure-true (sb-thread:wait-on-semaphore reset-seen :timeout 1))
             (fed-session-feed stream (concatenate-octets (h2-frame 1 5 3 headers)
                                                         (h2-frame 6 0 0 (octets 1 2 3 4 5 6 7 8))))
             (fed-session-wait stream (lambda (output) (find 6 (server-output-frames output)
                                                             :key #'http-kit/http2::%h2-frame-type)))
             (let ((reset (find-if (lambda (f) (and (= 3 (http-kit/http2::%h2-frame-type f))
                                                    (= 3 (http-kit/http2::%h2-frame-stream-id f))))
                                   (streaming-output-frames stream))))
               (ensure-true reset)
               (ensure-equal 7 (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload reset) 0))
               (ensure-equal 1 started)))
        (sb-thread:signal-semaphore release)
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-peer-reset-unblocks-writer
  (let ((stream (make-instance 'fed-session-stream))
        (entered (sb-thread:make-semaphore)) (finished (sb-thread:make-semaphore)) (caught nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (http-kit/http2:write-http2-stream-headers io)
            (sb-thread:signal-semaphore entered)
            (handler-case (http-kit/http2:write-http2-stream-data io (ascii "xy"))
              (http-protocol-error (condition) (setf caught condition)))
            (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (sb-ext:with-timeout 5
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets 0 4 0 0 0 1))
                                                         (stream-request-headers-block)))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 1))
             (fed-session-wait stream (lambda (output)
               (find-if (lambda (frame) (and (= 0 (http-kit/http2::%h2-frame-type frame))
                                             (= 1 (http-kit/http2::%h2-frame-stream-id frame))))
                        (server-output-frames output))))
             (fed-session-feed stream (h2-frame 3 0 1 (octets 0 0 0 8)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
             (ensure-true (typep caught 'http-protocol-error))
             (ensure-equal 8 (http-kit:http-protocol-error-http2-error-code caught))
             (ensure-equal 1 (streaming-output-count stream 0 1)))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-fixture-reuses-consumed-input
  (let ((stream (make-instance 'fed-session-stream))
        (first (make-array 1 :element-type '(unsigned-byte 8)))
        (rest (make-array 2 :element-type '(unsigned-byte 8))))
    (fed-session-feed stream (octets 1 2))
    (ensure-equal 1 (read-sequence first stream))
    (fed-session-feed stream (octets 3))
    (ensure-equal 2 (read-sequence rest stream))
    (ensure-true (equalp (octets 1) first))
    (ensure-true (equalp (octets 2 3) rest))
    (ensure-equal 0 (fed-session-input-position stream))
    (ensure-equal 0 (length (fed-session-input stream)))
    (fed-session-feed stream (octets 4))
    (ensure-equal 1 (read-sequence first stream))
    (ensure-true (equalp (octets 4) first))))


(deftest http2-stream-handler-exact-limit-refuses-and-reuses-slots
  (let* ((stream (make-instance 'fed-session-stream))
         (entered (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore))
         (finished (sb-thread:make-semaphore)) (lock (sb-thread:make-mutex)) (started 0)
         (headers (h2-header-block (cons ":method" "GET") (cons ":scheme" "https")
                                   (cons ":authority" "example.com") (cons ":path" "/")))
         (scheduler (lambda (operation &rest arguments)
                      (ecase operation
                        (:start (sb-thread:make-thread
                                 (lambda () (unwind-protect (funcall (first arguments))
                                              (sb-thread:signal-semaphore finished)))))
                        (:join (sb-thread:join-thread (first arguments)))))))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request io)
            (declare (ignore request))
            (sb-thread:with-mutex (lock) (incf started))
            (sb-thread:signal-semaphore entered)
            (sb-thread:wait-on-semaphore release :timeout 5)
            (http-kit/http2:write-http2-stream-headers io)
            (http-kit/http2:end-http2-stream io))
          :scheduler scheduler :max-concurrent-streams 2)
      (unwind-protect
           (sb-ext:with-timeout 5
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (h2-frame 1 5 1 headers) (h2-frame 1 5 3 headers)))
             (ensure-true (sb-thread:wait-on-semaphore entered))
             (ensure-true (sb-thread:wait-on-semaphore entered))
             (fed-session-feed stream (concatenate-octets (h2-frame 1 5 5 headers)
                                                         (h2-frame 6 0 0 (octets 1 2 3 4 5 6 7 8))))
             (fed-session-wait stream (lambda (output) (find 6 (server-output-frames output)
                                                             :key #'http-kit/http2::%h2-frame-type)))
             (let ((reset (find-if (lambda (f) (and (= 3 (http-kit/http2::%h2-frame-type f))
                                                    (= 5 (http-kit/http2::%h2-frame-stream-id f))))
                                   (streaming-output-frames stream))))
               (ensure-true reset)
               (ensure-equal 7 (http-kit/http2::%h2-u32 (http-kit/http2::%h2-frame-payload reset) 0))
               (sb-thread:with-mutex (lock) (ensure-equal 2 started)))
             (dotimes (i 2) (sb-thread:signal-semaphore release))
             (ensure-true (sb-thread:wait-on-semaphore finished))
             (ensure-true (sb-thread:wait-on-semaphore finished))
             (fed-session-feed stream (h2-frame 1 5 7 headers))
             (ensure-true (sb-thread:wait-on-semaphore entered))
             (sb-thread:with-mutex (lock) (ensure-equal 3 started))
             (sb-thread:signal-semaphore release)
             (ensure-true (sb-thread:wait-on-semaphore finished)))
        (dotimes (i 3) (sb-thread:signal-semaphore release))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome)))))


(deftest http2-stream-handler-reset-rejects-closed-stream-and-session
  (let ((stream (make-instance 'fed-session-stream)) (io nil)
        (finished (sb-thread:make-semaphore)) (rejected nil))
    (multiple-value-bind (thread outcome)
        (start-streaming-session stream
          (lambda (request stream-io)
            (declare (ignore request))
            (setf io stream-io)
            (http-kit/http2:write-http2-stream-headers io)
            (http-kit/http2:end-http2-stream io)
            (setf rejected (handler-case (progn (http-kit/http2:reset-http2-stream io 42) nil)
                             (http-protocol-error () t)))
            (sb-thread:signal-semaphore finished)))
      (unwind-protect
           (progn
             (fed-session-feed stream (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                                         (stream-request-headers-block t)))
             (ensure-true (sb-thread:wait-on-semaphore finished :timeout 1))
             (ensure-true rejected))
        (fed-session-close-input stream)
        (sb-thread:join-thread thread :timeout 5 :default nil))
      (ensure-equal :eof (second outcome))
      (signals http-protocol-error (http-kit/http2:reset-http2-stream io 42)))))

(deftest http2-stream-handler-scheduler-start-failure-releases-slot
  (let ((stream (make-instance 'binary-session-stream
                  :input (concatenate-octets (h2-preface) (h2-frame 4 0 0 (octets))
                                             (stream-request-headers-block)))))
    (unwind-protect
         (signals simple-error
           (http-kit/http2:serve-http2-session stream nil :close-stream nil
             :stream-handler (lambda (request io) (declare (ignore request io)))
             :scheduler (lambda (operation &rest arguments)
                          (declare (ignore arguments))
                          (when (eq operation :start) (error "Scheduler refused handler")))))
      (when (open-stream-p stream) (close stream)))))

)
