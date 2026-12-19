(in-package #:http-kit/test)

#+sbcl
(deftest network-h2c-stop-listener-keeps-connections
  (let* ((entered (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore))
         (count 0) (cancelled nil) (connection nil) (request-thread nil)
         (server (make-http-server :transport :h2c :host "127.0.0.1" :port 0
                  :stream-handler (lambda (request io)
                    (declare (ignore request))
                    (when (= 1 (incf count))
                      (sb-thread:signal-semaphore entered)
                      (sb-thread:wait-on-semaphore release :timeout 5)
                      (setf cancelled (http-kit/http2:http2-stream-cancelled-p io)))
                    (http-kit/http2:write-http2-stream-headers io :status 204 :end-stream-p t)))))
    (unwind-protect
         (progn
           (start-http-server server)
           (let* ((request (make-http-request :method "GET" :uri (format nil "http://127.0.0.1:~D/" (http-server-port server))))
                  (raw (open-http-tcp-stream request :timeout 5)))
             (setf connection (make-http2-connection :stream raw :close-stream (function close))
                   request-thread (sb-thread:make-thread (lambda () (send-http2-request-over-connection connection request :timeout 5))))
             (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
             (ensure-equal server (stop-http-server-listener server))
             (ensure-equal server (stop-http-server-listener server))
             (ensure-true (handler-case (let ((unexpected (open-http-tcp-stream request :timeout 1)))
                                          (close-http-tcp-stream unexpected) nil)
                            (error () t)))
             (sb-thread:signal-semaphore release)
             (ensure-equal 204 (http-response-status (sb-thread:join-thread request-thread)))
             (setf request-thread nil)
             (ensure-false cancelled)
             (ensure-equal 204 (http-response-status (send-http2-request-over-connection connection request :timeout 5)))
             (ensure-equal 2 count)
             (close-http2-connection connection)
             (setf connection nil))
           (stop-http-server server :graceful-timeout 2)
           (%https-listener-wait (lambda () (eq :stopped (http-kit::http-server-state server))))
           (start-http-server server)
           (ensure-true (http-kit::%http-server-running-p server)))
      (sb-thread:signal-semaphore release)
      (when request-thread (sb-thread:join-thread request-thread :timeout 5 :default nil))
      (when connection (close-http2-connection connection))
      (stop-http-server server :graceful-timeout 2))))

#+sbcl
(deftest network-h2c-server-peer-context-concurrent-connections
  (dolist (streaming-p (list nil t))
    (let* ((entered (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore))
           (lock (sb-thread:make-mutex)) (seen nil) (connections nil) (threads nil)
           (record (lambda ()
                     (let ((peer (multiple-value-list (http-kit:current-http-peer))))
                       (sb-thread:with-mutex (lock) (push peer seen)))
                     (sb-thread:signal-semaphore entered)
                     (sb-thread:wait-on-semaphore release :timeout 5)))
           (server (if streaming-p
                       (make-http-server :transport :h2c :host "127.0.0.1" :port 0
                         :stream-handler (lambda (request io) (declare (ignore request))
                                           (funcall record)
                                           (http-kit/http2:write-http2-stream-headers io :status 204 :end-stream-p t)))
                       (make-http-server :transport :h2c :host "127.0.0.1" :port 0
                         :handler (lambda (request) (declare (ignore request))
                                    (funcall record) (make-http-response :status 204))))))
      (unwind-protect
           (progn
             (start-http-server server)
             (let ((request (make-http-request :method "GET" :uri (format nil "http://127.0.0.1:~D/" (http-server-port server))))
                   (ports nil))
               (dotimes (index 2)
                 (declare (ignorable index))
                 (let* ((raw (open-http-tcp-stream request :timeout 5))
                        (socket (http-kit/network::%network-stream-socket raw))
                        (connection (make-http2-connection :stream raw :close-stream (function close))))
                   (push (nth-value 1 (sb-bsd-sockets:socket-name socket)) ports)
                   (push connection connections)
                   (push (sb-thread:make-thread (lambda () (send-http2-request-over-connection connection request :timeout 5))) threads)))
               (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
               (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
               (sb-thread:signal-semaphore release 2)
               (dolist (thread threads) (ensure-equal 204 (http-response-status (sb-thread:join-thread thread))))
               (ensure-equal (sort ports (function <)) (sort (mapcar (function second) seen) (function <)))
               (ensure-true (every (lambda (peer) (string= "127.0.0.1" (first peer))) seen))))
        (sb-thread:signal-semaphore release 2)
        (dolist (connection connections) (close-http2-connection connection))
        (stop-http-server server :graceful-timeout 2)))))

#+sbcl
(deftest network-h2c-server-accepts-both-handler-kinds
  (dolist (streaming-p '(nil t))
    (let ((server
            (if streaming-p
                (make-http-server
                 :transport :h2c :host "127.0.0.1" :port 0
                 :stream-handler
                 (lambda (request io)
                   (declare (ignore request))
                   (http-kit/http2:write-http2-stream-headers io :status 204)
                   (http-kit/http2:end-http2-stream io)))
                (make-http-server
                 :transport :h2c :host "127.0.0.1" :port 0
                 :handler (lambda (request)
                            (declare (ignore request))
                            (make-http-response :status 204)))))
          (connection nil))
      (unwind-protect
           (progn
             (start-http-server server)
             (ensure-true (plusp (http-server-port server)))
             (let* ((request (make-http-request
                              :method "GET"
                              :uri (format nil "http://127.0.0.1:~D/"
                                           (http-server-port server))))
                    (raw (open-http-tcp-stream request :timeout 5)))
               (setf connection (make-http2-connection :stream raw :close-stream #'close))
               (let ((response (send-http2-request-over-connection connection request :timeout 5)))
                 (ensure-equal 204 (http-response-status response))
                 (ensure-equal "HTTP/2" (http-response-protocol-version response)))))
        (when connection (close-http2-connection connection))
        (stop-http-server server)))))

#+sbcl
(deftest network-h2c-server-rejects-tls-options
  (dolist (options '((:certificate-chain (:certificate))
                     (:private-key :key)
                     (:ticket-key-store :store)))
    (let ((condition
            (handler-case
                (progn
                  (apply #'make-http-server
                         :transport :h2c :host "127.0.0.1" :port 0
                         :handler (lambda (request) (declare (ignore request)))
                         options)
                  nil)
              (http-server-error (error) error))))
      (ensure-true condition)
      (ensure-equal :unexpected-tls-credentials
                    (http-server-error-reason-code condition)))))

#+sbcl
(deftest network-h2c-server-rejects-handshake-timeout
  (dolist (timeout '(1 10 nil))
    (let ((condition
            (handler-case
                (progn
                  (make-http-server
                   :transport :h2c :host "127.0.0.1" :port 0
                   :handler (lambda (request) (declare (ignore request)))
                   :handshake-timeout timeout)
                  nil)
              (http-server-error (error) error))))
      (ensure-true condition)
      (ensure-equal :unexpected-tls-credentials
                    (http-server-error-reason-code condition)))))
