(in-package #:http-kit/test)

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
