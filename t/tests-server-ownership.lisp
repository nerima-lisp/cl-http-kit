(in-package #:http-kit/test)

#+sbcl
(deftest http-server-owned-force-close-and-shutdown-failure
  (dolist (success-p '(t nil))
    (let* ((server (%https-listener-make-server))
           (stream (make-string-input-stream "connection"))
           (connection (http-kit::%make-http-server-connection
                        :raw-stream stream :ownership :owned))
           (shutdowns 0))
      (setf (gethash connection (http-kit::http-server-connections server)) t
            (http-kit::http-server-connection-count server) 1)
      (unwind-protect
           (%https-listener-test-call-with-function-stubs
            (list (cons 'http-kit/network::%network-shutdown-accepted-stream
                        (lambda (target &key reset-on-close)
                          (declare (ignore reset-on-close))
                          (ensure-equal stream target)
                          (incf shutdowns)
                          success-p)))
            (lambda ()
              (http-kit::%http-server-force-close-connections server)
              (http-kit::%http-server-force-close-connections server)
              (ensure-equal 1 shutdowns)
              (ensure-equal success-p (open-stream-p stream))
              (http-kit::%http-server-close-connection-stream server connection)
              (http-kit::%http-server-release-connection server connection)
              (ensure-false (open-stream-p stream))
              (ensure-equal 0 (http-kit::http-server-connection-count server))))
        (when (open-stream-p stream) (close stream))))))

#+sbcl
(deftest http-server-registered-force-close-waits-for-close-completion
  (let* ((accepted (sb-thread:make-semaphore))
         (allow-worker (sb-thread:make-semaphore))
         (close-started (sb-thread:make-semaphore))
         (allow-close (sb-thread:make-semaphore))
         (worker-started (sb-thread:make-semaphore))
         (stream nil) (client nil) (force-thread nil) (worker-thread nil) (close-count 0)
         (original-close (fdefinition 'http-kit/network::%network-close-accepted-stream))
         (original-run (fdefinition 'http-kit::%http-server-run-connection))
         (server (make-http-server
                  :transport :h2c :host "127.0.0.1" :port 0
                  :handler (lambda (request) (declare (ignore request))
                             (make-http-response :status 204))
                  :on-event (lambda (event)
                              (when (eq (getf event :type) :connection-accepted)
                                (sb-thread:signal-semaphore accepted)
                                (sb-thread:wait-on-semaphore allow-worker :timeout 5))))))
    (unwind-protect
         (%https-listener-test-call-with-function-stubs
          (list
           (cons 'http-kit/network::%network-close-accepted-stream
                 (lambda (target &key (abort t))
                   (when (eq target stream)
                     (incf close-count)
                     (sb-thread:signal-semaphore close-started)
                     (sb-thread:wait-on-semaphore allow-close :timeout 5))
                   (funcall original-close target :abort abort)))
           (cons 'http-kit::%http-server-run-connection
                 (lambda (target connection)
                   (when (eq target server)
                     (setf worker-thread sb-thread:*current-thread*)
                     (sb-thread:signal-semaphore worker-started))
                   (funcall original-run target connection))))
          (lambda ()
            (start-http-server server)
            (setf client (%https-listener-connect server))
            (ensure-true (sb-thread:wait-on-semaphore accepted :timeout 5))
            (setf stream
                  (http-kit::%with-http-server-lock (server)
                    (loop for connection being the hash-keys of
                          (http-kit::http-server-connections server)
                          return (http-kit::%http-server-connection-raw-stream connection))))
            (ensure-true stream)
            (setf force-thread
                  (sb-thread:make-thread
                   (lambda () (http-kit::%http-server-force-close-connections server))))
            (ensure-true (sb-thread:wait-on-semaphore close-started :timeout 5))
            (sb-thread:signal-semaphore allow-worker)
            (ensure-true (sb-thread:wait-on-semaphore worker-started :timeout 5))
            (let ((waiting nil)
                  (snapshot-done (sb-thread:make-semaphore)))
              (loop repeat 100
                    until waiting
                    do (sb-thread:interrupt-thread
                        worker-thread
                        (lambda ()
                          (let ((trace
                                  (with-output-to-string (output)
                                    (sb-debug:print-backtrace
                                     :stream output :from :interrupted-frame))))
                            (setf waiting (not (null (search "CONDITION-WAIT" trace)))))
                          (sb-thread:signal-semaphore snapshot-done)))
                       (ensure-true
                        (sb-thread:wait-on-semaphore snapshot-done :timeout 5))
                       (unless waiting (sleep 0.005)))
              (ensure-true waiting))
            (http-kit::%http-server-force-close-connections server)
            (ensure-equal 1 close-count)
            (ensure-true (open-stream-p stream))
            (ensure-equal 1 (%https-listener-connection-count server))
            (sb-thread:signal-semaphore allow-close)
            (sb-thread:join-thread force-thread)
            (setf force-thread nil)
            (%https-listener-wait (lambda () (zerop (%https-listener-connection-count server))))
            (ensure-false (open-stream-p stream))
            (ensure-equal 1 close-count)))
      (sb-thread:signal-semaphore allow-worker)
      (sb-thread:signal-semaphore allow-close)
      (when force-thread (sb-thread:join-thread force-thread :timeout 5 :default nil))
      (when client (close-http-tcp-stream client))
      (stop-http-server server :graceful-timeout 2))))
