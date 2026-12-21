(in-package #:http-kit/test)

#+sbcl
(progn
(deftest http-server-close-error-wakes-concurrent-close
  (let* ((server (%https-listener-make-server))
         (stream (make-instance '%https-listener-close-error-stream :input (octets)))
         (connection (http-kit::%make-http-server-connection :raw-stream stream))
         (entered (sb-thread:make-semaphore))
         (allow-close (sb-thread:make-semaphore))
         (second-started (sb-thread:make-semaphore))
         (second-done (sb-thread:make-semaphore))
         (original-close (fdefinition 'http-kit/network::%network-close-accepted-stream))
         (first nil) (second nil))
    (unwind-protect
         (%https-listener-test-call-with-function-stubs
          (list (cons 'http-kit/network::%network-close-accepted-stream
                      (lambda (target &key (abort t))
                        (when (eq target stream)
                          (sb-thread:signal-semaphore entered)
                          (sb-thread:wait-on-semaphore allow-close :timeout 5))
                        (funcall original-close target :abort abort))))
          (lambda ()
            (setf first
                  (sb-thread:make-thread
                   (lambda ()
                     (http-kit::%http-server-close-connection-stream server connection))))
            (ensure-true (sb-thread:wait-on-semaphore entered :timeout 5))
            (setf second
                  (sb-thread:make-thread
                   (lambda ()
                     (sb-thread:signal-semaphore second-started)
                     (http-kit::%http-server-close-connection-stream server connection)
                     (sb-thread:signal-semaphore second-done))))
            (ensure-true (sb-thread:wait-on-semaphore second-started :timeout 5))
            (let ((waiting nil)
                  (snapshot-done (sb-thread:make-semaphore)))
              (loop repeat 100
                    until waiting
                    do (sb-thread:interrupt-thread
                        second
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
            (ensure-false (sb-thread:wait-on-semaphore second-done :timeout 0.05))
            (sb-thread:signal-semaphore allow-close)
            (ensure-true (sb-thread:wait-on-semaphore second-done :timeout 5))
            (sb-thread:join-thread first)
            (sb-thread:join-thread second)
            (setf first nil second nil)
            (ensure-equal 1 (%https-listener-close-error-count stream))
            (ensure-true (http-kit::%http-server-connection-closed-p connection))
            (ensure-equal :connection-close-failed
                          (http-server-error-reason-code (http-server-failure server)))))
      (sb-thread:signal-semaphore allow-close)
      (when first (sb-thread:join-thread first :timeout 5 :default nil))
      (when second (sb-thread:join-thread second :timeout 5 :default nil)))))
(deftest http-server-owned-stop-after-stream-close
  (let* ((server (%https-listener-make-server))
         (connection (http-kit::%make-http-server-connection :ownership :owned :closed-p t)))
    (setf (gethash connection (http-kit::http-server-connections server)) t
          (http-kit::http-server-connection-count server) 1)
    (http-kit::%http-server-force-close-connections server)
    (ensure-true (http-kit::%http-server-connection-closed-p connection))
    (http-kit::%http-server-release-connection server connection)
    (ensure-equal 0 (http-kit::http-server-connection-count server))))
(deftest http-server-does-not-rotate-ticket-store-after-stop
  (let* ((store (list :ticket-store))
         (wrapper (lambda (&rest arguments) (declare (ignore arguments)) nil))
         (server (http-kit::%make-http-server
                  :ticket-key-store store
                  :ticket-key-store-owned-p t
                  :ticket-key-rotation-deadline 0
                  :tls-wrapper wrapper
                  :shutdown-p t))
         (connection (http-kit::%make-http-server-connection)))
    (ensure-equal wrapper
                  (http-kit::%http-server-rotate-ticket-key-store-if-due
                   server connection))
    (ensure-equal store (http-kit::http-server-ticket-key-store server))
    (ensure-equal store
                  (http-kit::%http-server-connection-ticket-key-store connection))
    (ensure-equal 1 (gethash store (http-kit::http-server-ticket-key-store-users server)))))
)
