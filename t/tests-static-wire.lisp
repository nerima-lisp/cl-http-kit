(in-package #:http-kit/test)

#+sbcl
(deftest static-head-wire
  (let* ((directory (merge-pathnames (format nil "http-static-wire-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (index (merge-pathnames "index.html" directory))
         (listener nil) (thread nil) (failure nil))
    (unwind-protect
         (progn
           (ensure-directories-exist index)
           (with-open-file (out index :direction :output :element-type '(unsigned-byte 8))
             (write-sequence #(65 66 67) out))
           (setf listener (open-http-tcp-listener :host "127.0.0.1" :port 0))
           (setf thread (sb-thread:make-thread
                         (lambda ()
                           (handler-case
                               (serve-http1-listener listener (make-static-file-handler directory)
                                                     :max-connections 1
                                                     :session-options (list :max-requests 1))
                             (error (condition) (setf failure condition))))))
           (let* ((request (make-http-request :method "HEAD"
                                              :uri (format nil "http://127.0.0.1:~D/"
                                                           (http-network-listener-port listener))))
                  (stream (open-http-tcp-stream request :timeout 5))
                  (wire (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
             (unwind-protect
                  (progn
                    (write-sequence (ascii "HEAD / HTTP/1.1|CRLF|Host: localhost|CRLF|Connection: close|CRLF||CRLF|") stream)
                    (finish-output stream)
                    (loop for byte = (read-byte stream nil nil) while byte do (vector-push-extend byte wire))
                    (let* ((text (octets-as-string wire))
                           (end (search (format nil "~C~C~C~C" #\Return #\Linefeed #\Return #\Linefeed) text)))
                      (ensure-true (search "HTTP/1.1 200" text))
                      (ensure-true (search "Content-Length: 3" text :test #'char-equal))
                      (ensure-true end)
                      (ensure-equal (+ end 4) (length text))))
               (close-http-tcp-stream stream)))
           (sb-thread:join-thread thread)
           (setf thread nil)
           (ensure-true (null failure)))
      (when listener (close-http-tcp-listener listener))
      (when thread (sb-thread:join-thread thread))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))
