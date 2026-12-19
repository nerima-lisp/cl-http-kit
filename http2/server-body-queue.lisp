(in-package #:http-kit/http2)

(defstruct http2-stream-io reader headers data end reset (cancelled (lambda () nil)) (bytes-read 0))

(defun read-http2-stream-chunk (stream &key max-body-bytes)
  (unless (or (null max-body-bytes) (and (integerp max-body-bytes) (not (minusp max-body-bytes))))
    (error (quote http-kit:http-protocol-error) :message "Invalid stream body limit" :operation :http2-server :detail max-body-bytes))
  (let ((chunk (funcall (http2-stream-io-reader stream))))
    (unless (eq chunk :end)
      (incf (http2-stream-io-bytes-read stream) (length chunk))
      (http-kit::%check-limit :body (http2-stream-io-bytes-read stream) max-body-bytes :operation :http2-server))
    chunk))

(defun write-http2-stream-headers (stream &key (status 200) headers end-stream-p)
  (funcall (http2-stream-io-headers stream) status headers end-stream-p))

(defun http2-stream-cancelled-p (stream)
  (funcall (http2-stream-io-cancelled stream)))

(defun write-http2-stream-data (stream data)
  (funcall (http2-stream-io-data stream) data))

(defun end-http2-stream (stream &key trailers)
  (funcall (http2-stream-io-end stream) trailers))
(defun reset-http2-stream (stream error-code)
  (unless (typep error-code (quote (unsigned-byte 32)))
    (error (quote http-kit:http-protocol-error) :message "Invalid HTTP/2 reset code"
           :operation :http2-server :detail error-code))
  (funcall (http2-stream-io-reset stream) error-code))

#+sbcl
(defstruct (%h2-server-body-queue
             (:constructor %make-h2-server-body-queue (credit-function &optional (wait-function (function sb-thread:condition-wait)))))
  (lock (sb-thread:make-mutex :name "HTTP/2 server body"))
  (ready (sb-thread:make-waitqueue :name "HTTP/2 server body ready"))
  (chunks nil)
  (tail nil)
  (buffered 0)
  (ended-p nil)
  credit-function
  wait-function)

#+sbcl
(defun %h2-server-body-queue-push (queue chunk)
  (sb-thread:with-mutex ((%h2-server-body-queue-lock queue))
    (when (or (%h2-server-body-queue-ended-p queue)
              (> (+ (%h2-server-body-queue-buffered queue) (length chunk))
                 +http2-default-window-size+))
      (%h2-server-error "HTTP/2 request body exceeds its receive window" queue))
    (let ((cell (list chunk)))
      (if (%h2-server-body-queue-tail queue)
          (setf (cdr (%h2-server-body-queue-tail queue)) cell)
          (setf (%h2-server-body-queue-chunks queue) cell))
      (setf (%h2-server-body-queue-tail queue) cell)
      (incf (%h2-server-body-queue-buffered queue) (length chunk))
      (sb-thread:condition-notify (%h2-server-body-queue-ready queue))))
  nil)

#+sbcl
(defun %h2-server-body-queue-end (queue &optional (reason t))
  (sb-thread:with-mutex ((%h2-server-body-queue-lock queue))
    (unless (and (eq reason t) (typep (%h2-server-body-queue-ended-p queue) (quote error)))
      (setf (%h2-server-body-queue-ended-p queue) reason))
    (sb-thread:condition-broadcast (%h2-server-body-queue-ready queue)))
  nil)

#+sbcl
(defun %h2-server-body-queue-read (queue)
  (let ((chunk
          (sb-thread:with-mutex ((%h2-server-body-queue-lock queue))
            (loop until (or (%h2-server-body-queue-chunks queue)
                            (%h2-server-body-queue-ended-p queue))
                  do (funcall (%h2-server-body-queue-wait-function queue)
                      (%h2-server-body-queue-ready queue)
                      (%h2-server-body-queue-lock queue)))
            (when (typep (%h2-server-body-queue-ended-p queue) (quote error))
              (error (%h2-server-body-queue-ended-p queue)))
            (when (%h2-server-body-queue-chunks queue)
              (let ((value (pop (%h2-server-body-queue-chunks queue))))
                (unless (%h2-server-body-queue-chunks queue)
                  (setf (%h2-server-body-queue-tail queue) nil))
                (decf (%h2-server-body-queue-buffered queue) (length value))
                value)))))
    (if chunk
        (progn
          (funcall (%h2-server-body-queue-credit-function queue) (length chunk))
          chunk)
        :end)))
