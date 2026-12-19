(in-package #:http-kit/test)

#+sbcl
(progn
  (defclass fed-session-stream
      (sb-gray:fundamental-binary-input-stream
       sb-gray:fundamental-binary-output-stream)
    ((lock
      :initform (sb-thread:make-mutex :name "fed session stream")
      :reader fed-session-lock)
     (condition
      :initform (sb-thread:make-waitqueue :name "fed session stream")
      :reader fed-session-condition)
     (input
      :initform (make-array 0
                            :element-type '(unsigned-byte 8)
                            :adjustable t
                            :fill-pointer 0)
      :reader fed-session-input)
     (input-position
      :initform 0
      :accessor fed-session-input-position)
     (input-closed-p
      :initform nil
      :accessor fed-session-input-closed-p)
     (output
      :initform (make-array 0
                            :element-type '(unsigned-byte 8)
                            :adjustable t
                            :fill-pointer 0)
      :reader fed-session-output)))

  (defmethod sb-gray:stream-read-sequence
      ((stream fed-session-stream) sequence &optional (start 0) end)
    (let ((end (or end (length sequence))))
      (sb-thread:with-mutex ((fed-session-lock stream))
        (loop
          (let ((available
                  (- (length (fed-session-input stream))
                     (fed-session-input-position stream))))
            (when (plusp available)
              (let ((take (min (- end start) available)))
                (replace sequence (fed-session-input stream)
                         :start1 start :end1 (+ start take)
                         :start2 (fed-session-input-position stream)
                         :end2 (+ (fed-session-input-position stream) take))
                (incf (fed-session-input-position stream) take)
                (when (= (fed-session-input-position stream) (length (fed-session-input stream)))
                  (setf (fill-pointer (fed-session-input stream)) 0
                        (fed-session-input-position stream) 0))
                (return-from sb-gray:stream-read-sequence (+ start take))))
            (when (fed-session-input-closed-p stream)
              (return-from sb-gray:stream-read-sequence start))
            (sb-thread:condition-wait
             (fed-session-condition stream)
             (fed-session-lock stream)))))))

  (defmethod sb-gray:stream-write-sequence
      ((stream fed-session-stream) sequence &optional (start 0) end)
    (let ((end (or end (length sequence))))
      (sb-thread:with-mutex ((fed-session-lock stream))
        (let ((output (fed-session-output stream)))
          (loop for index from start below end
                do (vector-push-extend (aref sequence index) output)))
        (sb-thread:condition-broadcast (fed-session-condition stream))))
    sequence)

  (defmethod sb-gray:stream-finish-output ((stream fed-session-stream))
    (declare (ignore stream))
    nil)

  (defun fed-session-feed (stream octets)
    (sb-thread:with-mutex ((fed-session-lock stream))
      (let* ((input (fed-session-input stream))
             (start (length input))
             (end (+ start (length octets))))
        (when (> end (array-total-size input))
          (adjust-array input (max end (* 2 (array-total-size input)))))
        (setf (fill-pointer input) end)
        (replace input octets :start1 start))
      (sb-thread:condition-broadcast (fed-session-condition stream)))
    stream)

  (defun fed-session-close-input (stream)
    (sb-thread:with-mutex ((fed-session-lock stream))
      (setf (fed-session-input-closed-p stream) t)
      (sb-thread:condition-broadcast (fed-session-condition stream)))
    stream)

  (defun fed-session-output-snapshot (stream)
    (sb-thread:with-mutex ((fed-session-lock stream))
      (copy-seq (fed-session-output stream))))

  (defun fed-session-wait (stream predicate)
    (sb-thread:with-mutex ((fed-session-lock stream))
      (loop until (funcall predicate (fed-session-output stream))
            do (sb-thread:condition-wait
                (fed-session-condition stream)
                (fed-session-lock stream))))
    stream)
)

#+sbcl
(progn
  (defclass streaming-tls-pipe (fed-session-stream) ((peer :initform nil :accessor streaming-tls-peer)))
  (defmethod sb-gray:stream-write-sequence ((stream streaming-tls-pipe) bytes &optional (start 0) end)
    (fed-session-feed (streaming-tls-peer stream) (subseq bytes start (or end (length bytes))))
    bytes)
  (defmethod sb-gray:stream-listen ((stream streaming-tls-pipe))
    (sb-thread:with-mutex ((fed-session-lock stream))
      (< (fed-session-input-position stream) (length (fed-session-input stream)))))
  (defmethod sb-gray:stream-read-byte ((stream streaming-tls-pipe))
    (let ((byte (make-array 1 :element-type '(unsigned-byte 8))))
      (if (= 1 (sb-gray:stream-read-sequence stream byte 0 1)) (aref byte 0) :eof))))

#+sbcl
(progn
  (defun streaming-output-frames (stream)
    (server-output-frames (fed-session-output-snapshot stream)))

  (defun streaming-output-count (stream type &optional stream-id)
    (count-if (lambda (frame)
                (and (= (http-kit/http2::%h2-frame-type frame) type)
                     (or (null stream-id)
                         (= (http-kit/http2::%h2-frame-stream-id frame)
                            stream-id))))
              (streaming-output-frames stream)))

  (defun streaming-output-has-frame-p
      (stream type &key stream-id (flags nil flags-supplied-p))
    (some (lambda (frame)
            (and (= (http-kit/http2::%h2-frame-type frame) type)
                 (or (null stream-id)
                     (= (http-kit/http2::%h2-frame-stream-id frame) stream-id))
                 (or (not flags-supplied-p)
                     (= (http-kit/http2::%h2-frame-flags frame) flags))))
          (streaming-output-frames stream)))

  (defun wait-for-streaming-state (lock waitqueue predicate)
    (sb-thread:with-mutex (lock)
      (loop until (funcall predicate)
            do (sb-thread:condition-wait waitqueue lock)))
    nil)

  (defun start-streaming-session (stream handler &rest options)
    (let ((outcome (list nil nil)))
      (values
       (sb-thread:make-thread
        (lambda ()
          (handler-case
              (multiple-value-bind (count reason)
                  (apply #'http-kit/http2:serve-http2-session
                         stream nil
                         :stream-handler handler
                         :close-stream nil
                         options)
                (setf (car outcome) count
                      (second outcome) reason))
            (error (condition)
              (setf (second outcome) condition)))))
       outcome)))

  (defun stream-request-headers-block (&optional (end-stream-p nil))
    (h2-frame 1 (if end-stream-p 5 4) 1
              (h2-header-block
               (cons ":method" "POST")
               (cons ":scheme" "https")
               (cons ":authority" "example.com")
               (cons ":path" "/stream"))))
)