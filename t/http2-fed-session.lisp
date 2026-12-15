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
      (loop for octet across octets
            do (vector-push-extend octet (fed-session-input stream)))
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