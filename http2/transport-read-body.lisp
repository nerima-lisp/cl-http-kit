(in-package #:http-kit/http2)

(defun %h2-validate-response-stream-id (stream-id frame-type
                                        &optional (expected-stream-id 1))
  (cond
    ((zerop stream-id)
     (error 'http-kit:http-protocol-error
            :message "HTTP/2 response frame cannot use stream zero."
            :operation :http2-read
            :detail (list frame-type stream-id)))
    ((/= stream-id expected-stream-id)
     (error 'http-kit:http-unsupported-feature
            :message "This HTTP/2 transport received a response on an unexpected stream."
            :operation :http2-read
            :feature :http2-multiplexing
            :detail (list :expected-stream-id expected-stream-id
                          :stream-id stream-id
                           :frame-type frame-type)))))

(defun %h2-no-body-response-p (request-method status)
  (or (and (stringp request-method)
           (string= request-method "HEAD"))
      (member status '(204 205 304) :test #'=)))

(defun %h2-data-payload (frame)
  (let* ((payload (%h2-frame-payload frame))
         (flags (%h2-frame-flags frame))
         (start 0)
         (end (length payload)))
    (when (/= 0 (logand flags +http2-padded-flag+))
      (when (zerop end)
        (error 'http-kit:http-protocol-error
               :message "A padded HTTP/2 DATA frame has no pad length."
               :operation :http2-read
               :detail :missing-pad-length))
      (let ((padding-length (aref payload 0)))
        (incf start)
        (when (> padding-length (- end start))
          (error 'http-kit:http-protocol-error
                 :message "HTTP/2 DATA padding exceeds the payload."
                 :operation :http2-read
                 :detail padding-length))
        (decf end padding-length)))
    (subseq payload start end)))

(defun %h2-finish-request-response
    (status headers trailers body request-method
     &key (body-length (length body)))
  (%h2-finish-response status headers trailers body
                       :no-body (%h2-no-body-response-p request-method status)
                       :request-method request-method
                       :body-length body-length))

(defun %h2-process-headers-frame*
    (frame reader max-frame-size deadline clock-function max-header-bytes max-fields
     context status headers body body-length request-method expected-stream-id)
  (%h2-validate-response-stream-id (%h2-frame-stream-id frame)
                                   (%h2-frame-type frame)
                                   expected-stream-id)
  (multiple-value-bind (block end-stream)
      (%h2-read-header-block frame reader max-frame-size deadline clock-function
                             max-header-bytes expected-stream-id)
    (let ((fields (%h2-decode-header-block block context
                                       :max-header-bytes max-header-bytes
                                       :max-fields max-fields)))
      (if status
          (progn
            (unless end-stream
              (error 'http-kit:http-protocol-error
                     :message "HTTP/2 trailing HEADERS must end the stream."
                     :operation :http2-trailers
                     :detail :missing-end-stream))
            (values status headers
                    (%h2-finish-request-response
                     status headers (%h2-trailers fields) body request-method
                     :body-length body-length)))
          (multiple-value-bind (candidate-status candidate-headers)
              (%h2-status-and-headers fields)
            (if (< candidate-status 200)
                (progn
                  (when (http-kit:http-header-values
                         candidate-headers "content-length")
                    (error 'http-kit:http-invalid-header
                           :message "An informational HTTP/2 response cannot contain Content-Length."
                           :operation :http2-response
                           :name "content-length"
                           :reason :forbidden))
                  (when end-stream
                    (error 'http-kit:http-protocol-error
                           :message "An informational HTTP/2 response cannot end the stream."
                           :operation :http2-read
                           :detail candidate-status))
                  (values nil nil nil candidate-status candidate-headers))
                (values candidate-status candidate-headers
                        (when end-stream
                          (%h2-finish-request-response
                           candidate-status candidate-headers nil body
                            request-method :body-length body-length)))))))))

(defun %h2-process-headers-frame
    (frame reader max-frame-size deadline clock-function max-header-bytes
     context status headers body &rest arguments)
  "Process a response HEADERS frame in either supported call form.

The original internal helper accepted REQUEST-METHOD directly after BODY.
The streaming reader additionally supplies BODY-LENGTH so it can validate
Content-Length without rescanning a non-collecting response body."
  (cond
    ((= (length arguments) 1)
     (%h2-process-headers-frame*
      frame reader max-frame-size deadline clock-function max-header-bytes nil
      context status headers body (length body) (first arguments) 1))
    ((= (length arguments) 2)
     (%h2-process-headers-frame*
      frame reader max-frame-size deadline clock-function max-header-bytes nil
      context status headers body (first arguments) (second arguments) 1))
    ((= (length arguments) 3)
     (%h2-process-headers-frame*
      frame reader max-frame-size deadline clock-function max-header-bytes nil
      context status headers body (first arguments) (second arguments)
      (third arguments)))
    ((= (length arguments) 4)
     (%h2-process-headers-frame*
      frame reader max-frame-size deadline clock-function max-header-bytes
      (fourth arguments) context status headers body (first arguments)
      (second arguments) (third arguments)))
    (t
     (error 'http-kit:http-protocol-error
            :message "Invalid HTTP/2 HEADERS processing arguments."
            :operation :http2-read
            :detail arguments))))

(defun %h2-append-data-frame*
    (frame status body body-length request-method max-body-bytes
     on-body-chunk collect-body-p expected-stream-id
     &optional on-response-complete)
  (%h2-validate-response-stream-id (%h2-frame-stream-id frame)
                                   (%h2-frame-type frame)
                                   expected-stream-id)
  (unless status
    (error 'http-kit:http-protocol-error
           :message "HTTP/2 DATA arrived before final response HEADERS."
           :operation :http2-read
           :detail :data-before-headers))
  (when (and (%h2-no-body-response-p request-method status) (plusp (length (%h2-data-payload frame)))) (error 'http-kit:http-protocol-error
           :message "This HTTP/2 response cannot carry DATA."
           :operation :http2-read
           :detail (list request-method status)))
  (let* ((flow-controlled-length (length (%h2-frame-payload frame)))
         (payload (%h2-data-payload frame))
         (new-body-length (+ body-length (length payload)))
         (end-stream-p
           (/= 0 (logand (%h2-frame-flags frame)
                         +http2-end-stream-flag+))))
    (http-kit::%check-limit :body
                            new-body-length
                            max-body-bytes)
    (when collect-body-p
      (loop for octet across payload
            do (vector-push-extend octet body)))
    (when (and end-stream-p on-response-complete)
      ;; Record completion before user code can cancel the request.
      (funcall on-response-complete))
    (when (and on-body-chunk (plusp (array-total-size payload)))
      (funcall on-body-chunk payload))
    (values end-stream-p new-body-length flow-controlled-length)))

(defun %h2-append-data-frame (frame status body &rest arguments)
  "Append a DATA frame, accepting both the legacy and streaming call forms.

The legacy internal helper accepted REQUEST-METHOD and MAX-BODY-BYTES after
BODY.  The streaming form additionally supplies BODY-LENGTH, ON-BODY-CHUNK,
and COLLECT-BODY-P.  Keeping the adapter here lets older integrations use the
same framing checks while the response reader tracks flow-control bytes."
  (cond
    ((= (length arguments) 2)
     (apply #'%h2-append-data-frame*
            frame status body (length body)
            (first arguments) (second arguments) nil t (list 1)))
    ((= (length arguments) 5)
     (apply #'%h2-append-data-frame*
            frame status body
            (first arguments) (second arguments) (third arguments)
            (fourth arguments) (fifth arguments) (list 1)))
    ((= (length arguments) 6)
     (apply #'%h2-append-data-frame*
            frame status body
            (first arguments) (second arguments) (third arguments)
            (fourth arguments) (fifth arguments) (list (sixth arguments))))
    ((and (= (length arguments) 7)
          (or (null (seventh arguments))
              (functionp (seventh arguments))))
     (apply #'%h2-append-data-frame*
            frame status body
            (first arguments) (second arguments) (third arguments)
            (fourth arguments) (fifth arguments)
            (list (sixth arguments) (seventh arguments))))
    (t
     (error 'http-kit:http-protocol-error
            :message "Invalid HTTP/2 DATA append arguments."
            :operation :http2-read
            :detail arguments))))
