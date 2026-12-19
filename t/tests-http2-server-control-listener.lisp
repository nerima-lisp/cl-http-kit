(in-package #:http-kit/test)

#+sbcl
(deftest http-server-http2-control-limit-validation
  (flet ((server (&rest options)
           (apply #'make-http-server :transport :h2c :host "127.0.0.1" :port 0
                  :handler (lambda (request) (declare (ignore request))
                             (make-http-response :status 204))
                  options)))
    (ensure-equal 100 (http-kit::http-server-http2-max-control-frames (server)))
    (dolist (limit '(0 1 3000))
      (ensure-equal limit (http-kit::http-server-http2-max-control-frames
                           (server :http2-max-control-frames limit))))
    (dolist (limit '(-1 nil 1.5 "10"))
      (let ((condition (handler-case (progn (server :http2-max-control-frames limit) nil)
                         (http-server-error (error) error))))
        (ensure-true condition)
        (ensure-equal :invalid-limit (http-server-error-reason-code condition))))))

#+sbcl
(deftest http-server-http2-control-limit-reaches-session
  (flet ((run-session (options)
           (let* ((input (concatenate-octets
                          (h2-preface) (h2-frame 4 0 0 (octets))
                          (h2-frame 6 0 0 (octets 1 2 3 4 5 6 7 8))
                          (h2-frame 6 0 0 (octets 9 10 11 12 13 14 15 16))))
                  (stream (make-instance 'binary-session-stream :input input))
                  (server (apply #'make-http-server
                                 :transport :h2c :host "127.0.0.1" :port 0
                                 :handler (lambda (request) (declare (ignore request))
                                            (make-http-response :status 204)) options))
                  (condition (progn
                               (setf (http-kit::http-server-state server) :running)
                               (handler-case
                                 (progn (http-kit::%http-server-serve-session
                                         server (http-kit::%make-http-server-connection)
                                         stream :http2 (list nil)) nil)
                                 (http-protocol-error (error) error)))))
             (values condition (server-output-frames (binary-session-output stream))))))
    (dolist (options '((:http2-max-control-frames 0) (:http2-max-control-frames 2)))
      (multiple-value-bind (condition frames) (run-session options)
        (ensure-true condition)
        (let ((goaway (find 7 frames :key #'http-kit/http2::%h2-frame-type)))
          (ensure-true goaway)
          (ensure-equal 11 (http-kit/http2::%h2-u32
                            (http-kit/http2::%h2-frame-payload goaway) 4)))))
    (dolist (options '(nil (:http2-max-control-frames 3)))
      (multiple-value-bind (condition frames) (run-session options)
        (declare (ignore condition))
        (ensure-false (find 7 frames :key #'http-kit/http2::%h2-frame-type))
        (ensure-equal 2 (count-if (lambda (frame)
                                   (and (= 6 (http-kit/http2::%h2-frame-type frame))
                                        (= 1 (http-kit/http2::%h2-frame-flags frame))))
                                 frames))))))
