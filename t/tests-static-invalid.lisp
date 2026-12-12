(in-package #:http-kit/test)

#+sbcl
(deftest static-invalid-path-responses
  (let* ((directory (merge-pathnames (format nil "http-static-invalid-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (index (merge-pathnames "index.html" directory)))
    (unwind-protect
         (progn
           (ensure-directories-exist index)
           (let ((handler (make-static-file-handler directory)))
             (dolist (path (list "/%00" (format nil "/~C" #\Null) "/%" "/%2" "/%gg"))
               (let* ((request (static-test-request "GET" "/"))
                      (uri (http-message-kit::%request-uri request)))
                 (setf (http-message-kit::%uri-path uri) path)
                 (ensure-equal 400 (http-response-status (funcall handler request)))))))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))
