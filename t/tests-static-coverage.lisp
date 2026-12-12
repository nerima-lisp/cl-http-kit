(in-package #:http-kit/test)

#+sbcl
(deftest static-malformed-and-outside-paths
  (let* ((directory (merge-pathnames (format nil "http-static-boundaries-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (root (merge-pathnames "root/" directory)))
    (unwind-protect
         (progn
           (ensure-directories-exist root)
           (uiop:run-program (list "ln" "-s" "/dev/null" (namestring (merge-pathnames "external" root))))
           (let ((handler (make-static-file-handler root)))
             (flet ((request-with-path (path)
                      (let ((request (static-test-request "GET" "/")))
                        (setf (http-message-kit::%uri-path (http-message-kit::%request-uri request)) path)
                        request)))
               (dolist (case '(("/%FF" . 400) ("relative" . 404) ("/external" . 404) ("/%2A" . 404) ("/%5Coutside" . 404)))
                 (ensure-equal (cdr case)
                               (http-response-status (funcall handler (request-with-path (car case)))))))))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))

#+sbcl
(deftest static-file-shrinks-during-read
  (let* ((directory (merge-pathnames (format nil "http-static-shrink-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (file (merge-pathnames "sample.txt" directory))
         (original (fdefinition 'file-length))
         (intercepted nil))
    (unwind-protect
         (progn
           (ensure-directories-exist file)
           (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
             (write-sequence #(65 66 67) out))
           (let ((handler (make-static-file-handler directory)))
             (sb-ext:without-package-locks
               (setf (fdefinition 'file-length)
                     (lambda (stream)
                       (let ((size (funcall original stream)))
                         (when (and (not intercepted) (equal (truename stream) (truename file)))
                           (setf intercepted t)
                           (with-open-file (out file :direction :output :if-exists :supersede
                                                     :element-type '(unsigned-byte 8))
                             (write-byte 65 out)))
                         size))))
             (let ((condition (handler-case
                                  (progn (funcall handler (static-test-request "GET" "/sample.txt")) nil)
                                (simple-error (caught) caught))))
               (ensure-true condition)
               (ensure-true (search "Static file changed while reading." (princ-to-string condition))))
             (ensure-true intercepted)))
      (sb-ext:without-package-locks (setf (fdefinition 'file-length) original))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))
