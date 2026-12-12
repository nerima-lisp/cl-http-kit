(in-package #:http-kit/test)

#+sbcl
(deftest static-file-options-and-boundaries
  (let* ((directory (merge-pathnames (format nil "http-static-options-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (root (merge-pathnames "root/" directory))
         (outside (merge-pathnames "outside.txt" directory)))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "empty/" root))
           (dolist (file (list outside (merge-pathnames "custom.htm" root)
                               (merge-pathnames "file.unknown" root)
                               (merge-pathnames "file.txt" root)))
             (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
               (write-sequence #(65 66 67) out)))
           (dolist (index (list "" "." ".." "a/b" "a\\b" "*" "?" (string #\Null)))
             (signals error (make-static-file-handler root :index-file index)))
           (let ((handler (make-static-file-handler root :index-file "custom.htm"
                                                   :content-types '(("htm" . "text/custom")))))
             (flet ((response (path) (funcall handler (static-test-request "GET" path))))
               (let ((result (response "/")))
                 (ensure-equal 200 (http-response-status result))
                 (ensure-equal "text/custom" (http-header-value (http-response-headers result) "Content-Type")))
               (ensure-equal 404 (http-response-status (response (concatenate 'string "/" (namestring outside)))))
               (ensure-equal 404 (http-response-status (response "/empty")))
               (ensure-equal "application/octet-stream"
                             (http-header-value (http-response-headers (response "/file.unknown")) "Content-Type"))))
           (let* ((handler (make-static-file-handler root :content-types '(("txt" . "custom/type"))))
                  (result (funcall handler (static-test-request "GET" "/file.txt"))))
             (ensure-equal "custom/type" (http-header-value (http-response-headers result) "Content-Type"))))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))
