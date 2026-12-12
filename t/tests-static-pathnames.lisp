(in-package #:http-kit/test)

#+sbcl
(deftest static-native-pathnames
  (let* ((directory (merge-pathnames (format nil "http-static-native-~36R/" (random (expt 2 64)))
                                     (uiop:temporary-directory)))
         (nested (sb-ext:parse-native-namestring (concatenate (quote string) (namestring directory) "~alice/index.html")))
         (literal (sb-ext:parse-native-namestring (concatenate 'string (namestring directory) "*.txt"))))
    (unwind-protect
         (progn
           (ensure-directories-exist nested)
           (dolist (file (list nested literal))
             (with-open-file (stream file :direction :output :element-type '(unsigned-byte 8))
               (write-sequence #(65 66 67) stream)))
           (let ((handler (make-static-file-handler directory)))
             (dolist (case '(("/%5Babc" . 404) ("/~alice/index.html" . 200) ("/%2A.txt" . 200)))
               (let ((response (funcall handler (static-test-request "GET" (car case)))))
                 (ensure-equal (cdr case) (http-response-status response))
                 (when (= (cdr case) 200)
                   (ensure-equal #(65 66 67) (http-response-body response)))))))
      (when (probe-file directory) (uiop:delete-directory-tree directory :validate t)))))
