(in-package #:http-kit/network)

#+sbcl
(defparameter +static-content-types+
  '(("html" . "text/html; charset=utf-8") ("css" . "text/css; charset=utf-8")
    ("js" . "text/javascript; charset=utf-8") ("json" . "application/json")
    ("svg" . "image/svg+xml") ("xml" . "application/xml")
    ("txt" . "text/plain; charset=utf-8") ("org" . "text/plain; charset=utf-8")
    ("png" . "image/png") ("jpg" . "image/jpeg") ("gif" . "image/gif")
    ("webp" . "image/webp") ("ico" . "image/x-icon")
    ("woff2" . "font/woff2") ("pdf" . "application/pdf")))

#+sbcl
(defun %static-decode-path (path)
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (loop for i from 0 below (length path)
          for ch = (char path i)
          do (cond
               ((char= ch #\%)
                (when (>= (+ i 2) (length path))
                  (return-from %static-decode-path nil))
                (let ((a (digit-char-p (char path (1+ i)) 16))
                      (b (digit-char-p (char path (+ i 2)) 16)))
                  (unless (and a b (<= (char-code (char path (1+ i))) 127)
                               (<= (char-code (char path (+ i 2))) 127))
                    (return-from %static-decode-path nil))
                  (vector-push-extend (+ (* a 16) b) bytes)
                  (incf i 2)))
               (t (loop for byte across (sb-ext:string-to-octets (string ch) :external-format :utf-8)
                        do (vector-push-extend byte bytes)))))
    (when (find 0 bytes) (return-from %static-decode-path nil))
    (handler-case (sb-ext:octets-to-string bytes :external-format :utf-8)
      (sb-int:character-decoding-error () nil))))

#+sbcl
(defun %static-safe-path-p (path)
  (and (plusp (length path)) (char= (char path 0) #\/)
       (not (and (> (length path) 1)
                 (find (char path 1) '(#\/ #\\))))
       (not (member ".." (uiop:split-string path :separator '(#\/ #\\))
                    :test #'string=))))

#+sbcl
(defun %static-contained-p (root target)
  (let ((base (namestring root)) (name (namestring target)))
    (and (<= (length base) (length name))
         (string= base name :end2 (length base)))))

#+sbcl
(defun %static-response (status &optional headers body)
  (http-kit:make-http-response :status status :headers headers :body body))

#+sbcl
(defun make-static-file-handler (root &key (index-file "index.html") content-types)
  "Return a handler serving files under ROOT, resolving directories with INDEX-FILE."
  (unless (and (stringp index-file) (plusp (length index-file))
               (not (member index-file '("." "..") :test #'string=))
               (notany (lambda (ch) (find ch '(#\/ #\\ #\Null #\* #\?))) index-file))
    (error "INDEX-FILE must be a single file name."))
  (let ((base (truename (uiop:ensure-directory-pathname root))))
    (lambda (request)
      (let ((method (http-kit:http-request-method request))
            (path (%static-decode-path (http-kit:http-request-path request))))
        (cond
          ((null path) (%static-response 400))
          ((not (%static-safe-path-p path)) (%static-response 404))
          ((not (member method '("GET" "HEAD") :test #'string=))
           (%static-response 405 (list (http-kit:make-http-header "Allow" "GET, HEAD"))))
          (t
           (handler-case
               (let* ((relative (substitute #\/ #\\ (subseq path 1)))
                      (candidate (merge-pathnames relative base)))
                 (when (wild-pathname-p candidate)
                   (error (quote file-error) :pathname candidate))
                 (let* ((resolved (truename candidate))
                        (file (if (uiop:directory-pathname-p resolved)
                                  (truename (merge-pathnames index-file resolved))
                                  resolved)))
                   (if (or (not (%static-contained-p base file))
                           (uiop:directory-pathname-p file))
                       (%static-response 404)
                       (with-open-file (stream file :direction :input :element-type '(unsigned-byte 8))
                         (let* ((length (file-length stream))
                                (body (make-array length :element-type '(unsigned-byte 8)))
                                (type (pathname-type file)))
                           (unless (= length (read-sequence body stream))
                             (error "Static file changed while reading."))
                           (%static-response
                            200
                            (list (http-kit:make-http-header
                                   "Content-Type"
                                   (or (cdr (assoc type content-types :test #'equalp))
                                       (cdr (assoc type +static-content-types+ :test #'equalp))
                                       "application/octet-stream"))
                                  (http-kit:make-http-header "Content-Length" (write-to-string length)))
                            body))))))
             (file-error () (%static-response 404)))))))))

#-sbcl
(defun make-static-file-handler (root &key (index-file "index.html") content-types)
  (declare (ignore root index-file content-types))
  (%network-unsupported))
