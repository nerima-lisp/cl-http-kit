(in-package #:http-kit)

(defvar *http-peer-address* nil)
(defvar *http-peer-port* nil)
(defun current-http-peer () (values *http-peer-address* *http-peer-port*))
(defun %request-target-value-p (target)
  (and (stringp target)
       (plusp (length target))
       (loop for character across target
             for code = (char-code character)
             always (and (>= code #x21)
                         (<= code #x7e)))))

