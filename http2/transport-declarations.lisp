(in-package #:http-kit/http2)

(defstruct (http2-client
             (:conc-name %http2-)
             (:constructor %make-http2-client
                 (&key exchange open-stream connection close-stream
                       max-frame-size max-header-bytes max-fields max-body-bytes
                       clock-function max-control-frames max-control-window)))
  (exchange nil)
  (open-stream nil)
  (connection nil)
  (close-stream #'close)
  (max-frame-size nil)
  (max-header-bytes nil)
  (max-fields 256)
  (max-body-bytes nil)
  (clock-function nil)
  (max-control-frames 100)
  (max-control-window 1.0d0)
  (control-frame-times nil))
(progn
  (defparameter *h2-max-peer-hpack-table-size* +hpack-default-table-size+)
  (defconstant +http2-default-hpack-max-field-count+ 256)
  (defconstant +http2-default-hpack-max-header-bytes+ 65536))

(defstruct (http2-connection
             (:conc-name %http2-connection-)
             (:constructor %make-http2-connection
                 (&key stream close-stream max-frame-size max-header-bytes max-fields
                       max-concurrent-streams max-body-bytes clock-function hpack-context
                       next-stream-id peer-max-frame-size peer-max-table-size
                       peer-max-concurrent-streams peer-max-header-list-size
                       peer-initial-window-size peer-enable-connect-protocol-p
                       peer-connection-window-size
                       peer-stream-windows session-started-p scheduler-reader
                       goaway-last-stream-id closed-p max-control-frames
                       max-control-window max-pending-information-callbacks
                       control-frame-times batch-flow-control-p)))
  stream
  (close-stream #'close)
  max-frame-size
  max-header-bytes
  (max-fields 256)
  (max-concurrent-streams 100)
  max-body-bytes
  clock-function
  (hpack-context nil)
  (next-stream-id 1)
  (peer-max-frame-size +http2-default-max-frame-size+)
  (peer-max-table-size +hpack-default-table-size+)
  (peer-max-concurrent-streams nil)
  (peer-max-header-list-size nil)
  (peer-initial-window-size +http2-default-window-size+)
  (peer-enable-connect-protocol-p nil)
  (peer-connection-window-size +http2-default-window-size+)
  (peer-stream-windows nil)
  (session-started-p nil)
  (session-start-state :not-started)
  (scheduler-reader nil)
  (scheduler-header-block-state nil)
  (scheduler-write-queue nil)
  (scheduler-write-queue-tail nil)
  (goaway-last-stream-id nil)
  (local-goaway-last-stream-id nil)
  (draining-p nil)
  (closed-p nil)
  (max-control-frames 100)
  (max-control-window 1.0d0)
  (max-pending-information-callbacks 16)
  (control-frame-times nil)
  #+sbcl (scheduler-lock (sb-thread:make-mutex :name "HTTP/2 scheduler"))
  #-sbcl (scheduler-lock nil)
  #+sbcl (writer-lock (sb-thread:make-mutex :name "HTTP/2 writer"))
  #-sbcl (writer-lock nil)
  #+sbcl (close-lock (sb-thread:make-mutex :name "HTTP/2 close"))
  #-sbcl (close-lock nil)
  #+sbcl (scheduler-condition (sb-thread:make-waitqueue))
  #-sbcl (scheduler-condition nil)
  (scheduler-reader-active-p nil)
  (scheduler-first-peer-frame-p t)
  (scheduler-last-opened-stream-id 0)
  (scheduler-ping-waiters nil)
  (scheduler-entries nil)
  (batch-flow-control-p nil)
  (pending-connection-credit 0)
  #+sbcl (credit-lock (sb-thread:make-mutex :name "HTTP/2 flow credit")))

(defun http2-connection-open-p (connection)
  (and (http2-connection-p connection)
       (not (%http2-connection-closed-p connection))))

(defun http2-connection-session-started-p (connection)
  (and (http2-connection-p connection)
       (%http2-connection-session-started-p connection)))

(defun http2-connection-peer-max-frame-size (connection)
  (when (http2-connection-p connection)
    (%http2-connection-peer-max-frame-size connection)))

(defun http2-connection-peer-max-table-size (connection)
  (when (http2-connection-p connection)
    (%http2-connection-peer-max-table-size connection)))

(defun http2-connection-peer-initial-window-size (connection)
  (when (http2-connection-p connection)
    (%http2-connection-peer-initial-window-size connection)))

(defun http2-connection-peer-connection-window-size (connection)
  (when (http2-connection-p connection)
    (%http2-connection-peer-connection-window-size connection)))

(defun http2-connection-goaway-last-stream-id (connection)
  (when (http2-connection-p connection)
    (%http2-connection-goaway-last-stream-id connection)))

(defun http2-connection-local-goaway-last-stream-id (connection)
  (when (http2-connection-p connection)
    (%http2-connection-local-goaway-last-stream-id connection)))

(defun http2-connection-draining-p (connection)
  (and (http2-connection-p connection)
       (%http2-connection-draining-p connection)))
