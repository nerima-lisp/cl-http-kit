(in-package #:asdf-user)

(asdf:defsystem "cl-http-kit"
  :description "A portable, binary-safe HTTP client substrate."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ((:version "cl-http-message-kit" "2.0.1"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "model-declarations")
               (:file "status-reasons")
               (:file "defaults")
               (:file "utilities")
               (:file "control-macros")
               (:file "model-summary-support")
               (:file "utilities-number")
               (:file "uri")
               (:file "header-data")
               (:file "headers")
               (:file "model")
               (:file "model-request-summary")
               (:file "model-response-summary")
               (:file "http1-serialize-support")
               (:file "http1-serialize")
               (:file "http1-source")
               (:file "http1-response-headers")
               (:file "http1-response-body")
               (:file "http1-response-parse")
               (:file "http1-parse")
               (:file "http1-server")
               (:file "transport-declarations")
               (:file "transport")
               (:file "recording-data")
               (:file "recording-transport"))
  :in-order-to ((test-op (test-op "cl-http-kit/test"))))

(asdf:defsystem "cl-http-kit/observability"
  :description "Optional cl-observability-kit metrics for cl-http-kit."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit" "cl-observability-kit")
  :pathname "src"
  :serial t
  :components ((:file "observability-package")
               (:file "observability-declarations")
               (:file "observability")))

(asdf:defsystem "cl-http-kit/http2"
  :description "The optional HTTP/2 transport for cl-http-kit."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit")
  :pathname "http2"
  :serial t
  :components ((:file "package")
               (:file "hpack-data")
               (:file "hpack-huffman-declarations")
               (:file "hpack-huffman")
               (:file "hpack-huffman-data")
               (:file "hpack")
               (:file "frame-data")
               (:file "frames")
               (:file "transport-declarations")
               (:file "transport-core")
               (:file "transport-data")
               (:file "transport-headers")
               (:file "transport-request")
               (:file "transport-write")
               (:file "transport-read-headers")
               (:file "transport-read-body")
               (:file "transport-read-response")
               (:file "transport-connection")
               (:file "transport-streaming-client")
               (:file "transport-manager")
               (:file "transport-server")
               (:file "server-body-queue")))

(asdf:defsystem "cl-http-kit/client"
  :description "The high-level HTTP client policies and request orchestration layer."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit" "cl-http-kit/http2" "cl-codec-kit" "cl-deflate-kit")
  :pathname "client"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "data")
               (:file "protocol")
               (:file "form")
               (:file "multipart")
               (:file "uri")
               (:file "date")
               (:file "auth")
               (:file "cookies")
               (:file "cache")
               (:file "proxy")
               (:file "proxy-transport")
               (:file "connection")
               (:file "content-coding")
               (:file "client")))

(asdf:defsystem "cl-http-kit/network"
  :description "Optional native TCP and DNS boundary for cl-http-kit."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit")
  :pathname "network"
  :serial t
  :components ((:file "package")
               (:file "socket")
               (:file "static")))

(asdf:defsystem "cl-http-kit/tls"
  :description "Optional cl-tls-kit TLS integration for cl-http-kit network streams."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit/network" "cl-http-kit/http2"
               (:version "cl-tls-kit" "0.5.2")
               "cl-crypto-kit")
  :pathname "network"
  :serial t
  :components ((:file "tls")
               (:file "server")))

(asdf:defsystem "cl-http-kit/http3"
  :description "Optional HTTP/3 framing, QPACK, and injected QUIC transport boundary."
  :author "nerima-lisp"
  :license "MIT"
  :version "0.7.2"
  :depends-on ("cl-http-kit" (:version "cl-quic-kit" "0.2.6"))
  :pathname "http3"
  :serial t
  :components ((:file "package")
               (:file "varint")
               (:file "frames")
               (:file "transport")
               (:file "quic-adapter")))

(asdf:defsystem "cl-http-kit/test-core"
  :description "Core tests for cl-http-kit without optional transport or client subsystems."
  :version "0.7.2"
  :depends-on ("cl-http-kit"
               (:version "cl-weave" "1.5.0"))
  :pathname "t"
  :serial t
  :components ((:file "package-core")
               (:file "support-core")
               (:file "tests-utilities-boundaries")
               (:file "tests-model-header-boundaries")
               (:file "tests-model-contracts")
               (:file "tests-p4a-message-model-contracts")
               (:file "tests-stream-transport")
               (:file "tests-transport-cps-core")
               (:file "tests-core")
               (:file "tests-uri-boundaries")
               (:file "tests-http1-boundaries")
               (:file "tests-http1-parse-boundaries")
               (:file "tests-http1-server-support")
               (:file "tests-http1-server-request-boundaries")
               (:file "tests-http1-server-response-boundaries")
               (:file "tests-http1-server-session-boundaries")
               (:file "tests-http1-server-stream-boundaries")
               (:file "tests-properties")
               (:file "runner-core"))
  :perform (asdf:test-op (op c)
             (declare (ignore op c))
             (uiop:symbol-call "HTTP-KIT/TEST-CORE" "RUN-TESTS")))

(asdf:defsystem "cl-http-kit/test"
  :description "Tests for cl-http-kit and its optional protocol and network systems."
  :version "0.7.2"
  :depends-on ("cl-http-kit/test-core"
               "cl-http-kit/client"
               "cl-http-kit/http2"
               "cl-http-kit/http3"
               "cl-http-kit/network"
               "cl-http-kit/tls"
               "cl-http-kit/observability"
               (:version "cl-weave" "1.5.0")
               "cl-tls-kit/test-support"
               "cl-http-message-kit/test-support")
  :pathname "t"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "tests-transport-cps")
               (:file "tests-observability")
               (:file "tests-http1-server-boundaries")
               (:file "tests-core-runtime-contract-boundaries")
               (:file "tests-boundaries")
               (:file "tests-http2-control-frame-boundaries")
               (:file "tests-http2-request-wire-boundaries")
               (:file "tests-http2-transport-settings-boundaries")
               (:file "tests-http2-frame-wire-boundaries")
               (:file "tests-http2-header-errors")
               (:file "tests-http2-response-errors")
               (:file "tests-http2-read-errors")
               (:file "tests-http2-open-stream")
               (:file "tests-http2-response-boundaries")
               (:file "tests-http2-frame-boundaries")
               (:file "tests-http2-failure-boundaries")
               (:file "tests-http2-manager")
               (:file "tests-http2-server")
               (:file "http2-fed-session")
               (:file "tests-http2-streaming-server")
               (:file "tests-http2-streaming-client")
               (:file "tests-http2-server-queue")
               (:file "tests-http2-coverage-boundaries")
               (:file "tests-http2-public-contract-boundaries")
               (:file "tests-hpack-boundaries")
               (:file "tests-http3")
               (:file "tests-http3-coverage-boundaries")
               (:file "tests-http3-server-coverage-boundaries")
               (:file "tests-http3-codec-coverage-boundaries")
               (:file "tests-http3-adapter-contract-boundaries")
               (:file "tests-http3-quic-adapter-contract")
               (:file "tests-http3-peer-settings")
               (:file "tests-client")
               (:file "tests-client-contract-boundaries")
               (:file "tests-multipart-boundaries")
               (:file "tests-cache-boundaries")
               (:file "tests-cookie-boundaries")
               (:file "tests-client-content-coding")
               (:file "tests-e2e-https")
               (:file "tests-e2e-http2")
               (:file "tests-e2e-auth")
               (:file "tests-e2e-proxy")
               (:file "tests-client-p6")
               (:file "tests-runtime-coverage-boundaries")
               (:file "tests-network")
               (:file "tests-network-h2c-server")
               (:file "tests-http2-server-control-listener")
               (:file "tests-static")
               (:file "tests-static-invalid")
               (:file "tests-static-coverage")
               (:file "tests-static-pathnames")
               (:file "tests-static-unsupported")
               (:file "tests-static-options")
               (:file "tests-static-wire")
               (:file "tests-network-tls-contract-boundaries")
               (:file "tests-network-tls-server")
               (:file "tests-https-listener")
               (:file "tests-https-listener-coverage")
               (:file "tests-https-listener-shutdown-coverage")
               (:file "tests-server-ownership")
               (:file "tests-server-ownership-errors")
               (:file "runner"))
  :perform (asdf:test-op (op c)
             (declare (ignore op c))
             (uiop:symbol-call "HTTP-KIT/TEST" "RUN-TESTS")))
(asdf:defsystem "cl-http-kit/coverage-tools"
  :description "Coverage tooling helpers for cl-http-kit."
  :version "0.7.2"
  :depends-on ("cl-http-kit")
  :pathname "scripts"
  :serial t
  :components ((:file "coverage-normalization")
               (:file "coverage-child-merge")))
