(defpackage #:canvas-backend-html/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:html #:canvas-backend-html)
                    (#:canvas #:canvas-protocol)
                    (#:bridge #:js-bridge-protocol)
                    (#:json #:json-protocol)))
