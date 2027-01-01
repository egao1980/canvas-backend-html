(defsystem "canvas-backend-html"
  :version "0.2.0"
  :description "canvas-protocol draw lists on an HTML canvas, from a Lisp image in a web worker: a renderer that sends one batch a picture over js-bridge-protocol, a measurer on the browser's measureText, and their JavaScript half"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "canvas-protocol" "0.22.0")
               (:version "js-bridge-protocol" "0.2.0"))
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "encode")
                             (:file "measurer")
                             (:file "renderer")
                             (:file "canvas")
                             (:file "modules")))
               ;; The file of the registered JavaScript module.
               (:module "js"
                :components ((:static-file "html-canvas.js"))))
  :in-order-to ((test-op (test-op "canvas-backend-html/tests"))))

(defsystem "canvas-backend-html/tests"
  :depends-on ("canvas-backend-html"
               (:version "json-protocol" "0.22.0")
               (:version "cl-stack-unicode" "0.1.3")
               (:version "rove" "0.16.4"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "encode-test")
               (:file "measurer-test")
               (:file "renderer-test")
               (:file "canvas-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
