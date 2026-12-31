(in-package #:canvas-backend-html)

;;; The file a worker loads after js-bridge.js. The pathname is taken when the system is
;;; loaded: a world has no ASDF.
(bridge:register-js-module
 "html-canvas"
 :pathname (asdf:system-relative-pathname "canvas-backend-html" "js/html-canvas.js")
 :provides '("canvas.draw" "canvas.measure" "canvas.info" "canvas.resize" "canvas.pixels"
             "canvas.image" "canvas.releaseImage" "canvas.loadFont" "canvas.frame"))
