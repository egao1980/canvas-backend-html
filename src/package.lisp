(defpackage #:canvas-backend-html
  (:use #:cl)
  (:local-nicknames (#:canvas #:canvas-protocol)
                    (#:bridge #:js-bridge-protocol))
  (:export
   ;; the renderer
   #:html-renderer
   #:make-html-renderer
   #:html-renderer-bridge
   #:encode-draw-list
   ;; the measurer
   #:html-measurer
   #:make-html-measurer
   #:html-measurer-bridge
   #:html-measurer-cache-limit
   #:measurer-cache-count
   #:clear-measurer-cache
   #:prime-measurer
   #:font-css
   ;; a canvas, by its name on the JavaScript side
   #:canvas-info
   #:resize-canvas
   #:canvas-pixels
   ;; images
   #:html-image
   #:make-html-image
   #:html-image-name
   #:html-image-width
   #:html-image-height
   #:release-html-image
   ;; fonts and frames
   #:load-font
   #:request-frame))
