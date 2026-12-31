;;;; renderer.lisp -- canvas-protocol's renderer on an HTML canvas: the draw list goes to the
;;;; JavaScript function canvas.draw as one batch, and js/html-canvas.js draws it on the 2D
;;;; context of the canvas with that name.

(in-package #:canvas-backend-html)

(defclass html-image ()
  ((name :initarg :name :reader html-image-name
         :documentation "What the JavaScript side knows the image by.")
   (width :initarg :width :reader html-image-width)
   (height :initarg :height :reader html-image-height))
  (:documentation "An image that the JavaScript side holds: the source of a draw list's :IMAGE
for this renderer (MAKE-HTML-IMAGE)."))

(defclass html-renderer (canvas:draw-renderer)
  ((bridge :initarg :bridge :initform nil :reader html-renderer-bridge
           :documentation "The bridge to the JavaScript side, or NIL for *JS-BRIDGE* at each call.")
   (measurer :initarg :measurer :reader canvas:renderer-measurer))
  (:documentation "Draws a draw list on an HTML canvas. The target of RENDER-DRAW-LIST is the
name the JavaScript side has the canvas under (htmlCanvas.attach)."))

(defun make-html-renderer (&key bridge measurer)
  "An HTML-RENDERER on BRIDGE (default: *JS-BRIDGE* at each call). MEASURER is its text
measurer; the default is a new HTML-MEASURER on the same bridge."
  (make-instance 'html-renderer
                 :bridge bridge
                 :measurer (or measurer (make-html-measurer :bridge bridge))))

(defmethod canvas:renderer-operation-unsupported-feature ((renderer html-renderer) operation)
  (case (first operation)
    (:image (unless (typep (second operation) 'html-image) :image))
    ;; the measurer cannot break such a text into lines
    (:text (when (eq :rtl (getf (fifth operation) :direction)) :text))
    (t (call-next-method))))

(defun %prime-texts (measurer operations)
  "Measure the texts of OPERATIONS that MEASURER does not have, one call of JavaScript a font."
  (let ((by-font '()))
    (dolist (operation operations)
      (when (eq :text (first operation))
        (destructuring-bind (string x y style width) (rest operation)
          (declare (ignore x y width))
          (let ((entry (or (assoc style by-font :test #'equal)
                           (first (push (list style) by-font)))))
            (push string (rest entry))))))
    (loop for (style . strings) in by-font
          do (prime-measurer measurer strings style))))

(defun encode-draw-list (renderer draw-list)
  "DRAW-LIST as the batch that the JavaScript function canvas.draw takes: a vector of
operations, for json-protocol. What RENDERER cannot draw goes through RENDER-UNSUPPORTED
first. -> (values batch resolved-draw-list)"
  (let ((resolved (canvas:resolve-draw-list renderer draw-list))
        (measurer (canvas:renderer-measurer renderer)))
    (when (typep measurer 'html-measurer)
      (%prime-texts measurer resolved))
    (values (map 'vector (lambda (operation) (%operation measurer operation)) resolved)
            resolved)))

(defmethod canvas:render-draw-list ((renderer html-renderer) draw-list target
                                    &key (scale 1) (clear t))
  "Draw DRAW-LIST on the canvas named TARGET, SCALE pixels a unit, after clearing it unless
CLEAR is NIL. -> the draw list as it was drawn"
  (check-type target string)
  (check-type scale (real (0)))
  (multiple-value-bind (batch resolved) (encode-draw-list renderer draw-list)
    (%js (html-renderer-bridge renderer) "canvas.draw"
         (%object "canvas" target "scale" (if (integerp scale) scale (float scale 1d0)) "clear" (and clear t) "ops" batch))
    resolved))
