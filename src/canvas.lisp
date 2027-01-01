;;;; canvas.lisp -- What else the JavaScript side does for a picture: the size of a canvas and
;;;; its pixels, images, fonts, and the browser's next frame.

(in-package #:canvas-backend-html)

(defun canvas-info (name &key bridge)
  "-> (:width W :height H :pixel-ratio R): the size in pixels of the canvas the JavaScript side
has under NAME, and the device pixel ratio the page gave for it."
  (let ((info (%js bridge "canvas.info" (%object "canvas" name))))
    (list :width (gethash "width" info) :height (gethash "height" info)
          :pixel-ratio (gethash "pixelRatio" info))))

(defun resize-canvas (name width height &key bridge)
  "Give the canvas NAME WIDTH by HEIGHT pixels. Its picture is gone after that. -> NIL"
  (check-type width (integer 1))
  (check-type height (integer 1))
  (%js bridge "canvas.resize" (%object "canvas" name "width" width "height" height))
  nil)

(defun canvas-pixels (name &key (x 0) (y 0) width height bridge)
  "-> (values octets width height): the pixels of the canvas NAME from (X, Y), WIDTH by HEIGHT
(default: to its right and lower edge), rows from the top, four octets a pixel: red, green,
blue, alpha, not premultiplied."
  (multiple-value-bind (size octets)
      (%js bridge "canvas.pixels"
           (%object "canvas" name "x" x "y" y
                    "width" (or width :null) "height" (or height :null)))
    (values (first octets) (gethash "width" size) (gethash "height" size))))

(defun %pixel-octets (pixels)
  "The octets of PIXELS, a sequence of (red green blue alpha)."
  (let ((octets (make-array (* 4 (length pixels)) :element-type '(unsigned-byte 8)))
        (at 0))
    (map nil (lambda (pixel)
               (unless (typep pixel '(cons (unsigned-byte 8)
                                      (cons (unsigned-byte 8)
                                            (cons (unsigned-byte 8)
                                                  (cons (unsigned-byte 8) null)))))
                 (error 'canvas:canvas-error
                        :message (format nil "a pixel is four integers from 0 to 255, not ~S" pixel)))
               (dolist (channel pixel)
                 (setf (aref octets at) channel)
                 (incf at)))
         pixels)
    octets))

(defun make-html-image (name width height pixels &key bridge)
  "Give the JavaScript side an image NAME of WIDTH by HEIGHT pixels: PIXELS is one
(red green blue alpha) a pixel, integers 0-255, rows from the top. -> an HTML-IMAGE, the source
of a draw list's :IMAGE. An image of that name is replaced."
  (check-type name string)
  (check-type width (integer 1))
  (check-type height (integer 1))
  (unless (= (length pixels) (* width height))
    (error 'canvas:canvas-error
           :message (format nil "an image of ~D by ~D needs ~D pixels, not ~D"
                            width height (* width height) (length pixels))))
  (%js bridge "canvas.image" (%object "name" name "width" width "height" height)
       (list (%pixel-octets pixels)))
  (make-instance 'html-image :name name :width width :height height))

(defun release-html-image (image &key bridge)
  "Let the JavaScript side forget IMAGE. -> NIL"
  (%js bridge "canvas.releaseImage" (%object "name" (html-image-name image)))
  nil)

(defun %js-async (bridge name payload callback error-callback)
  (apply #'bridge:js-call-async name payload callback
         (append (when error-callback (list :error-callback error-callback))
                 (when bridge (list :bridge bridge)))))

(defun load-font (family url callback &key (weight 400) (slant :normal) error-callback bridge)
  "Load the font file at URL as FAMILY, of WEIGHT and SLANT (:NORMAL or :ITALIC), for the
canvases of this worker. CALLBACK gets FAMILY in a later message, when the font can be used;
ERROR-CALLBACK the JS-CALL-ERROR when it cannot be loaded. Texts measured before are of the
font that stood in: CLEAR-MEASURER-CACHE, and draw again. -> the pending call"
  (check-type family string)
  (check-type url string)
  (check-type slant (member :normal :italic))
  (%js-async bridge "canvas.loadFont"
             (%object "family" family "url" url "weight" (format nil "~D" weight)
                      "style" (%word slant))
             callback error-callback))

(defun request-frame (callback &key bridge)
  "Call CALLBACK in a later message, before the browser's next repaint, with the frame's time
in milliseconds (requestAnimationFrame). -> the pending call; CANCEL-JS-CALL takes it back"
  (%js-async bridge "canvas.frame" :null callback nil))
