(in-package #:canvas-backend-html/tests)

;;; A JavaScript side in Lisp, on js-bridge-protocol's loopback bridge. Its canvas.measure has
;;; the widths of canvas-protocol's fixed measurer: half the font size a UTF-16 code unit,
;;; the size as ascent and half of it as descent. So the layouts of the two measurers agree
;;; for texts without characters above U+FFFF, and the tests compare them.

(defun object (&rest keys-and-values)
  (let ((object (make-hash-table :test 'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key object) value))
    object))

(defun octets (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defun font-size (font)
  "The size in a CSS font: the number before px."
  (let* ((px (search "px " font))
         (start (1+ (or (position #\Space font :end px :from-end t) -1)))
         (*read-default-float-format* 'double-float)
         (*read-eval* nil))
    (rational (read-from-string font t nil :start start :end px))))

(defun fake-measure (requests)
  "What canvas.measure answers, with the widths of the fixed measurer: the clusters are those
of the Lisp image's Unicode backend."
  (map 'vector
       (lambda (request)
         (let* ((size (font-size (gethash "font" request)))
                (text (gethash "text" request))
                (cuts '())
                (offset 0))
           (unicode-protocol:map-breaks
            (lambda (start end)
              (loop for i from start below end
                    do (incf offset (if (> (char-code (char text i)) #xFFFF) 2 1)))
              (push offset cuts))
            text :kind :grapheme)
           (setf cuts (nreverse cuts))
           (object "ascent" size "descent" (/ size 2)
                   "cuts" (coerce cuts 'vector)
                   "widths" (map 'vector (lambda (cut) (* cut (/ size 2))) cuts))))
       requests))

(defun make-test-bridge (&rest options)
  "A loopback bridge with the functions of js/html-canvas.js that need no canvas. OPTIONS are
those of MAKE-LOOPBACK-BRIDGE."
  (let ((bridge (apply #'bridge:make-loopback-bridge options)))
    (bridge:loopback-register bridge "canvas.measure" #'fake-measure)
    (dolist (name '("canvas.draw" "canvas.resize" "canvas.image" "canvas.releaseImage"))
      (bridge:loopback-register bridge name (constantly :null)))
    bridge))

(defmacro with-test-bridge ((bridge &rest options) &body body)
  `(let ((,bridge (make-test-bridge ,@options)))
     (bridge:with-js-bridge (,bridge)
       ,@body)))

(defun calls (bridge name)
  "The arguments of the calls of NAME on BRIDGE, oldest first."
  (loop for (function . arguments) in (bridge:loopback-calls bridge)
        when (string= function name) collect arguments))

(defun units-json (batch)
  "BATCH as JSON text in units, not in the 1/1024ths it travels in."
  (labels ((units (x)
             (typecase x
               (string x)
               (vector (map 'vector #'units x))
               (integer (let ((value (/ x 1024)))
                          (if (integerp value) value (float value 1d0))))
               (real (error "~S in a batch: only integers travel" x))
               (t x))))
    (json:encode (units batch))))

(defun batch-json (draw-list)
  "The batch of DRAW-LIST as JSON text in units, with a new renderer on the current bridge."
  (units-json (html:encode-draw-list (html:make-html-renderer) draw-list)))

(defvar *sink* nil
  "Where a test puts a value that must be computed.")
