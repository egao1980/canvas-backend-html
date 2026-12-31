;;;; encode.lisp -- A draw list as the batch that js/html-canvas.js draws: vectors, strings
;;;; and numbers, which json-protocol writes as arrays. One picture is one call of JavaScript.
;;;;
;;;; An operation is an array that starts with its name. Numbers are integers or doubles (a
;;;; ratio has no JSON form). A colour is a CSS colour, a paint ["f" source blur] or
;;;; ["s" source width cap join miter-limit dashes dash-offset blur], a gradient
;;;; ["l" x0 y0 x1 y1 stops] or ["r" cx cy radius stops] with stops [[offset colour] ...].
;;;; A text is laid out here, with the renderer's measurer, and sent line by line.

(in-package #:canvas-backend-html)

(defconstant +unit+ 1024
  "What one unit of a draw list is in a batch. js/html-canvas.js divides by the same.")

(defun %number (x)
  "X as a batch has it: an integer, in 1/1024ths. A batch has no other numbers: integers are
what every Lisp prints fast, and a canvas has no use for less than a thousandth of a pixel."
  (values (round (* x +unit+))))

(defun %numbers (list)
  (map 'vector #'%number list))

(defun %decimal (x)
  "X in CSS text, with at most four places and no more than it needs."
  (if (integerp x)
      (format nil "~D" x)
      (let* ((text (format nil "~,4F" x))
             (text (string-right-trim "0" text))
             (text (string-right-trim "." text)))
        (cond ((or (string= text "") (string= text "-")) "0")
              ((char= #\. (char text 0)) (concatenate 'string "0" text))
              (t text)))))

(defun %css-color (color)
  "The CSS colour of a draw colour."
  (destructuring-bind (red green blue alpha) (rest color)
    (if (= alpha 1)
        (format nil "rgb(~D,~D,~D)" red green blue)
        (format nil "rgba(~D,~D,~D,~A)" red green blue (%decimal alpha)))))

(defun %stops (stops)
  (map 'vector (lambda (stop) (vector (%number (first stop)) (%css-color (second stop)))) stops))

(defun %source (source)
  "What a paint paints with: a colour or a gradient."
  (ecase (first source)
    (:rgba (%css-color source))
    (:linear-gradient
     (destructuring-bind (x0 y0 x1 y1 stops) (rest source)
       (vector "l" (%number x0) (%number y0) (%number x1) (%number y1) (%stops stops))))
    (:radial-gradient
     (destructuring-bind (cx cy radius stops) (rest source)
       (vector "r" (%number cx) (%number cy) (%number radius) (%stops stops))))))

(defun %word (keyword)
  (string-downcase (symbol-name keyword)))

(defun %paint (paint)
  (destructuring-bind (kind source &key width cap join miter-limit dashes dash-offset blur) paint
    (ecase kind
      (:fill (vector "f" (%source source) (%number blur)))
      (:stroke (vector "s" (%source source) (%number width) (%word cap) (%word join)
                       (%number miter-limit) (%numbers dashes) (%number dash-offset)
                       (%number blur))))))

(defun %segments (segments)
  "The segments of a path: [\"M\" x y], \"L\", \"Q\", \"C\", [\"A\" x y width height start sweep], [\"Z\"]."
  (map 'vector
       (lambda (segment)
         (concatenate 'vector
                      (list (ecase (first segment)
                              (:move "M") (:line "L") (:quad "Q") (:cubic "C") (:arc "A") (:close "Z")))
                      (%numbers (rest segment))))
       segments))

(defun %shape (kind parts)
  "The outline of a rect, rounded rect, oval or path, PARTS without a paint, as a list."
  (ecase kind
    (:rect (cons "rect" (map 'list #'%number parts)))
    (:oval (cons "oval" (map 'list #'%number parts)))
    (:rounded-rect
     (destructuring-bind (x y width height radii) parts
       (list "rrect" (%number x) (%number y) (%number width) (%number height) (%numbers radii))))
    (:path
     (destructuring-bind (segments rule) parts
       (list "path" (%segments segments) (%word rule))))))

(defun %line-text (string start end)
  "The part of STRING that a line shows: no line end, no spaces after it."
  (string-right-trim '(#\Space #\Newline #\Return) (subseq string start end)))

(defun %text-operation (measurer operation)
  "[\"text\" font colour size decoration lines]: one [text x baseline width] a line that shows
something, where MEASURER's layout has it."
  (destructuring-bind (string x y style width) (rest operation)
    (destructuring-bind (&key size color decoration ellipsis &allow-other-keys) style
      (canvas:with-text-layout (layout measurer string style width)
        (let ((lines '()))
          (loop for (line . more) on (canvas:text-layout-lines layout)
                do (destructuring-bind (&key start end ((:x left)) ((:width line-width)) baseline
                                        &allow-other-keys)
                       line
                     (let ((text (%line-text string start end)))
                       (when (and ellipsis (null more) (< end (length string)))
                         (setf text (concatenate 'string text ellipsis)))
                       (unless (string= "" text)
                         (push (vector text (%number (+ x left)) (%number (+ y baseline))
                                       (%number line-width))
                               lines)))))
          (vector "text" (font-css style) (%css-color color) (%number size)
                  (map 'vector #'%word decoration)
                  (coerce (nreverse lines) 'vector)))))))

(defun %operation (measurer operation)
  "OPERATION, of a resolved draw list, as the JavaScript side reads it."
  (destructuring-bind (kind &rest parts) operation
    (ecase kind
      ((:rect :rounded-rect :oval :path)
       (coerce (append (%shape kind (butlast parts)) (list (%paint (first (last parts))))) 'vector))
      (:line
       (destructuring-bind (x0 y0 x1 y1 paint) parts
         (vector "line" (%number x0) (%number y0) (%number x1) (%number y1) (%paint paint))))
      (:text (%text-operation measurer operation))
      (:image
       (destructuring-bind (source x y width height source-rect) parts
         (vector "image" (html-image-name source)
                 (%number x) (%number y) (%number width) (%number height)
                 (if source-rect (%numbers source-rect) :null))))
      (:shadow
       (destructuring-bind (shape color blur dx dy) parts
         (vector "shadow" (coerce (%shape (first shape) (rest shape)) 'vector)
                 (%css-color color) (%number blur) (%number dx) (%number dy))))
      ((:save :restore) (vector (%word kind)))
      ((:translate :scale :rotate :transform :clip-rect :layer)
       (concatenate 'vector (list (%word kind)) (%numbers parts)))
      (:clip-rounded-rect
       (destructuring-bind (x y width height radii) parts
         (vector "clip-rrect" (%number x) (%number y) (%number width) (%number height)
                 (%numbers radii))))
      (:clip-path
       (destructuring-bind (segments rule) parts
         (vector "clip-path" (%segments segments) (%word rule)))))))
