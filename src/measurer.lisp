;;;; measurer.lisp -- canvas-protocol's text measurer on the browser's measureText.
;;;;
;;;; JavaScript measures; Lisp breaks the lines. A text is cut at its line ends into runs. For
;;;; a run JavaScript answers the font's ascent and descent and the width of the run up to the
;;;; end of each grapheme cluster ("canvas.measure", any number of runs in one call). The
;;;; answers are kept by font and text, so a text is measured once.
;;;;
;;;; The lines follow the rules of canvas-protocol's fixed measurer, with real widths: a word
;;;; is a run of clusters that are neither U+0020 nor a line end; a word that does not fit on a
;;;; line that has something moves down; one wider than the line is cut between clusters;
;;;; spaces stay on their line and add no width at its end.

(in-package #:canvas-backend-html)

(defparameter +generic-families+
  '("serif" "sans-serif" "monospace" "cursive" "fantasy" "system-ui" "ui-serif"
    "ui-sans-serif" "ui-monospace" "ui-rounded" "emoji" "math" "fangsong")
  "The family names that CSS writes without quotes.")

(defun %css-family (name)
  (if (member name +generic-families+ :test #'string-equal)
      (string-downcase name)
      (with-output-to-string (out)
        (write-char #\" out)
        (loop for char across name
              do (when (member char '(#\" #\\))
                   (write-char #\\ out))
                 (when (>= (char-code char) 32)
                   (write-char char out)))
        (write-char #\" out))))

(defun font-css (style)
  "The CSS font of the text style STYLE, as a canvas's font takes it: \"italic 700 13px
sans-serif\"."
  (destructuring-bind (&key families size weight slant &allow-other-keys) style
    (format nil "~:[~;italic ~]~D ~Apx ~{~A~^, ~}"
            (eq slant :italic) weight (%decimal size) (mapcar #'%css-family families))))

(defclass html-measurer (canvas:text-measurer)
  ((bridge :initarg :bridge :initform nil :reader html-measurer-bridge
           :documentation "The bridge to the JavaScript side, or NIL for *JS-BRIDGE* at each call.")
   (cache-limit :initarg :cache-limit :initform 4096 :reader html-measurer-cache-limit
                :documentation "The cache is emptied when it has this many texts.")
   (cache :initform (make-hash-table :test 'equal) :reader %measurer-cache))
  (:documentation "Measures with the browser's fonts, through the JavaScript function
canvas.measure. Widths are doubles, in units. It keeps what it measured: after a font was loaded,
CLEAR-MEASURER-CACHE."))

(defun make-html-measurer (&key bridge (cache-limit 4096))
  "An HTML-MEASURER on BRIDGE (default: *JS-BRIDGE* at each call) that keeps up to CACHE-LIMIT
measured texts."
  (check-type cache-limit (integer 1))
  (make-instance 'html-measurer :bridge bridge :cache-limit cache-limit))

(defmethod canvas:measurer-capabilities ((measurer html-measurer))
  (list :cluster-boxes :hit-testing :word-ranges))

(defun measurer-cache-count (measurer)
  "The number of texts MEASURER keeps the widths of."
  (hash-table-count (%measurer-cache measurer)))

(defun clear-measurer-cache (measurer)
  "Forget every measured text: the next layout asks the browser again. -> MEASURER"
  (clrhash (%measurer-cache measurer))
  measurer)

(defun %js (bridge name payload &optional octets)
  (if bridge
      (bridge:js-call name payload :octets octets :bridge bridge)
      (bridge:js-call name payload :octets octets)))

(defun %object (&rest keys-and-values)
  "A JSON object."
  (let ((object (make-hash-table :test 'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key object) value))
    object))

;;; Runs: texts with no line end, measured.

(defstruct (%run (:constructor %make-run (clusters kinds widths ascent descent)))
  "A measured text with no line end. CLUSTERS: a vector of (start . end), string indices of
its grapheme clusters. KINDS: :WORD or :SPACE for each. WIDTHS: the width of the text up to the
end of each cluster. ASCENT, DESCENT: the font's."
  clusters kinds widths ascent descent)

(defun %run-key (font text)
  (concatenate 'string font (string (code-char 0)) text))

(defun %clusters (text cuts)
  "The grapheme clusters of TEXT as (start . end), from CUTS: where JavaScript says they end,
in UTF-16 code units, which is what its strings count in."
  (let ((offset 0) (index 0) (length (length text)))
    (map 'simple-vector
         (lambda (cut)
           (let ((start index))
             (loop while (and (< offset cut) (< index length))
                   do (incf offset (if (> (char-code (char text index)) #xFFFF) 2 1))
                      (incf index))
             (unless (and (= offset cut) (< start index))
               (error 'canvas:canvas-error
                      :message (format nil "canvas.measure cut ~S at ~D, which is no place in it" text cut)))
             (cons start index)))
         cuts)))

(defun %kinds (text clusters)
  (map 'simple-vector
       (lambda (cluster)
         (if (and (= 1 (- (cdr cluster) (car cluster))) (char= #\Space (char text (car cluster))))
             :space
             :word))
       clusters))

(defun %measure-runs (measurer font texts)
  "The runs of TEXTS in FONT, in order. Those MEASURER does not have yet are measured in one
call of JavaScript."
  (let* ((cache (%measurer-cache measurer))
         (missing (remove-duplicates
                   (remove-if (lambda (text) (gethash (%run-key font text) cache)) texts)
                   :test #'string=)))
    (when missing
      (when (>= (+ (hash-table-count cache) (length missing)) (html-measurer-cache-limit measurer))
        (clrhash cache))
      (let* ((requests (map 'vector (lambda (text) (%object "font" font "text" text)) missing))
             (answers (%js (html-measurer-bridge measurer) "canvas.measure" requests)))
        (loop for text in missing
              for answer across answers
              for clusters = (%clusters text (gethash "cuts" answer))
              do (unless (or (zerop (length text))
                             (and (plusp (length clusters))
                                  (= (length text) (cdr (aref clusters (1- (length clusters)))))
                                  (= (length clusters) (length (gethash "widths" answer)))))
                   (error 'canvas:canvas-error
                          :message (format nil "canvas.measure did not measure all of ~S" text)))
                 (setf (gethash (%run-key font text) cache)
                       (%make-run clusters
                                  (%kinds text clusters)
                                  (coerce (gethash "widths" answer) 'simple-vector)
                                  (gethash "ascent" answer)
                                  (gethash "descent" answer))))))
    (mapcar (lambda (text) (gethash (%run-key font text) cache)) texts)))

(defun %paragraphs (string)
  "-> ((start end next) ...): the parts of STRING between its line ends. START to END is the
text, END to NEXT its line end (a Newline, with a Return before it), empty after the last."
  (let ((paragraphs '()) (start 0) (length (length string)))
    (loop for newline = (position #\Newline string :start start)
          while newline
          do (let ((end (if (and (> newline start) (char= #\Return (char string (1- newline))))
                            (1- newline)
                            newline)))
               (push (list start end (1+ newline)) paragraphs)
               (setf start (1+ newline))))
    (push (list start length length) paragraphs)
    (nreverse paragraphs)))

(defun prime-measurer (measurer strings style)
  "Measure STRINGS in STYLE's font with one call of JavaScript, so that their layouts need
none. -> the number of texts MEASURER keeps now"
  (%measure-runs measurer (font-css (canvas:validate-text-style style))
                 (loop for string in strings
                       append (loop for (start end) in (%paragraphs string)
                                    collect (subseq string start end))))
  (measurer-cache-count measurer))

;;; Layouts

(defstruct (%cluster (:constructor %make-cluster (start end kind)))
  "A grapheme cluster of the whole string, START to END; KIND :WORD, :SPACE or :NEWLINE; LEFT
and RIGHT from the start of its line, before the line is aligned."
  start end kind (left 0) (right 0))

(defstruct (%line (:constructor %make-line (first last width)))
  "The clusters FIRST to LAST; WIDTH to the last cluster of a word; X, Y where it is put."
  first last width (x 0) (y 0))

(defclass html-layout (canvas:text-layout)
  ((clusters :initarg :clusters :reader %layout-clusters)
   (lines :initarg :lines :reader %layout-lines)
   (width :initarg :width :reader canvas:text-layout-width)
   (line-height :initarg :line-height :reader %layout-line-height)
   (ascent :initarg :ascent :reader %layout-ascent
           :documentation "From a line's top to its baseline."))
  (:documentation "A layout of the HTML measurer: everything is computed when it is made."))

(defconstant +fit+ 1/1000
  "A line may be this much wider than the wrap width: a width that went through a layout and
came back still fits.")

(defun %break-run (run wrap)
  "-> ((first . last) ...): the cluster ranges of the lines of RUN, at most WRAP wide, or one
line when WRAP is NIL."
  (let* ((kinds (%run-kinds run))
         (widths (%run-widths run))
         (count (length kinds))
         (lines '()) (first 0) (i 0))
    (labels ((before (cluster) (if (plusp cluster) (svref widths (1- cluster)) 0))
             (fits-p (end)
               (or (null wrap) (<= (- (before end) (before first)) (+ wrap +fit+))))
             (end-line (at) (push (cons first at) lines) (setf first at)))
      (loop while (< i count)
            do (if (eq :space (svref kinds i))
                   (incf i)
                   (let ((end (or (position :space kinds :start i) count)))
                     (when (and (> i first) (not (fits-p end)))
                       (end-line i))
                     (loop while (< i end)
                           do (when (and (> i first) (not (fits-p (1+ i))))
                                (end-line i))
                              (incf i)))))
      (end-line count))
    (nreverse lines)))

(defun %line-offset (align frame width)
  "Where a line of WIDTH starts inside FRAME."
  (let ((room (max 0 (- frame width))))
    (ecase align
      ((:start :left :justify) 0)
      (:center (/ room 2))
      ((:end :right) room))))

(defun %place-run (run base start clusters wrap)
  "Add the clusters of RUN, which starts at the string index START, to CLUSTERS, where BASE
are already. -> its lines, the last one first"
  (let ((widths (%run-widths run)) (kinds (%run-kinds run)) (lines '()))
    (flet ((before (cluster) (if (plusp cluster) (svref widths (1- cluster)) 0)))
      (loop for (from . to) across (%run-clusters run)
            for kind across kinds
            do (vector-push-extend (%make-cluster (+ start from) (+ start to) kind) clusters))
      (loop for (first . last) in (%break-run run wrap)
            do (let ((origin (before first))
                     (word (position :word kinds :start first :end last :from-end t)))
                 (loop for index from first below last
                       do (let ((cluster (aref clusters (+ base index))))
                            (setf (%cluster-left cluster) (- (before index) origin)
                                  (%cluster-right cluster) (- (before (1+ index)) origin))))
                 (push (%make-line (+ base first) (+ base last)
                                   (if word (- (before (1+ word)) origin) 0))
                       lines))))
    lines))

(defun %line-end-x (clusters line)
  "Where LINE's last cluster ends, from the start of the line."
  (if (< (%line-first line) (%line-last line))
      (%cluster-right (aref clusters (1- (%line-last line))))
      0))

(defmethod canvas:layout-text ((measurer html-measurer) string style width)
  (destructuring-bind (&key size align direction max-lines line-height &allow-other-keys) style
    (when (eq direction :rtl)
      (error 'canvas:text-measurement-unsupported :capability :bidi :measurer measurer))
    (let* ((paragraphs (%paragraphs string))
           (runs (%measure-runs measurer (font-css style)
                                (loop for (start end) in paragraphs
                                      collect (subseq string start end))))
           (clusters (make-array 16 :adjustable t :fill-pointer 0))
           (lines '()))
      (loop for (start end next) in paragraphs
            for run in runs
            do (setf lines (append (%place-run run (length clusters) start clusters width) lines))
               ;; the line end is the last cluster of the run's last line, and has no width
               (when (< end next)
                 (let* ((line (first lines))
                        (x (%line-end-x clusters line))
                        (cluster (%make-cluster end next :newline)))
                   (setf (%cluster-left cluster) x (%cluster-right cluster) x)
                   (vector-push-extend cluster clusters)
                   (incf (%line-last line)))))
      (let* ((lines (nreverse lines))
             (lines (if max-lines (subseq lines 0 (min max-lines (length lines))) lines))
             (ascent (%run-ascent (first runs)))
             (descent (%run-descent (first runs)))
             (height (if line-height (* size line-height) (+ ascent descent)))
             (widest (reduce #'max lines :key #'%line-width))
             (frame (or width widest)))
        (loop for line in lines
              for y = 0 then (+ y height)
              do (setf (%line-x line) (%line-offset align frame (%line-width line))
                       (%line-y line) y))
        (make-instance 'html-layout
                       :measurer measurer :string string :style style :wrap-width width
                       :clusters clusters :lines lines :width widest :line-height height
                       :ascent (+ ascent (/ (- height ascent descent) 2)))))))

(defmethod canvas:text-layout-height ((layout html-layout))
  (* (length (%layout-lines layout)) (%layout-line-height layout)))

(defmethod canvas:text-layout-baseline ((layout html-layout))
  (%layout-ascent layout))

(defun %boundary (layout cluster)
  "The string index where the cluster numbered CLUSTER starts; the length after the last."
  (let ((clusters (%layout-clusters layout)))
    (if (< cluster (length clusters))
        (%cluster-start (aref clusters cluster))
        (length (canvas:text-layout-string layout)))))

(defmethod canvas:text-layout-lines ((layout html-layout))
  (loop for line in (%layout-lines layout)
        collect (list :start (%boundary layout (%line-first line))
                      :end (%boundary layout (%line-last line))
                      :x (%line-x line) :y (%line-y line)
                      :width (%line-width line) :height (%layout-line-height layout)
                      :baseline (+ (%line-y line) (%layout-ascent layout)))))

(defun %check-index (layout index)
  (let ((length (length (canvas:text-layout-string layout))))
    (unless (typep index `(integer 0 ,length))
      (error 'type-error :datum index :expected-type `(integer 0 ,length)))))

(defun %cluster-at (layout index)
  "The number of the cluster that holds the character at INDEX, or NIL at the end."
  (position-if (lambda (cluster) (< index (%cluster-end cluster))) (%layout-clusters layout)))

(defun %visible-last (layout line)
  "One past the last cluster of LINE that a caret passes: all but the line end."
  (let ((clusters (%layout-clusters layout)) (last (%line-last line)))
    (if (and (< (%line-first line) last)
             (eq :newline (%cluster-kind (aref clusters (1- last)))))
        (1- last)
        last)))

(defmethod canvas:text-index-box ((layout html-layout) index)
  (%check-index layout index)
  (let* ((clusters (%layout-clusters layout))
         (lines (%layout-lines layout))
         (number (%cluster-at layout index))
         (line (and number (find-if (lambda (line) (< number (%line-last line))) lines)))
         (height (%layout-line-height layout)))
    (if line
        (let ((cluster (aref clusters number)))
          (values (list (+ (%line-x line) (%cluster-left cluster)) (%line-y line)
                        (- (%cluster-right cluster) (%cluster-left cluster)) height)
                  :ltr))
        ;; the end of the text, or a character that :MAX-LINES cut off
        (let* ((line (first (last lines)))
               (end (%visible-last layout line))
               (x (if (< (%line-first line) end) (%cluster-right (aref clusters (1- end))) 0)))
          (values (list (+ (%line-x line) x) (%line-y line) 0 height) :ltr)))))

(defmethod canvas:text-index-at ((layout html-layout) x y)
  (check-type x real)
  (check-type y real)
  (let* ((clusters (%layout-clusters layout))
         (lines (%layout-lines layout))
         (row (floor y (%layout-line-height layout)))
         (line (nth (max 0 (min row (1- (length lines)))) lines))
         (first (%line-first line))
         (end (%visible-last layout line))
         (x (- x (%line-x line))))
    (cond ((= first end) (values (%boundary layout first) nil))
          ((minusp x) (values (%cluster-start (aref clusters first)) nil))
          (t
           (let ((hit (position-if (lambda (cluster) (< x (%cluster-right cluster)))
                                   clusters :start first :end end)))
             (if hit
                 (let ((cluster (aref clusters hit)))
                   (values (%cluster-start cluster)
                           (>= x (/ (+ (%cluster-left cluster) (%cluster-right cluster)) 2))))
                 (values (%cluster-start (aref clusters (1- end))) t)))))))

(defmethod canvas:text-word-range ((layout html-layout) index)
  (%check-index layout index)
  (let* ((clusters (%layout-clusters layout))
         (number (%cluster-at layout index)))
    (if (null number)
        (values index index)
        (let* ((kind (%cluster-kind (aref clusters number)))
               (single (eq kind :newline))
               (before (if single
                           (1- number)
                           (position kind clusters :end number :from-end t
                                                   :key #'%cluster-kind :test-not #'eq)))
               (after (if single
                          (1+ number)
                          (position kind clusters :start number
                                                  :key #'%cluster-kind :test-not #'eq))))
          (values (%cluster-start (aref clusters (if (and before (>= before 0)) (1+ before) 0)))
                  (%cluster-end (aref clusters (1- (or after (length clusters))))))))))
