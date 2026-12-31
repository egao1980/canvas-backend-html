(in-package #:canvas-backend-html/tests)

(defun tree= (a b)
  "EQUAL, but numbers by =."
  (cond ((and (numberp a) (numberp b)) (= a b))
        ((and (consp a) (consp b)) (and (tree= (car a) (car b)) (tree= (cdr a) (cdr b))))
        (t (equal a b))))

(deftest measurer-conformance
  (with-test-bridge (bridge)
    (let ((measurer (html:make-html-measurer)))
      (ok (equal '(:cluster-boxes :hit-testing :word-ranges) (canvas:measurer-capabilities measurer)))
      (ok (null (canvas:run-measurer-conformance measurer)))
      (ok (null (canvas:run-measurer-conformance
                 measurer :style (canvas:make-text-style :size 21 :line-height 2 :align :center)))))))

(deftest the-worked-example-of-the-fixed-measurer
  (with-test-bridge (bridge)
    (canvas:with-text-layout (layout (html:make-html-measurer) "hello big world"
                                     (canvas:make-text-style :size 10) 40)
      (ok (tree= (canvas:text-layout-lines layout)
                 '((:start 0 :end 6 :x 0 :y 0 :width 25 :height 15 :baseline 10)
                   (:start 6 :end 10 :x 0 :y 15 :width 15 :height 15 :baseline 25)
                   (:start 10 :end 15 :x 0 :y 30 :width 25 :height 15 :baseline 40))))
      (ok (= 25 (canvas:text-layout-width layout)))
      (ok (= 45 (canvas:text-layout-height layout)))
      (ok (= 10 (canvas:text-layout-baseline layout)))
      (ok (tree= '((0 15 5 15) :ltr) (multiple-value-list (canvas:text-index-box layout 6))))
      (ok (equal '(8 nil) (multiple-value-list (canvas:text-index-at layout 12 20))))
      (ok (equal '(6 9) (multiple-value-list (canvas:text-word-range layout 7)))))))

(defparameter *parity-strings*
  (list "hello big world" "" "  lead" "trail  " (format nil "a~%b") (format nil "ends~%")
        "averyveryverylongword x" "two  spaces  here" (format nil "x~C~%y" #\Return)
        (format nil "~%~%") "one" "Zażółć gęślą jaźń" "日本語 のテキスト"))

(defun layout-answers (measurer string style width)
  "Everything a layout of STRING answers, as one tree."
  (canvas:with-text-layout (layout measurer string style width)
    (list (canvas:text-layout-lines layout)
          (canvas:text-layout-width layout)
          (canvas:text-layout-height layout)
          (canvas:text-layout-baseline layout)
          (loop for index from 0 to (length string)
                collect (multiple-value-list (canvas:text-index-box layout index))
                collect (multiple-value-list (canvas:text-word-range layout index)))
          (loop for y from -5 to 70 by 15
                append (loop for x from -4 to 130 by 7
                             collect (multiple-value-list (canvas:text-index-at layout x y)))))))

(deftest parity-with-the-fixed-measurer
  ;; The fake canvas.measure has the fixed measurer's widths, so every answer must be the same.
  (with-test-bridge (bridge)
    (let ((html (html:make-html-measurer))
          (fixed (canvas:make-fixed-measurer))
          (agree 0) (total 0))
      (dolist (string *parity-strings*)
        (dolist (width '(nil 40 25 5 1 42))
          (dolist (options '(() (:align :center) (:align :end) (:max-lines 2) (:size 13)))
            (let ((style (apply #'canvas:make-text-style (append options '(:size 10)))))
              (incf total)
              (when (tree= (layout-answers html string style width)
                           (layout-answers fixed string style width))
                (incf agree))))))
      (ok (= agree total) (format nil "~D of ~D layouts agree" agree total)))))

(deftest a-line-height-puts-the-font-in-the-middle
  ;; as CSS does: the room above the ascent and below the descent is the same
  (with-test-bridge (bridge)
    (canvas:with-text-layout (layout (html:make-html-measurer) (format nil "a~%b")
                                     (canvas:make-text-style :size 10 :line-height 2))
      (ok (tree= (canvas:text-layout-lines layout)
                 '((:start 0 :end 2 :x 0 :y 0 :width 5 :height 20 :baseline 25/2)
                   (:start 2 :end 3 :x 0 :y 20 :width 5 :height 20 :baseline 65/2))))
      (ok (= 40 (canvas:text-layout-height layout)))
      (ok (= 25/2 (canvas:text-layout-baseline layout))))))

(deftest indices-are-string-indices
  (with-test-bridge (bridge)
    (let ((string (format nil "a~Cb" (code-char #x1F600))))
      (canvas:with-text-layout (layout (html:make-html-measurer) string (canvas:make-text-style :size 10))
        (testing "JavaScript gets the text and the font, and says where the clusters end"
          (let ((request (aref (first (calls bridge "canvas.measure")) 0)))
            (ok (= 2 (hash-table-count request)))
            (ok (string= string (gethash "text" request)))
            (ok (string= "400 10px sans-serif" (gethash "font" request)))))
        (testing "Lisp answers string indices"
          (ok (tree= '(5 0 10 15) (canvas:text-index-box layout 1)))
          (ok (tree= '(15 0 5 15) (canvas:text-index-box layout 2)))
          (ok (tree= '(20 0 0 15) (canvas:text-index-box layout 3)))
          (ok (signals (setf *sink* (canvas:text-index-box layout 4)) 'type-error))
          (ok (signals (setf *sink* (canvas:text-index-box layout -1)) 'type-error))
          (ok (signals (setf *sink* (canvas:text-word-range layout 4)) 'type-error)))))))

(deftest an-answer-that-does-not-fit-the-text-is-an-error
  (flet ((answering (cuts)
           (lambda (requests)
             (map 'vector
                  (lambda (request)
                    (declare (ignore request))
                    (object "ascent" 10 "descent" 5 "cuts" cuts "widths" (map 'vector #'identity cuts)))
                  requests)))
         (lay-out ()
           (canvas:with-text-layout (layout (html:make-html-measurer) (format nil "a~Cb" (code-char #x1F600))
                                            (canvas:make-text-style :size 10))
             (canvas:text-layout-width layout))))
    (with-test-bridge (bridge)
      (testing "the offsets are UTF-16 code units: the pair is two"
        (bridge:loopback-register bridge "canvas.measure" (answering #(1 3 4)))
        (ok (= 4 (lay-out))))
      (testing "a cut inside a surrogate pair"
        (bridge:loopback-register bridge "canvas.measure" (answering #(1 2 4)))
        (ok (signals (setf *sink* (lay-out)) 'canvas:canvas-error)))
      (testing "a text that is not measured to its end"
        (bridge:loopback-register bridge "canvas.measure" (answering #(1 3)))
        (ok (signals (setf *sink* (lay-out)) 'canvas:canvas-error)))
      (testing "cuts past the end"
        (bridge:loopback-register bridge "canvas.measure" (answering #(1 3 4 5)))
        (ok (signals (setf *sink* (lay-out)) 'canvas:canvas-error))))))

(deftest the-cache
  (with-test-bridge (bridge)
    (let ((measurer (html:make-html-measurer))
          (style (canvas:make-text-style :size 10)))
      (flet ((measured () (length (calls bridge "canvas.measure")))
             (lay-out (string &optional (style style) width)
               (canvas:with-text-layout (layout measurer string style width)
                 (canvas:text-layout-width layout))))
        (testing "a text is measured once, whatever the wrap width"
          (lay-out "one two")
          (lay-out "one two" style 20)
          (ok (= 1 (measured)))
          (ok (= 1 (html:measurer-cache-count measurer))))
        (testing "another font is another text; size, weight and slant are the font"
          (lay-out "one two" (canvas:make-text-style :size 10 :weight 700))
          (ok (= 2 (measured)))
          (lay-out "one two" (canvas:make-text-style :size 10 :color (canvas:make-draw-color 9 9 9)))
          (ok (= 2 (measured)) "a colour is not"))
        (testing "the lines of a text are measured in one call, each kept by itself"
          (lay-out (format nil "a~%b~%a~%one two"))
          (ok (= 3 (measured)))
          (ok (= 2 (length (first (last (calls bridge "canvas.measure"))))))
          (ok (= 4 (html:measurer-cache-count measurer))))
        (testing "prime-measurer: any number of texts, one call"
          (ok (= 7 (html:prime-measurer measurer '("x" "y" "z" "a") style)))
          (ok (= 4 (measured)))
          (lay-out "x") (lay-out "y") (lay-out "z")
          (ok (= 4 (measured))))
        (testing "clear-measurer-cache: the browser is asked again"
          (ok (eq measurer (html:clear-measurer-cache measurer)))
          (ok (zerop (html:measurer-cache-count measurer)))
          (lay-out "x")
          (ok (= 5 (measured))))))
    (testing "the cache is emptied at its limit"
      (let ((measurer (html:make-html-measurer :cache-limit 3))
            (style (canvas:make-text-style)))
        (html:prime-measurer measurer '("a" "b") style)
        (ok (= 2 (html:measurer-cache-count measurer)))
        (html:prime-measurer measurer '("c") style)
        (ok (= 1 (html:measurer-cache-count measurer)))
        (ok (signals (html:make-html-measurer :cache-limit 0) 'type-error))))))

(deftest what-the-measurer-refuses
  (with-test-bridge (bridge)
    (let ((measurer (html:make-html-measurer)))
      (testing "right to left"
        (handler-case (progn (canvas:layout-text measurer "abc" (canvas:make-text-style :direction :rtl) nil)
                             (fail "no condition"))
          (canvas:text-measurement-unsupported (condition)
            (ok (eq :bidi (canvas:text-measurement-unsupported-capability condition)))
            (ok (eq measurer (canvas:text-measurement-unsupported-measurer condition))))))
      (testing "the protocol's checks come first"
        (ok (signals (setf *sink* (canvas:layout-text measurer 12 (canvas:make-text-style) nil)) 'type-error))
        (ok (signals (setf *sink* (canvas:layout-text measurer "a" (canvas:make-text-style) 0)) 'type-error))
        (ok (signals (setf *sink* (canvas:layout-text measurer "a" '(:size -1) nil)) 'canvas:invalid-draw-list))))))

(deftest the-bridge-of-a-measurer
  (let ((bridge (make-test-bridge))
        (style (canvas:make-text-style :size 10)))
    (testing "its own bridge needs no *js-bridge*"
      (canvas:with-text-layout (layout (html:make-html-measurer :bridge bridge) "abc" style)
        (ok (= 15 (canvas:text-layout-width layout)))))
    (testing "with neither, js-bridge-protocol's condition"
      (let ((bridge:*js-bridge* nil))
        (ok (signals (setf *sink* (canvas:layout-text (html:make-html-measurer) "abc" style nil))
                     'bridge:no-js-bridge))))))
