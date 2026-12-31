(in-package #:canvas-backend-html/tests)

;;; Golden batches: what js/html-canvas.js reads, as JSON text.

(defparameter *red* (canvas:make-draw-color 255 0 0))

(deftest a-batch-has-integers-only
  (with-test-bridge (bridge)
    (let ((batch (html:encode-draw-list
                  (html:make-html-renderer)
                  (canvas:make-draw-list
                   (canvas:draw-rect 1/3 0.5 10 2.25d0 (canvas:make-draw-color 0 0 0 0.5))
                   (canvas:draw-text "ab" 0 0 (canvas:make-text-style :size 12.5))))))
      (labels ((integers-p (x)
                 (typecase x
                   (string t)
                   (vector (every #'integers-p x))
                   (integer t)
                   (real nil)
                   (t t))))
        (ok (integers-p batch)))
      (testing "in 1/1024ths, rounded"
        (ok (equalp #(341 512 10240 2304) (subseq (aref batch 0) 1 5)))))))
(defparameter *half-blue* (canvas:make-draw-color 0 0 255 1/2))

(deftest shapes-and-paints
  (with-test-bridge (bridge)
    (testing "a fill, and a ratio as a double"
      (ok (string= (batch-json (canvas:make-draw-list (canvas:draw-rect 1 2 61/2 40 *red*)))
                   "[[\"rect\",1,2,30.5,40,[\"f\",\"rgb(255,0,0)\",0]]]")))
    (testing "a stroke with all its parts, an alpha"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-rounded-rect 0 0 10 10 2
                                               (canvas:make-stroke-paint *half-blue* :width 3/2 :cap :round :join :bevel
                                                                                    :dashes '(4 2) :dash-offset 1 :blur 2))))
                   "[[\"rrect\",0,0,10,10,[2,2,2,2],[\"s\",\"rgba(0,0,255,0.5)\",1.5,\"round\",\"bevel\",4,[4,2],1,2]]]")))
    (testing "an oval and a line; a colour on a line is a stroke 1 wide"
      (ok (string= (batch-json (canvas:make-draw-list (canvas:draw-oval 0 0 8 6 *red*)
                                                      (canvas:draw-line 0 0 5 5 *red*)))
                   "[[\"oval\",0,0,8,6,[\"f\",\"rgb(255,0,0)\",0]],[\"line\",0,0,5,5,[\"s\",\"rgb(255,0,0)\",1,\"butt\",\"miter\",4,[],0,0]]]")))
    (testing "gradients"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-rect 0 0 4 4 (canvas:make-linear-gradient 0 0 4 0 (list (list 0 *red*) (list 1 *half-blue*))))
                     (canvas:draw-rect 0 0 4 4 (canvas:make-radial-gradient 2 2 2 (list (list 0 *red*) (list 1/4 *red*) (list 1 *half-blue*))))))
                   "[[\"rect\",0,0,4,4,[\"f\",[\"l\",0,0,4,0,[[0,\"rgb(255,0,0)\"],[1,\"rgba(0,0,255,0.5)\"]]],0]],[\"rect\",0,0,4,4,[\"f\",[\"r\",2,2,2,[[0,\"rgb(255,0,0)\"],[0.25,\"rgb(255,0,0)\"],[1,\"rgba(0,0,255,0.5)\"]]],0]]]")))
    (testing "a path with every kind of segment"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-path (list (canvas:path-move 0 0) (canvas:path-line 10 0)
                                             (canvas:path-quad 12 2 10 4) (canvas:path-cubic 8 6 4 6 2 4)
                                             (canvas:path-arc 0 0 10 10 0 -90) (canvas:path-close))
                                       *red* :fill-rule :evenodd)))
                   "[[\"path\",[[\"M\",0,0],[\"L\",10,0],[\"Q\",12,2,10,4],[\"C\",8,6,4,6,2,4],[\"A\",0,0,10,10,0,-90],[\"Z\"]],\"evenodd\",[\"f\",\"rgb(255,0,0)\",0]]]")))
    (testing "a shadow has its shape without a paint"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-shadow (canvas:draw-rounded-rect 1 1 8 8 '(1 2 3 4) *red*) *half-blue* :blur 3 :dx 1 :dy 2)))
                   "[[\"shadow\",[\"rrect\",1,1,8,8,[1,2,3,4]],\"rgba(0,0,255,0.5)\",3,1,2]]")))
    (ok (null (bridge:loopback-calls bridge)) "no call of JavaScript without a text")))

(deftest state-operations
  (with-test-bridge (bridge)
    (ok (string= (batch-json
                  (canvas:make-draw-list
                   (canvas:draw-save) (canvas:draw-translate 1 2) (canvas:draw-scale 2) (canvas:draw-rotate 90)
                   (canvas:draw-transform 1 0 0 1 5 6) (canvas:draw-clip-rect 0 0 4 4)
                   (canvas:draw-clip-rounded-rect 0 0 4 4 1)
                   (canvas:draw-clip-path (list (canvas:path-move 0 0) (canvas:path-line 4 0) (canvas:path-line 4 4)))
                   (canvas:draw-layer 1/2) (canvas:draw-restore) (canvas:draw-restore)))
                 "[[\"save\"],[\"translate\",1,2],[\"scale\",2,2],[\"rotate\",90],[\"transform\",1,0,0,1,5,6],[\"clip-rect\",0,0,4,4],[\"clip-rrect\",0,0,4,4,[1,1,1,1]],[\"clip-path\",[[\"M\",0,0],[\"L\",4,0],[\"L\",4,4]],\"nonzero\"],[\"layer\",0.5],[\"restore\"],[\"restore\"]]"))))

(deftest texts
  (with-test-bridge (bridge)
    (testing "a text goes line by line, where the measurer has it"
      (ok (string= (batch-json (canvas:make-draw-list
                                (canvas:draw-text (format nil "Hi ~%yo") 10 20 (canvas:make-text-style :size 10))))
                   "[[\"text\",\"400 10px sans-serif\",\"rgb(0,0,0)\",10,[],[[\"Hi\",10,30,10],[\"yo\",10,45,10]]]]")))
    (testing "font, colour, decoration, alignment in the wrap width"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-text "ab" 0 0
                                       (canvas:make-text-style :families '("Fira Sans" "serif") :size 20 :weight 700
                                                               :slant :italic :color *half-blue*
                                                               :decoration '(:line-through :underline) :align :center)
                                       :width 100)))
                   "[[\"text\",\"italic 700 20px \\\"Fira Sans\\\", serif\",\"rgba(0,0,255,0.5)\",20,[\"underline\",\"line-through\"],[[\"ab\",40,20,20]]]]")))
    (testing "an ellipsis after the last line that was kept"
      (ok (string= (batch-json
                    (canvas:make-draw-list
                     (canvas:draw-text "aa bb cc" 0 0 (canvas:make-text-style :size 10 :max-lines 2 :ellipsis "...")
                                       :width 10)))
                   "[[\"text\",\"400 10px sans-serif\",\"rgb(0,0,0)\",10,[],[[\"aa\",0,10,10],[\"bb...\",0,25,10]]]]")))
    (testing "a blank line sends nothing"
      (ok (string= (batch-json (canvas:make-draw-list
                                (canvas:draw-text (format nil "~%  ~%") 0 0 (canvas:make-text-style :size 10))))
                   "[[\"text\",\"400 10px sans-serif\",\"rgb(0,0,0)\",10,[],[]]]")))))

(deftest css-fonts
  (ok (string= (html:font-css (canvas:make-text-style)) "400 13px sans-serif"))
  (ok (string= (html:font-css (canvas:make-text-style :size 25/2 :families '("A \"b\" \\c" "MONOSPACE")))
               "400 12.5px \"A \\\"b\\\" \\\\c\", monospace"))
  (ok (string= (html:font-css (canvas:make-text-style :size 1/3)) "400 0.3333px sans-serif")))

(deftest what-is-not-drawn
  (with-test-bridge (bridge)
    (let ((renderer (html:make-html-renderer))
          (rtl (canvas:make-draw-list (canvas:draw-text "abc" 0 0 (canvas:make-text-style :direction :rtl))))
          (foreign (canvas:make-draw-list (canvas:draw-image "picture.png" 0 0 4 4))))
      (testing "a text from right to left is refused, with canvas-protocol's restarts"
        (ok (signals (setf *sink* (html:encode-draw-list renderer rtl)) 'canvas:unsupported-draw-operation))
        (ok (equalp #() (handler-bind ((canvas:unsupported-draw-operation #'canvas:skip-operation))
                          (html:encode-draw-list renderer rtl)))))
      (testing "an image that is not an html-image is refused; the placeholder is its outline"
        (ok (signals (setf *sink* (html:encode-draw-list renderer foreign)) 'canvas:unsupported-draw-operation))
        (ok (string= (units-json (handler-bind ((canvas:unsupported-draw-operation #'canvas:use-placeholder))
                                   (html:encode-draw-list renderer foreign)))
                     "[[\"rect\",0,0,4,4,[\"s\",\"rgb(128,128,128)\",1,\"butt\",\"miter\",4,[],0,0]]]")))
      (testing "an invalid draw list is canvas-protocol's condition"
        (ok (signals (setf *sink* (html:encode-draw-list renderer '((:rect 1)))) 'canvas:invalid-draw-list))))))

(deftest every-conformance-case-encodes
  (with-test-bridge (bridge)
    (let* ((renderer (html:make-html-renderer))
           (count 0)
           (cases (canvas:draw-conformance-cases
                   :measurer (canvas:renderer-measurer renderer)
                   :image (lambda (description)
                            (destructuring-bind (&key width height pixels) description
                              (html:make-html-image (format nil "case-~D" (incf count)) width height pixels))))))
      (ok (= 41 (length cases)))
      (ok (every (lambda (case)
                   (let ((text (json:encode (html:encode-draw-list renderer (getf case :draw-list)))))
                     (and (stringp text) (char= #\[ (char text 0)))))
                 cases))
      (ok (plusp count) "the image cases made their images")
      (testing "every kind of operation that the cases use has a name the JavaScript side reads"
        (let ((names '()))
          (dolist (case cases)
            (loop for operation across (html:encode-draw-list renderer (getf case :draw-list))
                  do (pushnew (aref operation 0) names :test #'string=)))
          (ok (equal (sort names #'string<)
                     '("clip-path" "clip-rect" "clip-rrect" "image" "layer" "line" "oval" "path" "rect"
                       "restore" "rotate" "rrect" "save" "scale" "shadow" "text" "transform" "translate"))))))))
