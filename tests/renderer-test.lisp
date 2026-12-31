(in-package #:canvas-backend-html/tests)

(deftest one-picture-is-one-call
  (with-test-bridge (bridge)
    (let* ((renderer (html:make-html-renderer))
           (list (canvas:make-draw-list (canvas:draw-rect 0 0 4 4 *red*) (canvas:draw-oval 0 0 4 4 *red*)))
           (drawn (canvas:render-draw-list renderer list "main" :scale 3/2)))
      (ok (equal list drawn) "the answer is the list as it was drawn")
      (ok (equal '("canvas.draw") (mapcar #'car (bridge:loopback-calls bridge))))
      (let ((arguments (first (calls bridge "canvas.draw"))))
        (ok (string= "main" (gethash "canvas" arguments)))
        (ok (= 1.5d0 (gethash "scale" arguments)))
        (ok (eq t (gethash "clear" arguments)))
        (ok (= 2 (length (gethash "ops" arguments)))))
      (canvas:render-draw-list renderer list "main" :clear nil)
      (let ((arguments (second (calls bridge "canvas.draw"))))
        (ok (= 1 (gethash "scale" arguments)))
        (ok (null (gethash "clear" arguments)))))))

(deftest arguments-are-checked-before-javascript
  (with-test-bridge (bridge)
    (let ((renderer (html:make-html-renderer))
          (list (canvas:make-draw-list (canvas:draw-rect 0 0 4 4 *red*))))
      (ok (signals (canvas:render-draw-list renderer list :main) 'type-error))
      (ok (signals (canvas:render-draw-list renderer list "main" :scale 0) 'type-error))
      (ok (signals (canvas:render-draw-list renderer '((:rect 1)) "main") 'canvas:invalid-draw-list))
      (ok (null (bridge:loopback-calls bridge))))))

(deftest the-texts-of-a-picture-are-measured-together
  (with-test-bridge (bridge)
    (let* ((renderer (html:make-html-renderer))
           (small (canvas:make-text-style :size 10))
           (large (canvas:make-text-style :size 20))
           (list (canvas:make-draw-list (canvas:draw-text "one" 0 0 small) (canvas:draw-text "two" 0 20 small)
                                        (canvas:draw-text "three" 0 40 large))))
      (canvas:render-draw-list renderer list "main")
      (ok (equal '("canvas.measure" "canvas.measure" "canvas.draw")
                 (mapcar #'car (bridge:loopback-calls bridge)))
          "one call a font, then the picture")
      (canvas:render-draw-list renderer list "main")
      (ok (= 2 (length (calls bridge "canvas.measure"))) "the second picture measures nothing"))))

(deftest the-measurer-of-a-renderer
  (with-test-bridge (bridge)
    (testing "its own is an html-measurer on the same bridge"
      (let* ((other (make-test-bridge))
             (renderer (html:make-html-renderer :bridge other)))
        (ok (typep (canvas:renderer-measurer renderer) 'html:html-measurer))
        (ok (eq other (html:html-measurer-bridge (canvas:renderer-measurer renderer))))
        (ok (eq other (html:html-renderer-bridge renderer)))))
    (testing "another measurer lays the texts out, and nothing is measured"
      (let ((renderer (html:make-html-renderer :measurer (canvas:make-fixed-measurer))))
        (ok (string= (units-json (html:encode-draw-list
                                  renderer (canvas:make-draw-list
                                            (canvas:draw-text "ab" 0 0 (canvas:make-text-style :size 10)))))
                     "[[\"text\",\"400 10px sans-serif\",\"rgb(0,0,0)\",10,[],[[\"ab\",0,10,10]]]]"))
        (ok (null (bridge:loopback-calls bridge)))))))

(deftest a-chart
  (with-test-bridge (bridge)
    (let* ((renderer (html:make-html-renderer))
           (chart (canvas:make-chart :line
                                     :series (list (canvas:make-series "a" '((1 . 2) (2 . 3) (3 . 1)))
                                                   (canvas:make-series "b" '((1 . 1) (2 . 2) (3 . 4))))
                                     :title "Two lines"))
           (list (canvas:chart-draw-list chart :measurer (canvas:renderer-measurer renderer)))
           (drawn (canvas:render-draw-list renderer list "chart" :scale 2)))
      (ok (equal list drawn))
      (let ((ops (gethash "ops" (first (calls bridge "canvas.draw")))))
        (ok (= (length list) (length ops)))
        (ok (find "Two lines" ops
                  :test (lambda (title op)
                          (and (string= "text" (aref op 0))
                               (find title (aref op 5) :test #'string= :key (lambda (line) (aref line 0))))))
            "the title is a line of a text")
        (ok (stringp (json:encode ops)))))))

(deftest a-failure-of-javascript
  (with-test-bridge (bridge)
    (bridge:loopback-register bridge "canvas.draw" (lambda (arguments)
                                                     (declare (ignore arguments))
                                                     (error "no canvas main")))
    (let ((renderer (html:make-html-renderer))
          (list (canvas:make-draw-list (canvas:draw-rect 0 0 4 4 *red*))))
      (testing "is js-bridge-protocol's condition, with its restarts"
        (ok (signals (canvas:render-draw-list renderer list "main") 'bridge:js-call-error))
        (ok (equal list (handler-bind ((bridge:js-call-error (lambda (condition) (use-value :null condition))))
                          (canvas:render-draw-list renderer list "main"))))))))
