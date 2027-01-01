(report-header "How smooth what is drawn is")
(import "lib/gpu/smooth.inc")

;what it is given to draw by, that only keeps what it is asked, and the buttons
(defclass Asked () :nil
	(def this :asked (list) :had 0 :render this)
	(defmethod :gpu? () :t)
	(defmethod :draw (vals reads rays kind &optional space) (push (get :asked this) (list rays kind)) this)
	(defmethod :draw_still (vals reads &optional anew space) (push (get :asked this) (if anew :anew :more)) (def this :had (if anew 4 (inc (get :had this))))))
(defclass Bar () :nil
	(def this :on 0)
	(defmethod :set_selected (on) (def this :on on) this)
	(defmethod :get_selected () (get :on this))
	(defmethod :dirty () this)
	(defmethod :children () (list this)))

(defun asked-by (kind rung rays &rest moves)
	; (asked-by +smooth rung rays moving ...) -> (asked ...)
	(defq lit (Asked) smooth (Smooth lit (list (Bar) (Bar)) (list kind rung rays)))
	(each (# (. smooth :draw '() '() %0)) moves)
	(get :asked lit))

(assert-list-eq "its edges as it moves, all of it held still, and begun again after it moves" (list (list 4 +smooth_edges) :anew :more (list 4 +smooth_edges) :anew)
	(asked-by +smooth_edges 0 0 :t :nil :nil :t :nil))
(assert-list-eq "all of it as it moves, by fewer rays further down the ladder" (list (list 2 +smooth_all)) (asked-by +smooth_all 2 0 :t))
(assert-list-eq "so many if it is told, wherever the ladder is, and still the best there is held still" (list (list 3 +smooth_edges) :anew) (asked-by +smooth_edges 2 3 :t :nil))
(assert-list-eq "none of it, held still too" (list (list 1 +smooth_off) (list 1 +smooth_off)) (asked-by +smooth_off 0 4 :t :nil))

;held still it is done, once it has all there is to gain, and at once if it is not smoothed
(defq bar (Bar) button (Bar) smooth (Smooth (Asked) (list bar button)))
(assert-list-eq "its button goes from a hunt through how many, and back" '(("2" 2) ("3" 3) ("4" 4) ("A" 4)) (map (lambda (&ignore) (. smooth :next) (list (get :text button) (. smooth :rays))) '(1 2 3 4)))
(assert-list-eq "what is kept of it makes another like it" (list +smooth_edges 0 0) (. (Smooth (Asked) (list (Bar) (Bar)) (. smooth :kept)) :kept))
(assert-eq "the shader has a ray for each there may be" +sub_frames_most +lit_rays_most)
(defq drawn 0)
(until (. smooth :done?) (. smooth :draw '() '() :nil) (++ drawn))
(assert-eq "frames till it is done" (- +smooth_still 3) drawn)
(. bar :set_selected +smooth_off)
(assert-true "and a button begins it again" (not (. (. smooth :pick) :done?)))
(assert-true "done at once with none" (. (. smooth :draw '() '() :nil) :done?))
;a rate says nothing of a second it was still for some of, nor of one it has been still for, held, with no frame given
(def smooth :moved_from 0)
(defq rested (. smooth :fit 0))
(.-> smooth (:draw '() '() :nil) (:draw '() '() :t))
(assert-list-eq "no rate of what is still, however long it is, or just was" '(:nil :nil) (list rested (. smooth :fit 10)))
