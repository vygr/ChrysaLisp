(report-header "Whiteboard pointers: the library by itself, on a node with no desktop")
;nothing before it, so what it needs and does not import is an error here
(import "lib/cwb/pointer.inc")

(assert-eq "a pointer's id is its device over its contact" (<< 1 +gui_device_shift) +ptr_contacts)
(assert-list-eq "the device and contact of the mouse, a pen named by a small number, a third finger, and one of another origin, above 32 bits"
	(list 0 0 9 0 0x2000000 2 0x302000000 2)
	(reduce (# (push %0 (ptr-device %1) (ptr-contact %1))) (list 0 9 0x2000002 0x302000002) (list)))

;what a press's buttons are, worked out in one place
(assert-list-eq "a finger is all its device, none held is the main, the middle of a mouse both, but of a pen itself"
	(list (list :nil) (list +button_left) (list +button_left +button_right) (list +button_middle))
	(list (ptr-roles :touch 1) (ptr-roles :mouse 0) (ptr-roles :mouse +button_middle) (ptr-roles :pen +button_middle)))
(assert-list-eq "read by its main role: the middle as the left, none as the left, a finger as it is" (list +button_left +button_left 1)
	(map (# (elem-get (ptr-main %0) +pev_buttons))
		(list (ptr-event 0 :mouse +button_middle 0 0) (ptr-event 0 :mouse 0 0 0) (ptr-event 0x1000001 :touch 1 0 0))))
(assert-list-eq "what a press colours: the main the outline, the second the fill, both, a finger what shows" '(:stroke :fill :both :ink)
	(map (const ptr-part) (list (ptr-event 0 :mouse +button_left 0 0) (ptr-event 0x2000000 :pen +button_right 0 0)
			(ptr-event 0 :mouse +button_middle 0 0) (ptr-event 0x1000001 :touch 1 0 0))))
(assert-eq "a key is found only where keys are, (:tool :pen :pen 3)" 3 (ptr-at '(:tool :pen :pen 3) :pen))

;;;;;;;;;;
; bindings
;;;;;;;;;;

(defun pt-is (binds id kind buttons key) (. binds :value (ptr-event id kind buttons 0 0) key))
(assert-list-eq "a pen draws, its other end and the button on its side rub out, a finger moves things, the mouse draws with its left and moves with its right"
	'(:pen :eraser :eraser :hand :pen :hand)
	(map (lambda ((id kind buttons)) (pt-is (bindings-default) id kind buttons :tool))
		(list (list 1 :pen 1) (list 2 :eraser 1) (list 1 :pen +button_right) (list 0x1000003 :touch 1)
			(list 0 :mouse +button_left) (list 0 :mouse +button_right))))
;Chris: "The toolbar should really be a place for a device/button combo to
;have its bound action changed"
(defq pt_set (bindings-default))
(. pt_set :set :pen 0x2000000 +button_left :color 0xffff0000)
(. pt_set :set :pen 0x2000000 +button_left :width 9.0)
(assert-list-eq "a pen's tip set red, then wider, is both and still draws, its barrel still rubs out, and another pen is not red" '(0xffff0000 9.0 :pen :eraser :nil)
	(list (pt-is pt_set 0x2000000 :pen +button_left :color) (pt-is pt_set 0x2000000 :pen +button_left :width)
		(pt-is pt_set 0x2000000 :pen +button_left :tool) (pt-is pt_set 0x2000000 :pen +button_right :tool)
		(pt-is pt_set 0x3000000 :pen +button_left :color)))
;a slot holds a pen or an ink, never both, and a mode makes a pen of what was a hand
(defq pt_slot (.-> (Bindings) (:bind :mouse 0 +button_left (list :tool :hand :pen 3 :width 2.0))
	(:bind :mouse :nil (bit-mask +button_left +button_right) (list :tool :both))))
(defun pt-slot () (map (# (pt-is pt_slot 0 :mouse +button_left %0)) '(:tool :pen :color :width)))
(defq pt_slots (list (progn (. pt_slot :set :mouse 0 +button_left :color 0xff00ff00) (pt-slot))))
(push pt_slots (progn (. pt_slot :set :mouse 0 +button_left :pen 5) (pt-slot)))
(assert-list-eq "an ink puts the pen of its slot away, and a pen the ink, the rest as it was"
	(list (list :hand :nil 0xff00ff00 2.0) (list :hand 5 :nil 2.0)) pt_slots)
(. pt_slot :set :mouse 0 +button_left :mode :rect)
(assert-list-eq "a mode set makes a hand a pen, and a rule of two buttons wants both" '(:pen :nil)
	(list (pt-is pt_slot 0 :mouse +button_left :tool) (pt-is pt_slot 0 :mouse +button_right :tool)))
(defq pt_panel (.-> (Bindings) (:bind :nil :nil :nil '(:color 1)) (:bind :touch (ptr-device 0x2000003) :nil '(:color 2))))
(assert-list-eq "what a panel is bound to is every finger of it, and no finger of another" '(2 2 1)
	(map (# (pt-is pt_panel %0 :touch 1 :color)) '(0x2000000 0x2000007 0x4000000)))
(. pt_panel :unbind :touch 0x4000000 :nil)
(defq pt_unbound (list (pt-is pt_panel 0x2000000 :touch 1 :color)))
(. pt_panel :unbind :touch 0x2000000 :nil)
(assert-list-eq "a rule that is not there taken out changes nothing, one that is lets the rule under it hold" '(2 1)
	(push pt_unbound (pt-is pt_panel 0x2000000 :touch 1 :color)))

;;;;;;;;;
; a stage
;;;;;;;;;

;a stage of two actors, a box at the front and all of it behind
(defclass Pt-actor (x y x1 y1) (Actor)
	(def this :box (list x y x1 y1) :got (list) :left (list))
	(defmethod :hit (x y &optional event)
		(bind '(bx by bx1 by1) (get :box this))
		(and (>= x bx) (>= y by) (< x bx1) (< y by1)))
	(defmethod :pointers (stage events)
		(push (get :got this) (map (# (list (elem-get %0 +pev_id) (elem-get %0 +pev_buttons))) events))
		this)
	(defmethod :leave (stage id) (push (get :left this) id) this))
(defq pt_stage (Stage) pt_back (Pt-actor 0.0 0.0 1000.0 1000.0) pt_front (Pt-actor 100.0 100.0 200.0 200.0))
(.-> pt_stage (:add pt_back) (:add pt_front))
(defun pt-go (&rest events) (. pt_stage :pointers (map (# (apply (const ptr-event) %0)) events)))
;two pointers at once, one on each, then the pen moves off the front one, still down, comes up, and moves
(pt-go '(1 :pen 1 150 150) '(0x1000002 :touch 1 50 50))
(pt-go '(1 :pen 1 50 60))
(pt-go '(1 :pen 0 50 60))
(pt-go '(1 :pen 0 50 61))
(assert-list-eq "each actor is given its own, a pointer that is down stays with the one it went down on till it is up, and that one is told it has left"
	'((((1 1)) ((1 1)) ((1 0))) (((16777218 1)) ((1 0))) (1))
	(list (get :got pt_front) (get :got pt_back) (get :left pt_front)))
(pt-go '(0x1000005 :touch 1 110 110) '(0x1000006 :touch 1 190 190))
(assert-list-eq "two fingers on one actor are given to it together" '((16777221 1) (16777222 1)) (last (get :got pt_front)))
(. pt_stage :sub pt_front)
(assert-true "an actor taken off has nothing" (eql pt_back (. pt_stage :hit 150.0 150.0)))

;the order of the stage, and a contact handed on to what is behind
(defq pt_said (list) pt_stage (Stage))
(defclass Pt-says (name x y x1 y1) (Pt-actor x y x1 y1)
	(def this :name name)
	(defmethod :pointers (stage events)
		(push pt_said (cat (list (get :name this)) (map (# (elem-get %0 +pev_id)) events)))
		this))
(defq pt_all (Pt-says :all 0.0 0.0 100.0 100.0) pt_left (Pt-says :left 0.0 0.0 50.0 100.0) pt_top (Pt-says :top 0.0 0.0 100.0 50.0))
(.-> pt_stage (:add pt_left) (:add pt_top) (:add_back pt_all))
(defun pt-names (actors) (map (# (get :name %0)) actors))
(defun pt-heard (&rest events)
	; (pt-heard event ...) -> ((name id ...) ...)
	(clear pt_said) (apply (const pt-go) events) (cat pt_said))
(assert-list-eq "one put at the back is behind all, and put there again, or at the front, is there the once" '((:all :left :top) (:left :all :top) (:all :top :left))
	(list (pt-names (. pt_stage :get_actors))
		(pt-names (. (. pt_stage :add_back pt_left) :get_actors))
		(pt-names (. (.-> pt_stage (:add pt_left) (:add_back pt_all)) :get_actors))))
(assert-list-eq "of a batch the front one is told first, whichever came first, each of all its own" '((:left 2 4) (:top 3) (:all 1))
	(pt-heard '(1 :pen 1 80 80) '(2 :pen 1 10 80) '(3 :pen 1 80 10) '(4 :pen 1 10 10)))
(assert-list-eq "and so in any order they come" '(((:left 6) (:top 7) (:all 5)) ((:left 6) (:top 7) (:all 5)))
	(list (pt-heard '(7 :pen 0 80 10) '(5 :pen 0 80 80) '(6 :pen 0 10 80))
		(pt-heard '(6 :pen 0 10 80) '(5 :pen 0 80 80) '(7 :pen 0 80 10))))
;handed on, it goes to the next behind that is under it, and is that one's from then
(defq pt_down (list (ptr-event 4 :pen 1 10 10)))
(clear pt_said)
(assert-list-eq "handed on by the front one, to the next it is on, then to the last, then to none" '(:top :all :nil)
	(map (# (if (defq next (. pt_stage :pass %0 4 pt_down)) (get :name next))) (list pt_left pt_top pt_all)))
(assert-list-eq "each was given it as it went down, and it is the last one's" '((:top 4) (:all 4) :all)
	(push (cat pt_said) (get :name (. pt_stage :owner 4))))
(clear pt_said)
(assert-list-eq "one that is not on the stage hands on nothing, and one is passed over that it is not on" '(:nil :all)
	(list (. pt_stage :pass pt_front 2 pt_down)
		(get :name (. pt_stage :pass pt_left 2 (list (ptr-event 2 :pen 1 10 80))))))
;an actor taken off has none of the pointers that were down on it
(. pt_stage :sub pt_top)
(assert-list-eq "what was down on one taken off is nobody's, and next is what it is over" '(:nil ((:all 3)))
	(list (. pt_stage :owner 3) (pt-heard '(3 :pen 1 80 10))))

;an actor's own zones: two boxes that overlap, and one off by itself
(defclass Pt-zoned () (Actor)
	(def this :key 1 :wide 10.0)
	(defmethod :zones_key () (get :key this))
	(defmethod :zones ()
		(defq w (get :wide this))
		(list (list :first (list (list 0.0 0.0 w 0.0 w 10.0 0.0 10.0)))
			(list :second (list (list 5.0 0.0 20.0 0.0 20.0 10.0 5.0 10.0) (list 40.0 40.0 50.0 40.0 50.0 50.0 40.0 50.0))))))
(defq pt_zoned (Pt-zoned))
(assert-list-eq "in one zone, in two the first, in the other's far part, and in none" '(:first :first :second :second :nil)
	(map (lambda ((x y)) (. pt_zoned :zone_at x y)) '((2.0 5.0) (7.0 5.0) (15.0 5.0) (45.0 45.0) (30.0 30.0))))
(assert-list-eq "it is hit on its zones, and not between them though in the box round them" '(:t :t :nil :nil)
	(map (lambda ((x y)) (if (. pt_zoned :hit x y) :t)) '((2.0 5.0) (45.0 45.0) (30.0 30.0) (60.0 5.0))))
(def pt_zoned :wide 4.0)
(defq pt_kept (. pt_zoned :zone_at 4.5 5.0))
(def pt_zoned :key 2)
(assert-list-eq "its zones are kept till it says they are others" '(:first :nil) (list pt_kept (. pt_zoned :zone_at 4.5 5.0)))
(defclass Pt-nowhere () (Actor))
(assert-eq "one of no zones is nowhere" :nil (. (Pt-nowhere) :hit 0.0 0.0))
