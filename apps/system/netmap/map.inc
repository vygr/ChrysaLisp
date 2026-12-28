;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The Network Map's own workings, with nothing of the window or the
; drawing in them, so that they can be tested with no desktop,
; tests/apps/system/netmap.lisp.
;
; The nodes are a map, a node id to what is known of it: :pos and :vel,
; three doubles each, :system, the id of its machine, :tasks, :busy, how
; hard it works, with :idle and :time that it is worked out from, and :links,
; each (peer_node_id bytes_sent) as the node itself said. The links are a
; map made from those, links, each with its two ends :a and :b, :sent,
; :flow, :heat and :bar. These are worked on where they are, in the names
; the app has them by: global_tasks, links, top_rate, zoom and changed,
; and machines and machine_hues, the machines there are and the hue of each.
; (make-bar) is the app's, the thing a link is drawn with.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")

(defq
	;the bedspring. How hard nodes push apart, how stiff a link is and how
	;long it would be, how much a busy link is more, the pull to the
	;middle, what is lost each step, and the step
	+k_push (n2d 0.02) +k_spring +double_4 +rest +double_1/2 +k_heat +double_1
	+k_middle (n2d 0.3) +damp (n2d 0.85) +dt +double_1/20
	;the bytes a link carries between polls that is no more than idle
	+quiet 4096
	;how much of the way a link's flow goes, each poll, to what it carried
	;in that poll. A fifth, at 4 polls a second, is a second or so
	+ease +double_1/5
	;how far out the furthest node is drawn. The window is 2 from the
	;middle to an edge, where the middle of it all is
	+fit (n2d 1.65)
	;the hues there are round the colors, a sector of them each sixth, and
	;how far apart two machines have to be to be told apart. There is
	;room for 9
	+hue_round 360 +hue_step (/ +hue_round 6) +hue_gap 40
	;how many places (rnd) can give
	+nudge_range 1000)

;a hue's sector, and how far its colour ramps; the steps of (rnd); how
;the top rate decays; the least a spring is; and how near is near enough
(defq +hue_sector (n2d +hue_step) +hue_ramp (n2d 0.75) +nudge_steps (n2d +nudge_range) +rate_decay (n2d 0.97)
	+spring_least (n2d 0.0001) +spring_reach (n2d 0.01))

(defun machine-hue (system)
	; (machine-hue system) -> hue
	;where round the colors a machine is, 0 to 359, from its id, so it is
	;the same on every desktop and every time. A node that has not said
	;what machine it is on is a blue
	(if (< (length system) +node_id_size) 200
		(% (logand (logxor (get-long system 0) (>>> (get-long system 0) 17)
					(get-long system 8) (>>> (get-long system 8) 29)) 0x7fffffff) +hue_round)))

(defun hue-clear (hue hues)
	; (hue-clear hue hues) -> hue
	;a hue that can be told from each of hues, those of the machines that
	;are there already. Two ids can come to hues that are next to each
	;other, and the two machines then look like one. It steps on round
	;till it is clear of them all, and no further than once round, with
	;more machines than there is room for two will be alike
	(defq tries 0)
	(while (and (< tries (const (/ +hue_round +hue_gap)))
			(some (# (< (min (defq d (abs (- hue %0))) (- +hue_round d)) +hue_gap)) hues))
		(setq hue (% (+ hue +hue_gap) +hue_round) tries (inc tries)))
	hue)

(defun hue-color (h)
	; (hue-color hue) -> (r g b)
	;the color at a hue. It is kept bright, and not too deep, it is
	;whitened by how hard a node works
	(defq f (/ (n2d (% h +hue_step)) +hue_sector)
		lo +double_1/4 up (+ lo (* f +hue_ramp))
		down (- +double_1 (* f +hue_ramp)))
	(case (/ h +hue_step)
		(0 (list +double_1 up lo))
		(1 (list down +double_1 lo))
		(2 (list lo +double_1 up))
		(3 (list lo down +double_1))
		(4 (list up lo +double_1))
		(:t (list +double_1 lo down))))

(defun machine-color (system)
	; (machine-color system) -> (r g b)
	;the color of a machine by itself, with no other to be told from
	(hue-color (machine-hue system)))

(defun machines-heard (system)
	; (machines-heard system) -> hue
	;a node has said what machine it is on. A machine that is new is
	;given its hue, clear of those that are there, and keeps it while it
	;is there, so none changes color as others come and go. machines and
	;machine_hues are the app's, side by side
	(unless (defq at (find system machines))
		(setq at (length machines))
		(push machine_hues (hue-clear (machine-hue system) machine_hues))
		(push machines system))
	(elem-get machine_hues at))

(defun machines-prune ()
	; (machines-prune)
	;a machine with no node left is gone, and its hue is free again
	(defq there (list))
	(. global_tasks :each (lambda (key node) (merge there (list (get :system node)))))
	(defq keep (reduce! (# (if (find %1 there) (push %0 (!)) %0)) (list machines) (list)))
	(setq machine_hues (map (# (elem-get machine_hues %0)) keep)
		machines (map (# (elem-get machines %0)) keep)))

(defun node-busy (node idle time)
	; (node-busy node idle time) -> node
	;how hard a node works, :busy, none to all of it. A task count does
	;not say, most tasks are asleep, and one that is flat out is one. It
	;is what of the time since it was last asked the node was not idle,
	;by its own clock, and half of what that was before, so it does not
	;flicker. A node that gives no time, time of 0, is left as it is
	(defq span (- time (get :time node)))
	(and (/= (get :time node) 0) (> span 0)
		(def node :busy (* +double_1/2 (+ (get :busy node)
					(/ (n2d (max 0 (min span (- span (- idle (get :idle node)))))) (n2d span))))))
	(def node :idle idle :time time)
	node)

(defun rnd ()
	;somewhere between -1/2 and 1/2
	(/ (n2d (- (random +nudge_range) (const (/ +nudge_range 2)))) +nudge_steps))

(defun links-gather ()
	;the links there are, from what each end says, each once, with how
	;much mail both ends have put on it. How fast that is growing, taken
	;over a second or so, is its flow, and its flow set against the most
	;there has been of late is how hot it is. So heat comes up and goes
	;down smoothly, a flow that lasts is hotter than a burst, and the
	;bedspring is not tugged about
	(defq seen (Fmap 31) now (pii-time))
	(. global_tasks :each (lambda (key node)
			(each (lambda ((peer sent))
					(when (. global_tasks :find peer)
						(defq name (if (< (cmp key peer) 0) (cat key peer) (cat peer key)))
						(. seen :insert name (+ sent (ifn (. seen :find name) 0)))))
				(get :links node))))
	(defq old links)
	(setq links (Fmap 31))
	(. seen :each (lambda (name sent)
			(unless (defq link (. old :find name))
				(setq changed :t)
				(def (setq link (env 1)) :a (slice name 0 +node_id_size) :b (slice name +node_id_size -1)
					:sent sent :flow +double_0 :heat +double_0
					:bar (make-bar)))
			;the most there has been is of what a poll carried, not of the
			;flow, or the busiest link would be white the moment it began
			(defq rate (n2d (max 0 (- sent (get :sent link)))) flow (get :flow link)
				flow (+ flow (* (- rate flow) +ease)))
			(setq top_rate (max top_rate rate))
			(def link :sent sent :flow flow :heat (/ flow top_rate))
			(. links :insert name link)))
	(if (/= (. links :size) (. old :size)) (setq changed :t))
	;the busiest fades, so a burst long gone does not leave all else cold
	;but not to nothing, or the pings of an idle network would be hot
	(setq top_rate (max (const (n2d +quiet)) (* top_rate +rate_decay))))

(defun map-spring-step ()
	;a step of the bedspring
	(defq nodes (list) forces (list))
	(. global_tasks :each (lambda (key node) (push nodes node)
			(push forces (nums-scale (get :pos node) (neg +k_middle)))))
	;every node pushes every other away
	(each! (lambda (node force)
			(defq i (!) p (get :pos node))
			(each! (lambda (node1 force1)
					(defq d (nums-sub p (get :pos node1)) d2 (+ (nums-dot d d) +spring_least)
						f (nums-scale d (/ +k_push (* d2 (sqrt d2)))))
					(nums-add force f force)
					(nums-sub force1 f force1))
				(list nodes forces) (inc i)))
		(list nodes forces))
	;every link pulls its two ends to the length it would be, a hot one
	;harder and to a shorter length
	(. links :each (lambda (name link)
			(when (and (defq a (. global_tasks :find (get :a link)))
					(defq b (. global_tasks :find (get :b link))))
				(defq d (nums-sub (get :pos b) (get :pos a)) len (sqrt (+ (nums-dot d d) +spring_least))
					warm (+ +double_1 (* +k_heat (get :heat link)))
					f (nums-scale d (/ (* +k_spring warm (- len (/ +rest warm))) len))
					fa (elem-get forces (find a nodes)) fb (elem-get forces (find b nodes)))
				(nums-add fa f fa)
				(nums-sub fb f fb))))
	(defq reach +spring_reach middle (doubles +double_0 +double_0 +double_0))
	(each (lambda (node force)
			(defq vel (get :vel node) pos (get :pos node))
			(nums-scale (nums-add vel (nums-scale force +dt) vel) +damp vel)
			(nums-add pos (nums-scale vel +dt) pos)
			(nums-add middle pos middle))
		nodes forces)
	;kept about its own middle, it does not drift off
	(when (nempty? nodes)
		(nums-scale middle (/ +double_1 (n2d (length nodes))) middle)
		(each (lambda (node)
				(defq pos (get :pos node))
				(nums-sub pos middle pos)
				(setq reach (max reach (nums-dot pos pos)))) nodes))
	;how big it all is, so that it can be drawn to fit, eased
	(setq zoom (+ zoom (* (- (/ +fit (sqrt reach)) zoom) +double_1/10))))
