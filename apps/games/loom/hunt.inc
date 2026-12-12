;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What moves hunting the player: our own, not the game's. A level's floor as
; a graph of lib/nav, a node each subsector, at the middle of its floor,
; linked to each it may be walked into: across a line of two sides not
; flagged to block, or across the subsector's own edge where there is no
; line; whether a step or a door is in the way is asked as a route is
; found, of the sectors as they are then, so a door that shuts shuts it.
;
; One that sees the player, or hears a shot near it, wakes: a body of the
; walk's world, walk.inc, that the world slides along what is in its way,
; and a Nav of lib/nav that follows the route of least cost to where the
; player is, asked again every so often. Seeing the player near enough, it
; stops and aims, and shoots: what it hits by how far off the player is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nav/nav.inc")
(import "lib/math/bsp.inc")
(import "./walk.inc")
(import "lib/consts/numbers.inc")

;module
(env-push)

;a step a thing climbs and the room it needs, the flags of a line that
;keep what moves out, how far past an edge a neighbour is looked for, and
;how near a line a place is on it
(defq +hunt_step 24 +hunt_room 56 +hunt_blocks 3 +hunt_probe +double_1 +hunt_on +double_1/2
	;a plain door's special, and a line's flag that it is secret
	+hunt_door 1 +hunt_secret 32
	;how fast one goes, its path's places how far apart, how near is there
	+hunt_cruise (n2d 90) +hunt_spacing (n2d 32) +hunt_near (n2d 32)
	;how often its route is asked again, how near it shoots from, and how
	;near it comes, no nearer, face to face, not in the player's face
	+hunt_route_every +double_1 +hunt_reach (n2d 1536) +hunt_close (n2d 64)
	;how long it aims, how long it rests after a shot at least and more at
	;random, the chance a shot hits at no distance, and what one takes off
	+hunt_aim_for (n2d 0.4) +hunt_rest_least (n2d 1.2) +hunt_rest_more (n2d 1.6) +hunt_hit (n2d 0.7)
	+hunt_hurt_least 3 +hunt_hurt_more 10 +hunt_rnd_of (n2d 1000)
	;a line's flag that it blocks sound, and how many such a noise passes
	+hunt_sound_block 64 +hunt_sound_most 1)

(defun hunt-open? (level leaf x y)
	; (hunt-open? level leaf x y) -> :t | :nil
	;a place on the edge of a leaf's floor may be walked over: on no seg of
	;it, an edge of the tree's, or on one of a line of two sides not
	;flagged to keep what moves out
	(bind '(lines segs leaves corners sides) (gather level :lines :segs :leaves :corners :sides))
	(defq count (elem-get leaves (* leaf 2)) first_seg (elem-get leaves (inc (* leaf 2))))
	(not (some! (lambda ()
			(defq s (* (!) 6) v1 (* 2 (elem-get segs s)) v2 (* 2 (elem-get segs (inc s)))
				x1 (elem-get corners v1) y1 (elem-get corners (inc v1))
				dx (- (elem-get corners v2) x1) dy (- (elem-get corners (inc v2)) y1)
				len (sqrt (+ (* dx dx) (* dy dy))))
			(when (> len +double_0)
				(defq along (/ (+ (* (- x x1) dx) (* (- y y1) dy)) len)
					off (/ (abs (- (* (- x x1) dy) (* (- y y1) dx))) len))
				(when (and (< off +hunt_on) (> along (neg +hunt_on)) (< along (+ len +hunt_on)))
					(defq line (* 7 (elem-get segs (+ s 3))))
					(or (>= (elem-get lines (+ line 6)) (length sides))
						(/= 0 (logand (elem-get lines (+ line 2)) +hunt_blocks))))))
		'() :nil first_seg (+ first_seg count))))

(defun hunt-graph (level cells leaf_sectors)
	; (hunt-graph level cells leaf_sectors) -> (graph node_sectors)
	;a node each leaf with a floor, (bake-cells), at the middle of it on its
	;floor, a place of the world, x up and minus y, linked to each leaf a
	;place just past the middle of an edge of it is in, if it is open
	;there, (hunt-open?); and of each node its sector
	(bind '(bsp sectors) (gather level :bsp :sectors))
	(defq g (graph) node_sectors (nums) leaf_nodes (nums))
	(each (lambda (cell)
			(defq leaf (!))
			(cond
				((empty? cell) (push leaf_nodes -1))
				(:t (defq n (/ (length cell) 2) cx +double_0 cy +double_0 sector (elem-get leaf_sectors leaf))
					(each! (lambda ()
							(setq cx (+ cx (elem-get cell (* 2 (!)))) cy (+ cy (elem-get cell (inc (* 2 (!)))))))
						'() 0 n)
					(push leaf_nodes (graph-node g (doubles (/ cx (n2d n)) (n2d (first (elem-get sectors sector)))
						(neg (/ cy (n2d n))))))
					(push node_sectors sector))))
		cells)
	(each (lambda (cell)
			(defq leaf (!) a (elem-get leaf_nodes leaf) n (/ (length cell) 2))
			(when (>= a 0)
				(each! (lambda ()
						(defq i (* 2 (!)) j (* 2 (% (inc (!)) n))
							x0 (elem-get cell i) y0 (elem-get cell (inc i)) x1 (elem-get cell j) y1 (elem-get cell (inc j))
							dx (- x1 x0) dy (- y1 y0) len (sqrt (+ (* dx dx) (* dy dy))))
						(when (> len +double_1)
							;out of a floor counter clockwise is to the right of its edges
							(defq mx (* (+ x0 x1) +double_1/2) my (* (+ y0 y1) +double_1/2)
								b (elem-get leaf_nodes (bsp-leaf bsp (+ mx (/ (* dy +hunt_probe) len)) (- my (/ (* dx +hunt_probe) len)))))
							(and (>= b 0) (/= a b) (hunt-open? level leaf mx my) (graph-link g a b))))
					'() 0 n)))
		cells)
	(list g node_sectors))

(defun hunt-doors (level)
	; (hunt-doors level) -> nums
	;of each sector, 1 if it is a plain door, behind a line of special 1
	;not flagged secret, one that hunts may open, as the game had it
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq out (fill (nums) (length sectors) 0))
	(each! (lambda ()
			(defq at (* (!) 7) left (elem-get lines (+ at 6)))
			(and (= (elem-get lines (+ at 3)) +hunt_door) (= 0 (logand (elem-get lines (+ at 2)) +hunt_secret))
				(< left (length sides))
				(elem-set out (last (elem-get sides left)) 1)))
		'() 0 (/ (length lines) 7))
	out)

(defun hunt-cost (sectors doors node_sectors g a b)
	; (hunt-cost sectors doors node_sectors g a b) -> :nil | double
	;what the link from node a to b costs now: how far, in one sector; into
	;or out of a plain door, (hunt-doors), twice that, as one that hunts
	;opens it; across two others, :nil if the step between their floors is
	;more than a thing climbs or falls, or the room between them less than
	;it needs, a door of a key shut, a lift up
	(defq far (nav-far (graph-place g a) (graph-place g b))
		sa (elem-get node_sectors a) sb (elem-get node_sectors b))
	(cond
		((= sa sb) far)
		((or (/= 0 (elem-get doors sa)) (/= 0 (elem-get doors sb))) (* far +double_2))
		(:t (bind '(fa ca &ignore) (elem-get sectors sa))
			(bind '(fb cb &ignore) (elem-get sectors sb))
			(and (<= (abs (- fb fa)) +hunt_step) (>= (- (min ca cb) (max fa fb)) +hunt_room) far))))

(defun hunt-make (level cells leaf_sectors)
	; (hunt-make level cells leaf_sectors) -> hunt
	;a level's hunt: (graph cost_fn), the cost of a link as (hunt-cost) has
	;it of the level's sectors as they are when it is asked, and its plain
	;doors, (hunt-doors)
	(bind '(g node_sectors) (hunt-graph level cells leaf_sectors))
	(list g (eval (list 'lambda '(g a b)
		(list (const hunt-cost) (list 'quote (. level :find :sectors)) (hunt-doors level) node_sectors 'g 'a 'b)))))

(defun hunt-links (level)
	; (hunt-links level) -> (((sector line) ...) ...)
	;of each sector, the sectors next to it across a line of two sides, and
	;that line, as a noise goes from it, (hunt-noise)
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq out (map (lambda (&ignore) (list)) sectors))
	(each! (lambda ()
			(defq at (* (!) 7) right (elem-get lines (+ at 5)) left (elem-get lines (+ at 6)))
			(when (and (< right (length sides)) (< left (length sides)))
				(defq a (last (elem-get sides right)) b (last (elem-get sides left)))
				(when (/= a b)
					(push (elem-get out a) (list b (!)))
					(push (elem-get out b) (list a (!))))))
		'() 0 (/ (length lines) 7))
	out)

(defun hunt-noise (level links from)
	; (hunt-noise level links from) -> Fmap
	;the sectors a noise in a sector reaches, as the game had it: on to
	;each next to it across a line it is open at, a floor and ceiling of
	;room between, so not through a shut door, and through no more than
	;+hunt_sound_most lines flagged to block sound, however far. Each
	;reached to the fewest of those it passed, its key
	(bind '(lines sectors) (gather level :lines :sectors))
	(defq best (Fmap 101) todo (list (list from 0)))
	(. best :insert from 0)
	(while (nempty? todo)
		(bind '(s blocks) (pop todo))
		;one reached since by fewer is gone on from then
		(when (= (. best :find s) blocks)
			(bind '(floor ceiling &ignore) (elem-get sectors s))
			(each (lambda ((other line))
					(bind '(other_floor other_ceiling &ignore) (elem-get sectors other))
					(when (> (min ceiling other_ceiling) (max floor other_floor))
						(defq passed (+ blocks (if (bits? (elem-get lines (+ (* line 7) 2)) +hunt_sound_block) 1 0)))
						(and (<= passed +hunt_sound_most)
							(or (not (defq had (. best :find other))) (< passed had))
							(progn (. best :insert other passed) (push todo (list other passed))))))
				(elem-get links s))))
	best)

(defun hunt-move (nav to dt)
	; (hunt-move nav to dt) -> place
	;a Nav's move: where it would go, the way there of the map at no more
	;than its cruise, given to its body in the walk's world as its velocity,
	;which the world moves it by, sliding along what is in its way
	(defq at (get :at nav) dx (- (first to) (first at)) dz (- (third to) (third at))
		far (sqrt (+ (* dx dx) (* dz dz))) most (* (get :cruise nav) dt))
	(if (> far most) (setq dx (* dx (/ most far)) dz (* dz (/ most far))))
	(walk-run (get :walk nav) (get :thing nav) (/ dx dt) (neg (/ dz dt)))
	to)

(defun hunt-wake (hunt walk thing at way)
	; (hunt-wake hunt walk thing at way) -> hunter
	;a thing of (bake-things) awake, at a place of the world facing a way: a
	;body of the walk's world, and a Nav routed by the hunt's graph, moving
	;it by its body; (nav mode until next_route), mode :chase or :aim,
	;until when it aims or rests, and when it asks its route again
	(walk-wake walk thing (first at) (neg (third at)))
	(bind '(g cost_fn) hunt)
	(defq nav (Nav at way))
	(def nav :graph g :cost_fn cost_fn :route_fn (const nav-route-graph) :move_fn (const hunt-move)
		:walk walk :thing thing :cruise +hunt_cruise :step +hunt_spacing :smooth 1 :near +hunt_near
		:stop :t :slow_from +hunt_spacing
		:steer :lerp :rate +double_10 :turn_most +double_10 :predict +double_0 :speed_k +double_8
		:lead +double_1/4 :lead_least +hunt_spacing)
	(list nav :chase +double_0 +double_0))

(defun hunt-random ()
	; (hunt-random) -> double
	;0 to 1, at random
	(/ (n2d (random 1000)) +hunt_rnd_of))

(defun hunt-face (from to)
	; (hunt-face from to) -> double
	;the way of the map from one place of the world to another, an angle
	(atan2 (neg (- (third to) (third from))) (- (first to) (first from))))

(defun hunt-hurt (far aim)
	; (hunt-hurt far aim) -> num
	;what a shot from so far off takes off the player, 0 if it misses: the
	;nearer, the likelier it hits, aim times as likely, less than 1 if the
	;player is hard to see
	(if (< (hunt-random) (* +hunt_hit aim (- +double_1 (/ far +hunt_reach))))
		(+ +hunt_hurt_least (random (inc (- +hunt_hurt_more +hunt_hurt_least)))) 0))

(defun hunt-step (walk hunter thing at spot now dt player aim)
	; (hunt-step walk hunter thing at spot now dt player aim) -> (angle event)
	;a step of a thing that hunts, at a place of the world, its middle, spot
	;its feet, now the seconds, the player's middle where it is: chasing,
	;its Nav on along its route, asked again every +hunt_route_every, and
	;seeing the player near enough, rested, stopped to aim; aiming, a shot
	;once it has, then resting a while. The way it faces, an angle of the
	;map, and what came of the step: :nil, :route as its route was asked
	;again, the time to try a door in front of it, or a shot, what it took
	;off the player, 0 if it missed, (hunt-hurt)
	(bind '(nav mode until next_route) hunter)
	(def nav :at spot)
	(defq sees (hunt-sees? walk at player +hunt_reach) angle :nil event :nil)
	(cond
		((eql mode :aim)
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player))
			(when (>= now until)
				(setq event (if sees (hunt-hurt (nav-far at player) aim) 0))
				(elem-set hunter 1 :chase)
				(elem-set hunter 2 (+ now +hunt_rest_least (* +hunt_rest_more (hunt-random))))))
		((and sees (>= now until))
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player))
			(elem-set hunter 1 :aim)
			(elem-set hunter 2 (+ now +hunt_aim_for)))
		;near enough, it stands and faces the player, resting till it shoots
		((< (nav-far at player) +hunt_close)
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player)))
		(:t (when (>= now next_route)
				(. nav :go (doubles (first player) (second spot) (third player)))
				(elem-set hunter 3 (+ now +hunt_route_every))
				(setq event :route))
			(. nav :step dt)
			(defq way (get :way nav))
			(setq angle (atan2 (neg (third way)) (first way)))))
	(list angle event))

(defun hunt-sees? (walk from to far)
	; (hunt-sees? walk from to far) -> :t | :nil
	;from one place of the world to another no further than far, nothing of
	;the walk's world in the way
	(and (< (nav-far from to) far) (walk-sees walk from to)))

;module
(export-symbols '(hunt-make hunt-wake hunt-step hunt-sees? hunt-graph hunt-open? hunt-links hunt-noise))
(env-pop)
