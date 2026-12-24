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
(import "./level.inc")

;one that moves awake, (hunt-wake), what it does last, and what one does as
;it hunts, a row of +hunt_attacks past its sprite: the app reads both
(enums +hunter 0
	(enum nav mode until next_route attack))
(enums +hunt_attack 0
	(enum kind least most pellets sound missile melee_least melee_most melee_sound))

;module
(env-push)

;a step a thing climbs and the room it needs, the flags of a line that
;keep what moves out, either of them, how far past an edge a neighbour is looked for, and
;how near a line a place is on it
(defq +hunt_step 24 +hunt_room 56 +hunt_blocks (logior +lineflag_blocks +lineflag_blocks_monsters) +hunt_probe +double_1 +hunt_on +double_1/2
	;how fast one goes, its path's places how far apart, how near is there
	+hunt_cruise (n2d 90) +hunt_spacing (n2d 32) +hunt_near (n2d 32)
	;how often its route is asked again, how near it shoots from, and how
	;near it comes, no nearer, face to face, not in the player's face
	+hunt_route_every +double_1 +hunt_reach (n2d 1536) +hunt_close (n2d 64)
	;how long it aims, how long it rests after a shot at least and more at
	;random, the chance a shot hits at no distance, and what one takes off
	+hunt_aim_for (n2d 0.4) +hunt_rest_least (n2d 1.2) +hunt_rest_more (n2d 1.6) +hunt_hit (n2d 0.7)
	;what each that moves does, by its sprite, as the game had it: (kind
	;least most pellets sound missile melee_least melee_most melee_sound),
	;kind :hit, a shot that hits at once, pellets of least to most each;
	;:missile, what flies, (hunt-missile); :melee, only a bite or a claw
	;close; :none, nothing; a melee of least to most close for those of
	;a missile that have one; :charge, a lost soul's flight at what it hunts,
	;least to most if it meets it; :spawn, a pain elemental's lost soul spat
	+hunt_attacks ''(
		("POSS" :hit 3 15 1 :shot :nil 0 0 :nil) ("SPOS" :hit 3 15 3 :shotgun :nil 0 0 :nil)
		("CPOS" :hit 3 15 1 :shot :nil 0 0 :nil) ("SSWV" :hit 3 15 1 :shot :nil 0 0 :nil)
		("SPID" :hit 3 15 3 :shotgun :nil 0 0 :nil) ("VILE" :hit 20 90 1 :boom :nil 0 0 :nil)
		("TROO" :missile 0 0 0 :fireball :imp_ball 3 24 :claw)
		("SARG" :melee 4 40 0 :nil :nil 4 40 :bite) ("SKUL" :charge 3 24 0 :skull :nil 0 0 :nil)
		("HEAD" :missile 0 0 0 :fireball :caco_ball 10 60 :bite)
		("BOSS" :missile 0 0 0 :fireball :baron_ball 10 80 :claw) ("BOS2" :missile 0 0 0 :fireball :baron_ball 10 80 :claw)
		("BSPI" :missile 0 0 0 :plasma :plasma_ball 0 0 :nil) ("SKEL" :missile 0 0 0 :skel_fire :tracer 6 60 :claw)
		("FATT" :missile 0 0 0 :man_fire :mancubus 0 0 :nil) ("CYBR" :missile 0 0 0 :rocket :rocket_m 0 0 :nil)
		("PAIN" :spawn 0 0 0 :skull :nil 0 0 :nil) ("KEEN" :none 0 0 0 :nil :nil 0 0 :nil))
	;what flies of one that moves, each a +flyer as the player's are,
	;weapons.inc, and what it takes off
	+hunt_missiles ''(
		(:imp_ball ("BAL1A" "BAL1B") ("BAL1C" "BAL1D" "BAL1E") 350 0 :zap 3 24)
		(:caco_ball ("BAL2A" "BAL2B") ("BAL2C" "BAL2D" "BAL2E") 350 0 :zap 5 40)
		(:baron_ball ("BAL7A" "BAL7B") ("BAL7C" "BAL7D" "BAL7E") 525 0 :zap 8 64)
		(:plasma_ball ("APLSA" "APLSB") ("APBXA" "APBXB" "APBXC" "APBXD" "APBXE") 875 0 :zap 5 40)
		(:tracer ("FATBA" "FATBB") ("FBXPA" "FBXPB" "FBXPC") 350 0 :boom 10 80)
		(:mancubus ("MANFA" "MANFB") ("MISLB" "MISLC" "MISLD") 700 0 :zap 8 64)
		(:rocket_m ("MISLA") ("MISLB" "MISLC" "MISLD") 700 128 :boom 20 160))
;the health of each that moves, and of what else may be shot, by its sprite
	+hunt_healths ''(("POSS" 20) ("SPOS" 30) ("CPOS" 70) ("TROO" 60) ("SARG" 150) ("SKUL" 100) ("HEAD" 400)
		("BOSS" 1000) ("BOS2" 500) ("BSPI" 500) ("PAIN" 400) ("SKEL" 300) ("FATT" 600) ("VILE" 700)
		("CYBR" 4000) ("SPID" 3000) ("SSWV" 50) ("KEEN" 100) ("BAR1" 20) ("BBRN" 250))
	;how near one that bites or claws must be, middle to middle, and how
	;near one of only that comes
	+hunt_melee (n2d 60) +hunt_bite_close (n2d 44)
	;how far in front of a teleport's line the place a route goes to it is,
	;twice, and what the jump costs a route
	+hunt_past (n2d 16) +hunt_jump (n2d 64)
	;how many lines that block sound a noise passes
	+hunt_sound_most 1)

(defun hunt-open? (level leaf x y)
	; (hunt-open? level leaf x y) -> :t | :nil
	;a place on the edge of a leaf's floor may be walked over: on no seg of
	;it, an edge of the tree's, or on one of a line of two sides not
	;flagged to keep what moves out
	(bind '(lines segs leaves corners sides) (gather level :lines :segs :leaves :corners :sides))
	(defq at (* leaf +leafdef_size) count (elem-get leaves (+ at +leafdef_count)) first_seg (elem-get leaves (+ at +leafdef_first)))
	(not (some! (lambda ()
			(defq s (* (!) +segdef_size) v1 (* 2 (elem-get segs (+ s +segdef_v1))) v2 (* 2 (elem-get segs (+ s +segdef_v2)))
				x1 (elem-get corners v1) y1 (elem-get corners (inc v1))
				dx (- (elem-get corners v2) x1) dy (- (elem-get corners (inc v2)) y1)
				len (sqrt (+ (* dx dx) (* dy dy))))
			(when (> len +double_0)
				(defq along (/ (+ (* (- x x1) dx) (* (- y y1) dy)) len)
					off (/ (abs (- (* (- x x1) dy) (* (- y y1) dx))) len))
				(when (and (< off +hunt_on) (> along (neg +hunt_on)) (< along (+ len +hunt_on)))
					(defq line (* +linedef_size (elem-get segs (+ s +segdef_line))))
					(or (>= (elem-get lines (+ line +linedef_left)) (length sides))
						(/= 0 (logand (elem-get lines (+ line +linedef_flags)) +hunt_blocks))))))
		'() :nil first_seg (+ first_seg count))))

(defun hunt-graph (level cells leaf_sectors)
	; (hunt-graph level cells leaf_sectors) -> (graph node_sectors jumps)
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
					(push leaf_nodes (graph-node g (doubles (/ cx (n2d n)) (n2d (elem-get (elem-get sectors sector) +sectordef_floor))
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
	;through each teleport one that moves takes: a node just in front of
	;its line, where one that comes to it is taken, to and from what is in
	;front, and from it one way to where it sends to, a jump; not past it,
	;as what is behind may be a step too high
	(bind '(lines corners things) (gather level :lines :corners :things))
	(defq jumps (Fset 31))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) tag (elem-get lines (+ at +linedef_tag)))
			(when (and (find (elem-get lines (+ at +linedef_special)) +monster_teleports) (/= tag 0))
				(defq v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
					ax (elem-get corners v1) ay (elem-get corners (inc v1))
					dx (- (elem-get corners v2) ax) dy (- (elem-get corners (inc v2)) ay)
					len (sqrt (+ (* dx dx) (* dy dy))) mx (+ ax (* dx +double_1/2)) my (+ ay (* dy +double_1/2)))
				(when (> len +double_0)
					;the front its right
					(defq rx (/ (* dy +hunt_past) len) ry (/ (* (neg dx) +hunt_past) len)
						a (elem-get leaf_nodes (bsp-leaf bsp (+ mx rx) (+ my ry)))
						front_sector (elem-get leaf_sectors (bsp-leaf bsp (+ mx rx) (+ my ry)))
						dest (some! (lambda ()
								(defq t (* (!) +thingdef_size) x (n2d (elem-get things (+ t +thingdef_x))) y (n2d (elem-get things (+ t +thingdef_y))))
								(and (= (elem-get things (+ t +thingdef_kind)) +teleport_kind)
									(= (elem-get (elem-get sectors (elem-get leaf_sectors (bsp-leaf bsp x y))) +sectordef_tag) tag)
									(elem-get leaf_nodes (bsp-leaf bsp x y))))
							'() :nil 0 (/ (length things) +thingdef_size)))
					(when (and (>= a 0) dest (>= dest 0))
						(defq c (graph-node g (doubles (+ mx (* rx +double_1/2)) (n2d (elem-get (elem-get sectors front_sector) +sectordef_floor))
							(neg (+ my (* ry +double_1/2))))))
						(push node_sectors front_sector)
						(graph-link g a c)
						(graph-link g c dest :t)
						(. jumps :insert (+ (* c 65536) dest))))))
		'() 0 (/ (length lines) +linedef_size))
	(list g node_sectors jumps))

(defun hunt-doors (level)
	; (hunt-doors level) -> nums
	;of each sector, 1 if it is a plain door, behind a line of special 1
	;not flagged secret, one that hunts may open, as the game had it
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq out (fill (nums) (length sectors) 0))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) left (elem-get lines (+ at +linedef_left)))
			(and (= (elem-get lines (+ at +linedef_special)) +plain_door)
				(not (bits? (elem-get lines (+ at +linedef_flags)) +lineflag_secret))
				(< left (length sides))
				(elem-set out (elem-get (elem-get sides left) +sidedef_sector) 1)))
		'() 0 (/ (length lines) +linedef_size))
	out)

(defun hunt-cost (sectors doors node_sectors jumps g a b)
	; (hunt-cost sectors doors node_sectors jumps g a b) -> :nil | double
	;what the link from node a to b costs now: how far, in one sector; into
	;or out of a plain door, (hunt-doors), twice that, as one that hunts
	;opens it; across two others, :nil if the step between their floors is
	;more than a thing climbs or falls, or the room between them less than
	;it needs, a door of a key shut, a lift up
	(defq far (vec-dist (graph-place g a) (graph-place g b))
		sa (elem-get node_sectors a) sb (elem-get node_sectors b))
	(cond
		;a teleport's jump, (hunt-graph)
		((. jumps :find (+ (* a 65536) b)) +hunt_jump)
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
	(bind '(g node_sectors jumps) (hunt-graph level cells leaf_sectors))
	(list g (eval (list 'lambda '(g a b)
		(list (const hunt-cost) (list 'quote (. level :find :sectors)) (hunt-doors level) node_sectors jumps 'g 'a 'b)))))

(defun hunt-links (level)
	; (hunt-links level) -> (((sector line) ...) ...)
	;of each sector, the sectors next to it across a line of two sides, and
	;that line, as a noise goes from it, (hunt-noise)
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq out (map (lambda (&ignore) (list)) sectors))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left)))
			(when (and (< right (length sides)) (< left (length sides)))
				(defq a (elem-get (elem-get sides right) +sidedef_sector) b (elem-get (elem-get sides left) +sidedef_sector))
				(when (/= a b)
					(push (elem-get out a) (list b (!)))
					(push (elem-get out b) (list a (!))))))
		'() 0 (/ (length lines) +linedef_size))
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
						(defq passed (+ blocks (if (bits? (elem-get lines (+ (* line +linedef_size) +linedef_flags)) +lineflag_blocks_sound) 1 0)))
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

(defun hunt-route (nav from to via)
	; (hunt-route nav from to via) -> path
	;the route of least cost, (nav-route-graph); or, if the graph has none,
	;a step too high in the way, a lift up, a door of a key, straight at
	;it, as the game's went with no route at all, sliding along what is in
	;the way, so one that hunts never stands still for want of a way
	(defq path (nav-route-graph nav from to via))
	(if (> (length path) 1) path (list (cat from) (cat to))))

(defun hunt-wake (hunt walk thing at way)
	; (hunt-wake hunt walk thing at way) -> hunter
	;a thing of (bake-things) awake, at a place of the world facing a way: a
	;body of the walk's world, and a Nav routed by the hunt's graph, moving
	;it by its body; (nav mode until next_route), mode :chase or :aim,
	;until when it aims or rests, and when it asks its route again; the app
	;puts what it does after, (hunt-attack), for (hunt-step)
	(walk-wake walk thing (first at) (neg (third at)))
	(bind '(g cost_fn) hunt)
	(defq nav (Nav at way))
	(def nav :graph g :cost_fn cost_fn :route_fn (const hunt-route) :move_fn (const hunt-move)
		:walk walk :thing thing :cruise +hunt_cruise :step +hunt_spacing :smooth 1 :near +hunt_near
		:stop :t :slow_from +hunt_spacing
		:steer :lerp :rate +double_10 :turn_most +double_10 :predict +double_0 :speed_k +double_8
		:lead +double_1/4 :lead_least +hunt_spacing)
	(list nav :chase +double_0 +double_0))

(defun hunt-face (from to)
	; (hunt-face from to) -> double
	;the way of the map from one place of the world to another, an angle
	(atan2 (neg (- (third to) (third from))) (- (first to) (first from))))

(defun hunt-attack (sprite)
	; (hunt-attack sprite) -> :nil | (kind least most pellets sound missile melee_least melee_most melee_sound)
	;what one that moves of a sprite does, (+hunt_attacks)
	(some (# (if (eql (first %0) sprite) (rest %0))) +hunt_attacks))

(defun hunt-health (sprite)
	; (hunt-health sprite) -> num
	;the health a thing of a sprite has, 20 if not said
	(ifn (some (# (if (eql (first %0) sprite) (second %0))) +hunt_healths) 20))

(defun hunt-missile (kind)
	; (hunt-missile kind) -> :nil | (kind flies bursts speed reach sound least most)
	(some (# (if (eql (first %0) kind) %0)) +hunt_missiles))

(defun hunt-roll (least most)
	; (hunt-roll least most) -> num
	(+ least (random (inc (- most least)))))

(defun hunt-hurt (far aim least most pellets)
	; (hunt-hurt far aim least most pellets) -> num
	;what a shot from so far off takes off the player, each of its pellets,
	;0 if all miss: the nearer, the likelier each hits, aim times as
	;likely, less than 1 if the player is hard to see
	(defq out 0)
	(times pellets
		(if (< (rnd-unit) (* +hunt_hit aim (- +double_1 (/ far +hunt_reach))))
			(setq out (+ out (hunt-roll least most)))))
	out)

(defun hunt-sees? (walk from to far)
	; (hunt-sees? walk from to far) -> :t | :nil
	;from one place of the world to another no further than far, nothing of
	;the walk's world in the way
	(and (< (vec-dist from to) far) (walk-sees walk from to)))

(defun hunt-step (walk hunter thing at spot now dt player aim)
	; (hunt-step walk hunter thing at spot now dt player aim) -> (angle event)
	;a step of a thing that hunts, at a place of the world, its middle, spot
	;its feet, now the seconds, the player's middle where it is: chasing,
	;its Nav on along its route, asked again every +hunt_route_every, and
	;seeing the player near enough, rested, stopped to aim, by its attack,
	;(hunt-attack): one that only bites when close enough to, one that
	;does nothing never; aiming, its attack once it has, then resting a
	;while. The way it faces, an angle of the map, and what came of the
	;step: :nil, :route as its route was asked again, the time to try a
	;door in front of it, or its attack: a shot, what it took off the
	;player, 0 if it missed, (hunt-hurt); (:melee hurt sound) close; or
	;(:missile kind sound), what it fires; (:charge least most sound), a lost
	;soul flying at it; (:spawn), a lost soul spat
	(bind '(nav mode until next_route &optional attack) hunter)
	(bind '(kind least most pellets sound missile melee_least melee_most melee_sound)
		(ifn attack '(:hit 3 15 1 :shot :nil 0 0 :nil)))
	(def nav :at spot)
	(defq far (vec-dist at player) close (< far +hunt_melee)
		sees (and (nql kind :none) (hunt-sees? walk at player +hunt_reach) (or (nql kind :melee) close))
		angle :nil event :nil)
	(cond
		((eql mode :aim)
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player))
			(when (>= now until)
				(setq event (cond
					((not sees) 0)
					((and close (> melee_most 0)) (list :melee (hunt-roll melee_least melee_most) melee_sound))
					((eql kind :missile) (list :missile missile sound))
					((eql kind :charge) (list :charge least most sound))
					((eql kind :spawn) '(:spawn))
					((eql kind :hit) (hunt-hurt far aim least most pellets))
					(0)))
				(elem-set hunter +hunter_mode :chase)
				(elem-set hunter +hunter_until (+ now +hunt_rest_least (* +hunt_rest_more (rnd-unit))))))
		((and sees (>= now until))
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player))
			(elem-set hunter +hunter_mode :aim)
			(elem-set hunter +hunter_until (+ now +hunt_aim_for)))
		;near enough, it stands and faces the player, resting till it shoots,
		;one that only bites nearer
		((< far (if (eql kind :melee) +hunt_bite_close +hunt_close))
			(walk-run walk thing +double_0 +double_0)
			(setq angle (hunt-face at player)))
		(:t (when (>= now next_route)
				(. nav :go (doubles (first player) (second spot) (third player)))
				(elem-set hunter +hunter_next_route (+ now +hunt_route_every))
				(setq event :route))
			(. nav :step dt)
			(defq way (get :way nav))
			(setq angle (atan2 (neg (third way)) (first way)))))
	(list angle event))

;module
(export-symbols '(hunt-make hunt-wake hunt-step hunt-sees? hunt-graph hunt-open? hunt-links hunt-noise
	hunt-attack hunt-missile hunt-health))
(env-pop)
