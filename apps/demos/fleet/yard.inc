;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station's yards: the parts every ship of the fleet is built
; of, each of any size, so that ships of every class are of the one
; pattern and come apart as one another do. A ship is a list of sections,
; ./vessel.inc, down one axis, y its back, x aft from its nose; what is
; here makes one, or what stands on the outside of one.
;
; A hull is of a form, how wide, how deep and how many bays across, its
; chamfer a bay across. Between one section and the next down it is a red
; collar, half of it each one's, (hull-ends), a blast door across the
; passage at either side: there it comes apart. An open frame of
; longerons and braces, (hull-truss), stands round a trunk narrower than
; what it joins; an engine, (hull-engine), is a section of its own, out
; from the hull on a pylon.
;
; A ship is written down in metres, plain numbers, whole or not, in lists
; that are constants of its file: its forms, its engines, where each
; section is. What is here makes doubles of them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.inc")
(import "apps/demos/fleet/battery.inc")

;the form of a hull: its half width, half its depth and its bays across
(enums +hullform 0
	(enum half deep nj))

;a kind of engine, metres and shares: where it starts down its ship, its half width, how long
;without its bell, its bays along, the tops of its decks, how far along its nose tapers, bays, and
;to what share; its red band, from and to; its pylon, from and to along
;it, how thick, the shares of the way out it starts and ends at, and its pieces; and how
;many times the size of the least its bell is
(enums +engine 0
	(enum at half long ni decks taper nose band_from band_to pylon_from pylon_to thick root tip pieces bell))

;module
(env-push)

;how thick a hull's wall is, and the inner bulkhead at a section's front
;end; how far out of a hull what is fixed to it starts, in it; how far
;proud of an engine its band is, and its chamfer's share of its half
;width; how far down a bell its plasma starts and how wide and long that
;is; how many pieces a bell is of, and an engine's bays across
(defq +hull_thick (n2d 0.4) +hull_collar +double_2 +hull_in +double_1/10
	;how far into a hull a band round it goes
	+band_sunk +double_1/2
	+band_proud +double_1/4 +band_cut (n2d 0.4)
	+plasma_back (n2d 0.15) +plasma_wide (n2d 8) +plasma_long (n2d 3.5) +bell_pieces 12 +engine_nj 5)

(defun metres (v)
	; (metres v) -> (double ...)
	(map (const n2d) v))

(defun hull-cut (form)
	; (hull-cut form) -> double
	;the chamfer of a hull of a form
	(enum-bind +hullform form half nj)
	(/ (* (n2d half) +double_2) (n2d nj)))

(defun hull-decks (form tall)
	; (hull-decks form tall) -> (double ...)
	;the tops of the decks of a hull of a form between its chamfers, up
	;from its lower face, as near so far apart as go evenly
	(enum-bind +hullform form deep)
	(defq from (hull-cut form) span (- (* +double_2 (n2d deep)) (* +double_2 from)) n (max 1 (n2i (floor (+ (/ span (n2d tall)) +double_1/2)))))
	(map! (# (+ from (* span (/ (n2d (!)) (n2d n))))) '() 1 n))

(defun hull-block (form ni long decks sides rooms seed)
	; (hull-block form ni long decks sides rooms seed) -> block
	;a section's block, the tops of its decks up from its lower face, or
	;how far apart they are, its rooms of the kinds rooms by the seed
	(enum-bind +hullform form half deep nj)
	(block-make ni nj (n2d half) (n2d deep) (n2d long) +hull_thick (if (num? decks) (hull-decks form decks) (metres decks))
		+hull_collar +double_0 sides '(2 1 1) '(2 1 1)
		(fit-rooms rooms seed) (const fit-strip) (const fit-deck)))

(defun hull-section (at block &optional taper extras)
	; (hull-section at block [taper extras]) -> section
	;a section of hull, the middle of its front end at (x up across),
	;tapered by ((x up across) ...) or not, with what is on the outside of
	;it
	(vessel-section block (apply (const doubles) (metres at)) (if taper (map (const metres) taper)) extras))

(defun hull-ends (long form thick front back)
	; (hull-ends long form thick front back) -> (leaf ...)
	;a section's halves of the red collars at its front and its back, each
	;round a hull of a form, its own so far in, or not
	(enum-bind +hullform form half deep)
	(bind '(half deep long thick) (metres (list half deep long thick)))
	(defq cut (hull-cut form))
	(cat (if front (vessel-collar +double_0 half deep cut thick) '())
		(if back (vessel-collar (- long (const +double_1) +double_1/2) half deep cut thick) '())))

(defun hull-bands (form kind proud wide xs)
	; (hull-bands form kind proud wide xs) -> (leaf ...)
	;bands round a hull of a form, of a kind of the station's pixel
	;shader's, so far proud of it and so wide, each from an x of xs on: at
	;this size a collar alone is a line, and a bare plate a kilometre of it
	(enum-bind +hullform form half deep)
	(bind '(half deep proud wide) (metres (list half deep proud wide)))
	(reduce (const cat) (map (lambda (x)
			(vessel-ring x (+ x wide) (+ half proud) (+ deep proud) (hull-cut form) (+ proud +band_sunk) kind)) (metres xs)) (list)))

(defun hull-truss (long half deep thick bays)
	; (hull-truss long half deep thick bays) -> (leaf ...)
	;an open frame round a trunk, so far out across and up: its longerons a
	;bay each, so thick, braced square across at every bay's end and corner
	;to corner along each side of it
	(bind '(long half deep thick) (metres (list long half deep thick)))
	(defq out (list) step (/ long (n2d bays)) rod (* thick +double_1/2) thin (* rod +double_1/2)
		size_y (* +double_2 deep) size_z (* +double_2 half))
	(times bays
		(defq x (* step (n2d (!))) x1 (+ x step))
		(each (lambda (y) (each (lambda (z)
					(push out (vessel-box x x1 (- y rod) (+ y rod) (- z rod) (+ z rod) +kind_hull)))
				(list half (neg half))))
			(list deep (neg deep)))
		;the two sides, then over and under, (vessel-piece) turned about x
		(push out (vessel-piece :brace (doubles x (neg deep) (- half thin)) (doubles step size_y rod))
			(vessel-piece :brace (doubles x deep (- thin half)) (doubles step size_y rod) +double_pi)
			(vessel-piece :brace (doubles x (+ deep thin) (neg half)) (doubles step size_z rod) +double_hpi)
			(vessel-piece :brace (doubles x (- thin deep) (neg half)) (doubles step size_z rod) +double_hpi)))
	(times (dec bays)
		(defq x (* step (n2d (inc (!)))))
		(each (# (push out (vessel-box (- x rod) (+ x rod) (- %0 rod) (+ %0 rod) (neg half) half +kind_hull))) (list deep (neg deep)))
		(each (# (push out (vessel-box (- x rod) (+ x rod) (neg deep) deep (- %0 rod) (+ %0 rod) +kind_hull))) (list half (neg half))))
	out)

(defun hull-pods (half rows n step)
	; (hull-pods half rows n step) -> (leaf ...)
	;escape pods in rows along each flank of a hull so wide, n to a row, so
	;far apart, their hatches out
	(bind '(half step) (metres (list half step)))
	(defq out (list) size (. *fit_sizes* :find :escape) mid (* (n2d (dec rows)) +double_1/2))
	(times rows
		(defq y (* (- (n2d (!)) mid) (* (second size) +double_2)))
		(times n
			(defq x (- (* step (n2d (inc (!)))) (* (first size) +double_1/2)) tall (* (second size) +double_1/2))
			(push out (vessel-piece :escape (doubles x (- y tall) (- half +hull_in)) size)
				(vessel-piece :escape (doubles x (+ y tall) (- +hull_in half)) size +double_pi))))
	out)

(defun hull-launchers (half x y)
	; (hull-launchers half x y) -> (leaf leaf)
	;a missile launcher on each flank of a hull so wide, firing ahead, so
	;far along and up
	(bind '(half x y) (metres (list half x y)))
	(defq pod (. *fit_sizes* :find :launcher))
	(list (vessel-piece :launcher (doubles x y (- half +hull_in)) pod)
		(vessel-piece :launcher (doubles x (+ y (second pod)) (- +hull_in half)) pod +double_pi)))

(defun hull-cells (deep xs)
	; (hull-cells deep xs) -> (leaf ...)
	;banks of launch cells in the back of a hull so deep, along it at xs
	(defq silo (. *fit_sizes* :find :silo))
	(map (# (vessel-piece :silo (doubles (n2d %0) (- (n2d deep) +hull_in) (* (third silo) +double_-1/2)) silo)) xs))

(defun hull-mast (x deep tall thick)
	; (hull-mast x deep tall thick) -> (leaf)
	;a mast on the back of a hull so deep, x its far face along
	(bind '(x deep tall thick) (metres (list x deep tall thick)))
	(list (vessel-box (- x thick) x deep (+ deep tall) (* thick +double_-1/2) (* thick +double_1/2) +kind_white)))

(defun hull-dock (radius long)
	; (hull-dock radius long) -> (leaf ...)
	;a docking collar out ahead of a prow, its mouth rimmed red
	(bind '(radius long) (metres (list radius long)))
	(cat (vessel-tube (neg long) +double_1/2 radius +double_1 +kind_hull)
		(vessel-tube (neg long) (- +double_1 long) (+ radius +double_1/3) +double_1/2 +kind_red)))

(defun engine-make (engine)
	; (engine-make engine) -> engine
	;a kind of engine as it is written, its numbers doubles but its counts
	(map (lambda (v) (cond ((list? v) (metres v)) ((find (!) (const `'(,+engine_ni ,+engine_taper ,+engine_pieces))) v) ((n2d v)))) engine))

(defun engine-places (ups)
	; (engine-places ups) -> ((up across) ...)
	;where engines are, up and across as they are written, those off the
	;middle on both sides of their ship
	(defq out (list))
	(each (lambda ((up across))
			(push out (list (n2d up) (n2d across)))
			(if (/= across 0) (push out (list (n2d up) (n2d (neg across))))))
		ups)
	out)

(defun engine-extras (engine (up across))
	; (engine-extras engine (up across)) -> (leaf ...)
	;what is on the outside of an engine so far up and across from its
	;hull's axis: its pylon in to the hull, its red band, and at its back
	;its bell and its plasma in that
	(enum-bind +engine engine half long band_from band_to pylon_from pylon_to thick root tip pieces bell)
	(defq far (lambda (t) (list (* up (- t +double_1)) (* across (- t +double_1)))) size (nums-scale *bell_size* bell)
		tall (* (third size) +double_1/2) foot (* +bell_throat bell (cos (const (/ +double_pi (n2d +bell_pieces))))) out (+ half +band_proud)
		wide (* +plasma_wide bell))
	(cat (vessel-plate pylon_from pylon_to (far root) (far tip) thick pieces +kind_hull)
		(vessel-ring band_from band_to out out (* out +band_cut) +double_1/2 +kind_red)
		(map! (lambda ()
				(defq a (* +double_2pi (/ (n2d (!)) (const (n2d +bell_pieces)))) c (cos a) s (sin a))
				(vessel-piece :bell (doubles long (+ (* foot c) (* tall s)) (- (* foot s) (* tall c))) size a))
			'() 0 +bell_pieces)
		(list (vessel-piece :plasma (doubles (+ long (* +plasma_back bell)) (* wide +double_-1/2) (* wide +double_-1/2)) (doubles (* +plasma_long bell) wide wide)))))

(defun hull-engines (engine ups seed)
	; (hull-engines engine ups seed) -> (section ...)
	;a ship's engines of a kind, each so far up and across from its axis,
	;(engine-places)
	(defq engine (engine-make engine))
	(enum-bind +engine engine at half long ni decks taper nose)
	(map (lambda (place)
			(hull-section (cat (list at) place) (hull-block (list half half +engine_nj) ni long decks +kind_hull '(:fuel :stores) (+ seed (!)))
				(list (list 0 nose nose) (list (/ (* long (n2d taper)) (n2d ni)) 1 1) (list long 1 1))
				(engine-extras engine place)))
		(engine-places ups)))

(defun hull-mouths (engine ups)
	; (hull-mouths engine ups) -> ((mid size) ...)
	;the middles of the bells' mouths of engines, (hull-engines), in their ship's own frame, the way each opens its z, and how many
	;times the size of the least each is
	(enum-bind +engine (engine-make engine) at long bell)
	(map (lambda ((up across)) (list (frame-out (doubles (+ at long (* +bell_long bell)) up across) *vessel_own*) bell)) (engine-places ups)))

(defun hull-host (guns sections)
	; (hull-host guns sections) -> host
	;a ship's triangles and its batteries' tubs, which its batteries are
	;kept clear of, (battery-host)
	(defq s (solid-make))
	(battery-tubs s guns)
	(cat (battery-host (solid-verts s) +station_vert_size)
		(battery-host (quat-vec3-rot (second *vessel_own*) (vessel-corners sections)) 3)))

(defun guns-both (rows)
	; (guns-both rows) -> rows
	;a ship's batteries, ./battery.inc, those off its middle on both sides
	;of it
	(defq out (list))
	(each (lambda (row)
			(bind '(x y z ux &rest more) row)
			(push out row)
			(if (/= x 0) (push out (cat (list (neg x) y z (neg ux)) more))))
		rows)
	out)

;module
(export-symbols '(hull-cut hull-decks hull-block hull-section hull-ends hull-bands hull-truss hull-pods hull-launchers hull-cells hull-mast hull-dock hull-engines hull-mouths hull-host guns-both))
(env-pop)
