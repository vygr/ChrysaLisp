;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a solar wing of the station, a vessel, ./vessel.inc: a mast out
; from the spindle, a trunk people can go down, and on its end four
; arrays, one past another, each a section: a grid of panels, each a leaf,
; cells on one side and a bare back, on a frame of rafters, one under
; each, edged by beams and with a boom under its middle; red beams where
; one array meets the next, and there they come apart. Its frame starts
; on the station's axis: x out along the mast, y the way its cells face,
; z across. It turns about the mast to face the sun, (solar-place).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.inc")

;module
(env-push)

;the arrays, how many, and each one's panels along and across; how deep an
;array is, its panels and frame, of it how thick a panel, and how wide an
;edge beam; the boom, how wide and how far down it goes; and the mast's
;bays along
(defq +arrays 4 +array_ni 10 +array_nj 10 +array_deep +double_2 +panel_thick (n2d 0.4) +beam_wide +double_1
	+boom_wide +double_4 +boom_down +double_4 +mast_ni 8)

(defun array-storeys (block x0 id)
	; (array-storeys block x0 id) -> (storey)
	;an array as a block of one storey, (block-make-of): round it its edge
	;beams, a bay of it each, those of its ends red, and in it its panels,
	;each with its rafters under it
	(enum-bind +block block ni nj wide deep long)
	(defq high (* deep +double_2) bay_x (/ long (n2d ni)) bay_z (/ (* wide +double_2) (n2d nj)) x1 (+ x0 long) under (- high +panel_thick)
		beam (lambda (xa xb za zb kind)
			(block-node :wall (block-leaf :beam (doubles (min xa xb) +double_0 (min za zb)) (doubles (max xa xb) under (max za zb)) kind id wide deep))))
	(list (list :storey '() 0 :nil :nil (cat
		(map! (lambda ()
				(defq c (!))
				(cond
					((< c ni) (defq a (+ x0 (* bay_x (n2d c)))) (beam a (+ a bay_x) (- wide +beam_wide) wide +kind_hull))
					((< c (+ ni nj)) (defq b (- wide (* bay_z (n2d (- c ni))))) (beam (- x1 +beam_wide) x1 (- b bay_z) b +kind_red))
					((< c (+ ni ni nj)) (defq a (- x1 (* bay_x (n2d (- c ni nj))))) (beam (- a bay_x) a (neg wide) (- +beam_wide wide) +kind_hull))
					(:t (defq b (- (* bay_z (n2d (- c ni ni nj))) wide)) (beam x0 (+ x0 +beam_wide) b (+ b bay_z) +kind_red))))
			'() 0 (* 2 (+ ni nj)))
		(map! (lambda ()
				(defq a (+ x0 (* bay_x (n2d (% (!) ni)))) b (- (* bay_z (n2d (/ (!) ni))) wide))
				(block-node :floor
					(fit-plate :panel :solar (doubles a under b) (doubles (+ a bay_x) high (+ b bay_z)) id)
					(fit-plate :rafter :rafter (doubles a (* under +double_1/4) b) (doubles (+ a bay_x) under (+ b bay_z)) id)))
			'() 0 (* ni nj))))))

(defun solar-array (x long)
	; (solar-array x long) -> section
	;an array so far out along the mast and so long, its boom under it a
	;bay at a time
	(defq bay (/ long (n2d +array_ni)) half (* +boom_wide +double_1/2) low (* +array_deep +double_-1/2))
	(vessel-section
		(block-make-of (const array-storeys) +array_ni +array_nj (* +solar_wide +double_1/2) (* +array_deep +double_1/2) long +array_deep)
		(doubles x +double_0 +double_0) :nil
		(map! (# (vessel-box (* bay (n2d (!))) (* bay (n2d (inc (!)))) (- low +boom_down) (+ low +double_1/4) (neg half) half +kind_hull)) '() 0 +array_ni)))

(defun solar-sections (seed)
	; (solar-sections seed) -> (section ...)
	;a wing's mast, then its arrays, inner first
	(defq from (- +spindle_radius +double_2) half (* +mast_wide +double_1/2) mast (- +solar_from from) long (/ (- +solar_to +solar_from) (n2d +arrays)))
	(cat (list (vessel-section
			(block-make +mast_ni 3 half half mast (const (n2d 0.4)) +double_2 '() +double_1/2 +double_0 +kind_hull '(2 1 1) '(2 1 1)
				(fit-rooms '(:stores) seed) (const fit-strip) (const fit-deck))
			(doubles from +double_0 +double_0) :nil
			(vessel-ring (- mast (const (n2d 1.5))) mast (+ half +double_1) (+ half +double_1) (* half (const (n2d 0.6))) (const (n2d 1.5)) +kind_red)))
		(map! (# (solar-array (+ +solar_from (* long (n2d (!)))) long)) '() 0 +arrays)))

(defun solar-held ()
	; (solar-held) -> ((lo hi) ...)
	;the box in a wing's frame of the spindle, which holds its mast
	(list (list (doubles +double_0 (neg +mast_wide) (neg +mast_wide)) (doubles +spindle_radius +mast_wide +mast_wide))))

(defun solar-place (frame k sun)
	; (solar-place frame k sun) -> (at turn)
	;where wing k of the two is and how it is turned, as a ship is,
	;(vessel-frame), (x y z) the station's frame: out either side, turned
	;about its mast to face the sun, a way as the frame is given, as near
	;as it can, (station-wing-turn)
	(bind '(x y z) frame)
	(defq a (* +double_pi (n2d k)) ca (cos a) sa (sin a) out (nums-add (nums-scale x ca) (nums-scale y sa)) along (nums-sub (nums-scale y ca) (nums-scale x sa)))
	(bind '(c s) (station-wing-turn (doubles (nums-dot sun x) (nums-dot sun y) (nums-dot sun z)) a))
	(list (nums-scale z +solar_up) (quat-frame (nums-scale out +double_-1) (nums-sub (nums-scale z c) (nums-scale along s)))))

;module
(export-symbols '(solar-sections solar-held solar-place +arrays))
(env-pop)
