;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a missile's motor leaves behind it, discs of exhaust along the way it
; has come, those of Fleet's, as big and as far apart as the missile is long,
; so a toy's trail is a toy's. The missile itself is ./bolts.inc's, four times
; as long as it is wide, (bolt-draw) and (bolt-glow).
;
;	(defq trails (Trails +mesh_trail))
;	(. trails :meshes render)
;	(setq last (. trails :lay at way long last seconds dt))
;	(cat draws going (. trails :draws seconds view eye right up pixel) coming)
;
; It is seen through, so drawn after all that is not, and between the glows of
; those going away and of those coming, (bolt-coming?).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "./particles.inc")
(import "./bolts.inc")

;what a missile's motor burns like, and how fast one spins as it flies, radians
;a second
(defq +motor_colour (doubles +double_1 (n2d 0.55) (n2d 0.15)) +motor_spin +double_9)

;module
(env-push)

;how long a disc lasts, seconds; how far apart they are and how big, of how long
;the missile is; the most of one a frame; the fewest pixels one is across; what
;pulls them; how much they hide, and their colour
(defq +trail_life (n2d 0.35) +trail_apart (n2d 0.1125) +trail_size (n2d 0.09375) +trail_most 24 +trail_pixels +double_2
	+trail_pull (doubles +double_0 +double_0 +double_0) +trail_hide +double_1 +trail_colour (doubles (n2d 0.55) (n2d 0.75) +double_1))
;module

(defclass Trails (mesh) :nil
	; (Trails mesh) -> trails
	;none yet, its mesh of that number
	(def this :mesh mesh :discs (Particles (list mesh) +trail_life))

	(defmethod :meshes (render)
		; (. trails :meshes render) -> trails
		;its mesh given to a render
		(. render :mesh (get :mesh this) (particle-disc-mesh) (first +puff_files))
		this)

	(defmethod :lay (at way long last seconds dt)
		; (. trails :lay at way long last seconds dt) -> last
		;what the motor of one so long, its nose now at a place and going the unit
		;way, has left in the last dt, (particle-trail): last what this said of it the
		;time before, :nil if it is new, and that for the next
		(defq size (* long +trail_size) tail (nums-sub at (nums-scale way (+ long size))) puffs (list) gone +double_0)
		(when last
			(bind '(from had) last)
			(setq gone (particle-trail puffs from tail had seconds dt (* long +trail_apart) +trail_most size))
			(if (nempty? puffs) (. (get :discs this) :add 0 seconds puffs)))
		(list tail gone))

	(defmethod :count ()
		; (. trails :count) -> num
		(. (get :discs this) :count))

	(defmethod :clear ()
		; (. trails :clear) -> trails
		(. (get :discs this) :clear)
		this)

	(defmethod :draws (seconds lens eye right up pixel)
		; (. trails :draws seconds lens eye right up pixel) -> draws
		;all of them, how they are seen and how wide a pixel is a metre off
		(. (get :discs this) :draws seconds (list (list 'lens lens) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +trail_pixels) (list 'gravity +trail_pull))
			(list (list 'colour +trail_colour) (list 'most +trail_hide)) '() +puff_files :none))
)

;module
(export-symbols '())
(export-classes '(Trails))
(env-pop)
