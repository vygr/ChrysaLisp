;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The shade of a far light, the sun's or the moon's, by maps of it: a
; few of the world, wide and coarse to small and sharp, and one of its
; own for any object that is said to have one. (Shadows) is all an app
; holds of it.
;
; A map is what the light sees of a part of the world, all one way, each
; pixel how far from the light what is nearest it there is. The GPU draws
; them as passes before the frame, and the app's pixel shaders import
; lib/gpu/shaders/shadows.shader and ask (shadows-reach place facing way).
; Nothing else of an app knows of them: where a place is on each map is
; worked out there, a place takes the sharpest it is on, eased to the next
; over its edge, and maps of other casters are laid over each other.
;
; An app says of each map how wide it is and how it is to be drawn,
; (shadow-map), then each frame
;
;	(. shadows :own key mid halves)		for each object with its own
;	(. shadows :frame render way eye forward sides)
;	(. shadows :passes draws_fn)		the passes, for (. render :frame)
;	(. shadows :vals key)				its inputs for a draw, and
;	(. shadows :pictures key)			its pictures, first of the draw's
;
; where a draw that is of an object with its own map says its key, and
; any other :nil. draws_fn is asked for what casts into one map, drawn by
; a vertex shader of (shadow-cast), lib/gpu/shaders/shadow_cast.shader,
; and lib/gpu/shaders/shadow_depth.shader.
;
; An object's own map goes with it, its pixels always at the same places
; of it, so its shade does not crawl over it as it moves and turns. It is
; fitted to what the view sees of the object, for a pixel out of sight is
; a pixel wasted: what a place in sight is shaded by is straight along the
; light from it, so the part of the box in sight, seen along the light,
; is all the map has to hold. It is made smaller and bigger by steps, each
; of them the same pixels till the next.
;
; What the GPU can not keep up with, it is given less of, by the rungs of
; an app's ladder, lib/gpu/detail.inc, (:rungs) and (:rung): the wide maps
; drawn less often, then fewer objects with their own, the biggest in the
; view keeping theirs and those that must have one last, then maps of
; fewer pixels. Nothing pops: an object's map eases in and out.
;
; A flat face is never in its own shade however low the light: a place is
; looked up as far out along its normal as the reads of its map reach
; along it, worked out here of the size of the map's pixels, and no other
; bias is wanted. Measured against a ray to the light from every pixel,
; 2027-01-01, tests/lib/gpu/shadows.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././class/struct.inc")
(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "./render_farm.inc")
(import "./shadow_kinds.inc")

;module
(env-push)

;a map of the world, as the app says it, (shadow-map), then what it was
;last drawn as, :nil before it is: its view, where the eye was, the middle
;of it, which way the eye looked, the way to the light, when, how many pixels across it was, and how wide one is
(enums +shadow_map 0
	(enum name wide texels deep ahead every soft casts floor
		lens eye mid look lit drawn pixels pixel))

;an object that has its own, its key, the middle of its box, the half
;ways of the box, must it have it, which of the own maps is its, how much
;that counts, which step of its size it is across and up, its view, how
;wide a pixel is and how big it is in the view
(enums +shadow_own 0
	(enum key mid halves must slot part steps lens pixel drawn big))

;how many maps a pixel shader reads, and the inputs of each,
;lib/gpu/shaders/shadow_slot.shader
(defq +shadow_slots 4)

(defun shadow-names ()
	;the names of the inputs of each, (lens vals how)
	(map! (lambda () (defq slot (cat "shadow" (str (!)))) (map (# (sym (cat slot %0))) '("_lens" "_vals" "_how"))) '() 0 +shadow_slots))

(defq +shadow_names `',(shadow-names))

;how many of its pixels out from a face a place is looked up, by how the
;edge is read, +shadow_soft: as far as the reads of it reach
(defq +shadow_push ''(1d 2d 2d)
	;how quickly a map is all there in from its edge: a tenth of it, or a
	;fiftieth of an object's own, which holds the object and no more
	;and how far on past its object an own map goes along the light, of the
	;object's half, so the ground its shade falls on is on it still
	+shadow_own_deep 6d +shadow_ease 5d +shadow_own_ease 25d +shadow_own_room 1.06d
	;the sizes an own map may be, of the whole of its object, and how much
	;smaller than the next down the part in sight is to be to go to it
	;and by what share the whole goes up at a time, as the object turns in
	;the light: its pixels stay the size they are from one to the next
	+shadow_sizes 8d +shadow_steps ''(1d 0.7d 0.5d 0.35d 0.25d) +shadow_step_slack 0.9d
	;how much bigger in the view than one that has its own map another is to
	;be to take it from it, and how much of a map comes or goes a frame
	+shadow_keep 1.25d +shadow_part 0.0625d
	;how far the light turns before the next map drawn is drawn by it, half a
	;thousandth of a radian, its cosine, a pixel of a map 4096 across at the
	;reach of it: held still between, or the pixels of every map would creep
	;over what is still each frame; and how far it may have gone from that a
	;map was drawn by that is drawn as it is due
	+shadow_turned (- 1d (/ 1d 8000000d)) +shadow_left (- 1d (/ 1d 320000d))
	;a map drawn when it is due: its middle gone so much of it, the eye
	;looking so far round from where it did, or so long gone by, for what has
	;come into the world since
	+shadow_moved 0.15d +shadow_looked 0.866d +shadow_age 3000000
	;how far a map laid on the floor is turned from the world's x, 27 degrees
	+shadow_floor_cos (cos 0.4712d) +shadow_floor_sin (sin 0.4712d)
	;the rungs down: how many times less often a map that is not drawn each
	;frame is, how many objects have their own, of those there may be, -1
	;only those that must, and how many times each map's pixels are halved
	+shadow_rungs ''((1 1 0) (2 1 0) (2 2 0) (3 -1 0) (3 -1 1)))

(defun shadow-map (name wide &rest settings)
	; (shadow-map name wide [:key val ...]) -> shadow_map
	;a map of the world wide across, its middle where the eye is, named as
	;its pass is to be. And, if they are not as here:
	;	:texels 4096	how many pixels across it is
	;	:deep			how deep along the light, 3 times as it is wide
	;	:ahead 0d		how far ahead of the eye its middle is, the way it looks, of its
	;					width
	;	:every 1		drawn each frame; or one frame in so many, the maps
	;					taking turns; or :due, as the eye has gone a way over
	;					it, or (. shadows :stale)
	;	:soft +shadow_soft_dither	how the edge of a shade is read
	;	:casts 1		which of the app's casters it holds, a mask: the maps
	;					of the same are read the sharpest first, and those of
	;					others over them
	;	:floor :t		laid on the floor, y 0, and not across the light,
	;					(shadow-floor), so the shade on it of what is still
	;					is still as the light goes round
	(defq said (apply (const pmap) settings))
	(bind '(texels deep ahead every soft casts floor)
		(map (lambda (key other) (ifn (pfind said key) other))
			'(:texels :deep :ahead :every :soft :casts :floor) (list 4096 (* wide 3d) 0d 1 +shadow_soft_dither 1 :nil)))
	(list name wide texels deep ahead every soft casts floor :nil :nil :nil :nil :nil 0 texels (/ wide (n2d texels))))

(defun shadow-up (way across)
	; (shadow-up way across) -> way
	;up a map, square to the light and to across
	(vec-cross-3d way across))

(defun shadow-lens (way across a0 a1 u0 u1 f0 f1)
	; (shadow-lens way across a0 a1 u0 u1 f0 f1) -> mat4
	;the light's view, all one way, way the way to it: -1 to 1 across from
	;a0 to a1 along across, a way square to the light's, and up from u0 to
	;u1 along (shadow-up), and 0 to 1 from f0 to f1 along the light
	(bind '(ax ay az) across)
	(bind '(ux uy uz) (shadow-up way across))
	(bind '(sx sy sz) way)
	(defq ka (/ 2d (- a1 a0)) ku (/ 2d (- u1 u0)) kf (/ -1d (- f1 f0)))
	(doubles (* ka ax) (* ka ay) (* ka az) (/ (+ a0 a1) (- a0 a1))
		(* ku ux) (* ku uy) (* ku uz) (/ (+ u0 u1) (- u0 u1))
		(* kf sx) (* kf sy) (* kf sz) (/ f0 (- f0 f1))
		0d 0d 0d 1d))

(defun shadow-across (way along)
	; (shadow-across way along) -> way
	;across a map, square to the light, as near along as can be
	(defq out (nums-sub along (nums-scale way (nums-dot along way))) long (nums-dot out out))
	(if (> long 0.0001d) (nums-scale out (recip (sqrt long)))
		;along is the light's own way, any other will do
		(vec-norm (vec-cross-3d way (if (> (abs (first way)) 0.5d) (const (doubles 0d 1d 0d)) (const (doubles 1d 0d 0d)))))))

(defun shadow-square (centre way size deep &optional pixel)
	; (shadow-square centre way size deep [pixel]) -> mat4
	;the light's view of a square of the world, so wide and deep, centre in
	;its middle, or that moved to a whole number of pixels from the world's
	(defq across (shadow-across way (vec-cross-3d (const (doubles 0d 1d 0d)) way)) up (shadow-up way across)
		a (nums-dot across centre) u (nums-dot up centre) f (neg (nums-dot way centre)) half (* 0.5d size) half_deep (* 0.5d deep))
	(if pixel (setq a (* pixel (floor (/ a pixel))) u (* pixel (floor (/ u pixel)))))
	(shadow-lens way across (- a half) (+ a half) (- u half) (+ u half) (- f half_deep) (+ f half_deep)))

(defun shadow-floor (centre way size deep pixel)
	; (shadow-floor centre way size deep pixel) -> mat4
	;as (shadow-square), with the map laid on the floor of the world, y 0,
	;and not across the light: whatever way the light is, a place of the
	;floor is at the same part of the same pixel. It is turned a little to
	;the world's x and z, as a long edge along the pixels has steps that run
	;down it. For a light well up, way y no less than a half or so: the lower
	;it is the more a wall is drawn out on the map
	(bind '(sx sy sz) way)
	(bind '(cx & cz) centre)
	(defq c +shadow_floor_cos s +shadow_floor_sin kx (/ sx sy) kz (/ sz sy) half (/ 2d size) f (neg (nums-dot way centre))
		a (* pixel (floor (/ (+ (* c cx) (* s cz)) pixel))) u (* pixel (floor (/ (- (* s cx) (* c cz)) pixel))))
	(doubles (* c half) (* (neg (+ (* c kx) (* s kz))) half) (* s half) (neg (* a half))
		(* s half) (* (- (* c kz) (* s kx)) half) (neg (* c half)) (neg (* u half))
		(neg (/ sx deep)) (neg (/ sy deep)) (neg (/ sz deep)) (- 0.5d (/ f deep))
		0d 0d 0d 1d))

(ffi "lib/math/lens_box" shadow-box?)
; (shadow-box? lens lo hi) -> :t | :nil
;is any of a box from lo to hi in a light's view, (shadow-lens): within -1
;to 1 across and up it and 0 to 1 deep. What is not would be clipped
;by the GPU, so a draw of it into the map may be left out. In VP,
;lib/math/lisp.vp

(defun shadow-over (lens)
	; (shadow-over lens) -> mat4
	;a light's view for (shadow-box?) of a map that what is nearer the light
	;than it is flattened onto, its near face: its depth made a millionth of
	;itself, less a millionth from 1, so a box nearer the light is in it, and
	;still not one all further than its far face
	(defq out (cat lens))
	(times 4 (elem-set out (+ 8 (!)) (* (const (/ 1d 1000000d)) (elem-get lens (+ 8 (!))))))
	(elem-set out 11 (+ (elem-get out 11) (const (- 1d (/ 1d 1000000d)))))
	out)

(defun shadow-along (lens by)
	; (shadow-along lens by) -> mat4
	;the view a map was drawn with, gone by so far with what is on it
	(defq out (cat lens))
	(each (# (elem-set out (+ %0 3) (- (elem-get lens (+ %0 3)) (nums-dot (slice lens %0 (+ %0 3)) by)))) '(0 4 8))
	out)

(defun shadow-cut (places eye side)
	; (shadow-cut places eye side) -> places
	;the part of a flat shape, its corners in turn, on the seen side of a
	;side of the view
	(defq out (list))
	(when (nempty? places)
		(defq a (last places) da (nums-dot side (nums-sub a eye)))
		(each (lambda (b)
				(defq db (nums-dot side (nums-sub b eye)))
				(if (/= (if (< da 0d) 0 1) (if (< db 0d) 0 1))
					(push out (nums-add a (nums-scale (nums-sub b a) (/ da (- da db))))))
				(if (>= db 0d) (push out b))
				(setq a b da db))
			places))
	out)

(defun shadow-sight (mid halves eye sides)
	; (shadow-sight mid halves eye sides) -> :nil | :t | places
	;what of a box is in sight, its middle and half ways: none of it, :nil,
	;all, :t, or some, the corners of that part
	(defq off (nums-sub mid eye) cuts (list))
	(when (every (lambda (side)
				(defq far (nums-dot off side) reach (reduce (# (+ %0 (abs (nums-dot %1 side)))) halves 0d))
				(if (< far reach) (push cuts side))
				(> (+ far reach) 0d)) sides)
		(cond
			((empty? cuts) :t)
			(:t (defq out (list))
				(each (lambda (h)
						;the two faces square to each half way
						(defq p (elem-get halves (% (+ (!) 1) 3)) q (elem-get halves (% (+ (!) 2) 3)))
						(each (lambda (face)
								(defq places (list (nums-add (nums-add face p) q) (nums-add (nums-sub face p) q)
									(nums-sub (nums-sub face p) q) (nums-sub (nums-add face p) q)))
								(each (# (setq places (shadow-cut places eye %0))) cuts)
								(each (# (push out %0)) places))
							(list (nums-add mid h) (nums-sub mid h))))
					halves)
				;an eye inside it sees from where it is
				(if (every (# (<= (abs (nums-dot off %0)) (nums-dot %0 %0))) halves) (push out eye))
				(if (nempty? out) out)))))

(defun shadow-size (half)
	; (shadow-size half) -> num
	;no less than half, the next of sizes an eighth of an octave apart
	(exp (* (const (/ (log 2d) +shadow_sizes)) (ceil (* (const (/ +shadow_sizes (log 2d))) (log (max half 0.000001d)))))))

(defun shadow-step (need had)
	; (shadow-step need had) -> num
	;which step of its size an own map is to be for need of all of it to be
	;in it, one smaller than it had only if that is well in it
	(defq step 0)
	(each! (lambda (size) (if (<= need (* size (if (> (!) had) +shadow_step_slack 1d))) (setq step (!))))
		(list +shadow_steps) 1)
	step)

(defun shadow-span (need half had pixels)
	; (shadow-span need half had pixels) -> (from to step)
	;where along one way an own map is, from its object's middle, for need,
	;(least most), of its box's half to be on it: a step of the whole, its
	;middle a whole number of its pixels from the object's
	(bind '(least most) need)
	(defq room (* half +shadow_own_room) step (shadow-step (/ (- most least) (* 2d half)) had)
		size (* room (elem-get +shadow_steps step)) pixel (/ (* 2d size) (n2d pixels))
		;no further over than its box goes
		over (- room size) mid (max (neg over) (min over (* 0.5d (+ least most)))) mid (* pixel (floor (+ 0.5d (/ mid pixel)))))
	(list (- mid size) (+ mid size) step))

(defclass Shadows (maps &optional most own_texels own_soft own_casts own_each) :nil
	; (Shadows maps [most own_texels own_soft own_casts own_each]) -> shadows
	;the shade of a light by these maps of the world, (shadow-map), no more
	;than three, and a map of its own for up to most objects, 4 of them if
	;not said, 2048 pixels across, of the casters own_casts, 1. Each is
	;drawn every frame, or only those of the own_each biggest in the view
	;and any that must, and of the rest one a frame, by turns
	(def this :maps maps :most (ifn most 4) :own_texels (ifn own_texels 2048) :own_soft (ifn own_soft +shadow_soft_dither)
		:own_casts (ifn own_casts 1) :own_each own_each :all_due :t :owns (pmap) :asked (list) :taken (list) :own_pixels 0 :seen (list) :way :nil :on :nil :count 0 :rung 0 :due (list)
		:child :nil :kept (pmap) :drew 0
		;a picture for a map that is not there
		:blank (.-> (ifn (canvas-shared 1 1 1) (Canvas 1 1)) (:fill +argb_black) (:swap +swap_write)))

	(defmethod :own (key mid halves &optional must)
		; (. shadows :own key mid halves [must]) -> shadows
		;an object that is to have a map of its own this frame, key whatever
		;tells it from others: the middle of the box its map is to hold, of
		;it and of the ground round it its shade falls on if that is to be as
		;sharp, and the three half ways of the box, its longest first. One
		;that must have it is the last to lose it as the GPU can not keep up
		(push (get :asked this) (list key mid halves must -1 0d '(0 0) :nil 0d 0 0d))
		this)

	(defmethod :stale (&optional name)
		; (. shadows :stale [name]) -> shadows
		;what the map of that name holds has changed, or all of them: it is
		;drawn again at the next frame
		(each (# (if (or (not name) (eql name (elem-get %0 +shadow_map_name))) (elem-set %0 +shadow_map_lens :nil))) (get :maps this))
		(unless name (def this :all_due :t))
		this)

	(defmethod :wide (name wide)
		; (. shadows :wide name wide) -> shadows
		;that map of the world to be no less than wide now, and as much
		;deeper, for an eye that backs off: by steps, an eighth of an octave
		;each, its pixels staying the size they are between
		(defq shadow (some (# (if (eql name (elem-get %0 +shadow_map_name)) %0)) (get :maps this)) wide (shadow-size wide)
			was (elem-get shadow +shadow_map_wide))
		(unless (= wide was)
			(elem-set shadow +shadow_map_deep (* (elem-get shadow +shadow_map_deep) (/ wide was)))
			(elem-set shadow +shadow_map_wide wide)
			(elem-set shadow +shadow_map_lens :nil))
		this)

	(defmethod :rungs ()
		; (. shadows :rungs) -> num
		;how many rungs down there are to take
		(dec (length +shadow_rungs)))

	(defmethod :rung (rung)
		; (. shadows :rung rung) -> shadows
		;on that rung, 0 all of it, one past the last the last
		(defq rung (max 0 (min rung (. this :rungs))))
		(when (/= rung (get :rung this))
			;another size of map is another picture
			(if (/= (third (elem-get +shadow_rungs rung)) (third (elem-get +shadow_rungs (get :rung this)))) (. this :stale))
			(def this :rung rung))
		this)

	(defmethod :on? ()
		; (. shadows :on?) -> :t | :nil
		(get :on this))

	(defmethod :way ()
		; (. shadows :way) -> :nil | way
		;the way to the light the maps are drawn by, a step behind it at most
		(get :way this))

	(defmethod :drawn_from (name)
		; (. shadows :drawn_from name) -> :nil | eye
		;where the eye was as the map of that name was last drawn, :nil before
		;it is: a land whose shape goes by the eye, lib/mesh/morph.inc, is on
		;the map as it was from there, and is looked up there so
		(some (# (if (eql name (elem-get %0 +shadow_map_name)) (elem-get %0 +shadow_map_eye))) (get :maps this)))

	(defmethod :frame (render way eye forward sides)
		; (. shadows :frame render way eye forward sides) -> shadows
		;what maps there are this frame, and which of them are to be drawn:
		;way the unit way to the light, or :nil for none, the light down or
		;its shade not wanted, forward the eye's, and sides the view's,
		;(view-sides). None if the GPU does not draw the render's frames
		(raise :count :maps :rung :asked)
		(bind '(less fewer halved) (elem-get +shadow_rungs rung))
		(defq on (and way (. render :gpu?) :t) had (get :way this) now (pii-time) due (list) child (hash (get :jobs render)))
		;the maps are kept by the GPU's child: another child has none of them
		(unless (and on (get :on this) (eql child (get :child this))) (. this :stale))
		(when on
			(if (or (not had) (< (nums-dot had way) +shadow_turned)) (def this :way (setq had way)))
			(each (lambda (shadow)
					(enum-bind +shadow_map shadow wide texels deep ahead every floor lens mid look lit drawn)
					(defq at (nums-add eye (nums-scale forward (* wide ahead))) pixels (>> texels halved))
					(when (or (not lens) (if (num? every) (= (% (+ count (!)) (if (= every 1) 1 (* every less))) 0)
							(or (> (- now drawn) +shadow_age) (< (nums-dot had lit) +shadow_left) (> (vec-length-squared (nums-sub at mid)) (* wide wide +shadow_moved +shadow_moved))
								(and (> ahead 0d) (< (nums-dot forward look) +shadow_looked)))))
						;its middle moves a pixel of it at a time, from the world's
						;middle, so the shade of what is still is still on it
						(defq pixel (/ wide (n2d pixels)))
						(elem-set shadow +shadow_map_lens (if floor (shadow-floor at had wide deep pixel) (shadow-square at had wide deep pixel)))
						(elem-set shadow +shadow_map_eye eye)
						(elem-set shadow +shadow_map_mid at)
						(elem-set shadow +shadow_map_look forward)
						(elem-set shadow +shadow_map_lit had)
						(elem-set shadow +shadow_map_drawn now)
						(elem-set shadow +shadow_map_pixels pixels)
						(elem-set shadow +shadow_map_pixel pixel)
						(push due (list (elem-get shadow +shadow_map_name) pixels (elem-get shadow +shadow_map_lens) (elem-get shadow +shadow_map_casts) (elem-get shadow +shadow_map_name)))))
				maps))
		(. this :owns (if on asked '()) eye sides (if (< fewer 0) 0 (/ (get :most this) fewer)) (>> (get :own_texels this) halved) due)
		(def this :on on :count (inc count) :asked (list) :due due :kept (pmap) :child child :drew (length due))
		this)

	(defmethod :owns (asked eye sides most pixels due)
		; (. shadows :owns asked eye sides most pixels due) -> shadows
		;which of the objects that asked have their own this frame, most of
		;them and any that must, those biggest in the view, each map fitted
		;to what is seen of it and put on due
		(defq had (get :owns this) way (get :way this) casts (get :own_casts this) was (get :seen this)
			seen (reduce (lambda (out own)
					(enum-bind +shadow_own own mid halves)
					(when (defq sight (shadow-sight mid halves eye sides))
						(elem-set own +shadow_own_lens sight)
						;one that has its own keeps it from one not much bigger
						(push out (elem-set own +shadow_own_big (* (if (pfind had (first own)) +shadow_keep 1d)
							(/ (vec-length (first halves)) (max 0.001d (vec-dist mid eye)))))))
					out) asked (list))
			seen (sort seen (lambda (a b) (if (> (elem-get a +shadow_own_big) (elem-get b +shadow_own_big)) -1 1)))
			owns (pmap) taken (list) left most
			each_frame (ifn (get :own_each this) (length seen)) all_due (get :all_due this) count (get :count this) turn :nil least count
			;one that had none waits till one that is to lose its own has eased
			;out of it, so there are never more than there is room to read
			room (- most (length (filter (# (and (not (elem-get %0 +shadow_own_must)) (pfind had (first %0)))) seen))))
		;of the small ones, whose turn it is, the one drawn the longest ago
		(each! (lambda (own)
				(and (defq old (pfind had (first own))) (or (not turn) (< (elem-get old +shadow_own_drawn) least))
					(setq least (elem-get old +shadow_own_drawn) turn (first own))))
			(list seen) (min each_frame (length seen)))
		(each (lambda (own)
				(enum-bind +shadow_own own key mid halves must slot part steps lens)
				(defq small (and (not must) (>= (!) each_frame)) old (pfind had key) wanted (or must (and (> left 0) (or old (> room 0)))))
				(when (and wanted (not must))
					(-- left)
					(unless old (-- room)))
				(when old (enum-bind +shadow_own old slot part steps))
				(setq part (cond
					;one that has just come into sight has it all at once
					((and wanted (not old) (not (find key was))) 1d)
					(wanted (min 1d (+ part +shadow_part)))
					((max 0d (- part +shadow_part)))))
				(cond
					((<= part 0d))
					((and old small (not all_due) (nql key turn) (= (first steps) 0) (= (second steps) 0))
						;not its turn: the map it has goes along with it
						(push taken (setq own (cat old)))
						(elem-set own +shadow_own_lens (shadow-along (elem-get old +shadow_own_lens) (nums-sub mid (elem-get old +shadow_own_mid))))
						(elem-set own +shadow_own_mid mid)
						(elem-set own +shadow_own_part part)
						(pinsert owns key own))
					(:t (defq across (shadow-across way (first halves)) up (shadow-up way across)
							wide (map (lambda (along) (shadow-size (reduce (# (+ %0 (abs (nums-dot %1 along)))) halves 0d))) (list across up way))
							;all of a small one, for it is not fitted to the view each frame
							needs (if (and (list? lens) (not small))
								(map (lambda (along half)
										(defq on (map (# (nums-dot along (nums-sub %0 mid))) lens))
										(list (max (neg half) (apply (const min) on)) (min half (apply (const max) on))))
									(list across up) wide)
								(map! (# (list (neg %0) %0)) (list wide) 0 2)))
						(bind '((a0 a1 sa) (u0 u1 su)) (map (# (shadow-span %0 %1 %2 pixels)) needs wide steps))
						(defq a (nums-dot across mid) u (nums-dot up mid) f (neg (nums-dot way mid)) deep (third wide))
						(push taken (setq own (list key mid halves must slot part (list sa su)
							(shadow-lens way across (+ a a0) (+ a a1) (+ u u0) (+ u u1) (- f (* deep 1.1d)) (+ f (* deep +shadow_own_deep)))
							(/ (max (- a1 a0) (- u1 u0)) (n2d pixels)) count (elem-get own +shadow_own_big))))
						(pinsert owns key own))))
			seen)
		;each keeps the picture it had, a new one the first that is free
		(defq used (map (# (elem-get %0 +shadow_own_slot)) taken) next 0)
		(each (lambda (own)
				(when (< (elem-get own +shadow_own_slot) 0)
					(while (find next used) (++ next))
					(push used next)
					(elem-set own +shadow_own_slot next))
				(if (= (elem-get own +shadow_own_drawn) count) (push due (list (cat "own " (str (elem-get own +shadow_own_slot))) pixels (elem-get own +shadow_own_lens) casts (elem-get own +shadow_own_key)))))
			taken)
		(def this :all_due :nil :owns owns :taken taken :own_pixels pixels :seen (map (const first) seen))
		this)

	(defmethod :passes (draws_fn)
		; (. shadows :passes draws_fn) -> passes
		;the maps to be drawn, for (. render :frame). (draws_fn vals near casts
		;key) gives the draws of what casts into one: vals the inputs of each
		;that have its view, near for (shadow-box? near lo hi), is any of a box
		;to be on it, casts the mask of the casters, and key whose own it is,
		;or the name of the map of the world. Each draw names its files
		(defq caller (penv))
		(map (lambda ((name pixels lens casts key))
				(list name pixels pixels :t (callback draws_fn caller (list (list 'cast_lens lens)) (shadow-over lens) casts key)))
			(get :due this)))

	(defmethod :made (key)
		; (. shadows :made key) -> (vals pictures)
		;the maps a draw is to read, its object's own if it has one, those of
		;the world, and as there is room the other objects', the biggest
		;first, made once a frame for each key
		(raise :kept :owns :maps :taken)
		(unless (pfind kept key)
			(defq mine (if key (pfind owns key)) own_casts (get :own_casts this) own_soft (get :own_soft this)
				own_pixels (get :own_pixels this)
				row (lambda (own) (list own_casts (elem-get own +shadow_own_pixel) own_pixels own_soft +shadow_own_ease (elem-get own +shadow_own_part)
					(elem-get own +shadow_own_lens) (cat "p own " (str (elem-get own +shadow_own_slot)))))
				rows (if mine (list (row mine)) (list)))
			(when (get :on this)
				(each (lambda (shadow)
						(enum-bind +shadow_map shadow name soft casts lens pixels pixel)
						(push rows (list casts pixel pixels soft +shadow_ease 1d lens (cat "p " name)))) maps)
				(each (# (and (< (length rows) +shadow_slots) (nql %0 mine) (push rows (row %0)))) taken)
				;a layer together, the sharpest of it first
				(setq rows (sort rows (lambda ((ca pa &ignore) (cb pb &ignore)) (cond ((/= ca cb) (- ca cb)) ((< pa pb) -1) (1))))))
			(defq vals (list) pictures (list) before :nil)
			(each! (lambda ((lens_name vals_name how_name))
					(cond
						((< (!) (length rows))
							(bind '(casts pixel pixels soft ease part lens picture) (elem-get rows (!)))
							(push vals (list lens_name lens)
								(list vals_name (doubles (n2d pixels) (* pixel (elem-get +shadow_push soft)) (if (eql casts before) 1d 0d) part))
								(list how_name (doubles (n2d soft) ease)))
							(push pictures picture)
							(setq before casts))
						(:t (push vals (list vals_name (const (doubles 0d 0d 0d 0d))))
							(push pictures (get :blank this)))))
				(list +shadow_names))
			(pinsert kept key (list vals pictures)))
		(pfind kept key))

	(defmethod :vals (&optional key)
		; (. shadows :vals [key]) -> ((name val) ...)
		;the inputs of lib/gpu/shaders/shadows.shader, for a draw of the object
		;of that key, or of anything else: the very same list all the frame
		(first (. this :made key)))

	(defmethod :pictures (&optional key)
		; (. shadows :pictures [key]) -> pictures
		;and its pictures, to go before those the draw's own shader declares
		(second (. this :made key)))

	(defmethod :status ()
		; (. shadows :status) -> str
		;how many maps the frame drew, and how many objects have their own,
		;for a line of status, "" if there are none
		(if (get :on this) (cat ", shade " (str (get :drew this)) " of " (str (+ (length (get :maps this)) (length (get :taken this))))) ""))
	)

;module
(export-symbols '(shadow-map shadow-box? shadow-square shadow-floor shadow-lens shadow-across shadow-up shadow-sight))
(export-classes '(Shadows))
(env-pop)
