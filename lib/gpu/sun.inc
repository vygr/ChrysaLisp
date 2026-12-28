;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sun's map, for shade from the sun: what the sun sees of a square
; of the world, drawn from the sun all one way, each pixel how far from
; it what is nearest it there is. A pixel shader that imports
; lib/gpu/shaders/sun.shader finds how much of the sun reaches a place
; by it, (sun-lit), and lights it by that, a face in the shade of
; anything, of a tree, a bridge, a hill, itself.
;
; The map is a picture, drawn by a render of its own, (Render-tris), with
; the vertex shader of each thing that says where it is in the sun's
; view, (sun-lens), and lib/gpu/shaders/sun_depth.shader; by the GPU and
; read back, or by the nodes, onto pixels in shared memory, which the
; frames of the app then read, as any picture. There are two: one is
; drawn while the other is read, and they change places when it is whole.
; It is drawn again only now and then, the world is still and the sun
; slow, as the app says: when the eye has gone a way across it, or the
; sun has turned.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./render_farm.inc")

;the inputs of a shader that reads a sun's map, by the name it has in there,
;"sun" or "near": how many pixels across it is and how much of its depth a face
;leans in one, (sun-lit), so many pixels of it if by is given; and how far out
;from a face a place is looked up in it, so many of its pixels

(defmacro sun-vals (name texels size deep &optional by)
	; (sun-vals name texels size deep [by]) -> ((name val) ...)
	`(list (list ',(sym (cat name "_texels")) (n2d ,texels))
		(list ',(sym (cat name "_bias")) (/ ,(if by `(* ,by ,size) size) (* (n2d ,texels) ,deep)))))

(defmacro sun-push (name texels size by)
	; (sun-push name texels size by) -> (name val)
	`(list ',(sym (cat name "_push")) (/ (* ,by ,size) (n2d ,texels))))

;module
(env-push)

(defq +sun_depth_file "lib/gpu/shaders/sun_depth.shader"
	;how near straight up or down the light is, its across and up squared,
	;for the map to be laid along the world's x
	+sun_overhead (n2d 0.0001)
	;how far a map laid on the floor is turned from the world's x, 27 degrees
	+sun_floor_cos (cos (n2d 0.4712)) +sun_floor_sin (sin (n2d 0.4712)))

(defun sun-lens (centre way size deep texels)
	; (sun-lens centre way size deep texels) -> mat4
	;the sun's view, all one way, the way of the light, 1 less way, the
	;unit way to the sun: of a square size across with centre in the
	;middle of it, from deep/2 nearer the sun than centre to deep/2 further,
	;-1 to 1 across and up and 0 to 1 deep. Its middle moves a pixel of
	;the map at a time, texels of them across, so the map of a world that
	;is still is the same wherever the square is, and its shade does not
	;crawl as it moves; texels :nil, its middle is centre, for a map of a
	;thing that moves, that it stays still in
	(bind '(sx sy sz) way)
	(defq fx (neg sx) fy (neg sy) fz (neg sz)
		;across, level if it can be, and up the map, square to it
		ax (neg fz) az fx)
	(when (< (+ (* ax ax) (* az az)) +sun_overhead)
		(setq ax +double_1 az +double_0))
	(defq k (recip (sqrt (+ (* ax ax) (* az az)))) ax (* ax k) az (* az k)
		;up = across x the light's way
		ux (neg (* az fy)) uy (- (* az fx) (* ax fz)) uz (* ax fy)
		half (/ +double_2 size)
		cx (first centre) cy (second centre) cz (third centre)
		ca (+ (* ax cx) (* az cz)) cu (+ (* ux cx) (* uy cy) (* uz cz)) cf (+ (* fx cx) (* fy cy) (* fz cz)))
	(when texels
		(defq step (/ size (n2d texels)))
		(setq ca (* step (floor (/ ca step))) cu (* step (floor (/ cu step)))))
	(doubles (* ax half) +double_0 (* az half) (neg (* ca half))
		(* ux half) (* uy half) (* uz half) (neg (* cu half))
		(/ fx deep) (/ fy deep) (/ fz deep) (- +double_1/2 (/ cf deep))
		+double_0 +double_0 +double_0 +double_1))

(defun sun-lens-floor (centre way size deep texels)
	; (sun-lens-floor centre way size deep texels) -> mat4
	;as (sun-lens), with the map laid on the floor of the world, y 0, and
	;not across the light: whatever way the light is, a place of the floor is
	;at the same part of the same pixel, so the shade on it of what is still
	;does not crawl as the light goes round, where the pixels of the other
	;turn with it, about the world's middle, and are half of one off from
	;frame to frame some way from there. It is turned a little to the world's
	;x and z, as a long edge along the pixels has steps that run down it. For
	;a light well up, way y no less than a half or so: the lower it is the
	;more a wall is drawn out on the map
	(bind '(sx sy sz) way)
	(bind '(cx cy cz) centre)
	(defq c +sun_floor_cos s +sun_floor_sin kx (/ sx sy) kz (/ sz sy) half (/ +double_2 size) step (/ size (n2d texels))
		;how far across and up the map a place is, for each y it is up
		ay (neg (+ (* c kx) (* s kz))) uy (- (* c kz) (* s kx))
		ca (* step (floor (/ (+ (* c cx) (* s cz)) step))) cu (* step (floor (/ (- (* s cx) (* c cz)) step)))
		cf (neg (+ (* sx cx) (* sy cy) (* sz cz))))
	(doubles (* c half) (* ay half) (* s half) (neg (* ca half))
		(* s half) (* uy half) (neg (* c half)) (neg (* cu half))
		(neg (/ sx deep)) (neg (/ sy deep)) (neg (/ sz deep)) (- +double_1/2 (/ cf deep))
		+double_0 +double_0 +double_0 +double_1))

(ffi "lib/math/lens_box" sun-box?)
; (sun-box? lens lo hi) -> :t | :nil
;is any of a box from lo to hi in a sun's view, (sun-lens): within -1
;to 1 across and up it and 0 to 1 deep. What is not would be clipped
;by the GPU, so a draw of it into the map may be left out. In VP,
;lib/math/lisp.vp

(defun sun-near-lens (lens)
	; (sun-near-lens lens) -> mat4
	;a sun's view, (sun-lens), for (sun-box?) of a map that what is nearer
	;the sun than it is flattened onto, its near face: its depth made a
	;millionth of itself, less a millionth from 1, so a box nearer the sun
	;is in it, and still not one all further than its far face
	(defq out (cat lens))
	(times 4 (elem-set out (+ 8 (!)) (* (const (/ +double_1 (n2d 1000000))) (elem-get lens (+ 8 (!))))))
	(elem-set out 11 (+ (elem-get out 11) (const (- +double_1 (/ +double_1 (n2d 1000000))))))
	out)

(defun sun-picture (texels)
	; (sun-picture texels) -> canvas
	;a map, texels square, its pixels in shared memory where the host has
	;it, black, as far as can be
	(.-> (ifn (canvas-shared texels texels 1) (Canvas texels texels))
		(:fill +argb_black) (:swap +swap_write)))

(defclass Sun-map (texels vfile) :nil
	; (Sun-map texels vfile) -> sun_map
	;two maps, texels square, and the render that draws them, whose own
	;vertex shader is that of vfile, as (Render-tris). Its frames are
	;always read back onto the map's pixels, and it is never let go of
	;for want of frames, it has them only now and then
	(defq maps (list (sun-picture texels) (sun-picture texels))
		render (Render-tris (first maps) vfile +sun_depth_file))
	(def render :readback :t :idle :nil :clear +argb_black)
	(def this :texels texels :maps maps :render render :at 0 :lens :nil :drawing :nil :gen 0)

	(defmethod :render ()
		; (. sun_map :render) -> render
		;the render that draws the map, for its meshes, (:mesh), (:unmesh),
		;and its mail, (:mail), (:tick)
		(get :render this))

	(defmethod :picture ()
		; (. sun_map :picture) -> canvas
		;the map that is whole, for a draw to name as its picture
		(elem-get (get :maps this) (get :at this)))

	(defmethod :lens ()
		; (. sun_map :lens) -> :nil | mat4
		;the sun's view the map that is whole was drawn with, :nil before
		;the first is
		(get :lens this))

	(defmethod :texels ()
		; (. sun_map :texels) -> num
		(get :texels this))

	(defmethod :busy ()
		; (. sun_map :busy) -> :nil | :t
		;a map is being drawn, the next is not to be given yet
		(get :drawing this))

	(defmethod :draw (lens draws)
		; (. sun_map :draw lens draws) -> sun_map
		;the other map drawn, draws as (. render :frame) takes them, each
		;thing with the vertex shader that places it by lens, its input
		;sun_lens. It is the map read once it is whole, (:mail)
		(unless (get :drawing this)
			(defq render (get :render this) other (elem-get (get :maps this) (- 1 (get :at this))))
			(. render :canvas other)
			(def this :drawing lens)
			(if (. render :frame draws) (. this :whole)))
		this)

	(defmethod :whole ()
		; (. sun_map :whole) -> sun_map
		;the map being drawn is whole: it is the one read from now, a
		;generation on, so a GPU that has a copy of it copies it afresh,
		;(shader-strip-texture)
		(defq at (- 1 (get :at this)) gen (inc (get :gen this)))
		(def (elem-get (get :maps this) at) :picture_gen gen)
		(def this :at at :gen gen :lens (get :drawing this) :drawing :nil)
		this)

	(defmethod :poll ()
		; (. sun_map :poll) -> :nil | :t
		;after mail of the render's mailboxes, (. render :read): :t if the
		;map being drawn is whole now, and is the one read
		(when (and (get :drawing this) (not (. (get :render this) :busy)))
			(. this :whole)
			:t))

	(defmethod :close ()
		; (. sun_map :close) -> sun_map
		(. (get :render this) :close)
		this))

;module
(export-symbols '(sun-lens sun-lens-floor sun-box? sun-near-lens sun-picture))
(export-classes '(Sun-map))
(env-pop)
