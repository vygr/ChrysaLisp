;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; particles, many small pieces thrown out and moved by the GPU
;
; A piece is an instance, (definstance), of the mesh of its kind's shape,
; lib/gpu/shaders/particle_vertex.shader moving it from where, how fast
; and when it was thrown, so all the pieces of a kind are the one draw,
; however many there are, and the app only adds them and lets them go.
; Three shapes: a shard, a mesh tumbling about its axis by its spin; a
; streak, drawn out along its way, square to the eye, as long as the app
; says and shorter as it fades; a speck, a square facing the eye. A
; piece's size is a shard's scale, a streak's width and a speck's half
; width, a streak's and a speck's no less than so many pixels if the app
; says. Gravity pulls them if the app gives one, and a world that wraps
; has them where they are nearest the eye. In a frame whose depth is
; reversed, (defreversed), +particle_reversed_vertex draws them.
;
; The pixel shader is the app's, to light them its own way: it reads the
; varyings place, facing, local, the corner of the mesh, fade, 1 new to 0
; gone, shade, a number of the piece's own from 0 to 1, and form, the
; shape, 0 a shard, 1 a streak, 2 a speck.
;
;	(defq parts (Particles (list +mesh_shard +mesh_spark) life))
;	(. render :mesh +mesh_shard (particle-shard-mesh) +particle_vertex)
;	(. parts :add 0 seconds (list (particle-piece at vel axis spin size seconds)))
;	(cat draws (. parts :draws seconds vvals pvals pictures files))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././mesh/member.inc")

;module
(env-push)

;the vertex shader, how many numbers a piece is, and the shapes, each
;vertex's form
(defq +particle_vertex "lib/gpu/shaders/particle_vertex.shader"
	+particle_reversed_vertex "lib/gpu/shaders/particle_reversed_vertex.shader"
	+particle_grain "lib/gpu/shaders/grain_lit.shader" +particle_floats 12
	+particle_shard 0 +particle_streak 1 +particle_speck 2)

(defun particle-piece (from vel axis spin size born)
	; (particle-piece from vel axis spin size born) -> doubles
	;a piece as the vertex shader has it: where from, its velocity, its
	;spin's unit axis, how fast it spins, radians a second, how big, and
	;when it was born, seconds
	(cat from vel axis (doubles spin size born)))

(defun particle-mesh (verts form)
	; (particle-mesh verts form) -> floats
	;a mesh of corners each where it is, 1 and its normal, as the vertex
	;shader has it, each corner where it is, its normal and its form
	(defq tail (doubles (n2d form)))
	(nums-convert (apply (const cat) (map (lambda (v) (cat (slice v 0 3) (slice v 4 7) tail)) (partition verts 7)))
		(floats)))

(defun particle-shard-mesh ()
	; (particle-shard-mesh) -> floats
	;a shard, a thin triangle a unit from its middle to each corner, both
	;its faces
	(defq a (list +double_0 +double_1 +double_0) b (list (const (n2d -0.87)) +double_-1/2 +double_0)
		c (list (const (n2d 0.87)) +double_-1/2 +double_0) up (list +double_0 +double_0 +double_1)
		down (list +double_0 +double_0 +double_-1) corner (lambda (p n) (cat p (list +double_1) n)))
	(particle-mesh (apply (const doubles) (cat (corner a up) (corner b up) (corner c up)
		(corner a down) (corner c down) (corner b down))) +particle_shard))

(defun particle-streak-mesh ()
	; (particle-streak-mesh) -> floats
	;a streak, a box from -1 to 1 across and up, along from 0 back to -1,
	;lib/mesh/member.inc's
	(defq s (solid-make))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
		+double_2 +double_2 (const (doubles +double_0 +double_1 +double_0)) +double_0 (const (lambda (&ignore) (doubles))))
	(particle-mesh (solid-verts s) +particle_streak))

(defun particle-speck-mesh ()
	; (particle-speck-mesh) -> floats
	;a speck, a square from -1 to 1 across and up, facing the eye
	(defq n (list +double_0 +double_0 +double_1) corner (lambda (x y) (cat (list x y +double_0 +double_1) n)))
	(particle-mesh (apply (const doubles) (cat (corner +double_-1 +double_-1) (corner +double_1 +double_-1)
		(corner +double_1 +double_1) (corner +double_-1 +double_-1) (corner +double_1 +double_1) (corner +double_-1 +double_1)))
		+particle_speck))

(defclass Particles (meshes life) :nil
	; (Particles meshes life) -> particles
	;the pieces flying of each kind, the kind's mesh of meshes, each
	;lasting life seconds: of each its pieces, a floats, and the times
	;they were added, (born kind count), the oldest first
	(def this :meshes meshes :life life :pieces (map (const (lambda (&ignore) (floats))) meshes) :adds (list))

	(defmethod :add (kind born pieces)
		; (. particles :add kind born pieces) -> particles
		;pieces of a kind, (particle-piece)s, born now, seconds, which is
		;no sooner than the last were
		(when (nempty? pieces)
			(push (get :adds this) (list born kind (length pieces)))
			(elem-set (get :pieces this) kind
				(cat (elem-get (get :pieces this) kind) (nums-convert (apply (const cat) pieces) (floats)))))
		this)

	(defmethod :trim (seconds &optional upto)
		; (. particles :trim seconds [upto]) -> particles
		;the pieces older than life let go of, and the oldest more, as they
		;were added, while there are more than upto
		(defq adds (get :adds this) life (get :life this) gone (map (const (lambda (&ignore) 0)) (get :meshes this))
			n 0 left (if upto (. this :count) 0))
		(while (and (< n (length adds))
				(or (>= (- seconds (first (elem-get adds n))) life) (and upto (> left upto))))
			(bind '(& kind count) (elem-get adds n))
			(elem-set gone kind (+ (elem-get gone kind) count))
			(setq left (- left count))
			(++ n))
		(when (> n 0)
			(def this :adds (slice adds n -1))
			(each (lambda (pieces count)
					(if (> count 0) (elem-set (get :pieces this) (!) (slice pieces (* count +particle_floats) -1))))
				(get :pieces this) gone))
		this)

	(defmethod :clear ()
		; (. particles :clear) -> particles
		;none flying
		(def this :pieces (map (const (lambda (&ignore) (floats))) (get :meshes this)) :adds (list))
		this)

	(defmethod :count ()
		; (. particles :count) -> num
		;how many are flying
		(/ (reduce (lambda (n p) (+ n (length p))) (get :pieces this) 0) +particle_floats))

	(defmethod :draws (seconds vvals pvals pictures files)
		; (. particles :draws seconds vvals pvals pictures files) -> draws
		;those older than life let go of, a draw of each kind that has any,
		;its mesh and its pieces, vvals given seconds and life, the vertex
		;shader's of files the library's
		(. this :trim seconds)
		(defq vvals (cat (list (list 'seconds seconds) (list 'life (get :life this))) vvals) out (list))
		(each (lambda (mesh pieces)
				(if (nempty? pieces) (push out (list (list mesh pieces) vvals pvals pictures files))))
			(get :meshes this) (get :pieces this))
		out)
	)

;module
(export-symbols '(particle-piece particle-mesh particle-shard-mesh particle-streak-mesh particle-speck-mesh))
(export-symbols '(+particle_vertex +particle_reversed_vertex +particle_grain +particle_floats +particle_shard +particle_streak +particle_speck))
(export-classes '(Particles))
(env-pop)
