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
(import "././math/random.inc")
(import "./kinds.inc")

;a corner of a particle's mesh, a bare solid's, lib/mesh/solid.inc, and its
;form, a +particle, ./kinds.inc
(enums +particle_vert +solid_bare_size
	(enum form))

;module
(env-push)

;the vertex shader, and how many numbers a piece is
(defq +particle_vertex "lib/gpu/shaders/particle_vertex.shader"
	+particle_reversed_vertex "lib/gpu/shaders/particle_reversed_vertex.shader"
	+particle_puff_lit "lib/gpu/shaders/puff_lit.shader" +particle_floats 12
	;a grain of rock's colour, and how much its own shade darkens it and
	;how far in from its edge it fades, Space's and Trench's
	+grain_colour (doubles (n2d 0.62) (n2d 0.56) (n2d 0.48)) +grain_vary (n2d 0.4) +grain_soft (n2d 0.3))

(defun particle-piece (from vel axis spin size born)
	; (particle-piece from vel axis spin size born) -> doubles
	;a piece as the vertex shader has it: where from, its velocity, its
	;spin's unit axis, how fast it spins, radians a second, how big, and
	;when it was born, seconds
	(cat from vel axis (doubles spin size born)))

(defun particle-mesh (verts form)
	; (particle-mesh verts form) -> floats
	;a mesh of corners each a +solid_vert, as the vertex shader has it, each
	;corner a +particle_vert
	(defq tail (doubles (n2d form)))
	(nums-convert (apply (const cat) (map (# (cat (slice %0 +solid_vert_at_first (inc +solid_vert_at_last))
			(slice %0 +solid_vert_normal_first (inc +solid_vert_normal_last)) tail)) (partition verts +solid_vert_size)))
		(floats)))

(defun particle-triangle-mesh (form &optional one)
	; (particle-triangle-mesh form [one]) -> floats
	;a triangle a unit from its middle to each corner, both its faces, or
	;one face if one, drawn with no cull, of a form
	(defq a (list +double_0 +double_1 +double_0) b (list (const (n2d -0.87)) +double_-1/2 +double_0)
		c (list (const (n2d 0.87)) +double_-1/2 +double_0) up (list +double_0 +double_0 +double_1)
		down (list +double_0 +double_0 +double_-1) corner (# (cat %0 (list +double_1) %1)))
	(particle-mesh (apply (const doubles) (cat (corner a up) (corner b up) (corner c up)
		(if one '() (cat (corner a down) (corner c down) (corner b down))))) form))

(defun particle-shard-mesh ()
	; (particle-shard-mesh) -> floats
	;a shard, a thin triangle a unit from its middle to each corner, both
	;its faces, as it tumbles, lit
	(particle-triangle-mesh +particle_shard))

(defun particle-disc-mesh ()
	; (particle-disc-mesh) -> floats
	;a disc of exhaust, a shard's triangle, one face, square to the
	;piece's axis, its size the circle the triangle holds; it glows, so is
	;the same from either side, drawn with no cull, :none to (:draws)
	(particle-triangle-mesh +particle_disc :t))

(defun particle-puff-mesh ()
	; (particle-puff-mesh) -> floats
	;a puff of dust, smoke or fire, a shard's triangle, one face, facing
	;the eye, its size the circle the triangle holds, drawn with no cull,
	;:none to (:draws), puff_lit.shader
	(particle-triangle-mesh +particle_puff :t))

(defun particle-trail (out from to gone seconds dt apart most size &optional drift spread least)
	; (particle-trail out from to gone seconds dt apart most size [drift spread least]) -> gone
	;the puffs a thing leaves behind it in a step of dt, gone from a place
	;to another, put in out: one each time it has gone apart since the
	;last, gone how far it had gone since the last as the step began, so
	;they lie apart all along its way at any frame rate, no more than most
	;a step; each born as it was there, so big, its axis the way it went,
	;so a disc, (particle-disc-mesh), lies square to it; each thrown its
	;own way as fast as drift at most, and its size from 1 less half of
	;spread to 1 more of it, as given. How far it has gone since the last,
	;for the next step: what a thing keeps of its trail, 0 when new. None,
	;and gone as it was, if it went no further than least a second, or no
	;time has gone, a game held. A missile's trail, an engine's, a spark's
	;embers.
	(defq far (vec-dist to from))
	(cond
		((or (<= dt +double_0) (<= far (* dt (ifn least +double_0)))) gone)
		(:t (defq way (nums-scale (nums-sub to from) (/ +double_1 far)) d (- apart gone) n 0
				least_size (if spread (- +double_1 (* spread +double_1/2))))
			(while (and (<= d far) (< n most))
				(push out (particle-piece (nums-add from (nums-scale way d))
					(if drift (nums-scale (rnd-way) (* drift (rnd-unit))) (const (doubles +double_0 +double_0 +double_0)))
					way +double_0 (if spread (* size (+ least_size (* spread (rnd-unit)))) size) (- seconds (* dt (- +double_1 (/ d far))))))
				(setq d (+ d apart) n (inc n)))
			(min apart (- far (- d apart))))))

(defun grain-vals (sun_light pillars_light)
	; (grain-vals sun_light pillars_light) -> pvals
	;puff_lit.shader's values for grains of rock and their dust in the
	;light of a sun and a glow, Space's and Trench's: lit, each its own
	;shade, held as they fade
	(list (list 'colour +grain_colour) (list 'lit +double_1) (list 'vary +grain_vary) (list 'hold +double_1)
		(list 'soft +grain_soft) (list 'light (nums-add (nums-add (nums-scale sun_light (const (n2d 1.1))) pillars_light)
			(const (doubles (n2d 0.08) (n2d 0.08) (n2d 0.08)))))))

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
	(defq n (list +double_0 +double_0 +double_1) corner (# (cat (list %0 %1 +double_0 +double_1) n)))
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
		(/ (reduce (# (+ %0 (length %1))) (get :pieces this) 0) +particle_floats))

	(defmethod :draws (seconds vvals pvals pictures files &optional cull)
		; (. particles :draws seconds vvals pvals pictures files [cull]) -> draws
		;those older than life let go of, a draw of each kind that has any,
		;its mesh and its pieces, vvals given seconds and life, the vertex
		;shader's of files the library's, and a cull of its own if given,
		;:none for a face seen from either side, a disc's
		(. this :trim seconds)
		(defq vvals (cat (list (list 'seconds seconds) (list 'life (get :life this))) vvals) out (list))
		(each (lambda (mesh pieces)
				(if (nempty? pieces) (push out (if cull (list (list mesh pieces) vvals pvals pictures files cull)
					(list (list mesh pieces) vvals pvals pictures files)))))
			(get :meshes this) (get :pieces this))
		out)
	)

;module
(export-symbols '(particle-piece particle-mesh particle-shard-mesh particle-disc-mesh particle-puff-mesh particle-streak-mesh particle-speck-mesh particle-trail grain-vals))
(export-symbols '(+particle_vertex +particle_reversed_vertex +particle_floats +particle_puff_lit))
(export-classes '(Particles))
(env-pop)
