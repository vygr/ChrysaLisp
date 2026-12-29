;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a frame of it, a pixel shader, all of the picture by the one
; square, lib/gpu/shaders/sky_vertex.shader: a ray from the eye to the
; voxel it meets, one from there to the sun, and what is about it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./march.shader")
(import "./given.shader")

;how many things a ray meets, mirrors all but the last
(defconst bounces 4)

;how far off what is smooth a ray from it starts, clear of it
(defconst clear_of 0.3
	;the least of what a mirror shows that is worth a ray of its own
	faint 0.08
	;how far off a thing can be and still shade a place, voxels, less and
	;less of it from a bit over half of that on. A ray to the sun goes round
	;the cube as any does, so its edges are nowhere to be seen
	shade_far 512.0)

;the lamps, ./lamp.shader, and what each attribute is of, +vox_stuffs
(deftexture lamps)
(deftexture colours)

;the eye, voxels, in the cube, its ways, the way to the sun and its light,
;the air far off, level and overhead
(definput :vec3 eye forward right up sun light haze above)
;how wide and high the frame is at a distance of 1
(definput :vec2 spread)
;the craft's own lamp: where it hangs, the way it shines, and its light, none
;if it is off
(definput :vec3 beam_at beam_way beam)
;how far is seen, all of it air by then, and what is drawn, a +vox_look
(definput :float far)
(definput :int look)

(defvarying :vec2 screen)

;the air a way, and the sun in it
(defun air :vec3 (:vec3 way)
	(+ (mix haze above (pow (clamp (+ 0.5 (* 0.5 (:y way))) 0.0 1.0) 1.5))
		(* light 0.35 (pow (max (dot way sun) 0.0) 24.0))))

;1 for a voxel at a place that goes round the cube, else 0
(defun there :float (:vec3 v)
	(if (solid (logand (int (:x v)) +vox_low) (logand (int (:y v)) +vox_low) (logand (int (:z v)) +vox_low)) 1.0 0.0))

;how shut in the corner of a face is, by the two voxels beside it and the
;one across it, 0 open to 3
(defun corner :float (:float a b c)
	(if (> (+ a b) 1.5) 3.0 (+ a b c)))

;how open a place on a face is, 1 all of it: each corner by the voxels that
;stand over it, and blended across the face. v is the voxel in front of the
;face, across and along the ways of it, at how far over it
(defun open-at :float (:vec3 v across along :vec2 at)
	(defq a0 (there (- v across)) a1 (there (+ v across)) b0 (there (- v along)) b1 (there (+ v along))
		c00 (corner a0 b0 (there (- v across along))) c10 (corner a1 b0 (there (- (+ v across) along)))
		c01 (corner a0 b1 (there (+ (- v across) along))) c11 (corner a1 b1 (there (+ v across along))))
	(- 1.0 (* 0.24 (mix (mix c00 c10 (:x at)) (mix c01 c11 (:x at)) (:y at)))))

;how open a place that is smooth is, by how far off all surfaces two
;places over it are: as far as they are over it, if nothing else is near
(defun open-over :float (:vec3 p s)
	(- 1.0 (* 0.45 (clamp (- 1.0 (/ (off-at (+ p (* s 6.0))) 6.0)) 0.0 1.0))
		(* 0.4 (clamp (- 1.0 (/ (off-at (+ p (* s 15.0))) 15.0)) 0.0 1.0))))

;how a place on a voxel is lit: p there, n its face, s its way out, v the
;voxel, q that in the cube, off how far off it a ray starts, which face, and
;how open it is if that is known, else below 0. And how much of the sun
;comes to it, 0 to 1
(defun lit-at :vec4 (:vec3 p n s v q :float off face openness)
	(defq facing (max (dot s sun) 0.0) open 1.0 bare (if (> facing 0.0) 1.0 0.0))
	(when (and (> facing 0.0) (/= look +vox_look_unshaded) (/= look +vox_look_plain))
		(defq shut (march (+ (- p v) q (* s off)) sun shade_far :t))
		(if (> (:w shut) 0.0) (setq bare (ease (* 0.6 shade_far) shade_far (:x shut)) facing (* facing bare))))
	(when (and (/= look +vox_look_unoccluded) (/= look +vox_look_plain))
		(defq in (- p v))
		(setq open (cond
			((>= openness 0.0) openness)
			((is-kind face +vox_face_x) (open-at (+ v n) (vec3 0.0 1.0 0.0) (vec3 0.0 0.0 1.0) (:yz in)))
			((is-kind face +vox_face_y) (open-at (+ v n) (vec3 1.0 0.0 0.0) (vec3 0.0 0.0 1.0) (:xz in)))
			((is-kind face +vox_face_z) (open-at (+ v n) (vec3 1.0 0.0 0.0) (vec3 0.0 1.0 0.0) (:xy in)))
			(:t 1.0))))
	(vec4 (+ (* light facing) (* (mix (* haze 0.55) (mix above haze 0.5) (+ 0.5 (* 0.5 (:y s)))) 0.7 open)) bare))

;a row of what an attribute is of
(defun stuff-of :vec4 (:int of row)
	(texture colours (/ (+ (vec2 (float of) (float row)) 0.5) (vec2 (float +vox_mats) (float +vox_mats_rows)))))

;the least of a lamp's light that is worth a ray
(defconst lamp_least 0.04
	;how far the craft's own lamp reaches, voxels, and how much of the way it
	;shines a place has to be to be in it at all, and in the full of it
	beam_reach 480.0 beam_edge 0.88 beam_full 0.975)

;what the craft's own lamp lights a place by, as (lamps-at): p the place from
;the eye on, at that in the cube, where the ray back to the lamp starts
(defun beam-on :vec3 (:vec3 p at s glance tone tint :float gloss)
	(defq to (- beam_at p) d (max (length to) 0.001) dir (/ to d)
		fade (max 0.0 (- 1.0 (/ (* d d) (* beam_reach beam_reach))))
		strong (* fade (ease beam_edge beam_full (- (dot dir beam_way)))))
	(if (or (<= (* strong (:x beam)) 0.0) (<= (dot s dir) 0.0)) (return (vec3 0.0)))
	(if (and (/= look +vox_look_unshaded) (> (:w (march at dir (- d 1.0) :t)) 0.0)) (return (vec3 0.0)))
	(* strong beam (given-back dir s glance tone tint gloss)))

;the lamp of a room, an int, ./lamp.shader, any room, they go round the cube
(defun lamp-in :vec4 (:vec3 room)
	(texture lamps (/ (+ (vec2 (float (logior (logand (int (:x room)) +vox_lamps_low) (<< (logand (int (:z room)) +vox_lamps_low) +vox_lamps_bits)))
		(float (logand (int (:y room)) +vox_lamps_low))) 0.5) (vec2 (float +vox_lamps_wide) (float +vox_lamps)))))

;where it hangs
(defun lamp-where :vec3 (:vec3 room :vec4 lamp)
	(+ (* room (float +vox_lamp_room)) (vec3 (float (as-byte (:z lamp))) (float (as-byte (:y lamp))) (float (as-byte (:x lamp))))))

;how bright the air glows round a lamp, and how near it is all of that; and
;the most rooms a ray may go through
(defconst halo_bright 4.0 halo_near 16.0 rooms_most 24)

;the air that glows round the lamps a ray goes by, so far along it: the light
;falls off by the square of how far from the lamp it is, to none at
;+vox_lamp_halo, and all of that along the ray has a sum that is known. The
;air a lamp lights is all in its own room, so it is a look at each room the
;ray goes through. gone is how far the eye's ray had come before this, by
;mirrors: it is lost in the air as all else is
(defun halos :vec3 (:vec3 from way :float along gone)
	(defq d (vec3 (if (< (abs (:x way)) slight) slight (:x way)) (if (< (abs (:y way)) slight) slight (:y way))
			(if (< (abs (:z way)) slight) slight (:z way)))
		on (vec3 (if (> (:x d) 0.0) 1.0 0.0) (if (> (:y d) 0.0) 1.0 0.0) (if (> (:z d) 0.0) 1.0 0.0))
		room (floor (/ from (float +vox_lamp_room))) out (vec3 0.0) big (* (float +vox_lamp_halo) (float +vox_lamp_halo)))
	(for (i 0 rooms_most)
		(defq lamp (lamp-in room) of (as-byte (:w lamp)))
		(when (/= of 0)
			(defq to (- (lamp-where room lamp) from) mid (dot to way) off (- (dot to to) (* mid mid)))
			(when (< off big)
				;in and out of it, from its middle
				(defq half (sqrt (- big off)) in (- (max 0.0 (- mid half)) mid) end (- (min along (+ mid half)) mid) near (sqrt (+ off halo_near)))
				(if (> end in)
					(setq out (+ out (* (:xyz (stuff-of of 0)) (- 1.0 (pow (clamp (/ (+ gone mid) far) 0.0 1.0) 8.0))
						(max 0.0 (- (/ (- (atan2 end near) (atan2 in near)) near) (/ (- end in) (+ big halo_near))))))))))
		;the next room, by the wall of this it comes to first
		(defq t (/ (- (* (+ room on) (float +vox_lamp_room)) from) d) next (min (:x t) (min (:y t) (:z t))))
		(if (> next along) (break))
		(cond
			((= next (:x t)) (setq room (+ room (vec3 (- (* 2.0 (:x on)) 1.0) 0.0 0.0))))
			((= next (:y t)) (setq room (+ room (vec3 0.0 (- (* 2.0 (:y on)) 1.0) 0.0))))
			(:t (setq room (+ room (vec3 0.0 0.0 (- (* 2.0 (:z on)) 1.0)))))))
	(* out halo_bright))

;what the lamps about a place light it by: the place in the cube, its way out,
;the way it mirrors the eye, its own colour, that of a glint in it, and how
;glossy it is. Its room and those all round it may have one each that reaches
;it, and each of those has a ray of its own
(defun lamps-at :vec3 (:vec3 at s glance tone tint :float gloss)
	(defq room (floor (/ at (float +vox_lamp_room))) out (vec3 0.0) reach (float +vox_lamp_reach))
	(for (x 0 3) (for (y 0 3) (for (z 0 3)
		(defq there_room (+ room (vec3 (float (- x 1)) (float (- y 1)) (float (- z 1))))
			lamp (lamp-in there_room) of (as-byte (:w lamp)))
		(when (/= of 0)
			(defq to (- (lamp-where there_room lamp) at)
				d (length to) dir (/ to d) facing (dot s dir))
			;less the further, none at its reach, and what is next to none is none
			(defq fade (max 0.0 (- 1.0 (/ (* d d) (* reach reach))))
				strong (- (/ (* 1.4 fade fade (/ (float (as-byte (:y (stuff-of of 1)))) (float +vox_strong_1))) (+ 0.2 (/ (* d d) 1600.0))) lamp_least))
			(when (and (> strong 0.0) (> facing 0.0) (> d (float +vox_lamp_big)))
				(if (and (/= look +vox_look_unshaded) (> (:w (march at dir (- d (float +vox_lamp_big) 2.0) :t)) 0.0)) (setq facing 0.0))
				(if (> facing 0.0)
					(setq out (+ out (* strong (:xyz (stuff-of of 0)) (given-back dir s glance tone tint gloss))))))))))
	out)

(defun main :vec4 (:vec2 frag)
	(defq way (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up)))
		from eye gone 0.0 seen (vec3 0.0) left (vec3 1.0) steps 0.0)
	;the ray from the eye, and on from each mirror it meets: left is how much
	;of what it comes to next is seen
	(for (b 0 bounces)
		(defq met (march from way (- far gone) (/= look +vox_look_plain)) sky (air way))
		(setq steps (+ steps (:z met)))
		(if (/= look +vox_look_plain)
			(setq seen (+ seen (* left (halos from way (if (= (:w met) 0.0) (- far gone) (:x met)) gone)))))
		(when (= (:w met) 0.0)
			(setq seen (+ seen (* left sky)) left (vec3 0.0))
			(break))
		(setq gone (+ gone (:x met)))
		(defq p (+ from (* way (:x met))) face (:y met)
			;the face
			n (cond
				((is-kind face +vox_face_x) (vec3 (if (> (:x way) 0.0) -1.0 1.0) 0.0 0.0))
				((is-kind face +vox_face_y) (vec3 0.0 (if (> (:y way) 0.0) -1.0 1.0) 0.0))
				((is-kind face +vox_face_z) (vec3 0.0 0.0 (if (> (:z way) 0.0) -1.0 1.0)))
				(:t (- way)))
			;the voxel, and where that is in the cube
			smooth (is-kind face +vox_face_within) v (floor (if smooth p (- p (* n 0.5)))) q (- v (* (floor (/ v (float +vox_side))) (float +vox_side)))
			c (cell-at (int (:x q)) (int (:y q)) (int (:z q)))
			;its ink or its paper
			ink (inked (int (:x q)) (int (:y q)) (int (:z q)))
			of (as-byte (if ink (:w c) (:z c))) stuff (stuff-of of 0) glow (:z (stuff-of of 1))
			tone (:xyz stuff) shines (if (= look +vox_look_plain) 0 (as-byte (:w stuff)))
			;no two quite alike, but for mirrors
			grain (fract (* (sin (dot q (vec3 12.9898 78.233 37.719))) 43758.5453))
			mirrors (/ (float (logand shines +vox_shine_low)) (float +vox_shine_low)) gloss (float (>> shines (- +vox_gloss_at +vox_mirrors_at)))
			;what mirrors most of what is about it is a metal, its colour in it
			metal (clamp (- (* 5.0 mirrors) 1.75) 0.0 1.0)
			;the way out of it, its face or as if it were smooth
			lean (if smooth (lean-at p) (vec4 n 0.0)) s (normalize (:xyz lean))
			;the place may be a little under what is smooth, held to a voxel
			;that is there, and what starts from it is not to
			off (if smooth (+ clear_of (max 0.0 (- (+ (:w lean) sunk)))) 0.02)
			;how much it mirrors, more the flatter it is looked along
			flat_on (clamp (- (dot way s)) 0.0 1.0)
			shine (if (= mirrors 0.0) 0.0 (mix mirrors 1.0 (* (min 1.0 (+ 0.5 (* 2.0 mirrors))) (pow (- 1.0 flat_on) 5.0))))
			;next to none for most of the way, then all of it at far
			mist (pow (/ gone far) 8.0))
		(when smooth
			;never seen from behind, as an edge of it may be
			(defq behind (+ (dot way s) 0.02))
			(if (> behind 0.0) (setq s (normalize (- s (* way behind 1.02))))))
		(defq lit (lit-at p n s v q off face (if smooth (open-over p s) -1.0)) tint (mix (vec3 1.0) tone metal)
			out (* tone (mix (+ 0.94 (* 0.12 grain)) 1.0 metal) (- 1.0 shine) (:xyz lit)))
		;the sun itself in it, smaller and brighter the glossier it is
		(if (> gloss 0.5)
			(setq out (+ out (* light tint (:w lit) (* gloss gloss 0.006) (pow (max (dot (reflect way s) sun) 0.0) (pow 2.0 (+ 1.5 (* 0.5 gloss))))))))
		(if (/= look +vox_look_plain)
			(progn
				(defq at (+ (- p v) q (* s off)) glance (reflect way s) matt (* tone (- 1.0 shine)))
				(setq out (+ out (lamps-at at s glance matt tint gloss) (beam-on p at s glance matt tint gloss)))))
		;what glows is seen by its own light, and what glows most is white hot
		;where it is seen straight on
		(setq out (+ out (* (mix tone (vec3 1.0) (* (ease 0.7 1.0 glow) (pow flat_on 2.0))) glow 1.3)))
		(setq seen (+ seen (* left (mix out sky mist))) left (* left shine (- 1.0 mist) (mix (vec3 1.0) tone (* 0.5 metal))))
		(setq way (reflect way s) from (+ p (* s off)))
		;what is left is too little to look for, the air there will do
		(if (< (max (:x left) (max (:y left) (:z left))) faint) (break)))
	(if (= look +vox_look_steps)
		(return (vec4 (min (* (vec3 1.0 0.5 0.2) (/ steps 48.0)) (vec3 1.0)) 1.0)))
	;the last mirror of many has the air in it
	(vec4 (min (+ seen (* left (air way))) (vec3 1.0)) 1.0))
