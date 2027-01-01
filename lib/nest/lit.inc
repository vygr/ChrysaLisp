;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The frames of a world made of leaves, drawn by the GPU: ./lit.shader with
; all it reads, for any app with a world to show, ./scenery.inc.
;
;	(defq render (lit-render canvas) lit (Lit render '(:ivory :onyx)))
;	(. lit :draw (cat (lit-eye eye forward right up lens w h) ...) reads w h 4 +smooth_edges)
;
; A leaf is of one of *vox_stuffs*, ./stuff.inc, or of a material of the palette,
; lib/gpu/materials.inc: of those the app says which, by name, and the first is
; +vox_mat_own_first. What a frame is told besides is the sun, the air, and the
; eye's own lamp, by the names ./lit.shader has for them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/view.inc")
(import "././gpu/render_farm.inc")
(import "././gpu/shapes.inc")
(import "././gpu/sub_frames.inc")
(import "././gpu/smooth.inc")
(import "./stuff.inc")

;module
(env-push)

(defq *lit_files* (list "lib/gpu/shaders/sky_vertex.shader" "lib/nest/lit.shader") +lit_mesh 1
	;how deep a frame looks into glass and mirrors: how many things a ray meets, and one more of an edge, and how many
	;times one in solid glass is turned back in by its sides. All there is, ./lit.shader, as for what is held still;
	;and for what moves till an app says, :glass of its Lit, which looks the same and is half as quick again
	+lit_glass_all `'(,+lit_meets_most ,+lit_meets_most ,+lit_turns_most) +lit_glass ''(10 2 6)
	;how wide the sun is, for each so far off what is in its way is, till an app says, :sun_wide of its Lit
	+lit_sun_wide 0.02d
	;and of the eye's own lamp, how far it reaches, how big it is, and its edge and the full of it, till one says
	;:beam_far, :beam_big or :beam_cone: a lantern's, that is a point
	+lit_beam_far 480d +lit_beam_cone (doubles 0.88d 0.975d)
	;how many pictures there are of space, lib/gpu/planet.inc and the stars
	+lit_space 4
	;the panels of a hull, the veins of polished stone, bricks and slabs, the grain of a road and that of
	;wood, ./bake_sheets.lisp, in the order the shader has them
	*lit_sheets* '("lib/gpu/data/hull_bump.cpm" "lib/nest/data/marble.cpm" "lib/nest/data/walls.cpm" "lib/nest/data/road.cpm" "lib/nest/data/wood.cpm")
	;how unlike two pixels are that have an edge between them, the pass whose edges are
	;smoothed and its picture, and how far round a pixel the first ray more goes, by turns
	+edge_least 0.06d +edge_pass "whole" +edge_picture "p whole" *lit_turns* '(0.15d 0.65d)
	;the pictures of one held still, by turns, each the one before and a ray more to every pixel. Its first
	;frame has them all, as many rays as a frame that is smoothed all over
	+still_passes ''("still0" "still1" "still2" "still3") +still_pictures ''("p still0" "p still1" "p still2" "p still3"))

(defun lit-render (canvas)
	; (lit-render canvas) -> render
	;what draws them, its mesh the one square
	(defq render (Render-tris canvas (first *lit_files*) (second *lit_files*) :flat))
	(. render :mesh +lit_mesh (sky-verts))
	render)

(defun lit-eye (eye forward right up lens w h &optional parallel)
	; (lit-eye eye forward right up lens w h [parallel]) -> ((name val) ...)
	;what a frame is told of the eye: where it is and its ways, and how high what it sees is at a distance of
	;1, or, if its rays are all side by side, as it is
	(list (list 'eye eye) (list 'forward forward) (list 'right right) (list 'up up)
		(list 'spread (doubles (view-spread lens w h) lens)) (list 'parallel (if parallel 1 0))))

(defclass Lit (render &optional materials) :nil
	; (Lit render [(name ...)]) -> lit
	(defq blanks (list))
	;a world in the air has nothing in the places of what space is drawn of: a blank
	;for each of space, and one for the frame when it is not to be read
	(times (inc +lit_space) (push blanks (vox-shared 1 1)))
	(def this :render render :blanks blanks :sheets (map (const shader-picture) *lit_sheets*) :frames 0 :still 0 :moving :t :glass +lit_glass :sun_wide +lit_sun_wide :beam_far +lit_beam_far :beam_big 0d :beam_cone +lit_beam_cone)
	(. this :materials materials)

	(defmethod :materials (names)
		; (. lit :materials (name ...)) -> lit
		;what the app's own stuffs are of from now on, +vox_mat_own_first and on
		(def this :colours (vox-colours *vox_stuffs* names))
		this)

	(defmethod :drawn (vals reads rays frame drawing had &optional space)
		; (. lit :drawn vals reads rays frame +vox_drawn had [pictures]) -> (draw ...)
		(bind '(w h) (. (get :render this) :size))
		(bind '(meets edge turns) (if (and (get :moving this) (= drawing +vox_drawn_frame)) (get :glass this) +lit_glass_all))
		(list (list +lit_mesh '()
			(cat vals (list (list 'meets_deep meets) (list 'meets_edge edge) (list 'turns_deep turns) (list 'edge_rays rays) (list 'edge_least +edge_least) (list 'edge_from (elem-get *lit_turns* (% (get :frames this) (length *lit_turns*))))
				(list 'pixel (doubles (recip (n2d w)) (recip (n2d h)))) (list 'drawing drawing) (list 'still_had had) (list 'sun_wide (get :sun_wide this))
				(list 'beam_far (get :beam_far this)) (list 'beam_big (get :beam_big this)) (list 'beam_cone (get :beam_cone this))))
			(cat (ifn space (slice (get :blanks this) 0 -2)) (list frame (get :colours this)) (get :sheets this) reads) *lit_files*)))

	(defmethod :draw (vals reads rays smooth &optional space)
		; (. lit :draw vals reads rays +smooth [pictures]) -> lit
		;a frame, so many rays to what is smoothed of it, of what a world's shapes and its things are in, reads
		(defq render (get :render this) blank (last (get :blanks this)) edges (and (= smooth +smooth_edges) (> rays 1) (. render :gpu?)))
		(bind '(w h) (. render :size))
		(if edges
			(. render :frame (. this :drawn vals reads (dec rays) +edge_picture +vox_drawn_frame 0 space)
				(list (list +edge_pass w h (get :cull render) (. this :drawn vals reads 0 blank +vox_drawn_frame 0 space))))
			(sub-frames-frame render (. this :drawn vals reads 0 blank +vox_drawn_frame 0 space) '() (if (= smooth +smooth_off) 1 rays) (get :frames this) +lit_mesh))
		(def this :frames (inc (get :frames this)) :still 0)
		this)

	(defmethod :draw_still (vals reads &optional anew space)
		; (. lit :draw_still vals reads [anew pictures]) -> num
		;a frame of what does not move. The first after one that did, or if it is another, anew, is smoothed all
		;over, and each after is that and a ray more to every pixel, the mean of them all, or of the last still_most of
		;./lit.shader, so what moves slowly, the sun, may go on with no start anew: how many it has now.
		;It is on the GPU alone
		(defq render (get :render this) had (if anew 0 (get :still this)) now (if (= had 0) (length +still_passes) (inc had))
			by_turn (# (elem-get %0 (% %1 (length %0)))))
		(bind '(w h) (. render :size))
		(. render :frame (. this :drawn vals reads 0 (by_turn +still_pictures (dec now)) +vox_drawn_shown 0 space)
			(map! (lambda ()
					(defq n (+ had (!)))
					(list (by_turn +still_passes n) w h (get :cull render)
						(. this :drawn vals reads 0 (if (= n 0) (last (get :blanks this)) (by_turn +still_pictures (dec n))) +vox_drawn_still n space)))
				(list) 0 (- now had)))
		(def this :frames (inc (get :frames this)) :still now)
		now)
	)

;module
(export-classes '(Lit))
(export-symbols '(*lit_files* *lit_sheets* *lit_turns* lit-render lit-eye))
(env-pop)
