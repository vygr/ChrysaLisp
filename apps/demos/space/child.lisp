(import "lib/math/scene.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/morph.inc")
(import "./rock.inc")
(import "././flight/craft.inc")
(import "lib/physics/bake.inc")
(import "lib/files/cache.inc")

;a child of Space's farm: it makes a rock of its seed at a level of
;detail, or the marker buoy, or a part of one of Flight's craft, the
;visitor's, the form that makes it, as Flight's children do, a mesh, and
;sends it back as the shaders want it, a vertex where it is and its
;normal, smooth, rock.inc; a rock's, the buoy's and the missile's then
;its place and normal on the level coarser, lib/mesh/morph.inc, their
;own at the coarsest. And before it its shape in the world, baked here
;of it, lib/physics/bake.inc: each level of a rock put about the middle
;of the bound of its middle level, so they are the one rock and it
;tumbles about it, its shape that level's at every level. Each is kept,
;lib/files/cache.inc, a rock by its seed and its level, the buoy, the
;missile and a part by what they are, and the files whose code makes
;them, this file and all it imports, and a part's field, (part-sources),
;so each is made the once,
;Space keeping +cache_kept bytes of them, a version of its code's rocks
;26 MB
(defq +cache_kept (* 256 1024 1024))

(defun rock-moved (verts mid)
	; (rock-moved verts mid) -> verts
	;a mesh's corners, seven floats each, moved so mid is their middle
	(bind '(mx my mz) (map (const n2f) mid))
	(each! (lambda ()
			(defq at (* (!) 7))
			(elem-set verts at (- (elem-get verts at) mx))
			(elem-set verts (inc at) (- (elem-get verts (inc at)) my))
			(elem-set verts (+ at 2) (- (elem-get verts (+ at 2)) mz)))
		'() 0 (/ (length verts) 7))
	verts)

(defun rock-level (seed level)
	; (rock-level seed level) -> str
	;a rock at a level of detail, morphing to the level coarser, its shape
	;baked and then its mesh
	(bind '(mid &ignore) (defq shape (bound-bake (defq middle (rock-seeded seed 1)) 7)))
	(defq baked (bake-mesh middle 7 :t shape)
		own (if (= level 1) middle (rock-moved (rock-seeded seed level) mid))
		coarse (cond
			((= level 0) middle)
			((< level (dec +rock_levels)) (rock-moved (rock-seeded seed (inc level)) mid))))
	(cat baked (shader-verts-str (mesh-morph own coarse))))

(defun part-made (verts morphs)
	; (part-made verts morphs) -> str
	;the buoy, the missile, as a rock is, at its one level; or a part of
	;the visitor, as Flight's shaders want it: its shape baked, then its
	;corners
	(cat (bake-mesh verts 7) (shader-verts-str (if morphs (mesh-morph verts :nil) verts))))

(defun make-rock (key mbox which level command)
	;a rock of the seed the command is, or the buoy or the missile if it
	;says so, or a part of the visitor's, the form that makes it
	(mail-send mbox (cat (setf-> (str-alloc +rock_reply_size)
			(+job_reply_key key)
			(+rock_reply_num which)
			(+rock_reply_level level))
		(cond
			((eql command "buoy") (cache-made "space" "buoy" (cache-imports "apps/demos/space/child.lisp")
				(# (part-made (buoy-mesh) :t)) +cache_kept))
			((eql command "missile") (cache-made "space" "missile" (cache-imports "apps/demos/space/child.lisp")
				(# (part-made (missile-mesh) :t)) +cache_kept))
			((starts-with "(" command) (cache-made "space" (cat "part " command) (part-sources "apps/demos/space/child.lisp" command)
				(# (part-made (exec (first (read (string-stream command)))) :nil)) +cache_kept))
			((cache-made "space" (cat "rock " command " " (str level)) (cache-imports "apps/demos/space/child.lisp")
				(lambda () (rock-level (str-to-num command) level))
				+cache_kept))))))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-rock (getf msg +job_key) (getf msg +job_reply) (getf msg +rock_num) (getf msg +rock_level)
				(slice msg +rock_command -1)))))
