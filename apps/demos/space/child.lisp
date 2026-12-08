(import "lib/math/scene.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/morph.inc")
(import "./rock.inc")
(import "apps/demos/flight/craft.inc")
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
;tumbles about it, its shape that level's at every level. A rock's is
;kept, lib/files/cache.inc, by its seed, its level and the files whose
;code makes it, so it is made the once

;the files whose code makes a rock
(defq +rock_sources ''("apps/demos/space/child.lisp" "apps/demos/space/rock.inc" "lib/mesh/rock.inc"
	"lib/mesh/surface.inc" "lib/mesh/mesh.inc" "lib/mesh/morph.inc" "lib/mesh/lisp.vp"
	"lib/physics/bake.inc" "lib/math/scene.inc"))

(defun rock-corners (seed level)
	; (rock-corners seed level) -> floats
	(push (floats) (mesh-corners-smooth (rock-mesh seed level))))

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
	(bind '(mid &ignore) (bound-bake (defq middle (rock-corners seed 1)) 7))
	(defq baked (bake-mesh middle 7 :t)
		own (if (= level 1) middle (rock-moved (rock-corners seed level) mid))
		coarse (cond
			((= level 0) middle)
			((< level (dec +rock_levels)) (rock-moved (rock-corners seed (inc level)) mid))))
	(cat baked (shader-verts-str (mesh-morph own coarse))))

(defun part-made (mesh morphs)
	; (part-made mesh morphs) -> str
	;the buoy, the missile, as a rock is, at its one level; or a part of
	;the visitor, as Flight's shaders want it: its shape baked, then its mesh
	(defq verts (push (floats) (mesh-corners-smooth mesh)))
	(cat (bake-mesh verts 7) (shader-verts-str (if morphs (mesh-morph verts :nil) verts))))

(defun make-rock (key mbox which level command)
	;a rock of the seed the command is, or the buoy or the missile if it
	;says so, or a part of the visitor's, the form that makes it
	(mail-send mbox (cat (setf-> (str-alloc +rock_reply_size)
			(+job_reply_key key)
			(+rock_reply_num which)
			(+rock_reply_level level))
		(cond
			((eql command "buoy") (part-made (buoy-mesh) :t))
			((eql command "missile") (part-made (missile-mesh) :t))
			((starts-with "(" command) (part-made (exec (first (read (string-stream command)))) :nil))
			((cache-made "space" (cat "rock " command " " (str level)) +rock_sources
				(lambda () (rock-level (str-as-num command) level))))))))

(defun main ()
	(job-child 1000000 (lambda (msg mbox)
			(make-rock (getf msg +job_key) (getf msg +job_reply) (getf msg +rock_num) (getf msg +rock_level)
				(slice msg +rock_command -1)))))
