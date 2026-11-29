(import "lib/math/scene.inc")
(import "lib/math/mesh.inc")
(import "./rock.inc")
(import "apps/demos/flight/craft.inc")
(import "lib/physics/bake.inc")

;a child of Space's farm: it makes a rock of its seed, or the marker
;buoy, or a part of one of Flight's craft, the visitor's, the form that
;makes it, as Flight's children do, a mesh, and sends it back as the
;shaders want it, a vertex where it is and its normal, smooth, rock.inc;
;and before it its shape in the world, baked here of it,
;lib/physics/bake.inc, a rock's mesh put about the middle of its bound, so
;it tumbles about it

(defun make-rock (key mbox which command)
	;a rock of the seed the command is, or the buoy if it says so
	(defq rock (not (or (eql command "buoy") (eql command "missile") (starts-with "(" command)))
		verts (push (floats) (mesh-corners-smooth (cond ((eql command "buoy") (buoy-mesh)) ((eql command "missile") (missile-mesh))
			((not rock) (exec (first (read (string-stream command)))))
			((rock-mesh (str-as-num command))))))
		baked (bake-mesh verts 7 rock)
		reply (setf-> (str-alloc +rock_reply_size)
			(+job_reply_key key)
			(+rock_reply_num which)))
	(mail-send mbox (cat reply baked (shader-verts-str verts))))

(defun main ()
	(job-child 1000000 (lambda (msg mbox)
			(make-rock (getf msg +job_key) (getf msg +job_reply) (getf msg +rock_num)
				(slice msg +rock_command -1)))))
