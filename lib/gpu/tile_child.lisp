;the child of lib/gpu/tile.inc, it shades tiles of a shader as native code

(import "gui/pixmap/lisp.inc")
(import "./vp.inc")
(import "./tile.inc")

;the shader last asked for, as native code, the VP back end. It is
;assembled by the first child on this machine to ask for it
(defq shader_file "" program :nil native :nil)

;the pixels of the app's canvas, if they are in shared memory that this
;node can reach, (pixmap-attach)
(defq held (list))

(defun rect (key mbox x y x1 y1 height width file_length canvas_key tail)
	;shade the tile, the canvas has y down, so the height is given. It is
	;shaded straight into the app's pixels if they can be reached, and only
	;the word that it is done goes back. If not the pixels go back.
	;tail is the path of the shader file, then the inputs block
	(defq file (slice tail 0 file_length))
	(unless (eql file shader_file)
		(setq shader_file file program (shader-load file) native (shader-vp program)))
	(defq frame (shader-vp-frame program native (shader-unpack program (slice tail file_length -1)))
		pixmap (pixmap-attach held width height canvas_key)
		;a row at a time, the node's other tasks let in between: a child is
		;kept off the node the GUI is on, but a machine may have the one
		data (if (and pixmap (shader-vp-draw-rows native frame pixmap x y x1 y1 height)) ""
			(shader-vp-argb native frame x y x1 y1 height)))
	(mail-send mbox (cat (setf-> (str-alloc +tile_reply_size)
				(+job_reply_key key)
				(+tile_reply_x x) (+tile_reply_y y)
				(+tile_reply_x1 x1) (+tile_reply_y1 y1)) data)))

(defun main ()
	(job-child (const (* 5 +second)) (lambda (msg mbox)
			(apply rect (push (getf-> msg +job_key +job_reply
						+tile_x +tile_y +tile_x1 +tile_y1 +tile_height +tile_width
						+tile_file_length +tile_shared)
					(slice msg +tile_file -1))))))
