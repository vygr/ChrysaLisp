;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A world of shapes put where a GPU reads it, in the shared memory of this
; machine: the shapes, that do not change, and the runs of what stands about, that
; do. There are two of those, written by turns, so that the one a frame still being
; drawn reads is not the one that is written.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")

;module
(env-push)

(defclass Nest-sender (shapes stays room &optional gen) :nil
	; (Nest-sender floats floats num [gen]) -> sender
	;the shapes of a (Scenery), what stands still of it, which is first in both, and room for so many numbers more.
	;One in place of another, of another world, begins past the (:gen) of that, so none takes the one for the other
	(defq gen (ifn gen 1) room (+ (length stays) room) bufs (map (# (buf (* %0 +int_size))) (list (length shapes) room room)))
	(unless (every (const identity) bufs) (throw "No shared memory for a world !" room))
	(each (# (buf-set %0 0 (* (length %1) +int_size) %1)) bufs (list shapes stays stays))
	(def this :shapes (first bufs) :sent (rest bufs) :shapes_gen gen :gen gen)

	(defmethod :gen ()
		; (. sender :gen) -> num
		(get :gen this))

	(defmethod :turn ()
		; (. sender :turn) -> sender
		;the other of the two is what is written from now, and what the next frame reads
		(def this :gen (inc (get :gen this)))
		this)

	(defmethod :put (at run)
		; (. sender :put at floats) -> sender
		;written so many numbers from its start
		(buf-set (elem-get (get :sent this) (logand (get :gen this) 1)) (* at +int_size) (* (length run) +int_size) run)
		this)

	(defmethod :reads ()
		; (. sender :reads) -> ((buf gen) ...)
		;what a frame reads: the shapes and the runs, each with a number that is another as what is in it is
		(list (list (get :shapes this) (get :shapes_gen this)) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this)))))

;module
(export-classes '(Nest-sender))
(env-pop)
