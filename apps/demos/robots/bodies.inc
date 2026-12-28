;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Bodies, the bodies and the minds of a squad's robots worked out on other nodes,
; by ./body.lisp, a (Keepers) of them. What a robot does in a step, (robot-on), needs
; nothing of the others but the parts of its nearest mate, that are put in its own
; world before it, (squad-meet), so each is worked out by itself, and it is most of
; all there is to do.
;
; Each child has the same robots each time, so many each, and is sent one message a
; step for all of them. What does not change, how a robot is made, its course, what
; it stands on, is sent once, and kept there, (blobs-pack). The squad has the truth of
; all of it: what comes back is all there is to know of a robot, to the bit as it
; would have been here, and the robots of a child that does not answer are done here.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/vp.inc")
(import "lib/task/keepers.inc")
(import "./mind.inc")

;what is asked: which squad it is of, how long a step, how many robots, and then what
;they stand on and each robot, packed
(structure +bodies_ask 0
	(long squad)
	(uint many)
	(offset rest))
;a robot of it: which it is, and how many steps it has had, then a +body_kept and a
;+body_now, packed
(structure +body_ask 0
	(uint index)
	(long beat)
	(offset rest))
;what is kept of a robot by who does it, sent if it is another than it was, the first
;a +body_who; and what is sent each time, and all but the last of that comes back
(structure +body_who 0
	(int kind)
	(long brain))
(enums +body_kept 0
	(enum who design plan pieces solids))
(enums +body_now 0
	(enum state middles keeps told since order))
;what a child has of a squad: which that is, what they stand on, as it was sent and as
;floats, and its robots by which they are
(enums +squad_kept 0
	(enum squad sent ground bodies))

;module
(env-push)

;how long a child may take over a step, us, and over the first of a squad
(defq +body_patience 100000 +body_patience_first (* 3 +second))

(defun nones (n)
	; (nones n) -> (:nil ...)
	(map! (const (lambda () :nil)) '() 0 n))

(defun floats-in (blob)
	; (floats-in str) -> floats
	(push (floats) blob))
;module

(defclass Bodies (keepers) :nil
	; (Bodies keepers) -> bodies
	;one for each squad, on the children there are
	(def this :keepers keepers :squad (pii-time) :sent (Fmap) :whos (Fmap) :ground :nil :shares (list) :patience +body_patience)

	(defmethod :who (kind)
		; (. bodies :who kind) -> str
		;one of the crew, and of when its brain is: another may be put in its place
		;while there are children that have the one before
		(raise :whos)
		(or (. whos :find kind)
			(progn (. whos :insert kind (defq who (setf-> (str-alloc +body_who_size) (+body_who_kind kind) (+body_who_brain (age (brain-file kind)))))) who)))

	(defmethod :one (runner index had)
		; (. bodies :one runner index had) -> str
		;all a child is to know of a robot for a step
		(defq world (get :world runner) mind (get :mind runner))
		(bind '(state middles) (mind-state mind world))
		(bind '(go firm &ignore) (get :order runner))
		(cat (setf-> (str-alloc +body_ask_size) (+body_ask_index index) (+body_ask_beat (get :beat runner)))
			(blobs-pack (list (. this :who (get :kind runner)) (. world :design) (elem-get mind +mind_plan)
				;which packs are there is written in this in its place
				(cat (elem-get mind +mind_pieces)) (ifn (elem-get mind +mind_solids) "")) had (const shader-verts-str))
			(blobs-pack (list (shader-verts-str state) (shader-verts-str middles) (shader-verts-str (elem-get mind +mind_keeps)) (shader-verts-str (elem-get mind +mind_told))
				(doubles-str (doubles (elem-get mind +mind_since))) (doubles-str (doubles go (ifn firm +double_-1)))))))

	(defmethod :told (runner body at)
		; (. bodies :told runner body at) -> at
		;a robot as a child has worked it out
		(defq world (get :world runner) mind (get :mind runner) now (nones +body_now_order) at (blobs-unpack body at now))
		(bind '(state middles keeps told since) now)
		(. world :took (list (floats-in state) (floats-in middles)))
		(elem-set mind +mind_keeps (floats-in keeps))
		(elem-set mind +mind_told (floats-in told))
		(elem-set mind +mind_since (first (push (doubles) since)))
		at)

	(defmethod :ask (runners dt)
		; (. bodies :ask runners dt) -> bodies
		;the bodies of all those of some runners that have an :order are to go on by dt:
		;the children are at it till (:take), and no runner is to be changed before that
		(raise :keepers :sent :squad :ground)
		(defq keys (. keepers :up) many (min (length keys) (length runners)))
		(cond
			((= many 0) (each (# (task-slice) (. %0 :body dt)) runners)
				(def this :shares (list)))
			(:t (unless ground (def this :ground (setq ground (shader-verts-str (get :solids (get :world (first runners)))))))
				(defq keys (slice keys 0 many) shares (map (lambda (&ignore) (list)) keys) patience +body_patience)
				;the same ones to each child each time, those with nothing to do left out
				(each (# (if (get :order %0) (push (elem-get shares (% (!) many)) (!)))) runners)
				(defq asks (map (lambda (key share)
					(defq kept (. sent :find key))
					(unless kept
						(. sent :insert key (setq kept (list (list :nil) (map (lambda (&ignore) (nones +body_kept_size)) runners))))
						(setq patience +body_patience_first))
					(cat (setf-> (str-alloc +bodies_ask_size) (+bodies_ask_squad squad) (+bodies_ask_many (length share)))
						(doubles-str (doubles dt)) (blobs-pack (list ground) (first kept))
						(apply (const cat) (cat (list "") (map (# (defq runner (elem-get runners %0)) (. runner :rests key) (. this :one runner %0 (elem-get (second kept) %0))) share))))) keys shares))
				(def this :shares shares :patience patience)
				(. keepers :ask keys asks)))
		this)

	(defmethod :take (runners dt)
		; (. bodies :take runners dt) -> bodies
		;what the children have made of them, those of (:ask)
		(raise :keepers :sent :shares :patience)
		(when (nempty? shares)
			(each (lambda (key share body)
					(cond
						(body (defq at 0)
							(each (# (setq at (. this :told (elem-get runners %0) body at))) share))
						(:t ;not in time: done here, and all it is to keep is sent again
							(. sent :erase key)
							(each (# (. (elem-get runners %0) :body dt)) share)))) (get :asked keepers) shares (. keepers :take patience))
			(def this :shares (list)))
		this)
)

;a robot as a child has it: its world, its ids in that, its mind, how many steps it has
;had, and what was sent of it, a +body_kept
(enums +body 0
	(enum world robot mind beat kept))

(defun body-made (who ground)
	; (body-made who ground) -> body
	;one of the crew, a +body_who, that has its parts, its joints and its net, and how it is made is
	;still to be said
	(defq kind (getf who +body_who_kind) world (Jointed) robot (robot-make world kind (const (doubles +double_0 +double_0 +double_0)) (quat-unity)))
	(robot-mate world)
	(def world :solids ground)
	(list world robot (mind-make kind :nil (memoize (cat "net_" who) (robot-net kind) 11)) -1 (nones +body_kept_size)))

(defun body-on (body index beat had now dt)
	; (body-on body index beat had now dt) -> str
	;a robot on by a step as it was asked, had what is kept of it now, and now a +body_now
	(bind '(world robot mind last_beat kept) body)
	(defq new? (# (nql (elem-get kept %0) (elem-get had %0))))
	(when (new? +body_kept_design)
		(def world :design (floats-in (elem-get had +body_kept_design)))
		(setq last_beat -1))
	(if (/= beat (inc last_beat)) (. world :forget))
	(if (new? +body_kept_plan) (elem-set mind +mind_plan (floats-in (elem-get had +body_kept_plan))))
	(if (new? +body_kept_pieces) (elem-set mind +mind_pieces (floats-in (elem-get had +body_kept_pieces))))
	(if (new? +body_kept_solids) (elem-set mind +mind_solids (if (nempty? (defq solids (elem-get had +body_kept_solids))) (floats-in solids))))
	(elem-set body +body_beat beat)
	(elem-set body +body_kept (cat had))
	(bind '(state middles keeps told since order) now)
	(bind '(go firm) (push (doubles) order))
	(elem-set mind +mind_keeps (floats-in keeps))
	(elem-set mind +mind_told (floats-in told))
	(elem-set mind +mind_since (first (push (doubles) since)))
	(bind '(state middles) (robot-on mind world robot dt go (if (>= firm +double_0) firm) (list state middles)))
	(blobs-pack (list state middles (shader-verts-str (elem-get mind +mind_keeps)) (shader-verts-str (elem-get mind +mind_told)) (doubles-str (doubles (elem-get mind +mind_since))))))

(defun squad-kept ()
	; (squad-kept) -> kept
	;what a child has as it begins, a +squad_kept: of no squad yet
	(list 0 (list :nil) :nil (Fmap)))

(defun bodies-on (kept ask)
	; (bodies-on kept ask) -> str
	;all a child is asked for a step, kept what it has, a +squad_kept
	(defq squad (getf ask +bodies_ask_squad) at (+ +bodies_ask_size +long_size) dt (first (push (doubles) (slice ask +bodies_ask_size at))))
	(when (/= squad (elem-get kept +squad_kept_squad))
		(elem-set kept +squad_kept_squad squad)
		(elem-set kept +squad_kept_sent (list :nil))
		(elem-set kept +squad_kept_bodies (Fmap)))
	(defq sent (elem-get kept +squad_kept_sent) was (first sent) at (blobs-unpack ask at sent))
	(if (nql was (first sent)) (elem-set kept +squad_kept_ground (floats-in (first sent))))
	(enum-bind +squad_kept kept ground bodies)
	(defq out (list ""))
	(times (getf ask +bodies_ask_many)
		(defq head (slice ask at (+ at +body_ask_size)) index (getf head +body_ask_index) body (. bodies :find index)
			had (if body (cat (elem-get body +body_kept)) (nones +body_kept_size)) now (nones +body_now_size))
		(setq at (blobs-unpack ask (blobs-unpack ask (+ at +body_ask_size) had) now))
		(defq who (elem-get had +body_kept_who))
		(when (or (not body) (nql who (elem-get (elem-get body +body_kept) +body_kept_who)))
			(. bodies :insert index (setq body (body-made who ground))))
		(push out (body-on body index (getf head +body_ask_beat) had now dt)))
	(apply (const cat) out))

;module
(export-symbols '(squad-kept bodies-on))
(export-classes '(Bodies))
(env-pop)
