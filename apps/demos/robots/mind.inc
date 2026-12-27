;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the mind of a robot, ./crew.inc's: what it senses, what its network makes
; of that, and what its motors are then to do.
;
; What it senses is a kernel, ./robot_sense.shader, and what it does with an
; act another, ./robot_drive.shader: a trot, and what the act adds to it. They
; are the ones it learns by, thousands of it at once on the GPU, ./school.inc,
; run here for the one robot as native code, so it is in a game just what it
; was in its school. With no network its act is nothing, and it trots. What is
; where in all of it is ./rows.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/model.inc")
(import "lib/nn/rl_rows.inc")
(import "./rows.inc")
(import "./brains.inc")
(import "./crew.inc")
(import "./course.inc")

;a mind: what it keeps, its act, what it senses, the pieces of its course, its
;+plan and which solids are by it, each a buffer of the kernels; its model, its
;net and room to work that in, :nil with none; how long since it last thought;
;which of the crew it is of, and what kind the mate is that it was last given; and
;the solids of its pieces, if those are not all its world has, (mind-route); and its
;world's (:state) with its nearest mate in it, till its next step, (squad-meet)
(enums +mind 0
	(enum keeps told obs pieces plan grounds model net work since kind mate solids state))

;how long an act is, seconds; and the widths of its network
(defq +robot_dt (const (/ +double_1 (n2d 30))) +robot_wide ''(256 192 128))

;module
(env-push)

;how near the time for it a
;thought is had; and the way each +way of the grid goes
(defq +robot_early (n2d 0.001)
	;which of a +robot each +leg_joint is
	+robot_moves `',(list +robot_ankles +robot_hips +robot_knees)
	+piece_ways ''((0 1) (1 0) (0 -1) (-1 0)))

(defun mind-kernel (name)
	; (mind-kernel name) -> (program native)
	(memoize name (progn
		(defq program (shader-load (cat "apps/demos/robots/" name ".shader")))
		(list program (shader-vp-kernel program))) 11))

(defun mind-run (name vals bufs &optional many)
	; (mind-run name vals bufs [many])
	;a kernel run for so many robots, the one if not said
	(bind '(program native) (mind-kernel name))
	(shader-vp-run program native (shader-vp-frame program native vals) 0 (ifn many 1) bufs))

(defun zeros (n)
	; (zeros n) -> floats
	(fill (cap n (floats)) n +float_0))

(defun keeps-new (far)
	; (keeps-new far) -> floats
	;what one keeps as it is put so far along: nothing, asked for all it can do
	(elem-set (elem-set (zeros +keep_size) +keep_far (n2f far)) +keep_pace +float_1))

(defun ints-of (vals)
	; (ints-of (num ...)) -> str
	;whole numbers as a kernel has them
	(apply (const cat) (map (# (char %0 +int_size)) vals)))
;module

(defun robot-model ()
	; (robot-model) -> model
	;the network of a robot: what it senses, to its act and what it is worth
	(nn-model (cat (list (list :input +sense_size)) (map (# (list :dense %0 :tanh)) +robot_wide) (list (list :dense (inc +act_size) :none) (list :loss :mse))) :floats))

(defun net-widen (model params)
	; (net-widen model params) -> :nil | params
	;what a net that senses less had learnt, as one of the model there is now: of
	;what is new, that comes last, it makes nothing yet, so it acts just as it did.
	;:nil if it is another in any other way
	(bind '(kind ins outs &ignore) (first (nn-layers model)))
	(defq less (- (nn-params model) (length params)) more (/ less outs) was (- ins more))
	(cond
		((= less 0) params)
		((or (< less 0) (/= (% less outs) 0) (<= was 0)) :nil)
		(:t (defq out (cap (nn-params model) (floats)) none (zeros more))
			(times outs (setq out (cat out (slice params (* (!) was) (* (inc (!)) was)) none)))
			(cat out (slice params (* outs was) -1)))))

(defun robot-net (kind)
	; (robot-net kind) -> :nil | (model params)
	;the best that one of the crew has learnt, if it has
	(when (defq had (if (defq stream (file-stream (brain-file kind))) (nn-load stream)))
		(defq model (robot-model))
		(if (defq params (net-widen model (second had))) (list model params) had)))

(defun pieces-rows (plan from solid &optional solids_of)
	; (pieces-rows plan from solid [solids_of]) -> (rows solids)
	;a course's pieces, a +tell each, a doubles, the first
	;of them the from'th of all and its solids the solid'th on, and those solids, as
	;(solids_of piece) has them, if they are made already
	(setd solids_of (# (course-solids (list %0))))
	(defq all (list) rows (doubles) last_at (dec (length plan)))
	(each (lambda (piece)
			(defq own (solids_of piece) next (elem-get plan (min last_at (inc (!)))) from_solid (+ solid (length all)))
			(setq rows (cat rows (piece-middle piece) (doubles-of (cat (elem-get +piece_ways (elem-get piece +piece_way)) (elem-get +piece_ways (elem-get next +piece_way))))
					(doubles (* +level_high (n2d (elem-get piece +piece_rise))) (piece-bend piece) (piece-head piece)) (doubles-of (list from_solid (length own) from (+ from last_at)))
					(cat (ifn (piece-pack piece) (const (doubles +double_0 +double_0 +double_0))) (if (piece-pack piece) (const (doubles +double_1)) (const (doubles +double_0))))))
			(setq all (cat all own))) plan)
	(list rows all))

(defun mind-make (kind &optional plan net)
	; (mind-make kind [plan net]) -> mind
	;the mind of one of the crew on a course, a list of pieces, or on none, to
	;stand and trot straight on; net a (model params), (robot-net)
	(list (keeps-new +double_0) (zeros (+ +act_size +rl_more_size)) (zeros +sense_size) (if plan (nums-convert (first (pieces-rows plan 0 0)) (floats))) (nums-convert (crew-plan kind) (floats)) (str-alloc (* +int_size +ground_row_size))
		(first net) (if net (nn-net (first net) (second net))) (if net (nn-scratch (first net))) +robot_dt kind :nil :nil :nil))

(defun mind-keep (mind which)
	; (mind-keep mind which) -> double
	;a +keep of it, how far along its course it is, how far off its way it looks
	(n2d (elem-get (first mind) which)))

(defun mind-hurt (mind hurt spots)
	; (mind-hurt mind hurt spots) -> mind
	;how hurt it is, 0 to 1, and where there is a charge pack now: of the piece it is
	;on and the two after that it is told which are there
	(defq keeps (first mind) pieces (elem-get mind +mind_pieces))
	(elem-set keeps +keep_hurt (n2f hurt))
	(when pieces
		(defq here (n2i (/ (n2d (elem-get keeps +keep_far)) +piece_long)) many (/ (length pieces) +tell_size))
		(each! (lambda ()
				(defq row (* (!) +tell_size) x (n2d (elem-get pieces (+ row +tell_pack))) y (elem-get pieces (+ row +tell_pack 1)) z (n2d (elem-get pieces (+ row +tell_pack 2))))
				;over the floor, all of them, so none is at 0 0 0
				(if (/= y +float_0)
					(elem-set pieces (+ row +tell_there) (if (some (# (< (+ (abs (- (first %0) x)) (abs (- (third %0) z))) +double_1/10)) spots) +float_1 +float_0))))
			'() here (min many (+ here 3))))
	mind)

(defun mind-over? (mind far)
	; (mind-over? mind far) -> :t | :nil
	;has the piece so far along its course a bridge it is too tall to go under, as
	;./robot_sense.shader has it
	(when (defq pieces (elem-get mind +mind_pieces))
		(< (elem-get pieces (+ (* +tell_size (n2i (/ far +piece_long))) +tell_head)) (+ (elem-get (elem-get mind +mind_plan) +plan_tall) (const (n2f +head_room))))))

(defun mind-put (mind far &optional lane)
	; (mind-put mind far [lane]) -> mind
	;put somewhere else so far along its course, in a lane so far to its left, the
	;middle one if not said: all it kept forgotten
	(elem-set mind +mind_keeps (elem-set (keeps-new far) +keep_lane (n2f (ifn lane +double_0))))
	(elem-set mind +mind_told (zeros (+ +act_size +rl_more_size)))
	(elem-set mind +mind_mate :nil)
	(elem-set mind +mind_state :nil)
	(elem-set mind +mind_since +robot_dt))

(defun mind-route (mind rows solids far)
	; (mind-route mind rows solids far) -> mind
	;another way to go, so far along it, (pieces-rows)'s rows and solids as the
	;kernels have them, and nothing else of it changed: it goes on as it was
	(elem-set mind +mind_pieces rows)
	(elem-set mind +mind_solids solids)
	(elem-set (first mind) +keep_far (n2f far))
	mind)

(defun mind-ask (mind pace &optional face)
	; (mind-ask mind pace [face]) -> mind
	;asked to go on along its course, 1 as fast as it can, less that much of
	;its trot's, 0 to hold where it is and face a way, radians, below 0 to back
	(elem-set (first mind) +keep_pace (n2f pace))
	(if face (elem-set (first mind) +keep_face (n2f face)))
	mind)

(defun squad-meet (minds worlds &optional own_ways)
	; (squad-meet minds worlds [own_ways])
	;the robots of a squad, all on the one course, each alone in a world of its
	;own but for the parts of (robot-mate): its nearest mate is in those, as
	;it is now, in the state it goes on from, and where its mates are is told to its mind. With own_ways each is on a way
	;of its own, (mind-route)
	(defq many (length minds) states (list) middles (list) keeps (list) pieces (elem-get (first minds) +mind_pieces))
	(when pieces
		(each (lambda (world mind)
				(bind '(state middle) (. world :state))
				(push states state)
				(push middles middle)
				(push keeps (first mind))) worlds minds)
		(setq states (apply (const cat) states) keeps (apply (const cat) keeps))
		;each is a kind by itself here, and its world has the one design, that
		;of its mate as it is, (mate-as)
		(mind-run "robot_squad" (list (list 'squad many) (list 'kinds_many 0) (list 'own_ways (if own_ways 1 0))) (list states (apply (const cat) middles) pieces keeps (ints-of (map! (const !) '() 0 many))
			(ints-of (map (const (lambda (&ignore) 0)) minds)) (str-alloc (* many +int_size +ground_row_size)) (apply (const cat) (map (# (elem-get %0 +mind_plan)) minds))) many)
		(each (lambda (world mind middle state keep)
				(elem-set mind +mind_keeps keep)
				(when (>= (defq mate (n2i (elem-get keep +keep_mate))) 0)
					(defq kind (elem-get (elem-get minds mate) +mind_kind))
					(when (nql kind (elem-get mind +mind_mate))
						(mate-as world kind)
						(elem-set mind +mind_mate kind)))
				(elem-set mind +mind_state (list state middle)))
			worlds minds middles (partition states (* +thing_part_size +state_row_size)) (partition keeps +keep_size))))

(defun mind-on (mind world robot dt go firm &optional state_of)
	; (mind-on mind world robot dt go firm [state_of]) -> mind
	;on by dt seconds: thirty times a second it looks, and thinks, then its
	;motors are told what to do: go 1 to go along its course, 0 to stand, between
	;them as much of its trot and its act, and its net is not asked while it
	;stands; firm, 0 to 1, how much of what they can they are to do, :nil to be
	;told nothing; state_of its world's (:state), if that is had already
	(enum-bind +mind mind keeps told obs pieces plan grounds model net work since kind mate solids state)
	(when (and pieces (>= (+ since +robot_early) +robot_dt))
		(setq since +double_0)
		(bind '(state middles) (or state_of (. world :state)))
		(mind-run "robot_sense" (list (list 'how +how_look)) (list state middles (str-alloc (* +int_size +near_row_keys)) grounds (or solids (get :solids world)) pieces plan keeps told obs (zeros +rl_earned_size)))
		(when (and net (> go +double_0))
			(defq outs (nn-forward model net obs work))
			(times +act_size
				(defq act (n2f (max (const (n2d (neg +act_most))) (min (const (n2d +act_most)) (tanh (n2d (elem-get outs (!))))))))
				(elem-set told (!) act)
				(elem-set keeps (+ +keep_acts (!)) act))))
	(elem-set mind +mind_since (+ since dt))
	(when firm
		(defq aims (zeros (* +robot_joint_size +aim_row_size)) joints (map (# (elem-get robot %0)) +robot_moves))
		(mind-run "robot_drive" (list (list 'dt dt) (list 'go go)) (list told keeps aims plan))
		;the joints of each leg are in the order of a +leg_joint
		(each (lambda (aim)
				(bind '(a b twist most stiff damp) aim)
				(defq kind (% (!) +leg_joint_size))
				(defq joint (elem-get (elem-get joints kind) (/ (!) +leg_joint_size)))
				(if (= stiff +double_0) (. world :roll joint a (* most firm))
					(. world :drive joint (if (= kind +leg_joint_ankle) (doubles a b twist) a) (* most firm) stiff damp)))
			(partition (slice (nums-convert aims (doubles)) 0 (* (crew-legs (elem-get mind +mind_kind)) +leg_joint_size +aim_row_size)) +aim_row_size)))
	mind)

(defun mind-state (mind world)
	; (mind-state mind world) -> (state middles)
	;what a robot goes on from in its next step, had the once: with its mate in it if it
	;has met one, (squad-meet)
	(defq state_of (or (elem-get mind +mind_state) (. world :state)))
	(elem-set mind +mind_state :nil)
	state_of)

(defun robot-on (mind world robot dt go firm &optional state_of)
	; (robot-on mind world robot dt go firm [state_of]) -> state_of
	;all of a robot's own work in a step, its mind and then its body, (mind-on), limp
	;with a firm of :nil, from its world's (:state), if that is not said, to what it is
	;after it, for (:took). It needs nothing of any other robot, so it may be done on
	;another node, ./bodies.inc
	(unless firm (robot-limp world robot))
	(setq state_of (or state_of (mind-state mind world)))
	(mind-on mind world robot dt go firm state_of)
	(. world :run state_of dt))

;module
(export-symbols '(robot-on mind-state robot-model net-widen robot-net pieces-rows mind-make mind-keep mind-hurt mind-over? mind-put mind-route mind-ask squad-meet mind-on))
(env-pop)
