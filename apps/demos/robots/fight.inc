;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The fight: robots, of one side or of two, and the drones, each side's guns on
; the others, the shots between them and what those do. What has come of it since it was last asked is
; kept, a +deed each, for who shows it and who hears it: this knows nothing of
; how either is done, so a gunner can be trained in it with no view at all.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./runner.inc")
(import "./drone.inc")
(import "./packs.inc")

;what may come of it: a gun fires, a shot meets something, and a drone or one of
;the squad is shot down, or comes down on the ground off the course, a drone comes to lie on the ground, either blows up, and
;one of the squad is mended, or has a charge pack
(enums +deed 0
	(enum fires strikes downed lies blows mends charges))
;each: what it is, where, the way of the shot, whose, a +side, and of which
;+weapon, or which +flier, or Runner
(enums +did 0
	(enum deed at way side of))

;module
(env-push)

;how hard one brought down by no shot is hit, newton seconds
(defq +drop_push (doubles +double_0 (n2d -8) +double_0))
;module

(defclass Fight (squad drones &optional packs colours judges) :nil
	; (Fight squad drones [packs colours judges]) -> fight
	;a squad's (:runners), each of its own :side, and some drones. What each side is
	;against is a list of the others' robots, by their numbers, and then all the
	;drones, unless those are its own. packs are the charge packs there are for them,
	;and colours those of each side's shots, (Shots). judges are of each +side who says
	;whom its robots shoot at, a (Threats) of ./threat.inc, or :nil: the nearest
	(def this :squad squad :drones drones :judges (ifn judges (list)) :packs packs :shots (Shots colours) :deeds (list) :hits :nil
		:foes (map! (lambda () (defq side (!)) (filter (const identity) (map (# (if (/= (get :side %0) side) (!))) (get :runners squad)))) '() 0 +side_size))

	(defmethod :deeds ()
		; (. fight :deeds) -> ((deed at way side of) ...)
		;what has come of it since this was last asked
		(defq deeds (get :deeds this))
		(def this :deeds (list))
		deeds)

	(defmethod :hits ()
		; (. fight :hits) -> ((by of harm ends) ...)
		;the shots that struck since this was last asked, none before the first time:
		;the numbers of the robot that fired it and of the one it struck, :nil a drone,
		;how hard, and was that the end of it
		(defq hits (get :hits this))
		(def this :hits (list))
		(ifn hits (list)))

	(defmethod :fresh ()
		; (. fight :fresh) -> fight
		;as for a new race or match: no shot in the air, and every charge pack there
		(raise :shots :packs)
		(. shots :clear)
		(if packs (. packs :fresh))
		this)

	(defmethod :hit (which at push &optional harm)
		; (. fight :hit which at push [harm]) -> :t | :nil
		;a drone hit at a place, (. drones :hit), and is that the end of it
		(raise :drones :deeds)
		(defq falls (. drones :hit which push harm))
		(if falls (push deeds (list +deed_downed at (vec-norm push) (get :side drones) (elem-get (get :fliers drones) which))))
		falls)

	(defmethod :mend (which)
		; (. fight :mend which) -> :t | :nil
		;one of the squad made whole, (. runner :mend), and was it hurt
		(raise :squad :deeds)
		(defq runner (elem-get (get :runners squad) which) mended (. runner :mend))
		(if mended (push deeds (list +deed_mends (. runner :place) (const (doubles +double_0 +double_1 +double_0)) (get :side runner) runner)))
		mended)

	(defmethod :many (many far)
		; (. fight :many many far) -> fight
		;how many drones there are to be, (. drones :many): one too many is shot
		;down, and that is seen as any is
		(raise :drones)
		(each (# (. this :hit %0 (first (elem-get (get :fliers drones) %0)) +drop_push)) (. drones :many many far))
		this)

	(defmethod :step (dt &optional favoured)
		; (. fight :step dt [favoured]) -> fight
		;the guns of both sides on by dt, and the shots in the air, after the squad
		;and the drones have been, one of the squad favoured a little by the drones
		(raise :squad :drones :shots :deeds :foes :packs :judges)
		(each (# (if %0 (. %0 :step dt (!) foes))) judges)
		(defq runners (get :runners squad) world (get :world drones) at_all (map (# (. %0 :target)) runners) at_drones (. drones :targets) side (get :side drones)
			worths-of (lambda (side which) (if (< side (length judges)) (if (defq judge (elem-get judges side)) (. judge :worths which))))
			;what each +side shoots at
			marks (map (# (cat (map (# (elem-get at_all %0)) %0) (if (= (!) side) '() at_drones))) foes)
			fires (lambda (side weapon fired &optional by)
				(each (lambda ((at way mark))
						(. shots :fire at way side weapon mark by)
						(if by (. (elem-get runners by) :count +tally_shots))
						(push deeds (list +deed_fires at way side weapon))) fired)))
		(each (lambda (runner) (defq by (!)) (each (lambda ((weapon fired)) (fires (get :side runner) weapon fired by)) (. runner :shoot dt (elem-get marks (get :side runner)) world (worths-of (get :side runner) by)))) runners)
		(fires side (first +drone_arm) (. drones :shoot dt at_all favoured))
		(each (lambda ((side weapon at way which by))
				(defq harm (gun-harm weapon) knock (elem-get (elem-get +weapons weapon) +gun_knock))
				(push deeds (list +deed_strikes at way side weapon))
				(defq push_by (nums-scale way knock))
				(when which
					;one of the robots it is against, or else a drone, after those
					(defq against (elem-get foes side) many (length against) of (if (< which many) (elem-get against which)) runner (if of (elem-get runners of))
						ends (if runner (. runner :hit at push_by harm) (. this :hit (- which many) at push_by harm)))
					(if runner (. runner :count +tally_struck))
					(if (get :hits this) (push (get :hits this) (list by of harm ends)))
					(when by
						(. (elem-get runners by) :count +tally_landed)
						(if ends (. (elem-get runners by) :count +tally_downs)))
					(and runner ends (push deeds (list +deed_downed at way (get :side runner) runner)))))
			(. shots :step dt marks world))
		(each (lambda (runner)
				(if (defq at (get :blown runner)) (push deeds (list +deed_blows at (const (doubles +double_0 +double_1 +double_0)) (get :side runner) runner)))
				(if (get :blown runner) (. runner :count +tally_wrecks))
				(if (defq at (get :crashed runner)) (push deeds (list +deed_downed at (const (doubles +double_0 +double_-1 +double_0)) (get :side runner) runner)))) runners)
		(each (lambda ((fate flier))
				(push deeds (list (if (= fate +fate_lies) +deed_lies +deed_blows) (first flier) (second flier) side flier)))
			(get :fates drones))
		(if packs (each (# (push deeds (list +deed_charges (. %0 :place) (const (doubles +double_0 +double_1 +double_0)) (get :side %0) %0))) (. packs :step dt runners)))
		(when packs
			(defq spots (. packs :spots))
			(each (# (. %0 :packs spots)) runners))
		this)
)

;module
(export-symbols '())
(export-classes '(Fight))
(env-pop)
