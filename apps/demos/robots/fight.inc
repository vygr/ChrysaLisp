;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The fight: the squad and the drones, each side's guns on the other, the shots
; between them and what those do. What has come of it since it was last asked is
; kept, a +deed each, for who shows it and who hears it: this knows nothing of
; how either is done, so a gunner can be trained in it with no view at all.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./runner.inc")
(import "./drone.inc")

;what may come of it: a gun fires, a shot meets something, and a drone or one of
;the squad is shot down, or comes down on the ground off the course, a drone comes to lie on the ground, either blows up, and
;one of the squad is mended
(enums +deed 0
	(enum fires strikes downed lies blows mends))
;each: what it is, where, the way of the shot, whose, a +side, and of which
;+weapon, or which +flier, or Runner
(enums +did 0
	(enum deed at way side of))

;module
(env-push)

;how hard one brought down by no shot is hit, newton seconds
(defq +drop_push (doubles +double_0 (n2d -8) +double_0))
;module

(defclass Fight (squad drones) :nil
	; (Fight squad drones) -> fight
	(def this :squad squad :drones drones :shots (Shots) :deeds (list))

	(defmethod :deeds ()
		; (. fight :deeds) -> ((deed at way side of) ...)
		;what has come of it since this was last asked
		(defq deeds (get :deeds this))
		(def this :deeds (list))
		deeds)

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
		(if mended (push deeds (list +deed_mends (. runner :place) (const (doubles +double_0 +double_1 +double_0)) +side_ours runner)))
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
		(raise :squad :drones :shots :deeds)
		(defq runners (get :runners squad) world (get :world drones) at_ours (map (# (. %0 :target)) runners) at_theirs (. drones :targets) side (get :side drones)
			fires (lambda (side weapon fired &optional by)
				(each (lambda ((at way mark))
						(. shots :fire at way side weapon mark by)
						(if by (. (elem-get runners by) :count +tally_shots))
						(push deeds (list +deed_fires at way side weapon))) fired)))
		(each (lambda (runner) (defq by (!)) (each (lambda ((weapon fired)) (fires +side_ours weapon fired by)) (. runner :shoot dt at_theirs world))) runners)
		(fires side (first +drone_arm) (. drones :shoot dt at_ours favoured))
		(each (lambda ((side weapon at way which by))
				(defq harm (gun-harm weapon) knock (elem-get (elem-get +weapons weapon) +gun_knock))
				(push deeds (list +deed_strikes at way side weapon))
				(defq push_by (nums-scale way knock))
				(cond
					((not which))
					((= side +side_ours)
						(. (elem-get runners by) :count +tally_landed)
						(if (. this :hit which at push_by harm) (. (elem-get runners by) :count +tally_downs)))
					(:t (defq runner (elem-get runners which))
						(. runner :count +tally_struck)
						(when (. runner :hit at push_by harm) (push deeds (list +deed_downed at way +side_ours runner))))))
			;what each +side shoots at
			(. shots :step dt (list at_theirs at_ours) world))
		(each (lambda (runner)
				(if (defq at (get :blown runner)) (push deeds (list +deed_blows at (const (doubles +double_0 +double_1 +double_0)) +side_ours runner)))
				(if (get :blown runner) (. runner :count +tally_wrecks))
				(if (defq at (get :crashed runner)) (push deeds (list +deed_downed at (const (doubles +double_0 +double_-1 +double_0)) +side_ours runner)))) runners)
		(each (lambda ((fate flier))
				(push deeds (list (if (= fate +fate_lies) +deed_lies +deed_blows) (first flier) (second flier) side flier)))
			(get :fates drones))
		this)
)

;module
(export-symbols '())
(export-classes '(Fight))
(env-pop)
