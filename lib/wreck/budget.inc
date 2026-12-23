;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; How much of a scene is broken up, and how much more may be: one sweep
; over all of its wrecks, ./wreck.inc, once a frame. It lets go of what is
; loose and too far off to matter, or over so many, the furthest first,
; and as it goes counts what it passes: how many are loose, of each level,
; how many bodies they may yet come to, and how many parts still stand of
; what is open. What asks, a shield that is to fall, a building that is to
; be opened, only reads the count: is there room for all of it to come
; apart too, (:room?).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/wreck/wreck.inc")

;module
(env-push)

(defclass Budget (loose_most parts_most &optional go_most) :nil
	; (Budget loose_most parts_most [go_most]) -> budget
	;of a scene: how many things may be loose in it, how many parts in all,
	;loose or yet to be, and how many of those over go a sweep
	(def this :loose_most loose_most :parts_most parts_most :go_most (ifn go_most 16)
		:loose 0 :levels (wreck-levels) :could_be 0 :standing 0)

	(defmethod :sweep (wrecks near far &optional fnc_wreck)
		; (. budget :sweep wrecks near far [fnc]) -> budget
		;every wreck swept, each (wreck masses), the masses that are open, by
		;number, or :nil for all: (. wreck :clear_far near far over),
		;what is over from the one with the most loose, and the counts of all
		;of them kept. (fnc i) is called before each, for an app whose way of
		;seeing it, (:looked), goes by which it is
		(defq counts (map (# (length (get :moving (first %0)))) wrecks) most_of (reduce (const max) counts 0)
			over (min (- (reduce (const +) counts 0) (get :loose_most this)) (get :go_most this))
			levels (wreck-levels) could_be 0 standing 0 loose 0)
		(each (lambda ((wreck masses) n)
				(if fnc_wreck (fnc_wreck (!)))
				;the one with the most, the first of them if there are more
				(. wreck :clear_far near far (if (and (> over 0) (= n most_of)) over 0))
				(if (= n most_of) (setq over 0))
				(setq levels (map (const +) levels (get :levels wreck)) could_be (+ could_be (get :could_be wreck))
					standing (+ standing (. wreck :stood masses)) loose (+ loose (length (get :moving wreck)))))
			wrecks counts)
		(def this :levels levels :could_be could_be :standing standing :loose loose)
		this)

	(defmethod :busy ()
		; (. budget :busy) -> num
		;how many parts there are in the scene, loose or of what is open, as
		;of the last sweep
		(+ (get :could_be this) (get :standing this)))

	(defmethod :over (parts)
		; (. budget :over parts) -> num
		;how many parts have to go before what is of so many can be opened,
		;and all of it come apart, 0 if it can be now
		(max 0 (- (+ (. this :busy) parts) (get :parts_most this))))

	(defmethod :room? (parts)
		; (. budget :room? parts) -> :t | :nil
		;can what is of so many parts be opened, and all of it come apart
		(= (. this :over parts) 0))
	)

;module
(export-classes '(Budget))
(env-pop)
