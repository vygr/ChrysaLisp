;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The player's weapons and what is picked up, our own: the pictures and the
; sounds are the WAD's, how each fires and what each gives ours.
;
; A weapon is chosen by its number key, if it is had: the fist and the
; pistol from the start, the others picked up. Each shot, as often as it
; may, is its pellets, each spread at random either way across, as far as
; it reaches, and takes one of its ammo, if it uses any. Armour picked up
; takes a part of each hurt, off itself, as long as there is any.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")

;module
(env-push)

;each weapon: its key, the sprites of it held and of its flash, its name,
;its sound, the milliseconds between shots, its pellets a shot, their
;spread either way in milliradians, how far it reaches, its ammo and how
;much of it a shot takes, and what it fires that flies, if it does
(defq +weapons ''(
		(1 "PUNG" :nil "fist" :punch 500 1 0 64 :nil 0 :nil)
		(2 "PISG" "PISF" "pistol" :shot 400 1 20 4096 :bullets 1 :nil)
		(3 "SHTG" "SHTF" "shotgun" :shotgun 900 7 100 4096 :shells 1 :nil)
		(4 "CHGG" "CHGF" "chaingun" :shot 125 1 40 4096 :bullets 1 :nil)
		(5 "MISG" "MISF" "rocket launcher" :rocket 800 1 0 4096 :rockets 1 :rocket)
		(6 "PLSG" "PLSF" "plasma gun" :plasma 120 1 0 4096 :cells 1 :plasma)
		(7 "BFGG" "BFGF" "BFG" :bfg 1500 1 0 4096 :cells 40 :bfg))
	;what flies: its kind, the frames it flies by, those it bursts by, how
	;fast it goes, how far round its burst reaches, 0 if only what it hits,
	;and the sound of its burst
	+weapons_flights ''(
		(:rocket ("MISLA") ("MISLB" "MISLC" "MISLD") 700 128 :boom)
		(:plasma ("PLSSA" "PLSSB") ("PLSEA" "PLSEB" "PLSEC" "PLSED" "PLSEE") 875 0 :zap)
		(:bfg ("BFS1A" "BFS1B") ("BFE1A" "BFE1B" "BFE1C" "BFE1D" "BFE1E" "BFE1F") 875 256 :bfg_boom))
	;what a thing picked up gives, by its sprite: a weapon by its key, and
	;so much of an ammo, or of health no more than its most
	+weapons_pickups ''(
		("SHOT" 3 :shells 8) ("MGUN" 4 :bullets 20) ("LAUN" 5 :rockets 2) ("PLAS" 6 :cells 40) ("BFUG" 7 :cells 40)
		("ROCK" :nil :rockets 1) ("BROK" :nil :rockets 5) ("CELL" :nil :cells 20) ("CELP" :nil :cells 100)
		("CLIP" :nil :bullets 10) ("AMMO" :nil :bullets 50) ("SHEL" :nil :shells 4) ("SBOX" :nil :shells 20)
		("STIM" :nil :health 10) ("MEDI" :nil :health 25) ("BON1" :nil :health 1) ("SOUL" :nil :health 100))
	;the most of each ammo and of health, what the player starts with, and
	;the weapons it has
	+weapons_most ''((:bullets 200) (:shells 50) (:rockets 50) (:cells 300) (:health 100) (:armour 200))
	+weapons_start ''((:bullets 50) (:shells 0) (:rockets 0) (:cells 0) (:health 100) (:armour 0) (:takes 3))
	;armour picked up, by its sprite: so much of it at least, and of a hurt
	;the part it takes, 1 in so many, the rest the health's; a bonus, so
	;much more, of the part it takes now
	+weapons_armours ''(("ARM1" 100 3) ("ARM2" 200 2) ("BON2" :nil 1))
	+weapons_had ''(1 2)
	;what one that moves drops as it falls, by its sprite, a thing to pick up
	+weapons_drops ''(("POSS" "CLIP") ("SPOS" "SHOT") ("CPOS" "MGUN")))

(defun weapons-of (key)
	; (weapons-of key) -> :nil | (key held flash name sound gap pellets spread reach ammo cost flight)
	(some (# (if (= (first %0) key) %0)) +weapons))

(defun weapons-flight (kind)
	; (weapons-flight kind) -> :nil | (kind flies bursts speed reach sound)
	(some (# (if (eql (first %0) kind) %0)) +weapons_flights))

(defun weapons-drop (sprite)
	; (weapons-drop sprite) -> :nil | sprite
	;the sprite of what one that moves of a sprite drops, if anything
	(second (some (# (if (eql (first %0) sprite) %0)) +weapons_drops)))

(defun weapons-make ()
	; (weapons-make) -> weapons
	;the player's: (key had stock), the weapon held, the keys of those it
	;has, and an Fmap of its ammo and health
	(defq stock (Fmap 7))
	(each (lambda ((what n)) (. stock :insert what n)) +weapons_start)
	(list 2 (cat +weapons_had) stock))

(defun weapons-choose (weapons key)
	; (weapons-choose weapons key) -> :t | :nil
	;the weapon of a key held, if it is had
	(when (find key (second weapons))
		(elem-set weapons 0 key)
		:t))

(defun weapons-give (weapons what n)
	; (weapons-give weapons what n) -> :t | :nil
	;so much more of an ammo or of health, no more than its most; :nil if
	;it was full
	(defq stock (third weapons) had (. stock :find what)
		most (second (some (# (if (eql (first %0) what) %0)) +weapons_most)))
	(when (< had most)
		(. stock :insert what (min most (+ had n)))
		:t))

(defun weapons-pickup (weapons sprite)
	; (weapons-pickup weapons sprite) -> :nil | :weapon | :taken
	;what a thing picked up of a sprite gives given: a weapon had and held,
	;:weapon, or ammo, health or armour, :taken; :nil if it gives nothing
	;here
	(defq stock (third weapons))
	(cond
		((defq got (some (# (if (eql (first %0) sprite) %0)) +weapons_armours))
			(bind '(& least takes) got)
			(cond
				(least (when (< (. stock :find :armour) least)
						(. stock :insert :armour least)
						(. stock :insert :takes takes)))
				((weapons-give weapons :armour takes)))
			:taken)
		((defq got (some (# (if (eql (first %0) sprite) %0)) +weapons_pickups))
			(bind '(& key what n) got)
			(weapons-give weapons what n)
			(cond
				(key (unless (find key (second weapons)) (push (second weapons) key))
					(elem-set weapons 0 key)
					:weapon)
				(:taken)))))

(defun weapons-spend (weapons)
	; (weapons-spend weapons) -> :t | :nil
	;a shot's ammo of the held weapon used, if it uses any: :nil if there is
	;not enough left
	(bind '(& & & & & & & & & ammo cost &ignore) (weapons-of (first weapons)))
	(defq stock (third weapons))
	(cond
		((not ammo))
		((>= (defq had (. stock :find ammo)) cost) (. stock :insert ammo (- had cost)) :t)))

(defun weapons-stock (weapons what)
	; (weapons-stock weapons what) -> num
	(. (third weapons) :find what))

(defun weapons-hurt (weapons n)
	; (weapons-hurt weapons n) -> num
	;so much hurt: of it the part armour takes, as much as there is of it,
	;off the armour, the rest off the health, and what health is left
	(defq stock (third weapons) armour (. stock :find :armour)
		saved (min armour (/ n (. stock :find :takes))))
	(. stock :insert :armour (- armour saved))
	(. stock :insert :health (- (. stock :find :health) (- n saved)))
	(. stock :find :health))

;module
(export-symbols '(weapons-of weapons-flight weapons-drop weapons-make weapons-choose weapons-give weapons-pickup
	weapons-spend weapons-stock weapons-hurt))
(env-pop)
