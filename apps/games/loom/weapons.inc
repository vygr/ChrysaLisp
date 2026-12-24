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

;a weapon, a row of +weapons, fires what it fires that flies and digit its
;number key; what flies, a row of +weapons_flights, and of what moves,
;hunt.inc; and the player's own, (weapons-make): the app reads all three
(enums +weapon 0
	(enum key held flash name sound gap pellets spread reach ammo cost fires least most digit))
(enums +flyer 0
	(enum kind flies bursts speed reach sound least most))
(enums +arsenal 0
	(enum held had stock))
;the weapons told apart here and by the app, by their number
(enums +held 1
	(enum fist pistol))

;module
(env-push)

;each weapon: its number, the sprites of it held and of its flash, its
;name, its sound, the milliseconds between shots, its pellets a shot,
;their spread either way in milliradians, how far it reaches, its ammo and
;how much of it a shot takes, what it fires that flies, if it does, the
;least and most a pellet or a punch takes off what it hits, and the number
;key it is chosen by: the chainsaw the fist's and the super shotgun the
;shotgun's, the key again the other of them
(defq +weapons ''(
		(1 "PUNG" :nil "fist" :punch 500 1 0 64 :nil 0 :nil 2 20 1)
		(2 "PISG" "PISF" "pistol" :shot 400 1 20 4096 :bullets 1 :nil 5 15 2)
		(3 "SHTG" "SHTF" "shotgun" :shotgun 900 7 100 4096 :shells 1 :nil 5 15 3)
		(4 "CHGG" "CHGF" "chaingun" :shot 125 1 40 4096 :bullets 1 :nil 5 15 4)
		(5 "MISG" "MISF" "rocket launcher" :rocket 800 1 0 4096 :rockets 1 :rocket 0 0 5)
		(6 "PLSG" "PLSF" "plasma gun" :plasma 120 1 0 4096 :cells 1 :plasma 0 0 6)
		(7 "BFGG" "BFGF" "BFG" :bfg 1500 1 0 4096 :cells 40 :bfg 0 0 7)
		(8 "SAWG" :nil "chainsaw" :saw 120 1 0 64 :nil 0 :nil 2 20 1)
		(9 "SHT2" "SHT2" "super shotgun" :ssg 1400 20 200 4096 :shells 2 :nil 5 15 3))
	;how each is seen as it fires, by its number, from the shot: the letters
	;of the frames of it held, each for so many tics, 35 a second, then its
	;first again; and of its flash, each so long, then none. The shotgun
	;fires upright with its flash, then pumps down and back; the super
	;shotgun breaks open, loads and shuts, its flash frames of its own
	+weapons_firing ''(
		(1 (("B" 4) ("C" 4) ("D" 5) ("C" 4) ("B" 5)) ())
		(2 (("B" 6) ("C" 4) ("B" 5)) (("A" 7)))
		(3 (("A" 7) ("B" 5) ("C" 5) ("D" 4) ("C" 5) ("B" 5)) (("A" 4) ("B" 3)))
		(4 (("B" 4)) (("A" 5)))
		(5 (("B" 20)) (("A" 3) ("B" 4) ("C" 4) ("D" 4)))
		(6 (("A" 3)) (("A" 4)))
		(7 (("A" 30) ("B" 20)) (("A" 11) ("B" 6)))
		(8 (("A" 4) ("B" 4)) ())
		(9 (("A" 7) ("B" 6) ("C" 6) ("D" 6) ("E" 6) ("F" 6) ("G" 5) ("H" 5)) (("I" 4) ("J" 3))))
	;what flies: its kind, the frames it flies by, those it bursts by, how
	;fast it goes, how far round its burst reaches, 0 if only what it hits,
	;the sound of its burst, and the least and most it takes off what it hits
	+weapons_flights ''(
		(:rocket ("MISLA") ("MISLB" "MISLC" "MISLD") 700 128 :boom 20 160)
		(:plasma ("PLSSA" "PLSSB") ("PLSEA" "PLSEB" "PLSEC" "PLSED" "PLSEE") 875 0 :zap 5 40)
		(:bfg ("BFS1A" "BFS1B") ("BFE1A" "BFE1B" "BFE1C" "BFE1D" "BFE1E" "BFE1F") 875 256 :bfg_boom 100 800))
	;what a thing picked up gives, by its sprite: a weapon by its number,
	;and so much of an ammo, or of health, no more than its most or the
	;most said
	+weapons_pickups ''(
		("SHOT" 3 :shells 8) ("MGUN" 4 :bullets 20) ("LAUN" 5 :rockets 2) ("PLAS" 6 :cells 40) ("BFUG" 7 :cells 40)
		("CSAW" 8 :nil 0) ("SGN2" 9 :shells 8)
		("ROCK" :nil :rockets 1) ("BROK" :nil :rockets 5) ("CELL" :nil :cells 20) ("CELP" :nil :cells 100)
		("CLIP" :nil :bullets 10) ("AMMO" :nil :bullets 50) ("SHEL" :nil :shells 4) ("SBOX" :nil :shells 20)
		("STIM" :nil :health 10) ("MEDI" :nil :health 25) ("BON1" :nil :health 1 200) ("SOUL" :nil :health 100 200))
	;what gives more than a stock: the backpack, the most of each ammo twice
	;as much and some of each; the megasphere, health and armour at their
	;most; berserk, health of 100 at least and the fist held; and those of
	;a while, each its seconds, invulnerability, invisibility in part, the
	;suit against what the floor does, light made full, and the map of all
	;the level, for the level
	+weapons_powers ''(("BPAK" :backpack 0) ("MEGA" :mega 0) ("PSTR" :berserk 0) ("PINV" :invuln 30)
		("PINS" :invis 60) ("SUIT" :suit 60) ("PVIS" :lightamp 120) ("PMAP" :map 0))
	+weapons_ammos ''(:bullets :shells :rockets :cells) +weapons_pack ''((:bullets 10) (:shells 4) (:rockets 1) (:cells 20))
	;the most of each ammo and of health, what the player starts with, and
	;the weapons it has
	+weapons_most ''((:bullets 200) (:shells 50) (:rockets 50) (:cells 300) (:health 100) (:armour 200))
	+weapons_start ''((:bullets 50) (:shells 0) (:rockets 0) (:cells 0) (:health 100) (:armour 0) (:takes 3)
		(:backpack 0))
	;armour picked up, by its sprite: so much of it at least, and of a hurt
	;the part it takes, 1 in so many, the rest the health's; a bonus, so
	;much more, of the part it takes now
	+weapons_armours ''(("ARM1" 100 3) ("ARM2" 200 2) ("BON2" :nil 1))
	+weapons_had ''(1 2)
	;what one that moves drops as it falls, by its sprite, a thing to pick up
	+weapons_drops ''(("POSS" "CLIP") ("SPOS" "SHOT") ("CPOS" "MGUN")))

(defun weapons-of (key)
	; (weapons-of key) -> :nil | (key held flash name sound gap pellets spread reach ammo cost fires least most digit)
	(some (# (if (= (first %0) key) %0)) +weapons))

(defun weapons-letter (frames tic)
	; (weapons-letter frames tic) -> :nil | letter
	;the letter of the frame so many tics into frames, ((letter tics) ...),
	;:nil past their end
	(some (lambda ((letter tics))
			(if (< tic tics) letter (setq tic (- tic tics)) :nil))
		frames))

(defun weapons-firing (key tic)
	; (weapons-firing key tic) -> (letter flash)
	;how a weapon of a number is seen so many tics after its shot, never
	;before: the letter of the frame of it held, A once it is done, and of
	;its flash, :nil if none is then
	(bind '(& gun flash) (some (# (if (= (first %0) key) %0)) +weapons_firing))
	(if (< tic 0) (list "A" :nil)
		(list (ifn (weapons-letter gun tic) "A") (weapons-letter flash tic))))

(defun weapons-flight (kind)
	; (weapons-flight kind) -> :nil | (kind flies bursts speed reach sound least most)
	(some (# (if (eql (first %0) kind) %0)) +weapons_flights))

(defun weapons-drop (sprite)
	; (weapons-drop sprite) -> :nil | sprite
	;the sprite of what one that moves of a sprite drops, if anything
	(second (some (# (if (eql (first %0) sprite) %0)) +weapons_drops)))

(defun weapons-make ()
	; (weapons-make) -> weapons
	;the player's: (held had stock), the weapon held, the keys of those it
	;has, and an Fmap of its ammo and health
	(defq stock (Fmap 7))
	(each (lambda ((what n)) (. stock :insert what n)) +weapons_start)
	(list +held_pistol (cat +weapons_had) stock))

(defun weapons-of-key (weapons pressed)
	; (weapons-of-key weapons pressed) -> (number ...)
	;the numbers of the weapons had of a number key, in turn
	(defq out (list) had (elem-get weapons +arsenal_had))
	(each (lambda (row)
			(enum-bind +weapon row key digit)
			(and (= digit pressed) (find key had) (push out key)))
		+weapons)
	out)

(defun weapons-choose (weapons key)
	; (weapons-choose weapons key) -> :t | :nil
	;the weapon of a number key held, if one is had: the next of them if
	;the one held is of it, the chainsaw after the fist, the super shotgun
	;after the shotgun, else the first
	(when (nempty? (defq had (weapons-of-key weapons key)))
		(elem-set weapons +arsenal_held (if (defq at (find (elem-get weapons +arsenal_held) had))
			(elem-get had (% (inc at) (length had))) (first had)))
		:t))

(defun weapons-give (weapons what n &optional most)
	; (weapons-give weapons what n [most]) -> :t | :nil
	;so much more of an ammo or of health, no more than its most, or most,
	;an ammo's twice with the backpack; :nil if it was full
	(defq stock (elem-get weapons +arsenal_stock) had (. stock :find what))
	(unless most
		(setq most (second (some (# (if (eql (first %0) what) %0)) +weapons_most))))
	(and (find what +weapons_ammos) (> (. stock :find :backpack) 0) (setq most (* most 2)))
	(when (< had most)
		(. stock :insert what (min most (+ had n)))
		:t))

(defun weapons-most (weapons what)
	; (weapons-most weapons what) -> num
	;the most of an ammo there may be, twice with the backpack
	(* (second (some (# (if (eql (first %0) what) %0)) +weapons_most)) (if (> (. (elem-get weapons +arsenal_stock) :find :backpack) 0) 2 1)))

(defun weapons-pickup (weapons sprite)
	; (weapons-pickup weapons sprite) -> :nil | :weapon | :taken | (power seconds)
	;what a thing picked up of a sprite gives given: a weapon had and held,
	;:weapon, or ammo, health or armour, :taken, or a power of a while,
	;(:invuln 30), for the app to keep; :nil if it gives nothing here
	(defq stock (elem-get weapons +arsenal_stock))
	(cond
		((defq got (some (# (if (eql (first %0) sprite) %0)) +weapons_powers))
			(bind '(& power seconds) got)
			(cond
				((eql power :backpack)
					(. stock :insert :backpack 1)
					(each (lambda ((what n)) (weapons-give weapons what n)) +weapons_pack)
					:taken)
				((eql power :mega)
					(. stock :insert :health 200)
					(. stock :insert :armour 200)
					(. stock :insert :takes 2)
					:taken)
				((eql power :berserk)
					(. stock :insert :health (max 100 (. stock :find :health)))
					(elem-set weapons +arsenal_held +held_fist)
					;a power of the level, the fist ten times as hard
					(list :berserk 0))
				((list power seconds))))
		((defq got (some (# (if (eql (first %0) sprite) %0)) +weapons_armours))
			(bind '(& least takes) got)
			(cond
				(least (when (< (. stock :find :armour) least)
						(. stock :insert :armour least)
						(. stock :insert :takes takes)))
				((weapons-give weapons :armour takes)))
			:taken)
		((defq got (some (# (if (eql (first %0) sprite) %0)) +weapons_pickups))
			(bind '(& key what n &optional most) got)
			(if what (weapons-give weapons what n most))
			(cond
				(key (defq had (elem-get weapons +arsenal_had))
					(unless (find key had) (push had key))
					(elem-set weapons +arsenal_held key)
					:weapon)
				(:taken)))))

(defun weapons-spend (weapons)
	; (weapons-spend weapons) -> :t | :nil
	;a shot's ammo of the held weapon used, if it uses any: :nil if there is
	;not enough left
	(enum-bind +weapon (weapons-of (elem-get weapons +arsenal_held)) ammo cost)
	(defq stock (elem-get weapons +arsenal_stock))
	(cond
		((not ammo))
		((>= (defq had (. stock :find ammo)) cost) (. stock :insert ammo (- had cost)) :t)))

(defun weapons-stock (weapons what)
	; (weapons-stock weapons what) -> num
	(. (elem-get weapons +arsenal_stock) :find what))

(defun weapons-hurt (weapons n)
	; (weapons-hurt weapons n) -> num
	;so much hurt: of it the part armour takes, as much as there is of it,
	;off the armour, the rest off the health, and what health is left
	(defq stock (elem-get weapons +arsenal_stock) armour (. stock :find :armour)
		saved (min armour (/ n (. stock :find :takes))))
	(. stock :insert :armour (- armour saved))
	(. stock :insert :health (- (. stock :find :health) (- n saved)))
	(. stock :find :health))

;module
(export-symbols '(weapons-of weapons-of-key weapons-firing weapons-flight weapons-drop weapons-make weapons-choose weapons-give
	weapons-most weapons-pickup weapons-spend weapons-stock weapons-hurt))
(env-pop)
