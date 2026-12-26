;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what happens in Worlds, heard and told: each thing that may, *happens*,
; what is heard of it, and the words said of it the first time it does, so
; a player learns what is what by meeting it, and there is no manual.
;
;	(happen-start)
;	(happen-heard +hap_leap side)
;	(happen-told +hap_leap)	-> :nil | (title words)
;	(happen-end)
;
; To have another sound for one is to change its row, and a new thing to
; happen is a name in +hap and a row.
;
; The sounds are of media/sounds/, each credited in its folder's README.md,
; all under the Pixabay Content License: knocks and landings, thud.wav, from
; "Dramatic Thud Stinger" by DRAGON-STUDIO; a cracked wall knocked on, crunch_2.wav,
; and the ball on gravel, rolls/gravel.wav, made of pieces of that and six
; more, from "Impacts 01" by aglinder (Freesound); the ball rolling and a wind,
; thrust.wav, from "thrusters_loop.wav" by DJT4NN3R (Freesound); a leap, a
; fall, launch.wav, from "Missile Explosion" by VoiceBosch; what is taken,
; and steel, ping.wav, and what is heard in a tank, echo.wav, from "Submarine Sonar" by DRAGON-STUDIO; the other
; world and a jump, small_energy_3.wav and small_energy_5.wav, from "Energy
; Fields" by unfa (Freesound); a trap, shield_hit.wav, from "Electro
; impact" by zehendrew; an enemy, zap.wav, from "Laser" by
; freesound_community; the ball on steel, brick, tiles, flags, sand, tarmac and snow, the rain, a tank's water, rolls/, and the
; walls it knocks on, wood, tin, brick, leaves, enamel, granite, sand, rubber, ice, what stands in both worlds and a magnet's pull,
; knocks/, made for it; a gate and a weak wall, slide.wav and break.wav of
; doors/, made of some of these; a weight, step_1.wav, from "mechanized step" via
; freesound_community; and a stack cleared, cheer_2.wav, from "Crowd
; Cheering" by VoiceBosch, and small_1.wav, from "Clean Explosions" by
; unfa (Freesound).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/audio/app.inc")
(import "lib/consts/numbers.inc")
(import "./board.inc")

;what may happen: a power taken, its use begun; a wind, switches filled or
;one gone; a jump in the one world, and to the other; the end of a try, by a
;trap, an enemy, a gap, or no way left; a gap leapt and landed past, a weak
;wall gone through; the other world; on what would end a try, asleep; what is knocked on, wood, steel, a weak
;wall; and the hole, the floor under it, the last of a stack, and a burst of
;sparks for that; a gate opened, and one that is shut knocked on;
;and a level with too few switches begun; a help earned, and a try lost by
;one who has not asked for any; and a wall of sheet metal, a hedge, a
;wall of brick, one of enamel, one of granite, one of sand, one of rubber and one of ice
;knocked on; a cell of glue gone into, a tunnel, and a bridge; and a wall of
;foil, one of straw and one of bamboo knocked on, and a magnet come to; a wall
;of coral knocked on, the water of a tank come to the end of its run, a
;spring and a flipper; a ball crushed, and a crusher that shuts by it;
;one burnt, and a laser that is lit by it; one melted, and one that gets
;hot; a wall of jelly; and a house in a globe, that has the next note of a tune;
;and one of glass with neon in it, and at the end a station's hull , a geode's crystal, a pinball table's bumper and toy bricks; the evil ball, and what it does; a slope
;and a chute; and what makes the ball light taken, it light, and as it was,
;a trapdoor gone through, and what a ball is too heavy for, or too light;
;a crusher stopped, and a light ball melted in a long furnace
(enums +hap 0
	(enum speed heavy run weigh wind fill drain jump cross trap enemy gap stuck leap land broke switch spared
		wood steel weak hole floor cleared burst unlock gate few help hint tin leaf brick china granite castle coat ice glue tunnel bridge foil straw cane magnet coral slosh spring flipper crush slam burnt beam melt hot jelly carol neon
		foe shove follow rid slope chute light float even door sinks floats brace scorch hull gem bumper toy))
;one: its title and words, "" for none, and its sounds
(enums +happen 0
	(enum title words sounds))
;a sound of one: its name, how loud and at what pitch, and if said, how long
;till it is heard, from where in it and for how long, seconds
(enums +heard 0
	(enum name loud pitch wait from long))
;what a ball rolling on each floor is heard as: a sound, how loud it is at
;most, its pitch at a crawl and how much more at speed; and if it is laid in
;pieces, what one of the joints is heard as as it is gone over, how loud, and
;how many of them there are to a cell, or 0 for one that is not, but has
;puddles, (happen-pool?), that are heard as they are gone into; and what is
;heard all the time there, and how loud; and what is heard there now and
;then, how loud, and every how many seconds. The last two are no floors but a
;tunnel under one, and a bridge over it
(enums +floor 0
	(enum wood steel gravel brick tile flags sand rain snow dust grass litter water icing grid deck mat pipe bridge))
(enums +rolled 0
	(enum name loud low high joint knock across always always_loud call call_loud call_every))
(defq *floors* '((roar 0.3 1.1 1.3) (ring 0.11 0.7 0.55) (grit 0.34 0.75 0.5) (setts 0.4 0.55 0.8) (tiles 0.26 0.6 0.75 tick 0.32 2) (slabs 0.42 0.6 0.7) (sift 0.4 0.7 0.55) (damp 0.34 0.7 0.7 splash 0.6 0 rain 0.3) (creak 0.36 0.75 0.5) (sift 0.3 0.45 0.35) (sift 0.24 1.0 0.6) (damp 0.34 0.5 0.45) (water 0.3 0.7 0.7 :nil 0 :nil water 0.5 sonar 0.22 11)
	(sift 0.2 1.35 0.6 tick 0.12 3) (ring 0.07 1.9 0.9 ping 0.06 1) (hollow 0.34 1.3 0.7 block 0.1 1) (sift 0.16 0.55 0.4) (hollow 0.6 0.7 0.5) (roar 0.3 1.3 1.0 block 0.22 4)))

(defq *happens* '(
	("SPEED" "tap it, then take a run at a pit" ((ping 0.35 1.5) (ping 0.25 2.0 0.1)))
	("WEIGHT" "tap it, and roll at a cracked wall" ((ping 0.4 0.75) (step 0.4 0.8 0.0 0.42 0.4)))
	("" "" ((launch 0.4 1.3)))
	("HEAVY" "slow to go and to stop, till you break a cracked wall" ((step 0.6 0.7 0.0 0.42 0.5)))
	("ARROWS" "with them you fly, against them you crawl" ())
	("SWITCHES" "all of them yours again" ((ping 0.3 1.25) (ping 0.3 1.6 0.1) (ping 0.3 2.0 0.2)))
	("ONE LESS" "that pad took a switch from you" ((ping 0.4 0.9) (ping 0.4 0.6 0.14)))
	("BEAMED UP" "this pad sends you across the maze" ((shimmer 0.5 1.4 0.0 0.0 1.0)))
	("THROWN" "this pad sends you to the other world" ((shimmer 0.5 1.7 0.0 0.0 1.0)))
	("TRAPPED" "go by it in the other world" ((buzz 0.5 0.8)))
	("CAUGHT" "go by it in the other world" ((zap 0.6 0.6)))
	("THE PIT" "an arrow throws you over, or speed at a run" ((launch 0.4 0.6)))
	("NO WAY OUT" "from there the hole could not be reached" ((ping 0.35 0.6) (ping 0.35 0.45 0.2)))
	("" "" ((launch 0.4 1.8)))
	("" "" ((thud 0.5 1.5 0.0 0.0 0.35)))
	("SMASHED" "each use of the weight breaks one wall" ((smash 0.9 1.0)))
	("TWO WORLDS" "tap the ball, or space, to go between them" ((phase 0.35 1.0 0.0 0.3 0.45)))
	("ASLEEP" "roll off it now, it wakes behind you" ())
	("" "" ((block 0.75 1.0) (thud 0.25 2.2 0.0 0.0 0.14)))
	("STEEL" "this wall stands in both worlds" ((barrier 0.4 1.0)))
	("CRACKED" "something heavy would go through this" ((thud 0.5 1.8 0.0 0.0 0.14) (crunch 0.25 1.5)))
	("" "" ((ping 0.3 1.5) (ping 0.3 2.25 0.12) (launch 0.3 1.0 0.28)))
	("" "" ((thud 0.8 1.2) (thud 0.4 1.5 0.41 0.0 0.3) (thud 0.2 1.7 0.62 0.0 0.2)))
	("" "" ((ping 0.35 1.0 0.7) (ping 0.35 1.25 0.85) (ping 0.35 1.5 1.0) (ping 0.45 2.0 1.15) (cheer 0.6 1.0 0.8 0.5 6.0)))
	("" "" ((pop 0.3 1.6) (launch 0.25 1.6)))
	("UNLOCKED" "the gate of that colour is open, wherever it is" ((slide 0.55 1.0 0.1) (ping 0.3 1.2 0.0) (ping 0.3 1.8 0.13)))
	("LOCKED" "find the key of its colour, in either world" ((ping 0.3 1.9 0.0 0.0 0.25) (thud 0.5 2.4 0.0 0.0 0.12)))
	("COUNT THEM" "too few switches to get there: find a green plus" ())
	("A HELPER" "hold it, or H, to be shown the way for longer" ((ping 0.3 1.5) (ping 0.3 1.9 0.09) (ping 0.3 2.25 0.18)))
	("STUCK?" "hold the glass, or H, to be shown the way" ())
	("" "" ((sheet 0.6 1.0)))
	("" "" ((leaves 0.7 1.0)))
	("" "" ((stone 0.75 1.0) (thud 0.3 2.8 0.0 0.0 0.1)))
	("" "" ((clink 0.5 1.0) (thud 0.2 2.6 0.0 0.0 0.1)))
	("" "" ((rock 0.8 1.0) (thud 0.35 2.0 0.0 0.0 0.14)))
	("" "" ((pat 0.8 1.0)))
	("" "" ((boing 0.7 1.0)))
	("" "" ((chime 0.55 1.0) (thud 0.25 2.4 0.0 0.0 0.1)))
	("GLUE" "it lets you by, but takes the run out of you" ((squelch 0.6 1.0)))
	("TUNNEL" "it goes under the floor, and back" ((thud 0.45 1.6 0.0 0.0 0.2)))
	("BRIDGE" "it goes over the walls, and back" ((block 0.4 0.8)))
	("" "" ((sheet 0.35 1.7) (leaves 0.3 1.9)))
	("" "" ((pat 0.6 1.3) (leaves 0.3 1.3)))
	("" "" ((block 0.6 1.6)))
	("MAGNET" "it holds you here: go to the other world" ((pull 0.8 1.0)))
	("" "" ((rock 0.45 1.5) (pat 0.5 0.8)))
	("" "" ((slosh 0.35 1.0)))
	("SPRING" "it flings you over the wall, and not back" ((boing 0.9 1.5) (sheet 0.25 2.4)))
	("FLIPPER" "it bats you down the run, over any pit" ((block 0.8 1.7) (sheet 0.3 1.9 0.02) (launch 0.25 2.2 0.03)))
	("CRUSHED" "go in just as it opens, or in the other world" ((smash 0.7 1.6) (clink 0.6 0.8 0.05) (clink 0.5 1.3 0.35) (clink 0.4 1.7 0.6)))
	("" "" ((step 0.5 1.2 0.0 0.42 0.35) (sheet 0.2 0.7)))
	("BURNT" "go while the beams are out, or in the other world" ((zap 0.6 1.2) (buzz 0.45 0.6 0.08)))
	("" "" ((buzz 0.2 1.9 0.0 0.0 0.5) (shimmer 0.16 1.6 0.0 1.0 1.4)))
	("MELTED" "too long in the heat, cool off before the next" ((squelch 0.8 0.55) (launch 0.35 0.7) (sift 0.5 1.6 0.1 0.0 1.4)))
	("HOT" "keep rolling, you cool off once you are out" ((launch 0.22 0.6)))
	("" "" ((squelch 0.6 1.3) (boing 0.5 0.55) (boing 0.25 0.48 0.17)))
	("" "" ((ping 0.5 1.5) (chime 0.16 1.4)))
	("" "" ((zap 0.35 1.7) (ping 0.25 2.4 0.02)))
	("THE BLACK BALL" "lead it over a pit; if its eyes are purple, change worlds" ((buzz 0.3 0.5 0.0 0.0 0.5)))
	("" "" ((clink 0.8 0.7) (thud 0.6 1.4 0.0 0.0 0.15)))
	("IT FOLLOWS" "up out of the floor, or if its eyes are red, between worlds" ((shimmer 0.4 0.5 0.0 0.0 0.9)))
	("RID OF IT" "until you try again" ((launch 0.5 0.6) (chime 0.4 0.7 0.1)))
	("SLOPE" "the floor leans to one side: tilt against it, all the way" ())
	("DOWNHILL" "it runs away with you: tilt back to brake" ())
	("BALLOON" "tap it, and a trapdoor will bear you" ((ping 0.35 1.7) (boing 0.25 2.4 0.05)))
	("LIGHT AS AIR" "a trapdoor bears you; wind and slope have you, pipes do not" ((launch 0.3 2.4) (chime 0.3 1.6 0.05)))
	("YOURSELF AGAIN" "heavy and light undo each other" ((ping 0.3 1.2) (ping 0.25 1.0 0.1)))
	("TRAPDOOR" "it bears nothing but a light ball" ((slide 0.6 1.6) (launch 0.4 0.6 0.05)))
	("TOO HEAVY" "bridges, springs, pits and ramps want a lighter ball" ((step 0.5 0.6 0.0 0.42 0.4) (creak 0.3 0.6 0.0 0.0 0.4)))
	("TOO LIGHT" "you have not the weight to get through a pipe" ((boing 0.4 1.9) (hollow 0.4 1.3 0.0 0.0 0.4)))
	("BRACED" "your weight stopped the jaws, but only the once" ((clink 0.8 0.6) (barrier 0.6 0.7) (creak 0.3 0.6 0.05 0.0 0.4)))
	("BURNT UP" "a long furnace is too much for a light ball" ((squelch 0.8 0.75) (launch 0.4 0.9) (sift 0.5 1.8 0.1 0.0 1.4)))
	("" "" ((block 0.45 1.5) (sheet 0.2 1.5) (hollow 0.3 1.9 0.0 0.0 0.18)))
	("" "" ((chime 0.5 1.45) (clink 0.25 1.9) (ping 0.12 2.7 0.03)))
	("" "" ((boing 0.45 1.5) (ping 0.22 1.9) (ping 0.12 2.4 0.06)))
	("" "" ((block 0.6 1.9) (clink 0.15 1.5)))))

;module
(env-push)

(defq ;the files, by the name a row has them by, and what each is loaded as
	+happen_files ''((thud "impacts/thud") (crunch "impacts/crunch_2") (roar "engines/thrust") (launch "engines/launch")
		(ping "sonar/ping") (phase "energy/small_energy_3") (shimmer "energy/small_energy_5") (buzz "energy/shield_hit")
		(zap "weapons/zap") (step "mechs/step_1") (ring "rolls/steel") (grit "rolls/gravel") (setts "rolls/brick") (tiles "rolls/tile") (tick "rolls/joint") (clink "knocks/china")
		(slabs "rolls/flags") (rock "knocks/granite") (sift "rolls/sand") (pat "knocks/sand")
		(damp "rolls/tarmac") (splash "rolls/splash") (rain "rolls/rain") (boing "knocks/rubber") (creak "rolls/snow") (chime "knocks/ice") (pull "knocks/magnet") (squelch "rolls/glue") (hollow "rolls/pipe") (water "rolls/water") (slosh "rolls/slosh") (sonar "sonar/echo")
		(block "knocks/wood") (sheet "knocks/tin") (stone "knocks/brick") (leaves "knocks/leaves") (barrier "knocks/barrier")
		(slide "doors/slide") (smash "doors/break") (cheer "crowds/cheer_2") (pop "explosions/small_1"))
	happen_sounds :nil
	;one cut short comes and goes over this share of it
	+happen_in 0.02 +happen_out 0.3
	;which bit each is of those it is known have been said, as only those
	;that have words want one
	happen_bits (progn (defq bit -1) (map (# (if (nempty? (first %0)) (<< 1 (++ bit)) 0)) *happens*))
	;how loud a ball about to melt hisses, and its pitch when it is cold
	+hiss_loud (n2d 0.6) +hiss_pitch (n2d 1.3)
	happen_hiss :nil happen_hot :nil
	;the ball's roll and the wind's, voices held as they change, was each
	;heard last, and how loud the wind is and its pitch
	happen_roller :nil happen_wind :nil happen_rolling :nil happen_blowing :nil
	;how far from the middle of its cell a puddle goes, squared
	+pool_wide2 (n2d 0.15)
	+wind_loud (n2d 0.35) +wind_pitch 3.4
	;the shortest time from one knock to the next, us
	+knock_every 70000 happen_knocked 0
	;Jingle Bells, J. Pierpont, 1857: its notes, by how much higher each is
	;than the lowest, which is next, and how long till it is from the top
	;again, us
	*carol* (map (# (n2d (elem-get '(1.0 1.1225 1.2599 1.3348 1.4983) %0))) '(
		2 2 2 2 2 2 2 4 0 1 2 3 3 3 3 3 2 2 2 2 1 1 2 1 4
		2 2 2 2 2 2 2 4 0 1 2 3 3 3 3 3 2 2 2 4 4 3 1 0))
	happen_note 0 +carol_over 9000000
	;which of the pieces of a floor the ball was on, across and down, or was
	;it in a puddle; and what is heard all the time, and is it
	happen_piece :nil happen_round :nil happen_always :nil
	;when what is heard now and then last was, us
	happen_called 0)

(defun happen-start ()
	; (happen-start)
	;the sounds loaded, each :nil with no audio service
	(setq happen_sounds (scatter (Fmap 29)))
	(each (lambda ((name file)) (. happen_sounds :insert name (sfx-load (cat "media/sounds/" file ".wav")))) +happen_files))

(defun happen-end ()
	; (happen-end)
	(sfx-release happen_roller)
	(sfx-release happen_wind)
	(sfx-release happen_round)
	(sfx-release happen_hiss)
	(if happen_sounds (each (lambda ((name &ignore)) (sfx-free (. happen_sounds :find name))) +happen_files))
	(setq happen_sounds :nil))

(defun happen-heard (what side &optional loud note)
	; (happen-heard what side [loud note])
	;what is heard as it happens, side -1 the left to 1 the right, loud 1 if
	;not said, all doubles; no two the same, a little up or down,
	;but for a note, that is as much higher as it is
	(setd loud +double_1)
	(when happen_sounds
		(defq vary (ifn note (+ (const (n2d 0.95)) (/ (n2d (random 100)) (const (n2d 1000))))))
		(each (lambda (row)
				(defq sound (. happen_sounds :find (first row)) pitch (* (n2d (elem-get row +heard_pitch)) vary) long (if (> (length row) +heard_long) (elem-get row +heard_long))
					opts (list :volume (* loud (n2d (elem-get row +heard_loud))) :pitch pitch :pan side))
				(if (> (length row) +heard_wait) (push opts :delay (elem-get row +heard_wait)))
				(if long (push opts :offset (elem-get row +heard_from) :duration long :adsr (list +happen_in 0 1 (* long +happen_out))))
				(apply (const sfx-play) (cat (list sound) opts)))
			(elem-get (elem-get *happens* what) +happen_sounds))))

(defun happen-note (now)
	; (happen-note now) -> double
	;the next note of the tune, from its first if none was for a while, now
	;us, before that is put in happen_knocked
	(if (or (> (- now happen_knocked) +carol_over) (>= happen_note (length *carol*))) (setq happen_note 0))
	(elem-get *carol* (dec (++ happen_note))))

(defun happen-knock (hard side pan &optional plain)
	; (happen-knock hard side pan [plain]) -> +hap
	;the ball knocked on a wall of such +side bits, as hard, and by which
	;it was, plain, wood if not said, steel, cracked or a gate
	(defq what (if (>= side +side_gate_a) +hap_gate (if (bits? side +side_steel) +hap_steel (if (bits? side +side_weak) +hap_weak (ifn plain +hap_wood)))) now (pii-time))
	(when (> (- now happen_knocked) +knock_every)
		(defq note (if (= what +hap_carol) (happen-note now)))
		(setq happen_knocked now)
		(happen-heard what pan (min +double_1 (* hard hard +double_2)) note))
	what)

(defun happen-pool? (at)
	; (happen-pool? at) -> :t | :nil
	;is a place in a puddle, where it rains: ./rain.shader's (pool-at) has
	;the same cells, the two are to be changed together
	(defq x (n2i (first at)) z (n2i (third at)) dx (- (first at) (n2d x) +double_1/2) dz (- (third at) (n2d z) +double_1/2))
	(and (< (% (+ (* 7 x) (* 5 z) (* x z)) 11) 3) (< (+ (* dx dx) (* dz dz)) +pool_wide2)))

(defun happen-joint? (floor at &optional used)
	; (happen-joint? floor at [used]) -> :t | :nil
	;has the ball, at a place, come to be on another of the pieces a floor is
	;laid in, across or down, so over a joint, or into a puddle of one that
	;has those; never of one with neither, nor a puddle in a cell that is
	;used, (board-used?)
	(defq row (elem-get *floors* floor) was happen_piece across (if (> (length row) +rolled_joint) (elem-get row +rolled_across)))
	(setq happen_piece (cond
		((not across) :nil)
		((= across 0) (if (and (not used) (happen-pool? at)) "in" "out"))
		((str (map (# (n2i (* %0 (n2d across)))) (list (first at) (third at)))))))
	(and was happen_piece (nql was happen_piece) (nql happen_piece "out")))

(defun happen-joint (floor speed pan at used)
	; (happen-joint floor speed pan at used)
	;a joint of the floor heard, if one is gone over
	(when (happen-joint? floor at used)
		(defq row (elem-get *floors* floor))
		(sfx-play (. happen_sounds :find (elem-get row +rolled_joint)) :volume (* (n2d (elem-get row +rolled_knock)) (min +double_1 (+ +double_1/4 speed)))
			:pitch (+ (const (n2d 0.93)) (/ (n2d (random 140)) (const (n2d 1000)))) :pan pan)))

(defun happen-around (floor &optional much)
	; (happen-around floor [much])
	;what is heard all the time where a +floor is, if anything, the rain, or
	;water, much of it 0 to 1, all if not said, and what is heard now and
	;then: said each frame, of what is seen, not of where the ball is
	(setd much +double_1)
	(when happen_sounds
		(defq row (elem-get *floors* floor) always (if (> (length row) +rolled_always) (elem-get row +rolled_always)))
		(cond
			(always (setq happen_always :t happen_round (sfx-hold happen_round (. happen_sounds :find always) :volume (* much (n2d (elem-get row +rolled_always_loud))))))
			(happen_always (sfx-release happen_round 0.2) (setq happen_always :nil)))
		(when (and (> (length row) +rolled_call) (> (- (pii-time) happen_called) (* 1000000 (elem-get row +rolled_call_every))))
			(setq happen_called (pii-time))
			(sfx-play (. happen_sounds :find (elem-get row +rolled_call)) :volume (n2d (elem-get row +rolled_call_loud))))))

(defun happen-roll (floor speed blown pan &optional at used)
	; (happen-roll floor speed blown pan [at used])
	;the ball rolling on a +floor at such a speed, of its most, 0 for not at
	;all, and is it in a wind: said each frame, as it changes, and where it
	;is, for the joints there are in it, and is there anything on that cell
	(when happen_sounds
		(bind '(sound most low high &ignore) (elem-get *floors* floor))
		(defq roar (. happen_sounds :find 'roar) loud (* (n2d most) (min +double_1 speed)))
		(cond
			((> loud (const (n2d 0.01)))
				(if at (happen-joint floor speed pan at used))
				(setq happen_rolling :t happen_roller (sfx-hold happen_roller (. happen_sounds :find sound) :volume loud :pitch (+ (n2d low) (* (n2d high) (min +double_2 speed))) :pan pan)))
			(happen_rolling (sfx-release happen_roller 0.08) (setq happen_rolling :nil)))
		(cond
			(blown (setq happen_blowing :t happen_wind (sfx-hold happen_wind roar :volume +wind_loud :pitch +wind_pitch :pan pan)))
			(happen_blowing (sfx-release happen_wind 0.25) (setq happen_blowing :nil)))))

(defun happen-heat (heat pan)
	; (happen-heat heat pan)
	;a hot ball, 0 cold to 1, that hisses, and more the nearer it is to
	;melting: said each frame
	(when happen_sounds
		(cond
			((> heat +double_1/10)
				(setq happen_hot :t happen_hiss (sfx-hold happen_hiss (. happen_sounds :find 'sift) :volume (* heat heat +hiss_loud) :pitch (+ +hiss_pitch (* heat +double_1/2)) :pan pan)))
			(happen_hot (sfx-release happen_hiss 0.3) (setq happen_hot :nil)))))

(defun happen-bit (what)
	; (happen-bit what) -> num
	;its bit of what has been said, 0 if there is nothing to be said of it
	(elem-get happen_bits what))

(defun happen-told (what)
	; (happen-told what) -> :nil | (title words)
	;what is said of it the first time, if anything is
	(bind '(title words &ignore) (elem-get *happens* what))
	(if (nempty? title) (list title words)))

;module
(export-symbols '(*happens* *floors* *carol* happen_note happen-note happen-start happen-end happen-heard happen-knock happen-pool? happen-joint? happen-around happen-roll happen-heat happen-told happen-bit happen_bits
	happen_sounds happen_roller happen_wind happen_rolling happen_blowing happen_knocked happen_piece happen_round happen_always happen_called happen_hiss happen_hot))
(env-pop)
