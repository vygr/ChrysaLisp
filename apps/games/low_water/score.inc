;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water's score and what is under it, from the mixer of Anthony Green's
; audio.lisp. A mission's music is layers that go round together, all the
; time, hushed, uneasy, and the fight, and the fight of the last stand: how
; loud each is follows how hard the game is, changed only on a bar line. The
; title, the stingers and the credits are pieces of one layer. Under them
; goes the bed of the place, wind, drips, the hum of the mains, and with
; the head under water a bed of its own, the rest muffled.
;
; It is told how things are, (score-hear), and makes the next block of
; sound, (score-block): whose tracks they are, and what reads them, it is
; given, (score-make), tracks.inc's, or a test's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")
(import "./space.inc")

;module
(env-push)

;the rate it is all made at, the samples of a block, a frame of an MP3,
;and the seconds that is; the samples of the two loops of the place
(defq +score_rate 48000 +score_block 1152 +score_time (/ (n2d +score_block) (n2d +score_rate))
	+bed_length 480000 +under_length 288000
	;a mission's layers: its name, the samples of a bar, and its bars
	+score_sets ''(("mission" 128000 16) ("tidal" 160000 8) ("storm" 96000 12) ("core" 115200 8))
	+score_layers ''("exploration" "tension" "combat") +score_boss 3
	;the pieces, and their samples
	+score_pieces ''((:title 2560000) (:victory 504000) (:defeat 220800) (:credits 2016000))
	;the seconds a layer takes to come in and to go, as a pole of one takes
	+layer_rise (dbl 0.15) +layer_fall +double_1
	;the blocks before a victory's end the title comes in
	+score_chain (* 2 +score_rate)
	;how loud the bed is under a stinger, and what a warning, a pause and the
	;water leave of the rest
	+bed_ended (dbl 0.35) +duck_warning (dbl 0.56) +pause_loud (dbl 0.4) +under_loud (dbl 0.55)
	;the samples a muffled sound is the mean of, a power of 2
	+muffle 64
	;0 to 1 over a block, and one less it
	*ramp* (doubles))
(times +score_block (push *ramp* (/ (n2d (!)) (n2d +score_block))))

(defun silence (n)
	; (silence n) -> doubles
	(fill (doubles) n +double_0))

(defun faded (x from to)
	; (faded x from to) -> doubles
	;a block's samples, from as loud as from to as loud as to
	(cond
		((and (= from to) (= from +double_1)) x)
		((= from to) (nums-scale x from))
		((nums-add (nums-scale x from) (nums-scale (nums-mul x *ramp*) (- to from))))))

(defun mixed (a b)
	; (mixed a b) -> (left right)
	;two blocks one, either :nil for silence
	(cond ((not a) b) ((not b) a) ((map (const nums-add) a b))))

(defun toward (was to seconds)
	; (toward was to seconds) -> val
	;nearer to by a block, in about so many seconds, and there once it is
	;as good as there
	(defq now (+ was (* (- to was) (min +double_1 (/ +score_time seconds)))))
	(if (< (abs (- to now)) (dbl 0.0005)) to now))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a piece: layers of one length, read together
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun piece-make (score kind files length round)
	; (piece-make score kind files length round) -> piece
	;so many samples of each file, gone round if round, else the once: the
	;first heard, the rest silent till they are wanted
	(def (defq piece (env 11)) :kind kind :length length :round round :at 0 :gain +double_1 :step +double_0
		:tracks (map (lambda (file) ((get :open score) file)) files)
		:levels (map (lambda (&ignore) (if (= (!) 0) +double_1 +double_0)) files))
	(def piece :wants (cat (get :levels piece)))
	piece)

(defun piece-fade (piece gain seconds)
	; (piece-fade piece gain seconds) -> piece
	;from as loud as gain, come in over so many seconds, or gone, if less
	;than 0
	(def piece :gain gain :step (if (= seconds +double_0) seconds (/ +score_time seconds)))
	piece)

(defun piece-layer (track level want)
	;a layer's part of a block, of the piece of (piece-block), and its level
	;on; :nil if it is not heard, then not read either
	(defq to (toward level want (if (> want level) +layer_rise +layer_fall)) i (!))
	(elem-set (get :levels piece) i to)
	(unless (= level to +double_0)
		(map (# (faded %0 level to)) ((get :read score) track (get :at piece) (get :length piece) (get :round piece)))))

(defun piece-block (score piece)
	; (piece-block score piece) -> :nil | (left right)
	;a piece's next block, and the piece on by it
	(when piece
		(defq from (get :gain piece) to (max +double_0 (min +double_1 (+ from (get :step piece))))
			at (+ (get :at piece) +score_block)
			out (reduce (const mixed) (map (const piece-layer) (get :tracks piece) (get :levels piece) (get :wants piece)) :nil))
		(def piece :gain to :at (if (get :round piece) (% at (get :length piece)) at))
		(if out (map (# (faded %0 from to)) out))))

(defun piece-gone? (piece)
	;is it faded away, or at its end
	(or (and (< (get :step piece) +double_0) (= (get :gain piece) +double_0))
		(and (not (get :round piece)) (>= (get :at piece) (get :length piece)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the score
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun score-state (cue &rest more)
	; (score-state cue [key val] ...) -> state
	;how things are: the :cue, :title :mission :paused :victory :defeat or
	;:credits, and of a game its :mission, :theme, :intensity, 0 to 2, :boss,
	;the last stand, :under, the head is, :drowning, seconds, and :warning, one is
	;to be heard; and the :music and the :effects as loud as they are set, 0
	;to 1
	(def (defq state (env 17)) :cue cue :mission 0 :theme 0 :intensity 0 :boss :nil :under :nil :drowning +double_0
		:warning :nil :music +double_1 :effects +double_1)
	(each (lambda ((key val)) (def state key val)) (partition more 2))
	state)

(defun score-make (open read)
	; (score-make open read) -> score
	;(open name) -> track, a file of the score's to be read, and
	;(read track at length round) -> (left right), a block of it from a
	;sample on, doubles at the scale of 16 bits
	(def (defq score (env 41)) :open open :read read :main :nil :fading :nil :cue :nil :mission 0
		:layer 0 :peak 0 :boss :nil :bed :nil :bed_was :nil :bed_level +double_0
		:water :nil :under +double_0 :pause +double_0 :duck +double_1
		:past (list (silence (dec +muffle)) (silence (dec +muffle)))
		:heard (score-state :title))
	score)

(defun score-hear (score state)
	; (score-hear score state)
	;how things are now
	(def score :heard state :peak (max (get :peak score) (get :intensity state))))

(defun mission-piece (score mission)
	;a mission's layers, from their start, the fight's of its last stand too
	;if it has one
	(bind '(name bar bars) (elem-get +score_sets mission))
	(def score :mission mission :layer 0 :peak 0 :bar bar :boss :nil)
	(piece-make score :mission (map (# (cat name "_" %0)) (cat +score_layers (if (eql name "core") '("boss") '()))) (* bar bars) :t))

(defun main-to (score piece gain in out)
	;another piece from here, come in from gain over so many seconds, the one
	;there gone over so many
	(if (defq old (get :main score)) (def score :fading (piece-fade old (get :gain old) (neg out))))
	(def score :main (piece-fade piece gain in)))

(defun cue-piece (score cue)
	;the piece of one layer of a cue
	(bind '(& length) (some (# (if (eql (first %0) cue) %0)) +score_pieces))
	(piece-make score cue (list (slice (str cue) 1 -1)) length (eql cue :title)))

(defun score-cue (score cue mission)
	;what is to be heard, if it is not what is: a pause goes on with what
	;there is
	(defq top (get :main score) kind (if top (get :kind top)))
	(cond
		((eql cue :paused))
		((eql cue :mission)
			(unless (and (eql kind :mission) (= mission (get :mission score)))
				(main-to score (mission-piece score mission) +double_0 (dbl 0.3) +double_1/2)))
		((eql cue (get :cue score)))
		((nql cue :title) (main-to score (cue-piece score cue) +double_1 +double_0 (dbl 0.3)))
		;a victory runs on into the title by itself
		((not (find kind '(:title :victory :credits)))
			(main-to score (cue-piece score cue) +double_0 (dbl 1.5) +double_1)))
	(unless (eql cue :paused) (def score :cue cue)))

(defun score-chain (score)
	;a victory or the credits near their end, the title comes in; a piece
	;that is over is let go of
	(defq top (get :main score))
	(and top (find (get :kind top) '(:victory :credits)) (>= (get :at top) (- (get :length top) +score_chain))
		(main-to score (cue-piece score :title) +double_0 (dbl 3) +double_2))
	(each (# (and (defq piece (get %0 score)) (piece-gone? piece) (def score %0 :nil))) '(:main :fading)))

(defun score-layers (score state)
	;the layers wanted, chosen as a bar line goes by: the hardest it has been
	;since the last, as machines come and go in a moment
	(when (and (defq top (get :main score)) (eql (get :kind top) :mission) (< (% (get :at top) (get :bar score)) +score_block))
		(defq boss (and (get :boss state) (= (length (get :tracks top)) (inc +score_boss)))
			layer (if boss 2 (min 2 (max (get :peak score) (get :intensity state)))))
		(def score :layer layer :boss boss :peak (get :intensity state))
		(def top :wants (map (lambda (&ignore)
				(defq i (!))
				(if (cond ((= i +score_boss) boss) ((= i 2) (and (= layer 2) (not boss))) ((<= i layer))) +double_1 +double_0))
			(get :tracks top)))))

(defun bed-block (score state)
	;the place's bed, one gone as another comes over two seconds
	(defq theme (get :theme state) bed (get :bed score) was (get :bed_level score)
		to (toward was (case (get :cue score) (:mission +double_1) ((:victory :defeat :credits) +bed_ended) (:t +double_0)) (dbl 1.5)))
	(def score :bed_level to)
	(unless (= was to +double_0)
		(unless (and bed (eql (get :kind bed) theme))
			;the crew's plain rooms have the lock's
			(def score :bed_was (if bed (piece-fade bed (get :gain bed) (dbl -2)))
				:bed (setq bed (piece-fade (piece-make score theme (list (cat "bed_" (str (if (= theme 4) 0 theme)))) +bed_length :t)
					(if bed +double_0 +double_1) +double_2))))
		(and (defq old (get :bed_was score)) (piece-gone? old) (def score :bed_was :nil))
		(defq out (mixed (piece-block score bed) (piece-block score (get :bed_was score))))
		(map (# (faded %0 was to)) out)))

(defun water-block (score state from to)
	;what is heard with the head under, the heart the harder the longer
	(unless (= from to +double_0)
		(unless (get :water score) (def score :water (piece-make score :under '("under") +under_length :t)))
		(defq loud (* (get :effects state) (dbls (+ 0.7 (* 0.06 (min 10.0 (get :drowning state)))))))
		(map (# (faded %0 (* from loud) (* to loud))) (piece-block score (get :water score)))))

(defun muffled (score out from to)
	;a block as it is through water, or a wall: as much of it as from to to
	;the mean of the samples before each, which is kept from block to block
	(defq past (get :past score))
	(def score :past (map (# (slice %0 (- (length %0) (dec +muffle)) -1)) out))
	(if (= from to +double_0) out
		(map (lambda (x was)
				(defq y (cat was x) by 1)
				;the mean of 2, of 2 of those, and so on
				(while (< by +muffle)
					(setq y (nums-add (slice y by -1) (slice y 0 (- (length y) by))) by (* by 2)))
				(nums-add (faded x (- +double_1 from) (- +double_1 to))
					(faded y (/ from (n2d +muffle)) (/ to (n2d +muffle)))))
			out past)))

(defun score-block (score)
	; (score-block score) -> (left right)
	;the next block, doubles at the scale of 16 bits
	(defq state (get :heard score))
	(score-cue score (get :cue state) (get :mission state))
	(score-layers score state)
	(defq under (get :under score) pause (get :pause score) duck (get :duck score)
		under_to (toward under (if (and (get :under state) (eql (get :cue state) :mission)) +double_1 +double_0)
			(if (get :under state) (dbl 0.08) (dbl 0.35)))
		pause_to (toward pause (if (eql (get :cue state) :paused) +double_1 +double_0) (dbl 0.2))
		duck_to (toward duck (if (get :warning state) +duck_warning +double_1) (if (get :warning state) (dbl 0.03) (dbl 0.4)))
		loud (lambda (duck pause under) (* duck (- +double_1 (* pause (- +double_1 +pause_loud)))
			(- +double_1 (* under (- +double_1 +under_loud)))))
		music (mixed (piece-block score (get :main score)) (piece-block score (get :fading score))) bed (bed-block score state)
		out (mixed (if music (map (# (nums-scale %0 (get :music state))) music))
			(if bed (map (# (nums-scale %0 (get :effects state))) bed))))
	(score-chain score)
	(def score :under under_to :pause pause_to :duck duck_to)
	(setq out (muffled score (ifn out (list (silence +score_block) (silence +score_block))) (max under pause) (max under_to pause_to)))
	(mixed (map (# (faded %0 (loud duck pause under) (loud duck_to pause_to under_to))) out)
		(water-block score state under under_to)))

;module
(export-symbols '(+score_rate +score_block +score_time +score_layers +score_boss *ramp* silence score-make score-state score-hear score-block
	+score_sets +score_pieces))
(env-pop)
