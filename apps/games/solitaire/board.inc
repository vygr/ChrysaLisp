;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire's board on its table, lib/table/board.inc: a round one with a hollow
; to each hole and a groove about them, and the marbles. One that is taken goes
; over the others and down into the groove, and round it to the last that did.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/board.inc")
(import "lib/table/play_match.inc")
(import "./boards.inc")

(defq
	;how big round the board is, and how round its edge; and by how big a marble is, +peg_ball, how high the middle of
	;one in a hole is
	+disc_big 206d +disc_round 5d +ball_up (/ 8d 15d)
	;a hollow is a ball cut out of it, how big and how high its middle is, by a marble too; the groove a ring, how far
	;out it goes, how big round what it is cut by, and how high that is
	+hollow_big (/ 16d 15d) +hollow_up 0.6d +groove_out 173d +groove_big 17d +groove_up 4d
	;where in the groove the first lies, by the chair, and how much further round each of the rest does, by a marble
	+groove_first -1.9d +groove_step (/ 2.04d +groove_out) +groove_hair 0.01d
	;and what is further out than this is in the groove
	+groove_from (- +groove_out +groove_big)
	;the lines of inlay, how far out each is and how thick
	+lines ''(151d 196d) +line_thick 0.9d
	;how much of its way to the groove it is in the air, of one that goes on round it, how high it goes of as high as
	;a man would, and how long after the one that took it it goes, us
	+air_part 0.5d +air_high 0.6d +taken_after 260000
	;how high the mark of a hole is, down in its hollow, by a marble
	+hole_mark (/ -5.3d 15d))

(defun peg-place (which at)
	; (peg-place which at) -> doubles
	;where a hole is, its board about the middle of the table
	(enum-bind +peg (elem-get *peg_boards* which) rows slanted apart)
	(defq file (n2d (hole-file at)) rank (n2d (hole-rank at)) half (/ (n2d (dec (length rows))) 2d) apart (n2d apart))
	(if slanted
		;its point away from the chair, and as far from its middle as its corners are
		(doubles (* (- (* rank 0.5d) file) apart) 0d (* (- (* half (const (/ 4d 3d))) rank) apart (const (sqrt 0.75d))))
		(doubles (* (- half file) apart) 0d (* (- rank half) apart))))

(defun angle-on (from angle)
	; (angle-on from angle) -> angle
	;how much further round one is than another, 0 to a turn
	(defq on (- angle from))
	(- on (* (floor (/ on +double_2pi)) +double_2pi)))

(defun groove-place (on ball)
	; (groove-place angle big) -> doubles
	;a place in the groove, so much further round than the first, and where one so big that lies on the foot of it is
	;to one in a hole
	(defq a (+ +groove_first on))
	(doubles (* (cos a) +groove_out) (+ (const (- +groove_up +groove_big)) (* ball (const (- 1d +ball_up)))) (* (sin a) +groove_out)))

(defun far-out (place)
	; (far-out place) -> double
	(sqrt (+ (* (first place) (first place)) (* (third place) (third place)))))

(defun groove-on (place)
	; (groove-on place) -> angle
	;how much further round than the first a place is, and the first itself not a whole turn round by a hair
	(- (angle-on (- +groove_first +groove_hair) (atan2 (third place) (first place))) +groove_hair))

(defclass Peg-board (which) (Table-desk '())
	; (Peg-board which) -> board
	(defq kit (get :kit this) ball (elem-get (elem-get *peg_boards* which) +peg_ball) holes (peg-holes which) half (/ (n2d +table_top_down) 2d) places (map (# (peg-place which %0)) holes)
		cut (lambda (kind size at) (nest-shape (nest-part kind +part_light size at))))
	(. kit :put (. kit :shape (nest-solid
			(list (nest-shape (nest-part +nest_kind_rod +part_frame (list (- +disc_big +disc_round) (- half +disc_round)) (list 0 (neg half) 0) :nil :nil :nil +disc_round)))
			(cat (map (# (cut +nest_kind_ball (list (* ball +hollow_big)) (nums-add %0 (doubles 0d (* ball +hollow_up) 0d)))) places)
				(list (cut +nest_kind_ring (list +groove_out +groove_big) (const (doubles 0d +groove_up 0d)))))))
		(const (doubles 0d 0d 0d)) :own 3)
	(each (# (. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_ring +part_inlay (list %0 +line_thick)))) (const (doubles 0d (* +line_thick -0.5d) 0d)) :own 9)) +lines)
	(def this :which which :ball ball :holes holes :places places :late +taken_after :round :t
		:balls (map (# (. kit :shape (nest-shape (nest-part +nest_kind_ball %0 (list ball))))) (list +part_white_body +part_black_body)))
	(. this :built)

	(defmethod :ends (round)
		; (. board :ends round) -> (places places)
		;a circle is the same whichever way it is turned, so the places on it go round with the eye, and it is no
		;bigger nor smaller as it turns
		(defq ends (reduce (lambda (out i)
				(defq a (+ round (* (n2d i) (const (/ +double_pi 8d)))) c (cos a) s (sin a))
				(push out (doubles (* c +disc_big) (const (n2d (neg +table_top_down))) (* s +disc_big)) (doubles (* c +groove_out) 24d (* s +groove_out))))
			'(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15) (list)))
		(list ends ends))

	(defmethod :place (at)
		; (. board :place at) -> doubles
		(elem-get (get :places this) (find at (get :holes this))))

	(defmethod :at (place)
		; (. board :at place) -> :nil | at
		;the hole a place of the top of the board is nearest, if it is no further than half way to the next
		(defq near (/ (n2d (elem-get (elem-get *peg_boards* (get :which this)) +peg_apart)) 2d) out :nil)
		(each (lambda (hole at)
				(defq off (vec-length (nums-sub place hole)))
				(if (< off near) (setq near off out at)))
			(get :places this) (get :holes this))
		out)

	(defmethod :aside (black slot)
		; (. board :aside :t|:nil slot) -> doubles
		(defq ball (get :ball this))
		(groove-place (* (n2d slot) ball +groove_step) ball))

	(defmethod :over (from to part high)
		; (. board :over from to part high) -> place
		;from a hole down into the groove, where that is not full yet, and round it to where it stays; and the same back
		(cond
			((> (far-out from) +groove_from) (. this :over to from (- 1d part) high))
			(:t (defq ball (get :ball this) last_on (groove-on to) on (if (< (far-out from) 1d) last_on (max last_on (groove-on from))) air (if (> on last_on) +air_part 1d))
				(cond
					((<= part air)
						(defq k (/ part air) off (- (* 2d k) 1d) down (groove-place on ball))
						(nums-add (nums-add (nums-scale from (- 1d k)) (nums-scale down k)) (doubles 0d (* high +air_high (- 1d (* off off))) 0d)))
					(:t (defq k (- 1d (/ (- part air) (- 1d air))))
						(groove-place (+ last_on (* (- on last_on) k k)) ball))))))

	(defmethod :man (kind black at own)
		; (. board :man kind :t|:nil at own) -> board
		;a marble, of white's stuff or black's by the square it began on, so those next to each other are not alike. It
		;rolls in the groove: how far round itself it is goes by where it is, and less the further in
		(defq ball (get :ball this) a (groove-on at) turns (/ (* a +groove_out) (* ball +double_2pi)) turns (- turns (floor (+ turns 0.5d)))
			k (min 1d (/ (far-out at) +groove_out)) men (get :men this) up (nums-add at (doubles 0d (* ball +ball_up) 0d))
			turn (quat-mul (quat-axis-angle (doubles (cos (+ a +groove_first)) 0d (sin (+ a +groove_first))) (* turns k k (const (neg +double_2pi))))
				(quat-axis-angle (vec-norm (doubles (n2d (inc (% own 5))) (n2d (- (% own 7) 3)) (n2d (- (% own 3) 1)))) (n2d own))))
		(. men :put (elem-get (get :balls this) (logand (+ (hole-file own) (hole-rank own)) 1)) up :turn turn :own own)
		this)

	(defmethod :show (part at big)
		; (. board :show +part at :t|:nil) -> board
		;a hole that may be gone to is marked down in its hollow
		(.super this :show part (if big at (nums-add at (doubles 0d (* (get :ball this) +hole_mark) 0d))) big)))
