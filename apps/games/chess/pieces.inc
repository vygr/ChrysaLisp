;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, the shapes of its pieces: a design is a table, for each kind of
; piece the shapes it is built of, the first what stands on the board and
; each other so far up from the top of that. All
; that is round is turned, lib/nest/turned.inc, and is as smooth as can be
; however near it is seen. What a piece is of is by its parts, the body, the
; trim and the jewels, as white has them: black's are the three after,
; (piece-sides), which makes it as big as the board has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/turned.inc")
(import "lib/nest/shape.inc")
(import "lib/table/names.inc")

(enums +piece 0
	(enum pawn knight bishop rook queen king))

(defun piece-ring (count big at small &optional stuff)
	; (piece-ring num num num num [stuff]) -> (part ...)
	;so many beads round a piece, their middles so far out and so far up
	(map! (# (defq turn (* (n2d (!)) (/ +double_2pi (n2d count)))) (nest-part +nest_kind_ball (ifn stuff +part_white_jewel) (list small)
			(list (* (n2d big) (cos turn)) at (* (n2d big) (sin turn))))) '() 0 count))

(defun piece-foot (big)
	; (piece-foot num) -> (stroke ...)
	;what every piece stands on, by how big round it is: a plain rim, a line of trim, and one curve up from it to
	;a neck. Each bead or curve more is six or eight bands for a ray to meet, and dear in glass
	(defq k (/ (n2d big) (const (n2d 3.1))) by (# (* k (n2d %0))))
	(list (list :to (by 0.46) (by 3.04)) (list :to (by 0.14) (by 2.9)) (list :step (by 2.86))
		(list :stuff +part_white_trim) (list :bead (by 0.24) (by 0.12)) (list :stuff +part_white_body)
		(list :step (by 2.75)) (list :ease (by 1.11) (by 1.95) (by -0.1) (by -1.5))))

(defun piece-collar (big small)
	; (piece-collar num num) -> (stroke ...)
	;what is round a neck: a ring of trim, and in to so far
	(list (list :step (- (n2d big) (const (n2d 0.16)))) (list :stuff +part_white_trim) (list :bead 0.36 0.16) (list :stuff +part_white_body)
		(list :step (- (n2d big) (const (n2d 0.35)))) (list :ease 0.5 small -0.5 -1.2)))

(defun piece-cross ()
	; (piece-cross) -> shape
	;a cross whose four arms are wider at their ends, about its middle
	(nest-shape
		(nest-part +nest_kind_cone +part_white_trim '(0.16 0.4 0.42) '(0 0.42 0))
		(nest-part +nest_kind_cone +part_white_trim '(0.36 0.45 0.16) '(0 -0.45 0))
		(nest-part +nest_kind_cone +part_white_trim '(0.16 0.36 0.38) '(0.4 0 0) :nil :nil (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) (neg +double_hpi)))
		(nest-part +nest_kind_cone +part_white_trim '(0.16 0.36 0.38) '(-0.4 0 0) :nil :nil (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) +double_hpi))
		(nest-part +nest_kind_ball +part_white_jewel '(0.27))))

;a horse's head and neck by its parts, that melt into each other: how big each is, where its middle is
;and how far it leans, nose down: his chest and neck, the crest of it, his head and his nose. In glass each
;part more is a dear one, as a ray goes through them by steps
(defq *knight_parts* '(
	((1.25 2.1 1.4) (0 1.35 -0.2) -0.22)
	((0.72 1.9 1.0) (0 3.5 -0.6) 0.25)
	((0.6 0.85 1.0) (0 4.75 0.25) 0.5)
	((0.44 0.52 1.1) (0 4.15 1.4) 0.7)))

(defun knight-lean (lean)
	; (knight-lean num) -> turn
	(quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) (n2d lean)))

(defun piece-knight ()
	; (piece-knight) -> shape
	;his nose to z and his ears up, and an eye that is a jewel, (knight-eyes)
	(apply (const nest-shape) (cat
		(map (lambda ((big at lean)) (nest-part +nest_kind_ellipsoid +part_white_body big at +nest_join_melt 0.42 (knight-lean lean))) *knight_parts*)
		(map (# (nest-part +nest_kind_cone +part_white_body '(0.26 0.5 0.05) (list %0 5.75 -0.25) +nest_join_melt 0.16 (knight-lean -0.2))) '(-0.32 0.32)))))

(defun knight-eyes ()
	; (knight-eyes) -> shape
	(nest-shape (nest-part +nest_kind_ball +part_white_jewel '(0.16) '(0.5 4.88 0.55)) (nest-part +nest_kind_ball +part_white_jewel '(0.16) '(-0.5 4.88 0.55))))

(defun piece-turned (big &rest strokes)
	; (piece-turned num (stroke ...) ...) -> shape
	(nest-turned +part_white_body big (cat (piece-foot big) (apply (const cat) strokes))))

(defun staunton ()
	; (staunton) -> (((shape rise) ...) ...)
	;the one design all know, by +piece, with a jeweller's hand to it
	(list
		;a pawn: a neck, a collar, a ball
		(list (list (piece-turned 2.7 '((:ease 3.1 0.82 -1.5 -0.06)) (piece-collar 1.55 0.8) '((:ball 1.5 2.768))) 0))
		;a knight, on a foot of its own
		(list (list (piece-turned 3.1 '((:to 0.2 1.95) (:ease 0.35 1.6 -0.4 -0.6))) 0)
			(list (piece-knight) -0.2) (list (knight-eyes) -0.2))
		;a bishop: his mitre with its cut, and a pearl on it
		(list (list (piece-turned 3.1 '((:ease 4.6 0.88 -1.3 -0.03)) (piece-collar 1.75 0.95) '((:ease 0.35 0.75 -0.9 0) (:to 0.1 0.75))) 0)
			(list (nest-solid (list (nest-shape (nest-part +nest_kind_ellipsoid +part_white_body '(1.42 1.95 1.42))))
				(list (nest-shape (nest-part +nest_kind_box +part_white_body '(1 0.13 2) '(1.15 0.75 0) :nil :nil (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) (const (n2d 0.95))))))) 1.65)
			(list (nest-shape (nest-part +nest_kind_ball +part_white_jewel '(0.42))) 3.8))
		;a rook: a tower, and its top in one with the floor in it, its wall cut: with the floor the tower's,
		;light would come by in its shade where the two meet
		(list (list (piece-turned 3.2 '((:ease 3.5 1.5 -1.1 -0.05)) (piece-collar 1.95 1.45) '((:ease 0.6 2.05 0.1 0.9) (:step 0))) 0)
			(list (nest-solid (list (nest-shape (nest-part +nest_kind_rod +part_white_body '(2.1 0.695))))
				(cat (list (nest-shape (nest-part +nest_kind_rod +part_white_body '(1.45 0.6) '(0 0.455 0))))
					(map! (# (nest-shape (nest-part +nest_kind_box +part_white_body '(3 0.5 0.27) '(0 0.395 0) :nil :nil (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* (n2d (!)) (const (/ +double_pi (n2d 3)))))))) '() 0 3))) 0.695))
		;a queen: a crown that opens, pearls round it, and one over all
		(list (list (piece-turned 3.6 '((:ease 6.3 1.0 -1.5 -0.03)) (piece-collar 2.05 1.05) `((:ease 2.0 2.0 0.05 0.95) (:stuff ,+part_white_trim) (:bead 0.22 0.1) (:stuff ,+part_white_body) (:step 1.75) (:dome 0.95))) 0)
			(list (apply (const nest-shape) (piece-ring 10 1.86 0 0.3)) -0.78)
			(list (nest-shape (nest-part +nest_kind_ball +part_white_jewel '(0.5))) 0.32))
		;a king: his crown closed, and the cross on it
		(list (list (piece-turned 3.8 '((:ease 7.1 1.12 -1.5 -0.03)) (piece-collar 2.2 1.15) `((:ease 2.1 1.95 0.05 0.6) (:stuff ,+part_white_trim) (:bead 0.3 0.14) (:stuff ,+part_white_body) (:step 1.85) (:ease 0.7 0.5 -0.6 -1.4) (:stuff ,+part_white_trim) (:bead 0.2 0.1) (:to 0.1 0.36))) 0)
			(list (piece-cross) 0.8))))

(defun piece-sides (design)
	; (piece-sides design) -> (design design)
	;white's pieces of a design and black's, each as big as it is on the board
	(map (lambda (on)
			(map (lambda (shapes)
					(map (lambda ((shape rise)) (list (nest-scaled shape +table_scale (# (+ %0 on))) (* (n2d rise) (const (n2d +table_scale))))) shapes)) design))
		(list 0 (- +part_black_body +part_white_body))))
