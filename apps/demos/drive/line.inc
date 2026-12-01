;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's line round a circuit, and the speed it is driven at: the line
; that bends the most evenly within the road, as K1999 finds it,
; line.shader, how sharp it bends and how far round the road a metre of
; it goes, and the speed at each sample, as fast as the car's grip takes
; each bend. Made of the circuit alone, by a child of the farm with the
; circuit, child.lisp, as the app waits on neither.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/vp.inc")

(defq +line_file (cat (path-to-file) "line.shader")
	;the car: its top speed; how fast it takes a bend, its grip across, 1
	;over the radius times the square of its speed; how hard it brakes, and
	;pulls away, less as the square of its speed nears its top's, m/s each
	;second
	+car_top (n2d 95) +car_grip (n2d 26) +car_brake (n2d 12) +car_pull (n2d 9)
	;its line, the one the road holds that bends the most evenly, so the
	;whole of it is as smooth as can be, line.shader: how near the road's
	;edge it goes at most; how much of the way to an even bend each place is
	;moved a pass; and its passes, how far apart the places each is evened
	;of are, in samples, and how many times, the long bends settled first
	;and then the short
	+line_edge (n2d 1.8) +line_pull (n2d 0.9)
	+line_passes ''((64 30) (32 30) (16 30) (8 30) (4 30) (2 30) (1 30))
	;how far either way the line is smoothed after, so no flicker of its
	;bending from sample to sample sways the view
	+line_ease 6
	;how far either way the line's own sharpness is smoothed, its speed
	;planned of it
	+line_sharp 6
	;slow in, fast out: how many samples before a bend's tightest it is
	;down to the speed of it, all the braking on the straight before it
	;turns in, and on from there it pulls through the bend and out
	+bend_early 12
	;the least sharpness a bend is taken as, so a straight has none to
	;divide by
	+k_least (n2d 0.00001))

(defun speed-plan (c ks)
	; (speed-plan c ks) -> doubles
	;how fast the car goes at each sample of a circuit: as fast as its
	;grip takes each bend, no faster than its top, and slow in, fast out:
	;the speed of each place +bend_early on, so it is down to a bend's
	;slowest as it turns in and picks up speed through it and out; slowed
	;in time for each by how hard it brakes, back round the circuit; and
	;no faster than it pulls away, on round it. Twice round each way, so
	;the end of the loop is right
	(defq n (length ks) step (. c :find :step) out (fill (doubles) n +double_0))
	(times n
		(elem-set out (!) (min +car_top (sqrt (/ +car_grip (max (abs (elem-get ks (% (+ (!) +bend_early) n))) +k_least))))))
	(times 2 (defq i n)
		(while (>= (setq i (dec i)) 0)
			(elem-set out i (min (elem-get out i) (sqrt (+ (* (defq v (elem-get out (% (inc i) n))) v) (* +double_2 +car_brake step)))))))
	(task-slice)
	(times 2 (defq i -1)
		(while (< (setq i (inc i)) n)
			(defq v (elem-get out (% (+ i n -1) n)))
			(elem-set out i (min (elem-get out i)
				(sqrt (+ (* v v) (* +double_2 step +car_pull (max +double_1/20 (- +double_1 (* (defq f (/ v +car_top)) f))))))))))
	out)

(defun line-plan (c)
	; (line-plan c) -> doubles
	;how far across the road the car is at each sample, plus to the left:
	;the line that bends the most evenly within the road less +line_edge,
	;as K1999 finds it, line.shader, so out wide into a bend, in at its
	;tightest and out wide again, a hairpin as wide as it goes, and in the
	;middle where nothing bends. Each pass of a span a run of its kernel,
	;and the line smoothed after
	(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
	(defq n (length xs) reach (- (* (. c :find :width) +double_1/2) +line_edge)
		prog (shader-load +line_file) native (shader-vp-kernel prog)
		bufs (list (nums-convert xs (floats)) (nums-convert zs (floats))
			(nums-convert (nums-scale tzs +double_-1) (floats)) (nums-convert txs (floats))
			(defq across (fill (floats) n +float_0))))
	(each (lambda ((apart passes))
			(defq frame (shader-vp-frame prog native
				(list (list 'apart apart) (list 'places n) (list 'reach (n2f reach)) (list 'pull (n2f +line_pull)))))
			(times passes
				(shader-vp-run prog native frame 0 1 bufs)
				(task-slice)))
		+line_passes)
	;smoothed, the flicker of its bending from sample to sample taken out
	(defq raw (nums-convert across (doubles)) out (doubles) span (n2d (inc (* 2 +line_ease))))
	(times n (defq i (!) sum +double_0)
		(each! (lambda () (setq sum (+ sum (elem-get raw (% (+ (!) n n) n))))) '() (- i +line_ease) (inc (+ i +line_ease)))
		(push out (/ sum span)))
	out)

(defun line-sharpness (c line)
	; (line-sharpness c line) -> doubles
	;how sharp the line bends at each sample, 1 over its radius, plus to
	;the left: the widest curve the road allows a bend, its radius the
	;bigger, so the car takes it the faster for the same grip
	(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
	(defq n (length xs) out (doubles) at (lambda (i)
			(defq i (% (+ i n) n) d (elem-get line i))
			(doubles (- (elem-get xs i) (* (elem-get tzs i) d)) +double_0 (+ (elem-get zs i) (* (elem-get txs i) d)))))
	(times n (defq i (!) a (nums-sub (at i) (at (dec i))) b (nums-sub (at (inc i)) (at i))
			la (sqrt (nums-dot a a)) lb (sqrt (nums-dot b b)))
		(push out (/ (- (* (first a) (third b)) (* (third a) (first b))) (max +k_least (* la lb (* +double_1/2 (+ la lb))))))
		(if (= (logand i 255) 0) (task-slice)))
	;smoothed a little, the line's places a step apart
	(defq ks (doubles) span (n2d (inc (* 2 +line_sharp))))
	(times n (defq i (!) sum +double_0)
		(each! (lambda () (setq sum (+ sum (elem-get out (% (+ (!) n n) n))))) '() (- i +line_sharp) (inc (+ i +line_sharp)))
		(push ks (/ sum span)))
	ks)

(defun line-rates (c line)
	; (line-rates c line) -> doubles
	;how far round the road a metre along the line goes at each sample: the
	;road's step over the line's there, less on the outside of a bend and
	;more on the inside, so the car goes round at its speed along its line
	(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
	(defq n (length xs) step (. c :find :step) out (doubles)
		at (lambda (i) (defq i (% i n) d (elem-get line i))
			(doubles (- (elem-get xs i) (* (elem-get tzs i) d)) +double_0 (+ (elem-get zs i) (* (elem-get txs i) d)))))
	(times n (defq v (nums-sub (at (inc (!))) (at (!))))
		(push out (/ step (max +k_least (sqrt (nums-dot v v))))))
	out)

(defun line-of (c)
	; (line-of c) -> c
	;the circuit with its line, :line, how sharp the line bends, :line_ks,
	;how far round a metre of it goes, :line_rates, and the speed driven,
	;:plan, made the once
	(unless (. c :find :plan)
		(defq line (line-plan c) ks (line-sharpness c line))
		(scatter c :line line :line_ks ks :line_rates (line-rates c line) :plan (speed-plan c ks)))
	c)
