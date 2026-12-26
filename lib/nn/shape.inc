;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a network of dense layers changed in shape, what it has learnt kept as
; far as it can be, for a search of shapes that goes on from what each has
; learnt, not from nothing: a hidden layer added, as it passes on what it
; is given, so the network is as it was; one taken out, the two either
; side of it made one, as near as straight lines are; a layer widened,
; units of it copied, each copy and its first sharing what they pass on,
; so it is as it was; or narrowed, those it passes least on taken out; or
; more inputs given it, that it takes no notice of yet.
; As Chen, Goodfellow and Shlens's Net2Net widens and deepens.
;
; Of a model of dense layers only, (nn-model), its hidden layers relu, so
; a layer added after one passes on all it is given, none below 0.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./model.inc")
(import "././math/random.inc")

(defun nn-dense-layers (model params)
	; (nn-dense-layers model params) -> ((act rows biases) ...)
	;each layer of a model of dense layers, its numbers of params: its
	;activation, a row of weights each unit, doubles, and its biases
	(map (lambda (layer)
			(bind '(& ins outs act & w b &ignore) layer)
			(list act (map! (lambda () (slice params (+ w (* (!) ins)) (+ w (* (inc (!)) ins)))) '() 0 outs)
				(slice params b (+ b outs))))
		(nn-layers model)))

(defun nn-dense-net (ins layers loss)
	; (nn-dense-net ins layers loss) -> (description params)
	;a network of so many inputs and layers, (nn-dense-layers), and its
	;loss: its description and its params
	(list (cat (list (list :input ins)) (map (lambda ((act rows &ignore)) (list :dense (length rows) act)) layers)
			(if (eql loss :mse) '((:loss :mse)) '()))
		(reduce (lambda (out (& rows biases)) (cat out (reduce (const cat) rows (doubles)) biases)) layers (doubles))))

(defun nn-more-ins (layers more)
	; (nn-more-ins layers more) -> layers
	;so many inputs more, after those it has, that it takes no notice of
	;till it learns to, so whatever they are the network is as it was
	(bind '(act rows biases) (first layers))
	(cat (list (list act (map (# (cat %0 (fill (cap more (doubles)) more +double_0))) rows) biases)) (rest layers)))

(defun nn-widen (layers l picks)
	; (nn-widen layers l picks) -> layers
	;hidden layer l widened by a unit each of picks, 0 to 1, a copy of the
	;unit it picks, its weights and bias; the layer after taking from each
	;copy and its first an equal share of what it took from the first, so
	;the network is as it was
	(bind '(act rows biases) (elem-get layers l))
	(defq n (length rows) us (map (# (min (dec n) (n2i (floor (* %0 (n2d n)))))) picks)
		shares (fill (list) n 1))
	(each (# (elem-set shares %0 (inc (elem-get shares %0)))) us)
	(bind '(next_act next_rows next_biases) (elem-get layers (inc l)))
	(defq widened (cat layers))
	(elem-set widened l (list act (cat rows (map (# (cat (elem-get rows %0))) us))
		(cat biases (apply (const doubles) (map (# (elem-get biases %0)) us)))))
	(elem-set widened (inc l) (list next_act
		(map (lambda (row)
				(apply (const doubles) (map (lambda (w)
						(/ w (n2d (elem-get shares (if (< (!) n) (!) (elem-get us (- (!) n)))))))
					(cat row (apply (const doubles) (map (# (elem-get row %0)) us))))))
			next_rows)
		next_biases))
	widened)

(defun nn-narrow (layers l fewer)
	; (nn-narrow layers l fewer) -> layers
	;hidden layer l narrowed by fewer units, those the layer after takes
	;least from taken out, their weights, biases and what it took from them
	(bind '(act rows biases) (elem-get layers l))
	(bind '(next_act next_rows next_biases) (elem-get layers (inc l)))
	(defq n (length rows)
		weighs (map! (lambda () (defq j (!)) (reduce (lambda (s row) (+ s (abs (elem-get row j)))) next_rows +double_0)) '() 0 n)
		order (sort (map! (const !) '() 0 n) (lambda (a b) (if (< (elem-get weighs a) (elem-get weighs b)) -1 1)))
		gone (slice order 0 (min fewer (dec n))) keep (filter (# (not (find %0 gone))) (map! (const !) '() 0 n))
		narrowed (cat layers))
	(elem-set narrowed l (list act (map (# (elem-get rows %0)) keep)
		(apply (const doubles) (map (# (elem-get biases %0)) keep))))
	(elem-set narrowed (inc l) (list next_act
		(map (lambda (row) (apply (const doubles) (map (# (elem-get row %0)) keep))) next_rows)
		next_biases))
	narrowed)

(defun nn-deepen (layers l)
	; (nn-deepen layers l) -> layers
	;a hidden layer added after hidden layer l, as wide, relu, each unit
	;passing on one of l's and nothing else, so the network is as it was
	(defq n (length (second (elem-get layers l))))
	(cat (slice layers 0 (inc l))
		(list (list :relu
			(map! (lambda () (defq row (fill (doubles) n +double_0)) (elem-set row (!) +double_1) row) '() 0 n)
			(fill (doubles) n +double_0)))
		(slice layers (inc l) -1)))

(defun nn-shallow (layers l)
	; (nn-shallow layers l) -> layers
	;hidden layer l taken out, the layer after it made to take what l took,
	;its weights through l's and its biases with l's, as near as l were a
	;straight line
	(bind '(& rows biases) (elem-get layers l))
	(bind '(next_act next_rows next_biases) (elem-get layers (inc l)))
	(cat (slice layers 0 l)
		(list (list next_act
			(map (lambda (next_row)
					(reduce (const nums-add) (map (const nums-scale) rows next_row)
						(fill (doubles) (length (first rows)) +double_0)))
				next_rows)
			(apply (const doubles) (map (lambda (next_row b) (+ b (nums-dot next_row biases))) next_rows next_biases))))
		(slice layers (+ l 2) -1)))

(defun nn-reshape (model params seed limits)
	; (nn-reshape model params seed limits) -> (description params)
	;a network of dense layers changed in shape a step, of a seed, within
	;limits, (least_depth most_depth step least_width most_width): a hidden
	;layer added or taken out, or one widened or narrowed by step units,
	;whichever can be, what it has learnt kept as far as it can be; as it
	;was if none can
	(bind '(least_depth most_depth step least_width most_width) limits)
	(defq layers (nn-dense-layers model params) depth (dec (length layers))
		widths (map! (# (length (second %0))) (list layers) 0 depth)
		wide (filter (# (<= (+ (elem-get widths %0) step) most_width)) (map! (const !) '() 0 depth))
		thin (filter (# (>= (- (elem-get widths %0) step) least_width)) (map! (const !) '() 0 depth))
		ways (filter (# %0) (list (if (< depth most_depth) :deepen) (if (> depth least_depth) :shallow)
			(if (nempty? wide) :widen) (if (nempty? thin) :narrow))))
	(bind '(a b &rest picks) (rnd-picks seed (+ 2 step)))
	(defq pick (lambda (of) (elem-get of (min (dec (length of)) (n2i (floor (* b (n2d (length of)))))))))
	(when (nempty? ways)
		(setq layers (case (elem-get ways (min (dec (length ways)) (n2i (floor (* a (n2d (length ways)))))))
			(:deepen (nn-deepen layers (pick (map! (const !) '() 0 depth))))
			(:shallow (nn-shallow layers (pick (map! (const !) '() 0 depth))))
			(:widen (nn-widen layers (pick wide) picks))
			(:narrow (nn-narrow layers (pick thin) step)))))
	(nn-dense-net (nn-ins model) layers (nn-loss-kind model)))
