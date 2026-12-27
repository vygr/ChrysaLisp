;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the Robots tab: which brain each of the crew has in the game, and all others
; to be had, the best the training has of each and the user's bench,
; apps/demos/robots/brains.inc. One put in the game sends that it takes the
; place of to the bench, so none is lost
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/robots/brains.inc")
(import "apps/demos/robots/looks.inc")

(defun brains-had ()
	; (brains-had) -> (kept ...)
	;all there are to be had
	(brains-offered (brains-game) (brains-bench +brains_bench)))

(defun brain-words (kept n from)
	; (brain-words kept n from) -> words
	;a brain's row: which it is, whose, its turns, its exam and who it is from
	(enum-bind +kept kept who learnt worth)
	(list (ifn n "") "" (first (elem-get +crew_frames who)) (ifn learnt "") (if worth (tenths (/ worth 100)) "")
		(ifn (elem-get kept +kept_from) from)))

(defun brains-table (rows kepts pick from numbered)
	; (brains-table rows kepts pick from numbered)
	;a table of them, that picked lit, the rest of its rows bare
	(each (lambda (row)
			(defq n (!) cells (row-cells row) kept (if (< n (length kepts)) (elem-get kepts n)))
			(def row :ink +row_in)
			(if kept
				(drivers-row row cells pick n (brain-words kept (if numbered (inc n)) from) (look-argb (elem-get kept +kept_who)))
				(drivers-row row cells :nil n (map (const (lambda (&ignore) "")) +brain_cols) :nil)))
		rows))

(defun brains-show ()
	; (brains-show)
	(defq had (brains-had))
	(setq brain_pick (pick-held brain_pick (min +brain_rows (length had))))
	(brains-table *squad_rows* (brains-game) squad_pick "the game" :nil)
	(brains-table *brain_rows* had brain_pick "your bench" :t))

(defun brain-picked ()
	; (brain-picked) -> :nil | kept
	(and brain_pick (< brain_pick (length (defq had (brains-had)))) (elem-get had brain_pick)))

(defun brain-name (kept)
	; (brain-name kept) -> str
	(first (elem-get +crew_frames (elem-get kept +kept_who))))

(defun brains-keep ()
	; (brains-keep)
	;a copy of the one picked of the squad put on the bench: it is there to be
	;had once the game has another
	(when (defq kept (if squad_pick (elem-get (brains-game) squad_pick)))
		(setq brains_words (cat ", " (brain-name kept) (if (brain-bench kept +brains_bench) "'s kept on the bench" "'s is on the bench already"))))
	(brains-show))

(defun brains-use ()
	; (brains-use)
	;the one picked of those to be had put in the game
	(when (defq kept (brain-picked))
		(brain-use kept +brains_bench)
		(setq squad_pick (elem-get kept +kept_who) brains_words (cat ", " (brain-name kept) " has it when Robots is next started")))
	(brains-show))

(defun brains-best ()
	; (brains-best)
	;each of the crew given the best there is for it, if its own was worth less
	(defq better (brains-better (brains-game) (brains-had)))
	(each (# (brain-use %0 +brains_bench)) better)
	(setq brains_words (if (empty? better) ", none better than the squad has"
		(cat ", " (join (map (const brain-name) better) " ") " have better when Robots is next started")))
	(brains-show))

(defun brains-drop ()
	; (brains-drop)
	;the one picked of those to be had deleted, its file
	(when (defq kept (brain-picked))
		(pii-remove (elem-get kept +kept_file))
		(setq brains_words (cat ", one of " (brain-name kept) "'s deleted")))
	(brains-show))
