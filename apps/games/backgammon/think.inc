;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon, who thinks of the machine's moves, as lib/table/game.inc has (:thinker),
; by ./mind.inc. All that may be done is put in order by what the network says of it at
; once. By how hard it is to be that is all, or the first few of them are looked into, by
; every throw the other may have next, and then the best of those by every one after
; that too. Each is a job of a farm of children, ./thinker.lisp, so the app waits on none,
; and there is a best at any time.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/think.inc")
(import "lib/collections/tree.inc")
(import "./mind.inc")
(import "./train.inc")
(import "./match.inc")

(defq +think_child (cat (path-to-file) "thinker.lisp") +think_net (cat (path-to-file) "data/mind.tre")
	;how many are looked into, by how far
	+think_looks ''(8 4) +think_children 8 +think_wait (* 20 +second))

(defun mind-net ()
	; (mind-net) -> net
	;the network that was kept
	(game-net (tree-load (file-stream +think_net))))

(defclass Think (task_mbox reply_mbox) (Table-farm +think_child +think_children +think_wait task_mbox reply_mbox)
	; (Think task_mbox reply_mbox) -> think
	(def this :net (mind-net) :asked 0 :deep 0 :best 0 :over :t)

	(defmethod :begin (mind)
		; (. think :begin mind) -> think
		;a match's :mind, and as hard as level of the app's vars is
		(. this :stop)
		(bind '(black white_men black_men dice &ignore) mind)
		(defq ours (if black black_men white_men) theirs (if black white_men black_men))
		(def this :hard level :black black :ranked (men-ranked (get :net this) (men-plays ours theirs dice) (first +think_looks)) :looked 0)
		(. this :next (get :ranked this)))

	(defmethod :next (ranked)
		; (. think :next ((worth play) ...)) -> think
		;as good as is known, and looked into further if it is to be
		(raise :hard :looked)
		(defq play (second (first ranked)))
		(def this :best (gone-by (get :black this) (elem-get play +play_at) (elem-get play +play_die)) :deep (inc looked) :over (or (= looked hard) (= (length ranked) 1)))
		(unless (get :over this)
			(def this :ranked (slice ranked 0 (min (length ranked) (elem-get +think_looks looked))) :got (list) :looked (inc looked) :asked (+ (get :asked this) 100))
			(. this :farm_open)
			(. (get :jobs this) :add (map (lambda ((& (ours theirs &ignore)))
				(defq out (string-stream (cat "")))
				(tree-save out (list (+ (get :asked this) (!)) ours theirs (if (> looked 0) :t)))
				(cat (str-alloc +job_size) (str out))) (get :ranked this))))
		this)

	(defmethod :heard (msg)
		; (. think :heard msg) -> :t | :nil
		;what came from a child, :t if what is best is known better by it
		(defq more :nil)
		(when (get :jobs this)
			(when (> (length msg) +job_reply_size)
				(bind '(num worth) (tree-load (string-stream (slice msg +job_reply_size -1))))
				(defq at (- num (get :asked this)))
				(when (and (<= 0 at (dec (length (get :ranked this)))) (notany (# (= (first %0) at)) (get :got this)))
					(push (get :got this) (list at worth))
					(setq more (= (length (get :got this)) (length (get :ranked this))))))
			(. (get :jobs this) :answered msg)
			(if more (. this :next (sort (map (lambda ((at worth)) (list worth (second (elem-get (get :ranked this) at)))) (get :got this))
				(# (if (> (first %0) (first %1)) -1 1))))))
		more)

	(defmethod :known? ()
		; (. think :known?) -> :t | :nil
		(get :over this))

	(defmethod :stop ()
		; (. think :stop) -> think
		(. this :farm_close)
		(def this :deep 0 :over :t)
		this))
