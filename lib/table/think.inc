;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A move thought of by many: a farm of children, each with all the rules of
; its game, and one table of what is known that all of them share, in the
; memory of this machine.
;
; Each looks at the whole of the position, half of them as deep as is wanted
; next and the rest one deeper, and what one finds the others meet in the
; table. The first moves dealt out among them was tried with Chess, 2026-12-31:
; each then has to prove its own bad with no best line to prove it by, and
; twelve took 4.2 s to get where one alone was in 1.5. By the table twelve are
; 5.6 times as quick as one, each on a node of its own.
;
; The answer is the best move of the deepest that is done, so there is one at
; any time after the first, and the longer it is let think the better.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/jobs.inc")
(import "class/buf/lisp.inc")

(structure +think_job +job_size
	;the keys of the table, and of the word all may see of how far it has got
	(long table word)
	;which position begun it is of, as a farm let go of may yet answer, and each numbers its jobs alike
	(int power deep asked)
	(offset state))

(structure +thought +job_reply_size
	(long nodes best)
	;how deep is 0 if it was left off
	(int worth deep asked))

;how deep is done, so what is no deeper is left off
(structure +think_word 0
	(int done))

;module
(env-push)

(defq
	;the deepest there is any use in, and the most children
	+think_deepest 60 +think_most 16
	;how long a child has for a job, to begin with, before it is taken to have gone
	+think_patience (* 60 +second)
	;what is worth a win less fewer than these is one that is seen
	+think_mates 1000
	;deeper than any, so all is left off
	+think_over 1000)

(defclass Table-farm (child most patience task_mbox reply_mbox) :nil
	; (Table-farm child most patience task_mbox reply_mbox) -> farm
	;what any who think of a move by a farm are: no more than so many children of a file, each on a node of its own
	;and off this one, if there are others, and how long one has for a job. The farm is there only while there is
	;something to think of
	(def this :child child :most most :patience patience :task_mbox task_mbox :reply_mbox reply_mbox :jobs :nil)

	(defmethod :farm_open ()
		; (. farm :farm_open) -> num
		;the children made, if they are not there, and how many there are
		(defq many (max 1 (min (get :most this) (dec (length (lisp-nodes :t))))))
		(unless (get :jobs this)
			(def this :jobs (Jobs (get :child this) (get :task_mbox this) (get :reply_mbox this) (list many) :t)))
		many)

	(defmethod :farm_close ()
		; (. farm :farm_close)
		(when (get :jobs this)
			(. (get :jobs this) :close)
			(def this :jobs :nil)))

	(defmethod :launched (msg)
		; (. farm :launched msg) -> farm
		(if (get :jobs this) (. (get :jobs this) :launched msg))
		this)

	(defmethod :refresh ()
		; (. farm :refresh) -> farm
		(if (get :jobs this) (. (get :jobs this) :refresh (get :patience this)))
		this))

(defclass Table-think (child table power mate task_mbox reply_mbox &optional most) (Table-farm child (ifn most +think_most) +think_patience task_mbox reply_mbox)
	; (Table-think child table power mate task_mbox reply_mbox [most]) -> think
	;those who think of a move, so many of them at the most, each a child of that file, (table-thinks). What they
	;know is kept from move to move in the table, a buf all have, that has room for 2 to power positions. A win
	;is worth mate, less how many moves off it is
	(def this :power power :mate mate :table table :word (buf +think_word_size) :age 0 :asked 0
		:best 0 :worth 0 :deep 0 :nodes 0)
	(unless (and (get :table this) (get :word this)) (throw "No shared memory to think with !" power))

	(defmethod :job ()
		; (. think :job) -> job
		;the next to be done: half of them as deep as is wanted next, the rest one deeper
		(raise :given :many :deep :asked :table :word :state :power)
		(def this :given (++ given))
		(cat (setf-> (str-alloc +think_job_size)
				(+think_job_table (buf-key table)) (+think_job_word (buf-key word)) (+think_job_power power) (+think_job_asked asked)
				(+think_job_deep (min +think_deepest (+ deep (if (> (* given 2) (inc many)) 2 1)))))
			state))

	(defmethod :state_of (mind)
		; (. think :state_of mind) -> str
		;all of a position a child is to know, a game's own
		"")

	(defmethod :begin (mind)
		; (. think :begin mind) -> think
		;a position begun to be thought of, that a mind has
		(. this :stop)
		(def this :age (logand (inc (get :age this)) 0x1f) :asked (inc (get :asked this)))
		(defq many (. this :farm_open))
		(def this :state (. this :state_of mind) :many many :given 0 :best 0 :worth 0 :deep 0 :nodes 0)
		(buf-set (get :word this) +think_word_done +type_int 0)
		(. (get :jobs this) :add (map! (lambda () (. this :job)) '() 0 many))
		this)

	(defmethod :heard (msg)
		; (. think :heard msg) -> :t | :nil
		;what came to the reply mailbox, :t if the best is known deeper by it
		(defq jobs (get :jobs this) better :nil)
		;a child that says it is going says only that, and the farm is to know
		(when (and jobs (or (< (length msg) +thought_size) (= (getf msg +thought_asked) (get :asked this))))
			(when (and (>= (length msg) +thought_size) (. jobs :job msg))
				(bind '(nodes worth deep best) (getf-> msg +thought_nodes +thought_worth +thought_deep +thought_best))
				(def this :nodes (+ (get :nodes this) nodes))
				(when (> deep (get :deep this))
					(setq better :t)
					(def this :deep deep :worth worth :best best :given 0)
					(buf-set (get :word this) +think_word_done +type_int deep))
				(unless (. this :known?) (. jobs :add (list (. this :job)))))
			(. jobs :answered msg))
		better)

	(defmethod :known? ()
		; (. think :known?) -> :t | :nil
		;there is no more to be had by going on: a mate is seen to its end, or it is as deep as it goes
		(defq off (- (get :mate this) (abs (get :worth this))))
		(or (>= (get :deep this) +think_deepest) (and (< off +think_mates) (> (get :deep this) off))))

	(defmethod :stop ()
		; (. think :stop) -> think
		;left off, its best is what it is. The farm goes, as the work of it is done
		(if (get :jobs this) (buf-set (get :word this) +think_word_done +type_int +think_over))
		(. this :farm_close)
		this))

(defq table_key 0 table :nil word_key 0 word :nil)

(defun table-thinks (msg mbox made think)
	; (table-thinks msg mbox lambda lambda)
	;a child's job: (made power [key]) is the table of a key, or one of its own, :nil if there is none of that key,
	;on another machine; and (think state deep) looks so deep and gives (done nodes worth best), asking
	;(table-think-on? mbox deep) now and then if it is to go on
	(bind '(key_table key_word power deep asked) (getf-> msg +think_job_table +think_job_word +think_job_power +think_job_deep +think_job_asked))
	(unless (= key_table table_key)
		(setq table_key key_table table (ifn (made power key_table) (made power))))
	(unless (= key_word word_key)
		(setq word_key key_word word (buf +think_word_size key_word)))
	(bind '(done nodes worth best) (think (slice msg +think_job_state -1) deep))
	(mail-send (getf msg +job_reply)
		(setf-> (str-alloc +thought_size)
			(+job_reply_key (getf msg +job_key)) (+thought_asked asked) (+thought_nodes nodes)
			(+thought_worth (if done worth 0)) (+thought_deep (if done deep 0)) (+thought_best best))))

(defun table-think-on? (mbox deep)
	; (table-think-on? mbox deep) -> :t | :nil
	;others have their turn, and then: has a child any more to do here, or is it told to leave off, or has another
	;been as deep
	(task-slice)
	(nor (mail-waiting? mbox) (and word (<= deep (buf-get word +think_word_done +type_int)))))

;module
(export-symbols '(table_key table word_key word table-thinks table-think-on?))
(export-classes '(Table-farm Table-think))
(env-pop)
