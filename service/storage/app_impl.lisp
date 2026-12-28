;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Storage, the service
;
; It keeps one store, lib/fs/store.inc, and does what it is asked of
; it by mail, service/storage/app.inc. One of a name for a system, @Storage
; if it is not given another. It is a member of the store, and is known to
; the other members by the name of their group, *Storage, with the store's
; id and its own after it.
;
; The first mail it has says what it is to keep, a line each, a word and
; what it is: ready, who to tell when it is; image, the file of the host
; the store is in; name; and, if they are given, size, how big to make a
; store where there is none, id, block, force, group, member, tick, grace,
; (storage-start).
;
; It does each thing asked before it looks at the next, so a write is all
; done or not begun as far as any other asker can see. What has come is
; done by its kind, (asked-kind), what an asker waits on to read first,
; and its own work, the plan, when nothing is asked. And it only ever
; answers. It asks nothing of another member and waits: two services that
; did, each of the other, would wait for ever. What a member has to ask of
; the others, to compare notes and to fetch its share, its tender asks,
; ./tender.lisp, a task of its own that this starts. Gophers are run by
; another, ./gopher.lisp, that it starts too: a gopher sent to this member,
; by an app or by another member, is passed to that as it comes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./app.inc")

(defq +share_most 64)

(defun names-of (text)
	;names sent one after another, 32 bytes each. Only whole ones: what is
	;left over, as a peer that is not of this build may send, is no name
	(map! (lambda () (defq at (<< (!) 5)) (slice text at (+ at 32))) '() 0 (>> (length text) 5)))

(defun said (result)
	;what a write came to, as it is sent back
	(bind '(what val) result)
	(case what
		((:ok :stale) (cat (if (eql what :ok) "ok" "stale") +storage_lf (if val (store-entry-line val) "")))
		;no more of them than a block of a manifest has, so no answer is
		;ever the whole of a big object
		(:missing (join (cat (list "missing") (map! (const hex-encode) (list val) 0 (min (length val) +store_manifest_names))) +storage_lf))
		(:full "full")
		(:t "none")))

(defun wrote (kind result path)
	;a write, recorded, and what it came to as it is sent back
	(bind '(what val) result)
	(storage-record recorder member (if (eql what :ok) kind (cat kind "-" (rest (str what))))
		(if (and (eql what :ok) val)
			(cat (storage-record-name (elem-get val +store_entry_hash)) " " (str (elem-get val +store_entry_bytes)) " " path)
			path))
	(said result))

(defun from-of (text)
	;what a path was said to be: ? not said, - none
	(cond ((eql text "?") :nil) ((eql text "-") "") ((hex-decode text))))

(defun info-text (store)
	(bind '(objects blocks free) (store-info store))
	(join (cat (list (cat "id " (get :id store)) (cat "member " (get :member store))
				(cat "members " (join (store-members store) " "))
				(cat "block_size " (str (get :block_size store))) (cat "copies " (str (get :copies store)))
				(cat "objects " (str objects)) (cat "blocks " (str blocks)) (cat "free " (str free)))
			;a line a prefix this member has pinned, as one may have spaces in it
			(map (# (cat "pin " %0)) (get :pins store)))
		+storage_lf))

;how long what was learnt from another member may wait to be written
(defq +dirty_most (* 2 +second))

;a run of block puts is one writing of the volume, ended by anything else
;asked, or by nothing asked for this long
(defq +batch_quiet 100000)

;how long the plan of what this member is to keep is worked on at a
;time, between the things asked: a big store's is seconds of work
(defq +plan_slice 2000)

;how long one of any kind may wait while those of a kind before it go
(defq +wait_most 20000)

(defun asked-kind (type)
	;what an asker waits on to read is done first, then what is written,
	;then what the members and the tender ask of each other
	(case type
		((+storage_type_info +storage_type_stat +storage_type_list +storage_type_has
				+storage_type_block_get +storage_type_where +storage_type_pinned +storage_type_pins_missing)
			0)
		((+storage_type_state +storage_type_entries +storage_type_merge +storage_type_share
				+storage_type_walk +storage_type_peers +storage_type_members)
			2)
		(:t 1)))

(defun asked-next (select queues stamps heads)
	; (asked-next select queues stamps heads) -> :nil | msg
	;what has come, each put after those of its kind with when it came, and
	;the first of the first kind there is, unless one of any kind has
	;waited too long: then the one that has waited longest. Each kind's is
	;taken from where its head is, and let go of all at once when all of
	;it is taken
	(defq main (first select) box (list main) msg :nil)
	(while (mail-poll box)
		(setq msg (mail-read main))
		(cond
			;a stop to its open that came as it was up, (storage-start), is
			;no request and is let go
			((< (length msg) +storage_rpc_size) (setq msg :nil))
			;one alone, with none of any kind before it, is the next as it is
			((and (not (mail-poll box)) (every (const empty?) queues)))
			(:t (defq kind (asked-kind (getf msg +storage_rpc_type)))
				(push (elem-get queues kind) msg)
				(push (elem-get stamps kind) (pii-time))
				(setq msg :nil))))
	(cond
		(msg)
		(:t (defq now (pii-time) at :nil)
			(each! (lambda (queue stamp head)
					(and (< head (length queue)) (> (- now (elem-get stamp head)) +wait_most)
						(or (not at) (< (elem-get stamp head) (elem-get (elem-get stamps at) (elem-get heads at))))
						(setq at (!))))
				(list queues stamps heads))
			(when (setq at (ifn at (some! (# (if (< %1 (length %0)) (!))) (list queues heads))))
				(defq queue (elem-get queues at) head (elem-get heads at) msg (elem-get queue head))
				(cond
					((= (inc head) (length queue)) (clear queue) (clear (elem-get stamps at)) (elem-set heads at 0))
					((elem-set heads at (inc head))))
				msg))))

(defun notes-text (store at)
	;what one member tells another: where its count of changes is now,
	;who the members are, and its path map, or what of it is not as it was
	;at the count it is given, one it gave before
	(join (cat (list (cat "at " (store-at store))
				(cat "members " (join (get :members store) " ")) (cat "retired " (join (get :retired store) " ")))
			;what each member has pinned, all of it each time, it is little
			(map (# (cat "pinned " %0)) (store-pinned-lines store))
			(map (const store-entry-line) (store-since store at))) +storage_lf))

(defun notes-take (store text)
	;what another member told, taken in. How many paths are not as they were
	(defq lines (split text +storage_lf) entries (list) pinned (list))
	(each (lambda (line)
			(cond
				((starts-with "at " line))
				((starts-with "pinned " line) (push pinned (slice line 7 -1)))
				((starts-with "members" line) (store-join store (rest (split line " ")) :nil :t))
				((starts-with "retired" line) (store-join store (list) (rest (split line " ")) :t))
				((defq entry (store-entry-read line)) (push entries entry))))
		lines)
	;not written to the volume now: it is when there is a moment, below
	(defq pins (if (store-pinned-take store pinned :t) 1 0) changed (store-meet store entries :t))
	(each (lambda (entry)
			(storage-record recorder member (if (elem-get entry +store_entry_deleted) "learnt-delete" "learnt")
				(cat (storage-record-name (elem-get entry +store_entry_hash)) " " (elem-get entry +store_entry_writer) " " (first entry))))
		changed)
	(+ pins (length changed)))

;work the service does as its own, a slice at a time when nothing is
;asked, and answers when it is done: a sweep, a check of the blocks, a
;check of the volume. What it is called, what begins, steps and ends it,
;what is said of what it ends with, who asked for the one under way, and
;who for one after it with what they asked, and if those after are each
;one of their own, not one for them all
(enums +work 0
	(enum name begin step end said askers next each))

;the works there are, their places in the list of them
(enums +works 0
	(enum sweep check volume snapshot))

(defun work-new (name begin step end said &optional each)
	; (work-new name begin step end said [each]) -> work
	; (begin store opt) (step store until) -> :t | :nil, (end store) -> any
	; (said any) -> str
	(list name begin step end said (list) (list) each))

(defun work-ask (work store reply opt)
	;asked for: begun, or if one is under way, the next, which sees things
	;as they are then. opt is what one is asked to do, a mend
	(cond
		((nempty? (elem-get work +work_askers)) (push (elem-get work +work_next) (list reply opt)))
		(:t ((elem-get work +work_begin) store opt) (push (elem-get work +work_askers) reply))))

(defun work-done (work store)
	; (work-done work store) -> str
	;one is over, those who asked for it told what it ended with
	(defq said ((elem-get work +work_said) ((elem-get work +work_end) store)))
	(each (# (mail-send %0 said)) (elem-get work +work_askers))
	(elem-set work +work_askers (list))
	said)

(defun work-step (work store)
	; (work-step work store) -> :nil | str
	;a slice of one under way, and when it is done, what was said. One that
	;throws is over, with what it found so far, and so is one of a store
	;resized meanwhile, the new store has none. Those who asked while it was
	;under way are the next, asked for opt if any of them asked for it
	(unless (catch ((elem-get work +work_step) store (+ (pii-time) +plan_slice))
			(progn (prin "Storage: " (elem-get work +work_name) ", " (slice (defq said_ (str %0)) 0 (min 200 (length said_)))) (print) :nil))
		(defq said (work-done work store) next (elem-get work +work_next))
		(cond
			((empty? next))
			;each its own, in the order asked
			((elem-get work +work_each)
				(elem-set work +work_next (rest next))
				((elem-get work +work_begin) store (second (first next)))
				(elem-set work +work_askers (list (first (first next)))))
			(:t (elem-set work +work_next (list))
				((elem-get work +work_begin) store (some (const second) next))
				(elem-set work +work_askers (map (const first) next))))
		said))

(defun work-stop (work store)
	;the service stops: one under way is over, and those who asked for it
	;and for the next told what it found so far
	(defq said (work-done work store))
	(each (# (mail-send (first %0) said)) (elem-get work +work_next)))

(defun child-run (said)
	;what it is to keep
	(defq opts (Emap))
	(each (lambda (line)
			(if (defq at (find " " line)) (. opts :insert (sym (cat ":" (slice line 0 at))) (slice line (inc at) -1))))
		(split said +storage_lf))
	(bind '(ready image name size id block force group member tick grace copies)
		(gather opts :ready :image :name :size :id :block :force :group :member :tick :grace :copies))
	(defq ready (hex-decode ready) size (if size (str-to-num size) 0) block (if block (str-to-num block) 0)
		id (ifn id "store") name (ifn name +storage_name) group (ifn group +storage_group)
		member (ifn member (hex-encode (system-id)))
		;the store that is there. One that can not be read, a file cut
		;short, is no store, and not the end of the service. Nobody knows
		;this mailbox but its starter till it is up, so mail to it while it
		;opens is to stop: a big store's open is a minute or more, given
		;up, not finished, for a store it is to hand over
		store (if (/= (age image) 0) (catch (store-open image member (# (not (mail-poll (list (task-mbox)))))) :bad))
		store (if (find store '(:bad :stopped)) :nil store))
	;or a new one, where there is nothing. Where there is something that
	;is no store, only if it was said to
	(and (not store) (> size 0) (or (= (age image) 0) force)
		;the volume has the store's id as its label, as much of it as a label holds
		(store-make image size id member (if (> block 0) block) (slice id 0 (min 11 (length id)))
			(if copies (str-to-num copies)))
		(setq store (store-open image member)))
	(cond
		((or (not store) (nempty? (mail-enquire (cat name ","))))
			(mail-send ready "no"))
		(:t (defq service (mail-declare (task-mbox) name "Storage Service 0.2")
				;how the members of a store find each other, whatever machine they are on
				known (mail-declare (task-mbox) group (cat (get :id store) " " member))
				running :t cut (list) peers (list) recorder (storage-record-new) batch :nil stopped :nil
				;its own work, in the order it is done, +works
				works (list
					(work-new "sweep" (lambda (store &ignore) (store-sweep-begin store)) (const store-sweep-step) (const store-sweep-end)
						(# (str (ifn %0 0))))
					(work-new "check" (const store-check-begin) (const store-check-step) (const store-check-end)
						(# (join (map (const hex-encode) (ifn %0 '())) +storage_lf)))
					(work-new "volume check" (# (exfat-check-begin (get :vol %0) %1)) (# (exfat-check-step (get :vol %0) %1))
						(# (exfat-check-end (get :vol %0))) (# (join (ifn %0 '()) +storage_lf)))
					;a snapshot, a restore of one, or its drop, each its own: what
					;it set is told, and its tender is to tell the others now
					(work-new "snapshot" (lambda (store (kind name prefix)) (store-snap-begin store kind name prefix))
						(const store-snap-step) (const store-snap-end)
						(lambda (got)
							(cond
								((and got (third got))
									(bind '(kind name value) got)
									(storage-record recorder member (cond ((eql kind :snapshot) "snapshot") ((eql kind :restore) "restore") ("snapshot-drop"))
										(cat (str (if (list? value) (first value) value)) " " name))
									(if (task-started? tender) (mail-send tender "kick"))
									(if (list? value) (join (map (const str) value) " ") (str value)))
								((and got (eql (first got) :drop)) "0")
								(""))) :t))
				tender (open-child "service/storage/tender.lisp" +kn_call_pin)
				runner (open-child "service/storage/gopher.lisp" +kn_call_pin))
			(if (task-started? runner) (mail-send runner (hex-encode (task-mbox))))
			(if (task-started? tender)
				(mail-send tender (join (list (hex-encode (task-mbox)) group (ifn tick (str +storage_tick))
							(ifn grace (str +storage_grace))) +storage_lf)))
			(mail-send ready "ok")
			;what is asked, as it comes, and a timer: its own work is done
			;when nothing is asked, the timer says when that waits on time
			(defq select (task-mboxes 2) timed :nil batch_at 0 queues (list (list) (list) (list))
				stamps (list (nums) (nums) (nums)) heads (nums 0 0 0) msg :nil)
			(while running
				(until (setq msg (asked-next select queues stamps heads))
					(cond
						;a run of block puts is one writing of the volume, so
						;what they are goes to the device together, the blocks
						;next to each other and their folder once: a flash stick
						;is slow at many small writes. Anything else asked ends
						;it first, so a path is set only to blocks that are on
						;the device, and so does nothing asked for a moment
						((and batch (>= (- (pii-time) batch_at) +batch_quiet))
							(setq batch (progn (exfat-end batch) :nil)))
						;what was learnt from other members and is not written yet
						;one under way first: what is written after it began is
						;in the one after
						((and (get :dirty store) (not (store-save-busy? store))) (store-save-begin store))
						;a save of the path map, a slice at a time, as the plan is.
						;One that throws is given up, and made anew later
						((store-save-busy? store)
							(task-band :app)
							(catch (store-save-step store (+ (pii-time) +plan_slice))
								(progn (prin "Storage: save, " (slice (defq said_ (str %0)) 0 (min 200 (length said_)))) (print)
									(def store :save :nil) :t))
							(task-breathe)
							(task-band :bot))
						;a sweep, a check of the blocks or of the volume, a slice at
						;a time, as the plan is, with the apps of the node
						((defq work (some (# (if (nempty? (elem-get %0 +work_askers)) %0)) works))
							(task-band :app)
							(and (defq said (work-step work store)) (eql (elem-get work +work_name) "sweep")
								(storage-record recorder member "sweep" said))
							(task-breathe)
							(task-band :bot))
						;the plan is worked on a slice at a time, with the apps
						;of the node, not before them. One that throws is let go
						;of, and made anew when next asked
						((store-plan-busy? store)
							(task-band :app)
							(catch (store-plan-step store (+ (pii-time) +plan_slice))
								(progn (prin "Storage: plan, " (slice (defq said_ (str %0)) 0 (min 200 (length said_)))) (print)
									(store-plan-forget store) :t))
							(task-breathe)
							(task-band :bot))
						;nothing to do but wait, for what is asked, or for the end
						;of a run of block puts
						(:t (when (and batch (not timed))
								(mail-timeout (second select) (max 1 (- (+ batch_at +batch_quiet) (pii-time))) 0)
								(setq timed :t))
							(when (= (mail-select select) 1)
								(mail-read (second select))
								(setq timed :nil)))))
				(defq reply (getf msg +storage_rpc_reply_id)
					type (getf msg +storage_rpc_type) body (slice msg +storage_rpc_size -1))
				(cond
					((= type +storage_type_block_put)
						(unless batch (setq batch (exfat-begin (get :vol store))))
						(setq batch_at (pii-time)))
					(batch (setq batch (progn (exfat-end batch) :nil))))
				;a thing asked that throws is said to have, and the service goes on
				(defq answer (catch (case type
							(+storage_type_info (info-text store))
							(+storage_type_stat
								;with a ? before the path, what it is though it be deleted
								(defq entry (if (starts-with "?" body) (store-find store (rest body)) (store-stat store body)))
								(if entry (store-entry-line entry) ""))
							(+storage_type_list
								(join (map (const store-entry-line) (store-list store body)) +storage_lf))
							(+storage_type_has
								(apply (const cat) (cat (list "")
										(map (# (if (store-block-has? store %0) "1" "0")) (names-of body)))))
							(+storage_type_block_put
								;new here if there are more kept after: the block is hashed the once
								(defq had (get :blocks store) got (store-block-put store body))
								(and got (> (get :blocks store) had)
									(storage-record recorder member "block+" (storage-record-name got)))
								(ifn got ""))
							(+storage_type_block_get
								(defq got (store-block-get store body))
								(if got (storage-record recorder member "block>" (storage-record-name body)))
								(ifn got ""))
							(+storage_type_block_drop
								(cond
									((store-block-drop store body)
										(storage-record recorder member "block-" (storage-record-name body))
										"1")
									("0")))
							(+storage_type_commit
								;the name of the top of its manifest, whose blocks are
								;all here, as the object's are, (store-commit-root)
								(bind '(from byte_count path top) (split body +storage_lf))
								(defq got (store-commit-root store path (hex-decode (ifn top "")) (from-of from)))
								;what an object is made of, so a recording can draw it
								(and (eql (first got) :ok) (second got) (storage-recording? recorder)
									(storage-record recorder member "object" (cat (storage-record-name (elem-get (second got) +store_entry_hash)) " "
											(join (map (const storage-record-name) (second (store-manifest store (elem-get (second got) +store_entry_hash)))) " "))))
								(defq result (wrote "set" got path))
								;its tender is to tell the others, now and not at its next look
								(if (task-started? tender) (mail-send tender "kick"))
								result)
							(+storage_type_delete
								(defq at (find +storage_lf body)
									result (wrote "delete" (store-delete store (slice body (inc at) -1) (from-of (slice body 0 at))) (slice body (inc at) -1)))
								(if (task-started? tender) (mail-send tender "kick"))
								result)
							(+storage_type_rename
								(bind '(was from to) (split body +storage_lf))
								(defq got (store-rename store from to (from-of was)) result (wrote "set" got to))
								(if (eql (first got) :ok) (storage-record recorder member "delete" from))
								(if (task-started? tender) (mail-send tender "kick"))
								result)
							(+storage_type_copies
								(defq at (find +storage_lf body)
									result (wrote "copies" (store-copies store (slice body (inc at) -1) (str-to-num (slice body 0 at))) (slice body (inc at) -1)))
								(if (task-started? tender) (mail-send tender "kick"))
								result)
							(+storage_type_pin
								(storage-record recorder member "pin" body)
								(store-pin store (rest body) (eql (first body) "-"))
								(join (get :pins store) +storage_lf))
							(+storage_type_pins_missing (join (store-pins-missing store) +storage_lf))
							(+storage_type_pinned (join (store-pinned-by store body) " "))
							(+storage_type_sweep
								;answered when it is done, it is done when nothing else
								;is asked. One asked while another is under way waits
								;for the next: what was deleted since is let go of too
								(work-ask (elem-get works +works_sweep) store reply :nil)
								:nil)
							(+storage_type_check
								;its blocks, or the volume it is on, mended if asked,
								;answered when it is done, as a sweep is
								(if (starts-with "volume" body)
									(work-ask (elem-get works +works_volume) store reply (eql body "volume mend"))
									(work-ask (elem-get works +works_check) store reply (eql body "mend")))
								:nil)
							(+storage_type_walk
								;a gopher. The task that runs them here is given it, with
								;who is to be answered: who asked, or the member that
								;sent it on, who is told it got here
								(storage-record recorder member "gopher-in")
								(if (task-started? runner)
									(mail-send runner (cat (hex-encode reply) +storage_lf body)))
								:nil)
							(+storage_type_state
								(join (list (cat "member " member) (cat "store " (get :id store))
										(cat "digest " (hex-encode (store-digest store)))
										(cat "members " (join (store-members store) " "))
										(cat "retired " (join (get :retired store) " "))
										(cat "cut " (join cut " "))
										(cat "tender " (if (task-started? tender) (hex-encode tender) "")))
									+storage_lf))
							(+storage_type_entries (notes-text store body))
							(+storage_type_merge (str (notes-take store body)))
							(+storage_type_share
								;its share among the members that are there: what it wants,
								;a line of -, and what it has that is others' to keep, each
								;with who they are. No more than so many at a time. Nothing
								;till there is a plan for them, it is made when nothing
								;else is asked, and none of what is others' while what was
								;set is still to be added to it: then a first line of ?,
								;there is more to come, to be asked again
								(defq got (store-share-now store (split body " ") (+ (pii-time) +plan_slice) +share_most))
								(bind '(wants extras) (ifn got (list (list) (list))))
								(join (cat (if (or (not got) (get :plan_adds store)) (list "?") (list))
										(map! (const hex-encode) (list wants) 0 (min +share_most (length wants)))
										(list "-")
										(map! (lambda ((hash holders)) (join (cat (list (hex-encode hash)) holders) " ")) (list extras) 0 (min +share_most (length extras))))
									+storage_lf))
							(+storage_type_where
								;the other members a block may be had from, in the block's
								;own order: those that are to keep it are the first of
								;them, however many its object says that is
								(defq among (cat (list member) (map (const first) peers))
									order (store-holders store body among (length among)))
								(join (map (const second) (sort (cat peers)
											(# (- (ifn (find (first %0) order) 99) (ifn (find (first %1) order) 99))))) +storage_lf))
							(+storage_type_peers
								;its tender says who is there: member and where, a line each
								(if (nempty? body)
									(setq peers (map (# (split %0 " ")) (filter (const nempty?) (split body +storage_lf)))))
								(if (eql body "-") (setq peers (list)))
								(join (map (# (join %0 " ")) peers) +storage_lf))
							(+storage_type_members
								(if (nempty? body) (storage-record recorder member "members" body))
								(cond
									((starts-with "+" body) (store-join store (list (rest body))))
									((starts-with "-" body) (store-join store (list) (list (rest body)))))
								(join (store-members store) " "))
							(+storage_type_cut
								(storage-record recorder member "cut" body)
								(setq cut (split body " ")) "ok")
							(+storage_type_snapshot
								;answered when it is done, as a sweep is, each its own
								(defq at (find +storage_lf body))
								(work-ask (elem-get works +works_snapshot) store reply (list :snapshot (slice body 0 at) (slice body (inc at) -1)))
								:nil)
							(+storage_type_restore
								(defq at (find +storage_lf body))
								(work-ask (elem-get works +works_snapshot) store reply (list :restore (slice body 0 at) (slice body (inc at) -1)))
								:nil)
							(+storage_type_snapshot_drop
								(work-ask (elem-get works +works_snapshot) store reply (list :drop body ""))
								:nil)
							(+storage_type_resize
								;a copy of the store on a volume of that size, beside this one,
								;and then that is the store: the old file is gone, and the
								;machine whose member this is starts it from the new
								(defq megabytes (str-to-num body) moved_to (storage-resized-name image megabytes))
								;a copy of all of it is long work, not an answer: done in the
								;apps' band, with the apps of the node, not before them, a
								;bot gives them a moment only every 20ms
								(task-band :app)
								(defq resized (cond
										((or (<= megabytes 0) (eql moved_to image)) "")
										((defq moved (store-resize store moved_to (* megabytes 1048576)))
											(when (defq said (storage-member))
												(when (eql (. said :find :image) image)
													(storage-member-save moved_to megabytes (. said :find :id) (. said :find :copies)
														:nil (. said :find :travels))))
											(storage-unclaim image)
											(pii-remove image)
											(setq store moved image moved_to)
											(storage-claim image)
											(storage-record recorder member "resize" (cat (str megabytes) " " image))
											image)
										(:t (pii-remove moved_to) "")))
								(task-band :bot)
								resized)
							(+storage_type_record
								;told to the tender and the gophers too, each says what it does
								(storage-record-to recorder body)
								(if (task-started? tender) (mail-send tender (cat "record " body)))
								(if (task-started? runner) (mail-send runner (cat "record " body)))
								"ok")
							(+storage_type_stop
								;answered once the volume is closed, so a caller may
								;remove it then: Windows removes no file that is open
								(setq running :nil stopped reply) :nil)
							(:t "error"))
						(progn (prin "Storage: " (slice (defq said_ (str %0)) 0 (min 200 (length said_)))) (print) "error")))
				(if answer (mail-send reply answer))
				(storage-record-send recorder)
				;and the apps of the node have a turn, if it has been at it a while
				(task-breathe)
				;what was learnt from other members and is not written yet, is,
				;when nothing else is asked, above, or it has waited long enough
				(and (defq dirty (get :dirty store)) (> (- (pii-time) dirty) +dirty_most)
					(store-save-begin store)))
			(if timed (mail-timeout (second select) 0 0))
			;its own work under way is over, those who asked told what it found
			(each (# (work-stop %0 store)) works)
			(if (task-started? tender) (mail-send tender "stop"))
			(if (task-started? runner) (mail-send runner "stop"))
			(setq service :nil known :nil)
			;and let go of, its file is closed as the store is freed
			(store-close store)
			(setq store :nil)
			(if stopped (mail-send stopped "ok")))))

(defun main ()
	;a bot: it runs before the apps of its node, so a store at work is not
	;held up by them, (task-band)
	(task-band :bot)
	(if (defq said (child-said)) (child-run said)))
