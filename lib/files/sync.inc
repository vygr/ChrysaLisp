;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A tree of files made the same on another machine.
;
; Each side has a tree of hashes of its files, lib/crypto/hash_tree.inc, a
; SHA-256 of each file, and of each folder the hash of what is in it.
; The tops are compared, one number each. If they are the same the
; trees are, and that is all that is said. If not, the folders are
; compared from the top down, only those whose hashes differ, and only
; a file that is not there, or is not the same, goes over. Two people
; with notepads who meet, compare pages, and copy across what the
; other has not got.
;
; The other machine has to have said it will take a sync, sync -a,
; which starts the service there, service/sync/. That is all the say
; so is, a machine with a *Sync service takes one and a machine with
; none can not be sent one. The * is a service seen from every
; machine, where an @ is one for its own machine. It writes only under
; the root it was started with. It all goes as mail between the two,
; over whatever links there are, no task is started on the other
; machine.
;
; What is left out is said by rules in the form of a .gitignore, the
; one the tree has is used, so what git does not keep is not sent,
; obj/ and the like. Both sides list by the same rules.
;
; Who takes a sync from whom. A machine always takes one from itself.
; It takes one from the machines it names, a system id a line in the
; file sync_from at its root: its own other machines, a rig the tests
; are run on, that is given the working tree of the one being worked on.
; From any other only by the herd: a tree that is exactly a waypoint,
; a commit of master or of a release as it was pulled, the file
; waypoint at its root says which, is made the same as one at a newer
; waypoint. A tree with a change of its own is not at a waypoint, and
; takes no part, pushed to or from: someone at work on a machine is not
; disturbed, and when what they did is pushed and they pull, their
; machine is in the herd again. Nor one with a .git: git keeps that in
; step, and a sync of the files would leave git behind them.
;
; These are the parts, cmd/sync.lisp is the command.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././crypto/sha256.inc")
(import "././crypto/hash_tree.inc")

;what is asked of the service, and what it says back
;list was the whole list of files, asked for and sent each time. A
;service that is asked for it now says it does not know it, so an older
;sync finds no answer, and does not send every file. root is the top of
;its tree, by the rules that come with it, and folder is what is in one
;folder of that tree
(enums +sync_type 0
	(enum list put del quit mode root folder from waypoint spread))

(structure +sync_rpc 0
	(netid reply_id)
	(uint type mode)
	(long at total)
	(offset data))

(structure +sync_reply 0
	(int status)
	(offset data))

;what came of a push, (sync-push): how many files were sent, their bytes,
;how many were removed and how many of it all failed, the paths that
;differ, the paths only there, and how many were given their mode
(enums +synced 0
	(enum sent byte_count removed failed send gone remoded))

;a file goes over this much at a time, and how long an answer is waited for
(defq +sync_chunk 131072 +sync_wait (* 120 +second)
	;how often a service looks for a machine that is new to it
	+sync_look (* 10 +second))

(defun sync-rules (text)
	; (sync-rules text) -> rules
	;the rules of a .gitignore, each (anchored dir_only segments). Those
	;that take back a rule, !, are not known and are left out. The .git
	;folder is never listed
	(defq out (list (list :nil :t (list ".git"))))
	(each (lambda (line)
			(setq line (trim line (const (char-class " \t\r"))))
			(unless (or (eql line "") (starts-with "#" line) (starts-with "!" line))
				(defq dir_only (ends-with "/" line))
				(if dir_only (setq line (slice line 0 -2)))
				(defq anchored (starts-with "/" line))
				(if anchored (setq line (slice line 1 -1)))
				(defq segs (split line "/"))
				(if (nempty? segs)
					(push out (list (or anchored (> (length segs) 1)) dir_only segs)))))
		(split text "\n"))
	out)

(defun sync-seg? (pat seg)
	; (sync-seg? pat seg) -> :nil | :t
	;does one part of a path match one part of a rule, which may have a *
	(if (defq star (find "*" pat))
		(and (>= (length seg) (dec (length pat)))
			(starts-with (slice pat 0 star) seg)
			(ends-with (slice pat (inc star) -1) seg))
		(eql pat seg)))

(defun sync-ignored? (rules segs is_dir)
	; (sync-ignored? rules segs is_dir) -> :nil | :t
	;is a path, as its parts, left out ? The folders above it are taken
	;to have been asked of already, as a walk down the tree does
	(if (some (lambda ((anchored dir_only pats))
				(and (or is_dir (not dir_only))
					(if anchored
						(and (= (length pats) (length segs))
							(not (some (# (not (sync-seg? %0 %1))) pats segs)))
						(sync-seg? (first pats) (last segs)))))
			rules) :t))

(defun sync-safe? (path)
	; (sync-safe? path) -> :nil | :t
	;a path the service will write to, by how it is written. Under its
	;root, and not up out of it. No .., no start at the top of the host's
	;files or of a drive, no ~, and no character below a space. Nor what
	;is the machine's own, whatever the rules of one that sends say: its
	;key in use and its keyring, who it takes a sync from, its waypoint
	(and (str? path) (nempty? path) (not (starts-with "/" path)) (not (starts-with "~" path))
		(not (find ":" path)) (not (find "\\" path)) (not (found? path "//"))
		(not (some (# (< (code %0) 32)) path))
		(not (some (# (or (eql %0 "..") (eql %0 ".") (eql %0 ".git"))) (split path "/")))
		(notany (# (eql path %0)) '("mesh_key" "sync_from" "waypoint"))
		(not (starts-with "keys/" path))))

(defun sync-kind (folder entry)
	; (sync-kind folder entry) -> :nil | kind
	;what the host says an entry of a folder is, "d" a folder, "f" a file,
	;"l" a link to a file. :nil if it is not there, a link to a folder for one
	(defq found :nil)
	(each! (lambda (it kind) (if (eql it entry) (setq found kind)))
		(dir-list folder))
	found)

(defun sync-inside? (root path &optional double)
	; (sync-inside? root path [double]) -> :nil | :t
	;is a path, safe as written, under the root as the host has it ? Every
	;folder on the way has to be a folder, and the file a file, or not
	;there yet. A link is neither, so a link in the tree to somewhere else
	;is never gone through, and nothing is written or removed beyond it.
	;double is a set of the folders found to be so, to ask the host the once
	(defq at root ok :t segs (split path "/") end (dec (length segs)))
	(some! (lambda (seg)
			(defq is_last (= (!) end) next (cat at "/" seg))
			(cond
				((and (not is_last) double (. double :find next)))
				(:t (defq kind (sync-kind at seg))
					(cond
						;not there, so nothing is below it, and it will be made
						((not kind) (setq end -1))
						((eql kind (if is_last "f" "d"))
							(and double (not is_last) (. double :insert next)))
						(:t (setq ok :nil)))))
			(setq at next)
			(or (not ok) (= end -1)))
		(list segs))
	ok)

(defun sync-prune (root path)
	; (sync-prune root path) -> count
	;the folders above a path just removed that it left empty, removed from
	;the bottom up, never the root. One with anything at all in it is left,
	;what the rules leave out too, so a folder of obj/ stays. git does the
	;same, a tree has no empty folder, and none is sent
	(defq segs (split path "/") count 0)
	(while (and (> (length segs) 1)
			(defq folder (cat root "/" (join (setq segs (slice segs 0 -2)) "/")))
			(empty? (first (dir-list folder)))
			(eql (sync-kind (cat root "/" (join (slice segs 0 -2) "/")) (last segs)) "d"))
		(pii-remove folder)
		(setq count (inc count)))
	count)

(defun sync-walk (root rules)
	; (sync-walk root rules) -> paths
	;every file under the root that the rules do not leave out, each a
	;path from the root, in order
	(defq stack (list "") out (list) folder :nil)
	(while (setq folder (pop stack))
		(each! (lambda (entry kind)
				(defq path (if (eql folder "") entry (cat folder "/" entry)) is_dir (eql kind "d"))
				(unless (sync-ignored? rules (split path "/") is_dir)
					(cond
						(is_dir (push stack path))
						((eql kind "f") (push out path)))))
			(dir-list (if (eql folder "") root (cat root "/" folder)))))
	(sort out))

;what of a file is read at a time to hash it, and the most of one read whole
(defq +sync_piece 1048576)

(defun sync-file-hash (path size)
	; (sync-file-hash path size) -> str
	;the SHA-256 of a file, 32 bytes: read whole if small, the most of them,
	;else a piece at a time, so a file of any size is had, one bigger than
	;a string may be among them
	(cond
		((<= size +sync_piece) (sha256 (ifn (load path) "")))
		((defq stream (file-stream path))
			(defq ctx (sha256-start))
			(while (defq data (read-blk stream +sync_piece))
				(setq ctx (sha256-add ctx data))
				(task-slice))
			(sha256-end ctx))
		((sha256 ""))))

(defun sync-list (root rules &optional kept live)
	; (sync-list root rules [kept live]) -> ((path size hash mode) ...)
	;the files of a tree, with the size and the SHA-256 of each. With a
	;file to keep them in, a hash is not worked out again for a file whose
	;time and size are as they were. A file's time is in seconds, so one
	;changed again in the same second, to the same size, looks the same: a
	;hash taken within two seconds of the file's time is kept with no time,
	;-1, and worked out again the next time.
	;live is a map to hold them in between one call and the next, for a
	;task that stays, a service. The file is then read the once, and is
	;what is there when the task starts again
	(defq cache (ifn live (Fmap 101)) dirty :nil now (/ (pii-time) +second) text :nil)
	(and kept (= (. cache :size) 0) (setq text (load kept))
		(each (lambda (line)
				(when (defq parts (line-fields line 3))
					(. cache :insert (last parts)
						(list (str-to-num (first parts)) (str-to-num (second parts)) (third parts)))))
			(split text "\n")))
	(defq lines (list) out (list))
	(each (lambda (path)
			(when (defq info (pii-fstat (cat root "/" path)))
				(defq mtime (elem-get info +fstat_mtime) size (elem-get info +fstat_fsize) hit (. cache :find path))
				(unless (and hit (= (first hit) mtime) (= (second hit) size))
					(setq hit (list (if (> (- now mtime) 2) mtime -1) size
							(hex-encode (sync-file-hash (cat root "/" path) size))) dirty :t)
					(. cache :insert path hit)
					(task-slice))
				(push lines (cat (str (first hit)) " " (str size) " " (third hit) " " path))
				;the mode is who may read, write and run it, the low 9 bits
				(push out (list path size (third hit) (logand (elem-get info +fstat_mode) +file_mode_perms)))))
		(sync-walk root rules))
	(and kept dirty (save (join lines "\n") kept))
	out)

(defun sync-tree (root rules &optional kept no_modes live)
	; (sync-tree root rules [kept no_modes live]) -> tree
	;the tree of hashes of the files under a root. The mode of a file is
	;part of it, unless no_modes, for a host that has no such thing. kept
	;and live are as (sync-list) has them
	(hash-tree (map (lambda ((path size hash mode)) (list path hash (if no_modes "-" (str mode))))
			(sync-list root rules kept live))))

;;;;;;;;;;;
; waypoints
;;;;;;;;;;;

(defun sync-waypoint (root)
	; (sync-waypoint root) -> :nil | (commit time top)
	;the waypoint a tree was last at, as its file waypoint says: the commit,
	;when it was made, and the top of the tree of hashes it had then
	(when (defq text (load (cat root "/waypoint")))
		(defq lines (map (const trim) (split text "\n")))
		(if (>= (length lines) 3)
			(list (first lines) (str-to-num (second lines)) (third lines)))))

(defun sync-waypoint-text (commit time top)
	; (sync-waypoint-text commit time top) -> str
	(cat commit "\n" (str time) "\n" top "\n"))

(defun sync-kept (root)
	; (sync-kept root) -> :nil | path
	;the file the hashes of a tree are kept in from one asking to the next,
	;with what else is built: the system's own tree only
	(if (eql root ".") (cat "obj/" (cpu) "/" (abi) "/sync_hashes")))

(defun sync-rules-text (root)
	; (sync-rules-text root) -> str
	;the rules of a tree as its .gitignore has them, "" for none
	(ifn (load (cat root "/.gitignore")) ""))

(defun sync-no-modes? (machine)
	; (sync-no-modes? machine) -> :nil | :t
	;is either end a host with no modes for its files, this one or the one
	;named, "cpu/os" as a service says it: then none are sent or asked for
	(or (eql (os) 'Windows) (ends-with "/Windows" machine)))

(defun sync-own-rules (root)
	; (sync-own-rules root) -> rules
	;the rules of a tree, its own .gitignore, and what is the machine's own
	;and not the tree's: its waypoint, who it takes a sync from, its key
	;and its keyring
	(sync-rules (cat (sync-rules-text root)
			(const (cat "\n" "/waypoint" "\n" "/sync_from" "\n" "/mesh_key"
					"\n" "/keys/" "\n")))))

(defun sync-top (root &optional kept)
	; (sync-top root [kept]) -> hash
	;the top of the tree of hashes of a tree, by its own rules
	(hash-tree-root (sync-tree root (sync-own-rules root) kept)))

(defun sync-clean (root &optional kept top)
	; (sync-clean root [kept top]) -> :nil | (commit time top)
	;the waypoint a tree is at, if it is exactly that and changed in
	;nothing since, :nil if it has none or is not. top, if it is known
	(and (defq at (sync-waypoint root))
		(eql (third at) (ifn top (sync-top root kept)))
		at))

(defun sync-named (&optional file)
	; (sync-named [file]) -> (system_id ...)
	;the machines named in this machine's sync_from, or that file, each the
	;32 hex digits of a system id on a line of its own
	(filter (# (= (length %0) 32))
		(map (# (to-upper (trim %0 (const (char-class " \t\r")))))
			(split (ifn (load (ifn file "sync_from")) "") "\n"))))

(defun sync-of? (node systems)
	; (sync-of? node systems) -> :t | :nil
	;is a node one of the machines of those system ids
	(some (# (if (find node (lisp-nodes (hex-decode %0))) :t)) systems))

(defun sync-from (node said root kept me &optional named herd_only)
	; (sync-from node said root kept me [named herd_only]) -> :rig | :herd | :no
	;what a machine may do here, by who it is and the waypoint it says it
	;is at: anything, if it is this machine or one named, unless it asks
	;only as the herd; as the herd, if this tree has no .git and is at a
	;waypoint and it is at a newer one, or this tree is already exactly the
	;one at its waypoint, and only the waypoint is to be noted; or nothing
	(cond
		((and (not herd_only) (sync-of? node (cat (list me) (ifn named (sync-named))))) :rig)
		((and (nempty? said) (not (pii-fstat (cat root "/.git")))
				(defq there (map (const trim) (split said "\n")))
				(>= (length there) 3)
				(defq top (sync-top root kept))
				;not one it is at already
				(nql (first there) (first (sync-waypoint root)))
				(or (eql (third there) top)
					(and (defq here (sync-clean root kept top))
						(> (str-to-num (second there)) (second here)))))
			:herd)
		(:no)))

(defun sync-tell (svc reply_mbox kind data &optional at total mode)
	; (sync-tell svc reply_mbox kind data [at total mode])
	;a message to a sync service
	(mail-send svc (cat (setf-> (str-alloc +sync_rpc_size)
				(+sync_rpc_reply_id reply_mbox)
				(+sync_rpc_type kind)
				(+sync_rpc_mode (ifn mode 0))
				(+sync_rpc_at (ifn at 0))
				(+sync_rpc_total (ifn total 0))) data)))

(defun sync-hear (reply_mbox &optional wait)
	; (sync-hear reply_mbox [wait]) -> :nil | (status data)
	;what it says back, :nil if it does not in the time
	(when (defq reply (mail-read-timeout reply_mbox (ifn wait +sync_wait)))
		(list (getf reply +sync_reply_status) (slice reply +sync_reply_data -1))))

(defun sync-root (svc rules_text &optional no_modes wait)
	; (sync-root svc rules_text [no_modes wait]) -> :nil | :old | hash
	;the top of the tree a sync service has, by those rules. It works it
	;out when asked, and keeps it to be asked of its folders. :nil if it
	;does not answer, :old if it is a sync from before there were trees
	(defq reply_mbox (mail-mbox))
	(sync-tell svc reply_mbox +sync_type_root rules_text 0 0 (if no_modes 1 0))
	(cond
		((not (defq reply (sync-hear reply_mbox wait))) :nil)
		((/= (first reply) 0) :old)
		((second reply))))

(defun sync-push (svc root rules_text &optional check remove kept no_modes herd_only)
	; (sync-push svc root rules_text [check remove kept no_modes herd_only])
	;	-> :nil | :old | :refused | (sent byte_count removed failed send gone remoded)
	;make the tree a sync service has the same as the one under root. With
	;check nothing is changed there. With remove, what is there and not
	;here is removed. send and gone are the paths that differ, and the ones
	;only there. A file is given the mode it has here, who may read, write
	;and run it, and one that is the same but for its mode has that set,
	;unless no_modes, for a host that has no such thing. :nil if the
	;service does not answer, :old if it is from before there were trees,
	;:refused if it takes nothing from this one, (Who takes a sync). With
	;herd_only it is asked to take it only as the herd would, not as one of
	;the machines it names
	(defq reply_mbox (mail-mbox) rules (sync-rules rules_text)
		mine (sync-tree root rules kept no_modes)
		;the waypoint this tree is at, if it is exactly that, for the herd
		claim (and (not no_modes) (defq at (sync-waypoint root))
			(eql (third at) (hash-tree-root mine)) at))
	;who this is, and then it works out its tree as this one is, by the
	;same rules. One from before there was a from says it does not know it
	(sync-tell svc reply_mbox +sync_type_from (if claim (apply (const sync-waypoint-text) claim) "") 0 0 (if herd_only 1 0))
	(defq said (sync-hear reply_mbox))
	(cond
		((and said (= (first said) -6)) (setq said :refused))
		((sync-tell svc reply_mbox +sync_type_root rules_text 0 0 (if no_modes 1 0))))
	(defq reply (and said (nql said :refused) (sync-hear reply_mbox)))
	(cond
		((eql said :refused) :refused)
		((not reply) :nil)
		((= (first reply) -6) :refused)
		((/= (first reply) 0) :old)
		(:t (defq send (list) gone (list) remode (list) lost :nil
				stack (if (eql (second reply) (hash-tree-root mine)) (list) (list ""))
				theirs_only (list))
			;the tops differ. Folder by folder from the top, only the ones
			;whose hashes differ
			(while (and (not lost) (defq at (pop stack)))
				(sync-tell svc reply_mbox +sync_type_folder at)
				(defq pre (if (eql at "") "" (cat at "/")))
				(cond
					((and (setq reply (sync-hear reply_mbox)) (= (first reply) 0))
						(bind '(differ meta lost_there into only_mine only_theirs)
							(hash-tree-compare (hash-tree-kids mine at) (hash-tree-read (second reply))))
						(each (# (push send (cat pre %0))) differ)
						(each (lambda ((name m)) (push remode (list (cat pre name) (str-to-num m)))) meta)
						(each (# (push gone (cat pre %0))) lost_there)
						(each (# (push stack (cat pre %0))) into)
						;a folder only here, all of it goes. One only there is
						;asked after if what is in it is wanted
						(each (# (each (# (push send %0)) (hash-tree-under mine (cat pre %0)))) only_mine)
						(each (# (push theirs_only (cat pre %0))) only_theirs))
					(:t (setq lost :t))))
			(progn
				(while (and (not lost) (defq at (pop theirs_only)))
					(sync-tell svc reply_mbox +sync_type_folder at)
					(cond
						((and (setq reply (sync-hear reply_mbox)) (= (first reply) 0))
							(each (lambda ((name kind &ignore))
									(push (if (eql kind "d") theirs_only gone) (cat at "/" name)))
								(hash-tree-read (second reply))))
						(:t (setq lost :t)))))
			(sort send) (sort gone)
			(defq sent 0 byte_count 0 removed 0 failed (if lost 1 0) remoded 0)
			(unless (or check lost)
				(each (lambda (path)
						(defq data (ifn (load (cat root "/" path)) "") total (length data) at 0 ok :t
							mode (if no_modes 0 (logand (elem-get (ifn (pii-fstat (cat root "/" path)) '(0 0 0)) +fstat_mode) +file_mode_perms)))
						;a file of nothing still has to be made there, so once round at least
						(while (and ok (or (< at total) (= at 0)))
							(defq end (min total (+ at +sync_chunk)))
							(sync-tell svc reply_mbox +sync_type_put
								(cat path "\n" (slice data at end)) at total mode)
							(setq ok (and (defq reply (sync-hear reply_mbox)) (= (first reply) 0))
								at (if (= end at) (inc total) end)))
						(if ok (setq sent (inc sent) byte_count (+ byte_count total)) (setq failed (inc failed))))
					send)
				(each (lambda ((path mode))
						(sync-tell svc reply_mbox +sync_type_mode path 0 0 mode)
						(if (and (defq reply (sync-hear reply_mbox)) (= (first reply) 0))
							(setq remoded (inc remoded)) (setq failed (inc failed))))
					remode)
				(when remove
					(each (lambda (path)
							(sync-tell svc reply_mbox +sync_type_del path)
							(if (and (defq reply (sync-hear reply_mbox)) (= (first reply) 0))
								(setq removed (inc removed)) (setq failed (inc failed))))
						gone))
				;a tree at a waypoint says so, and one now the same is at it too
				(when (and claim (= failed 0))
					(sync-tell svc reply_mbox +sync_type_waypoint (apply (const sync-waypoint-text) claim))
					(sync-hear reply_mbox)))
			(list sent byte_count removed failed send gone (if check (length remode) remoded)))))

(defun sync-services (&optional name)
	; (sync-services [name]) -> ((mbox system_id machine root) ...)
	;the machines that will take a sync, as their services say
	(reduce (lambda (out (mbox system info))
			(if (>= (length (defq parts (split info " "))) 5)
				(push out (list mbox system (elem-get parts 3) (join (slice parts 4 -1) " "))))
			out) (mail-entries (ifn name "*Sync")) (list)))
