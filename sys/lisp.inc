;import symbols
(import "./kernel/struct.inc")
(import "./list/struct.inc")
(import "./task/struct.inc")
(import "./mail/struct.inc")
(import "./pii/struct.inc")

;what this machine is, the names the build and the object folders have,
;obj/<cpu>/<abi>/<os>. The host program says, it was built for them. They
;were three files the Makefile left, read each time one of these was
;called. They are the host's own, so on the emulator not what the boot
;image is, (load-path) has that
(defun os ()
	; (os) -> sym
	(sym (elem-get (split (pii-host) " ") +host_word_os)))

(defun cpu ()
	; (cpu) -> sym
	(sym (elem-get (split (pii-host) " ") +host_word_cpu)))

(defun abi ()
	; (abi) -> sym
	(sym (elem-get (split (pii-host) " ") +host_word_abi)))

(defun folder-mode? (mode)
	; (folder-mode? mode) -> :nil | :t
	;is a mode, the +fstat_mode of what (pii-fstat) says, a folder's
	(= (logand mode +file_mode_kind) +file_mode_folder))

(defun mail-entries (name)
	; (mail-entries name) -> ((mbox system info) ...)
	;all that are said as name, (mail-declare), wherever they are: the
	;mailbox, the id of its machine in hex, "" for one said to this node
	;alone, and what it says of itself, as it was said, commas and all
	(map (lambda (entry)
			(bind '(is id &optional system &ignore) (split entry ","))
			(setd system "")
			(defq at (+ (length is) (length id) (length system) 3))
			(list (hex-decode id) system (if (< at (length entry)) (slice entry at -1) "")))
		(mail-enquire (cat name ","))))

(defun mail-first (name)
	; (mail-first name) -> :nil | net_id
	;the mailbox of the first said as name, (mail-declare), wherever it is
	(if (nempty? (defq found (mail-entries name))) (first (first found))))

(defun mail-lowest (name)
	; (mail-lowest name) -> :nil | net_id
	;the lowest mailbox said as name. A service that is to be one may be
	;started twice at once, by two that each found none: every task that
	;sees both picks the same this way, the one that stays, (mail-single)
	(if (nempty? (defq found (mail-entries name)))
		(reduce (# (if (< (cmp %1 %0) 0) %1 %0)) (map (const first) found))))

(defun mail-single (name mbox)
	; (mail-single name mbox) -> :nil | net_id
	;:nil if the service said as name with this mailbox is the one, else
	;the one it is to give way to, the lowest. The names come to each node
	;by its pings, so a service checks each time it wakes; one that has to
	;give way stops saying its name, sends on what still comes to it, and
	;goes. Only for a service a task may use any one of: two networks on
	;one machine each have a Net service of their own
	(unless (eql (defq lowest (mail-lowest name)) mbox) lowest))

(import "service/lock/app.inc")

(defun task-nodeid (&optional mbox)
	; (task-nodeid [mbox]) -> nodeid
	(setd mbox (task-mbox))
	(slice mbox +mailbox_id_size -1))

(defun mail-here (name)
	; (mail-here name) -> :nil | net_id
	;one said as name, (mail-declare), on this node, whose task is still
	;there: one said by another node, or a task gone that had not let go
	;of its entry, is not had. Each desktop is a node, so this is the one of this desktop,
	;the guard of a service or an app there is to be one of
	(defq node (task-nodeid))
	(some (lambda ((id &ignore)) (and (eql (task-nodeid id) node) (mail-validate id) id))
		(mail-entries name)))

(defun mail-service (name)
	; (mail-service name) -> :nil | net_id
	;the service said as name to use: the one on this node, the desktop's,
	;if it is still there, else one on another node. A task on a node with
	;no desktop has any one on the machine. One on this node that is not
	;here is dead; one on another can not be asked, (mail-validate) knows
	;only the mailboxes of the node it is asked on
	(or (mail-here name)
		(some (lambda ((id &ignore)) (if (nql (task-nodeid id) (task-nodeid)) id))
			(mail-entries name))))

(defun desktop? (node)
	; (desktop? node) -> :t | :nil
	;a node of this machine that shows a desktop, by its @Gui; one of
	;another machine's is not seen, its services are its own
	(some (# (eql (cat "" (task-nodeid (first %0))) (cat "" node))) (mail-entries "@Gui")))

(defun task-mboxes (size)
	; (task-mboxes size) -> ((task-mbox) [temp_mbox] ...)
	(defq select (list (task-mbox)))
	(while (> (-- size) 0) (push select (mail-mbox)))
	select)

(defun open-task (task node mode key_num reply)
	; (open-task task node mode key_num reply)
	(mail-send (cat (char 0 +mailbox_id_size) node)
		(cat (setf-> (str-alloc +kn_msg_open_size)
				(+kn_msg_func mode)
				(+kn_msg_key key_num)
				(+kn_msg_reply_id reply))
			task (char 0))))

(defun task-started? (id)
	; (task-started? net_id) -> :t | :nil
	;did a task start, by the net id (open-child), (open-remote) or a kernel
	;gave for it: its mailbox is 0 if it could not
	(/= 0 (getf id +net_id_mbox_id)))

(defun open-child (task mode)
	; (open-child task mode) -> net_id
	(defq mbox (mail-mbox))
	(open-task task (task-nodeid) mode 0 mbox)
	(getf (mail-read mbox) +kn_msg_reply_id))

(defun open-remote (task node mode)
	; (open-remote task node mode) -> net_id
	(defq mbox (mail-mbox))
	(open-task task node mode 0 mbox)
	(getf (mail-read mbox) +kn_msg_reply_id))

(defun open-pipe (tasks &optional modes)
	; (open-pipe tasks [modes]) -> ([net_id | 0] ...)
	(setd modes (list))
	(defq ids (cap (length tasks) (list)) mbox (mail-mbox) index -1 tail (task-mbox))
	(while (< (++ index) (length tasks))
		(open-task (elem-get tasks index) (task-nodeid tail)
			(if (< index (length modes)) (elem-get modes index) +kn_call_run) 0 mbox)
		(defq tail (getf (mail-read mbox) +kn_msg_reply_id))
		(push ids tail)
		(unless (task-started? tail) (setq tail (task-mbox))))
	ids)

(defun kept-code-note ()
	; (kept-code-note) -> str
	;a line for a terminal as it starts, "" if there is nothing to say: the
	;code kept beside this node's boot image is not of the translator the
	;image holds, sys/natives_trans not sys/trans_id, so the loader trusts
	;none of it and makes each function again from its VP as it is bound,
	;sys/load/class.vp. A make of the system and the apps puts it right
	(defq kept (load (cat (load-path) "sys/natives_trans")))
	(if (and kept (nempty? kept) (eql kept (load (cat (load-path) "sys/trans_id")))) ""
		(cat "The code kept for this boot image is of another translator, and is made again as it is used:"
			" make all boot, then make apps, keep it again\n")))

(defun mail-await (lookup &optional path mode wait)
	; (mail-await lookup [path mode wait]) -> :nil | net_id
	; (lookup) -> :nil | net_id
	;a service, as lookup finds it, waited for: it may not have said its name
	;yet, in the first moments of a session or just started. With a path,
	;one is started on this node, (open-child) in that mode, if lookup has
	;none at first. For wait us at most, as long as it takes if not given
	(unless (defq svc (lookup))
		(if path (open-child path (ifn mode +kn_call_run)))
		(defq start (pii-time))
		(until (or (setq svc (lookup)) (and wait (>= (- (pii-time) start) wait)))
			(task-sleep 10000)))
	svc)

(defun node-link (name)
	; (node-link name) -> net_id
	;start a shared memory link on this node. The node at the other end
	;starts one of the same name.
	(defq link (open-child "sys/link/link" +kn_call_pin))
	(if (task-started? link) (mail-send link (cat name (char 0))))
	link)

(defq +node_note "/tmp/chrysalisp_" +node_note_end ".session")

(defun node-note (pid)
	; (node-note pid) -> file
	;where a node, by its process, leaves the pids of the nodes it started and
	;the names of their links
	(cat +node_note (str pid) +node_note_end))

(defun node-note-lines (file)
	; (node-note-lines file) -> ((kind value ...) ...)
	;what a note says, a line each: a pid, a front, a link, or a net whose
	;lines follow. None if there is no such file
	(filter (# (> (length %0) 1)) (map (# (split %0 " ")) (split (ifn (load file) "") "\n"))))

(defun node-start (total pairs &optional fronts kind script net sid)
	; (node-start total pairs [fronts kind script net sid]) -> (pid ...)
	;this node is node 0 of total, start the others, 1 on, linked as pairs
	;has them, each a list of two node numbers. A pid of -1 is a node the
	;host could not start. The first fronts of them, all if not given, are
	;of kind, :gui, :gui_hidden or :tui, and run script. Every node is the
	;one host program, which has a GUI if its machine has. A node with a
	;script is a front of its session, a way in to it, a desktop is
	;service/gui/app.lisp. net is a line to head
	;the note of them with, so they can be found and stopped as one,
	;(node-nets) and (node-stop). sid is a system id for them, in place
	;of this machine's, 16 characters, the kernel's -sid option.
	(setd fronts total)
	(defq links (map! (const list) '() 0 total) names (list)
		chars "0123456789abcdefghijklmnopqrstuvwxyz"
		;a GUI that is never seen, its window hidden, -hidden, for a test
		host (if (eql kind :gui_hidden) "-hidden " "")
		;a session can have a user of its own, not the one the machine
		;has. Each node of it has who in *env_node_user*, in the
		;environment all its tasks share, and tells the nodes it starts as
		;the first thing they run. A node's args are split at spaces, and
		;on Windows at tabs as well, so the form is written with neither,
		;a vertical tab, which the reader takes for white space as it does
		;anything up to a space. A hidden desktop of a session with no user
		;of its own is the machine's user, usr/current, read and not
		;written: it has no one to ask, its login window is never seen, and
		;its services, Audio with them, start only once it knows
		user (ifn (get '*env_node_user*)
			(if (eql kind :gui_hidden) (trim (ifn (load "usr/current") "Guest"))))
		tab "\v"
		;and so with a system id that is not the machine's. A node of such
		;a system has it in *env_node_sid*, the nodes it starts are of the
		;same system, and its Net service knows it is not the machine's
		;own and keeps off the network, service/net/app_impl.lisp
		sid (ifn sid (get '*env_node_sid*))
		;and with a session that keeps to itself, that does not join the
		;mesh unasked, *env_node_solo*
		solo (get '*env_node_solo*)
		tell (if (or user sid solo) (cat "(def" tab "*root_env*"
				(if user (cat tab "'*env_node_user*" tab "{" user "}") "")
				(if sid (cat tab "'*env_node_sid*" tab "{" sid "}") "")
				(if solo (cat tab "'*env_node_solo*" tab ":t") "") ")"))
		told (if tell (cat " -run " tell) "")
		run (cond
			((and script tell) (cat " -run (progn" tab tell tab
					(if (starts-with "(" script) script (cat "(import" tab "{" script "})")) ")"))
			(script (cat " -run " script))
			(:t told)))
	(each (lambda ((i j))
			;a link name is ???-???, the form stop.sh clears away; on Windows a
			;link is a mapping of no file, gone with its nodes
			(defq name (apply (const cat) (map! (lambda () (if (= (!) 3) "-" (elem-get chars (random 36)))) '() 0 7)))
			(push names name)
			(push (elem-get links i) name)
			(push (elem-get links j) name))
		pairs)
	(defq pids (map! (lambda (node_links)
				(defq args (cat (if sid (cat "-sid " sid " ") "")
						(join (map (lambda (name) (cat "-l " name)) node_links) " ")))
				(pii-spawn (if (<= (!) fronts) (cat host args run) (cat args told))))
			(list links) 1))
	(each (const node-link) (first links))
	;leave the pids and the link names for the launch script that started
	;this node's session, it stops what its nodes started, funcs.sh, and
	;on Windows launch.bat
	;the first note this node leaves is a new file. One of that name
	;that is there is some other process's of long ago, with the
	;number this one has now, and names what is not this node's
	(defq file (node-note (pii-pid))
		noted (get '*node_noted*)
		text (cat (if (and noted (/= (age file) 0)) (load file) "")
			(if net (cat "net " net "\n") "")
			(join (map (lambda (pid)
						(if (> pid 0) (cat (if (and script (< (!) fronts)) "front " "pid ")
								(str pid) "\n") "")) pids) "")
			(join (map (# (cat "link " %0 "\n")) names) "")))
	(def *root_env* '*node_noted* :t)
	;a node that started nothing leaves no note, there is nothing to
	;stop or clear away for it. An empty one was left by every node
	;that came up alone, and by no launch script was it cleared: six
	;a run of the tests. One of that name from long ago still goes
	(cond
		((nempty? text) (save text file))
		((/= (age file) 0) (pii-remove file)))
	pids)

(defun node-wait (want)
	; (node-wait want)
	;wait till that many nodes are seen, so what is started next can
	;spread over them, and not for ever
	(defq t0 (pii-time))
	(while (and (< (length (lisp-nodes)) want) (< (- (pii-time) t0) (const (* 10 +second))))
		(task-sleep 10000)))

(defun node-shape (shape &optional cnt)
	; (node-shape shape [cnt]) -> (total pairs)
	;the links of a network of a shape, each a list of two node numbers.
	;:full, every node to every other, :ring, :star, node 0 in the middle,
	;:tree, two below each, :mesh, a square that wraps round, and :cube. cnt
	;is the number of nodes, the width for a :mesh or a :cube. Not given, or
	;0, it is sized to this machine, the most that is no more than one for
	;each processor. No more than 64 nodes, 32 for :full.
	(defq wide (case shape (:mesh 2) (:cube 3) (:t 1))
		most (if (eql shape :full) 32 64) keys (list) pairs (list)
		pair (lambda (i j)
			(defq key (+ (* (min i j) 256) (max i j)))
			(unless (or (= i j) (find key keys))
				(push keys key)
				(push pairs (list (min i j) (max i j))))))
	(unless (and cnt (> cnt 0))
		(setq cnt 1 most (min most (pii-cpus)))
		(while (<= (pow (inc cnt) wide) most) (++ cnt)))
	(while (> (pow cnt wide) most) (-- cnt))
	(defq total (pow cnt wide))
	(case shape
		(:ring (each! (# (pair (!) (% (inc (!)) total))) '() 0 total))
		(:star (each! (# (pair 0 (!))) '() 1 total))
		(:tree (each! (# (pair (!) (/ (dec (!)) 2))) '() 1 total))
		(:mesh (each! (lambda () (defq y (!)) (each! (lambda () (defq node (+ (* y cnt) (!)))
							(pair node (+ (* y cnt) (% (inc (!)) cnt)))
							(pair node (+ (* (% (inc y) cnt) cnt) (!)))) '() 0 cnt)) '() 0 cnt))
		(:cube (each! (lambda () (defq z (!)) (each! (lambda () (defq y (!)) (each! (lambda () (defq node (+ (* z cnt cnt) (* y cnt) (!)))
									(pair node (+ (* z cnt cnt) (* y cnt) (% (inc (!)) cnt)))
									(pair node (+ (* z cnt cnt) (* (% (inc y) cnt) cnt) (!)))
									(pair node (+ (* (% (inc z) cnt) cnt cnt) (* y cnt) (!)))) '() 0 cnt)) '() 0 cnt)) '() 0 cnt))
		(:t (each! (lambda () (defq i (!)) (each! (lambda () (pair i (!))) '() (inc i) total)) '() 0 total)))
	(list total pairs))

(defun node-spawn (&optional num kind script)
	; (node-spawn [num kind script]) -> (pid ...)
	;start num more nodes on this machine, default 1, each linked to this
	;node and to each other. kind and script are as (node-start) has them,
	;so a GUI node can be added to a TUI network, and a TUI node to a GUI
	;one.
	(setd num 1)
	(if (< num 1) (list)
		(node-start (inc num) (second (node-shape :full (inc num))) :nil kind script)))

(defun node-net (shape &optional cnt fronts kind script id sid)
	; (node-net shape [cnt fronts kind script id sid]) -> (pid ...)
	;make this node node 0 of a network of a shape, (node-shape) has them
	;and what cnt is, and wait for the nodes to be seen. It is how a
	;session starts, from one node, and how a network is added to one
	;that is running, hung from this node. The first fronts of them,
	;default none, are of kind and run script, as (node-start) has it,
	;the other desktops of a session. With an id, a name for these nodes,
	;they are noted under it, to be stopped as one, (node-stop). With a
	;sid, a system id, they are a system of their own: this node is not
	;one of the shape, the whole of it is new nodes with that id, and
	;one link from here to the first of them is the way in.
	(bind '(total pairs) (node-shape shape cnt))
	(when sid
		(setq pairs (cat (list (list 0 1)) (map (lambda ((i j)) (list (inc i) (inc j))) pairs))
			total (inc total)))
	(defq before (length (lisp-nodes))
		pids (node-start total pairs (ifn fronts 0) kind script
			(if id (cat id " " (rest (str shape)) " " (str (if sid (dec total) total))
					(if sid (cat " " sid) ""))) sid))
	(node-wait (+ before (length (filter (lambda (pid) (> pid 0)) pids))))
	pids)

(defun node-auto (&optional per_cpu)
	; (node-auto [per_cpu]) -> (pid ...)
	;size the network to this machine. Start nodes till there are per_cpu
	;for each processor, default 1, and no more than 32, then wait for
	;them to be seen, so what is started next can spread over them. One
	;for each is where a full build is quickest, more only share them out.
	(setd per_cpu 1)
	(defq before (length (lisp-nodes))
		pids (node-spawn (max 0 (- (min 32 (* per_cpu (pii-cpus))) before))))
	(node-wait (+ before (length (filter (lambda (pid) (> pid 0)) pids))))
	pids)

(defun mail-waiting? (mbox)
	; (mail-waiting? mbox) -> :t | :nil
	;mail is waiting in a mailbox now. A task that is sent more than it
	;need do, each seek of a drag, each search as it is typed, does only the
	;last: what it is asked is kept, and done once none is waiting
	(if (mail-poll (list mbox)) :t))

(defun mail-read-timeout (mbox &optional timeout)
	; (mail-read-timeout mbox [timeout_us]) -> msg | :nil
	(defq timer (mail-timeout (mail-mbox) (ifn timeout +second) 0))
	(when (= (mail-select (list mbox timer)) 0)
		;mail came first, so cancel the timer
		(mail-timeout timer 0 0)
		(mail-read mbox)))

(defun mail-ask (service request &optional timeout)
	; (mail-ask service request [timeout_us]) -> :nil | answer
	;a request of a service, and what it answers, :nil if service is :nil or
	;it says nothing in the time, a second if not said. Every service's
	;request starts with the mailbox its answer goes to, (netid reply_id),
	;and that is put in here, a new one each time: an answer that comes late
	;is to a mailbox nobody reads. One that has more than one wait to make,
	;or something to call back if none comes, sends its own
	(when service
		(mail-send service (cat (defq mbox (mail-mbox)) (slice request +net_id_size -1)))
		(mail-read-timeout mbox timeout)))

(defun child-said ()
	; (child-said) -> :nil | msg
	;the first a child is told, what it is to do, ten seconds waited for:
	;who started it may be gone before it says
	(mail-read-timeout (task-mbox) (const (* 10 +second))))

;a network as (node-nets) has it
(enums +node_net 0
	(enum id shape total pids links file sid))

(defun node-nets ()
	; (node-nets) -> ((id shape total (pid ...) (link ...) file sid) ...)
	;the networks added to this machine's sessions by name, (node-net)
	;with an id, each with the processes of its nodes, the names of its
	;links, the note it is in, and its system id, :nil if it has this
	;machine's. Whichever node of the machine started them
	(defq out (list))
	(each! (lambda (entry kind)
			(when (and (eql kind "f") (starts-with +node_note (defq file (cat "/tmp/" entry)))
					(ends-with +node_note_end file))
				(defq net :nil)
				(each (lambda (parts)
						(bind '(kind value &ignore) parts)
						(cond
							((eql kind "net")
								(setq net (if (>= (length parts) 4)
										(list value (third parts) (str-to-num (elem-get parts 3)) (list) (list) file
											(if (> (length parts) 4) (elem-get parts 4)))))
								(if net (push out net)))
							((not net))
							((eql kind "link") (push (elem-get net +node_net_links) value))
							((push (elem-get net +node_net_pids) (str-to-num value)))))
					(node-note-lines file))))
		(dir-list "/tmp"))
	out)

(defun host-new? (n)
	; (host-new? n) -> :t | :nil
	;is the host program of this node n or newer, a +host_can, as it says
	;in the fourth word of (pii-host): one older has none of what came
	;after, and one of before there was a fourth word is older than any
	(and (> (length (defq host (split (pii-host) " "))) +host_word_version)
		(>= (str-to-num (elem-get host +host_word_version)) n)))

(defun pii-kill (pid)
	; (pii-kill pid) -> :t | :nil
	;end a process that can not be asked to go, a node that does not
	;answer. :t if it was told to end or was not there. The host has to be
	;one that can, it says how new it is in the fourth word of (pii-host),
	;and with one that is older nothing is done. The native function is
	;looked up here, when it is called, and not in class/lisp/root.inc: a
	;boot image of before it was written still starts
	(and (host-new? +host_can_kill) ((ffi "sys/pii/lisp_kill") pid)))

(defun pii-rename (path new_path)
	; (pii-rename path new_path) -> :t | :nil
	;path given the name new_path, a file there replaced, in one step on
	;the one file system: a reader of new_path finds the one or the other,
	;never neither, so a file is written whole under a name of its own and
	;then put in place so. :t if it was, :nil if not, a path not there,
	;another file system or an older host, which says so in the
	;fourth word of (pii-host). The native function is looked up here, when
	;it is called, and not in class/lisp/root.inc: a boot image of before it
	;was written still starts
	(and (host-new? +host_can_rename) (= 0 ((ffi "sys/pii/lisp_rename") path new_path))))

(defun pii-fsync (path)
	; (pii-fsync path) -> :t | :nil
	;what is written to the file made to reach the disk before it returns,
	;so a file a commit wrote is there after a power cut too. :t if it was,
	;:nil if not, a path not there or an older host, which says so in
	;the fourth word of (pii-host). Its native is looked up as it is called,
	;as (pii-rename)'s is
	(and (host-new? +host_can_fsync) (= 0 ((ffi "sys/pii/lisp_fsync") path))))

(defun pii-ahead (path spans)
	; (pii-ahead path nums) -> :t | :nil
	;parts of a file that are to be read soon, where each is and how long,
	;one after another in the nums: the system has the disk bring them side
	;by side, where each read waits for its own. Of many small ones all over
	;a big file on an SSD, 28 times as quick. They are read after it as they
	;ever are. A file stream asked for less than its buffer, 4096, reads
	;all of a buffer, so say that many of such a one. :nil if the path is not there or the host is an older one,
	;and nothing is different. Its native is looked up as it is called, as
	;(pii-rename)'s is
	(and (host-new? +host_can_ahead) (= 0 ((ffi "sys/pii/lisp_ahead") path spans))))

(defun pii-post (mbox value)
	; (pii-post mbox value) -> :t | :nil
	;value mailed to mbox, a mailbox of this node, by the kernel the next
	;round of its loop: what the host's own threads do to say a job is
	;done, src/host/events.h, here from a task. :t if posted, :nil if too
	;many wait, mbox is not of this node, or the host is an older one. The
	;mail is a long, the value
	(and (host-new? +host_can_post) (= (length mbox) +net_id_size)
		(eql (slice mbox +mailbox_id_size -1) (slice (task-mbox) +mailbox_id_size -1))
		(= 0 ((ffi "sys/pii/lisp_post") mbox value))))

(defun node-leave ()
	; (node-leave) -> :nil | num
	;as this node goes, the nodes it started, and those they started, the
	;tree of their notes, stopped, and their notes and links cleared away,
	;unless a front among them, a desktop or a terminal, is still up: the
	;session lives on in that. A desktop the member started that started
	;nodes of its own, nodes -a in a terminal on it, takes them with it. :nil
	;if nothing went, else how many were told to. Each node of this machine
	;is sent the processes that are to go, and goes if it is one; what is
	;still up half a second on is ended by the host
	(defq todo (list (pii-pid)) seen (list) pids (list) links (list) files (list) front :nil)
	(while (defq pid (pop todo))
		(unless (find pid seen)
			(push seen pid)
			(when (nempty? (defq lines (node-note-lines (defq file (node-note pid)))))
				(push files file)
				(each (lambda ((kind value &ignore))
						(cond
							((eql kind "link") (push links value))
							((find kind '("pid" "front"))
								(defq one (str-to-num value))
								(and (eql kind "front") (pii-alive one) (setq front :t))
								(push pids one)
								(push todo one))))
					lines))))
	(unless (or front (empty? pids))
		(each (# (open-task (str `(if (find (pii-pid) (quote ,pids)) (pii-exit)))
					%0 +kn_call_pin 0 (mail-mbox))) (lisp-nodes :t))
		;till they have gone, which is at once as a rule, and no longer
		;than this: it is their going that is waited for, not a time.
		;The desktop's window is still up and its mouse still, so a
		;wait of the whole time each quit was a window that hung about,
		;half a second
		(defq until_t (+ (pii-time) 500000))
		(while (and (< (pii-time) until_t) (some (const pii-alive) pids))
			(task-sleep 1000))
		(each (# (if (pii-alive %0) (pii-kill %0))) pids)
		(each (# (pii-remove (cat "/tmp/" %0))) links)
		(each (const pii-remove) files)
		(length pids)))

;the bots of this node, and when they all rest next, and till when: a rest
;is of every bot of the node at once, one bot that rests while another
;works leaves the apps no turn. And the function that says if an app is
;ready, looked up the first time it is wanted
(defq *bot_breaths* (Fmap 11) +bot_work 20000 +bot_rest 1000 *bot_next* 0 *bot_rest_end* 0)

(defun task-band (band)
	; (task-band :bot | :app | :background) -> :t
	;the band the task runs in. A bot is a task that works by itself for
	;others, a Storage service, its tender, a gopher: one that is ready
	;runs before any app, and after the GUI. A background task is work
	;done ahead of need, a farm's child making a world a chunk at a time:
	;it has the lesser share of the node beside an app that is ready,
	;sys/task/class.inc. +tk_priority, sys/task/struct.inc
	(if (eql band :bot)
		(. *bot_breaths* :insert (task-mbox) (pii-time))
		(. *bot_breaths* :erase (task-mbox)))
	(task-priority (case band
			(:bot +tk_priority_bot)
			(:background +tk_priority_background)
			(:t +tk_priority_app))))

(defun bot-breathe (now)
	; (bot-breathe now)
	;(task-breathe) of a task that is a bot, given the time: every bot of
	;the node rests at once, from the time it is due till +bot_rest after,
	;and one that comes to it in that time rests to its end
	;and only if an app of the node is ready, there is nobody to rest for
	(cond
		((>= now *bot_next*)
			(setq *bot_next* (+ now +bot_work))
			(cond
				((task-apps?)
					(setq *bot_rest_end* (+ now +bot_rest))
					(task-sleep +bot_rest))
				((task-slice))))
		((< now *bot_rest_end*) (task-sleep (- *bot_rest_end* now)))
		((task-slice))))

(defun task-breathe ()
	; (task-breathe)
	;(task-slice), and for a bot, every so often, +bot_work, a rest of all
	;the bots of the node, +bot_rest, so the apps of the node have a turn:
	;a bot gives way only to its own band and those before it, and one at
	;work for a second held every app of its node for that second.
	;Measured, 20 gophers that never came back, the apps waited 9.1 s
	(if (. *bot_breaths* :find (task-mbox)) (bot-breathe (pii-time)) (task-slice)))

(defun node-stop (id)
	; (node-stop id) -> :nil | num
	;stop the nodes of a network that was added by name, all of them, and
	;clear away its links and the note of it. :nil if there is none of
	;that name, else how many nodes are to go. Each node of this machine
	;is sent a task that exits it if it is one of them, not at once: the one
	;that asks may itself be a node of the network, and is given the time
	;to say what it did
	(when (some (# (eql (first %0) id)) (defq nets (node-nets)))
		;a network that one of these nodes added is hung from it, and would
		;be left with no way in, so it goes first, and so for one hung from
		;that. They are found with a list of those still to look at, this
		;does not call itself. The note of a network is named for the
		;process of the node that added it
		(defq found (list) todo (list id) told 0)
		(while (defq name (pop todo))
			(when (and (not (find name found))
					(defq net (some (# (if (eql (first %0) name) %0)) nets)))
				(push found name)
				(each (lambda ((other & & & & its_file &))
						(if (find (str-to-num (slice its_file (const (length +node_note))
										(- -1 (const (length +node_note_end))))) (elem-get net +node_net_pids))
							(push todo other)))
					nets)))
		;the last found are the furthest out, and go first
		(each! (lambda (name)
				(when (defq net (some (# (if (eql (first %0) name) %0)) (node-nets)))
					(enum-bind +node_net net pids links file sid)
					(defq id name)
					;every node of this machine, and of the network's system if it is
					;one of its own, is sent the processes that are to go, and one that
					;finds it is one of them goes, in a moment, by itself. They are told
					;now, while every one of them is up to pass it on: a node that goes
					;cuts off those the mail went through it to reach, the far side of
					;a ring was left running. None is asked which it is and waited on,
					;a node that has just gone is still known of, and never answers
					(defq wait 500000)
					(each (# (open-task (str `(if (find (pii-pid) (quote ,pids)) (progn (task-sleep ,wait) (pii-exit))))
								%0 +kn_call_pin 0 (mail-mbox))) (cat (lisp-nodes :t) (if sid (lisp-nodes sid) (list))))
					;one that could not be told, it is cut off or it is stuck, is
					;still there when the rest have gone. A task here ends it, in a
					;while, by the host, the caller does not wait for that
					(open-task (str `(progn (task-sleep ,(* wait 5))
								(each (# (if (pii-alive %0) (pii-kill %0))) (quote ,pids))))
						(task-nodeid) +kn_call_pin 0 (mail-mbox))
					(each (# (pii-remove (cat "/tmp/" %0))) links)
					;the note, less this network's lines
					;each line that stays ends as it did, what is noted next goes on
					;the end of the file and would run on from a last line that did not
					;and with nothing left in it the note goes too, an empty one
					;was left for each network stopped by name
					(defq keep :t left (apply (const cat) (cat (list "") (map (# (cat %0 "\n")) (filter (lambda (line)
											(cond
												((empty? line) :nil)
												((starts-with "net " line) (setq keep (nql (second (split line " ")) id)))
												(keep)))
										(split (ifn (load file) "") "\n"))))))
					(if (nempty? left) (save left file) (pii-remove file))
					(setq told (+ told (length pids)))))
			(list found) -1 0)
		told))

(defun net-quiet (&optional delay count last_cnt)
	; (net-quiet [delay_us] [stable_count] [last_cnt]) -> (node_id ...)
	;wait till the number of nodes known has stayed the same for a while.
	;A network that never settles must not hang the caller, so it gives
	;up, with what it has, after 20 times as long as a settled one takes.
	(setd delay 100000 count 8 last_cnt 0)
	(defq stable 0 tries (* count 20))
	(while (and (< stable count) (> (-- tries) 0))
		(task-sleep delay)
		(defq cnt (length (lisp-nodes)))
		(if (and (> cnt 0) (= cnt last_cnt))
			(setq stable (inc stable))
			(setq stable 0 last_cnt cnt)))
	(lisp-nodes))
