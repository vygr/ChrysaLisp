(report-header "Sync service: what each thing asked of it is answered with")
(import "lib/files/sync.inc")

;a push and its check are of tests/lib/files/sync.lisp: here what a push
;does not do, and a thing asked by hand, a message each
(defq si_pid (str (pii-pid)) si_name (cat "*SyncImpl" si_pid) si_root (cat "tests/scratch/sync_impl_" si_pid) si_mbox (mail-mbox))
(save "one" (cat si_root "/one.txt"))
(save "deep" (cat si_root "/a/b/deep.txt"))
(mail-send (open-child "service/sync/app_impl.lisp" +kn_call_pin) (cat si_name "\n" si_root))
(while (empty? (sync-services si_name)) (task-sleep 1000))
(defq si_svc (first (first (sync-services si_name))))
(defun si-ask (kind data &optional at total mode)
	; (si-ask kind data [at total mode]) -> (status data)
	(sync-tell si_svc si_mbox kind data at total mode)
	(sync-hear si_mbox))
(defun si-there (path) (load (cat si_root "/" path)))
(defun si-folder (path)
	;the names in a folder, and what each is
	(map (# (list (first %0) (second %0))) (hash-tree-read (second (si-ask +sync_type_folder path)))))

;a message too short to be one is passed over, not answered nor fallen over
(mail-send si_svc "short")
(assert-list-eq "who it is from, taken from its own machine" '(0 "") (si-ask +sync_type_from ""))

;the tree, a folder at a time
(assert-eq "no folder till the tree is asked for" -5 (first (si-ask +sync_type_folder "")))
(assert-eq "the top" 0 (first (si-ask +sync_type_root "")))
(assert-list-eq "what is at the top" '(("a" "d") ("one.txt" "f")) (sort (si-folder "") (lambda (a b) (cmp (first a) (first b)))))
(assert-list-eq "and in a folder two down" '(("deep.txt" "f")) (si-folder "a/b"))

;a file in parts, each from where the last ended, its mode when it is whole
(assert-eq "the first part" 0 (first (si-ask +sync_type_put "parts.txt\nabc" 0 8 0o755)))
(assert-eq "one not from where that ended is not taken" -3 (first (si-ask +sync_type_put "parts.txt\nxx" 6 8)))
(assert-eq "nor then the one that is, it starts again" -3 (first (si-ask +sync_type_put "parts.txt\ndefgh" 3 8)))
(assert-eq "from its start" 0 (first (si-ask +sync_type_put "parts.txt\nabc" 0 8 0o755)))
(assert-eq "nor a part of another" -3 (first (si-ask +sync_type_put "other.txt\ndefgh" 3 8)))
(si-ask +sync_type_put "parts.txt\nabc" 0 8 0o755)
(assert-eq "and the rest, a line in it" 0 (first (si-ask +sync_type_put "parts.txt\nd\nfgh" 3 8 0o755)))
(assert-eq "is the file" "abcd\nfgh" (si-there "parts.txt"))
(unless (eql (os) 'Windows)
	(assert-eq "with its mode" 0o755 (logand (elem-get (pii-fstat (cat si_root "/parts.txt")) +fstat_mode) +file_mode_perms))
	(assert-eq "a mode of nothing is no mode" -2 (first (si-ask +sync_type_mode "parts.txt" 0 0 0)))
	(assert-eq "nor one of a file not there" -2 (first (si-ask +sync_type_mode "nowhere.txt" 0 0 0o644))))
(assert-eq "a file of no name is refused" -2 (first (si-ask +sync_type_put "no name" 0 7)))
(assert-eq "the machine's own key is never written" -2 (first (si-ask +sync_type_put "mesh_key\nk" 0 1)))

;a file removed goes with the folders it leaves empty
(assert-eq "a remove" 0 (first (si-ask +sync_type_del "a/b/deep.txt")))
(assert-eq "of it, and of what it was in" :nil (sync-kind si_root "a"))
(assert-eq "and no more" "one" (si-there "one.txt"))

;a waypoint said and not then the tree here is not noted; one that is, is
(defq si_way (# (sync-waypoint-text "cccc" 300 %0)))
(si-ask +sync_type_from (si_way "another top"))
(assert-eq "not the tree of that waypoint" -7 (first (si-ask +sync_type_waypoint "")))
(assert-eq "so none is noted" :nil (sync-waypoint si_root))
(si-ask +sync_type_from (si_way (sync-top si_root)))
(assert-eq "the tree of it" 0 (first (si-ask +sync_type_waypoint "")))
(assert-eq "is noted" "cccc" (first (sync-waypoint si_root)))
(assert-eq "its own machine may tell it to offer it" 0 (first (si-ask +sync_type_spread "")))
;as the herd it is taken by a newer waypoint alone
(assert-eq "the herd's, no newer, is refused" -6 (first (si-ask +sync_type_from (si_way "x") 0 0 1)))
(assert-eq "but what is asked after as its own machine is not" 0 (first (si-ask +sync_type_root "")))

(assert-eq "told to go" 0 (first (si-ask +sync_type_quit "")))
(while (nempty? (sync-services si_name)) (task-sleep 1000))
(pii-remove si_root)
