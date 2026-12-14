(report-header "Snapshot: the Windows host programs in snapshot.zip are of this host source")
;the host sources it hashes are found as it runs
;stands on the files of src/host .cpp .h .c
(import "lib/files/files.inc")
(import "lib/crypto/sha256.inc")

;Windows does not build its host programs, a Windows machine has them from
;snapshot.zip, by git or a follower's pull, so a change to src/host goes
;with a new snapshot, made with the Windows hosts by make snapshot. That
;writes the hash of the source they were made from, snapshot_host: a line
;a file of src/host in order, its path and its sha256, and the sha256 of
;all of that. A change to src/host with no new snapshot fails here
(defq sn_files (sort (filter (# (not (starts-with "." (last (split %0 "/"))))) (files-all "src/host")))
	sn_lines (apply (const cat) (map (# (cat %0 " " (to-lower (hex-encode (sha256 (load %0)))) "\n")) sn_files))
	sn_now (to-lower (hex-encode (sha256 sn_lines)))
	sn_made (trim (ifn (load "snapshot_host") "") (const (char-class " \t\r\n"))))
(assert-true "there are host sources" (> (length sn_files) 10))
(assert-eq "snapshot.zip was made from src/host as it is, make -f Makefile.mingw windows_all and make snapshot after a host change"
	sn_made sn_now)
;and it stays small: 168KB in 2026-10, when a host change had taken it to
;224KB unseen, a static libstdc++ bringing in all its exceptions. A limit
;passed is a growth to look at, and only then raised
(defq sn_size (length (load "snapshot.zip")))
(assert-true (cat "snapshot.zip is under 192KB, it is " (str (/ sn_size 1024)) "KB, look at what grew") (< sn_size (* 192 1024)))

;the id of the translator its VP64 image holds is beside it, so the code
;an install keeps for an emulated node is trusted: the tree's own, when
;its image is the tree's and this machine made that image itself. One
;installed from a snapshot of before has the image and no id of it
(import "lib/files/zip.inc")
(defq sn_zip (load "snapshot.zip") sn_list (zip-list sn_zip)
	sn_get (lambda (name)
		(defq ss (string-stream (cat "")))
		(and sn_list (defq e (zip-find sn_list name)) (zip-read sn_zip e ss) (str ss))))
(defq sn_tid (sn_get "obj/vp64/VP64/sys/trans_id"))
(assert-true "the snapshot has the id of the translator of its VP64 image" (and sn_tid (> (length sn_tid) 0)))
(and (load "obj/vp64/VP64/sys/trans_id")
	(eql (sn_get "obj/vp64/VP64/sys/boot_image") (load "obj/vp64/VP64/sys/boot_image"))
	(assert-eq "and of the tree's, its image being the tree's" (load "obj/vp64/VP64/sys/trans_id") sn_tid))
;its VP64 image holds every function an install binds besides the kernel
;and the classes, +boot_extras of lib/boot/image.inc: an install runs this
;tree's Lisp on that image before it has built anything, and a function
;not in it is not there, or is an old one of a build before. One added to
;the list with no new snapshot fails here
(import "lib/boot/image.inc")
(defq sn_image (ifn (sn_get "obj/vp64/VP64/sys/boot_image") "")
	sn_out (filter (# (not (found? sn_image (cat (str %0) "\x00")))) +boot_extras))
(assert-true "the list is of some functions" (> (length +boot_extras) 20))
(assert-eq "the snapshot's VP64 image holds every function an install binds, make it and make snapshot after one is added"
	'() sn_out)
(undef (env) 'sn_files 'sn_lines 'sn_now 'sn_made 'sn_size 'sn_zip 'sn_list 'sn_get 'sn_tid 'sn_image 'sn_out)
