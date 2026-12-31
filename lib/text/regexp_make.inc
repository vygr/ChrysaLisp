;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp's pattern as native code of its own
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././asm/asm.inc")
(import "././asm/jit.inc")
(import "./regexp_ops.inc")

;module
(env-push)

;what the code of one depends on besides its steps, a change to any of them
;is another name
(defq +scan_made_by ''("lib/text/regexp_make.inc" "lib/text/regexp_scan.inc" "lib/asm/ops.inc"
	"lib/asm/vpopt.inc" "lib/asm/assign.inc" "lib/trans/trans.inc") +scan_dir "lib/text/jit/")

(defun scan-steps (prog classes)
	; (scan-steps prog classes) -> (run_step (step ...))
	;the steps of a chain as (rx-scan) takes them. Where a failure goes is
	;what is known of the places between: after a run, the first to take any,
	;none in it will do; in tests of one character each, each of a class in
	;the one that failed, none up to that character will
	(defq run_step -1 taken 0 leads (list) steps (list))
	(each (lambda ((kind a least most))
			(defq cls (if (or (<= kind +rx_out) (= kind +rx_word) (= kind +rx_lit)) (elem-get classes a) "") nul (find (char 0) cls)
				to (if (>= run_step 0) ''fail_run ''fail))
			(cond
				((<= kind +rx_any)
					(and leads (= kind +rx_in) (= least most 1)
						(every (lambda (lead) (every (# (find %0 cls)) lead)) leads) (setq to ''fail_at))
					(push steps (list kind a (if (and (/= kind +rx_any) (= (length cls) 1)) (code cls) -1)
						(if (cond ((= kind +rx_in) nul) ((= kind +rx_out) (not nul)) (:t)) :t :nil)
						least most (and (= taken 0) (= least 1) (/= way +rx_way_any)) to))
					(and (= taken 0) (= most -1) (setq run_step (!)))
					(if (and leads (= kind +rx_in) (= least most 1)) (push leads cls) (setq leads :nil))
					(++ taken))
				(:t (if (= kind +rx_lit) (setq leads :nil taken (inc taken)))
					;^ of the text failing, no later place can pass it
					(and (= kind +rx_bol) (= a +rx_text) (setq to ''none))
					(push steps (list kind (if (= kind +rx_lit) (cat "'" (str (map (const code) cls))) a) -1 (if nul :t :nil) least 0 :nil to)))))
		(partition prog 4))
	(list run_step steps))

(defun scan-make ()
	; (scan-make) -> str
	;which make of this file and of what it stands on, worked out once a node
	(defq files (cat +scan_made_by (list (cat "lib/trans/" (second (split (load-path) "/")) ".vp"))))
	(memoize :make (slice (sha256 (apply (const cat) (map (# (ifn (load %0) "")) files))) 0 4) 1))

(defun regexp-native (meta)
	; (regexp-native meta) -> meta
	;a compiled pattern that is a chain given native code of its own, kept
	;for all who have it: made the first time a machine meets it, and found
	;after. One that can not be is left as it is
	(when (and meta (= (elem-get meta 7) +rx_tier_chain) (num? (elem-get meta 11)))
		(bind '(& & way & prog classes &ignore) meta)
		(bind '(run_step steps) (scan-steps prog classes))
		(defq text (cat "(include \qlib/text/regexp_scan.inc\q)\n(rx-scan '|name| " (str way) " " (str (length classes)) " " (str run_step)
				" (list" (apply (const cat) (map (# (cat "\n\t(list " (join (map (const str) %0) " ") ")")) steps)) "))\n")
			name (cat +scan_dir (hex-encode (scan-make)) "_" (hex-encode (slice (sha256 text) 0 12))))
		(elem-set meta 11 (jit-native name (replace-str text "|name|" name))))
	meta)

;module
(export-symbols '(regexp-native))
(env-pop)
