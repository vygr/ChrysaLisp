;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp's pattern as native code of its own
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././asm/asm.inc")
(import "././asm/jit.inc")
(import "./regexp_ops.inc")
(import "./regexp_states.inc")

;module
(env-push)

;what the code of one depends on besides its steps, a change to any of them
;is another name
(defq +scan_made_by ''("lib/text/regexp_make.inc" "lib/text/regexp_scan.inc" "lib/text/regexp_states.inc"
	"lib/asm/ops.inc" "lib/asm/vpopt.inc" "lib/asm/assign.inc" "lib/trans/trans.inc") +scan_dir "lib/text/jit/")

(defun chain-program (steps classes)
	; (chain-program steps classes) -> (prog classes)
	;a chain's steps as the program they were made from, or one that finds
	;the same: a step that takes a count of characters is a test and the
	;splits round it, the most first, and a literal a test each character.
	;The classes are those of the tests and of a word's edges, each the once
	(defq prog (nums) used (list)
		class-of (# (ifn (find %0 used) (dec (length (push used %0))))))
	(each (lambda ((kind a least upto))
			(if (or (< kind +rx_any) (= kind +rx_word)) (setq a (class-of (elem-get classes a))))
			(cond
				((= kind +rx_lit)
					(each (# (push prog +rx_in (class-of %0) 0 0)) (elem-get classes a)))
				((> kind +rx_any) (push prog kind a least 0))
				((= least upto) (push prog kind a 0 0))
				((= least 1) (push prog kind a 0 0 +rx_split 2 1 -1))
				((= upto 1) (push prog +rx_split 2 2 1 kind a 0 0))
				((push prog +rx_split 2 3 1 kind a 0 0 +rx_split 1 -2 0))))
		(partition steps +rx_elem_size))
	(list prog used))

(defun scan-make ()
	; (scan-make) -> str
	;which make of this file and of what it stands on, worked out once a node
	(defq files (cat +scan_made_by (list (cat "lib/trans/" (second (split (load-path) "/")) ".vp"))))
	(memoize :make (slice (sha256 (apply (const cat) (map (# (ifn (load %0) "")) files))) 0 4) 1))

(defun walk-text (name prog classes)
	; (walk-text name prog classes) -> :nil | text
	;the VP of a program's states, :nil if there are too many
	(if (defq states (regexp-states prog classes))
		(cat "(include \qlib/text/regexp_scan.inc\q)\n(rx-walk '" name
			(apply (const cat) (map (# (cat "\n\t'" (str %0))) states)) ")\n")))

(defun regexp-native (meta)
	; (regexp-native meta) -> meta
	;a compiled pattern given native code of its own, of its states, kept
	;for all who have it by the name of its program and of what writes it:
	;made the first time a machine meets it, and found after. One of too
	;many states is left as it is
	(when (and meta (num? (elem-get meta +rx_meta_own)) (/= (elem-get meta +rx_meta_tier) +rx_tier_literal))
		(bind '(& & & & prog classes & tier &ignore) meta)
		(if (= tier +rx_tier_chain) (bind '(prog classes) (chain-program prog classes)))
		(defq scan_name (cat +scan_dir (hex-encode (scan-make)) "_"
			(hex-encode (slice (sha256 (str prog classes)) 0 12))))
		(elem-set meta +rx_meta_own (jit-native scan_name (# (walk-text scan_name prog classes)))))
	meta)

;module
(export-symbols '(regexp-native))
(env-pop)
