;;;;;;;;;;;;;;;;;;
; boot image tools
;;;;;;;;;;;;;;;;;;

;module
(env-push)

(import "././asm/lisp.inc")

(enums +blob 0
	(enum body links refs))

;what an install's boot image, the VP64 one, holds of all the functions
;there are. One that is not in it is bound from its file under obj/ the
;first time it is asked for, so it need only hold what an install binds
;before it has built anything:
;the kernel and Lisp, in these folders, and these few besides, the font,
;pixmap and path classes Lisp's boot asks for, the crypto a machine's key is
;made with and the Net service's sockets, the regexp's two, which cut a
;command line at its | and find a build's errors, the sums and the packers
;the waypoint an install notes is worked out with, and the translators to
;each CPU and the parser of VP text, so an install translates with them.
;What they call comes in with them. Every function an install binds is
;here: one that is not is made from whatever VP text of it lies under
;obj/, of a build before on a machine that had one, and of other
;arguments than this source gives it if that was old. A function added
;here goes with a new snapshot.zip, tests/system/test_snapshot.lisp, and
;a new clone of the tree must install, with no function file left under
;obj/vp64/VP64/ but the apps' own
(defq +boot_folders ''("sys/" "class/")
	+boot_extras ''(gui/font/flush gui/path/create gui/path/type gui/path/vtable
		gui/pixmap/as_argb gui/pixmap/deinit gui/pixmap/from_argb32 gui/pixmap/lisp_as_argb
		gui/pixmap/lisp_from_argb32 gui/pixmap/lisp_read gui/pixmap/lisp_shared
		gui/pixmap/lisp_to_argb32 gui/pixmap/lisp_write gui/pixmap/to_argb gui/pixmap/to_argb32
		gui/pixmap/vtable gui/view/get_prop gui/view/ref_prop
		lib/crypto/gf25519_mul lib/crypto/random_bytes lib/crypto/sha256_blocks lib/crypto/sha512_blocks
		service/net/lisp_accept service/net/lisp_close service/net/lisp_connect service/net/lisp_listen
		service/net/lisp_poll service/net/lisp_recv service/net/lisp_send
		lib/text/regexp_search lib/text/regexp_lines
		lib/hash/adler32 lib/hash/crc32
		lib/streams/deflate_fixed lib/streams/huffman_symbol lib/streams/inflate_codes
		lib/streams/lz4_read lib/streams/lz4_write
		lib/trans/arm64 lib/trans/la64 lib/trans/riscv64
		lib/trans/vp64 lib/trans/x86_64_amd64 lib/trans/x86_64_win64
		lib/trans/vp_parse))

(defun boot-funcs (funcs &optional all)
	; (boot-funcs funcs [all]) -> funcs
	;those of these functions an install's boot image holds, every one of
	;them with all
	(if all funcs
		(filter (lambda (fn_path)
				(or (some (# (starts-with %0 fn_path)) +boot_folders) (find (sym fn_path) +boot_extras)))
			funcs)))

(defun image-funcs (funcs cpu)
	; (image-funcs funcs cpu) -> funcs
	;those of these functions the boot image of a CPU holds, besides the
	;loader, the statics and the kernel, and what they call, which every
	;image has. The VP64 one is what an install runs, and what a node of a
	;CPU with no translator runs: it holds what an install binds before it
	;has built anything. A native one is made by an install, after it has
	;built the rest, so it holds only the loader, and what it calls, and the
	;loader binds the rest as it is asked for: what runs while it loads must
	;not be in a block it is writing, docs/vm/vp_functions.md
	(if (eql cpu 'vp64) (boot-funcs funcs)
		(filter (# (starts-with "sys/load/" %0)) funcs)))

(defun trans-name (cpu abi)
	; (trans-name cpu abi) -> str
	;the function that translates VP to the code of that CPU and ABI
	(cat "lib/trans/" (if (eql cpu 'x86_64) (cat "x86_64_" (to-lower (str abi))) (str cpu))))

(defun image-has? (fn_path &optional target)
	; (image-has? fn_path [target]) -> :nil | :t
	;does the boot image of a CPU hold this function, by default the one
	;running, which on the emulator is not (cpu) but (load-path)
	(nempty? (image-funcs (list (sym fn_path)) (ifn target (sym (second (split (load-path) "/")))))))

(defun func-obj-path (%0)
	(sym (cat "obj/" *cpu* "/" *abi* "/" %0)))

(defun func-refs (fobj)
	; (func-refs fobj) -> ([sym] ...)
	;the functions it links to. lib/trans/translate is the translator of the CPU
	;of this image, the loader's: its VP is the same for every CPU, so it
	;can not name one
	(defq paths (list)
		lo (get-short fobj +fn_header_links)
		po (get-short fobj +fn_header_paths))
	(while (/= lo po)
		(defq name (sym (get-cstr fobj (+ (get-long fobj lo) lo))))
		(push paths (if (eql name 'lib/trans/translate) (sym (trans-name *cpu* *abi*)) name))
		(setq lo (+ lo +ptr_size)))
	paths)

(defun func-load (name)
	; (func-load name) -> (body links refs)
	;cache loading of function blobs etc
	(or (get name *blob_map*)
		(progn
			(unless (defq fobj (load (func-obj-path name)))
				(throw "No such file !" (func-obj-path name)))
			;its length in the image a whole number of the CPU's code
			;alignment, dead space after its links, so the next starts on
			;it too: its paths, which made its file one, are dropped. And
			;:sys_load :init, the first of the image and with no paths,
			;finds the one after it by its own end, (def-func-end)'s
			;(vp-calign): this and that are the one figure, or no boot
			(defq links_offset (get-short fobj +fn_header_links)
				paths_offset (get-short fobj +fn_header_paths)
				image_len (align paths_offset (code-align *cpu*))
				body (cat (char -1 +ptr_size) (char image_len +short_size)
					(slice fobj +fn_header_entry links_offset))
				links (cat (slice fobj links_offset paths_offset)
					(pad "" (- image_len paths_offset) (char 0 +byte_size))))
			(def *blob_map* name (list body links (func-refs fobj))))))

(defun boot-image (&optional *funcs* *abi* *cpu*)
	(setd *funcs* (list) *abi* (abi) *cpu* (cpu))
	(defq *blob_map* (env 31) zero (cat (char 0 +ptr_size) (char 0 +int_size)))
	(unless (list?? *funcs*) (setq *funcs* (list *funcs*)))
	;all functions required and requested
	(defq boot_funcs (merge (list
				;must be first function !
				'sys/load/init
				;must be second function !
				'sys/statics/statics
				;must be included !
				'sys/kernel/kernel
				;and the heap's free, with the init and alloc the kernel
				;calls: the three that know how a heap's cells are set out
				;are of the one build, sys/heap/class.inc. A normal build
				;calls it from nowhere, a validate function bound later does
				'sys/heap/free)
			(map (const sym) *funcs*)))
	;load refs recursively
	;giving way as it goes, an image is a thousand of these
	(each-mergeable
		(# (merge boot_funcs (elem-get (func-load %0) +blob_refs)) (task-slice))
		boot_funcs)
	;sort into order, leaving the init/statics first !
	(sort boot_funcs (const cmp) 2)
	;list of function blobs and links in order
	;list of offsets of header and link sections
	(defq blobs (map (# (get %0 *blob_map*)) boot_funcs)
		header_offsets (list) links_offsets (list))
	(reduce (lambda (offset (body links refs))
			(push header_offsets offset)
			(push links_offsets (setq offset (+ offset (length body))))
			(+ offset (length links))) blobs 0)
	;create new link sections with offsets to header path
	(each (lambda (blob u)
			(elem-set blob +blob_links (apply (const cat) (push (map
							(# (char (-
										(+ (elem-get header_offsets (find %0 boot_funcs)) +fn_header_pathname)
										(+ u (* (!) +ptr_size))) +ptr_size)) (elem-get blob +blob_refs))
							;the dead space the old links ended with
							(slice (elem-get blob +blob_links) (* (length (elem-get blob +blob_refs)) +ptr_size) -1))))) blobs links_offsets)
	;build list of all sections of boot image
	(defq stream (file-stream (func-obj-path 'sys/boot_image) +file_open_write)
		blobs (push (reduce (# (push %0
						(elem-get %1 +blob_body)
						(elem-get %1 +blob_links))) blobs (list)) zero)
		boot_len (reduce (# (+ %0 (length %1))) blobs 0))
	;save size in boot image
	(elem-set blobs 0 (cat (char boot_len +long_size) (slice (first blobs) +long_size -1)))
	;write out boot image
	(each (# (write-blk stream %0)) blobs)
	(print "-> " (func-obj-path 'sys/boot_image) " (" boot_len ")")
	:nil)

;module
(export-symbols '(boot-image boot-funcs image-funcs image-has? trans-name func-obj-path +boot_extras))
(env-pop)
