;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A WAD, the file the levels of a game of its kind come in: a head, its
; lumps one after another, and a directory of them, a name of 8 letters, where
; each is and how long. Read here, as a file, a lump at a time, as it is
; wanted, (wad-open) and (wad-lump).
;
; A level is a lump of its name, E1M1 or MAP01, and the lumps after it:
; its things, lines, their sides, the corners they are between, the
; sectors, rooms of a floor and a ceiling, and the tree a node builder made
; of it, its segs, the pieces of the lines, the subsectors, the leaves of
; the tree, each a convex run of segs, and its nodes, (wad-level). The tree
; is made a bsp of lib/math/bsp.inc, its leaves the subsectors.
;
; Its pictures are of the one palette, a byte a pixel: the palette and the
; maps of it to darker, (wad-palette), (wad-colormap); a flat is 64 by 64
; of them in rows, (wad-flat); a patch, a wall's part or a thing's look, is
; columns of runs, each where it starts and its bytes, (wad-picture); a
; wall's texture is patches laid over each other, by TEXTURE1 and TEXTURE2
; and the patches' names in PNAMES, (wad-textures), made by
; (wad-texture). A picture here is its columns, each a str of indexes and
; one of where there is a pixel, 255, and where none, 0: the column a run
; of the lump, so a run is put in by one (splice).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/bsp.inc")
(import "./level.inc")

;module
(env-push)

;the bytes of a directory's entry and of the head; and of a record of each
;lump of a level, and how many shorts it is
(defq +wad_entry 16 +wad_head 12 +wad_vertex 4 +wad_line 14 +wad_side 30 +wad_sector 26
	+wad_seg 12 +wad_leaf 4 +wad_node 28 +wad_thing 10
	;a run of 256 pixels there, and the most a picture's column runs to
	+wad_ones (pad "" 256 "\xff") +wad_zeros (pad "" 256 "\x00")
	;a line's side not there, and a node's kid that is a leaf
	+wad_none 0xffff +wad_leaf_bit 0x8000
	;the lumps of a level after its name, in turn
	+wad_level_lumps ''("THINGS" "LINEDEFS" "SIDEDEFS" "VERTEXES" "SEGS"
		"SSECTORS" "NODES" "SECTORS"))

(defq +wad_ones64 (slice +wad_ones 0 64))

(defun wad-name (data at)
	; (wad-name data at) -> str
	;a name of 8 letters at a place, to its first nought, in capitals
	(defq name (slice data at (+ at 8)))
	(to-upper (if (defq end (find "\x00" name)) (slice name 0 end) name)))

(defun wad-shorts (data)
	; (wad-shorts data) -> nums
	;the shorts of a lump, signed
	(nums-convert (push (shorts) data) (nums) :t))

(defun wad-ushorts (data)
	; (wad-ushorts data) -> nums
	;the shorts of a lump, not signed
	(nums-convert (push (shorts) data) (nums)))

(defun wad-open (path)
	; (wad-open path) -> :nil | wad
	;a WAD file, its stream and its directory: (stream names ats sizes
	;index), index an Fmap of each name to its last lump, :nil if it is
	;not one
	(when (and (defq stream (file-stream path))
			(defq head (read-blk stream +wad_head))
			(= (length head) +wad_head)
			(find (slice head 0 4) '("IWAD" "PWAD")))
		(defq count (code head 4 4) at (code head 4 8))
		(stream-seek stream at +from_start)
		(when (= (length (defq dir (read-blk stream (* count +wad_entry)))) (* count +wad_entry))
			(defq names (list) ats (nums) sizes (nums) index (Fmap 101))
			(times count
				(defq e (* (!) +wad_entry) name (wad-name dir (+ e 8)))
				(push names name)
				(push ats (code dir 4 e))
				(push sizes (code dir 4 (+ e 4)))
				(. index :insert name (!)))
			(list stream names ats sizes index))))

(defun wad-find (wad name)
	; (wad-find wad name) -> :nil | lump
	;the last lump of a name, as a game takes it
	(. (elem-get wad +wad_file_index) :find name))

(defun wad-lump (wad lump)
	; (wad-lump wad lump) -> str
	;the bytes of a lump by its index
	(enum-bind +wad_file wad stream ats sizes)
	(stream-seek stream (elem-get ats lump) +from_start)
	(ifn (read-blk stream (elem-get sizes lump)) ""))

(defun wad-range (wad from to)
	; (wad-range wad from to) -> Fmap
	;the lumps between two markers, F_START and F_END say, each name its
	;last there; empty if there are none
	(enum-bind +wad_file wad names)
	(defq out (Fmap 101) inside :nil)
	(each (lambda (name)
			(cond
				((eql name from) (setq inside :t))
				((eql name to) (setq inside :nil))
				((and inside (not (ends-with "_START" name)) (not (ends-with "_END" name)))
					(. out :insert name (!)))))
		names)
	out)

(defun wad-order (wad from to)
	; (wad-order wad from to) -> (name ...)
	;the names of the lumps between two markers, in the order they are
	(enum-bind +wad_file wad names)
	(defq out (list) inside :nil)
	(each (lambda (name)
			(cond
				((eql name from) (setq inside :t))
				((eql name to) (setq inside :nil))
				((and inside (not (ends-with "_START" name)) (not (ends-with "_END" name)))
					(push out name))))
		names)
	out)

(defun wad-texture-names (wad)
	; (wad-texture-names wad) -> (name ...)
	;the walls' textures' names, in the order of TEXTURE1 then TEXTURE2
	(defq out (list))
	(each (lambda (tname)
			(when (defq lump (wad-find wad tname))
				(defq data (wad-lump wad lump))
				(times (code data 4 0)
					(push out (wad-name data (code data 4 (+ 4 (* (!) 4))))))))
		'("TEXTURE1" "TEXTURE2"))
	out)

(defun wad-levels (wad)
	; (wad-levels wad) -> (name ...)
	;the levels, each a name with its THINGS after it
	(enum-bind +wad_file wad names)
	(defq out (list))
	(each (lambda (name)
			(if (eql (elem-get names (min (inc (!)) (dec (length names)))) "THINGS") (push out name)))
		names)
	out)

(defun wad-sides (data)
	; (wad-sides data) -> ((xoff yoff upper lower middle sector) ...)
	(map! (lambda ()
			(defq at (* (!) +wad_side))
			(list (sign-extend (code data 2 at) 16) (sign-extend (code data 2 (+ at 2)) 16)
				(wad-name data (+ at 4)) (wad-name data (+ at 12)) (wad-name data (+ at 20))
				(code data 2 (+ at 28))))
		'() 0 (/ (length data) +wad_side)))

(defun wad-sectors (data)
	; (wad-sectors data) -> ((floor ceiling floor_flat ceiling_flat light special tag) ...)
	(map! (lambda ()
			(defq at (* (!) +wad_sector))
			(list (sign-extend (code data 2 at) 16) (sign-extend (code data 2 (+ at 2)) 16)
				(wad-name data (+ at 4)) (wad-name data (+ at 12))
				(code data 2 (+ at 20)) (code data 2 (+ at 22)) (code data 2 (+ at 24))))
		'() 0 (/ (length data) +wad_sector)))

(defun wad-kid (kid)
	; (wad-kid kid) -> kid
	;a node's kid as a bsp has it
	(if (/= 0 (logand kid +wad_leaf_bit)) (bsp-leaf-kid (logand kid (lognot +wad_leaf_bit))) kid))

(defun wad-bsp (data)
	; (wad-bsp data) -> bsp
	;the nodes as a bsp of lib/math/bsp.inc: each its line, a point and a
	;way, and its kids, the right its front, a leaf one with the leaf bit.
	;The root is the last. A level of one subsector has no nodes: its bsp
	;is that leaf
	(defq ns (wad-ushorts data) count (/ (length ns) 14) lines (doubles) kids (nums))
	(times count
		(defq at (* (!) 14))
		(push lines (n2d (sign-extend (elem-get ns at) 16)) (n2d (sign-extend (elem-get ns (inc at)) 16))
			(n2d (sign-extend (elem-get ns (+ at 2)) 16)) (n2d (sign-extend (elem-get ns (+ at 3)) 16)))
		(push kids (wad-kid (elem-get ns (+ at 12))) (wad-kid (elem-get ns (+ at 13)))))
	(list lines kids (if (> count 0) (dec count) (bsp-leaf-kid 0))))

(defun wad-level (wad name)
	; (wad-level wad name) -> :nil | Fmap
	;a level by its name: :things a nums of x y angle type flags each,
	;:lines a nums of v1 v2 flags special tag right left each, a side not
	;there +wad_none, :sides and :sectors as (wad-sides) and (wad-sectors),
	;:corners a doubles of x y each, :segs a nums of v1 v2 angle line side
	;offset each, :leaves a nums of count first each, and :bsp
	(when (and (defq at (wad-find wad name)) (< (+ at 8) (length (elem-get wad +wad_file_names))))
		(defq level (Fmap 11) names (elem-get wad +wad_file_names))
		(when (every (# (eql %0 (elem-get names (+ at (!) 1)))) +wad_level_lumps)
			(bind '(things lines sides corners segs leaves nodes sectors)
				(map! (lambda (&ignore) (wad-lump wad (+ at (!) 1))) (list +wad_level_lumps)))
			(.-> level
				(:insert :things (wad-shorts things))
				(:insert :lines (wad-ushorts lines))
				(:insert :sides (wad-sides sides))
				(:insert :corners (nums-convert (wad-shorts corners) (doubles)))
				(:insert :segs (wad-shorts segs))
				(:insert :leaves (wad-ushorts leaves))
				(:insert :bsp (wad-bsp nodes))
				(:insert :sectors (wad-sectors sectors))))))

(defun wad-palette (wad)
	; (wad-palette wad) -> :nil | nums
	;the first palette, each of 256 its 0xffrrggbb
	(when (defq lump (wad-find wad "PLAYPAL"))
		(defq data (wad-lump wad lump))
		(apply (const nums) (map! (lambda ()
				(defq at (* (!) 3))
				(+ 0xff000000 (<< (code data 1 at) 16) (<< (code data 1 (inc at)) 8) (code data 1 (+ at 2))))
			'() 0 256))))

(defun wad-colormap (wad)
	; (wad-colormap wad) -> :nil | str
	;the maps of the palette, 34 of 256, each to the index of a darker
	;colour, the first as bright as it is, the 32nd black
	(if (defq lump (wad-find wad "COLORMAP")) (wad-lump wad lump)))

(defun wad-flat (data)
	; (wad-flat data) -> (64 64 0 0 columns masks)
	;a flat, 64 by 64, as a picture: its columns are its rows, as a floor
	;has them, across the map's x
	(defq cols (map! (# (slice data (* (!) 64) (* (inc (!)) 64))) '() 0 64))
	(list 64 64 0 0 cols (map! (# +wad_ones64) '() 0 64)))


(defun wad-post (col mask y run_at run_len data h)
	; (wad-post col mask y run_at run_len data h) -> (col mask)
	;a run of a patch put in a column at y, what is off its ends left out
	(defq y0 (max y 0) y1 (min (+ y run_len) h))
	(if (< y0 y1)
		(list (splice col data (nums 0 y0 (+ run_at (- y0 y)) (+ run_at (- y1 y)) y1 h))
			(splice mask +wad_ones (nums 0 y0 0 (- y1 y0) y1 h)))
		(list col mask)))

(defun wad-patch-into (cols masks data ox oy w h)
	; (wad-patch-into cols masks data ox oy w h)
	;a patch's runs laid into the columns of a picture w by h, its top
	;left at ox oy: a run is a byte of where it starts down the column, one
	;of how many, a byte not used, its bytes and a byte not used, to a
	;start of 255. A start no more than the last's is that much below it,
	;a tall patch's
	(defq pw (code data 2 0) size (length data))
	(times pw
		(when (< -1 (defq x (+ ox (!))) w)
			(defq at (code data 4 (+ 8 (* (!) 4))) top -1 col (elem-get cols x) mask (elem-get masks x))
			(while (and (< (inc at) size) (/= (defq start (code data 1 at)) 255))
				(setq top (if (<= start top) (+ top start) start))
				(defq run_len (code data 1 (inc at)))
				(when (<= (+ at 3 run_len) size)
					(bind '(c m) (wad-post col mask (+ oy top) (+ at 3) run_len data h))
					(setq col c mask m))
				(setq at (+ at 4 run_len)))
			(elem-set cols x col)
			(elem-set masks x mask))))

(defun wad-picture (data)
	; (wad-picture data) -> :nil | (w h left top columns masks)
	;a patch, a picture of columns, as a picture here, its own size and
	;where it is from its place, left and top
	(when (>= (length data) 8)
		(defq w (code data 2 0) h (code data 2 2))
		(when (and (< 0 w 4096) (< 0 h 4096) (<= (+ 8 (* w 4)) (length data)))
			(defq cols (map! (# (pad "" h "\x00")) '() 0 w) masks (map! (# (pad "" h "\x00")) '() 0 w))
			(wad-patch-into cols masks data 0 0 w h)
			(list w h (sign-extend (code data 2 4) 16) (sign-extend (code data 2 6) 16) cols masks))))

(defun wad-textures (wad)
	; (wad-textures wad) -> Fmap
	;the walls' textures by name, each (w h ((patch_lump ox oy) ...)), of
	;TEXTURE1 then TEXTURE2, a patch by its lump of P_START to P_END, or
	;any if not there
	(defq out (Fmap 101) patches (wad-range wad "P_START" "P_END") pnames (list))
	(when (defq lump (wad-find wad "PNAMES"))
		(defq data (wad-lump wad lump))
		(setq pnames (map! (lambda ()
				(defq name (wad-name data (+ 4 (* (!) 8))))
				(ifn (. patches :find name) (wad-find wad name)))
			'() 0 (code data 4 0))))
	(each (lambda (tname)
			(when (defq lump (wad-find wad tname))
				(defq data (wad-lump wad lump))
				(times (code data 4 0)
					(defq at (code data 4 (+ 4 (* (!) 4))) count (code data 2 (+ at 20)))
					(. out :insert (wad-name data at)
						(list (code data 2 (+ at 12)) (code data 2 (+ at 14))
							(map! (lambda ()
									(defq p (+ at 22 (* (!) 10)))
									(list (elem-get pnames (code data 2 (+ p 4)))
										(sign-extend (code data 2 p) 16) (sign-extend (code data 2 (+ p 2)) 16)))
								'() 0 count))))))
		'("TEXTURE1" "TEXTURE2"))
	out)

(defun wad-texture (wad texture)
	; (wad-texture wad (w h patches)) -> (w h 0 0 columns masks)
	;a wall's texture made, its patches laid over each other in turn
	(bind '(w h patches) texture)
	(defq cols (map! (# (pad "" h "\x00")) '() 0 w) masks (map! (# (pad "" h "\x00")) '() 0 w))
	(each (lambda ((lump ox oy))
			(if lump (wad-patch-into cols masks (wad-lump wad lump) ox oy w h)))
		patches)
	(list w h 0 0 cols masks))

;module
(export-symbols '(wad-open wad-find wad-lump wad-range wad-order wad-texture-names wad-levels wad-level
	wad-palette wad-colormap wad-flat wad-picture wad-textures wad-texture))
(env-pop)
