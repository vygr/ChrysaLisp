;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, what the caves ask of a cell, reef_body.shader, read from a
; table of the cells near a chunk, for a kernel run over a grid of
; places: every place of a cell asks the same of it, and of its
; neighbours, and the hashes of that were most of the reef's field.
; The table is made by chunk.inc of the functions of reef_cells.shader,
; so each number is the one the hash gives, to the bit; a cell not in
; it is worked out of its hash as ever. 27 numbers a cell and level:
; its junction, 3; has it a tunnel the way of 3 to 7, 1 or 0, 5; how
; each bends, 15; has it a chamber, 1; and how big, 3. Text for a
; kernel's, after reef_cells.shader and before reef_body.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer reef_table :float :read)

;the table's first cell, across and along, and how many it has each way,
;of the three levels, -2 to 0
(definput :int reef_x0 0)
(definput :int reef_z0 0)
(definput :int reef_nx 0)
(definput :int reef_nz 0)

;where a cell's numbers are in the table, under 0 if it is not in it
(defun reef_at :int (:vec3 c)
	(defq x (- (int (:x c)) reef_x0) z (- (int (:z c)) reef_z0) l (+ (int (:y c)) 2) o -1)
	(when (and (>= x 0) (< x reef_nx) (>= z 0) (< z reef_nz) (>= l 0) (< l 3))
		(setq o (* 27 (+ x (* reef_nx (+ l (* 3 z)))))))
	o)

(defun cell_junction :vec3 (:vec3 c)
	(defq at (reef_at c) o (vec3 0.0))
	(if (< at 0)
		(setq o (junction c))
		(setq o (vec3 (elem-get reef_table at) (elem-get reef_table (+ at 1)) (elem-get reef_table (+ at 2)))))
	o)

(defun cell_linked :bool (:vec3 c :float k)
	(defq at (reef_at c) o :nil)
	(if (< at 0)
		(setq o (linked c k))
		(setq o (> (elem-get reef_table (+ at (int k))) 0.5)))
	o)

(defun cell_bend :vec3 (:vec3 c :float k)
	(defq at (reef_at c) o (vec3 0.0))
	(if (< at 0)
		(setq o (bend c k))
		(progn
			(setq at (+ at 8 (* 3 (- (int k) 3))))
			(setq o (vec3 (elem-get reef_table at) (elem-get reef_table (+ at 1)) (elem-get reef_table (+ at 2))))))
	o)

(defun cell_chamber_there :float (:vec3 c)
	(defq at (reef_at c) o 0.0)
	(if (< at 0)
		(setq o (chamber_there c))
		(setq o (elem-get reef_table (+ at 23))))
	o)

(defun cell_chamber_size :vec3 (:vec3 c)
	(defq at (reef_at c) o (vec3 0.0))
	(if (< at 0)
		(setq o (chamber_size c))
		(setq o (vec3 (elem-get reef_table (+ at 24)) (elem-get reef_table (+ at 25)) (elem-get reef_table (+ at 26)))))
	o)
