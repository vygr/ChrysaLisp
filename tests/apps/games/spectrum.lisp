(report-header "Spectrum: the Z80 starts the ROM, and a game loads from its tape")
(defq *app_root* "apps/games/spectrum/")
(import "lib/consts/scodes.inc")
(import "apps/games/spectrum/machine.inc")

;the Z80 is held in VP registers for a frame, apps/games/spectrum/z80.inc.
;Each opcode was checked against FUSE's tests and the whole of zexall; what
;this keeps is that the machine as a whole still works: the ROM tests the
;memory, clears the screen and says who made it, each frame's interrupt
;counted in FRAMES, and a game's tape is read to its end by the ROM's
;loader, typed in as a user would

(defun sp-line (m y)
	;the 32 bytes of pixel line y of the screen, summed
	(defq at (logior 0x4000 (<< (logand y 0xc0) 5) (<< (logand y 7) 8) (<< (logand y 0x38) 2)))
	(reduce! (lambda (sum) (+ sum (zx-peek m (+ at (!))))) '() 0 0 32))

(defun sp-frames (m tape n &optional script)
	; (sp-frames machine tape n [script]) -> script
	;n frames, the keys of the script held as it says, the tape read when
	;the ROM asks for it
	(setd script '())
	(defq keys (zx-key-map) joys (zx-joy-map))
	(times n
		(when (nempty? script)
			(defq step (first script))
			(zx-keys m (second step) keys joys)
			(elem-set step 0 (dec (first step)))
			(when (<= (first step) 0) (setq script (rest script))))
		(while (= (zx-run m) +zx_stop_tape) (zx-tape-trap m tape)))
	script)

(defq sp_rom (load "apps/games/spectrum/data/48.rom"))

;the screen is drawn with a character's width of border all round, 8
;pixels, in the border's colour. A machine just reset has its border
;white and its screen all 0, black, so the edge between them shows
(import "gui/lisp.inc")
(defq sp_canvas (Canvas +zx_width +zx_height))
(zx-render sp_canvas (zx-machine sp_rom) 0 1)
(defq sp_s (memory-stream))
(pixmap-write (getf sp_canvas +canvas_pixmap 0) sp_s 32)
(stream-seek sp_s 0 +from_start)
(defq sp_px (read-blk sp_s 100000000))
(defun sp-at (x y) (get-uint sp_px (+ (- (length sp_px) (* +zx_width +zx_height 4)) (* 4 (+ (* y +zx_width) x)))))
(assert-true "the border is all round, a character wide"
	(every (# (= (sp-at (first %0) (second %0)) (sp-at 0 0))) '((7 7) (264 0) (271 207) (0 200) (7 100) (264 100) (100 7) (100 200))))
(assert-true "and the screen is in from it by 8 each way"
	(every (# (/= (sp-at (first %0) (second %0)) (sp-at 0 0))) '((8 8) (263 8) (8 199) (263 199))))

(defq sp_m (zx-machine sp_rom))
(sp-frames sp_m :nil 100)
(assert-true "the ROM has the Z80 in its interrupt mode 1" (= 1 (getf sp_m +zx_im)))
(defq sp_frames (zx-peek16 sp_m 0x5c78))
(sp-frames sp_m :nil 10)
(assert-eq "each frame's interrupt counts in FRAMES" 10 (- (zx-peek16 sp_m 0x5c78) sp_frames))
(assert-true "the screen is clear but for its last line"
	(some! (# (= 0 (sp-line sp_m (!)))) '() :t 0 184))
(assert-true "and that has the words of who made it" (> (sp-line sp_m 188) 0))

;a game, LOAD "" typed in, the ROM's loader trapped and its blocks put
;in memory at once, the code it then runs is in RAM
(defq sp_tape (list (zx-tap-blocks (load "apps/games/spectrum/data/Pyjamarama.tap")) 0))
;a block is its length in two bytes and so many more, the last what there is
(assert-list-eq "the blocks of a tape of none, of half a length, of one, and of one cut short" '(() () ("ab") ("ab" "c"))
	(map (const zx-tap-blocks) '("" "\x02" "\x02\x00ab" "\x02\x00ab\x05\x00c")))
(zx-reset sp_m)
(setf sp_m +zx_trap 1)
(sp-frames sp_m sp_tape 100)
(defq sp_script (list))
(each (lambda (codes) (push sp_script (list 4 codes) (list 8 '())))
	(list (list +sc_j) (list +sc_lctrl +sc_p) (list +sc_lctrl +sc_p) (list +sc_return)))
(sp-frames sp_m sp_tape 200 sp_script)
(assert-eq "every block of it was read" 6 (second sp_tape))
(assert-true "and the game runs, from RAM" (>= (getf sp_m +zx_pc) 0x4000))
