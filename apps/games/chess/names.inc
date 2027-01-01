;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, names only: how big its board is and what there is on the table.
; The length is lib/nest's, 40 a metre as Voxel has it, so this is a board
; for giants, and glass and its light are as they are there. The top of the
; board is at 0, x along the files, a to h, and z away from white, so white
; sits at the low z.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/lit_names.inc")

(defq
	;how big a square is, half the board, half of it with the line of inlay about it, and with its frame
	+set_square 40 +set_half 160 +set_inlay 162 +set_frame 188
	;how far down the table is, half how thick it is, and how big round
	+set_table_down 20 +set_table_thick 12 +set_table_big 420
	;how far from the middle of the board the men of a side who are taken stand, on the table behind their own
	;edge of it, the rank next to it, and how much further the one behind that
	+set_aside 204 +set_aside_next 34
	;where the lamp stands, off to the side of both chairs, and how high over the squares it shines from
	+set_lamp_x -310 +set_lamp_high 210
	;where the chess clock is, over on the other side of the board, the foot of its face, and how high off the table
	;that is; half how thick it is, half how high and half how long, and how far its dials are from its middle
	+set_clock_x 200 +set_clock_up 6 +set_clock_thick 28 +set_clock_high 40 +set_clock_long 76 +set_clock_dial 37
	;and how many times as big a piece is as it is drawn, ./pieces.inc, where a square is 10
	+set_scale 4)

;what each part of all that is on the table is of, a stuff of the app's own, so that it may be picked: of a side's
;three, its pieces, their trim and their jewels, white's and then black's; the board's; the table, and the
;lamp that stands on it, its brass, its shade and what shines under that; and the faces and hands of the clock, and its hands of seconds,
;whose case is of what the board's frame is, and its rims of the lamp's brass
(enums +part +vox_mat_own_first
	(group white (enum white_body white_trim white_jewel))
	(group black (enum black_body black_trim black_jewel))
	(enum light dark frame inlay table lamp_brass lamp_shade lamp_light clock_face clock_hand clock_second)
	;and the marks on the squares, by what they mean
	(enum may take picked))
