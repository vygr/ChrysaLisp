;the buttons of a mouse or a pen, each its own bit, as every mouse and
;pointer message says which are held: several may be, and none is 0. A
;pen's tip is the left, and the buttons of its barrel the right and the
;middle. The bits of host_gui_buttons, src/host/gui_event.h
(bits +button 0
	(bit left middle right))

(defmacro button-bit (num)
	; (button-bit num) -> bit
	;the bit of a button from its number, 1 on, as the host tells of a press
	`(<< 1 (dec ,num)))
