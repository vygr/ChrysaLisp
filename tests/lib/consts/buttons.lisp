(report-header "Buttons: a button's bit from its number, as the host has them")
(import "lib/consts/buttons.inc")

;the numbers a press comes with and the bits a motion does are both of
;src/host/gui_event.h: left 1, middle 2, right 3, and 1 2 4
(assert-list-eq "the bits the host has" '(1 2 4) (list +button_left +button_middle +button_right))
(assert-list-eq "and those of a press's numbers" (list +button_left +button_middle +button_right) (map (# (button-bit %0)) '(1 2 3)))
(assert-eq "two held are both seen" +button_right (logand (+ (button-bit 1) (button-bit 3)) +button_right))
