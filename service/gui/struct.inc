;what the VP of the GUI service and the Lisp that calls it both go by

;the ops of (gui-video op handle data n), service/gui/lisp.vp, the decoder
;of films of the host, which lib/media/mp4.inc plays by
(enums +gui_video 0
	(enum open decode frame close))

;the flags of (gui-update mx my flags): the screen is of a new size, and, in
;the first of all, the host window is to have the whole screen
(bits +gui_update 0
	(bit resize full))

;what the host is told as its window is opened, host_gui_init_pointer and
;host_gui_init_full of src/host/gui_event.h, full the same bit as above
(bits +gui_init 0
	(bit pointer full))
