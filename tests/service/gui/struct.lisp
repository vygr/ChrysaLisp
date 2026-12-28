(report-header "GUI service: what each op of the host's film decoder is given")
;nothing before it, so what it needs and does not import is an error here
(import "service/gui/struct.inc")
(import "gui/pixmap/lisp.inc")
(import "gui/canvas/lisp.inc")

;a frame is put in a pixmap, and the others are given bytes: each refuses
;the other's before the host is asked, so no decoder is made here
(ffi "service/gui/lisp_video" gs-video)
(defq gs_pixmap (getf (Canvas 4 4) +canvas_pixmap 0))
(assert-error "a frame into a str" (gs-video +gui_video_frame 0 "bytes" 0) "(gui-video op handle data n) wrong_types")
(assert-error "a decoder opened with a pixmap" (gs-video +gui_video_open 0 gs_pixmap 0) "(gui-video op handle data n) wrong_types")
(assert-error "a packet that is one" (gs-video +gui_video_decode 0 gs_pixmap 0) "(gui-video op handle data n) wrong_types")
(assert-error "or closed with one" (gs-video +gui_video_close 0 gs_pixmap 0) "(gui-video op handle data n) wrong_types")
(assert-error "a canvas is not its pixmap" (gs-video +gui_video_frame 0 (Canvas 4 4) 0) "(gui-video op handle data n) wrong_types")
(assert-error "when it is shown left out" (gs-video +gui_video_decode 0 "bytes") "(gui-video op handle data n) wrong_types")
