(report-header "Whiteboard pointers: the library by itself, on a node with no desktop")
;nothing before it, so what it needs and does not import is an error here
(import "lib/cwb/pointer.inc")

(assert-eq "a pointer's id is its device over its contact" (<< 1 +gui_device_shift) +ptr_contacts)
