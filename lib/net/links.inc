;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/net/links.inc - the links of this node
;
; (net-links) gives what the node knows of each link it has, shared memory
; to a node of this machine or TCP to one of another, a str each with
; the fields of +link, service/net/struct.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/net/struct.inc")

(ffi "service/net/lisp_links" net-links)
; (net-links) -> (link ...)

