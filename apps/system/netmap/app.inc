(import "lib/task/child.inc")

;message structure

;what a node says of itself, then each of its links, as (net-links) has
;them, lib/net/links.inc, one after another
(structure +reply +node_told_size
	(nodeid system)
	(uint task_count num_links)
	;how long it has been idle, in all, and the time by its clock
	(long idle time)
	(offset links))
