(import "././list/struct.inc")

;task flags
(bits +tk_flag 0
	(bit aborted))

;the priorities a task may have, bands. A task of a band runs only when
;no task of a band before it is ready, and those of a band take turns
(enums +tk_priority 0
	(enum
		;the kernel task
		kernel
		;the out link tasks and the postman task
		out_link
		;the in link tasks
		in_link
		;the GUI task
		gui
		;bots, tasks that work by themselves for others: the Storage
		;services, their tenders and gophers. Measured, 2026-10-14, 300
		;gophers on 8 nodes with each node busy with apps: 16 s with them
		;in the band of apps, 0.19 s in this one, as with no apps at all.
		;(task-band :bot), sys/lisp.inc
		bot
		;application tasks
		app
		;background tasks, work done ahead of need: a farm's children
		;making a world a chunk at a time. (task-band :background),
		;sys/lisp.inc
		background))

(structure +tk_node +ln_node_size
	;dying is not 0 while the task is destroying an object, and is then
	;the notes of those put by to be done after it, +destroy_note_end for
	;none: each a +destroy_note, class/obj/struct.inc. print is the lists the
	;task is printing, 0 for none: each a note on the stack of its print,
	;the next note and the list, (:list :print)
	;server is the function server of another system the task binds
	;functions of first, 0 for none, (:sys_load :bind)
	(ptr stack stack_top mbox_addr lisp dying print server)
	(long time)
	(uint priority mbox_id flags)
	(align))
