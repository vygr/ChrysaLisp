(structure +obj 0
	(pptr vtable)
	(uint count))

;a note of an object put by to be destroyed once the one being destroyed
;is done, the next note and the object, (:obj :destroy). The last is
;followed by +destroy_note_end, not 0, which is a task destroying nothing
(structure +destroy_note 0
	(ptr next object))
(defq +destroy_note_end 1)

;a validate build takes a count above this to be a freed object
(defq +obj_count_max 0x40000000)
