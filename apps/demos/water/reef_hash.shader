;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, what the caves ask of a cell, reef_body.shader, each worked
; out of the cell's hash, reef_cells.shader, as it is asked: for a
; function Lisp calls and a shader a GPU runs. A kernel run over a
; grid of places has the same names read from a table of the cells
; near it, reef_table.shader, the numbers the same.
; No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/water/reef_cells.shader")

(defun cell_junction :vec3 (:vec3 c)
	(junction c))

(defun cell_linked :bool (:vec3 c :float k)
	(linked c k))

(defun cell_bend :vec3 (:vec3 c :float k)
	(bend c k))

(defun cell_chamber_there :float (:vec3 c)
	(chamber_there c))

(defun cell_chamber_size :vec3 (:vec3 c)
	(chamber_size c))
