;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, the reef, functions for a shader to import. How much water
; there is at a place, more than 0 in the water and less in the rock,
; near enough its distance to the rock: the seabed, outcrops of rock
; on it, and caves under it. Everything is of the place, so a chunk
; made by any child, in any order, is the same every time and meets
; its neighbours.
;
; The caves are a lattice of junctions, one in each cell, where the
; hash of its cell puts it, and tunnels between neighbours where the
; hash of the pair says so, so the two cells either side agree. Three
; levels of them: two of caves under the bed, and one over it, in the
; open water, whose junctions are all joined, the ways the auto pilot
; always has. Shafts join the levels, and open in the seabed.
;
; It all goes round every 18496 across, the noise's 289 of its lattice
; at the biggest size, 64, so every size of noise here is a whole
; number of times round it, and the cells and the chunks are too.
;
; It is three files: reef_cells.shader, its numbers and what is of a
; cell; reef_hash.shader, what the caves ask of a cell, worked out of
; its hash; and reef_body.shader, the field. A kernel run over a grid
; has the middle one from a table, reef_table.shader, chunk.inc.
; No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/water/reef_hash.shader")
(import "apps/demos/water/reef_body.shader")
