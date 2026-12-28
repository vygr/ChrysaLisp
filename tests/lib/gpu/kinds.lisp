(report-header "GPU: the kinds of a particle and of a sheet, the same to Lisp and to a shader")

(import "lib/gpu/kinds.inc")
(import "./shaders/shade_kit.inc")

(assert-list-eq "a shader has each by the number Lisp has"
	(list +particle_shard +particle_streak +particle_speck +particle_disc +particle_puff +sheet_bump +sheet_paint)
	(sk-numbers "lib/gpu/kinds.inc" '("+particle_shard" "+particle_streak" "+particle_speck" "+particle_disc" "+particle_puff"
		"+sheet_bump" "+sheet_paint") "tests/scratch/gpu_kinds.shader"))
;particle_vertex.shader asks for a shard, for one up to a streak, from a puff
;and from a disc, and a speck is what is left
(assert-true "a particle's are in the order the shader asks for them in"
	(< +particle_shard +particle_streak +particle_speck +particle_disc +particle_puff))
