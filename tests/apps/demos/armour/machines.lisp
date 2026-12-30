(report-header "Armour: the machines' meshes, closed and turned out, no two faces of two paints in one plane, each made the once and drawn as one mesh by all that have it")

(import "lib/mesh/check.inc")
(import "apps/demos/armour/units.inc")

(defq tm_names '("scout" "walker" "brawler") tm_designs (list +design_scout +design_walker +design_brawler)
	tm_mechs (map (# (mech-make 1 %0)) tm_designs) tm_tank (tank-make))

;every part of each: its solids closed, no triangle the wrong way round,
;and none flickering against another
(each (lambda (name made)
		(each (lambda ((bones mesh))
				(defq verts (nums-convert mesh (doubles)) what (cat name "'s " (str (first bones))))
				(assert-eq (cat what " is closed") 0 (first (mesh-edges verts +mech_vert_size)))
				(assert-eq (cat what " faces out") 0 (mesh-misturned verts +mech_vert_size))
				(assert-eq (cat what " has no two faces in one plane") 0 (mesh-fights verts +mech_vert_size +mech_vert_kind)))
			(elem-get made +made_meshes)))
	tm_names tm_mechs)

;another seed's is of the same meshes but for its legs, and the same seed's
;is the very same
(defq tm_shared (lambda (a b) (length (filter (const identity) (map (# (eql (second %0) (second %1))) (elem-get a +made_meshes) (elem-get b +made_meshes))))))
(each (lambda (name design made)
		(assert-eq (cat name ", another of its seed: all shared") (length (elem-get made +made_meshes)) (tm_shared made (mech-make 1 design)))
		(assert-eq (cat name ", one of another seed: all but thigh and shin") (- (length (elem-get made +made_meshes)) 2) (tm_shared made (mech-make 2 design))))
	tm_names tm_designs tm_mechs)

;a render is given a mesh the once, however many machines and cities have it
(defclass Tm_render () :nil
	(def this :ids (list))
	(defmethod :mesh (id verts vfile) (push (get :ids this) id) this))
(defq tm_render (Tm_render) tm_units (Units tm_render 100 "") tm_stand (lambda (seed) (. tm_units :add :mech seed +double_0 +double_0 +double_0 +design_brawler)))
(defq tm_brawler (tm_stand 1) tm_first (length (get :ids tm_render)))
(assert-eq "a brawler is eight meshes" 8 tm_first)
(tm_stand 1)
(assert-eq "its like is no more" tm_first (length (get :ids tm_render)))
(tm_stand 2)
(assert-eq "one of other legs is two more" (+ tm_first 2) (length (get :ids tm_render)))
(. tm_units :add :tank 1 +double_0 +double_0 +double_0)
(assert-eq "a tank is three and its tracks' phases" (+ tm_first 5 +tank_phases) (length (get :ids tm_render)))
(assert-list-eq "no number is given twice" (map! (# (+ 100 (!))) '() 0 (length (get :ids tm_render))) (get :ids tm_render))
(defq tm_all (length (get :ids tm_render)))
(. tm_units :empty)
(tm_stand 1)
(assert-eq "the next city's are those" tm_all (length (get :ids tm_render)))

;its shots, guns.inc, leave by its own barrels and tubes: at each place one
;is from there is a barrel's glow, or a missile's nose
(import "apps/demos/armour/guns.inc")
(defq tm_mesh_of (lambda (made bone) (some (lambda ((bones mesh)) (if (find bone bones) mesh)) (elem-get made +made_meshes)))
	tm_seen (lambda (made kind (bone at))
		;how far the nearest of a kind's corners is from there
		(reduce (lambda (near v) (if (= (elem-get v +mech_vert_kind) kind) (min near (vec-dist at (slice v 0 3))) near))
			(partition (nums-convert (tm_mesh_of made bone) (doubles)) +mech_vert_size) (const (n2d 100)))))
(each (lambda (name design made bolts missiles)
		(defq guns (elem-get *gun_muzzles* design) tubes (elem-get *gun_racks* design))
		(assert-eq (cat name ", its barrels") bolts (length guns))
		(assert-eq (cat name ", its tubes") missiles (length tubes))
		(assert-true (cat name ", a bolt comes out of each barrel") (every (# (< (tm_seen made (n2d +mech_of_glow) %0) +double_1/8)) guns))
		(assert-true (cat name ", a missile out of each tube") (every (# (< (tm_seen made (n2d +mech_of_nose) %0) +double_1/4)) tubes)))
	tm_names tm_designs tm_mechs '(2 4 12) '(0 6 8))

;and it goes round them all, each once before the first again, a walker's
;two barrels of an arm together
(each (lambda (name design shots bolts missiles)
		(defq unit (. tm_units :add :mech 1 +double_0 +double_0 +double_0 design) round (lambda (what n)
			(apply (const cat) (map! (lambda () (map (# (str (map (# (n2i (* %0 (const (n2d 1000))))) (first %0)))) (gun-shot unit what))) '() 0 n))))
		(. unit :step +double_1/10 +double_0 +double_0 +double_0 +double_0 (lambda (x z) +double_0))
		(def unit :gun_mark (doubles +double_0 +double_5 (const (n2d -200))))
		(defq places (lambda (l) (length (reduce (# (if (find %1 %0) %0 (push %0 %1))) l (list)))) all (round :bolt shots))
		(assert-eq (cat name ", its bolts from every barrel") bolts (places all))
		(assert-list-eq (cat name ", and round again") all (round :bolt shots))
		(when (> missiles 0)
			(defq all (round :missile missiles))
			(assert-eq (cat name ", its missiles from every tube") missiles (places all))
			(assert-list-eq (cat name ", and the first tube again") all (round :missile missiles))))
	tm_names tm_designs '(2 2 12) '(2 4 12) '(0 6 8))
