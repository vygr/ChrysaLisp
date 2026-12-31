(report-header "Armour: the machines' meshes, closed and turned out, no two faces of two paints in one plane, each made the once and drawn as one mesh by all that have it")

(import "lib/mesh/check.inc")
(import "apps/demos/armour/units.inc")

(defq tm_names '("scout" "walker" "brawler") tm_designs (list +design_scout +design_walker +design_brawler)
	tm_mechs (map (# (mech-make 1 %0)) tm_designs) tm_tank (tank-make))

;every part of each: its solids closed, no triangle the wrong way round,
;and none flickering against another
(defq tm_bad (list))
(each (lambda (name made)
		(each (lambda ((bones mesh))
				(defq verts (nums-convert mesh (doubles)) amiss (list (first (mesh-edges verts +mech_vert_size)) (mesh-misturned verts +mech_vert_size)
					(mesh-fights verts +mech_vert_size +mech_vert_kind)))
				(if (notevery (# (= %0 0)) amiss) (push tm_bad (list name bones amiss))))
			(elem-get made +made_meshes)))
	tm_names tm_mechs)
(assert-list-eq "no mesh is open, faces in, or has two faces in one plane, but (whose (open in planes))" '() tm_bad)

;another seed's is of the same meshes but for its legs, and the same seed's
;is the very same
(defq tm_shared (lambda (a b) (length (filter (const identity) (map (# (eql (second %0) (second %1))) (elem-get a +made_meshes) (elem-get b +made_meshes))))))
(assert-list-eq "how many meshes are not shared with one of the same seed, and of another" '((0 2) (0 2) (0 2))
	(map (lambda (design made) (map (# (- (length (elem-get made +made_meshes)) (tm_shared made (mech-make %0 design)))) '(1 2))) tm_designs tm_mechs))

;a render is given a mesh the once, however many machines and cities have it
(defclass Tm_render () :nil
	(def this :ids (list))
	(defmethod :mesh (id verts vfile) (push (get :ids this) id) this))
(defq tm_render (Tm_render) tm_units (Units tm_render 100 "") tm_stand (lambda (seed) (. tm_units :add :mech seed +double_0 +double_0 +double_0 +design_brawler))
	tm_many (# (length (get :ids tm_render))))
;a brawler is eight meshes, its like no more, one of other legs two more, a
;tank three and its tracks' phases, and the next city's are those
(assert-list-eq "a render is given each mesh the once" (list 8 8 10 (+ 13 +tank_phases) (+ 13 +tank_phases)) (map (lambda (does) (does) (tm_many))
	(list (# (tm_stand 1)) (# (tm_stand 1)) (# (tm_stand 2)) (# (. tm_units :add :tank 1 +double_0 +double_0 +double_0)) (# (. tm_units :empty) (tm_stand 1)))))
(assert-list-eq "no number is given twice" (map! (# (+ 100 (!))) '() 0 (tm_many)) (get :ids tm_render))
;its shots, guns.inc, leave by its own barrels and tubes: at each place one
;is from there is a barrel's glow, or a missile's nose
(import "apps/demos/armour/guns.inc")
(defq tm_mesh_of (lambda (made bone) (some (lambda ((bones mesh)) (if (find bone bones) mesh)) (elem-get made +made_meshes)))
	tm_seen (lambda (made kind (bone at))
		;how far the nearest of a kind's corners is from there
		(reduce (lambda (near v) (if (= (elem-get v +mech_vert_kind) kind) (min near (vec-dist at (slice v 0 3))) near))
			(partition (nums-convert (tm_mesh_of made bone) (doubles)) +mech_vert_size) (const (n2d 100)))))
(defun tm-out (made places kind near)
	; (tm-out made places kind near) -> (many off)
	(list (length places) (length (filter (# (>= (tm_seen made (n2d kind) %0) near)) places))))
(assert-list-eq "each machine's barrels and tubes, and how many of each a shot does not come out of" '((2 0 0 0) (4 0 6 0) (12 0 8 0)) (map (lambda (design made)
		(cat (tm-out made (elem-get *gun_muzzles* design) +mech_of_glow +double_1/8) (tm-out made (elem-get *gun_racks* design) +mech_of_nose +double_1/4)))
	tm_designs tm_mechs))

;and it goes round them all, each once before the first again, a walker's
;two barrels of an arm together
(assert-list-eq "from how many each machine's bolts leave, and its missiles, and is it the same round again" '((2 :t) (4 :t 6 :t) (12 :t 8 :t)) (map (lambda (design shots missiles)
		(defq unit (. tm_units :add :mech 1 +double_0 +double_0 +double_0 design) round (lambda (what n)
			(apply (const cat) (map! (lambda () (map (# (str (map (# (n2i (* %0 (const (n2d 1000))))) (first %0)))) (gun-shot unit what))) '() 0 n)))
			twice (lambda (what n) (defq all (round what n)) (list (length (unique (sort (cat all) (const cmp)))) (eql (str all) (str (round what n))))))
		(. unit :step +double_1/10 +double_0 +double_0 +double_0 +double_0 (lambda (x z) +double_0))
		(def unit :gun_mark (doubles +double_0 +double_5 (const (n2d -200))))
		(cat (twice :bolt shots) (if (> missiles 0) (twice :missile missiles) '())))
	tm_designs '(2 2 12) '(0 6 8)))
