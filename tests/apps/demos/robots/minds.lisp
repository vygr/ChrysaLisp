(report-header "Robots' minds of a battle: the network of whom to shoot at, read from its file, and none where there is none that will do")

(import "apps/demos/robots/minds.inc")

(defq mi_file "tests/scratch/minds_test.tre" mi-save (lambda (kept) (tree-save (file-stream mi_file +file_open_write) kept))
	mi_rows (map! (# (fill (cap +rival_size (doubles)) +rival_size +double_1)) '() 0 3))
(assert-eq "with no file there is none" :nil (threat-read mi_file))
(mi-save (doubles +double_1 +double_2))
(assert-eq "one of another shape is none" :nil (threat-read mi_file))
(mi-save (list :threat 1))
(assert-eq "nor is what is no numbers at all" :nil (threat-read mi_file))
(mi-save (chooser-params *threat_models*))
;what it says, asked as the battle asks
(bind '(mi_judges mi_net) (threat-read mi_file))
(assert-list-eq "a worth of each it is against, for bolts and for missiles" '(3 3) (map (const length) (mi_judges mi_net 0 mi_rows)))
(pii-remove mi_file)
;the one the game has
(assert-true "the game's own is of the shape there is now" (threat-read))
