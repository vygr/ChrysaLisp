(report-header "Robots' threat controller: what one robot makes of each it is against, the overview it has it by, and whom its guns are then on")

(import "apps/demos/robots/threat.inc")
(import "apps/demos/robots/fight.inc")
(import "././untrue_kit.inc")

;two a side and two drones on a ground, where they are told
(defq th_arena (Arena "first light" 0) th_battle (Battle th_arena (list (list (list +crew_crab :nil) (list +crew_brawler :nil)) (list (list +crew_buggy :nil) (list +crew_bruiser :nil))))
	th_drones (Swarm th_arena 5) th_threats (Threats th_battle th_drones) th_fight (. (Fight th_battle th_drones :nil :nil (list th_threats :nil)) :many 2 +double_0)
	th_them (get :runners th_battle) th_foes (get :foes th_fight) th_pads (map (# (. th_battle :pad %0)) (list +side_ours +side_theirs)) th_against '(2 3 4 5)
	th-put (lambda (which at) (. (get :world (elem-get th_them which)) :move 0 at))
	th-is (lambda (senses num what) (elem-get (elem-get senses num) what)) th-near? (lambda (a b) (< (abs (- a b)) (const (n2d 0.001)))))
(defun th-senses (which)
	; (th-senses which) -> ((rival ...) ...)
	(def th_threats :seen (. th_threats :see th_foes))
	(. th_threats :senses which th_against))

(assert-list-eq "the overview is of all of them, the robots and then the drones, each of its side" (list +side_ours +side_ours +side_theirs +side_theirs +side_wild +side_wild) (map (# (elem-get %0 +seen_side)) (. th_threats :see th_foes)))

;a charge is what there is to fire with: none, 0, and none till one that is spent has it back
(defq th_guns (get :gunners (second th_them)))
(each (# (def %0 :spent :nil) (def (get :charge %0) :level +double_1/2)) th_guns)
(defq th-charge (lambda (which) (slice (elem-get (. th_threats :see th_foes) which) +seen_bolts (inc +seen_missiles))))
(assert-list-eq "the brawler has bolts and missiles, a gun of its spent none, whatever of it is back, and the crab no missiles" (list +double_1/2 +double_1/2 +double_0 +double_1/2 +double_0)
	(cat (th-charge 1) (progn (def (first th_guns) :spent :t) (th-charge 1)) (rest (th-charge 0))))
(def (first th_guns) :spent :nil)

(defq th_senses (th-senses 0))
(assert-list-eq "what is not so of a row for each" '() (untrue
	"all of it 0 to 1" (every (# (and (= (length %0) +rival_size) (every (# (<= +double_0 %0 +double_1)) %0))) th_senses)
	"the drones known for that" (every (const =) (list +double_0 +double_0 +double_1 +double_1) (map (# (elem-get %0 +rival_drone)) th_senses))
	"those on their own start line by their core, and not by ours" (not (some! (# (<= (elem-get %0 +rival_by_theirs) (elem-get %0 +rival_by_core))) (list th_senses) :nil 0 2))
	"a whole bruiser as far from its end as any, a buggy not" (and (th-near? (th-is th_senses 1 +rival_weak) +double_0) (> (th-is th_senses 0 +rival_weak) +double_1/10))))
(assert-list-eq "what it is to do is one of three" (list (list +double_1 +double_0 +double_0) (list +double_0 +double_1 +double_0) (list +double_0 +double_0 +double_1))
	(map (lambda (duty) (def (first th_them) :job duty) (slice (first (th-senses 0)) +rival_attack (inc +rival_defend))) (list +duty_attack +duty_escort +duty_defend)))
;how far its guns go: a bolt's 45 metres and more, and it has no missiles
(defq th-put-far (lambda (far) (nums-add (. (first th_them) :place) (doubles +double_0 +double_0 far))))
(defq th_near (. th_threats :see th_foes) th-on (lambda (sense) (list (elem-get sense +rival_bolts_on) (elem-get sense +rival_missiles_on))))
(elem-set (third th_near) +seen_at (th-put-far +double_10))
(def th_threats :seen th_near)
(assert-list-eq "one far off is out of reach of its bolts, one ten metres off in it, and none of missiles it has none of" (list (list +double_0 +double_0) (list +double_1 +double_0))
	(list (th-on (first th_senses)) (th-on (first (. th_threats :senses 0 th_against)))))

;the worth of one by the rule
(defq th-worth (lambda (num weapon) (elem-get (elem-get (. th_threats :judge 0 th_against) weapon) num)))
(def (first th_them) :job +duty_escort)
(th-senses 0)
(defq th_was (th-worth 0 0))
(elem-set (get :cores th_battle) +side_ours (list (first th_pads) 2 :nil))
(defq th_senses (th-senses 0))
(assert-list-eq "one that has our core, and no other" (list +double_1 +double_0) (map! (# (elem-get %0 +rival_carrier)) (list th_senses) 0 2))
(assert-true "is worth more for it, and more than any there is" (and (> (th-worth 0 0) (+ th_was +double_1)) (every (# (> (th-worth 0 0) (th-worth %0 0))) '(1 2 3))))
(elem-set (get :cores th_battle) +side_ours (list (first th_pads) :nil :t))

;one that is done for
(def (third th_them) :wreck +double_1)
(assert-list-eq "one done for is nothing to it, and worth nothing" (list :nil +double_0) (list (first (th-senses 0)) (th-worth 0 0)))
(def (third th_them) :wreck +double_0)

;what is on whom, by the numbers of all of them
(def (first (get :gunners (third th_them))) :mark 0)
(assert-list-eq "it is told who is on it" (list +double_1 +double_0) (map! (# (elem-get %0 +rival_on_me)) (list (th-senses 0)) 0 2))
(def (first th_guns) :mark 3)
(assert-true "and how many of ours are on one, a drone here" (and (> (th-is (th-senses 0) 3 +rival_taken) +double_0) (= (th-is (th-senses 0) 2 +rival_taken) +double_0)))
(def (first (get :gunners (third th_them))) :mark :nil)
(def (first th_guns) :mark :nil)

;a gun given what each is worth, with nothing in its way
(defclass Th-open () :nil
	(defmethod :cast (&ignore) :nil))
(defq th_gun (first (get :gunners (first th_them))) th_world (Th-open) th_at (doubles +double_0 +double_10 +double_0) th_turn (quat-unity)
	th_marks (map (lambda (far) (list (doubles +double_0 +double_10 (n2d far)) (doubles +double_0 +double_0 +double_0) +double_1)) '(-8 -16 -24 -500))
	th-picks (lambda (&rest worths) (. th_gun :pick th_at th_turn th_marks th_world :nil (if (nempty? worths) (map (const n2d) worths)))))
(assert-list-eq "a gun is on the nearest with no worths, with them on the one worth most, but not one out of its reach, nor one worth 0 or less, nor one it has no worth of" '(0 1 2 :nil 0)
	(list (th-picks) (th-picks 0.5 3 1 0) (th-picks 0.5 0.2 1 9) (th-picks 0 -1 0 0) (th-picks 1)))
