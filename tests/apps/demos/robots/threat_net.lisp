(report-header "Robots' threat controller's network: what it says of those a robot is against, and what it may choose")

(import "apps/demos/robots/threat_net.inc")
(import "lib/math/random.inc")

;four it is against, of a seed, with bolts and no missiles
(defq tn_net (chooser-net *threat_models* (nums-scale (rnd-normals 11 (length (chooser-params *threat_models*))) 0.3d))
	tn_senses (map (# (apply (const doubles) %0)) (partition (rnd-picks 7 (* 4 +rival_size)) +rival_size)))
(each (# (elem-set %0 +rival_my_bolts 1d) (elem-set %0 +rival_my_missiles 0d) (elem-set %0 +rival_bolts_on (if (= (!) 2) 1d 0d))) tn_senses)

(defq tn_picks (elem-get (first (threat-choose tn_net tn_senses (const (lambda () 0.5d)))) +choice_picks))
(assert-eq "a gun with no charge chooses nothing, not even none" :nil (second tn_picks))
(assert-true "the other what they go as far as, or none, -1" (find (first tn_picks) '(-1 2)))
(assert-list-eq "that is what it may choose of" '((:nil :nil :t :nil) :nil) (threat-may tn_senses))
(elem-set (third tn_senses) +rival_bolts_on 0d)
(assert-list-eq "and with none so near there is no choice" '(:nil :nil) (threat-may tn_senses))
(defq tn_worths (threat-worths tn_net (cat (list (first tn_senses) :nil) (slice tn_senses 1 -1))))
(assert-list-eq "a worth for each, for bolts and for missiles" '(5 5) (map (const length) tn_worths))
(assert-list-eq "one not there is worth nothing" (list 0d 0d) (map (const second) tn_worths))
(assert-list-eq "and the rest what they are without it" (first (threat-worths tn_net tn_senses)) (cat (slice (first tn_worths) 0 1) (slice (first tn_worths) 2 -1)))
