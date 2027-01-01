;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The fleet: the craft that come about the flight, each by its own
; rules, none directed.
;
; A craft is a scene, lib/math/scene.inc, a tree of its parts, each
; part a mesh of the farm's, craft.inc, and how it looks to the craft's
; shaders. It flies by the rules of its kind, and stays in front of the
; flight to be seen, till its time is up: a scout and a blob come in out
; of the haze, keep ahead weaving, leaning into their turns as an
; aircraft does but harder, to show what they are, then turn and race at
; the flight and past it close, and away; an orb darts from place to
; place ahead and stops dead, as no aircraft can, then darts past and
; goes straight up. Its place in the world is a matrix made of its way
; and its lean, no angles, as the flight's own view is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the types of the things of the fleet's world, each its own bit: the
;fleet, the flight and its crafts about, which all meet
(bits +type 0
	(bit fleet))

;module
(env-push)

(defq +fleet_most 3
	;where a craft comes from, how far ahead and how far to a side, and how
	;far off it is gone
	+come_far 470d +come_aside 110d +gone_far 620d
	;how far over the land a craft keeps, what it climbs to clear ahead of
	;it, and how near it may ever be, should that not be in time
	+craft_floor 8d +craft_last 3d)

;the crafts, each its own, but the parts of the scout and the triangle,
;which are craft.inc's, (craft-scout) (craft-triangle): how it turns, how fast it cruises and dashes,
;how hard it turns and is pulled, how much film its parts have, how many
;panels, how they spin and tumble, their sizes and where they are; a
;darter's ease, its waits between darts and its colours' rate; a blob's
;breath; a triangle's show; a jelly's tentacles, their sway, its rate and
;lag down the chain, and how they fade
(defq +scout_cruise 55d +scout_dash 130d +scout_turn_most 1.1d
	+scout_pull 30d
	+orb_ease 3d +orb_wait_lo 1300000d +orb_wait_hi 2400000d
	+orb_light_hues 1.3d +orb_shell_film 1.3d +orb_shell_spin 0.4d
	+orb_shell_tumble 0.25d +orb_core_hues 1.3d +orb_core_scale 0.42d
	+orb_lights_spin 2.2d +orb_shard_film 1.2d +orb_shard_spin 3.1d
	+orb_shard_tumble 2.3d +orb_shard_scale 0.2d +orb_shard_out 1.35d
	+orb_shard_x -0.675d +orb_shard_z 1.17d +orb_shard_z_neg -1.17d
	+blob_spin 0.25d +blob_cruise 38d +blob_dash 90d +blob_turn_most 0.7d
	+blob_pull 18d +blob_film 1.6d +blob_breathe 0.07d +blob_ball_scale 0.12d
	+blob_ball_1_x 0.75d +blob_ball_1_y 0.15d +blob_ball_2_x -0.4d
	+blob_ball_2_y 0.1d +blob_ball_2_z 0.65d
	+tri_cruise 28d +tri_dash 170d +tri_turn_most 0.6d +tri_pull 14d
	+tri_show 0.7d
	+jelly_ease 0.6d +jelly_wait_lo (* 2.5d +double_second) +jelly_wait_hi (* 4d +double_second)
	+jelly_spin 0.2d +jelly_bell_film 1.5d +jelly_core_hues 0.8d
	+jelly_core_scale 0.3d +jelly_core_rise 0.25d +jelly_hem_drop -0.12d
	+jelly_link_drop -0.2d +jelly_sway 0.35d +jelly_sway_rate 1.7d
	+jelly_sway_lag 0.7d +jelly_fade 0.15d +jelly_film 1d
	+jelly_link_scale 0.07d +jelly_hem_out 0.5d +jelly_hem_out_neg -0.5d
	+jelly_hem_x 0.25d +jelly_hem_x_neg -0.25d +jelly_hem_z 0.433d
	+jelly_hem_z_neg -0.433d
	+top_ease 6d +top_wait_lo (* 0.5d +double_second) +top_wait_hi +double_second +top_film 0.8d
	+top_panels 3d +top_spin 7d +top_tilt 0.2d)

;and how they fly: the chance of skimming the land, the most and the
;least, and the height over it at which it falls by one; where a craft
;comes in, nearer and further than the most, the most of it to a side,
;how far up with the flight, how long ahead, and how far over the land;
;how long it is gone, after a snatch and not; three quarters of the way;
;where it goes, out, past and to stop, ahead, aside and up; how it weaves
;ahead, by how far and how fast, how low it skims and how it bobs; where
;it stops for its beam: how far ahead of the flight it looks, and how
;much further the higher the eye is; the height of the shore; the spots
;it may stop at, ahead and aside; how far over the land and the most
;over it, and where along the line from the eye it looks over the land;
;how fast it eases to its stop, how long its beam is on, over water and
;land, how fast it paces on over water and for how long, and away; the
;least distance; how its pace follows the flight; how fast it eases to
;its speed, away from a stop and not; how far it looks ahead, the least
;and of its speed; its climb, the least, the most, how hard and how
;quickly; how a craft that shows itself tips; how near is near enough;
;a darter's last wait, its darts, ahead, aside, low and up, its pass and
;its going, and how high it is gone; the colours
;in turn, their middle and swing, and a third and two thirds of a turn;
;a sway's cross way and its rate; a breath's rate; how fast a beam snaps;
;a light's reach and its pool's size; the least power of a beam seen,
;its top and its width; a cow's ground, size, when it shrinks and how
;fast, and its spin and tumble; and the cone and reach a craft is seen in
(defq +skim_most 0.75d +skim_low 1.1d +skim_fall 80d
	+come_nearer 30d +come_further 40d +come_aside_most 1.4d +up_least -12d
	+up_most 45d +ahead_least (* 9d +double_second) +ahead_most (* 15d +double_second)
	+come_over_least 5d +come_over_most 40d +gone_snatch_least (* 2d +double_second)
	+gone_snatch_most (* 5d +double_second) +gone_least (* 3d +double_second) +gone_most (* 9d +double_second)
	+along_three_quarters 0.75d +out_ahead -300d +out_aside 420d +out_up 150d
	+pass_ahead -80d +pass_aside 14d +pass_up 3d +stop_ahead 230d
	+stop_aside 10d +stop_up 14d +weave_ahead 85d +weave_ahead_swing 25d
	+weave_ahead_rate 0.4d +weave_aside 45d +weave_aside_rate 0.6d +skim_up 14d
	+skim_bob 4d +bob_rate 0.9d +up_bob 7d +stop_secs 3.5d +stop_low 24d
	+stop_higher 60d +shore -2.5d +spot_ahead 90d +spot_near 76d
	+spot_far 106d +spot_nearest 72d +spot_furthest 120d +spot_aside_near 13d
	+spot_aside_near_neg -13d +spot_aside_far 15d +spot_aside_far_neg -15d
	+spot_aside_wide 24d +spot_aside_wide_neg -24d +stop_over 14d
	+stop_high_most 46d +sight_near 0.3d +sight_mid 0.7d +sight_far 0.85d
	+sight_end 0.95d +hover_ease 2.2d +wet_beam_least +double_second
	+wet_beam_most 1300000d +beam_least 2400000d +beam_most 3200000d
	+wet_pace_speed 15d +wet_pace_least (* 6d +double_second) +wet_pace_most (* 10d +double_second)
	+away_speed 45d +d_least 0.001d +pace_along 0.9d
	+zoom_ease 1.8d +speed_ease 0.8d +reach_least 30d +reach_secs 1.8d
	+climb_least -15d +climb_most 30d +climb_pull 0.9d +climb_ease 1.5d
	;a craft's turn a Nav's, lib/nav: how stiff, level about the world's up
	+craft_k 1.6d +craft_up (doubles 0d 1d 0d)
	;the craft moved and kept apart, lib/physics: the world of them and of
	;the flight, its cells so big, the flight's thing in it, how big it
	;is, and a craft's, of its size, and how fast a craft is shoved off
	;another
	fleet_world :nil +fleet_cell 64d flight_thing :nil +flight_room 4d +craft_room 0.7d
	+craft_shove 20d
	;where cows have just been lifted off the ground, to be heard
	moos (list)
	+show_rate 0.7d +near_enough 3600d +last_wait 1200000d +dart_ahead_least 50d
	+dart_ahead_most 140d +dart_aside_least -60d +dart_aside_most 60d
	+dart_low_least 9d +dart_low_most 20d +dart_pass_ahead -90d
	+dart_pass_aside 10d +dart_pass_up 4d +dart_gone_ahead -60d
	+dart_gone_up 900d +gone_up 400d +hue_mid 0.55d +hue_swing 0.45d
	+third_turn 2.094d +two_thirds_turn 4.189d +sway_cross 0.7d
	+sway_cross_rate 0.8d +breathe_rate 2.3d +beam_snap 14d +light_reach 0.85d
	+pool_size 0.4d +beam_least_power 0.02d +beam_top 0.12d +beam_wide 0.33d
	+cow_ground 1.2d +cow_size 1.6d +cow_shrink_at 0.8d +cow_shrink_rate 5d
	+cow_spin 1.3d +cow_tumble 0.6d +seen_cone 0.9d +seen_reach 1.4d)

(defun fleet-time ()
	; (fleet-time) -> num
	;the time the craft go by, us: the frames' clock, (app-frame-clock), which
	;waits while the flight is held
	(- frame_last began))

(defun craft-node (kind size wait)
	; (craft-node kind size wait) -> scene_node
	;a craft, its kind, how big, and when it first comes, in microseconds
	(def (defq craft (Scene-node (str kind))) :kind kind :size (n2d size) :live :nil
		:wait (+ (fleet-time) wait) :at (doubles 0d 0d 0d)
		:head (doubles 1d 0d) :lean 0d :turn 0d :climb 0d)
	craft)

(defun make-scout ()
	; (make-scout) -> scene_node
	;a saucer, a ring of blobs that turns round it, and four lights under it,
	;the whole of it turning slowly: the scout of craft.inc, as it flies here
	(defq scout (craft-node :scout 8 1000000))
	(def scout :spin +scout_spin :cruise +scout_cruise :dash +scout_dash :turn_most +scout_turn_most
		:pull +scout_pull
		:light (rgb 1.0d 0.6d 0.25d))
	(craft-scout scout))

(defun make-orb ()
	; (make-orb) -> scene_node
	;a lattice ball that tumbles, a core in it of every colour in turn, and
	;three shards of light that go round it, each tumbling
	(defq orb (craft-node :orb 7 9000000) dark (rgb 0 0 0) lights (Scene-node))
	(def orb :flies :dart :ease +orb_ease :wait_lo +orb_wait_lo :wait_hi +orb_wait_hi :hops_most 5
		:light_hues +orb_light_hues)
	(def (defq shell (part-node +craft_lattice (rgb 0.32d 0.27d 0.2d) dark +orb_shell_film))
		:spin +orb_shell_spin :tumble +orb_shell_tumble)
	(def (defq core (part-node +craft_ball (rgb 0.1d 0.1d 0.1d) dark 0d)) :hues +orb_core_hues)
	(. orb :add_node shell)
	(. orb :add_node (. core :set_scale +orb_core_scale +orb_core_scale +orb_core_scale))
	(def lights :spin +orb_lights_spin)
	(each (lambda ((x z))
			(def (defq shard (part-node +craft_shard (rgb 0.3d 0.2d 0.3d) (rgb 1.9d 0.4d 1.5d) +orb_shard_film))
				:spin +orb_shard_spin :tumble +orb_shard_tumble)
			(. lights :add_node (.-> shard
				(:set_scale +orb_shard_scale +orb_shard_scale +orb_shard_scale)
				(:set_translation x 0d z))))
		(list (list +orb_shard_out 0d) (list +orb_shard_x +orb_shard_z)
			(list +orb_shard_x +orb_shard_z_neg)))
	(. orb :add_node lights)
	orb)

(defun make-blob ()
	; (make-blob) -> scene_node
	;a craft that is grown, not made: it breathes, and its film is thick
	(defq blob (craft-node :blob 9 17000000))
	(def blob :spin +blob_spin :cruise +blob_cruise :dash +blob_dash :turn_most +blob_turn_most
		:pull +blob_pull
		:light (rgb 0.5d 1.0d 0.3d))
	(def (defq body (part-node +craft_blob (rgb 0.2d 0.42d 0.3d) (rgb 0.04d 0.22d 0.1d) +blob_film))
		:breathe +blob_breathe)
	(. blob :add_node body)
	(each (lambda ((x y z))
			(. blob :add_node (.-> (part-node +craft_ball (rgb 0.2d 0.2d 0.2d) (rgb 0.6d 1.0d 0.3d) 0d)
				(:set_scale +blob_ball_scale +blob_ball_scale +blob_ball_scale)
				(:set_translation x y z))))
		(list (list +blob_ball_1_x +blob_ball_1_y 0d)
			(list +blob_ball_2_x +blob_ball_2_y +blob_ball_2_z)))
	blob)

(defun make-triangle ()
	; (make-triangle) -> scene_node
	;a triangle of gunmetal, its nose ahead, ridged, a ring of light that
	;turns under its middle and a ball of light at each corner, the
	;triangle of craft.inc. It glides, tipping slowly one way and the other
	;to show itself, leans hard into its turns, and goes as no aircraft can
	(defq tri (craft-node :triangle 11 25000000))
	(def tri :cruise +tri_cruise :dash +tri_dash :turn_most +tri_turn_most :pull +tri_pull
		:show +tri_show
		:light (rgb 0.35d 0.9d 1.3d))
	(craft-triangle tri))

(defun make-jelly ()
	; (make-jelly) -> scene_node
	;a jellyfish: a glassy bell with a hem of waves, a core of every colour
	;in turn, and six tentacles, each a chain of shards, a link a node of
	;the one above it, each swaying, so the chain bends and whips
	(defq jelly (craft-node :jelly 9 33000000))
	(def jelly :flies :dart :ease +jelly_ease :wait_lo +jelly_wait_lo :wait_hi +jelly_wait_hi :hops_most 4
		:spin +jelly_spin :light (rgb 1.3d 0.35d 1.0d))
	(. jelly :add_node (part-node +craft_bell (rgb 0.45d 0.55d 0.7d) (rgb 0.06d 0.12d 0.2d) +jelly_bell_film))
	(def (defq core (part-node +craft_ball (rgb 0.1d 0.1d 0.1d) (rgb 0 0 0) 0d)) :hues +jelly_core_hues)
	(. jelly :add_node (.-> core (:set_scale +jelly_core_scale +jelly_core_scale +jelly_core_scale)
		(:set_translation 0d +jelly_core_rise 0d)))
	(each (lambda ((x z))
			(defq up (. (Scene-node) :set_translation x +jelly_hem_drop z) at up)
			(. jelly :add_node up)
			(each (lambda (k)
					(def (defq link (. (Scene-node) :set_translation 0d +jelly_link_drop 0d))
						:sway (list +jelly_sway +jelly_sway_rate (+ (* (n2d k) +jelly_sway_lag) x z)))
					(. link :add_node (. (part-node +craft_shard (rgb 0.3d 0.2d 0.3d)
							(nums-scale (rgb 1.4d 0.35d 1.0d) (- 1d (* +jelly_fade (n2d k)))) +jelly_film)
						:set_scale +jelly_link_scale +jelly_link_scale +jelly_link_scale))
					(. at :add_node link)
					(setq at link))
				'(0 1 2 3 4)))
		(list (list +jelly_hem_out 0d) (list +jelly_hem_x +jelly_hem_z) (list +jelly_hem_x_neg +jelly_hem_z)
			(list +jelly_hem_out_neg 0d) (list +jelly_hem_x_neg +jelly_hem_z_neg)
			(list +jelly_hem_x +jelly_hem_z_neg)))
	jelly)

(defun make-top ()
	; (make-top) -> scene_node
	;two cones point to point, spinning fast and leaning as they spin, so
	;they wobble as a top does; it zigzags in quick darts
	(defq top (craft-node :top 6 41000000))
	(def top :flies :dart :ease +top_ease :wait_lo +top_wait_lo :wait_hi +top_wait_hi :hops_most 9
		:light (rgb 0.4d 1.1d 0.6d))
	(def (defq body (part-node +craft_top (rgb 0.7d 0.55d 0.25d) (rgb 0.05d 0.03d 0) +top_film
			+top_panels (rgb 0.3d 1.0d 0.6d)))
		:spin +top_spin :tilt +top_tilt)
	(. top :add_node body)
	top)

(defun skim? ()
	; (skim? ) -> :t | :nil
	;whether a craft keeps low over the land or up with the flight, by how
	;high the flight is over the land: low, most skim; high, most are up
	;with it, where it is; but always a quarter or more of each, so the land
	;has its craft seen from high and the sky its seen from low
	(defq over (- height (land-at (first place) (second place)))
		chance (max 0.25d (min +skim_most (- +skim_low (/ over +skim_fall)))))
	(< (rnd-between 0d 1d) chance))

(defun fleet-world ()
	; (fleet-world) -> physics
	;the fleet's world, lib/physics, made the once: the flight a thing the
	;app moves, kinematic, and each craft about a thing of it as it comes,
	;(craft-thing). Two that touch are bounced and shoved apart by their sizes,
	;the world's own way of two kinds with no handler, a craft all of it
	;from the flight, so none passes through another nor through the eye
	(unless fleet_world
		(setq fleet_world (Physics :nil +fleet_cell)
			flight_thing (. fleet_world :add :flight (doubles 0d 0d 0d)
				(list :sphere +flight_room) :kinematic :t :type +type_fleet)))
	fleet_world)

(defun craft-thing (craft)
	; (craft-thing craft)
	;a craft about a thing of the fleet's world, a ball of most of its
	;size, as heavy as its size cubed, where it is, its place the thing's
	(defq size (get :size craft) world (fleet-world))
	(def craft :thing (defq thing (. world :add :craft (cat (get :at craft)) (list :sphere (* size +craft_room))
		:mass (* size size size) :rate +craft_shove :type +type_fleet)))
	(def craft :at (. (. world :mover) :place thing)))

(defun craft-start (craft)
	; (craft-start craft)
	;a craft comes: far ahead in the haze, off to a side, coming this way
	(bind '(px pz) place)
	(bind '(fx fz) way)
	(defq side (if (= (random 2) 0) 1d (neg 1d))
		far (rnd-between (- +come_far +come_nearer) (+ +come_far +come_further))
		off (* side (rnd-between (* +come_aside 0.5d) (* +come_aside +come_aside_most)))
		x (+ px (* fx far) (* (neg fz) off)) z (+ pz (* fz far) (* fx off)))
	;low over the land this time, its light on it, or up with the flight,
	;the more of them up the higher the flight is
	(def craft :live :t :phase :in :side side :hops 0 :next (fleet-time) :born (fleet-time)
		;a beam on the land, now and then, from one that comes in low to stop
		;and use it, whatever the height of the flight
		:beam (defq beam (and (find (get :kind craft) '(:scout :triangle :blob)) (< (random 6) 5)))
		:skim (or beam (skim?)) :up (rnd-between +up_least +up_most)
		:until (+ (fleet-time) (n2i (rnd-between +ahead_least +ahead_most)))
		:at (doubles x (+ (max height (land-at x z)) (rnd-between +come_over_least +come_over_most)) z)
		:head (doubles (neg fx) (neg fz)) :speed (ifn (get :cruise craft) 0d)
		:lean 0d :turn 0d :climb 0d)
	;how it turns, a Nav's spring, damped just enough never to swing past
	(unless (get :nav craft)
		(def craft :nav (defq nav (Nav (get :at craft) (doubles (neg fx) 0d (neg fz)))))
		(def nav :k +craft_k :zeta 1d))
	(def (get :nav craft) :spin (doubles 0d 0d 0d))
	;about, a thing of the fleet's world, meeting the others and the flight
	(craft-thing craft))

(defun craft-gone (craft)
	; (craft-gone craft)
	;gone into the haze, out of the fleet's world, and back after a while,
	;sooner after a snatch
	(def craft :live :nil :wait (+ (fleet-time) (n2i (if (get :beam craft)
		(rnd-between +gone_snatch_least +gone_snatch_most) (rnd-between +gone_least +gone_most)))))
	(when (defq thing (get :thing craft))
		(. fleet_world :remove thing)
		(def craft :thing :nil)))

(defun near-flight (ahead aside up)
	; (near-flight ahead aside up) -> (x y z)
	;a place by the flight: so far along its way, to its right, and above
	(bind '(px pz) place)
	(bind '(fx fz) way)
	(list (+ px (* fx ahead) (* (neg fz) aside)) (+ height up) (+ pz (* fz ahead) (* fx aside))))

(defun land-along (x z tx tz)
	; (land-along x z tx tz) -> double
	;the highest of the land from here to there, at a quarter of the way at
	;a time: what a craft going that way has to clear
	(defq dx (- tx x) dz (- tz z))
	(max (land-at x z)
		(land-at (+ x (* dx 0.25d)) (+ z (* dz 0.25d)))
		(land-at (+ x (* dx 0.5d)) (+ z (* dz 0.5d)))
		(land-at (+ x (* dx +along_three_quarters)) (+ z (* dz +along_three_quarters)))
		(land-at tx tz)))

(defun near-land (ahead aside up)
	; (near-land ahead aside up) -> (x y z)
	;a place by the flight, so far along its way and to its right, and so
	;far over the land there: low, for its light to fall on the land
	(bind '(x y z) (near-flight ahead aside 0d))
	(list x (+ (land-at x z) up) z))

(defun swoop-goal (craft t)
	; (swoop-goal craft t) -> (x y z)
	;where a craft that swoops makes for, by what it is about, t seconds
	;since it came: a place ahead of the flight that weaves, low over the
	;land or up with the flight, as it came, then past the flight close
	;on a side, then away up and behind
	(defq side (get :side craft))
	(cond
		((eql (get :phase craft) :out) (near-flight +out_ahead (* side +out_aside) +out_up))
		((eql (get :phase craft) :pass) (near-flight +pass_ahead (* side +pass_aside) +pass_up))
		;one with a beam makes for a place over the land well ahead, to stop
		((get :beam craft) (near-land +stop_ahead (* side +stop_aside) +stop_up))
		(:t (defq ahead (+ +weave_ahead (* +weave_ahead_swing (sin (* t +weave_ahead_rate))))
				aside (* +weave_aside (sin (+ (* t +weave_aside_rate) side))))
			(if (get :skim craft)
				(near-land ahead aside (+ +skim_up (* +skim_bob (sin (* t +bob_rate)))))
				(near-flight ahead aside (+ (get :up craft) (* +up_bob (sin (* t +bob_rate)))))))))

(defun flight-ahead (secs)
	; (flight-ahead secs) -> (x z fx fz)
	;where the flight will be in so many seconds, and its way then: its turn
	;now carried on, in steps, so what is put ahead of that is in front of
	;the eye then, turning or not
	(bind '(px pz) place)
	(bind '(fx fz) way)
	(defq turn (neg (/ (* lean_want +pull) +speed)) dt (/ secs 10d)
		a (* turn dt) ca (cos a) sa (sin a))
	(each! (lambda ()
			(setq px (+ px (* fx +speed dt)) pz (+ pz (* fz +speed dt)))
			(defq nx (+ (* fx ca) (* fz sa)) nz (- (* fz ca) (* fx sa)))
			(setq fx nx fz nz))
		'() 0 10)
	(list px pz fx fz))

(defun stop-place ()
	; (stop-place) -> :nil | (x y z wet)
	;where a craft stops to use its beam, and is it over water: in front of
	;the eye as the snatch ends, over land, cows do not live in water, but
	;now and then over the water, manatees do; and high enough to be seen over the land between,
	;a hill in the way along the valleys, its beam the longer. As far ahead
	;as is seen well from how high the eye is over the land: low along the
	;valleys near, up to twice as far from the eight's height, so it is not
	;under the nose. :nil if there is no land in front to be had
	(bind '(ex ez fx fz) (flight-ahead +stop_secs))
	(defq wet (= (random 8) 0) at :nil
		far (max 1d (min 2d (+ 1d
			(/ (- height (land-at (first place) (second place)) +stop_low) +stop_higher)))))
	(some (lambda ((ahead aside))
			(setq ahead (* ahead far) aside (* aside far))
			(defq x (+ ex (* fx ahead) (* (neg fz) aside)) z (+ ez (* fz ahead) (* fx aside)))
			(if (or wet (> (land_height (doubles x z)) +shore)) (setq at (list x z))))
		(list (list +spot_ahead 0d) (list +spot_near +spot_aside_near)
			(list +spot_near +spot_aside_near_neg) (list +spot_far +spot_aside_far)
			(list +spot_far +spot_aside_far_neg) (list +spot_nearest 0d) (list +spot_furthest 0d)
			(list +spot_ahead +spot_aside_wide) (list +spot_ahead +spot_aside_wide_neg)))
	(when at
		(bind '(x z) at)
		(defq water (<= (land_height (doubles x z)) +shore))
		(defq low (+ (land-at x z) +stop_over) y low)
		(each (lambda (f)
				(defq lx (+ ex (* (- x ex) f)) lz (+ ez (* (- z ez) f))
					over (+ (land-at lx lz) 3d))
				;the line from the eye to the craft clears the land here
				(setq y (max y (+ height (/ (- over height) f)))))
			(list +sight_near 0.5d +sight_mid +sight_far +sight_end))
		(list x (min y (+ low +stop_high_most)) z water)))

(defun craft-go (craft x y z dt)
	; (craft-go craft x y z dt)
	;a craft to be at x y z after dt, its thing's velocity, the world's to
	;move it; its place its thing's, put there first if it was started
	;afresh somewhere
	(defq mover (. (fleet-world) :mover) id (get :thing craft) place (. mover :place id))
	(unless (eql (get :at craft) place)
		(nums-scale (get :at craft) 1d place)
		(def craft :at place))
	(if (> dt 0d) (nums-scale (nums-sub (doubles x y z) place) (recip dt) (. mover :vel id))))

(defun hover-fly (craft dt)
	; (hover-fly craft dt)
	;stopping at its place over the land, and still there: eased to it, its
	;way kept, its turn and lean let go; there, its beam on, snapped, for a
	;second or two, then off, and away with its cow, or on as before if it
	;had none
	(bind '(cx cy cz) (get :at craft))
	(bind '(gx gy gz) (get :stop craft))
	;over a hill between it and its place it climbs, as one on the move
	;does, and is never under the land it is over
	(defq k (min 1d (* dt +hover_ease)) now (fleet-time)
		over (max gy (+ (land-along cx cz gx gz) +craft_floor))
		x (+ cx (* (- gx cx) k)) z (+ cz (* (- gz cz) k))
		y (max (+ cy (* (- over cy) k)) (+ (land-at x z) +craft_last)))
	(craft-go craft x y z dt)
	(def craft :speed 0d :climb 0d
		:turn (* (get :turn craft) (- 1d k)) :lean (* (get :lean craft) (- 1d k)))
	(def (get :nav craft) :spin (doubles 0d 0d 0d))
	(case (get :phase craft)
		(:stopping
			(when (< (+ (* (- gx x) (- gx x)) (* (- gy y) (- gy y)) (* (- gz z) (- gz z))) 6d)
				;over land a cow comes up the beam, mooing as it leaves the
				;ground; over water nothing does, and it gives up the sooner
				(unless (get :wet craft) (push moos (apply (const doubles) (get :stop craft))))
				(def craft :phase :beam :beamed now
					:until (+ now (n2i (if (get :wet craft) (rnd-between +wet_beam_least +wet_beam_most)
						(rnd-between +beam_least +beam_most)))))))
		(:beam
			;a cow had, it is away at speed; nothing had, over the water, it
			;flies on as it would have, ahead a while, then past and away
			(when (> now (get :until craft))
				(if (get :wet craft)
					(def craft :phase :pace :beam :nil :speed +wet_pace_speed
						:until (+ now (n2i (rnd-between +wet_pace_least +wet_pace_most))))
					(def craft :phase :out :speed +away_speed))))))

(defun swoop-move (craft dt)
	; (swoop-move craft dt)
	;in out of the haze, then ahead of the flight, weaving, at its pace,
	;till its time is up; then round and at the flight, past it close and
	;away, faster. Its turn a Nav's, level toward what it makes for, sprung
	;and damped, so it eases into a turn and out of it, never swinging past,
	;no faster than it may, the shorter way round to what is behind it; and
	;it leans into a turn, and one that shows itself, :show, tips slowly
	;one way and the other too
	(bind '(cx cy cz) (get :at craft))
	(bind '(hx hz) (get :head craft))
	(defq now (fleet-time) phase (get :phase craft) t (/ (n2d (- now (get :born craft))) +double_second)
		goal (swoop-goal craft t))
	(bind '(gx gy gz) goal)
	(defq dx (- gx cx) dz (- gz cz) d (+ (sqrt (+ (* dx dx) (* dz dz))) +d_least)
		along (+ (* hx dx) (* hz dz)) nav (get :nav craft))
	(def nav :turn_most (get :turn_most craft) :turn (quat-frame (doubles hx 0d hz) +craft_up))
	(nav-turn-to nav (quat-frame (doubles (/ dx d) 0d (/ dz d)) +craft_up) dt)
	;its way level, and how fast it turns about up, to the left more
	(bind '(wx wy wz) (get :way nav))
	(defq wl (+ (sqrt (+ (* wx wx) (* wz wz))) +d_least) nx (/ wx wl) nz (/ wz wl)
		turn (second (get :spin nav))
		pace (case phase
			(:in (get :cruise craft))
			(:pace (max 10d (min (get :cruise craft) (+ +speed (* along +pace_along)))))
			(:t (get :dash craft)))
		;away from a stop it zooms, quicker to its dash
		speed (+ (get :speed craft) (* (- pace (get :speed craft)) (min 1d (* dt (if (get :beam craft) +zoom_ease +speed_ease)))))
		;what it makes for, but over the land it will be over in a while, so
		;it climbs to clear a hill in a curve before it is there, as the
		;flight does
		reach (max +reach_least (* speed +reach_secs))
		over (max gy (+ (land-along cx cz (+ cx (* nx reach)) (+ cz (* nz reach))) +craft_floor))
		climb (+ (get :climb craft) (* (- (max +climb_least (min +climb_most (* (- over cy) +climb_pull))) (get :climb craft))
			(min 1d (* dt +climb_ease))))
		x (+ cx (* nx speed dt)) z (+ cz (* nz speed dt))
		y (max (+ cy (* climb dt)) (+ (land-at x z) +craft_last)))
	(craft-go craft x y z dt)
	(def craft :head (doubles nx nz) :turn turn :speed speed :climb climb
		:lean (max -2d (min 2d (+ (neg (/ (* speed turn) (get :pull craft)))
			(* (ifn (get :show craft) 0d) (sin (* t +show_rate)))))))
	;what it is about next
	(bind '(fx fz) way)
	(defq rx (- x (first place)) rz (- z (second place)))
	(case phase
		(:in (when (< (+ (* dx dx) (* dz dz) (* (- gy y) (- gy y))) +near_enough)
			;one with a beam stops where it is making for, still on the land
			;as the flight comes on; the others keep station ahead
			;with no land in front for it, no snatch this time
			(if (and (get :beam craft) (defq stop (stop-place)))
				(def craft :phase :stopping :stop (most stop) :wet (last stop))
				(def craft :phase :pace :beam :nil))))
		(:pace (if (> now (get :until craft)) (def craft :phase :pass)))
		(:pass (if (< (+ (* rx fx) (* rz fz)) -10d) (def craft :phase :out)))
		(:out (if (> (+ (* rx rx) (* rz rz)) (* +gone_far +gone_far)) (craft-gone craft)))))


(defun swoop-fly (craft dt)
	; (swoop-fly craft dt)
	;a craft that swoops, stopped for its beam or on the move
	(if (find (get :phase craft) '(:stopping :beam)) (hover-fly craft dt) (swoop-move craft dt)))

(defun dart-fly (craft dt)
	; (dart-fly craft dt)
	;from place to place ahead of the flight, each reached by easing to it,
	;a dart that slows to a stop, or a drift, as quick as the craft's :ease,
	;a hover, then another; after its :hops, at the flight and past it
	;close, then straight up and gone
	(defq now (fleet-time) hops (get :hops craft) most (get :hops_most craft))
	(when (>= now (get :next craft))
		(def craft :next (+ now (n2i (if (= hops most) +last_wait (rnd-between (get :wait_lo craft) (get :wait_hi craft)))))
			:hops (inc hops)
			:goal (cond
				;each hop low over the land or high in the sky
				((< hops most)
					(if (skim?)
						(near-land (rnd-between +dart_ahead_least +dart_ahead_most) (rnd-between +dart_aside_least +dart_aside_most)
							(rnd-between +dart_low_least +dart_low_most))
						(near-flight (rnd-between +dart_ahead_least +dart_ahead_most) (rnd-between +dart_aside_least +dart_aside_most)
							(rnd-between +up_least +up_most))))
				((= hops most) (near-flight +dart_pass_ahead (* (get :side craft) +dart_pass_aside) +dart_pass_up))
				((near-flight +dart_gone_ahead 0d +dart_gone_up)))))
	(bind '(cx cy cz) (get :at craft))
	(bind '(gx gy gz) (get :goal craft))
	(defq k (min 1d (* dt (if (>= hops most) 3d (get :ease craft))))
		;over the land between here and there, risen to as it goes
		over (max gy (+ (land-along cx cz gx gz) +craft_floor))
		x (+ cx (* (- gx cx) k)) z (+ cz (* (- gz cz) k))
		y (max (+ cy (* (- over cy) k)) (+ (land-at x z) +craft_last)))
	(craft-go craft x y z dt)
	(if (> (- y height) +gone_up) (craft-gone craft)))

(defun craft-matrix (craft)
	; (craft-matrix craft) -> mat4x4
	;the craft in the world: where it is, its way, its lean into a turn, and
	;its size. Its left and up are the level ones leant over, as the
	;flight's right and up are: its x to the left, so its x, up and nose
	;turn as a right hand does, never a mirror, which would turn its faces
	;inside out
	(bind '(x y z) (get :at craft))
	(bind '(hx hz) (get :head craft))
	(defq lean (get :lean craft) s (get :size craft)
		c (recip (sqrt (+ 1d (* lean lean)))) sn (* lean c)
		lx (* hz c) ly sn lz (* (neg hx) c)
		ux (* (neg hz) sn) uy c uz (* hx sn))
	(doubles (* lx s) (* ux s) (* hx s) x
		(* ly s) (* uy s) 0d y
		(* lz s) (* uz s) (* hz s) z
		0d 0d 0d 1d))

(defun hues (seconds rate)
	; (hues seconds rate) -> doubles
	;a light of every colour in turn, as it is now, round them at a rate
	(defq at (* seconds rate))
	(doubles (+ +hue_mid (* +hue_swing (cos at)))
		(+ +hue_mid (* +hue_swing (cos (+ at +third_turn))))
		(+ +hue_mid (* +hue_swing (cos (+ at +two_thirds_turn))))))

(defun craft-draws (craft world seconds)
	; (craft-draws craft world seconds) -> draws
	;a draw for each part of a craft whose mesh has come, by the matrix of
	;it and of the parts it is in. A part spins, tumbles or leans as it
	;spins, so it wobbles; sways, (amount speed phase); breathes; and has a
	;light of every colour in turn, as it says. world is what every part
	;is given the same, (lens eye pvals), (fleet-draws)
	(bind '(lens eye pvals) world)
	(defq mats (list (craft-matrix craft)) out (list))
	(. craft :walk_nodes
		(lambda (node &)
			(cond
				((def? :sway node)
					(bind '(amount speed phase) (get :sway node))
					(defq at (+ (* seconds speed) phase))
					(. node :set_rotation (* amount (sin at)) 0d
						(* amount +sway_cross (cos (* at +sway_cross_rate)))))
				((or (def? :spin node) (def? :tumble node) (def? :tilt node))
					(. node :set_rotation (+ (ifn (get :tilt node) 0d) (* seconds (ifn (get :tumble node) 0d)))
						(* seconds (ifn (get :spin node) 0d)) 0d)))
			(when (def? :breathe node)
				(defq b (+ 1d (* (get :breathe node) (sin (* seconds +breathe_rate)))))
				(. node :set_scale b (/ 1d b) b))
			(if (def? :hues node) (def node :glow (hues seconds (get :hues node))))
			(push mats (defq m (mat4x4-mul (last mats) (. node :get_matrix))))
			(and (def? :part node) (elem-get parts_had (defq part (get :part node)))
				(push out (list (+ +mesh_craft part)
					(list (list 'model m) lens eye)
					(cat pvals (list (list 'tint (get :tint node)) (list 'glow (get :glow node))
						(list 'film (get :film node)) (list 'panels (get :panels node))
						(list 'lamps (get :lamps node)) (list 'patches 0d)))
					'() craft_files)))
			:nil)
		(lambda (&ignore) (pop mats)))
	out)

(defun beaming? (craft)
	; (beaming? craft) -> :t | :nil
	;a craft with its beam on: one that has one, stopped
	(and (get :live craft) (eql (get :phase craft) :beam)))

(defun beam-ease (craft dt)
	; (beam-ease craft dt)
	;how far its beam is on, 0 to 1, eased to whether it is, quickly: it
	;snaps on, and off
	(defq power (ifn (get :beam_power craft) 0d))
	(def craft :beam_power (+ power (* (- (if (beaming? craft) 1d 0d) power)
		(min 1d (* dt +beam_snap))))))

(defun fleet-fly (dt)
	; (fleet-fly dt)
	;each craft that is about flies by its kind; one gone comes again when
	;its time is up, if there are not already as many about as may be
	(defq now (fleet-time) about (reduce (# (if (get :live %1) (inc %0) %0)) crafts 0))
	(each (lambda (craft)
			(cond
				((get :live craft)
					(if (eql (get :flies craft) :dart) (dart-fly craft dt) (swoop-fly craft dt))
					(beam-ease craft dt))
				((and (> now (get :wait craft)) (< about +fleet_most))
					(craft-start craft)
					(++ about))))
		crafts)
	;all moved on and kept apart, the flight where the app has it
	(defq world (fleet-world))
	(nums-scale (doubles (first place) height (second place)) 1d (. (. world :mover) :place flight_thing))
	(. world :step dt))

(defun craft-light (craft seconds)
	; (craft-light craft seconds) -> doubles
	;the colour of the light a craft casts on the land: its :light, or
	;for one of every colour in turn, as its core is now
	(if (def? :light_hues craft) (hues seconds (get :light_hues craft)) (get :light craft)))

(defun fleet-lights (seconds)
	; (fleet-lights seconds) -> ((name val) ...)
	;the craft about for the land's shader, three, each a ball where it is
	;and as big as it, and its light; none, a ball of no size
	(defq out (list) names '((craft_a light_a) (craft_b light_b) (craft_c light_c)) i 0)
	(each (lambda (craft)
			(when (and (get :live craft) (< i 3))
				(bind '(x y z) (get :at craft))
				(bind '(cn ln) (elem-get names i))
				;a beam's pool of light on the land, white and bright
				;its own light at half while its beam is on, the beam's draw
				(push out (list cn (doubles x y z (* (get :size craft) +light_reach)))
					(list ln (nums-scale (craft-light craft seconds)
						(- 1d (* 0.5d (ifn (get :beam_power craft) 0d))))))
				(++ i)))
		crafts)
	(while (< i 3)
		(bind '(cn ln) (elem-get names i))
		(push out (list cn (doubles 0d 0d 0d 0d)) (list ln (rgb 0 0 0)))
		(++ i))
	;the pool of the brightest beam on, where its column meets the land
	(defq pool (doubles 0d 0d 0d 0d) brightest 0d)
	(each (lambda (craft)
			(when (and (get :live craft) (> (defq power (ifn (get :beam_power craft) 0d)) brightest))
				(bind '(x y z) (get :at craft))
				(setq brightest power pool (doubles x z (* (get :size craft) +pool_size) power))))
		crafts)
	(push out (list 'beam pool)))

(defun fleet-beams (view eye seconds)
	; (fleet-beams view eye seconds) -> draws
	;the beams of the craft that have them on: a column from under the craft
	;down to the land, as wide as a third of the craft, white,
	;not the colour of the craft's own light; drawn after all else, added
	(reduce (lambda (draws craft)
			(when (and (get :live craft) (> (defq power (ifn (get :beam_power craft) 0d)) +beam_least_power))
				;as far down and as bright as it is on
				(bind '(x y z) (get :at craft))
				(defq top (- y (* (get :size craft) +beam_top)) long (* (- top (land-at x z)) power))
				(when (> long 1d)
					(defq wide (* (get :size craft) +beam_wide))
					(push draws (list +mesh_beam
						(list (list 'model (mat4x4-mul (mat4x4-translate x top z) (mat4x4-scale wide long wide)))
							(list 'lens view) (list 'eye eye))
						(list (list 'colour (nums-scale (rgb 0.95d 0.97d 1.0d) power)) (list 'eye eye) (list 'time seconds))
						;open, both its walls glow, every triangle drawn
						'() beam_files :none))))
			draws)
		crafts (list)))

(defun cow-draws (world seconds)
	; (cow-draws world seconds) -> draws
	;a cow coming up the beam of a craft at a snatch over land: from the
	;land to the craft as the beam is on, slow at first and at the last,
	;turning as it goes, and gone into the craft as the beam goes off
	(bind '(lens eye pvals) world)
	(reduce (lambda (draws craft)
			(when (and (beaming? craft) (not (get :wet craft)) (elem-get parts_had +craft_cow))
				(bind '(x y z) (get :at craft))
				(defq from (get :beamed craft) t (/ (n2d (- (fleet-time) from)) (n2d (- (get :until craft) from)))
					t (ease-unit t)
					ground (+ (land-at x z) +cow_ground) top (- y (* (get :size craft) 0.25d))
					s (* +cow_size (- 1d (* 0.5d (max 0d (- t +cow_shrink_at)) +cow_shrink_rate))))
				(push draws (list (+ +mesh_craft +craft_cow)
					(list (list 'model (mat4x4-mul (mat4x4-translate x (+ ground (* (- top ground) t)) z)
							(mat4x4-mul (mat4x4-roty (* seconds +cow_spin)) (mat4x4-mul (mat4x4-rotx (* t +cow_tumble))
								(mat4x4-scale s s s)))))
						lens eye)
					(cat pvals (list (list 'tint (rgb 0.92d 0.9d 0.86d)) (list 'glow (rgb 0 0 0))
						(list 'film 0d) (list 'panels 0d) (list 'lamps (rgb 0 0 0))
						(list 'patches 1d)))
					'() craft_files)))
			draws)
		crafts (list)))

(defun craft-seen? (craft eye forward)
	; (craft-seen? craft eye forward) -> :t | :nil
	;a craft the eye may see any of: not behind it by more than the craft
	;reaches, twice its size, nor that far outside a cone round the way it
	;looks that holds all of the frame, however it leans. One that is not
	;is not drawn; its light on the land and its beam are their own
	(bind '(x y z) (get :at craft))
	(bind '(ex ey ez) eye)
	(bind '(fx fy fz) forward)
	(defq dx (- x ex) dy (- y ey) dz (- z ez) along (+ (* dx fx) (* dy fy) (* dz fz))
		reach (* (get :size craft) 2d))
	(and (> along (neg reach))
		(<= (- (sqrt (max 0d (- (+ (* dx dx) (* dy dy) (* dz dz)) (* along along)))) (* along +seen_cone))
			(* reach +seen_reach))))

(defun fleet-draws (view eye forward seconds)
	; (fleet-draws view eye forward seconds) -> draws
	;the craft about that the eye may see, and a cow coming up a beam. What
	;every part of them is given the same is made the once, (lens eye
	;pvals), the one entry or list for them all
	(defq world (list (list 'lens view) (list 'eye eye)
		(list (list 'sun sun) (list 'haze haze) (list 'above above) (list 'eye eye) (list 'time seconds)
			(list 'daylight daylight) (list 'shine shine))))
	(cat (reduce (lambda (draws craft)
			(if (and (get :live craft) (craft-seen? craft eye forward))
				(cat draws (craft-draws craft world seconds)) draws))
		crafts '()) (cow-draws world seconds)))

;module, the crafts and how they fly and are drawn: their numbers,
;prebound, go with it
(export-symbols '(fleet_world flight_thing moos make-scout make-orb make-blob make-triangle make-jelly make-top
	fleet-time fleet-fly fleet-lights fleet-beams fleet-draws))
(env-pop)
