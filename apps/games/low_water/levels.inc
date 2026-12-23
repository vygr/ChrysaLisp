;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, its four missions, their sectors' maps and all that is
; written in them, Anthony Green's, from his game.lisp. A sector is
; (label objective approach prompt tiles panel_route exit_route ...), as
; (sector-make) takes it, sector.inc, which says what each tile is. The
; routes are the way through it, to its control and on to its hatch, tiles
; as (column row), with :use where a control is worked: what a test walks.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sector.inc")

;module
(env-push)

(defq +levels_intake ''(
	("FILTER HALL" "FIND THE FILTER BYPASS" "CROSS THE DRAINED FILTER BED" "OPEN FILTER BYPASS"
		("###########"
		"#X   a  ~ #"
		"#   ~~  c #"
		"#3333333  #"
		"#     w~ w#"
		"##G########"
		"# +     P #"
		"# + B    $#"
		"#     B   #"
		"#  T   S  #"
		"###########")
		((7 9) (8 6))
		((2 4) (8 3) (8 1) (1 1))
		:theme 1 :ceilings ((1 1 9 4 6.4) (4 6 3 2 2.4))
		:log ("SHIFT LOG 01:52  -  SURGE ALARM.  THE CORE WANTS A FULL SEAL."
			"01:58  -  THE MAINTENANCE UNITS ARE IGNORING CREW BADGES."
			"02:03  -  REYES WENT FOR THE PUMPS.  NO ANSWER SINCE."))
	("SCREEN RACKS" "REACH THE SCREEN HOIST" "CROSS THE SCREEN RACKS" "LIFT THE SCREEN"
		("###############"
		"#  d        X #"
		"#   d  s   +  #"
		"##########  + #"
		"#      ~ +  + #"
		"#  + B   w  B #"
		"###G###########"
		"#  +      P   #"
		"#  +   #  +   #"
		"#  +   #  +   #"
		"#  +   #  +   #"
		"#  S  T   +   #"
		"###############")
		((10 11) (10 7))
		((3 7) (3 4) (12 4) (12 1))
		:theme 1 :ceilings ((1 1 13 2 5.6) (5 4 5 2 2.4))
		:log ("THE SCREEN RACKS ARE CHOKED WITH STORM DEBRIS."
			"SKITTERS CLEAR THE BARS.  TONIGHT THEY ARE CLEARING US OUT."
			"I LEFT THE RACK SCATTERGUN BY THE HOIST.  TAKE IT."))
	("SURGE GALLERY" "REACH THE SURGE ISOLATOR" "REACH THE CONTROL LOCK" "ISOLATE THE SURGE"
		("#############"
		"#  d  w  c  #"
		"# c  ~3   d #"
		"#  B  3  w~X#"
		"#     3     #"
		"##G##########"
		"# +      P  #"
		"# + B     B #"
		"#  K  B  K  #"
		"#  S  T     #"
		"#############")
		((3 8) (9 8) (9 6))
		((2 4) (2 1) (10 1) (10 2) (11 3))
		:theme 2 :ceilings ((1 1 11 4 7.2) (5 8 3 1 2.4) (4 6 4 2 6.4)) :pieces ((:burst_main 6 6))
		:log ("BREAKERS WEST, THEN EAST, OR THE ISOLATOR WILL NOT TAKE."
			"THE CORE RE-ARMS THE SEALS FASTER THAN WE CAN TRIP THEM."))
	("RELIEF MANIFOLD" "VENT THE RELIEF MANIFOLD" "REACH THE EVACUATION RELAY" "VENT THE MANIFOLD"
		("###############"
		"# X           #"
		"# +   s   c   #"
		"# +  B    B + #"
		"# + c    c  + #"
		"# #########   #"
		"############G##"
		"# P         + #"
		"# +     B   + #"
		"# +  B   $  + #"
		"# +         + #"
		"#       T  S  #"
		"###############")
		((2 11) (2 7))
		((12 7) (12 4) (2 4) (2 1))
		:theme 2 :ceilings ((1 1 13 4 6.0) (3 8 5 3 2.4))
		:log ("IF THE MANIFOLD DOES NOT VENT, THE INTAKE WALL GOES."
			"THE OTHERS MADE THE CHANNEL.  I STAYED FOR THE LAST VALVE."))
	("EVACUATION CONTROL" "POWER THE EVACUATION RELAY" "CLEAR THE CONTROL DECK" "POWER RELAY"
		("#############"
		"#  r qXq r  #"
		"# s ~ + ~ s #"
		"#   B + B   #"
		"# c   +   c #"
		"######G######"
		"#  P  +     #"
		"#  +  B     #"
		"#  S   T    #"
		"#############")
		((3 6))
		((6 6) (6 4) (6 2) (6 1))
		:theme 3 :ceilings ((1 1 11 4 7.2) (8 6 4 3 2.4))
		:log ("THE CHANNEL OPENS FROM THIS DECK.  THE CORE WILL FIGHT FOR IT."
			"IT PURGES THE DECK WHEN THE RELAY ARMS.  RELOAD WHILE IT FLOODS."))))

(defq +levels_tidal ''(
	("LOCK APPROACH" "REACH THE LOCK CONTROL" "CROSS TO THE UPPER LOCK" "OPEN THE UPPER LOCK"
		("#############"
		"#     X     #"
		"#  c   B  s #"
		"#  B  +     #"
		"#  +    c   #"
		"##G##########"
		"#3Q33LLL#   #"
		"#3333LvL#   #"
		"#3333LLLD   #"
		"#3333LLL#TS #"
		"#############")
		((10 8) (8 8) (6 8) (6 7 :use) (4 7) (2 7) (2 6))
		((2 4) (6 4) (6 2) (6 1))
		:theme 5 :ceilings ((1 1 11 4 6.4) (9 6 3 2 2.4) (5 6 3 4 7.2)) :pieces ((:sluice_wheel 6 9))
		:log ("LOCK CHAMBERS: FLOOD TO RISE, DRAIN TO FALL.  SIMPLE."
			"THE UPPER CONTROL CAN ONLY BE REACHED ON THE WATER."))
	("DROWNING CHAMBER" "OPEN THE CHAMBER GALLERY" "SEAL THE CHAMBER" "OPEN THE GALLERY"
		("###############"
		"#X            #"
		"#   ######### #"
		"#   #LLLLLLL# #"
		"# s #LcLWLcL# #"
		"#   #LLLLLLL# #"
		"#   ####D#### #"
		"#     V       #"
		"########G######"
		"#  +   P      #"
		"#  +    B     #"
		"#  S  T       #"
		"###############")
		((3 9) (7 9))
		((8 7) (6 7 :use) (2 7) (2 1) (1 1))
		:theme 5 :ceilings ((1 1 3 7 7.2) (4 7 4 1 2.4)) :pieces ((:tide_line) (:lockers 1 4))
		:log ("THREE UNITS ARE PARKED IN THE CHAMBER.  ITS VALVE IS OUTSIDE."
			"SALT WATER AND MOTORS DO NOT MIX."))
	("VALVE GALLERY" "REACH THE GALLERY CONTROL" "CLEAR THE VALVE GALLERY" "RELEASE THE GALLERY"
		("#############"
		"#  c     X  #"
		"#   33333 c #"
		"#   33333   #"
		"#  W B+     #"
		"#     +     #"
		"######G######"
		"#     3333Q3#"
		"#  B  3  e $#"
		"#  S 123  T #"
		"#############")
		((4 9) (6 9) (6 7) (10 7))
		((6 5) (10 4) (10 1) (9 1))
		:theme 5 :ceilings ((1 1 11 5 6.0) (1 7 4 1 2.4))
		:log ("WARDENS TURN SLOWLY.  GET BEHIND THEM."
			"THEY VENT AFTER THEY STRIKE.  THAT IS YOUR WINDOW."))
	("EEL CISTERN" "REACH THE CISTERN CONTROL" "CROSS THE CISTERN" "OPEN THE CISTERN"
		("#############"
		"#  c   X    #"
		"#  ~~~ ~~~ $#"
		"#  ~w~ ~w~ B#"
		"#  c  +     #"
		"##########G##"
		"#   #LLL33Q3#"
		"#   DLvL3333#"
		"#   #LeL3333#"
		"#TS #eLL3333#"
		"#############")
		((2 7) (4 7) (5 7) (6 7 :use) (8 7) (10 7) (10 6))
		((10 4) (7 4) (7 1))
		:theme 5 :ceilings ((1 1 11 4 6.4) (1 6 3 1 2.4))
		:log ("SOMETHING CAME IN WITH THE TIDE.  LONG.  FAST.  IT GLOWS."
			"THEY ONLY HUNT IN DEEP WATER.  STAY OUT OF IT WHEN YOU CAN."))
	("SEA LOCK" "ARM THE SEA LOCK" "HOLD THE SEA LOCK" "ARM THE SEA LOCK"
		("#############"
		"#  q qXq q  #"
		"# s   +   d #"
		"#   3 +   B #"
		"# W ~B+ ~ d #"
		"######G######"
		"#  P  +     #"
		"#  +  B  B  #"
		"#  S   T    #"
		"#############")
		((3 6))
		((6 6) (6 4) (6 2) (6 1))
		:theme 5 :ceilings ((1 1 11 4 7.2) (8 6 4 2 2.4))
		:log ("ARM THE SEA LOCK AND THE OUTER ROUTE TO THE CORE OPENS."
			"THE CORE IS LISTENING ON EVERY CHANNEL.  SO AM I."))))

(defq +levels_storm ''(
	("CREST ACCESS" "OPEN THE CREST BULKHEAD" "CROSS THE CREST" "OPEN THE BULKHEAD"
		("#############"
		"%X      c   %"
		"%%%%%%%%  f %"
		"%    B    c %"
		"%           %"
		"###G#########"
		"%  +     P  %"
		"%     B   T %"
		"%     S     %"
		"#############")
		((9 6))
		((3 4) (9 3) (9 1) (1 1))
		:theme 6
		:log ("THE CREST WALK IS THE ONLY DRY ROUTE LEFT TO THE CORE."
			"KEEP LOW BEHIND THE PARAPETS.  THE WIND WILL TRY TO TAKE YOU."))
	("WAVE BREAK" "OPEN THE BREAKWATER GATE" "CROSS THE WAVE BREAK" "OPEN THE BREAKWATER"
		("###############"
		"%  X          %"
		"% B    d   B  %"
		"%   B      d  %"
		"%     f    B  %"
		"%  B      B   %"
		"###########G###"
		"%   P      +  %"
		"%      B   +  %"
		"%  B      T  $%"
		"%          S  %"
		"###############")
		((4 7))
		((11 5) (3 1))
		:theme 6
		:log ("WAVES ARE BREAKING CLEAN OVER THE DECK NOW."
			"GET BEHIND A BREAKWATER BLOCK WHEN THE HORN SOUNDS."))
	("PYLON WALK" "OPEN THE PYLON GATE" "CROSS UNDER THE PYLONS" "OPEN THE PYLON GATE"
		("#############"
		"%  X        %"
		"%33333   c  %"
		"%3  f   f  $%"
		"%2     +    %"
		"%1     +B c %"
		"######G######"
		"%  P  +  T  %"
		"%  B  +  B  %"
		"%     S     %"
		"#############")
		((6 7) (3 7))
		((6 5) (6 1) (3 1))
		:theme 6
		:log ("THE SERVICE WALKWAY GIVES YOU THE HIGH GROUND."
			"THE INSPECTION DRONES DO NOT CARE ABOUT HIGH GROUND."))
	("SPRAY LINE" "OPEN THE SPRAY GATE" "HOLD THE SPRAY LINE" "OPEN THE SPRAY GATE"
		("#############"
		"%  s      X %"
		"%   %%%%%%%%%"
		"%  d      s %"
		"%%%%%%%%%   %"
		"%       d   %"
		"###G#########"
		"%  +     P  %"
		"%     T  B  %"
		"%  S        %"
		"#############")
		((3 7) (9 7))
		((3 5) (10 5) (10 3) (2 3) (2 1) (10 1))
		:theme 6
		:log ("THE CORE SHAFT IS PAST THE NEXT BULKHEAD."
			"THE SENTRIES WATCH THE WHOLE LINE.  DO NOT STOP MOVING."))
	("CORE SHAFT" "ARM THE SHAFT HOIST" "HOLD THE SHAFT HEAD" "ARM THE SHAFT HOIST"
		("#############"
		"%    qXq    %"
		"% f   +   f %"
		"% B   +     %"
		"% W  B+   d %"
		"######G######"
		"%  P  +  T  %"
		"%  +  B     %"
		"%  S        %"
		"#############")
		((3 6))
		((6 6) (6 4) (6 2) (6 1))
		:theme 6
		:log ("THE HOIST DROPS STRAIGHT INTO THE CORE HALLS."
			"ARM IT AND HOLD THE HEAD UNTIL THE CAGE IS UP."))))

(defq +levels_core ''(
	("CORE INTAKE" "OPEN THE CORE INTAKE" "CLIMB TO THE UPPER HALL" "OPEN THE INTAKE GATE"
		("#############"
		"#33333Y33333#"
		"#3  f   f  3#"
		"#2 c     c 2#"
		"#1   B+    1#"
		"######G######"
		"#33Q3  +    #"
		"#3333  B    #"
		"#3321  T S  #"
		"#############")
		((5 8) (4 8) (2 8) (2 6) (3 6))
		((6 4) (2 4) (1 4) (1 2) (1 1) (6 1))
		:theme 7 :ceilings ((1 1 11 4 6.4) (9 6 3 1 2.4))
		:log ("THE PUMPS ARE DEAD.  THE CORE HAS OPENED ITS OWN FLOODGATES."
			"GET UP AND STAY UP.  THE FLOOR WILL NOT STAY DRY FOR LONG."))
	("SERVER HALL" "OPEN THE SERVER HALL" "CLIMB OVER THE RACKS" "OPEN THE HALL GATE"
		("###############"
		"#Y333333333333#"
		"#  B  f  B  2 #"
		"#  B  c  B  1 #"
		"#     +       #"
		"#######G#######"
		"#   +   333Q3 #"
		"# B + B 3     #"
		"#   +   21 T  #"
		"# S          $#"
		"###############")
		((9 9) (9 8) (8 8) (8 6) (11 6))
		((7 4) (12 4) (12 3) (12 1) (1 1))
		:theme 7 :ceilings ((1 1 13 4 5.6) (1 6 3 2 2.4))
		:log ("EVERY RACK IN HERE IS RUNNING THE SAME ORDER: HOLD THE CORE."
			"IT IS NOT MALICE.  IT IS A FLOOD PLAN WITH NOBODY LEFT TO STOP IT."))
	("COOLANT SHAFT" "OPEN THE COOLANT SHAFT" "CLIMB ABOVE THE COOLANT" "OPEN THE SHAFT GATE"
		("#############"
		"#33333333333#"
		"#3  e   e  3#"
		"#2    W    Y#"
		"#1      B   #"
		"#########G###"
		"#  P     +e #"
		"#  +  B  +  #"
		"#  S     T  #"
		"#############")
		((3 6))
		((9 4) (2 4) (1 4) (1 2) (1 1) (11 1) (11 2) (11 3))
		:theme 7 :ceilings ((1 1 11 4 8.0) (4 6 4 2 2.4))
		:log ("THE COOLANT SHAFT IS FULL OF THE THINGS FROM THE LOCKS."
			"THEY FOLLOW THE WATER UP.  KEEP ABOVE IT."))
	("MASTER BUS" "OPEN THE MASTER BUS" "CROSS THE MASTER BUS" "OPEN THE BUS GATE"
		("#############"
		"#Y3333333333#"
		"#  s    s  3#"
		"#   B   c  2#"
		"#      c   1#"
		"###G#########"
		"#  +    3Q33#"
		"#$ +  B 3333#"
		"#  T  S 1233#"
		"#############")
		((7 8) (8 8) (10 8) (10 7) (9 6))
		((3 4) (11 4) (11 2) (11 1) (1 1))
		:theme 7 :ceilings ((1 1 11 4 6.4) (4 6 3 1 2.4))
		:log ("THE MAINTENANCE RIG IS IN THE CORE ROOM.  IT BUILT HALF OF THIS PLACE."
			"THE MASTER BREAKER IS BEHIND IT.  THERE IS NO OTHER WAY."))
	("CONTROL CORE" "ENTER THE CORE CHAMBER" "DESTROY THE MAINTENANCE RIG" "OPEN THE CORE CHAMBER"
		("###############"
		"#33333Y3333333#"
		"#3           3#"
		"#3           3#"
		"#2     R     2#"
		"#1           1#"
		"#             #"
		"#######G#######"
		"#  P  +   T   #"
		"#     S       #"
		"###############")
		((3 8))
		((7 6) (2 6) (1 5) (1 3) (1 1) (6 1))
		:theme 7 :ceilings ((1 1 13 6 8.0) (9 8 5 2 2.4))
		:log ("ITS COOLANT CORES ARE THE ONLY SOFT PARTS.  THREE OF THEM."
			"WHEN THE BEAM COMES ROUND, GET OVER IT OR GET UP HIGH."))))


(defun mission-make (sectors &rest vals)
	; (mission-make sectors key val ...) -> mission
	;how fast the surge rises in each sector, metres a second; the sector
	;the scattergun and the harpoon gun are found in, if any; do the main
	;controls run pumps, and how high the surge can climb; and what finding
	;every salvage cache of it earns
	(apply (const def) (cat (list (defq m (env 23)) :sectors sectors :pumps :t :flood_cap (dbl 1.7)
		:caches (reduce (# (+ %0 (length (get :caches %1)))) sectors 0)) vals))
	m)

(defq *missions* (list
	(mission-make (cat (list (lock-sector-make)) (map (const sector-make) +levels_intake))
		:name "INTAKE STATION" :code "M1"
		:briefing '("02:14.  THE STORM SURGE HAS SHORTED THE BARRIER'S CONTROL CORE."
			"ITS MAINTENANCE MACHINES ARE RUNNING THE FLOOD-EMERGENCY ROUTINE:"
			"SEAL EVERY SPACE, DEFEND EVERY SPACE.  THAT NOW MEANS AGAINST YOU."
			"YOU ARE THE LAST TECHNICIAN ON SHIFT, AND THE INTAKE IS FLOODING."
			"RUN THE PUMPS, CLEAR THE MACHINES, AND OPEN THE EVACUATION CHANNEL.")
		:goal "OPEN THE EVACUATION CHANNEL" :outcome "CHANNEL OPEN" :final_prompt "OPEN CHANNEL"
		:epilogue "THE CHANNEL HOLDS.  THE CORE IS STILL AWAKE."
		:rates (map (const n2d) '(0.010 0.011 0.012 0.013 0.014 0.016)) :scatter_sector 2
		:upgrade :extended_magazine :upgrade_label "EXTENDED CARBINE MAGAZINE")
	(mission-make (map (const sector-make) +levels_tidal)
		:name "TIDAL LOCKS" :code "M2"
		:briefing '("THE RELAY IS LIVE, BUT THE CORE HAS SEALED THE TIDAL LOCKS."
			"WARDEN UNITS GUARD THE VALVE GALLERIES BEHIND HEAVY SHIELDS."
			"SOMETHING ELSE IS MOVING IN THE LOCK WATER.  THE LOGS CALL THEM EELS."
			"FLOOD AND DRAIN THE CHAMBERS TO REACH THE UPPER WALKWAYS."
			"OPEN THE SEA LOCK AND THE CORE'S OUTER ROUTE IS YOURS.")
		:goal "OPEN THE SEA LOCK" :outcome "SEA LOCK OPEN" :final_prompt "OPEN THE SEA LOCK"
		:epilogue "THE LOCKS ARE OPEN.  THE ONLY WAY ON IS UP, INTO THE STORM."
		:rates (map (const n2d) '(0.010 0.011 0.012 0.013 0.014)) :harpoon_sector 3
		:upgrade :choke :upgrade_label "SCATTERGUN CHOKE")
	(mission-make (map (const sector-make) +levels_storm)
		:name "STORM DECK" :code "M3"
		:briefing '("THE ONLY WAY TO THE CORE NOW RUNS ACROSS THE BARRIER CREST."
			"YOU WILL BE OUTSIDE, IN THE STORM, WITH WAVES BREAKING OVER THE DECK."
			"THE CORE HAS LAUNCHED ITS INSPECTION DRONES.  THEY FLY IN THIS."
			"TIME YOUR CROSSINGS BETWEEN THE WAVES.  DO NOT GET CAUGHT IN THE OPEN."
			"REACH THE CORE ACCESS SHAFT AT THE FAR PIER.")
		:goal "REACH THE CORE ACCESS SHAFT" :outcome "SHAFT REACHED" :final_prompt "RIDE THE HOIST DOWN"
		:epilogue "THE STORM IS BEHIND YOU.  THE CORE IS BELOW."
		:rates (map (const n2d) '(0.008 0.009 0.010 0.010 0.011))
		:upgrade :quick_reload :upgrade_label "QUICK RELOAD")
	(mission-make (map (const sector-make) +levels_core)
		:name "CONTROL CORE" :code "M4"
		:briefing '("THE CORE HALLS ARE GOING UNDER.  THE CORE IS FLOODING ITSELF TO HOLD YOU OUT."
			"ITS MAINTENANCE RIG STANDS BETWEEN YOU AND THE MASTER BREAKER."
			"CLIMB AHEAD OF THE WATER.  KEEP MOVING."
			"SHUT THE CORE DOWN AND THE MACHINES STOP.  THE BARRIER HOLDS."
			"THIS IS THE LAST SHIFT.")
		:goal "SHUT DOWN THE CONTROL CORE" :outcome "CORE SHUT DOWN" :final_prompt "THROW THE MASTER BREAKER"
		:epilogue "THE MACHINES ARE STILL.  THE BARRIER HOLDS.  THE CITY SLEEPS THROUGH THE STORM."
		:rates (map (const n2d) '(0.016 0.018 0.019 0.020 0.008)) :pumps :nil :flood_cap +double_2
		:upgrade :plating :upgrade_label "ARMOUR PLATING")))

;module
(export-symbols '(mission-make *missions*))
(env-pop)
