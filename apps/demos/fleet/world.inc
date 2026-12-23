;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the world a battle's name brings: its planet, (planet-of),
; lib/gpu/planet.inc, and if the station over it has a beanstalk down to
; it; one of a gas giant has none, nor has one whose ground is molten; or
; if there is no station at all, only ships.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/planet.inc")

;a world's fields
(enums +world 0
	(enum planet stalk station))

;module
(env-push)

(defq +world_hundred (n2d 100)
	;how many worlds in a hundred have no station
	+world_alone (n2d 30)
	;of each kind of planet, +planet, how many in a hundred stations over
	;one have a stalk down to it
	*world_stalks* '(65 0 70 60 0 40 60 50 0)
	;the first battle there was, an Earth and its stalk
	*world_first* "home fleet")

(defun world-of (name)
	; (world-of name) -> world
	;the world of a battle's name, the same for anyone given it: its planet
	;by the name, and what is over that by two of the same picks; there is a
	;station at one named for what planet it is
	(cond
		((eql (rnd-name-key name) (rnd-name-key *world_first*)) (list (planet-row +planet_earth) :t :t))
		(:t (bind '(stalk station) (if (planet-named name) (list +double_0 +double_1)
				(map (# (elem-get (planet-picks name) %0)) '(1 3))))
			(defq planet (planet-of name) station (>= (* station +world_hundred) +world_alone))
			(list planet (and station (< (* stalk +world_hundred) (n2d (elem-get *world_stalks* (first planet))))) station))))

;module
(export-symbols '(*world_stalks* *world_first* world-of))
(env-pop)
