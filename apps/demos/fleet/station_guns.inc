;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station's own batteries, light: the batteries of the ships'
; kit, ./battery.inc, the medium and the small only. The docks' are
; secondaries, four round the docking port's drum, each in the middle of
; one of its faces between the clamps, standing out from it, and four on
; its top, facing up over the berth. The spokes' are point defence, on
; the outer piece of every +armed_every spoke, one on its top and one
; below, each facing its way along the axis, turning with the ring.
;
; Each host its rows, as a ship design's, ./ships.inc, its tables of the
; ways each may face made by Fleet's farm, ./child.lisp, of the triangles
; of what its batteries stand on, kept clear of it alone, what else is in
; the way not theirs to know: the docks' the drum and its clamps,
; (docks-host), a spoke's its outer piece, (spoke-host). And the
; station's meshes, its parts' with their tubs, (station-meshes).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/battery.inc")

;how far out from the axis a battery on the drum's top is, metres; and
;the spokes armed, every +armed_every, by their numbers round
(defq +dock_top_out (n2d 48)
	*armed_spokes* (map! (# (* (!) +armed_every)) '() 0 (/ +ring_sections +armed_every)))

(defun station-row (at up type)
	; (station-row at up type) -> row
	;a row of a host's table, (battery-mount), of a place, metres, the way
	;it stands out, a unit, and a type
	(cat (map (# (n2i (* %0 +double_10))) at) (map (# (n2i (* %0 (const (n2d 1000))))) up) (list type)))

;the docks' rows, in the station's own frame: the drum's faces' middles
;an eighth round from its corners, so each a sixteenth round from x,
;between the clamps, and its top, a quarter round from them
(defq *dock_guns* (cat
	(map (lambda (k)
			(defq a (* +double_pi (+ (/ (n2d k) +double_2) (const (/ +double_1 (n2d 8)))))
				way (doubles (cos a) (sin a) +double_0))
			(station-row (nums-add (nums-scale way (* +port_radius (cos (const (/ +double_pi (n2d 8)))))) (nums-scale +station_z +port_up))
				way +gun_second))
		'(0 1 2 3))
	(map (lambda (k)
			(defq a (* +double_pi (/ (n2d k) +double_2)))
			(station-row (doubles (* +dock_top_out (cos a)) (* +dock_top_out (sin a)) (+ +port_up +port_half))
				+station_z +gun_second))
		'(0 1 2 3))))

;a spoke's rows, in its outer piece's frame, (station-spoke-into): its top
;and its bottom, halfway along it
(defq *spoke_guns* (list
	(station-row (doubles (* (second (station-spoke-from)) +double_1/2) +double_0 (* +spoke_deep +double_1/2)) +station_z +gun_point)
	(station-row (doubles (* (second (station-spoke-from)) +double_1/2) +double_0 (* +spoke_deep +double_-1/2))
		(doubles +double_0 +double_0 +double_-1) +gun_point)))

(defun station-port ()
	; (station-port) -> floats
	;the docking port, (station-port-into), and its batteries' tubs
	(defq s (solid-make))
	(station-port-into s)
	(battery-tubs s *dock_guns*)
	(station-solid s))

(defun station-armed ()
	; (station-armed) -> floats
	;the outer piece of a spoke armed, (station-spoke-into), and its
	;batteries' tubs
	(defq s (solid-make))
	(station-spoke-into s)
	(battery-tubs s *spoke_guns*)
	(station-solid s))

(defun station-meshes ()
	; (station-meshes) -> (floats ...)
	;the parts' meshes, in the order (station-parts) numbers them: the
	;spindle, the hub, a section of the ring, a spoke's piece, the docking
	;port, a clamp of it, a solar wing and a spoke's outer piece armed
	(list (station-spindle) (station-hub) (station-section) (station-spoke) (station-port) (station-clamp) (station-solar)
		(station-armed)))

(defun docks-host ()
	; (docks-host) -> host
	;the docks' triangles, the drum with its tubs and the clamps, as they
	;stand in the station's frame, (battery-host)
	(defq s (solid-make))
	(station-port-into s)
	(battery-tubs s *dock_guns*)
	(times +clamps
		(defq a (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +clamps))))
		(station-clamp-into s (doubles (cos a) (sin a) +double_0)))
	(battery-host (solid-verts s) +station_vert_size))

(defun spoke-host ()
	; (spoke-host) -> host
	;an armed spoke's outer piece's triangles, in its frame, the piece and
	;its tubs, (battery-host)
	(defq s (solid-make))
	(station-spoke-into s)
	(battery-tubs s *spoke_guns*)
	(battery-host (solid-verts s) +station_vert_size))
