(report-header "GPU: where things are on Space's sky")

(import "lib/gpu/space_sky.inc")

(defq +ks_near (const (n2d 0.0001)))

(defun ks-near? (a b)
	(< (abs (- a b)) +ks_near))

(assert-true "a way is a unit long, whatever it is made of" (progn
	(bind '(x y z) (sky-way 3.0 0.0 -4.0))
	(and (ks-near? x (const (n2d 0.6))) (= y +double_0) (ks-near? z (const (n2d -0.8))))))
(assert-true "each thing's is" (every (# (ks-near? (vec-length %0) +double_1))
	(list pillars_at pillars_across pillars_up sun_at band_pole far_at)))
(assert-true "the Pillars' ways are square to one another" (every (# (ks-near? (nums-dot %0 %1) +double_0))
	(list pillars_at pillars_at pillars_across) (list pillars_across pillars_up pillars_up)))
(assert-true "their across level and to the right, their up up, seen by an eye down z"
	(and (ks-near? (second pillars_across) +double_0) (> (first pillars_across) +double_0) (> (second pillars_up) +double_0) (< (third pillars_at) +double_0)))
;half of 51 degrees has a tangent of 0.47698, and the picture is 6780 by 7071
(defq ks_half (* +double_pi (/ (const (n2d 25.5)) (const (n2d 180)))))
(assert-true "they fill 51 degrees up, and their picture's shape across" (and
	(< (abs (- (second pillars_size) (/ (sin ks_half) (cos ks_half)))) (const (n2d 0.0005)))
	(ks-near? (* (first pillars_size) (const (n2d 7071))) (* (second pillars_size) (const (n2d 6780))))))
(assert-true "the sun is behind, as they are seen" (< (nums-dot sun_at pillars_at) +double_0))
(assert-true "the far nebula is on the other side of the galaxy's band, away from them" (and (< (nums-dot far_at pillars_at) +double_0)
	(< (* (nums-dot far_at band_pole) (nums-dot pillars_at band_pole)) +double_0)))
(assert-true "the sun's light is warm, the nebula's cool and under half of it" (and (> (first sun_light) (second sun_light) (third sun_light))
	(< (first pillars_light) (second pillars_light) (third pillars_light)) (< (third pillars_light) (* +double_1/2 (first sun_light)))))
