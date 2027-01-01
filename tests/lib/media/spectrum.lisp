(report-header "Media: spectrum, a tone is loud in its own band and nothing is 0 in all")
(import "lib/consts/numbers.inc")
(import "lib/media/spectrum.inc")

(defq sp_n 512 sp_rate 32000 sp_bands 16 sp_low 40d sp_full 32767d
	sp_made (spectrum-make sp_n sp_rate sp_bands))

(defun sp-tone (bin level)
	; (sp-tone bin level) -> pcm
	;frames of a tone of so many waves in the FFT, on both sides
	(defq by (/ (* +double_2pi (n2d bin)) (n2d sp_n)))
	(apply (const cat) (map! (lambda ()
			(defq s (char (n2i (* level (sin (* by (n2d (!)))))) +short_size))
			(cat s s)) '() 0 sp_n)))
(defun sp-loudest (bands)
	; (sp-loudest bands) -> index
	(find (reduce (const max) bands) bands))

;a band's edges go from 40Hz to half the rate each by the same ratio, so
;the band of a frequency is how far along that it is, by their logs
(defun sp-band (hz)
	; (sp-band hz) -> index
	(n2i (/ (* (n2d sp_bands) (log (/ (n2d hz) sp_low))) (log (/ (n2d (/ sp_rate 2)) sp_low)))))

(defq sp_edges (. sp_made :find :edges))
(assert-list-eq "a border more than the bands, none before the one before, from the first frequency there is to the end of them all" (list (inc sp_bands) :t 1 (/ sp_n 2))
	(list (length sp_edges) (every (const <=) (slice sp_edges 0 -2) (slice sp_edges 1 -1)) (first sp_edges) (last sp_edges)))

(assert-list-eq "a tone of 1250Hz, and one of 9375Hz, is loudest in its band" (map (const sp-band) '(1250 9375))
	(map (# (sp-loudest (spectrum-bands sp_made (sp-tone %0 sp_full) 0))) '(20 150)))
(assert-list-eq "silence is nothing in all" (map! (lambda () 0d) '() 0 sp_bands)
	(spectrum-bands sp_made (pad "" (* sp_n 2 +short_size) "\x00") 0))

(defq sp_top (reduce (const max) (spectrum-bands sp_made (sp-tone 40 sp_full) 0))
	sp_tenth (reduce (const max) (spectrum-bands sp_made (sp-tone 40 (/ sp_full 10d)) 0)))
(assert-true "a tone as loud as can be is about 80 of 512 frames, one a tenth as high is 20 decibels less"
	(and (< 78d sp_top 82d) (< (abs (- sp_top sp_tenth 20d)) 0.1d)))
(assert-list-eq "from a frame on, the frames before it are not heard" (spectrum-bands sp_made (sp-tone 40 sp_full) 0)
	(spectrum-bands sp_made (cat (sp-tone 150 sp_full) (sp-tone 40 sp_full)) sp_n))
