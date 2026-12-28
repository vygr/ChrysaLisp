(report-header "Media: spectrum, a tone is loud in its own band and nothing is 0 in all")
(import "lib/media/spectrum.inc")

(defq sp_n 512 sp_rate 32000 sp_bands 16 sp_low (const (n2d 40)) sp_full (const (n2d 32767))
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
(assert-eq "a border more than the bands" (inc sp_bands) (length sp_edges))
(assert-true "none before the one before" (every (const <=) (slice sp_edges 0 -2) (slice sp_edges 1 -1)))
(assert-eq "the first is the first frequency there is" 1 (first sp_edges))
(assert-eq "the last is the end of them all" (/ sp_n 2) (last sp_edges))

(each (lambda (bin)
		(assert-eq (cat "a tone of " (str (/ (* bin sp_rate) sp_n)) "Hz is loudest in its band")
			(sp-band (/ (* bin sp_rate) sp_n)) (sp-loudest (spectrum-bands sp_made (sp-tone bin sp_full) 0))))
	'(20 40 150))
(assert-list-eq "silence is nothing in all" (map! (lambda () +double_0) '() 0 sp_bands)
	(spectrum-bands sp_made (pad "" (* sp_n 2 +short_size) "\x00") 0))

(defq sp_top (reduce (const max) (spectrum-bands sp_made (sp-tone 40 sp_full) 0))
	sp_tenth (reduce (const max) (spectrum-bands sp_made (sp-tone 40 (/ sp_full +double_10)) 0)))
(assert-true "a tone as loud as can be is about 80 of 512 frames" (< (const (n2d 78)) sp_top (const (n2d 82))))
(assert-true "one a tenth as high is 20 decibels less" (< (abs (- sp_top sp_tenth (const (n2d 20)))) +double_1/10))
(assert-list-eq "from a frame on, the frames before it are not heard" (spectrum-bands sp_made (sp-tone 40 sp_full) 0)
	(spectrum-bands sp_made (cat (sp-tone 150 sp_full) (sp-tone 40 sp_full)) sp_n))
