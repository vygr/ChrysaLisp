(report-header "Images: the numbers of a PNG by its standard, and the header of a CPM")

(import "lib/image/struct.inc")

;the PNG specification, 11.2.2 the colour types: 1 a palette, 2 colour, 4 alpha
(assert-list-eq "the colour types are the sums of their bits" (list 0 2 (+ 2 1) 4 (+ 2 4))
	(list +png_grey +png_rgb +png_palette +png_grey_alpha +png_rgba))
;9.2, the filter types
(assert-list-eq "the filters" '(0 1 2 3 4)
	(list +png_filter_none +png_filter_sub +png_filter_up +png_filter_average +png_filter_paeth))

;.cpm files there are have this
(assert-eq "a CPM's header is 7 numbers of 4 bytes" 28 +cpm_size)
(assert-list-eq "in their order" '(0 4 8 12 16 20 24)
	(list +cpm_ident +cpm_flags +cpm_version +cpm_type +cpm_width +cpm_height +cpm_reserved_1))
(assert-list-eq "its flags" '(1 2) (list +cpm_flag_rle +cpm_flag_lz4))
