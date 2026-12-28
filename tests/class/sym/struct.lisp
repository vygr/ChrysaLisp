(report-header "The layout of a symbol: a str's, and no more")
(import "class/sym/struct.inc")

(assert-eq "it is as long as a str" +str_size +sym_size)
(assert-eq "so its length is where a str has it" 6 (getf 'ss_abc +str_length 0))
(assert-eq "and its characters are where root.inc says a str's are" +str_data +str_size)
(assert-eq "the first of them" (ascii-code "s") (obj-get 'ss_abc +str_data +type_ubyte))
