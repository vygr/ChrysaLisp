(report-header "The layout of a mailbox's entry: a str's, and no more")
(import "class/entry/struct.inc")

(assert-eq "it is as long as a str" +str_size +entry_size)
(defq en_entry (mail-declare (mail-mbox) "EnStruct" "x"))
(assert-eq "its text is where a str has it" (ascii-code "E") (obj-get en_entry +str_data +type_ubyte))
(assert-eq "and as long as it says" (length en_entry) (getf en_entry +str_length 0))
