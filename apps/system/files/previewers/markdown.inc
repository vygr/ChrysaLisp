;a markdown document, its first lines set out as Docs would
(file-previewer
	(# (ends-with ".md" %0))
	(lambda (file most_w most_h)
		(when (defq lines (file-lines file 16))
			(def (defq md (Md)) :page_width most_w :zoom 1.0 :base_font_size 11)
			(defq page (preview-page md most_w))
			(. md :populate_lines lines)
			page)))
