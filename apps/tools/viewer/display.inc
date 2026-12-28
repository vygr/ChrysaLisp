;the Viewer's and Hexview's display, the Editor's and the file meta data

(import "././edit/display.inc")

(defun select-node (file)
	;highlight and show the selected file
	(. *file_selector* :select_node file))
