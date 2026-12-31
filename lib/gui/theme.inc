;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/gui/theme.inc - the theme of a desktop
;
; A theme is the look of every view: its papers, inks and fonts, how wide
; its edges are, how round its corners, and the greys of its skins,
; lib/gui/skin.inc. Each is a file, lib/gui/themes/<name>.tre, a new one is
; there to be chosen by being there, and has every name the others have.
; Which of the symbol fonts the toolbars are drawn with is chosen beside
; it, the symbols command makes them, so any theme may have any symbols.
;
; What a user chose is kept in usr/<user>/theme.tre, and is what an app
; starts with. It is one str as it is passed about, "Slate,Light". What a
; user's own env.inc says otherwise is laid over the theme, usr/env.inc. It
; can be changed while apps are running: the GUI is told, (gui-theme-rpc),
; it tells every window, and a window finds its look again, lays itself out
; and draws, (. window :event). The Themes app is how it is chosen.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././collections/tree.inc")

(defq +theme_folder "lib/gui/themes/" +theme_version 100
	;the theme a user has who has not chosen
	+theme_look "Slate"
	;the symbol fonts, a name and the file, the first for who has not chosen
	+theme_symbols ''(("Light" "fonts/Symbols-Light.ctf") ("Regular" "fonts/Symbols.ctf")
		("Bold" "fonts/Symbols-Bold.ctf") ("Sharp" "fonts/Symbols-Sharp.ctf")))

(defun theme-file (symbols)
	; (theme-file symbols) -> file
	;the font of that name, that of the first if there is none
	(second (ifn (some (# (if (eql (first %0) symbols) %0)) +theme_symbols) (first +theme_symbols))))

(defun theme-path (look)
	; (theme-path look) -> file
	(cat +theme_folder look ".tre"))

(defun theme-named (look symbols)
	; (theme-named look symbols) -> name
	;the two of a choice as the one str
	(cat look "," symbols))

(defun theme-parts (name)
	; (theme-parts name) -> (look symbols)
	;the two of a choice, one there is no such of the one who has not chosen has
	(bind '(&optional look symbols) (split name ","))
	(list (if (and look (pii-fstat (theme-path look))) look +theme_look)
		(if (some (# (eql (first %0) symbols)) +theme_symbols) symbols (first (first +theme_symbols)))))

(defun theme-looks ()
	; (theme-looks) -> (look ...)
	;the names of the themes there are, in order
	(sort (map (# (slice %0 0 (- (length %0) (const (length ".tre")))))
		(filter (# (ends-with ".tre" %0)) (map (const first) (partition (split (pii-dirlist +theme_folder) ",") 2))))))

(defun theme-props (look file)
	; (theme-props look file) -> ((key val) ...)
	;the names of a theme and their values, its fonts made, file the font of
	;its symbols
	(defq out (list))
	(. (tree-load (file-stream (theme-path look))) :each (lambda (key val)
		(unless (eql key :version)
			(if (starts-with ":font_" (str key))
				(setq val (if (num? val) (create-font file val) (create-font (first val) (second val)))))
			(push out (list key val)))))
	out)

(defun theme-current (home)
	; (theme-current home) -> name
	;what a user has, home is usr/<user>/. It is read by every app as it
	;starts, before there is a lock service to ask, so with no lock, and a
	;file that does not read is one never written
	(defq kept :nil)
	(if (pii-fstat (cat home "theme.tre"))
		(catch (setq kept (tree-load (file-stream (cat home "theme.tre")))) :t))
	(bind '(look symbols) (if (Emap? kept) (gather kept :look :symbols) '(:nil :nil)))
	(apply (const theme-named) (theme-parts (theme-named (ifn look "") (ifn symbols "")))))

(defun theme-save (home name)
	; (theme-save home name)
	;what a user has from now on
	(bind '(look symbols) (theme-parts name))
	(tree-save (file-stream (cat home "theme.tre") +file_open_write)
		(scatter (Emap) :version +theme_version :look look :symbols symbols)))
