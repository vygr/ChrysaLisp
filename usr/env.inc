;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the user's environment, *env*, each app task its own
;
; Chris: "one app task global variable with the (env) properties of the
; user". The defaults of the system are here, but for how views look,
; which is the theme's the user has chosen, lib/gui/theme.inc. A user's env.inc,
; usr/<user>/env.inc, gives only what that user has otherwise, as (def
; *env* key value ...), (get key *env*) for what is there already. The
; properties of views, the plain :font :ink and a variant of one, :font_bold
; :paper_toolbar :border_button, the GUI puts on the screen, where each
; widget finds them, gui/lisp.inc. The rest are the user's settings,
; :home :user :clock_timezone :terminal_prompt and so on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(ffi "gui/font/lisp_create" create-font)
; (create-font name pixels) -> font

;the look of views is of the theme the user has, lib/gui/theme.inc
(import "lib/gui/theme.inc")

(defq *login_root* (path-to-file) *env* :nil
	;the user's properties as a list, and a root view with them, each task
	;its own, (env-props) (env-root) of gui/lisp.inc
	*env_props* :nil *env_root* :nil)

(defun env-load (user)
	; (env-load user) -> env
	;*env* of the user: the defaults, then what the user has otherwise
	(setq *env* (env 101) *env_props* :nil *env_root* :nil)
	(defq home (cat "usr/" user "/"))
	(bind '(look symbols) (theme-parts (theme-current home)))
	(defq symbols (theme-file symbols) props (theme-props look symbols))
	(def *env* :user user :home home :symbol_file symbols
		;the apps the launcher starts, where it is, and the desktop
		:launcher_auto_apps '("desktop/eyes") :launcher_position :center
		:window_x 0 :window_y 0 :window_width 1280 :window_height 960
		:wallpaper_images '("apps/system/wallpaper/data/wallpaper640x480.tga"
			"apps/system/wallpaper/data/wallpaper1280x1024.tga"
			"apps/system/wallpaper/data/wallpaper1920x1080.tga")
		;the colour of a plain wallpaper, one with no images
		:wallpaper_paper 0xff15181d
		;which way the mouse wheel scrolls, across and up and down: 1 as the
		;host gives it, -1 the other way
		:wheel_x 1 :wheel_y 1
		;the terminal's prompt and how much it keeps
		:terminal_prompt (cat user "> ") :terminal_lines 500
		;timezones must be locations not abbreviations, lib/date/date.inc
		:clock_timezone "Etc/GMT" :clock_analog :t :clock_digital :t
		:clock_twelve_hour :t :clock_seconds :t :clock_pad_hour :nil :clock_dotw :t :clock_numerals :t
		:keyboard_map "lib/gui/keys_macbook_uk.inc"
		;the fonts every theme has
		:font_display (create-font "fonts/OpenSans-Bold.ctf" 32)
		:font_sub_title (create-font "fonts/OpenSans-Bold.ctf" 16)
		:font_window (create-font "fonts/OpenSans-Regular.ctf" 18)
		:font_body (create-font "fonts/OpenSans-Regular.ctf" 14)
		:font_bold (create-font "fonts/OpenSans-Bold.ctf" 14)
		:font_small (create-font "fonts/OpenSans-Regular.ctf" 12)
		:font_tiny (create-font "fonts/OpenSans-Regular.ctf" 10)
		:font_medium_symbol (create-font symbols 22)
		:font_small_toolbar (create-font symbols 16)
		:font_tiny_symbol (create-font "fonts/Symbols-Bold.ctf" 10)
		:font_terminal (create-font "fonts/Hack-Regular.ctf" 16)
		:font_medium_terminal (create-font "fonts/Hack-Regular.ctf" 14)
		:font_small_terminal (create-font "fonts/Hack-Regular.ctf" 12)
		:font_editor (create-font "fonts/Hack-Regular.ctf" 20)
		:font_tip (create-font "fonts/OpenSans-Regular.ctf" 14)
		:font_warning (create-font symbols 64))
	;the look of views, the theme's, lib/gui/theme.inc
	(each (lambda ((key val)) (def *env* key val)) props)
	(import (cat home "env.inc"))
	;what the user has of their own of it, a new theme leaves that
	(def *env* :look_own (map (const first) (filter (lambda ((key val)) (nql (get key *env*) val)) props)))
	*env*)

;the user of a session that was started as one, run.sh -u name, every node
;of it is told as it starts, (node-start). Else the user the machine has,
;who last signed on
(env-load (ifn (get '*env_node_user*) (load (cat *login_root* "current"))))
