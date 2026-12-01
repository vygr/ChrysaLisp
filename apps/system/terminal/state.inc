;;;;;;;;;;;;;;;;;
; state load/save
;;;;;;;;;;;;;;;;;

(import "service/lock/app.inc")

;a history kept that does not read as one: the user's to mend, never saved over
(defq *state_unread* :nil)

(defun config-read (key)
	; (config-read key) -> map
	;the state kept, a new one if there is none. One kept that does not
	;read as it should, a history edited by hand and broken, is the user's
	;to mend: it is not saved over from then on, *state_unread*, and
	;(config-note) says so. One that reads as a history but is older than
	;+config_since, of the .tre encoding before, its lines bracketed, is a
	;new one
	(defq data (catch (tree-load (file-stream key)) :unread) history :nil)
	(cond
		((not data) (scatter (Emap) :version +config_since :history (list)))
		;a map, its history a list of strs, or none: strs alone, a quote
		;left out reads as syms
		((and (find :hmap (type-of data))
				(list? (setq history (ifn (. data :find :history) (list))))
				(every (const str??) history))
			(if (< (ifn (. data :find :version) 0) +config_since)
				(scatter (Emap) :version +config_since :history (list))
				(scatter data :history history)))
		(:t (setq *state_unread* :t)
			(scatter (Emap) :history (list)))))

(defun config-note ()
	; (config-note) -> str
	;a line for a terminal as it starts, "" if there is nothing to say
	(if *state_unread*
		(cat "The history kept, " (get :home *env*) +state_filename
			", does not read: it is left as it is, and not saved to, till it is mended\n")
		""))

(defun config-save ()
	;save terminal state, merged into what is kept, if that reads
	(defq key (cat (get :home *env*) +state_filename))
	(unless *state_unread*
		(with-write-lock key
			(defq meta_map (config-read key))
			(unless *state_unread*
				(bind '(old) (gather meta_map :history))
				(bind '(current) (gather *meta_map* :history))
				(each (# (if (defq i (find %0 old))
							;old entry so pull to front
							(setq old (erase old i (inc i))))
						(push old %0)) current)
				(scatter meta_map :version +config_since :history old
					:zoom (if (get '*window*) (get :zoom *window*) 1.0))
				(tree-save (file-stream key +file_open_write) meta_map)))))

(defun config-load ()
	;load terminal state
	(defq key (cat (get :home *env*) +state_filename))
	(setq *meta_map* (ifn (with-read-lock key (config-read key)) (scatter (Emap) :history (list))))
	(bind '(history zoom) (gather *meta_map* :history :zoom))
	(and zoom (get '*window*)
		(def *window* :zoom zoom))
	(length history))

;;;;;;;;;;;;;;;;
; history search
;;;;;;;;;;;;;;;;

;what was last looked for in the history, and the line that was found
;for it. A line that is still the one found is a search that goes on
(defq *history_find* "" *history_found* :none)

(defun history-find (line)
	; (history-find line) -> :nil | cmd
	;the latest command of the history that has line in it, anywhere.
	;Asked again with what it gave, the one before that, and round to the
	;latest again after the oldest. :nil if none has it. Type some of a
	;command, in any order of typing and asking, and ask till it is there.
	;The Terminal and the TUI both keep their history in *meta_map*, and
	;where they are in it in *history_idx*
	(bind '(history) (gather *meta_map* :history))
	;a line that is not the one last found is a new thing to look for,
	;from the latest. Nothing is changed till something is found
	(defq going (eql line *history_found*) want (if going *history_find* line)
		from (if going (min *history_idx* (length history)) (length history))
		has (# (or (eql want "") (nempty? (substr %0 want))))
		at (some! (# (if (has %0) (!))) (list history) :nil from 0))
	;none older, so from the latest again
	(unless at (setq at (some! (# (if (has %0) (!))) (list history) :nil (length history) 0)))
	(when at
		(setq *history_find* want *history_idx* at *history_found* (elem-get history at))))
