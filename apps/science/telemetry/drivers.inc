;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the drivers: the roster this system's Drive races, its drivers.tre, the
; user's alone, and those offered to be added to it: this system's
; training's latest, trained.tre, and every other Telemetry's on the mesh,
; one a system, its roster and its training's. Each Telemetry declares
; +peer_service, its info who it is, and answers a peer's asking: both, as
; lists, (:roster reply), or a driver of either whole, (:driver reply id
; source). It asks every other one every +offer_rate, by a fresh mailbox
; each time, so an answer late or of one gone is never heard; one not
; answering in two rounds, or whose service is gone, is taken off. A driver
; added is asked for by a mailbox of its own, waited on +offer_wait.
;
; The roster, a +roster of lib/nav/race_records.inc, each driver an +entry,
; more of it who it was added from, if it was; as many as the user keeps, the first eight racing, the rest
; waiting, dim, up and down moving them in and out. A driver moved off it
; goes to the
; user's bench, on offer, added back as any offered; one deleted is
; ignored, its hash kept, never offered again: both the user's own, in this
; app's record, telemetry.tre, (record-save).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/crypto/sha256.inc")
(import "lib/nav/race_records.inc")

;a driver as it is listed, (roster-row), its network not; another
;Telemetry's, heard, of offers; a driver on offer, (offers-all), source
;:roster, :trained or :bench; and the one asked for, fetch
(enums +listed 0
	(enum id hp learnt gain argb from hash))
(enums +offered 0
	(enum who mbox drivers heard trained))
(enums +on_offer 0
	(enum who mbox row source))
(enums +fetching 0
	(enum mbox who id when))

(defun peer-name ()
	; (peer-name) -> str
	;who this Telemetry is to the others: its user and its system, no comma
	(cat (ifn (get :user *env*) "user") " " (slice (hex-encode (cat (system-id))) 0 8)))

(defun driver-hash (entry)
	; (driver-hash entry) -> str
	;what a driver is, its hyperparameters, layers and weights, hashed: the
	;same driver whoever has it, by whatever id, however long it has
	;learnt, whatever a driver comes to hold more of
	(enum-bind +entry entry hp description kind params)
	(hex-encode (sha256 (watch-text (list hp description kind params)))))

(defun drivers-of (path)
	; (drivers-of path) -> ((step round next entries extra) hashes)
	;a drivers' file as it is on disk, or none, and each driver's hash, read
	;and hashed again only when the file has changed
	(defq stamp (str (pii-fstat path)) known (. driver_files :find path))
	(cond
		((and known (eql (first known) stamp)) (rest known))
		(:t (defq kept (if (defq f (file-stream path)) (tree-load f)))
			(unless (and (list? kept) (= (length kept) +roster_size) (list? (elem-get kept +roster_drivers)))
				(setq kept (list 0 0 1 (list) (list))))
			(defq out (list kept (map (const driver-hash) (elem-get kept +roster_drivers))))
			(. driver_files :insert path (cat (list stamp) out))
			out)))

(defun drivers-hashes ()
	; (drivers-hashes) -> (hash ...)
	;those of the drivers of the roster
	(second (drivers-of +drivers_file)))

(defun roster-file ()
	; (roster-file) -> (step round next entries extra)
	;the roster as it is on disk, or none
	(first (drivers-of +drivers_file)))

(defun roster-save (kept)
	; (roster-save kept)
	;the roster written
	(tree-save (file-stream +drivers_file +file_open_write) kept))

(defun roster-colours (entries)
	; (roster-colours entries) -> :t | :nil
	;each driver of the roster given the colour it races in, (livery-grid),
	;as its own, so a driver is the one colour on the roster, in the race
	;and on the bench; :t if one was changed, for the roster to be written
	(defq colours (livery-grid (map! (# (elem-get %0 +entry_argb)) (list entries) 0 (min +roster_racing (length entries))))
		changed :nil)
	(each (lambda (colour entry)
			(unless (eql (elem-get entry +entry_argb) colour)
				(elem-set entry +entry_argb colour)
				(setq changed :t)))
		colours entries)
	changed)

(defun ignored-add (hash)
	; (ignored-add hash)
	;a driver deleted, its hash kept, never offered again
	(unless (find hash ignored)
		(push ignored hash)
		(setq record_due :t)))

(defun bench-save (entries)
	; (bench-save entries)
	;the bench as it now is, the drivers moved off the roster, on offer
	;till deleted, and their hashes
	(setq bench entries bench_hashes (map (const driver-hash) entries) record_due :t))

(defun roster-row (entry hash)
	; (roster-row entry hash) -> (id hp learnt gain argb from hash)
	;a driver as it is listed, its network not, its hash
	;from, who it was added from, only of one added
	(enum-bind +entry entry id hp learnt gain argb)
	(defq from (if (> (length entry) +entry_more) (elem-get entry +entry_more)))
	(list id hp learnt gain argb from hash))

(defun roster-rows (path)
	; (roster-rows path) -> (row ...)
	;a drivers' file's drivers as they are listed
	(bind '(kept hashes) (drivers-of path))
	(map (const roster-row) (elem-get kept +roster_drivers) hashes))

(defun trained-entries ()
	; (trained-entries) -> (entry ...)
	;what this system's training last published, trained.tre, if it has
	(elem-get (first (drivers-of +trained_file)) +roster_drivers))

(defun entry-of (entries id)
	; (entry-of entries id) -> :nil | entry
	;the driver of an id
	(some (# (if (eql (elem-get %0 +entry_id) id) %0)) entries))

(defun offers-all ()
	; (offers-all) -> ((who mbox row) ...)
	;every driver offered, a row each, (who mbox row source): this system's
	;training's first, of the file, then every other's roster and its
	;training's, of the mesh; each driver once, by its hash, the first
	;offer of it, and none the roster has already, so one taken out of it
	;is offered again
	(defq seen (cat (drivers-hashes) ignored))
	(filter (lambda (offer)
			(defq hash (elem-get (elem-get offer +on_offer_row) +listed_hash))
			(unless (find hash seen) (push seen hash)))
		(reduce (lambda (out (who mbox drivers & trained))
				(each (lambda (row) (push out (list who mbox row :roster))) drivers)
				(each (lambda (row) (push out (list (cat who " training") mbox row :trained))) trained)
				out)
			offers (cat (map (lambda (entry hash) (list +bench_who :local (roster-row entry hash) :bench)) bench bench_hashes)
			(map (lambda (row) (list +trained_who :local row :trained)) (roster-rows +trained_file))))))

(defun roster-add (entry who)
	; (roster-add entry who)
	;a driver of another's added to the roster, at its end, a fresh id of
	;this roster's so none is taken twice, and who it was added from; one
	;it has already, by its hash, not added again; one among the eight that
	;race its own colour unless one of them has it, then the first free,
	;one past them its own till it is moved up among them, (roster-colours)
	(bind '(kept hashes) (drivers-of +drivers_file))
	(bind '(step round next entries extra) kept)
	(cond
		((find (driver-hash entry) hashes)
			(setq roster_words (cat "  the roster has it already")))
		(:t (defq new (cat (list next) (slice entry +entry_hp (min +entry_more (length entry))) (list who)))
			(if (< (length entries) +roster_racing)
				(elem-set new +entry_argb (livery-take (map (# (elem-get %0 +entry_argb)) entries) (elem-get new +entry_argb))))
			(push entries new)
			(roster-save (list step round (inc next) entries extra))
			;the pick held where it is, the next come up into its row, so one
			;click after another adds the next, (pick-held)
			(setq roster_words (cat "  added from " who)))))

(defun drivers-row (row cells pick n words colour)
	; (drivers-row row cells pick n words colour)
	;a row of a table given its words and its chip's colour, the one
	;picked lit
	(def row :paper (if (eql n pick) +focus_paper +row_paper))
	(each (# (if (def? :text %0) (def %0 :paper (get :paper row)))) cells)
	(row-set row words)
	(chip-set row colour)
	(. row :dirty_all))

(defun driver-words (n row who)
	; (driver-words n row who) -> words
	;a driver's row, its place, id, shape, steps, gain and who it is from
	(enum-bind +listed row id hp learnt gain from)
	(bind '(depth width act &ignore) hp)
	(list (if n (str (inc n)) "") "" (str "#" id) (shape-words depth width) (rest (str act))
		(str learnt) (secs-words (ifn gain 0)) (ifn who (ifn from "yours"))))

(defun pick-held (pick n)
	; (pick-held pick n) -> :nil | n
	;a row picked of a table of n kept where it is, the last if the table is
	;shorter now, none if it is empty
	(and pick (> n 0) (min pick (dec n))))

(defun drivers-show ()
	;the roster and those offered, each a row, the first eight of the
	;roster bright, the rest dim, each its chip its own colour; the roster's
	;colours those they race in first, (roster-colours); each pick held in
	;its table, (pick-held)
	(defq kept (roster-file))
	(if (roster-colours (elem-get kept +roster_drivers)) (roster-save kept))
	(defq rows (roster-rows +drivers_file) entries rows all (offers-all))
	(setq roster_pick (pick-held roster_pick (length entries)) offer_pick (pick-held offer_pick (length all)))
	(each (lambda (row)
			(defq n (!) cells (row-cells row))
			(cond
				((< n (length entries))
					(def row :ink (if (< n +roster_racing) +row_in +row_dropped))
					(drivers-row row cells roster_pick n (driver-words n (elem-get rows n) :nil) (elem-get (elem-get rows n) +listed_argb)))
				((drivers-row row cells :nil n (map (const (lambda (&ignore) "")) +roster_cols) :nil))))
		*roster_rows*)
	(each (lambda (row)
			(defq n (!) cells (row-cells row))
			(cond
				((< n (length all))
					(defq offer (elem-get all n) driver (elem-get offer +on_offer_row))
					(def row :ink +row_in)
					(drivers-row row cells offer_pick n (driver-words :nil driver (elem-get offer +on_offer_who)) (elem-get driver +listed_argb)))
				((drivers-row row cells :nil n (map (const (lambda (&ignore) "")) +roster_cols) :nil))))
		*offer_rows*))

(defun peer-answer (msg)
	; (peer-answer msg)
	;another's asking answered: what this system offers, its roster and its
	;training's latest, each a list, or a driver of either whole, by which
	(when (and (list? (defq asked (catch (watch-heard msg) (list)))) (nempty? asked))
		(defq reply (if (str? (second asked)) (hex-decode (second asked))))
		(when reply
			(case (first asked)
				(:roster (mail-send reply (watch-text (list :roster peer_name (hex-encode (cat "" peer_mbox))
					(roster-rows +drivers_file) (roster-rows +trained_file)))))
				(:driver
					(bind '(& & id source) asked)
					(defq entries (if (eql source :trained) (trained-entries) (elem-get (roster-file) +roster_drivers)))
					(mail-send reply (watch-text (list :driver peer_name
						(entry-of entries id)))))))))

(defun offers-poll ()
	; (offers-poll)
	;every other Telemetry asked for its roster, by a fresh mailbox; one
	;gone, or not answering in two rounds, taken off
	(setq offer_t (pii-time) offer_mbox (mail-mbox))
	(elem-set select +select_offer offer_mbox)
	(defq me (cat "" peer_mbox) peers (list))
	(each (lambda (entry)
			(bind '(& id &ignore) (split entry ","))
			(unless (eql (defq mbox (hex-decode id)) me)
				(push peers mbox)
				(mail-send mbox (watch-text (list :roster (hex-encode (cat "" offer_mbox)))))))
		(mail-enquire (cat +peer_service ",")))
	(setq offers (filter (lambda (offer)
			(enum-bind +offered offer mbox heard)
			(and (find mbox peers) (< (- offer_t heard) (* 2 +offer_rate))))
		offers))
	(and fetch (> (- offer_t (elem-get fetch +fetching_when)) +offer_wait) (setq fetch :nil roster_words "  no answer, the driver not added"))
	(drivers-show))

(defun offer-heard (msg)
	; (offer-heard msg)
	;another's roster come, in place of what it said before, with its
	;mailbox, that a driver of it is asked for by; or the driver asked
	;for, added
	(and (list? (defq said (catch (watch-heard msg) (list)))) (nempty? said)
		(case (first said)
			(:roster
				(bind '(& who mbox drivers trained) said)
				(setq offers (filter (# (nql (elem-get %0 +offered_who) who)) offers))
				(push offers (list who (hex-decode mbox) drivers (pii-time) trained))
				(drivers-show))
			;the one asked for, the reply to the mailbox of that asking alone
			(:driver
				(bind '(& & entry) said)
				(and fetch entry (roster-add entry (elem-get fetch +fetching_who)))
				(setq fetch :nil)
				(drivers-show)))))

(defun offer-ask (who mbox id source)
	; (offer-ask who mbox id source)
	;a driver of another's asked for whole, of its roster or its training's,
	;by a mailbox of its own, added as it comes, (offer-heard)
	(defq reply (mail-mbox))
	(setq fetch (list reply who id (pii-time)) roster_words (cat "  asking " who " for #" (str id)))
	(elem-set select +select_fetch reply)
	(mail-send mbox (watch-text (list :driver (hex-encode (cat "" reply)) id source)))
	(drivers-show))

(defun offer-add ()
	; (offer-add)
	;the driver picked of those offered asked for whole, by a mailbox of its
	;own, added as it comes, (offer-heard)
	(when (and offer_pick (< offer_pick (length (defq all (offers-all)))))
		(bind '(who mbox (id &ignore) source) (elem-get all offer_pick))
		(cond
			;the bench's or the training's, of the files here, at once; one
			;of the bench, added, off the bench
			((eql mbox :local)
				(defq entries (if (eql source :bench) bench (trained-entries))
					entry (entry-of entries id))
				(when entry
					;one of the bench, from where it first came, yours if it was
					(roster-add entry (if (eql source :bench) (if (> (length entry) +entry_more) (elem-get entry +entry_more) "yours") who))
					(and (eql source :bench) (find (driver-hash entry) (drivers-hashes))
						(bench-save (filter (# (nql %0 entry)) entries))))
				(drivers-show))
			(:t (offer-ask who mbox id source)))))

(defun roster-change (fnc)
	; (roster-change fnc)
	;the roster's drivers changed by a function of them and the one picked,
	;which says the one picked after, and written
	(bind '(step round next entries extra) (roster-file))
	(when (and roster_pick (< roster_pick (length entries)))
		(setq roster_pick (fnc entries roster_pick))
		(roster-save (list step round next entries extra)))
	(drivers-show))

(defun roster-up ()
	; (roster-up)
	(roster-change (lambda (entries k)
		(cond
			((> k 0)
				(defq e (elem-get entries k))
				(elem-set entries k (elem-get entries (dec k)))
				(elem-set entries (dec k) e)
				(dec k))
			(k)))))

(defun roster-down ()
	; (roster-down)
	(roster-change (lambda (entries k)
		(cond
			((< k (dec (length entries)))
				(defq e (elem-get entries k))
				(elem-set entries k (elem-get entries (inc k)))
				(elem-set entries (inc k) e)
				(inc k))
			(k)))))

(defun roster-remove ()
	; (roster-remove)
	;the driver picked moved off the roster to the bench, on offer, not lost;
	;never the last, a game is a driver at least, Drive's own car's
	(bind '(step round next entries extra) (roster-file))
	(cond
		((<= (length entries) 1)
			(setq roster_words "  the roster keeps one driver at least, Drive's own car's"))
		((and roster_pick (< roster_pick (length entries)))
			(defq entry (elem-get entries roster_pick))
			(unless (find (driver-hash entry) bench_hashes)
				(bench-save (cat bench (list entry))))
			(roster-save (list step round next (erase entries roster_pick (inc roster_pick)) extra))
			;the pick held where it is, so one click after another moves the
			;next, (pick-held)
			(setq roster_words (cat "  #" (str (elem-get entry +entry_id)) " moved to the bench"))))
	(drivers-show))

(defun offer-delete ()
	; (offer-delete)
	;the driver picked of those offered deleted: its hash kept, so it is
	;never offered again, whoever offers it, and one of the bench let go of
	(when (and offer_pick (< offer_pick (length (defq all (offers-all)))))
		(bind '(who mbox row source) (elem-get all offer_pick))
		(enum-bind +listed row id hash)
		(ignored-add hash)
		(if (eql source :bench)
			(bench-save (filter (# (/= (elem-get %0 +entry_id) id)) bench)))
		(setq roster_words (cat "  #" (str id) " deleted, never offered again")))
	(drivers-show))
