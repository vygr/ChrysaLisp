(report-header "Jukebox: names, listings and addresses of the modules it finds, and where one that has moved is now")
(import "apps/media/jukebox/library.inc")

;the filter's text
(defun jl-left (pattern)
	; (jl-left pattern) -> (name ...)
	(defq leaves (name-filter pattern))
	(filter (# (name-filter? leaves %0)) '("Space Debris.mod" "enigma.mod" "Elekfunk.mod" "a[b.xm")))
(assert-list-eq "none is all, any case, a regexp, and text that is no regexp is as it is"
	'(("Space Debris.mod" "enigma.mod" "Elekfunk.mod" "a[b.xm") ("Space Debris.mod") ("enigma.mod" "Elekfunk.mod") ("a[b.xm"))
	(map (const jl-left) '("" "DEBRIS" "^e" "a[b")))

;a folder's listing, as a web server gives one
(assert-list-eq "the links of a listing, but to sort it, up, and away" '(("4-Mat/" :t) ("space%20debris.mod" :nil) ("b.xm" :nil))
	(listing-read (cat "<a href=\q?C=N;O=D\q>Name</a> <a href=\q/pub/\q>Parent</a>\n<a href=\q../\q>up</a><a href=\q4-Mat/\q>4-Mat/</a>\n"
		"<a class=\qx\q href=\qspace%20debris.mod\q>space</a> <a href=\qb.xm\q>b</a>\n<a href=\qhttps://a.org/c.mod\q>c</a>\n")))
(assert-list-eq "nothing listed, and a link to nothing, is none" '(() (("a.xm" :nil)))
	(list (listing-read "") (listing-read "<a href=\q\q>none</a> <a href=\qa.xm\q>a</a>\n")))
(assert-list-eq "as they are shown" '("4-Mat" "space debris.mod" "100%.mod") (map (const entry-title) '("4-Mat/" "space%20debris.mod" "100%25.mod")))

;names as two are compared
(test-cases
	(map (const name-stem) '("Space%20Debris.MOD" "wow....xm" "none" "a.b.mod")) '("space debris" "wow" "none" "a.b")
	(map (const name-ending) '("Space.MOD" "a.b.xm" "none")) '("mod" "xm" "")
	(name-plain "Everything's%20Good-2.mod") "everythingsgood2"
	(list (stem-in-order? "abc" "a-b-c" 0) (stem-in-order? "abc" "a-c-b" 0) (stem-in-order? "abc" "abc" 1) (stem-in-order? "" "x" 0)) '(:t :nil :nil :t)
	(list (stem-within? "millpwr" "millenium powerup") (stem-within? "nostal" "sid nostalgica") (stem-within? "ostal" "sid nostalgica") (stem-within? "" "x")) '(:t :t :nil :nil)
	(list (word-after? "polish xmas" "polish xmas v2") (word-after? "polish xmas" "polish xmas") (word-after? "polish xmas" "polish xmas2")) '(:t :nil :nil)
	(list (plain-shortened? "rom1theme" "romtheme") (plain-shortened? "rom1theme" "rom1theme") (plain-shortened? "abcdefgh" "abcde") (plain-shortened? "abcdefgh" "abcdef") (plain-shortened? "xabcdefg" "abcdefg")) '(:t :nil :nil :t :nil)
	(list (only-one '((1) (2) (3)) (# (> (first %0) 2))) (only-one '((1) (2) (3)) (# (> (first %0) 1))) (only-one '() (const list?))) '(3 :nil :nil)
	(map (const path-words) '("Protracker/Jam & Spoon/coop-Jam/funky dog.mod" "none.mod")) '(("protracker" "jam" "spoon" "coop" "jam") ())
	(map (const folder-coop-up) '("Impulsetracker/Siren/coop-Sirrus" "Impulsetracker/Siren" "Siren")) '("Impulsetracker/Siren" :nil :nil))

;addresses, and the paths of them
(assert-list-eq "paths that are not themselves after an address and back" '() (filter (# (nql %0 (modland-path (modland-url %0))))
	'("Protracker/4-Mat/enigma.mod" "OctaMED MMD0/A & B/brainfood-#2 100%.med" "AHX/-/a?b+c.ahx")))
(assert-eq "a # is escaped, or the address would end there" (cat +modland "Fasttracker%202/a%232.xm") (modland-url "Fasttracker 2/a#2.xm"))
(assert-eq "a listing is kept beside what it lists, a file of its own"
	(cat (path-dir (kept-path (cat +modland "AHX/x.ahx"))) "/.listing") (kept-path (cat +modland "AHX/")))

;where one that moved is now
(defq jl_index (allmods-index (allmods-played (join '("100\tProtracker/Purple Motion/ice.mod" "9\tImpulsetracker/Siren/two steps.it"
	"9\tImpulsetracker/Siren/rom-theme.it" "7\tNoisetracker/Spoon/supernova.mod" "8\tNot A Tracker/Siren/gone.it") "\n"))))
(test-cases
	(allmods-resolve jl_index "Protracker/purple motion/ICE.mod") "Protracker/Purple Motion/ice.mod"
	;of another folder, found by its name
	(allmods-resolve jl_index "Impulsetracker/Siren/coop-Sirrus/two steps.it") "Impulsetracker/Siren/two steps.it"
	;renamed in its folder, and renamed and moved up out of a coop- one
	(allmods-resolve jl_index "Noisetracker/Spoon/supernova.ft") "Noisetracker/Spoon/supernova.mod"
	(allmods-resolve jl_index "Impulsetracker/Siren/coop-Sirrus/rom-1-theme.it") "Impulsetracker/Siren/rom-theme.it"
	;of a tracker not played here
	(allmods-resolve jl_index "Not A Tracker/Siren/gone.it") :nil
	(folder-renamed jl_index "Nowhere" "ice.mod") :nil)

;a playlist, those played here, at Modland, a # escaped, it would end the
;address
(assert-list-eq "a playlist's modules, those played here"
	'(("a song.mod" "https://modland.com/pub/modules/Protracker/Someone/a%20song.mod")
		("report #3.mod" "https://modland.com/pub/modules/Protracker/Someone/report%20%233.mod"))
	(playlist-read (apply (const cat) (map (# (cat "http://ftp.example.org/mirrors/ftp.modland.com/pub/modules/" %0 "\r\n"))
		'("Protracker/Someone/a%20song.mod" "Future%20Composer%201.4/Someone/b.fc" "Protracker/Someone/report%20#3.mod")))))
(assert-list-eq "the folder of the artist's own above one with another, and none above that" '("https://modland.com/pub/modules/Impulsetracker/Siren/" :nil)
	(map (const coop-parent) '("https://modland.com/pub/modules/Impulsetracker/Siren/coop-Sirrus/" "https://modland.com/pub/modules/Impulsetracker/Siren/")))

;a module that Modland has renamed, found in its folder's listing
(defun jl-renamed ((name &rest names))
	; (jl-renamed (name name_now ...)) -> name_now | :nil
	(entry-renamed (join (map (# (cat "<a href=\q" %0 "\q>x</a>")) names) "\n") name))
(assert-list-eq "by another ending, dots before it, a DOS name, a word, a mark added, or taken, a word after, and letters taken out"
	'("supernova.mod" "nearly%20there.mod" "millenium%20powerup.xm" "sid%20nostalgica.xm" "bubble%20toast%20%28win%29.mod"
		"everything%27s%20good.xm" "polish%20xmas%20v2.mod" "rom-theme.mod")
	(map (const jl-renamed) '(("supernova.ft" "../" "supernova.mod" "supernova/") ("nearly%20there...mod" "nearly%20there.mod")
		("millpwr.xm" "millenium%20powerup.xm" "mill%20power.mod") ("nostal.xm" "sid%20nostalgica.xm" "not%20stale.mod")
		("bubble%20toast%20win.mod" "bubble%20toast%20%28win%29.mod" "bubble%20toast%20%28title%29.mod")
		("everythings%20good.xm" "everything%27s%20good.xm") ("polish.mod" "polish%20xmas%20v2.mod" "polishing.mod") ("rom-1-theme.mod" "rom-theme.mod"))))
(assert-list-eq "not when two could be it, by any of the ways, nor by letters of its own, a short one of a long name, or a long name of a short"
	'(:nil :nil :nil :nil :nil :nil)
	(map (const jl-renamed) '(("mdpool.xm" "muddy%20pools.xm" "mud%20pool.xm") ("duck%20season.mod" "duck%20season%20v1.mod" "duck%20season%20v2.mod")
		("brainfood-%2323.mod" "brainfood-%232.mod" "brainfood-%233.mod") ("brainfood-%234.mod" "brainfood-%232.mod" "brainfood-%233.mod")
		("pepsi%20party.mod" "pep.mod") ("jazzfunkier.xm" "jazzfunk.xm"))))

;where Modland has a module now, by its list of all it has
(defq jl_index (allmods-index (allmods-played (join (map (# (cat "100\t" %0)) '("Protracker/Spoon/coop-Jam/funky dog.mod"
	"Protracker/Marc/funky dog.mod" "Protracker/Virgill/coop-Poldi/hard sun.mod" "Protracker/Cool Col J/majestic.mod" "Protracker/Projex/majestic.mod")) "\n"))))
(assert-list-eq "moved into a folder with another, of two the one whose folders share its words, not when two could be it, and none of that name"
	'("Protracker/Virgill/coop-Poldi/hard sun.mod" "Protracker/Spoon/coop-Jam/funky dog.mod" :nil :nil)
	(map (# (allmods-find jl_index %0)) '("Protracker/Virgill/hard sun.mod" "Protracker/Jam & Spoon/funky dog.mod" "Protracker/TJM/majestic.mod" "Protracker/Anyone/nothing.mod")))
