(report-header "Rack: what a machine said, its name on each line; a run of one is in tests/solo/rack")
(import "lib/task/rack.inc")

(assert-eq "each line with the machine it is of" "arm64/Darwin one\narm64/Darwin two\n" (rack-said "arm64/Darwin" "one\ntwo\n"))
(assert-eq "an empty one is left out" "a one\na two\n" (rack-said "a" "\none\n\n\ntwo"))
(assert-list-eq "nothing said is nothing" '("" "") (list (rack-said "a" "") (rack-said "a" "\n\n")))
(assert-eq "its files are three, none another's" 3 (length (unique (sort (list +rack_cmds +rack_out +rack_alive)))))
