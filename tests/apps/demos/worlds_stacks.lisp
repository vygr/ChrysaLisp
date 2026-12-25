(report-header "Worlds: the levels of the big stacks, each with a way through both its worlds, that the bot goes in the wet")

(import "./worlds.inc")

(ws-stack-right 4)
(assert-list-eq "a wind blows somewhere, and a cell has one thing" '() (ws-pads-wrong 4))
(assert-list-eq "the levels of a stack have gates, and each its key" '() (ws-keys-wrong 4))
(ws-plays '(3 4))
