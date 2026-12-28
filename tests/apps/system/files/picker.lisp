;assures apps/system/files/picker
(report-header "The one file picker an app has open, apps/system/files/picker.inc")

(import "apps/system/files/picker.inc")

;in the place of the picker's task a mailbox, that hears what it is told: the
;task is a window, for a desktop
(defq pk_task (mail-mbox) pk_heard (# (if (mail-poll (list pk_task)) (mail-read pk_task)))
	pk_one (Picker (mail-mbox)) pk_ask (# (def pk_one :task pk_task :what %0)))
(. pk_one :close)
(assert-eq "none open, none to close" :nil (pk_heard))
(pk_ask :save)
(assert-eq "a path taken" "a/b.cwb" (. pk_one :took "a/b.cwb"))
(assert-eq "what it was for is known yet" :save (. pk_one :what))
(assert-eq "its task is told to go" "" (pk_heard))
(. pk_one :close)
(assert-eq "the once" :nil (pk_heard))
(pk_ask :load)
(assert-eq "none taken" :nil (. pk_one :took ""))
(assert-eq "and told to go" "" (pk_heard))
(pk_ask :load)
(. pk_one :close)
(assert-eq "one open as the app ends goes too" "" (pk_heard))
