;docs/gui/comms.md: what a net_id is made of
(defq s (dia-scene))
(dia-put s 'mbox (dia-box '("mailbox_id" "64 bits") 160 48 +dia_blue 12 :first) 0 20)
(dia-put s 'node (dia-box '("node_id" "128 bits") 320 48 +dia_gold 12 :first) 160 20)
(dia-say s "net_id" 0 12 12 :t +dia_ink)
(dia-say s "which mailbox, on that node" 0 88 11)
(dia-say s "which node, anywhere in the network: routed to first" 160 88 11)
(diagram "comms_net_id" (dia-scene-doc s))
