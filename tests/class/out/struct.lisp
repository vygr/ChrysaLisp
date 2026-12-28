(report-header "The layout of an out stream, and of the messages it sends")
(import "class/out/struct.inc")

(defq oz_mbox (mail-mbox) oz_out (out-stream oz_mbox))
(assert-eq "a stream's part is a stream's" +stream_size +out_id)
(assert-eq "who it is to" (hex-encode oz_mbox) (hex-encode (getf oz_out +out_id 0)))
(assert-list-eq "a new one" (list 0 0 +stream_mail_state_started)
	(list (getf oz_out +out_ack_seqnum 0) (getf oz_out +out_seqnum 0) (getf oz_out +out_state 0)))
(write-blk oz_out "abc")
(stream-flush oz_out)
(assert-eq "after a message" 1 (getf oz_out +out_seqnum 0))
(defq oz_msg (mail-read oz_mbox))
(assert-eq "a message has the data after what is before it" "abc" (slice oz_msg +stream_msg_data (+ +stream_msg_data 3)))
(assert-eq "its answer is to go to the mailbox the stream has for them" (getf oz_out +out_ack_mbox_id 0)
	(getf (getf oz_msg +stream_msg_ack_id) +net_id_mbox_id))
;a state only ever goes on, which is by their numbers
(assert-true "the states are in the order they come" (< +stream_mail_state_started +stream_mail_state_stopping
	+stream_mail_state_stopped +stream_mail_state_aborted))
