;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sets a table has ready made: what each side's men are of, their trim
; and their jewels, the board and the table, each a material of the palette,
; lib/gpu/materials.inc, by its name.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

;the sets there are, each its name and what each part of it is of, a side at a time: body, trim and
;jewel; the squares, light and dark, the frame and the line in it; and the table
(enums +set 0
	(enum name)
	(group men (enum white white_trim white_jewel black black_trim black_jewel))
	(group board (enum light dark frame inlay table)))
(defq *table_sets* '(
	("Crystal and onyx" :crystal :gold :diamond :onyx :gold :ruby :white_marble :black_marble :black_marble :gold :walnut)
	("Ivory and ebony" :ivory :silver :pearl :ebony :silver :pearl :maple :walnut :walnut :silver :rosewood)
	("Ruby and sapphire" :ruby :gold :diamond :sapphire :gold :diamond :pearl :black_marble :black_marble :gold :ebony)
	("Gold and gunmetal" :gold :gold :ruby :gunmetal :gunmetal :sapphire :granite :slate :slate :steel :walnut)
	("Jade and lapis" :jade :bronze :topaz :lapis :bronze :topaz :white_marble :rosewood :rosewood :bronze :oak)
	("Boxwood and rosewood" :boxwood :boxwood :boxwood :rosewood :rosewood :rosewood :maple :rosewood :walnut :maple :oak)))

(defun table-materials (num lamp_on &optional men sets)
	; (table-materials num :t|:nil [(name ...) (set ...)]) -> (name ...)
	;what each +part is of, in a set, and the lamp, lit or not, the clock and the marks, the same in all. A
	;game's men may be of others, the six of them, than those of Chess, or all its sets its own
	(defq stuffs (elem-get (ifn sets *table_sets*) num))
	(cat (ifn men (slice stuffs +set_men_first (inc +set_men_last))) (slice stuffs +set_board_first (inc +set_board_last)) (list :brass :green_enamel (if lamp_on :lamp :pearl)) '(:ivory :ebony :red_enamel :green_enamel :red_enamel :blue_enamel)))
