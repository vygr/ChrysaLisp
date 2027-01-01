;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The palette of materials, one for all that draws: woods, metals, stones,
; what was alive, gems and glass, each by its name. What a kind of them looks
; like is worked out by ./shaders/material.shader; how an app hands them to
; its shader, and lights them, is its own.
;
;	(material-row :ivory)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./material_kinds.inc")

;what is said of one: its name, its kind, its colour and the other in it, how big its grain is, as a part of
;+material_grain_1, how much it mirrors looked at straight on, how rough it is, how much light goes on in
;it, or how bright it is if it gives light, 0 to 255 each, and how slow light is in it, as a part of +material_slow_1, 0 for what is not clear
(enums +material_row 0
	(enum name kind one two grain mirrors rough within slow))

;module
(env-push)

(defq *materials* (static-qq (
	;woods
	(:maple ,+material_wood 0xe0bd8a 0xb98a55 32 10 70 0 0)
	(:boxwood ,+material_wood 0xdcb26a 0xb5823c 40 10 60 0 0)
	(:oak ,+material_wood 0xb98a55 0x7d5630 24 9 90 0 0)
	(:walnut ,+material_wood 0x6b4428 0x3a2214 30 11 60 0 0)
	(:rosewood ,+material_wood 0x6a2a1c 0x2a0f0c 36 12 45 0 0)
	(:ebony ,+material_wood 0x2a211d 0x120d0b 44 13 40 0 0)
	;metals: polished, and no perfect mirror, which has nothing of a light but where that is seen in it, and is
	;dark beside a wood or a stone by it
	(:gold ,+material_metal 0xffc65a 0xffc65a 32 150 24 0 0)
	(:rose_gold ,+material_metal 0xf0a088 0xf0a088 32 150 24 0 0)
	(:silver ,+material_metal 0xf6f2ea 0xf6f2ea 32 150 20 0 0)
	(:brass ,+material_metal 0xe6bf62 0xe6bf62 32 150 60 0 0)
	(:copper ,+material_metal 0xf09a72 0xf09a72 32 150 40 0 0)
	(:bronze ,+material_metal 0xb8854a 0xb8854a 32 150 70 0 0)
	(:steel ,+material_brushed 0xc4c8cc 0xc4c8cc 32 150 70 0 0)
	(:gunmetal ,+material_brushed 0x555c68 0x555c68 32 150 60 0 0)
	;and titanium, by the colours it goes as it is heated
	(:blue_titanium ,+material_metal 0x2c6cf0 0x2c6cf0 32 150 40 0 0)
	(:violet_titanium ,+material_metal 0xa044c8 0xa044c8 32 150 40 0 0)
	;stones
	(:white_marble ,+material_veined 0xf0ece4 0x8e8c90 32 12 20 60 0)
	(:black_marble ,+material_veined 0x18181c 0xb4aea0 32 14 16 0 0)
	(:yellow_marble ,+material_veined 0xe8b848 0xfff2d4 32 12 20 40 0)
	(:orange_marble ,+material_veined 0xe06c20 0xffe2c4 32 12 20 40 0)
	(:red_marble ,+material_veined 0xa81f28 0xf2dcd6 32 12 20 20 0)
	(:green_marble ,+material_veined 0x14693c 0xcfe8d6 32 12 20 20 0)
	(:blue_marble ,+material_veined 0x1f44a8 0xdce4f6 32 12 20 20 0)
	(:onyx ,+material_banded 0x0c0c10 0x2c2a30 32 16 8 0 0)
	(:jade ,+material_banded 0x5fae7c 0x2f7a52 40 14 26 130 0)
	(:lapis ,+material_grained 0x1f3f9c 0xd0a848 48 13 30 0 0)
	(:malachite ,+material_banded 0x1f9468 0x0a4a38 90 13 24 0 0)
	(:granite ,+material_grained 0x8f8a86 0x3a3838 60 12 40 0 0)
	(:slate ,+material_veined 0x3c444c 0x59626a 50 8 110 0 0)
	;what was alive
	(:ivory ,+material_wood 0xf4e6c8 0xe6d2aa 60 13 34 120 0)
	(:bone ,+material_wood 0xe8dcc0 0xcdbb94 80 10 80 60 0)
	(:horn ,+material_banded 0x4a3220 0xa87e4a 30 13 34 90 0)
	(:pearl ,+material_pearl 0xf2ece4 0xf2ece4 32 24 26 90 0)
	(:amber ,+material_clear 0xf6a426 0xf6a426 32 12 0 0 154)
	;gems, cut
	(:diamond ,+material_cut 0xfafcff 0xfafcff 32 0 0 0 200)
	(:ruby ,+material_cut 0xf0284a 0xf0284a 32 0 0 0 177)
	(:sapphire ,+material_cut 0x2c58f0 0x2c58f0 32 0 0 0 177)
	(:emerald ,+material_cut 0x18b868 0x18b868 32 0 0 0 158)
	(:topaz ,+material_cut 0xffb038 0xffb038 32 0 0 0 162)
	(:amethyst ,+material_cut 0xa850f0 0xa850f0 32 0 0 0 155)
	(:aquamarine ,+material_cut 0x88e4f0 0x88e4f0 32 0 0 0 158)
	(:garnet ,+material_cut 0xc01c38 0xc01c38 32 0 0 0 179)
	(:peridot ,+material_cut 0xa8d838 0xa8d838 32 0 0 0 167)
	;glass
	(:crystal ,+material_clear 0xf4faff 0xf4faff 32 0 0 0 154)
	(:cut_crystal ,+material_cut 0xf4faff 0xf4faff 32 0 0 0 154)
	(:smoked ,+material_clear 0x585058 0x585058 32 0 0 0 152)
	(:green_glass ,+material_clear 0x60e890 0x60e890 32 0 0 0 150)
	(:red_glass ,+material_clear 0xff4038 0xff4038 32 0 0 0 150)
	(:gold_glass ,+material_clear 0xffc840 0xffc840 32 0 0 0 150)
	(:blue_glass ,+material_clear 0x48a0ff 0x48a0ff 32 0 0 0 150)
	;enamels
	(:green_enamel ,+material_plain 0x28b050 0x28b050 32 12 20 0 0)
	(:red_enamel ,+material_plain 0xd02c24 0xd02c24 32 12 20 0 0)
	(:yellow_enamel ,+material_plain 0xe0b030 0xe0b030 32 12 20 0 0)
	(:blue_enamel ,+material_plain 0x2c64e0 0x2c64e0 32 12 20 0 0)
	(:orange_enamel ,+material_plain 0xf07818 0xf07818 32 12 20 0 0)
	(:white_enamel ,+material_plain 0xf2f0ec 0xf2f0ec 32 12 20 0 0)
	(:black_enamel ,+material_plain 0x141416 0x141416 32 12 30 0 0)
	;what burns, and what lights
	(:wax ,+material_plain 0xf0e4cc 0xf0e4cc 32 10 90 200 0)
	(:lamp ,+material_lit 0xfff2e0 0xfff2e0 32 0 0 255 0)
	(:fire ,+material_lit 0xffb050 0xffb050 32 0 0 180 0))))

(defun material-row (name)
	; (material-row name) -> (name kind one two grain mirrors rough within slow)
	(ifn (some (# (if (eql (first %0) name) %0)) *materials*) (throw "No such material !" name)))

(defun material-names ()
	; (material-names) -> (name ...)
	(map (const first) *materials*))

;module
(export-symbols '(*materials* material-row material-names))
(env-pop)
