;docs/apps/drive.md: how what the view wants is made by the farm, and what a frame then draws, in order
(defq s (dia-scene) blue 0xffd7e6f7 green 0xffdff0d8 gold 0xffffe8a8 grey 0xfff2f4f6 ink 0xff202428)

;the farm
(dia-say s "The farm, as the eye moves on" 0 18 12 :t ink)
(dia-put s 'want (dia-box '("Each frame, the app" "finds the chunks the view needs" "with (land-cover), and keys each" "by its kind, level and place.") 210 78 gold 11 :first) 0 36)
(dia-put s 'ask (dia-box '("A key not yet known" "is asked for once, (chunk-ask).") 210 48 gold 11 :first) 0 154)
(dia-put s 'farm (dia-box '("The Jobs farm, lib/task/jobs.inc" "takes the circuit first, then the" "tree meshes, the road pieces and" "the land: ahead of the eye before" "behind, nearest first (job-far).") 230 94 green 11 :first) 262 28)
(dia-put s 'kids (dia-box '("The children, child.lisp" "Each builds what it is given" "from the seed alone, so the" "result is the same on any node.") 214 78 blue 11 :first) 548 36)
(dia-put s 'kept (dia-box '("Only the first answer to each" "key is taken (:answered). Meshes" "are kept, and the furthest are let" "go past 160 MB (chunks-trim).") 214 78 green 11 :first) 548 154)
(dia-join s 'want 'ask "")
(dia-join s 'ask 'farm "")
(dia-join s 'farm 'kids "")
(dia-join s 'kids 'kept "the answer")

;the frame
(dia-say s "Each frame, in order" 0 270 12 :t ink)
(dia-put s 'sun (dia-box '("The sun's shadow map" "only when it is due") 150 48 blue 11 :first) 0 297)
(dia-put s 'cars (dia-box '("The cars' shadow map" "every frame") 150 48 blue 11 :first) 176 297)
(dia-put s 'subs (dia-box '("The sub-frames, 4 to 1" "Each is the whole scene, moved" "part of a pixel round a ring that" "is turned half a step every other frame.") 224 78 green 11 :first) 352 282)
(dia-put s 'mean (dia-box '("Their mean" "frames_mean.shader") 150 48 grey 11 :first) 616 297)
(dia-join s 'sun 'cars "")
(dia-join s 'cars 'subs "")
(dia-join s 'subs 'mean "")
(dia-join s 'kept 'subs "")
(dia-say s "New meshes are drawn" 622 254 11)
(dia-say s "from the next frame." 622 268 11)

;the ladder
(dia-say s "The ladder of detail, (Details), keeps the frame rate between 55 and 60 a second." 0 398 12 :t ink)
(dia-say s "Going down the GPU rungs, it gives up the fourth and third sub-frames, then half the road's grain and the grass's" 0 418 11)
(dia-say s "dapple, then the road's sheen, the second sub-frame, the rest of the grain and dapple, and last of all the shade." 0 434 11)
(dia-say s "Going down the CPU rungs, it drops the trees of level 2, then those of level 1, and splits chunks later: at 1.4 and" 0 450 11)
(dia-say s "then 1.15 times their size, where they normally split at 1.7." 0 466 11)

(dia-say s "Nothing is built twice for the view: each key is asked for once, and only the first answer to it is taken." 0 498 12 :nil ink)
(dia-say s "A chunk that has been let go is asked for again if the view needs it again, and comes back the same." 0 516 12 :nil ink)
(diagram "drive_frame" (dia-scene-doc s))
