# Lit

```image
docs/reference/classes/Lit.cwb
```

```code
(Lit render [(name ...)]) -> lit
```

### :draw

```code
(. lit :draw vals reads rays +lit_smooth [pictures]) -> lit

a frame, so many rays to what is smoothed of it, of what a world's shapes and its things are in, reads
```

### :draw_still

```code
(. lit :draw_still vals reads [anew pictures]) -> num

a frame of what does not move. The first after one that did, or if it is another, anew, is smoothed all
over, and each after is that and a ray more to every pixel, the mean of them all, or of the last still_most of
./lit.shader, so what moves slowly, the sun, may go on with no start anew: how many it has now.
It is on the GPU alone
```

### :drawn

```code
(. lit :drawn vals reads rays frame +vox_drawn had [pictures]) -> (draw ...)
```

### :materials

```code
(. lit :materials (name ...)) -> lit

what the app's own stuffs are of from now on, +vox_mat_own_first and on
```

