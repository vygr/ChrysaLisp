# Armour

`Armour`, in the demos, is a walking machine fighting in a city, drawn by
the GPU through shaders written in ChrysaLisp's own shader language. A
framework for a mech and tank game: a seeded city that can be blown apart,
machines that walk on jointed legs, tanks, and the fight between them, each
a piece to take and build on. Its new library is the bones: a skeleton, the
moves that drive it and the vertex shaders that bend a mesh by it and morph
it, for anything that walks or moves by its joints.

This is its design, agreed step by step with the checklist of a 3D demo:
the large picture, the base and how it is drawn, what is put on it, how it
is loaded, its levels of detail, the vertex and pixel shaders, the switches
and the textures. What is built is marked as it comes.

## What is built

Stages 1 to 4, the city, its destruction, and the machines that fight in it:

* The city of the name typed, its seed, `city.inc`: 10 by 10 blocks of
  128 m, 1.28 km a side, an arena, the roads on the lines between them, an avenue of
  six lanes every fourth line and streets of two or four between, the
  city's edge a road of two. A name is a kind of place, `(city-place)`,
  each its own rings of districts round its own middle, which wanders a
  block or more from the square's, its share of grass, its roads and how
  tall and how much of brick its buildings, `(place-sets)`: a city of
  towers, some 35 of names, first light one; an urban quarter of brick,
  offices and shops round its middle and flats out to the edge, no
  towers, 25; a town, low brick round its middle, flats, then yards and
  greens, 25; a village, a green at its middle, a few low brick houses
  round it and fields beyond, a farm's shed here and there, its roads all
  of two lanes, 15. Each block's district by how far it is from the
  middle, wavering by the seed: the core, offices and shops, flats,
  depots, and the ruins at the edge, always the blocks of the square's
  edge, a square or a park here and there.
  A block holds half of each road round it, so two blocks meet on a road's
  middle line, every edge the same: the carriageway, the kerb, 15 cm, the
  pavement, 4 m, then the block's own ground; its corners a quarter of each
  junction. A tile of 4 by 4 blocks is one mesh, some 4,200 triangles, made
  in 20 ms by a farm of children, the nearest first, `child.lisp`,
  `jobs.inc`, and kept by its seed and number, `lib/files/cache.inc`.

* The ground rises and falls, up to 3 m either way over some hundreds of
  metres, four waves of the seed's, eased level over the last 320 m to the
  city's edge, `(city-height)`. Every face lies on it, cut at most every
  32 m and at the same lines across a column of blocks or a row, the
  road's middle, the kerb, the pavement, the end of a junction's approach,
  so the faces either side of every edge meet corner to corner, no
  cracks; each corner's normal from the slope, so the light follows it.

* The badlands round the city out to 7 km, low hills and craters of the seed's,
  four sides of a grid that bunches to the city, 12,288 triangles, seen and
  never walked on. The city's edge is the middle of the road round it, so its
  outer half, the kerb and the pavement beyond are the rim, `(city-rim)`, 3,256
  triangles of the same mesh, and the badlands begin where that ends, 7.5 m out,
  level with the road.

* The ground, `ground_vertex.shader` and `ground_lit.shader`: the roads'
  asphalt and paint, the lines between the lanes dashed, two yellow down
  the middle of a wide road, the edges, and near each junction its stop
  line and crossing; the kerbs' stone, the pavement's flags, the squares'
  slabs, the yards' concrete, the grass, the dirt and the badlands; each
  slab its own shade of a hash of which it is, every line and joint drawn
  as much as it covers of the pixel and faded to its ground's mean as the
  pixel grows, so none shimmers. Lit by the day going round,
  `lib/gpu/day.inc`, sun or moon, the sky above, and the haze far off, the
  sky of `lib/gpu/shaders/day_sky.shader`, the moon in it opposite the
  sun, a ball with its map turning slowly, as Drive's, of
  `lib/gpu/shaders/moon_reversed_vertex.shader`, the time of day on a
  slider. The
  day goes round ten times slower than `day.inc`'s, the daylight 50
  minutes and all of it 1 hour 50, so the light and the shade move slowly.

* The buildings, `buildings.inc`: each block split into lots by its
  district, the core a podium and a tower of glass or offices, offices
  set back at the top, brick blocks, flats with balconies, depots' sheds in
  their yards, ruins; a park or a square left open. Far off each is a box,
  its windows drawn by the pixel shader, lit at night. In the 3 by 3
  blocks round the walker each is one object of real pieces, made by the
  farm a block ahead of the walker, so each is there before it is needed, and let
  go further off: each storey's wall bay by bay round its openings,
  set back in their reveals, the glass and doors in them, frames and bars
  drawn on the pane; sills and lintels, cornices, floor bands, string
  courses, parapets, plant and lift rooms on the roof, glass towers' fins,
  balconies with their railings round three sides, shop fronts with a sign
  over each bay, now and then an awning, a step at each door, gutters and
  downpipes, sheds' gables and roller doors; a ruin's columns broken off
  at its corners and here and there along its walls, from its top
  storey's floor, rubble about it and on that floor. A roof near is a slab with its underside; each stands
  on the highest of the ground under it with a plinth down to the lowest,
  so no window is in the pavement. Each face is a little way from any
  other, so none fights another for the pixel. The far boxes are let go by
  their vertex shader where the objects are, `building_vertex.shader`.

* The pieces are the library's leaves, `leaves.inc`: each shape made the once
  at a unit size, a piece an instance of it, placed, turned and sized, so the
  pieces near the walker of one shape are one draw. A piece hides the faces of
  its shape a neighbour hides, a bit each in its instance, the vertex shader
  drawing them nowhere, so a shape is one mesh whichever faces each piece
  shows: some 8 draws a block near the walker where with a mesh for each set of
  faces there were 72, and 12 a broken tower's where there were 44. A broken
  building near the walker is drawn of its pieces as they stand, only those
  still there given the GPU, `(wreck-drawn)`; past where its pieces are thin,
  and always in the wide map of the light, it is a box a wall section and a
  box a bay square of floor that stand, `(parts-far)`, those of each 128 m
  square of the city one draw, `(wreck-cell)`, as a building whole far off is
  its boxes; a floor's bay squares, four
  pieces each, of each storey as few boxes as cover the slabs of those that
  stand, `(wreck-floor)`, made again only as one of them goes, so a whole floor
  is one box and a blasted one has its holes where its pieces were. The tallest
  tower broken is some 175,000 triangles so, where it was 680,000, 36,400 of
  its pieces 58 boxes. From 0.6 to 0.95 of the way to where the buildings round
  are drawn in full a mass's pieces thin both ways, under half a metre in their
  middle size, frames, bars, sills and bands, shrink to nothing,
  `(wreck-morph)` and `live.shader`'s `(leaf-morphed)`. A building is one
  object till it is shot, then its sub-objects, the library `lib/wreck/`,
  `docs/lisp/wreck.md`, told of the city by `city_wreck.inc`: its masses, a mass
  hit its storeys, a storey hit its big patches, its sections some 24 m square
  together, those the blast reaches small ones, 8 m, a small patch hit its
  sections, `(wreck-parts)`, and a section broken its pieces, each a body of
  the physics world asleep where it stands, so the world holds only as much as
  the shots have opened. What a blast reaches breaks and is thrown, a whole, a
  storey or a patch reached by how near its box is, so one fallen whole is
  broken where it is hit, a smaller thing by its middle, what is further off is
  shaken, `(. wreck :blast)` saying how many it broke, a missile's going out
  over three frames, `(. wreck :wave)`. What stands as built is
  held by the rigging of its mass, `(wreck-carried?)`, never by what boxes are
  under it: each cell of a mass, a wall section round a storey or a bay square
  of its floor, holds the thing standing in it; a wall stands on the wall under
  it, the first storey's on the ground or the roof of the mass under it,
  `(wreck-foot?)`; a floor on its storey's walls at its edges, and it carries
  nothing. Of the cells of a part joined to any outside it, those still
  carried, from under or beside one no further from what is carried from under
  than 2 cells round the ring, `(wreck-reach)`, or one bay across a floor, must
  be 0.3 of them, a run of a floor's bays unbroken the short way, walls under
  both its ends, carried all along, so a floor spans its building whole but
  overhangs no more than two bays past its edge with a side of it gone, some 11
  m, and a storey on two corners falls and one a shot took a few walls from
  stands; a wall over a hole more than a storey deep hangs only right beside
  one carried from under, so no facade bridges a tall hole. A storey or patch
  whole carried with some of it neither on nor near what carries it is opened
  into its parts, each then asked, so what hangs falls and the rest stands.
  Each mass has its weakest storey, `(wreck-weak)`: the lowest whose ring
  cannot carry what stands over it, of its own storeys and those of a mass on
  it, too little of it standing, 0.3 and 0.005 more for each storey over it, to
  0.6, or what stands bunched to one side, its middle further than half the
  ring's half width from the ring's; it and all over it, and any mass on it,
  falls as one, an island, `(wreck-drop)`, so a tower mined through a band
  comes down whole from there. An island is a mass of its own, its parts no
  bodies of the world as it falls straight down and its leaves meshes the GPU
  keeps, each draw of them only told how far it has fallen, `drop` of
  `leaf_vertex.shader` and `leaf_sun.shader`, so its thousands of parts cost a
  frame next to nothing, `(wreck-drops)`. As its lowest storey comes down to
  where the weak one stood it is crushed, `(wreck-crushed)`: up to 120 of its
  sections, spread through it, rubble falling on, as many as there is room for
  among those moving, the rest one cloud of dust as big as the storey, and
  heard; the island slowed to 0.88 of its speed and what it falls on 0.12 of
  the storey higher, and so on up. One shot as it falls, `(wreck-isles-aim)`,
  has the storey hit burst, 90 of its sections thrown out of it, and is cut in
  two there, `(wreck-split)`: what is over the cut an island of its own,
  `(wreck-cut)`, slowed to 0.7 of its speed, falling on the top of what is
  under it, so shot again and again it comes down in bits. The rubble that lay
  on one rides down on it, a clump, till the storey it lay in is crushed. A
  blast bigger than a shot's, a missile's, cuts it at each storey it reaches,
  `(wreck-isles-blast)`. Rubble is held, `(wreck-on?)`, by what is under its
  box: in a slab a little in from its sides, 0.25 m over its foot to 0.5 m
  under, the ground, a plinth, a tree, a building whole by its top only, never
  against its side, or parts still reaching lower than its foot, not those
  beside it, as built by its top no more than 0.5 m over that foot, rubble by
  its middle lower than the thing's, nor those falling past; held only if its
  middle is over the span of those under it, as its weight is. One on nothing
  falls whole, its lights out, every piece of it, no window lit by night and no
  sign aglow, its glass still showing the sky, as those of a part of a building
  go out as it loses a piece, not before the shot lands; one whose middle is off that
  span is set turning over its edge, the way its middle is off, once. One woken
  so that comes to rest again on nothing, pinched by what is round it, or
  caught by an edge, its middle more than 0.3 m off, not fallen since, is
  broken a rung down, a piece a puff of dust, `(wreck-break)`, so none hangs by
  a corner, holding what lands on it, nor is woken on and on. What stands as
  built is asked a storey at a time as cells it stood on or beside are lost:
  how far each cell of a ring or a floor is from one carried, and how many of a
  ring stand, are worked out the once and kept till a cell they go by is lost,
  `(wreck-stale)`, and only the parts in cells no longer held are asked,
  `(wreck-row-loose)`, some 1 to 3 ms a frame with three towers shot down at
  once where each part asked for itself was 4 to 9. Rubble is asked once, as it
  comes to rest, and what it lies on kept, `(wreck-link)`, each part knowing
  what lies on it: as one wakes or goes, `(wreck-went)`, all whose last hold it
  was fall with it, and all on those, on and on up, in the same step and never
  looked for, `(wreck-islands)`, so a clump falls whole, not crumbling from its
  foot up, four or more near each other as one thing, `(wreck-clump)`, none of
  them a body of the world till it lands, `(wreck-landed)`: come down softly it
  is laid as it was, faster some of it falls on and some is laid, the rest one
  puff of dust; one still held by another is asked again if it is balanced on
  that, and what lies on a whole that is opened which of its parts holds it,
  `(wreck-hand)`. What lies on the roof of a building still whole, or on a
  tree, is kept as lying on that, `(wreck-fixed-key)`, and asked again as it is
  broken or felled. What lies on the ground keeps nothing, so never wakes but
  by a blast, or the walker. A step asks round after round till nothing more
  falls, or 10 ms are gone, or a fifth of a long step, the rest the next,
  `(wreck-stands)`, so the looking costs as much as falls, not as stands. With
  no room among those moving a section or a leaf on nothing is dust where it
  is, `(wreck-fall)`. A thing's box is its box as it was built while it stands
  there, its body's once it has moved, for a body is 3% smaller than its part,
  `(wreck-bbox)`. A panel of a shed's roof, 5 cm thick and laid to its slope, has
  a box as thin as it is and turned as it lies, `(wreck-fit)`, so it comes to
  rest flat, and a bay of the roof comes loose as its sheets and slabs, `(.
  wreck :apart?)`, which have only air between them. Each heard as a grain of
  the collapse, `media/sounds/impacts/collapse.wav`, from a place in it at
  random, from its
  side and the quieter the further off: what a blast broke the longer and
  louder the more, to 2.5 s, from the blast; what crashes, meeting what it
  falls on or into, its velocity jolted more than 3 m/s in a step, `(. wreck
  :crashed)`, heard as the buildings' crashing, sections of the collapse 0.25 s
  long and up to 0.75 to 1.25 s more as 30 crashed since the last or more,
  fewer the shorter, cut to loop, each from a place at random and running round
  from its end to its start, each played through and the next begun as it dies
  away so long as anything crashes on, from where, 2.5 times as loud of 30
  crashes since the last or more, fewer the quieter, so a tower coming down is
  loud and its last few pieces die away with it, `(building-crash)`; what the
  walker breaks is heard so as it falls, the walker itself only a thud. No more
  than 600 things move at once, as more lie on one another in a pile and the
  pairs that meet grow as their square: a whole, a storey or a patch fallen is
  broken into its sections as it first meets anything, or slows once it has
  fallen a while, as many a step as 6 ms will do, never left lying as one slab,
  and if there is no room for all of them is one puff of dust as big as it,
  `(wreck-break)`; a part broken falling or landing is broken into only as many
  as there is room for, the rest one puff of dust as big as it,
  `(wreck-tree-break)`, never made only to go, a puff no more than 24 specks,
  each so big that they cover it, from all over where it was, so what went is
  hidden, a whole's all through its box, `(dust-puffs)`; a speck of leaves
  is a clump of them, not dust, thrown half as hard, up half as hard as
  out, and falling at 3 m/s/s where dust settles at 0.6, `(leaf-throw)`;
  fewer the more times
  over the dust in the air fills the view, but never a whole's, and none of
  what is out of the walker's view, `(dust-seen?)`; over that, a section a
  blast or a landing breaks goes to dust instead, and the most over, 256 a
  frame at most, of those moving go to dust, the lowest and longest moving
  first and those out of view before those in it, `(wreck-thin)`, so a tower
  coming down is mostly dust and no top part is seen to go. As a shot is sent
  and as it lands room is made the same way, for 160 if a missile and 40 if a
  bolt, `(wreck-room)`, so what it breaks is seen thrown however much already
  moves. Two that meet are
  kicked apart at their corners, `(. mover :boxes)`, in VP, the way the least
  they are in each other says, unless that leans more than 45 degrees, they
  close more up and down than across and they are in each other up and down
  less than three times as far, then up or down, no further a step than the
  least they are in each other nor than 0.2 m, `(. physics :boxes)`, so one that lands
  on another is held up by it and one deep in another rises out of it, not pops
  out, never pushed out across and slid down past it, and wall panels do not
  close up together. A section or a piece slowed on the ground but leaning more
  than 3 degrees is turned over toward lying flat on its largest face, unless
  it is near enough a cube, the faster the more it leans, only a quarter of its
  time counting as rest till it does, `(wreck-move)`, so none is left standing
  on an edge or an end; one propped on rubble leaning more than 12 degrees is
  turned so too, in the 0.6 s it is slow before it sleeps and no longer. A
  section or a piece touching anything, not gaining in a step what falling
  gives it, loses 5 a second of its speed along and 2 of its spin, so one
  tumbling along is slowed as one sliding is, `(. wreck :step)`. One slower
  than 0.5 m/s for 0.6 s comes to rest, the time it rocks or teeters slower
  than 2 m/s counting 0.4 as much and never lost, so in 1.5 s at most, then
  looked at itself, as what it came to rest on may be moving yet; at rest it
  sleeps, drawn with the pieces still standing. What moves that far off is let
  go of as well, a storey falling too, once out of the walker's view for 3 s,
  by the ways it has faced, `(wreck-seen-since?)`, so a glance away and back
  finds it falling still, or in view as it lands, never in the air. Rubble far
  off is let go of, what lay on it then standing on nothing, never seen to go:
  a piece, what a blast makes dust of, at rest in the walker's view as far as
  the buildings round are drawn in full, a block and a half, 192 m, where it is
  a few pixels, out of its view, half as wide again, half as far, a section
  twice as far, let go of as it comes to rest, and those the walker leaves or
  turns from a few a frame, a slice of those at rest looked at each, `(. wreck
  :tidy)`; a patch, a storey or a mass fallen is kept, the ruin to come back to
  and to fight among. The ground under the rubble is tiles round each building
  broken, the faces of each block as it is drawn, its roads at the ground and
  inside its kerbs a kerb up, each tilted as the ground is at its corners, so
  what slides over it rests on the road and the pavement as they are drawn,
  made once a block and kept; it ends at the rim's edge: what is thrown out
  into the badlands falls into their hills, toxic sludge, and is gone 60 m
  down. The battle leaves its marks on the ground for good, damage.inc, never a
  body of the world nor a draw of its own: a picture of all the city, 1024
  texels across, a texel 1.25 m, its red how burnt, its green how much grit,
  its blue how deep a crater, drawn into the once and given the GPU again at
  most four times a second as it is marked. A blast within 8 m of the ground
  burns it, strews grit and digs a crater, the nearer the more; a piece blasted
  to dust near it, and every piece of rubble swept, leaves its grit where it
  was, so a street fought over and left is still strewn when the walker comes
  back. The ground's shader, ground_lit.shader, blackens the burnt, scatters
  grains of grit, a 5th of a metre, as much as there is, their mean far off,
  and darkens a crater, its slope turning the ground to the light. Most craters
  hold water in their deepest, flat, its shore ragged, a wet rim round it, less
  on drier ground and none where driest, the water from clear and dark to
  muddy, each changing smoothly across the city: the sky in it, the haze toward
  the horizon, and the sun's glint where the sun is on it, the more as it is
  seen slantwise, the less the muddier. A shot meets the ground as it is drawn,
  where it rises and falls, if that is nearer than any building. It meets a
  building far off as it meets one near, though only those near are objects of
  the world: each thing in what it is part of, `city_solids.inc`, the city of
  its blocks, a block of its buildings, a building of its boxes, so it asks a
  block nothing till it goes through it, out to its 600 m, 0.03 ms a shot. A building opened is met by its walls, slabs
  and panels as they are drawn, `(wreck-stood-aim)`, not the boxes round a
  storey or a bay, and a shed by its walls and the slopes of its roof. A
  building not yet broken breaks as one near does. A shot goes off on what it
  meets, `(bolts-fly)`: if what it was aimed at has gone by the time it is there
  it flies on to what is behind. What it hits it breaks, wherever on it,
  `+blast_on`. The walker cannot pass through what stands: a ball round its body
  ahead
  of it meets a building whole or a part still in its building, `(. wreck
  :crash)`, and it pushes through at 1.5 m/s at most, what it meets broken by a
  blast every 0.3 s, as a shot breaks it; a thud as it first meets a building
  whole, not yet broken, `media/sounds/impacts/thud.wav`; what it breaks heard
  as it falls and crashes, the buildings' crashing, `(building-crash)`: a grain
  of the collapse, `media/sounds/impacts/collapse.wav`, a section of it from a
  place at random, risen, held and dying away, softer or louder, one
  `(sfx-play)` each, `docs/lisp/audio.md`, so no two sound the
  same. Rubble it walks over, and each foot as it comes down crushes what is
  under it a rung down its tree, `(. wreck :crush)`, a piece to dust, so rubble
  trodden on is ground away, a crunch heard from the foot's side,
  `media/sounds/impacts/crunch_1.wav` to 7, one at random, the louder the more
  it crushed. The tree of a building's sub-objects is made by the farm with the
  building, its numbers flat, and kept in the cache, a tower's 8 MB read in 3
  ms. It is asked for as a shot is sent at one, `(shot-out)`, then read, stood
  in the building's place, and opened where the shot will land, each in a frame
  of its own while the shot flies, `(trees-open)`, so no frame has it all to do
  and the shot finds it there. One not yet made goes before all else the
  farm has to make, `(jobs-order)`, the tallest tower's in 0.8 s, its floors'
  37,000 pieces of slab each gathered from its box in one go,
  `(parts-box-leaf)`, and as one object, whole, the floors buried in it, most
  of its pieces, not looked at, `(parts-leaves)`, and its tile of the far
  buildings is made again without it once at a time, `(tile-again)`, what is
  broken meanwhile all in the next, not a job for each. A tower falling costs
  its physics less than a millisecond a frame.

* The glass shows the sky above the horizon and below it the street it looks
  down on, painted as the ground is, `ground_paint.shader`, found by a map of
  the plan, each road's lanes and each block's ground, and the ground's height,
  `mirror.shader`, which a mech's glass and bare metal take too; more of it the
  flatter it is seen.

* The shade of the sun or moon, `shade.shader`: three maps of it as
  passes of the GPU before the frame, `lib/gpu/sun.inc`: the wide one 2 km
  across, of the far boxes alone, the objects' own shapes; the near one 400 m
  across ahead of the walker, some 10 cm a pixel, and the close one 120 m
  across round it, some 3 cm a pixel, so the shade in a window's reveal a
  few cm deep is right; each of the objects and the boxes round them, eased
  to the coarser at its edge, each read as a soft box of three pixels,
  `lib/gpu/shaders/sun_map.shader`, as every map of the sun is; a place nearer the light than a map's near face
  is off it, and read on the coarser.
  Each map is of the faces turned from the light only, so a face lit is
  never in its own shade, and a place is looked for only a quarter of a
  pixel nearer the light, so a shade meets the foot of what throws it.
  The close one is drawn every frame, the near one every other and the wide
  one every fourth, each read by the view it was last drawn by, so what
  stands has its shade exactly where it is, `(sun-passes)`; by the light's
  way held still till it has turned some 0.0005 radians, so no face in view
  shimmers as the light turns, the shade moving on in small steps. A map is given only what is in it,
  `(sun-box?)`: the tiles, the blocks near, and what is broken, each of
  its batches with the box it is all in, `(. wreck :batches)`, a mass's
  standing round it and out as far as its balconies, a buffer of rubble
  grown round each piece come to rest in it; what moves always. The
  ground and the buildings take it.

* The guns, one each side of the cockpit, in turn, at what is under the pointer,
  as Trench's. The left button, or space, held fires bolts on, 7 a second, each
  a glowing blue streak that spins its gun's way, clockwise or the other,
  `(guns-fire)`. The right button, or M, sends one missile a press, lobbed on an
  arc that lands where it was aimed, its motor white hot at its tail and a trail
  behind it, going off sooner if it meets anything; its blast breaks what is
  within 18 m of the building it hits where a bolt's is 7. Each draws on a
  charge of its own, `lib/gpu/charge.inc`, as Trench's do, a shot taking half
  what one does there: 33 bolts from full, in 4.8 s held down, and back in 3
  once they stop, 5 missiles, and back in 11, a quarter of a second apart at
  least; the two are bars along the top of the view. A missile, the walker's or
  a machine's, flies past a fallen piece shorter than 2.5 m, or a single panel or
  slab however long, or a small piece of a machine, in the air or at rest, and
  leaves, as it is aimed and as it goes, but meets a section or more
  and all that stands, `(wreck-aim-parts)`; nothing shot meets the smoke, dust,
  sparks, shards or fire, nor another shot. The walker's shots fly through the
  trees and street lamps, whose heads are as high as its guns, the sight clear
  over them, and fell one only if it is what the sight is on. A bolt cuts, a
  missile pulverises, `(wreck-pulverise)`: what it breaks goes to dust at once,
  one in six of its parts thrown, and of what it knocks loose further off one in
  four is thrown whole, the rest dust, parts that would have broken again as
  they landed never made, nor a section of a whole it opens that it would make
  dust of, `(wreck-section-open)`; the first at the tallest tower makes 721
  things of it where it made 1281; its dust is a cloud for each 6 m of what
  went, `(wreck-puffs-join)`. The tallest tower hit by three had 143, 288 and
  493 things moving after each where it had 605, 791 and 867. How they look and
  fly is the library's, `lib/gpu/bolts.inc`, `(bolts-fly)`. Each is heard where
  it hits, from its side and the quieter the further off, half as loud 120 m
  away for a bolt and 250 for a missile, `(hit-heard)`. The nearest four of
  them, and the nearest four flashes where they go off, light the ground, the
  buildings and the rubble round them by day and night, `(bolts-lights)`,
  `lib/gpu/lights.inc`. What is seen through, dust, fire and trails, is drawn
  after the sky, or the sky would cover it.

* The fires left burning, `lib/gpu/fires.inc`, `(fires-light)`: a missile
  throws sparks, embers glowing behind them, each a fire where it lands, and
  sets some of the rubble it throws alight, which trails embers as it falls and
  catches as it comes to rest; one bolt in six leaves a small one. A fire goes
  where what it burns on goes, and when that is crushed or falls is out, embers
  again, till it lands on the rubble next below or the ground, `(fires-burn)`,
  so no flame is seen in the air. Each burns 25 to 60 s, dying down over the
  last of it, at most 48 of them, the nearest lighting what is round them with
  what the bolts and flashes leave of the eight lights. The walker lights none:
  each foot, and what it crashes through, stamps out those within 6 m. Each
  smokes as it burns, dark puffs going up from it, `(. fires :smoke)`, taken by
  a light wind, the same over all the city, gone in 6 s, so where the fight was
  is seen from blocks away.

* The machines, `units.inc`: three mechs and a tank, our own designs, `mech.inc`
  and `tank.inc`, of plates, a mesh a bone of a skeleton, the library's
  `lib/physics/bones.inc`, so a bone is an instance of its mesh, each mesh one draw
  however many have it, and one blown off is an instance less. All of a design
  but its thighs and shins is the same mesh whatever its seed, so one draw too,
  and each mesh is made the once, `(mech-part)`: kept in the app's memory, for
  every city after, and under `cache/armour/` for every run after,
  `lib/files/cache.inc`. Each shot leaves by a barrel or a tube of its own, all of
  them in turn, at the places the meshes are made with, `(mech-mouths)`. The
  scout is half
  your height, quick, two lasers, in squads of two or three; the walker three
  quarters of it, twin guns and missiles; the brawler as tall as you are and
  slow, a cannon of six barrels for each arm and
  missiles; the tank a wedge on four pods of
  track, its turret turning all round, its tracks lying still on the
  ground as it goes over them, each side by how far that side went,
  `(tank-gone)`, so one that turns on the spot runs one side ahead and one back,
  and the marks on each link going with it. A mech steps by
  `lib/physics/gait.inc`, each foot set down on the ground there and left till it is
  lifted. So neither slides. Mechs are painted red, green, yellow, cyan, blue or
  magenta, a squad all the one, tanks black or white, a metallic paint under a
  clear coat as Drive's cars have, `lib/gpu/shaders/paint.shader`. Three squads,
  two walkers, one brawler and 14 tanks, `+unit_crowd`; one blown up comes again
  20 s later, 125 m off at least and out of your sight.

* Each is a thing of a small physics world of theirs with you in it, on the
  flat, so none goes through another and a squad schools. Scouts and walkers go
  round trees and lamps; a brawler goes through them and fells them. A mech's
  steps are heard, and a tank's tracks, a 30 s recording in a voice of its own,
  as loud as by the square of how far off it is, `(tank-heard)`. It is
  held, `(sfx-hold)`, `docs/lisp/audio.md`, and takes no voice while it is too
  far off to hear.

* Their pilots, `pilot.inc`. A mech sees by its beacon, a beam that turns on it
  and lights what it sweeps over, amber as it looks and the colour of its paint
  once it has you, `lib/gpu/shaders/beacon.shader`: a scout to 160 m, a walker
  to 320, a brawler to 640, with nothing between. The beam turns on once it has
  you, and while it is sure of you, 1.5 s from when it last saw you, it sees you
  wherever the beam points, so the beams of many are never all on you, lighting
  all about. A tank sees what its turret faces. Each hears what goes off near
  enough, a scout tells its squad and a tank the mechs about, and what it last
  knew lasts 30 s. With that it goes there, round what stands, its way found by
  a farm of its own, `ways.inc`, `way_child.lisp`, over a graph of the city's
  ground with the buildings broken by then taken out; seeing you, it goes round
  you at the distance its kind fights at. So there is always a fight, three
  squads, two walkers, a brawler and three tanks are kept on their way to you,
  `(. pilots :hunt)`. Tanks keep to the middle of the roads: round the outer
  ones till one has a clue, then in by the roads, round the blocks about you as
  it fires, and back out once it has lost you.

* Their guns, `guns.inc`. One fires only as it sees you and its guns are on you,
  0.7 s after it first does, so a beam gone its colour is a warning. A scout
  fires single light bolts, two thirds as hard as yours; a walker bursts of 3 as
  hard as yours and a missile half as hard; a brawler bursts of 6 and missiles
  as hard as yours; a tank two at a time. A missile comes for every eight bolts.
  Bolts are red, as thick as the barrel they come from, missiles green, each
  white hot at its leading tip, and a bolt is heard from where it is fired, one
  of the two shots Trench's turrets have had at random, never the walker's own.
  They are there to be seen more than felt: 19 bolts in 20 are aimed not at you
  but at a place on the line straight out from your view, 4 to 14 m ahead and
  most of them near, so they streak across it, and the barrel is turned to that
  place before it fires, `(gun-aim)`, so a bolt goes where the gun points. No
  bolt of theirs, nor a walker's missile, harms the city, only sparks off it,
  and those only where you can see them; a brawler's missile breaks it as yours
  does. A hit on you clangs, jolts the view and takes from your armour, shown on
  the status line, which mends once none has come for 6 s; with it all gone
  nothing happens yet, `walker_mortal`.

* A machine hit by a bolt throws sparks, by a missile shards of its own colour,
  `lib/gpu/sparks.inc`, and darkens and smokes the more it is hurt. A full
  charge of your bolts does what one missile does: 30 bolts or one missile for a
  scout, 90 or three for a walker, 180 or six for a brawler, `*unit_tough*`,
  and a tank by its paint, 90 or three for a white one, 150 or five for a
  black, `*tank_tough*`. Past two thirds gone it is on fire as well, burning
  as it goes, `(unit-burns)`, a fire of its own that no foot nor blast puts out.
  With none left it blows up, that fire left burning on the ground, its bones
  flung tumbling about, on fire and smoking, coming to rest as wreckage that a
  shot breaks to shards.

* Your own lamp, white, turns over the cockpit, lighting what is round you to 60
  m; it and the nearest three of their beacons light the ground, the buildings
  and the machines, at full by night and a tenth of it by day, coming up through
  the dusk, so they never drown the sun and its shadows.

* The trees, `trees.inc`: dotted along the pavements, 1.2 m in from the kerb, a
  quarter of the way along each share of a block's side a lamp stands in the
  middle of, so between the lamps, more kept the leafier the district, none in
  the ruins; and clumps on each block of grass, a park's more and bigger,
  flats' in their yards clear of the buildings. Each is of a kind,
  `+treekind`: a full round one, a big clump with four or five about it and a
  bough up to two of them; a tall narrow one, as a poplar, three clumps one
  over another; a conifer, four skirts of boughs, in parks and yards alone;
  or a small round one. Each is the library's leaves, a trunk of seven sides
  narrowing up it, clumps of a lumpy twenty sided shape cut in four, or a
  conifer's skirts, 28 triangles, each turned its own way. The bark is
  furrowed and the leaves in tufts, lighter and darker, of their tree's own
  green, some bluer, some yellower, a conifer's dark, one in fourteen of the
  rest copper; some of the sun comes through them, so a tree against the
  light is not black. Some 1,100 trees of the first city made in 19 ms, each
  tile's of a shape one draw, seen and in the sun's maps, so they cast their
  shade. A new kind is a function that puts its clumps, in `*tree_makers*`. Each stands fixed in the physics world, its trunk and its crown a box
  each, planted in 36 ms, which a shot meets. A blast within 7 m fells it, as
  does the walker walking into it: its stump left, 60 cm high, the rest one
  body falling over away from the blast or the way the walker goes, which
  breaks as it leans past 60 degrees, or a blast reaches it, into its trunk and
  each clump of its crown, each landing for itself, so none is propped up off
  the ground by a box round it all; a blast within 3.5 m tears it apart at
  once, its leaves blown off in green dust, its pieces thrown as heavy as
  they are, out two fifths as fast as a building's, up and down as fast, up
  no faster than 3 m/s, `(tree-kick)`. A clump meets only the ground, the
  buildings and the trees standing, not another clump nor the trunk, so they
  lie together as the crown fell; one blasted is green dust, never crumbs. A
  missile makes dust of every tree and lamp its blast reaches, standing or
  down, its trunk or post a column of it, its stump left,
  `(wreck-felled-dust)`. The pieces come to rest and are swept as the
  buildings' leaves are. A tree felled 5 ms, most of it the ground's tiles of
  the world made there the first time.

* The street lamps, `lamps.shader`: along each side of each block at the
  kerb, some 30 m apart, 8 m up, found by the shaders from the city's
  map, so each street, near or far, has its pools of warm light by night,
  on the road, the pavement and the fronts; on as the light goes. Each
  lamp stands where its light comes from, `trees.inc`'s `(block-lamps)`:
  a painted post, an arm out over the road and a head of glass aglow by
  night, 1600 in all, planted and felled as the trees are, a shot or the
  walker bringing one down into its post, its arm and its head, gone
  dark. Its light goes with it: the shaders light a place only from the
  lamps still standing, a picture of them all, a texel each, `lamps_map`,
  white while it stands, given the GPU again as one falls. A road at the
  city's edge has lamps on its city side only.

* The depth of a frame reversed, 1 near to 0 far,
  `(defreversed)` and `(view-lens ... :reversed)`, so a sill a few
  centimetres off a wall is told from it hundreds of metres off.

* The walk, from the cockpit 10 m up: the arrow keys, or W A S D, walk the
  legs forward and back and turn them, and the body turns from the hip to face where the
  pointer is over the picture, slowly, faster the further it is off, to
  120 degrees from the legs, which then step round to follow; it looks down
  and up as far. With no turn held, walking or stood still, the legs step
  round to line up with the body, so where you go to, or back away from,
  comes to the middle of the view; left and right turn them by hand. Each step dips and sways the eye, which rides the ground.
  A step's sound, the left foot's `media/sounds/mechs/step_1.wav` and the
  right's `step_2.wav`, the two of the recording, is begun as the next foot
  is 0.44 s off, where its thump is, and the rest of that step is paced to
  it whatever the speed, so the foot comes down, and the eye jolts, on the
  thump; each foot to its side. A step under way is always finished, the
  walker stopping only with a foot set down. Kept inside the city.

* In full auto it is played for you, to be watched, `gunner.inc`: a hand on the
  sight, no quicker than a hand, the body turning to that as it does to the
  pointer, and the same charges. The nearest machine in sight comes first, bolts
  in bursts at any, and missiles at all but a scout, or at that too while the
  bolts come back; with none in sight for 1.5 s it brings down a building ahead,
  40 to 200 m off, with three missiles and bolts. In four minutes of it 10 to 22
  machines went and some 20 buildings were shot at, 9 s at most without a shot.

* Three modes, as the toolbar has them: the autopilot walks from junction to
  junction and fights, each the one worth the most to it, `(way-worth)`, nearest
  the machines, where buildings stand, not where it was lately, and a little
  chance, so the first machine is down in under a minute where it took up to two
  and a half with the way at random; it walks, you aim, its legs keeping to
  their way whatever you do and its body turning any way round over them, as a
  gun on a mount that moves; and manual, you walk and aim, its body turned no
  further than 120 degrees from its legs before they step round after it. The
  sight, Trench's, `(gun-sight)`, is where you aim, at the pointer or the middle
  of the view, `(aim-way)`. With it on a machine a shot is sent ahead, to where
  that will be as the shot gets there, `(lead-at)` of `lib/gpu/bolts.inc`, a
  bolt or a missile and in any of the three modes, so one on a tank that crosses
  your view is hit in full where a missile came down up to 16 m behind it. The
  walk held and let go, the music, the name and where the walker was, its ways
  and the time of day kept in the user's settings; the GPU's ladder of
  sub-frames, as Trench's, and the CPU's of the effects, never the battle,
  `cpu_rungs`: on each rung down fewer specks of dust a puff, fewer shards a
  pane, and the pieces at rest out of view let go of nearer and more at a time,
  those in view never nearer, `(. wreck :effects)`, so a slow machine keeps the
  battle with less to see of it; the rung shown on the status line, the numbers
  to be tuned. A ladder takes some seconds to move and a tower is down by then,
  so as things fall and the GPU takes over 15 ms for a frame it has fewer
  sub-frames at once, as many less as would have kept it to that,
  `(smooth-fit)`, and one more each
  half a second as there is room for it or all is still again, the ladder held
  meanwhile unless the frames are slow even so.

## The large picture

* A city of limits, 1.28 km a side, its edge district thinning to ruins and a
  barrier you can not cross, tank traps, broken wall and wire, low enough
  to see over; badlands beyond to the horizon, seen, never entered. The
  enemy comes in through gaps in it.

* You ride a two legged mech, one of the seeded kinds picked at random, in
  its cockpit; a slow, steady, crunching walk that levels itself, each foot
  set on the ground under it and the body kept level, so it never falls.
  The arrow keys walk, the pointer aims, the body turning slowly to face it.
  Esc, or the toolbar's first button, holds it all still and lets it go on.
  A second on it stops drawing, till its size, the time of day or anything
  else seen is changed, or it is let go.

* Enemy mechs walk the same way, of a seeded variety: their legs'
  proportions, knees forward or back, the body's shape, its armour and arm
  pods, light, medium or heavy. Tanks on tracks, real tanks, of a seeded
  variety: hull, skirts, road wheels, a round or an angular turret, one
  that turns or a gun fixed in the hull, cannon, twin guns, rockets, a
  laser or missiles. Batteries fixed on the ground and the roofs, guns,
  missiles and lasers. The designs are our own.

* As much of the city as can be is destroyed by what is shot or blasted.
  A building is an object of sub-objects, its masses, storeys and
  sections, down to its pieces, columns, slabs, wall panels, windows, by
  storey and bay, each with its hit points; a laser chips and breaks one, a
  blast takes all within its reach; what is left with no way down to the
  ground falls as a body, a column overloaded fails and brings down what it
  holds, and what falls breaks where it lands into rubble that settles and
  stays. Elevated rail lines on pillars, their spans and pillars pieces as
  well, trains on them that brake at a gap or go off the end; cars, lamps,
  trees, shelters and signs; craters in the roads. Each piece of a
  material: concrete, brick, glass, metal, asphalt, wood and earth, each
  throwing its own debris. A tank or mech comes apart at its joints.

* Weapons as Trench's: the left button fires the kinds that fire on,
  beams, bolts, streams of small missiles, one at a time picked in turn,
  drawing on a charge; the right fires one shot a press, heavy missiles,
  shells, rockets, picked in turn, from packs. You start full; packs come
  from wrecks and ammunition dumps, which blow up when hit; the charge from
  stations about the city, which can be destroyed, and slowly from the sun,
  by day only.

* The light: the day going round with the sun's and the moon's shadows;
  street lamps, lit windows and neon by night baked into each block, made
  again when one is shot out; the nearest moving lights, bolts, flashes,
  blasts, fires and trains, lighting what is round them as Trench's do; the
  mech's floodlights casting shadows; less of it further off, to the glow
  alone and the sun's shadow. Glass on a few towers, shop fronts, stations
  and shelters, and pools of water, clean puddles and muddy craters, show
  the sky, the city round them by a map of its heights and colours, and
  every bolt and flash.

## Stages

1. The city's ground, the badlands and the sky by day and night; the walk
   from the cockpit, its three modes.

2. Buildings of pieces, the rail, the street's things, placed by the seed.

3. The bones library: skeletons, moves, the walk that sets its feet, the
   vertex shaders; the mechs and tanks.

4. Weapons, hits and destruction, debris and dust; sound.

5. Light: lamps baked, the moving lights, floodlights; glass and water.

Still to come: your own end, limbs shot off one at a time, the rail and the
street's things.
