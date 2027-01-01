# Fleet

`Fleet`, in the demos, is a battle round a ring station in high orbit, drawn
by the GPU through shaders written in ChrysaLisp's own shader language. You
fly a fighter, seen from its cockpit, with a squadron of your own, against an
enemy whose ships are docked at the station and stand off from it.

It is a framework for large things made of many parts that come apart: the
station and every ship are made of the same few parts, down to the consoles in
their compartments, and what is hit opens there and shows what is inside.

## Flying it

* The pointer is the stick: the fighter turns to where it points, the faster
  the further from the middle.

* `W` flies on and `S` back, `A` and `D` to the left and the right. Let go and
  it eases to a stop. The left and right arrows roll it.

* `Esc`, or the toolbar's first button, holds it all still and lets it go on. A
  second on it stops drawing, till what is seen is changed.

* The left button or `Space` fires the guns, the right button or `M` a
  missile. The sight goes to what is under it, and the shots meet there. A
  bar at each side of the view is what is left of the guns' and the
  missiles' charge. The one between them is the black hole bomb's, filled by
  the energy cells you gather, twenty of them; you start with it full.

* `B`, once that is full, charges the bomb, seven seconds, and it goes for the
  first ship there is along the line of the sight then, or the station, a big
  section of it, however that moves, so stay on it. What is behind that, however
  big, it does not go for. It never goes for what is
  loose, nor for what is left of a section mostly gone, but it does for a
  whole one adrift. It is a small black hole, one out at once, for about
  a minute, or till you charge the next: that has it close and go off where it
  is. It stays with that section, to and fro through it, each time by
  another place, biting all the while, however much is loose round it. A bite
  that brings next to nothing has the next reach further. Once half the
  section is eaten, or it has had next to nothing for several bites, it goes
  for another within 250 m, of the same ship or of what has come off it, and
  what is left of the one it leaves falls in to it, as does the last one's as it
  ends and goes off. It never leaves for another ship: with none left there it
  closes. It grows and cools as it eats. What comes is the bigger
  the further off it is: leaves only at its edge, then bays of wall and floor,
  slabs of a storey, and past those a whole deck, each torn finer as it is drawn in. A part of a
  ship come away is drawn in too, as one, from as far off, the bigger the slower, 15 to 60 m
  a second, `(. adrift :drawn)`, unless its shield is up. All it can not
  eat is an energy cell and a fighter's pod, which stay about it and fly as it
  ends, for you to gather, and all it can not go through the station's spindle
  and its hub. The stalk is exotic matter: it goes through that as if it is
  not there, and neither is changed.

* **Shields**: each ship has one, the carrier two, hull and engines, and the
  capital ship four along it, each section of the ring with its spoke, each
  solar wing, and the station's core. While it is up nothing hurts what it is round: a shot
  there rings it, magenta, with a spark or two and nothing knocked off, and the bomb goes to nothing on it in one wide
  ripple. What holds it up is its generator, a dome that glows magenta in a
  dark collar, on a ship, on each spoke and on the mast of each solar wing;
  not all one way up: every other spoke's is on its far side, one wing's on
  its back, and the big ships' on their backs and bellies by turns, so look
  under them. Two missiles or a dozen
  bolts bring it down, if you do not let it mend, and then it is all yours.
  But it falls only while there is room in the scene for all it is round to
  come apart, with all else that has no shield, hit yet or not: with two or
  three open the next holds, whatever you fire, till enough of them is gone.
  The bars under the bomb's say how much: one for each of the three generators
  nearest you that are up, the nearest at the top, magenta, going down as
  what is broken goes, and all lit, pale, once that one can be shot down. Its
  dome says so too: dull magenta till then, and then pale and beating.
  Where one shield of a ship is down and the next is up, nothing past the
  join breaks, by a shot or by the bomb, and what a shot touches says whose
  it is: on an open part it does its harm, however near the next shield is,
  and the bomb aimed there never picks a part that is shielded,
  and is thrown back off one it meets on its way, which feeds on what is open and goes
  on into the next only once that is too. A fighter has none, nor has the stalk.

* The bomb makes no sound till it breaks something, and then it crunches,
  louder the more it breaks.

* The bomb is something to aim with too. A shot that passes it is turned in to
  it, yours, your squadron's and theirs, and so is one that would have missed:
  have a part of a ship between you and it and all you fire is dragged there,
  and what you break off falls in and feeds it.

* All that is seen by it is bent round it, as by a lens: the ship it is in, the
  station, what is adrift, the planet and the stars. What is 300 m or more
  nearer you is not, and hides it.

* The modes: auto, the autopilot flies round the station; semi-auto, you fly
  and it keeps you clear of what stands; and manual. The field is
  all within 600 m, `+field_far`, `field.inc`, of what yet stands, the
  station and each ship, and of the way between them: at its edge you are
  brought back in, in every mode, and what drifts over it has gone Dutchman, and is
  dust. It closes in as ships go.

* The name typed is the seed: the planet, its weather, the fleet, its ships'
  names and their compartments are its. `home fleet` is the first battle there
  was; any other name has one of eight contingents, `*contingents*` in
  `ships.inc`, two to five corvettes docked and one to four bigger ships that
  stand off, each where the name puts it, clear of the ring and the others,
  `(fleet-of name)`. With no carrier the enemy's fighters come from over the
  first of those. Its planet is of one of nine kinds, `(planet-of name)` of
  `lib/gpu/planet.inc`, any app's to use: an Earth, a gas giant, a ringed one, a machine, a desert, lava,
  ice, a bare moon or one of rock. A giant is belts and zones torn at their
  edges, wound into its storms, red and pale. A ringed one is pale and calm,
  its storms small, with rings, `lib/gpu/shaders/planet_rings.shader`, their
  shadow on it and its own on them, and is seen from further off; its colours,
  its rings and how it leans are the name's. One of rock is laid out as the
  Moon is, by the map of it, with volcanoes and a canyon a quarter of the way
  round it. A giant's greatest storm, or that canyon, is on the side that is
  seen. `jupiter`, `saturn` and `mars` are what they say. It is all in the
  maps that bakes once a name, `(planet-maps)`, of the four colours of its row,
  its air's two given to the sky. What is over it is `(world-of name)`, in
  `world.inc`. A station may have no beanstalk under it;
  one over a gas giant or over lava never has. Three worlds in ten have no
  station: `*squadrons*`, the first ship of it in the middle and the others
  round that. The slider is the time of day. Where you are is kept, and is
  where you start the next time.

## What is in it

* **The station**, `station.inc`: a ring 1.6 km across on 24 spokes, turning
  for its weight, round a spindle at the top of a stalk that goes down to the
  planet's equator; its docks at the top; and two solar wings turned to the
  sun. It is lightly armed.

* **The ships**, `ships.inc`: five corvettes, 254 m, docked at the station; and
  standing off from it a destroyer, 390 m, a carrier, 600 m, with four hangars
  open to space, and a capital ship, 1.5 km.

* **Its moorings**, `mooring.inc`: a ship that is docked, its shield down,
  casts off as you hit it or the port it is docked at, backs straight out,
  320 m in some 25 seconds, and slows, its engines burning hard, to stand off from the station. Its hull as
  it is met, its batteries, its shade and what the bomb is pulled by go with
  it; what has been shot loose of it is left behind.

* **The elevator**, `lift.inc`, `car.inc`: where there is a beanstalk, cars 80 m
  long, for passengers, with ports, and for cargo, plain, each over one of its
  three tracks. One comes up into the bay at the spindle's foot every 30
  seconds, is unloaded inside, goes over to the next track and down it again 45
  seconds later, so one comes or goes every 15; some 440 m/s where the last
  of it is seen, 8 km down, slower at 1.2 g to still in the station. It goes by the clock alone,
  `(lift-car slot seconds)`, and the lights far down the stalk,
  `stalk.shader`, are cars of the same timetable. A car is a ship of the
  fleet, the last five of them, its mooring a `(Lift)`: it has a shield and
  generator of its own, which fall only while there is room for it to come
  apart, as a ship's do. Hit with that down it is knocked off the stalk, goes on as
  it was going, and turns, and nothing steadies it. No car comes or goes on
  that track till it is destroyed, or 2 km from you, `(lifts-step)`; the other
  two go on. Then there is a new one in its place. With no beanstalk there is
  no elevator and no bay.

* **The core**, `core.inc`: with no beanstalk through it, the middle of the
  station is hull too, and all of it may be broken: its spindle, decks and
  compartments from foot to top, in two halves that meet in the hub, five
  sections each; and the hub, eight wedges round that, which stand still, the
  spokes going round them. Each half and each wedge has a generator of its own.
  Cut through, the end of the spindle drifts off whole. With a beanstalk nothing
  breaks it.

* **The fighters**, `fighters.inc`: your squadron, white, and three of the
  enemy's, black, red and blue, which fly from the carrier's bays. The black
  one's have shields. One lost is made up a while after. Your squadron's bolts
  are yellow and the enemy's green; your own are blue, and a ship's turrets'
  red.

* **The batteries**, `battery.inc`, on the library's, `lib/physics/battery.inc`: large, medium and small turrets, the same
  ones on every ship and on the station. Each tracks you, over what is in its
  way and never through it. The ways each may face are worked out once, by a
  farm of children, `child.lisp`, and kept under `cache/fleet/`.

* **What is drawn**: of a vessel only the sections that reach the view, or the
  map of the shade being drawn. It is how many draws a frame has that costs
  here, on the CPU, not what the GPU is given.

* **The shade**, `lib/gpu/shadows.inc`: a map of what is round the eye, 240 m
  across, and one of its own for the station and for each ship in view, up to
  six, `(ships-shaded)`, each fitted to what is seen of it. The station's and
  the two biggest ships' are drawn every frame, and of the rest one a frame, by
  turns, each going along with its ship meanwhile. A machine that can not keep
  up has fewer sub-frames first, then less of the shade, `(detail-set)`.

* **The shields**, `shield.inc`: a zone each, `(zone-of)`, a generator each,
  where it stands felt for on each design, `(shield-site)`, high up and flat
  and clear of the batteries. A shot of yours goes through `(shot-lands)`, and
  `(wrecks-blast)` and `(ring-blast)` leave alone what a shield is round. Room
  is what `(. budget :room?)` of `lib/wreck/` says, of 16,000 parts, as many as
  are drawn at 60 frames a second, less `(shield-owed)`, what is open to you
  and not hit yet. So a zone is of 3,000 to 9,000 parts: a ship of more is cut
  along its length, `*ship_splits*`, and `(. wreck :shelter)` holds the sections
  still shielded. A part adrift goes out the
  faster, and goes to dust once it is out of the field, so it keeps no room for
  long. The ripples, eight at once, are drawn with the
  bomb's lens, `ripple.shader` in `hole_frame.shader`, so only the GPU has them.

* **Big things meet**, `shove.inc`: ships, what has come away from one, and
  the station's own hull, each one body of a box a section, `(shoves-step)`.
  Two that come together are knocked apart where they meet, by the box of each
  section, or by the few a bow or an engine is of inside it, or what is left of
  one shot at is, the lighter the
  more, and turn if it was off their middles. A ship so knocked drifts till
  its engines have it steady, and stays there, its turrets, its generator and
  its shade with it. Those at their berths, and the docks, do not move. A part
  just cut off is let out of what it was in, for four seconds at most. What
  turns, the ring and its spokes, is not met yet, and nothing is crushed yet.

* **What is let go of**, `(loose-clear)`: a piece adrift goes once it is too
  far off for its size to matter, 400 times its size while you see it, with a
  puff of dust, and 100 times out of your view, with none; you see it still
  for three seconds after you turn away. No more than 400 are adrift: over
  that those out of view go first, then those in it, the furthest first.
  Energy cells go last, only when there is nothing else over the 400, and
  pilots' pods never.

* **One world**, `(loose-new)`: all that is loose, whatever ship, turret or
  fighter it came off, is in one world, so it bounces off the station and off
  every ship, and there is one limit for all of it. A ship not hit is a wall
  there by its hull, one hit by each part of it that stands. What comes off one
  is taken there, `(loose-take)`, as fast as the ship was going. What flies into
  a ship, or a part come away, knocks it, the heavier and the further from its
  middle the more, `(holds-lend)` `(holds-felt)`, and its walls go with it; but
  not one at its berth, one its shield is round, nor any while the bomb is out,
  or what that draws against a hull would take the ship with it. You, and every
  fighter, are knocked by a piece six metres long or more, and it by you,
  `(loose-bump)`; anything less goes by. The fighters steer round those near
  them. The ring and
  its spokes, which turn, have what is loose of them to themselves yet.
  One ten metres long or more that is stopped by a hull is heard, a crunch,
  the harder and the bigger the louder, and throws sparks, `(crashes-heard)`.

* **What it opens with**, `(kept-made)` of `app_impl.lisp`: the tree of each
  design, what stands on what of it, the ring's sections, the bounds and
  planes the station and the ships are met by, the names of a fleet and the
  maps of its planet, each made the once and kept under `cache/fleet/` till a
  file it is made by changes. So it opens in 0.6 seconds, and the first time
  after such a change in 6.

## How a ship is made

A ship is a list of sections down one axis, each a block of bays and decks,
`block.inc`, with what stands on the outside of it. The parts are the yards',
`yard.inc`, each of any size: a hull of a form, the red collars where one
section meets the next, bands, an open frame round a trunk, escape pods,
launchers, launch cells, a mast, a docking collar and an engine on its pylon.
A new class is one file, its forms, its engines, its batteries and its list of
sections written down in metres, and a row in each of the tables of
`ships.inc`. `corvette.inc` is the shortest to read, `capital.inc` the largest.

* A section tapers, and may be moved: of sections alike one is made and the
  rest are it moved, so the capital ship's main hull is the cost of a quarter
  of it.

* Every bay is a compartment of a kind, a bridge, quarters, a galley, stores,
  weapons, an engine room, fitted out from `fittings.inc` by the seed.

* The station's sections, spokes, docks and solar wings are made in the same
  way, `section.inc`, `spoke.inc`, `dock.inc` and `solar.inc`.

## How it comes apart

It is a tree, and it is made only of its leaves: a wall's panel, a deck, a
desk, a pipe. What is whole is drawn as the leaves of it that can be seen,
joined where they may be, a draw for each shape. The tree is `lib/wreck/`,
[its own page](../lisp/wreck.md), and what is a ship's of it is
`hull_wreck.inc`.

* A ship is made live the first time it is hit. A bolt takes the panel or the
  part it meets, a missile opens some metres round it, most of that dust. What
  is loose drifts on, tumbling, and may be shot again, down to dust: a missile
  is how to sweep it away.

* A section stands while it is joined to one that stands. The collars are
  where a ship comes apart, and so do its engines, each a section of its own.
  A joint with less than an eighth of it left snaps, and so does a section less
  than half of which is held by it, as an engine whose pylon is shot through.

* What has come away goes, all of it as one, as an island of Armour's does: the
  sections joined to each other yet, away from what they left and from the
  shot that did it, turning slowly, the bigger the slower, `adrift.inc`. It is a
  vessel of its own from then on, `(. hull :part)`: it can be shot, and cut
  again, and is lit, shaded and pulled by the bomb where it is. The biggest
  part is the ship yet. A docking port goes so too, its pad with its arm shot
  through, or all of it with nothing left to hold it to the core; and so do a
  solar wing's arrays, or the wing with its mast shot through.

* What is thrown off the ring or a spoke, a whole section whose spoke is shot
  through too, goes straight on as fast as the ring took it round, 90 metres a
  second. The ring's wreck is in a world that turns with it, `section.inc`, its
  spokes' in theirs; once a piece is clear of them it is given to the one of all
  that is loose, `(turning-take)`, where it meets the ships, the fighters and
  you: a ship with no shield up hit by a section goes off at some 4 metres a
  second, one with it up stays. A section out of view is there to be found till
  it is 6 km off.

* A turret comes off whole, then as its base, its house and its barrels, and
  one shot takes each of those; a missile takes the whole of it, to dust. It
  stops tracking as it comes loose.

* An engine's energy cells and a fighter's pods can not be broken. Left behind,
  out of view, they are cleared as any wreckage is; in view they stay. They drift,
  and one within 120 m of you is drawn in, slowly at first and faster the nearer
  it is, and taken, so there is no need to fly through it, and semi-auto may
  keep you clear of what is round it: a twentieth of the bomb's charge a cell, and a
  pod two full charges of missiles more, up to ten, the whole of their bar then
  what there is, red and amber the shorter at its end the more, and longer again
  as they are fired back to one. With the bomb full its cells are left, and with no room for
  another its pods.

* A fighter loses the part that is hit. It turns worse with fewer wings, flies
  slower on one engine, smokes, and blows up when it has been hit enough.

* What can not be broken is the middle of the docks, where the stalk goes in,
  the stalk, and the spindle and hub.

## What it costs

The first start makes the ships, the ring and the planet, some 6 seconds, kept
in `cache/fleet/` for the next, under a second: the window opens first, with its
name, up a second at the least, and says what is being made. Which ways each gun may fire, clear of its own ship, is
worked out as the battle starts, and a gun is still till its table comes.

On an M4, in a window 1280 across, the whole of the fleet and 19 fighters are
58 to 60 frames a second, 4 samples a pixel, each frame 9 ms of the CPU's
time and 11 ms of the GPU's. Three missiles gone off at once in the capital
ship, with some 120 pieces moving, are 50. With the bomb in
it, all of the frame bent round that, 48 to 53.

Its parts are tested by `tests/apps/demos/fleet.lisp`: that each ship is whole,
what each hit takes, what holds what, and half a minute of the fighters'
battle.
