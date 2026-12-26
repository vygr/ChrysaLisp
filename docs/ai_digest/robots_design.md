# Robots, Design Notes

A demo to come: robots made from a bin of parts, that learn to use the
bodies they are given, race over courses made from a seed, and fight for a
core in teams the player picks and helps from above. Talked over on
2026-12-26. **Nothing of it is built.** It waits till Worlds is finished.

What is under "Settled" is the author's. What is under "Proposed" was put to
them and not yet marked, and may change. The name is open: Foundry,
Scrapyard, Gauntlet and Garage have been said.

## The Game In A Line

Build, train, look at the ground, pick a team and supplies, help from above.

## Settled

* **Robots, not animals.** Mechanical constructions with joints and sensors,
  from a great bin of parts, with the looks people know from films: disposal
  droids to war bots, and combinations of them.

* **The parts have to look the part.** The boxes are for finding out how a
  robot moves. What it is made of in the end is to be as good as the droids of
  Star Wars, the Cylons, or the ABC Warriors of 2000 AD.

* **Obstacle courses are built automatically**, for robots to train on and
  to race over.

* **Skills:** shields, weapons, speed, self repair.

* **The course is not only ground.** It may be territory to take, or a flag
  to capture.

* **The blind pick.** A level says how many robots are to be entered. The
  player looks at the ground and chooses which of their trained robots to
  field, not knowing what the other player, or the computer, picks. The
  level starts, and the other side's choice is seen in the action.

* **Help from above.** The player drops weapon packs, energy packs, boosters
  and the like from a limited supply. It is help only: a player can not
  attack the other side.

* **The robots do all the fighting or avoiding on their own**, by their
  training.

* **Two trainings.** A background one, perhaps run overnight, tunes the
  networks on automatically built courses of everything mixed. Then the
  player trains their own robots further, in gyms they customise.

* **A board editor.** A generated board is taken and customised. A custom
  board is its seed and the changes made to it. The player's list of custom
  boards for training is kept in their config file.

* **Squares.** The ground is of square cells.

* **The view is isometric with a little perspective.** The wheel goes nearer
  and further, and on a phone a pinch does.

* **Pits and hills.** The ground is not only even.

* **A squad is a crew.** Not so many of one robot, but a kind each, of their own
  plans: the worker, the stilts, the crab, the bruiser, the roller and the
  tracker. They learn together, in mixed squads, each kind a network of its own.
  Made, `apps/demos/robots/crew.inc`. Armour's tanks and its little mech may
  join them; a two legged one needs hips that go sideways first.

* **They sense each other as a flock does**, where their mates are and how they
  go, and learn what to make of it.

* **Emplacements on the courses:** traps, lasers, mines, turrets.

* **Good things on the courses too:** power ups, recharge stations, oil
  stands.

## Proposed

### A Robot

* It is a tree of parts plugged together at sockets, chosen by a seed or by
  hand: what it moves on, its body, its head, its arms, its sensors and its
  trim. A seed and the parts changed are enough to share its body; its
  trained network is a file.

* Weight, power and the strength of the motors are real. Everything runs off
  one battery, and nothing is free: a bubble shield drains, a plate is
  heavy, a weapon kicks.

* A sensor is what the network can know. With no camera it is blind.

* Damage is to parts and not to a health bar: a knee goes stiff, a camera
  goes dark, an arm comes off, and it goes on without it.

* The looks are the types everybody knows in designs of our own. The tree is
  public, so no robot of a film or a comic is copied. What is taken from them
  is why they look right.

* **Three families to begin with,** that any part belongs to, and that mix:

  * Working droids: worn paint over metal, panels, a dome or a drum, one big
    eye, dents, and a job that can be read off the shape. The first of them is
    made, `apps/demos/robots/looks.inc`, and is how good a part is to look.

  * Chrome soldiers: smooth plate in long curves, a visor with a light that
    sweeps, nothing showing between the plates but black.

  * War machines: huge shoulders, a small head, rivets, pistons and cables in
    the open, one arm a tool or a gun, scars, a number, and no two alike.

* **A part is two things:** a simple shape it meets the world by, a box, and a
  mesh it is seen as. So looks cost the training nothing, and a part can be
  made finer with no robot having to learn again.

* **Each is a character,** as Ro-Jaws of 2000 AD is, a sewer droid and no war
  machine, and the one that is remembered. A humble worker with a big jaw is
  worth as much in the bin as a war bot. How one carries itself, the tilt of its
  head, what it bleeps as it falls, comes of its seed as its parts do.

* **It is the joints that sell it.** A bearing at each, a piston that slides as
  a knee bends, a cable that follows: all of them drawn from the angle the joint
  is at already.

| Bin | Parts |
|---|---|
| Moving | legs, wheels, tracks, a ball, hover pads, rotors |
| Bodies | drum, box, egg, insect shell, armoured hull, bare frame |
| Heads | dome, camera on a stalk, visor, lenses, turret |
| Arms | gripper, claw, welder, saw, drill, crane, blaster |
| Sensors | camera, distance beam, touch, balance, microphone |
| Trim | aerials, pistons, cables, lamps, rust, stripes, numbers |

* **Tracks are Armour's**, its links run round the wheels, in the library for
  both, `lib/mesh/track.inc`. A tracked body is good on slopes, rubble and oil, and poor at gaps
  and steps, so it is another way to run a course and not a better one.

* **A body is right before anything is learnt on it**: its joints, how its
  limbs work out where to be, and what it meets. All three are made. What a part
  meets the world by is a hierarchy: the whole robot, each part, and the shapes a
  part is of, a drum, a jaw, a sole, each with its own grip, rubber that holds
  and bare steel that slides. By that a robot meets the course and its own parts,
  and what is not near costs nothing. One that stands on a slope does not creep.
  Two robots of one world meet; of a squad, each a run of its own, each is given
  the nearest of the others as parts that move.

* **It feels its feet.** Every part is rigid, so how hard each is pressed is a
  number the physics has, `(. jointed :press part)`, and is a sense of the robot's:
  which feet bear it, and which has begun to slip.

### A Course

* It is made of pieces laid end to end: ramps, stairs, rubble, gaps, beams,
  hammers, seesaws, mud, ice, a tunnel, a wall to push down, a crate to
  move. **Each piece has a state of its own from the start**, so that later
  it can be owned, and can change.

* It mixes them, so that no one body is the best everywhere. Some fork, a
  short hard way and a long easy one.

* For teams it is mirrored about its middle, with a base at each end and at
  least two ways through.

### Training

* The base training is for each kind of body, and its results are part of
  the app, so a new player's robot walks at once.

* A course gets harder as the robot manages it, over many seeds, and a race
  is on one it has not met.

* A gym is its ground, who else is in it, and what is praised, by a few
  sliders: speed, staying whole, saving power, keeping by the team, going
  for the core.

* General courses are always mixed in with a gym's, as a network taught one
  thing alone forgets others. A report card of the same trials before and
  after says what was gained and lost, and the old network is kept.

### Three Minds In One Robot

Each a network of its own, trained in this order, those under it held as they
are, so to learn to shoot spoils no one's walk:

* **The legs** go where they are asked, as fast as they are asked, over anything,
  or hold and face a way, with a load on their back and a kick from it. This is
  what the school teaches now.

* **The gunner** turns and tilts the weapon, chooses which and when to fire. It
  senses the nearest targets, their way, how far and how they go, is the shot
  clear, its mates in the way of it, where its weapon points, heat, what is left
  and how long to load, and how its own body moves.

* **The captain** says which place to go for: attack, guard, escort, fetch,
  recharge. It hears what the gunner wants, a clear shot from over there, sets it
  against the course, its mates and its energy, and asks the legs.

They meet by asking and by telling, and none moves another's motors. A network
is given a new sense by `(nn-more-ins)`, taking no notice of it till it learns to,
so nothing that was learnt is lost when a thing is added.

The gunner's lessons, each from where the last left off:

* A range: its body still, targets that stand, then that move, then behind cover.

* The same, its body walking.

* The gym: targets along the courses, shot as they come in range, with mates
  about that are not to be.

* Targets that shoot back.

A hit earns, a shot wasted costs and a mate hit costs more. Weapons are by kind,
missiles for the bruiser, bolts for the one on stilts, and several gunners learn
each weapon and have a shoot-off, the best few of them going to the squads, so two
with the one weapon need not be alike.

### Watched From Telemetry

* Robots draws and plays, Telemetry manages and watches, as it is with Drive.
  Both speak by `lib/task/watch.inc`, so any machine of the mesh can watch, and
  one that joins late is told all that went before.

* A training run is started, stopped and watched there, as Drive's and Worlds'
  are: how far the robots get, how often they fall, what each piece of a course
  is passed by, the rewards, and the network itself. The report card of a gym,
  before and after, is there too.

* A match has a tab of its own, live: the score and the clock, a plan of the
  board with who holds which square, where each robot and the core are, and for
  each robot its battery, its parts whole, worn or lost, its falls, and what it
  has carried, taken and harmed.

* The team is kept there, as Drive's roster is: which robots go, which wait, and
  what each has been trained in.

* A Robots app says what happens and shows none of this over the board, but for
  the score.

### A Match

* The level gives a limit of weight beside the number of robots, and the
  supplies come out of the same limit. The best of three on one ground, one
  robot changed between rounds.

* The flag is a heavy glowing core, that has to be carried by a robot with
  the parts for it, and can be dropped, passed and knocked loose. A base
  whose core is gone loses its power. A middle that is held gives its
  charging pad and its bridge.

* Drops come down slowly and either side can take them, so they are aimed at
  where a robot will be, and can be bait.

* The computer picks by the ground alone. Between two machines, each sends a
  hash of its pick, salted, and the pick itself only when both hashes are
  in, so neither can look.

### Emplacements

* An emplacement is a thing on a square, beside the piece the square is, not a
  piece of its own: any may be on any piece with room for it, and the maker
  puts more and harder ones on the higher grades.

* Each has a tell, something a sensor can know before it does harm, or there
  is nothing to learn: a trap's plate is seen by a camera, a laser goes on and
  off in a beat, a mine is found by a sensor for it, a turret turns before it
  fires.

* Each has an answer in the bin of parts and not only in the driving: a shield
  for the laser, a light robot over the mine, a weapon or a quick run for the
  turret.

* It harms parts, as all damage does.

* Where a square is held by a side its emplacements are too, and a turret
  taken fires on those it was guarding.

* The first is the laser. It needs no bodies thrown about, only a line and a
  beat, so it can be trained against as soon as a robot walks.

### Lights

* The day goes round, so a course is run at night too, and it lights itself:
  lamp posts at the corners and beside the squares, floodlights on the
  gates, a glow on the stripes that mark an edge. Made, `(course-lamps)`.

* A robot has its own lamps, a part of the bin like another: an eye that
  throws a beam sees further at night, and uses the battery to do it.

* A light is a thing of the match. A station and an emplacement each has its
  own colour, seen from across the board; a lamp may be broken, and a square
  gone dark is a harder one for what sees by a camera, not for what feels its
  way or has a lidar.

* A pool of light is worked out in the pixel shader from a short list of the
  lamps nearest a square, `lib/gpu/shaders/lamps.shader`, and casts no
  shade at first: the moon's is the only map.

### Stations And Power Ups

* A station stays, and is used by standing at it: a recharge station fills
  the battery, an oil stand frees joints that have gone stiff, a repair bay
  mends a part. A power up is taken once and is gone: speed, a shield, a
  weapon's charge.

* They make a robot's own state matter. A battery runs down with work, so
  heavy parts and hard running cost; joints wear and stiffen, so they need
  oil. A robot has to know both, as senses, to learn when to turn aside.

* Time at a station is time not racing, and a robot at one stands still, so
  where one is put is a choice for the maker: off the short way, or in sight
  of a turret.

* In a match for territory a station serves the side that holds its square.

* What the player drops from above is the same power ups, so there is one set
  of them to make and to train with.

### Custom Boards

* Beside the seed and the changes is the mark of the board they were made
  on, as `(board-mark)` of Worlds is, so that a board of a maker that has
  changed since is refused and not quietly made wrong.

* A player's own are kept with the whole board as well, so that they
  outlive a change of the maker.

* The editor is made first in Worlds, which has the maker, the solver, the
  mark and the trainer, and which wants a code to share a level by.

## What The Tree Has, And Has Not

* **Joints and motors are begun**, `lib/physics/jointed.inc`: parts held
  together by hinges, each with ends and a motor, that stand on boxes. The
  plain robot walks by it, by a rhythm and not by anything learnt. Its small
  steps are a kernel: 0.17 milliseconds a frame for a robot in the app, and on
  the GPU 16,384 of them in 2.5. So a training is not held up by the bodies, but
  by the nets that drive them. Missing: a robot's parts meeting each other and
  other robots, a joint that breaks, and one that slides or turns every way.

* `lib/nn/rl.inc` learns from what is earned, and trains the bot of Worlds.
  Telemetry shows a training as it goes on.

* `lib/wreck/` takes things to pieces.

* Armour's `mech.inc` makes the parts of three machines in code.

## The Order

1. Joints and motors in `lib/physics/`, shown with a plain robot of boxes.

2. One four-legged robot learns to stand and walk on the flat, and then to
   take one step up.

3. The bin of parts, the sockets and the workshop.

4. Courses, races, gyms.

5. Carrying, and capture the core with teams, the pick and the drops.

6. Ground that is held.

## What Has To Be Known First

* **How many jointed robots the physics runs at once**, as that is how long
  a training takes.

* **How long a plain robot takes to learn to walk, and how long one that
  walks takes to learn one thing more.** The second is a player's gym. If it
  is minutes, the game works as it is written here. If it is hours, the
  bodies are to be simpler or the networks smaller, or the legs move to a
  rhythm that the network only adjusts.

Both are answered by the first two steps of the order, before anything is
drawn well.
