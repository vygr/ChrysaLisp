# Sounds

The sound effects the apps share, a folder for each kind. Each is a `.wav`,
mono, 16 bits at 22050 a second, brought to a peak 2dB under full unless its
folder's `README.md` says otherwise, and faded in and out so neither end
clicks. An app makes one as loud as it wants it as it loads or plays it.

| Folder | What is in it |
|---|---|
| `impacts/` | things hitting things: rock on rock, a thud, a bounce |
| `explosions/` | a blast, a boom, explosions big, mid and small |
| `engines/` | what drives a thing: thrusters, a propeller, a launch, a race car, fly-bys |
| `mechs/` | walking machines: a step |
| `weapons/` | lasers and beams fired and coming in, a tank's guns, a great one charging |
| `energy/` | force fields, big and small, and what strikes one |
| `alarms/` | warnings |
| `sonar/` | a ping and its echo |
| `rolls/` | a ball rolling on a floor |
| `doors/` | a heavy one slid open, and one broken through |
| `clicks/` | a layer of a plastic puzzle turned |
| `knocks/` | a ball against a wall of wood, tin, brick, enamel or leaves, and one of force |
| `animals/` | a cow |
| `crowds/` | a stadium crowd cheering |

Each folder's `README.md` says where each sound came from, under what
licence, and how it was cut. Most are recordings published on Pixabay under
the Pixabay Content License, which allows their use in a program but not
their sale or sharing as sound files on their own; an app that plays one
credits it in its source.

A new sound goes in the folder of its kind, with its credit and how it was
cut in that folder's `README.md`, so any app may use it. The apps load them
by their path from the root of the tree, `media/sounds/impacts/thud.wav`.
