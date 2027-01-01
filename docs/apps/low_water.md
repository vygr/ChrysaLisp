# Low Water

`Low Water`, in the games, is a mission on foot through the machinery of a sea
barrier in a storm, the water rising: four missions, 21 sectors, seven kinds of
machine that have gone wrong, and four weapons to find. It is a port of the
game of that name by Anthony Green, <https://github.com/atgreen/low-water>,
from Common Lisp: this app is
GPL-3.0-or-later, his copyright, `apps/games/low_water/CREDITS.md`.

## How it is played

Each sector has a gate, and a control that opens it. Behind it are machines;
with the last of them gone the hatch lets you on. All the while the water
rises: the pumps, where there are any, hold it for a time, and then have to
recharge. Over your head in it, you drown. A machine is hurt most where it is
weak: a warden from behind, a rig in its cores. Find all
the salvage caches of a mission and win it, and you have its upgrade for the
rest.

| Key | |
|---|---|
| Mouse, or the arrows | look; it goes on turning while the pointer rests by an edge of the picture |
| `W` `A` `S` `D` | move |
| Left button | fire |
| Right button, held | aim down the sights |
| `Shift`, held | sprint |
| `Ctrl` or `C`, held | crouch, for the crawlways and under a beam |
| `Space` | jump |
| `E` | the control at hand |
| `R` | reload, or once lost, back to the last checkpoint |
| `1` `2` `3` `4`, or the wheel | sidearm, carbine, scattergun, harpoon gun, once found |
| `Escape` | pause; the volumes are there and on the campaign's page |

Paused, `Backspace` begins the mission again and `Q` leaves it. The campaign's
page has the difficulty too: how fast the water rises, and how hard you are
hit. The progress, the best times and the settings are kept in
`low_water.tre` of the user's folder.

`CPU` and `GPU` on the toolbar choose who draws it, and the window's max and
min buttons go through its sizes, 640 by 360 to 1920 by 1080. The nodes draw
the same scene without its bloom and its grading, at a few frames a second:
it can be looked at so, not played.

## What is not as it was

*	The pointer can not be held in a window here, so it looks by moving over
	the picture, and by the edges.

*	The sound of a shot, of a machine, is not muffled with the head under
	water, only quieter; the music and the beds are.

*	The full screen, the gamepad and the automatic runs of his are not here.
	The campaign's test is an autopilot of the port's own.

## How it is made

A game is an env, and each step of it a function of it, the time gone by and
what the hands ask, so all of it runs with no window, no picture and no
sound, and its tests do.

| | |
|---|---|
| `space` `state` `sector` `levels` | boxes and rays; a game's state; a sector from its map, and all the maps |
| `solid` `route` | a sector as a world of `lib/physics`, walked, seen and shot through; the way round it, a graph of `lib/nav` |
| `room` `machine` `arms` `water` `hunt` `game` | what is stood on, and how deep; machines and weapons; the flood, the locks and the waves; what the machines do; a step of it all |
| `progress` `session` `controls` | what is kept; the pages and the playing; keys and mouse made what a step is asked |
| `look` `dressing` `bodies` `fx` `scene` | what things are made of; a sector's fixed boxes, one mesh; machines and weapons; what is thrown about; the boxes, balls, water and lamps of a frame |
| `hud` `pages` `picture` | what is written; the pages; the draws and passes of a frame |
| `sound` `score` `tracks` `speaker` | what is heard of what happened; the score; its files; its stream |
| `app_impl` | the window, and what is between the rest |

*	What is solid: a game has a world of `lib/physics`, `docs/lisp/physics.md`,
	made of what the game is as it is first wanted, so a checkpoint holds
	none. The walls are fixed in it, the gate and a lock's doors groups let go
	of as they open, and the runner and the machines are balls, moved together
	by the one step. How high a wall is is its type, and a ball's mask those
	too high for it to step onto, so the step up is the mask's to know. A
	sight, a round and the rig's beam are each a `:cast`.

*	The way round: a node each metre there is room to stand, linked by what
	can be stepped or dropped to, one way off a ledge, and up out of a lock
	for who floats. What a link costs shuts those by a gate or a door that is
	shut. A `Nav` of `lib/nav`, `docs/lisp/nav.md`, follows the route; each
	machine goes its own way along it, weaving, pouncing or plodding.

*	The picture: every box, ball and thing thrown is an instance, the sector's
	own boxes a mesh made as it is come to. The GPU draws the scene, takes the
	bright of it, blurs that at a half and at an eighth of the size, and puts
	them together, graded, under what is written. A machine too slow for it
	has the scene drawn smaller, the words never.

*	The score: a mission's layers go round together, and how many are heard
	follows how hard it is, changed on a bar line. They are MP3s, decoded a
	block at a time by `lib/media/mp3.inc` and mixed with the bed of the
	place into the one stream; a layer not heard is not decoded. The rest is
	recordings the audio service plays, `docs/lisp/audio.md`.

What loads, plays and reads the sounds is given to these files by the app,
so a test gives its own and looks at what was asked of it.
