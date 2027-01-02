# The Shader Language

ChrysaLisp has its own shader language. A shader is written as s-expressions,
read by the Lisp reader, type checked in Lisp, and handed to a back end. One
back end gives the text of a GLSL fragment shader for a GPU. One gives VP code,
a native function that shades pixels with no GPU at all, on any CPU ChrysaLisp
runs on, which can be farmed over the nodes of a network. It works in 32 bit
floats, as a GPU does. The same source, the same inputs, the same picture.

```image
docs/diagrams/shader_backends.cwb
```

This is the first step towards GPU support. There is no host GPU interface
yet, and no `@Gpu` service, see "What Is Not Here Yet". What is here is the
part that had no decisions waiting on it, the language, the three back ends,
the way the values of an app's controls reach a shader each frame, and a demo
that runs the lot.

## Why Our Own Language

A GPU is programmed in a shading language, and each graphics interface has its
own, GLSL, HLSL, MSL, WGSL, SPIR-V. A ChrysaLisp app should not have to care
which host it is on, and a system with no GPU should still give the picture.

With a language of our own the source of a shader is data, a list. Lisp code
can read it, check it, build it, and turn it into whatever the host needs. A
new host shading language is a new back end of a few hundred lines, not a
rewrite of every shader.

## The Files

* `lib/gpu/shader.inc`, the reader, the type checker, and the inputs block,
  and what the back ends share: `(sh-fold)`, the walk of an expression, and
  `(sh-text-block)`, the lines of a block for the two of C like text.

* `lib/gpu/glsl.inc`, the GLSL text back end.

* `lib/gpu/msl.inc`, the Metal Shading Language text back end.

* `lib/gpu/spirv.inc`, the SPIR-V binary back end, for Vulkan.

* `lib/gpu/vp.inc`, the VP back end, native code.

* `lib/gpu/render.inc`, a pair of shaders on the GPU of a node.

* `lib/gpu/kernel.inc`, a kernel on the GPU, see Kernels below.

* `src/host/gpu_sdl3.cpp`, the SDL3 GPU driver, which runs and draws them.

* `apps/demos/surface/surface.shader`, the surface raymarch demo, a port of
  https://vygr.github.io/JS-Raymarch.

* `apps/demos/surface/`, an app that runs that shader, on the GPU or with none.

* `apps/demos/raymarch/`, a second shader, `film.shader`, and an app that
  draws a film with it, a farm of one task on the GPU or of a task a node
  with none, each frame saved from the pixels the children draw onto.

* `lib/gpu/tile.inc` and `lib/gpu/tile_child.lisp`, a shader drawn with no
  GPU by the nodes, a tile each, as native code. Both apps use it.

* `lib/gpu/shade.inc` and `lib/gpu/shade_child.lisp`, the same tile shaded
  on the GPU by a task, see A pixel shader as a kernel below.

* `cmd/shader.lisp`, the `shader` command, a shader compiled from the command
  line.

* `apps/science/mandelbrot/kernel.shader`, a kernel, the Mandelbrot app's
  picture, on the GPU or on the farm.

* `tests/lib/gpu/shader.lisp` and `tests/lib/gpu/kernel.lisp`, the tests.

## A Shader

A shader file is a list of declarations. This one fades from black to a colour
across the frame.

```vdu
(definput :vec2 resolution)
(definput :float level 0.5 0.0 1.0)

(defconst tint (vec3 1.0 0.5 0.25))

(defun main :vec4 (:vec2 frag)
	(defq uv (/ frag resolution))
	(vec4 (* tint (:x uv) level) 1.0))
```

Every shader has a `main`. It takes the coordinate of the pixel, with the
centre of the bottom left pixel at 0.5 0.5 and y going up, as `gl_FragCoord`
does, and it returns the colour of the pixel as red, green, blue and alpha.

## Types

`:float`, `:int`, `:bool`, `:vec2`, `:vec3`, `:vec4` and `:mat4`. A vector is
of floats. A `:mat4` is a 4 by 4 matrix, see Vertex Shaders below.

A number with a decimal point is a float, `2.0`. A number without is an int,
`2`. They do not mix, `(+ 1 2.0)` is an error, as it is in GLSL. `(float i)`
and `(int f)` convert, and `(bits-float i)` is the float that has the bits of an int,
as a half of 16 bits is unpacked. `(unpack-unorm i)` is a `:vec4` of its four bytes, the
lowest first, each 0 to 1: one instruction of a GPU, where a shift and a mask of each are
eight, and took a matrix of bytes twice as long.

A float may be written with its `f`, as in Lisp, `0.5f`, `3.1415927f`, `1e-6f`,
and has all the digits of one. `0.5` is a 16.16 fixed to the Lisp reader, which
is good to 4 decimal places, so it is rounded to 4, `0.001` is 0.0010 and not
the 0.00099 the fixed holds. `check` reads a `.shader` for this, its `places`
rule: a number with no `f` and more than 4 places is said, as `0.00001` is 0. A
double, `0.5d`, is refused. A number may be a string too, `"3.1415926535898"`,
for more digits than a float has, which only the CPU keeps. Every back end is
given the same decimal text.

An int is 32 bits, as on a GPU. An int literal from `0x80000000` to
`0xffffffff` is taken as its bits, so `0xff000000` is the same word on every
back end, and one wider than 32 bits is refused. On the CPU and VP back ends
an int is worked on in 64 bits, so they agree with a GPU only while a value
stays in 32.

`:t` and `:nil` are the bool literals.

## Declarations

Each begins with `def`, as `defun` and `defq` do in ChrysaLisp. Where a
declaration has a type it comes first, then the names of that type, as many
as there are: `(definput :vec3 sun daylight)`, a function's `(:vec3 p n
:float k)`.

* `(definput type name ...)`, or `(definput type name default [min max])`. A
  value the app gives for each frame. The type is `:float`, `:int` or a
  vector. A float or int can have a default, and a range, which is there for
  the app to build a control from, one name to a declaration then. In GLSL an
  input is a uniform.

* `(defconst name expr ...)`. Constants, from literals and other constants,
  a name and its value in pairs as `defq` has them, each able to use the
  names before it: `(defconst two 2.0 four (* two two))`.

* `(enums name base ...)` and `(bits name base ...)`. Sets of names, just as
  Lisp has them, `(enum)`, `(erange)`, `(group)` and a set that goes on with
  another included: each name is its number, an int, wherever it is met. The
  rows of a kernel's buffers are named so, never numbered by hand.

* `(defq +name num ...)`, outside any function. Numbers shared with Lisp, in
  pairs, each worked out as Lisp does, of the names before it: a whole one is an
  int, one with a point a float, that Lisp has as a fixed. A set may be of so
  many, `(erange which +near_most)`.

  A file of nothing but those three is imported by the shader and by the Lisp
  that fills its buffers, so the two can not differ:

```vdu
;in rows.inc
(defq +near_most 8)
(enums +row 0
	(erange at 3)
	(erange near +near_most)
	(enum mass kind))

;in the shader, and in the Lisp
(import "./rows.inc")

(elem-get rows (+ i +row_mass))
(for (j 0 +row_size) ...)
```

* `(defglobal name expr ...)`. Values worked out once a frame from the
  inputs, before any pixel is shaded, in pairs as `defconst`. They can not
  be set by a function.

* `(defun name type (type param ... type param ...) body ...)`. A function,
  its params each type then the params of that type. It must be
  declared before it is called, so there is no recursion. Its value is its
  last form, as in Lisp, see below. Every path through it must end at a
  value.

* `(defattr type name ...)`, `(definstance type name ...)` and
  `(defvarying type name ...)`, of a vertex shader and of the pixel shader
  that goes with it, the type first and then each name of that type, see
  Vertex Shaders below.

* `(deftexture name [:mip])`. A picture a pixel shader reads from, read
  filtered with `:mip`, see Textures below. A vertex shader has none.

* `(defbuffer name :float|:int :read)`. An array a pixel shader reads, see
  Buffers Of A Pixel Shader below. One it writes makes the file a kernel, see
  Kernels.

* `(defseen)`. A pixel shader seen through, a speck of a trail, a grain
  of dust: on the GPU what it draws is hidden by what is nearer and drawn
  before it, but its depth is not kept, so it hides nothing drawn after
  it, and specks seen through blend whichever order they are drawn in,
  back to front or front to back, `(shader-seen)`. Without it a speck
  drawn first and nearer cuts off the parts of those behind it drawn
  after, each a disc of its own. A vertex shader is never seen through.

* `(defexact)`. A pixel shader whose colour is a number, how far off a place
  is, say, and not a look: it is drawn a sample a pixel and put where it goes,
  `(shader-exact)`. Any other is drawn four samples a pixel and shown as
  their mean, and the mean of two packed numbers is neither of them. A map
  of the shade drawn so had faces in the light dark in some 1,000 pixels of
  100,000, and has 300 with it. All the pairs of a pass are exact
  or none is.

* `(defreversed)`. A vertex shader whose depth is reversed: z over w is 1
  at the near plane and 0 at the far, the lens of `(view-lens ...
  :reversed)`, and goes to the depth buffer as it is, nearer greater, the
  buffer starting at 0, `(shader-reversed)`. A float depth buffer then
  keeps about the same share of a distance near and far, some 0.1 mm at
  1 km with the near plane 1 m off, where the other way, -1 near to 1
  far, has steps of 6 cm there, and faces a few cm apart, a sill on a
  wall, fight far off. Every pair of a frame drawn by depth is the one
  way or every the other, or the frame is not drawn; one with no GPU
  draws it the same. A pixel shader is never reversed.

All of them share one set of names, the shader's and its imports': a
function can not be called what an input, a constant or a varying is, nor
the other way, `name is already in use`. In a render's GPU child that error
stops the child, and the frames stop with it: the app's rate goes to 0, the
error in the log of the node it runs on.

## Imports

`(import path)` reads the functions, consts, globals, textures and buffers of another file in
its place, as if they were written there. The imports of a file come first,
before any other declaration, so what a file imports is declared before it
is used. A path is from the root, `"lib/gpu/shaders/sdf.shader"`, or from the
folder of the file with `./`.

```vdu
(import "lib/gpu/shaders/sdf.shader")

(defun main :vec4 (:vec2 frag)
	(defq p (vec3 (/ frag 64.0) 0.0))
	(vec4 (vec3 (noise p)) 1.0))
```

A file that is imported is a library: it has only `defun`, `defconst`,
`enums`, `bits`, `defq` of shared numbers, `definput`, `defglobal`,
`deftexture` and `defbuffer`, no attrs or varyings, and no `main`, those are
the shader's own. An input or a texture is there for its functions, and is
the shader's as if it were written there: for a library that has Lisp of its
own to give them, as `lib/gpu/shadows.inc` does for
`lib/gpu/shaders/shadows.shader`, so an app passes them on and names none of
them. What is the app's to say is handed to a function. A name of a function
of the app's is not to be that of a parameter of a library read after it, so
a library with many of its own is imported first. A library may be imported under a name, `(import path
name)`, and each `@` of its text is then that name: a texture is not handed to
a function, so what reads one names it, and `lib/gpu/shaders/shadow_slot.shader`,
written of `@_map`, `(@-open)` and `(@-step)`, is imported once for each map a
shader has.

```vdu
(import "./shadow_slot.shader" shadow0)
(import "./shadow_slot.shader" shadow1)
```

It can import others. A file imported twice, by the shader and by a library it
imports, is read once, or once for each name; a file that imports itself, by
way of others or not, is refused. A name still means one thing, a library's
names are the shader's.

The imports are read by `(shader-text)`, before the checker or any back end
sees the program, so every back end has them. The key a program's native
code is kept under is the hash of all of it, the shader and what it
imports, so a change to a library is a change of key, and native code made
before it is not used.

`lib/gpu/shaders/sdf.shader` is the first library: distance fields for a
raymarch, `sphere`, `box`, `rounded_cube`, `ellipsoid`, `rod`, `stood_cone`,
`flat_ring`, `segment` and `smin`, and noise, `hash`,
`hash33` and `noise`. The surface and Raymarch demos import it.

What more than one shader does is in one of these, and is imported. None has
an input, so any shader can import it, and a function that wants the time is
given it:

* `lib/gpu/shaders/noise.shader`: noise that is the same to the bit on the GPU
  and the CPU, `noise2`, `noise3`, `fbm2`, and `round-noise` for a picture that
  is laid beside itself; `ease`; `layer-keep`, how much of a layer is kept where
  a pixel is near as wide as it; `line-near`, for a line of a grid.

* `lib/gpu/shaders/quat.shader`: a way turned by a quaternion, or by an angle
  about an axis, `axis-turn`.

* `lib/gpu/shaders/plates.shader`: `rect`, `inside` and `dome`, for a sheet of
  plates that is baked.

* `lib/gpu/shaders/kind.shader`: which kind a face is, below.

* `lib/nest/nest.shader` and `lib/nest/shape.shader`: a ray among things that
  move, boxes in boxes, and what is in each box, `docs/lisp/nest.md`.

The planets that are kept in `cache/planets/` are kept under a hash of
`noise.shader` too, so a change to it bakes each of them once more.

### Kinds that Lisp gives

What a face is of, a planet's sort, a particle's shape: a kind comes to a
pixel as a `:float`, blended over the triangle, so it is told by the half
either side of it. It is never written so, `(< kind 6.5)`. The names are in
an `(enums)` of a file of names only, which the Lisp that gives them and
the shader that asks both import, and `lib/gpu/shaders/kind.shader` asks:

```vdu
(import "lib/gpu/shaders/kind.shader")
(import "./kinds.inc")

(cond
	((kind-to kind +face_red) ...)      ;+face_red or one before it
	((is-kind kind +face_strip) ...)    ;that one alone
	((kind-from kind +face_white) ...)) ;that one or any after it
```

`check` has a rule for it, `halves`: one name held against two halves or
more in a `.shader`. `apps/demos/fleet/kinds.inc` and `lib/gpu/kinds.inc` are
such files.

## Statements

* `(defq name expr ...)`. New locals, the type is that of the expr.

* `(setq name expr ...)`. Set a local or a parameter. A parameter is a copy,
  the caller's value does not change. `(setq (:w color) 1.0)` and
  `(setq (:xz p) (vec2 0.0 1.0))` set components of a vector.

* `(if test then [else])`, `(when test body ...)` and `(progn body ...)`.
  An `if` with an else, and a `progn`, are values too, below.

* `(cond (test body ...) ... [(:t body ...)])`. The first clause whose test
  is true, its body run; a `:t` clause, which must be the last, if none is.
  The checker makes it the ifs it is, each body a `progn`, so the back ends
  never see it.

* `(for (i start end) body ...)`. `i` is an int that counts from `start` up
  to, but not including, `end`. The bounds are int literals or constants, a
  shader loop must have a known limit. `i` can not be set.

* `(break)`. Leave the loop.

* `(return expr)`. Leave the function early, with this value. Can be
  anywhere, inside a loop too.

The value of a function is its last form. It need not say `return`.

```vdu
(defun hash :float (:float n)
	(fract (* (sin n) 43758.5453)))

(defun bigger :float (:float a b)
	(if (> a b) a b))
```

If the last form is an `if`, the last form of each of its arms is the value,
and so on down, through a `progn` as well, and so a `cond` with a `:t`
clause, the last form of each clause. An `if` with one arm, a `when` and
a `for` are not values, a function that ends with one has not said what it
returns, and is refused. `return` is for leaving early. Of the 19 functions
of the raymarch shader one has a `return` in it.

Nothing else in a function is an expression on its own, a form that is not
last has to be a statement. And the back ends still see a `return`, GLSL,
MSL and SPIR-V are statement languages, the checker puts it there.

### An if is a value anywhere

As in Lisp, an `if` with an else, a `cond` with a `:t` clause, and a
`progn` give a value wherever an expression goes: in a `defq` or a `setq`,
an argument, the test of another `if`, a `return`, in a loop.

```vdu
(defq d (+ 1.0 (if (> x 1.0) 10.0 20.0)))
(setq v (+ v (if (= i 2) (vec2 10.0) (vec2 0.0))))
(defq n (if (> x 2.0) (if (> x 3.0) 3 2) 1))
(defq b (if near (progn (defq t (* x 2.0)) (+ t 1.0))
	(cond ((> x 0.25) 3.0) (:t 4.0))))
```

The value is the last form of each arm, as for a function's, and every arm
gives one of the one type: an `if` with no else, a `when` and a `for` give
none and are refused there. An arm may leave instead, by `return` or
`break`, so long as one gives a value.

The checker makes each such form a statement just before the one it is in,
its value put in a local of its own, set in each arm, `_v1` and so on, a
name no source can have; a `(setq name form)` or a `(return form)` sets or
returns in each arm, with no local. So the back ends see only statements,
as before, and a shader that has none of these is made just as it was.
These forms are worked out before the rest of the expression they are in,
which differs only for a function that sets a varying. They give a value
only inside a function, not in a `defconst` or a `defglobal`, nor as a
loop's bounds, which are constants.

A name can only mean one thing. A local can not have the name of an input, a
constant, a global, a function, a parameter, or another local that is in
scope. Two blocks that are side by side can each have a local of the same
name.

## Expressions

* `+ - * /` take any number of args. Vectors work by component, and a float
  with a vector applies to each component. `(- x)` is negate, and so is `(neg x)`, as Lisp has it.

* `< <= > >=` compare two floats or two ints. `=` and `/=` take bools as
  well. `and`, `or` and `not` work on bools.

* `(vec2 ...)`, `(vec3 ...)` and `(vec4 ...)` build a vector from floats, ints
  and smaller vectors, or from a single number for every component.

* `(:x v)`, `(:xy v)`, `(:zyx v)` pick components, `xyzw` or `rgba`.

* `sin cos sqrt floor fract abs exp log tanh asin acos atan`, of a float, or of
  each component.

* `min max mod`, of two the same, or of a vector and a float. Of two ints
  too, and `mod` has the sign of what it is by, as it has of floats.

* `(pow x y)`, `(atan2 y x)`, `(clamp x lo hi)`, `(mix a b t)`. GLSL has
  `atan2` as `atan` of two.

* `(dot a b)`, `(cross a b)`, `(length v)`, `(normalize v)`, `(reflect i n)`.

* `(texture name uv)`, the pixel of a texture at a `:vec2`, as a `:vec4`.

* `(jitter)`, a `:vec2`, how far the frame being drawn is moved, a part of a
  pixel, x right and y up: a sub-frame of `lib/gpu/sub_frames.inc`, whose
  GPU moves all of it so. A pixel shader that reads a picture made for the
  frame, a sun's map, can read it moved the same, its edges smoothed with
  the frame's. `0 0` for a frame not moved, and always on the CPU, which
  draws no sub-frames. In MSL it is a member of the shader's struct, in
  SPIR-V a variable of the module, each set from the target's block at the
  start of the fragment function; GLSL has it `0 0`.

They mean what they mean in GLSL. `fract` of -0.25 is 0.75, `mod` of -0.25 and
2.0 is 1.75.

## Vertex Shaders

A shader so far gives the colour of a pixel, a pixel shader. A vertex shader
gives where a vertex is. The two are files of their own, and any vertex
shader goes with any pixel shader whose varyings it has, so one vertex shader
serves many pixel shaders.

```vdu
(definput :mat4 model)
(definput :mat4 view)

(defattr :vec3 position)
(defattr :vec3 normal)

(defvarying :float shade)

(defun main :vec4 ()
	(defq n (* model normal))
	(setq shade (max (dot n (vec3 0.0 0.0 1.0)) 0.0))
	(* view model (vec4 position 1.0)))
```

* The `main` of a vertex shader takes nothing, and that is what says it is
  one. Its value is where the vertex is, a `:vec4`, before the divide by w.

* `(defattr type name ...)` is a value each vertex has, its position, its
  normal: `(defattr :vec3 position normal)`. A float or a vector. It is read
  and not set.

* `(definstance type name ...)` is a value each instance has, read as an
  attr is. A vertex shader with them draws its mesh once for each instance
  of a second mesh, of the instances, each instance's values after the
  vertex's: a tree's place, turn and size, one mesh for a wood of them. A
  draw names the two meshes, `(mesh inst)`, or the mesh and the instances
  themselves, a floats, carried in the frame for things that move. The GPU
  draws them as instances; the nodes, with no GPU, draw every vertex for
  each instance, the same.

* `(defvarying type name ...)` is a value the vertex shader hands on. A float or
  a vector. A vertex shader sets it, with `setq`, in any of its functions,
  and one it does not set is 0. A pixel shader that declares a varying of
  the same name and type reads it, as a value spread over the triangle from
  what its three vertices set, and can not set it.

* `:mat4` is the type of a matrix, and all a matrix does is multiply.
  `(* m m)` is a matrix, `(* m v)` with a `:vec4` is a `:vec4`, the vector on
  the right, and `(* a b c v)` is the three applied to the vector, the last
  first. `(* m v)` with a `:vec3` is a `:vec3`, by the 3 by 3 of the matrix,
  so a normal or a direction is turned and not moved, as `(mat4x4-vec3-mul)`
  has it. A matrix is an input, there is no way to make one in a shader.

```vdu
(defvarying :float shade)

(defun main :vec4 (:vec2 frag)
	(vec4 (vec3 shade) 1.0))
```

That pixel shader goes with the vertex shader above, and with any other that
has a `shade`.

```vdu
(defq pair (shader-pair vertex pixel))
```

`(shader-pair vertex pixel)` checks the two go together, every varying the
pixel shader reads must be one the vertex shader has, and gives them back as
a list. `(shader-stage program)` is `:vertex` or `:pixel`,
`(shader-attrs program)` and `(shader-varyings program)` are the lists of
`(name type)`.

A matrix is given to `(shader-pack)` as ChrysaLisp has one, 16 numbers a row
at a time, as `lib/math/matrix.inc` makes them, `(mat4x4-frustum)` and the
rest. In the inputs block it is its 4 columns, each a `vec4`, as a GPU wants
it.

The VP back end has the vertex shader as native code. Where it puts a vertex
is where `(mat4x4-vec4-mul)` puts it, and a normal where `(mat4x4-vec3-mul)`
does, to 32 bit floats.

```vdu
(defq native (shader-vp-vertex vertex)
	frame (shader-vp-frame vertex native vals)
	out (shader-vp-place native frame verts))
```

`(shader-vp-vertex program)` gives `(place frame_size attr_slots out_slots)`,
the native function and how many numbers a vertex is going in and coming out.
`verts` is a `floats`, singles, the attrs of a vertex one after another,
vertex after vertex. `(shader-vp-place native frame verts)` gives a `doubles`, for each
vertex where it is, 4 numbers, then its varyings. So a vertex shader can be
used with no pixel shader at all, by an app that only wants its vertices
placed and will draw them itself. The Molecule app does, its atoms are
placed by `apps/science/molecule/place.shader`, whose varyings are what the
app wants to know of each, where on the widget it is, how big, and how deep,
and it draws a picture of a ball at each.

A matrix is never in registers, it is 16 slots of the frame, and a product
of matrices is worked out into slots of its own. `(* a b c v)` is done from
the right, a matrix by a vector three times, there is no product of matrices
in it. A product that does not change from vertex to vertex belongs in a
`defglobal`, it is then worked out once.

The vertex function reads the attrs of a vertex where they are, and writes
where it is and its varyings where they are to go, by two registers it
keeps for that, `:r11` and `:r10`. Nothing of a vertex is copied to the
frame or from it. 65,536 vertices placed by a matrix take 116us on an Apple
M4 Max, into a doubles that is used again, as a draw does. It was 204us
when they were copied. `(mat4x4-vec4-mul)`, written by hand for that one
job, takes 131us, with a new doubles to make. The vertex shader of the Mesh
demo, a matrix by a vec4, another by a vec3, and two divides, takes 242us,
and was 477us.

A function can not take a matrix or give one, a matrix is an input, a
global or a local.

### Triangles

A vertex shader and a pixel shader together draw triangles, as native code,
on a pixmap, with a depth buffer.

```vdu
(defq pipeline (shader-vp-pipeline vertex pixel)
	depth (shader-vp-depth width height))
(shader-vp-draw-tris pipeline verts tris pixmap depth vvals pvals :t)
```

`(shader-vp-pipeline vertex pixel)` checks the two go together and gives the
pipeline. `(shader-vp-depth width height)` is a depth buffer with nothing in
it, a new one for each frame. `(shader-vp-draw-tris pipeline verts tris
pixmap depth [vvals pvals cull tri_size x y x1 y1 depth_y])` draws.

* `verts` is a `floats`, the attrs of a vertex one after another. `tris` is a
  `nums`, three numbers of vertices for each triangle, the first three of
  every `tri_size`, a mesh of `lib/mesh/mesh.inc` has 4.

* Where the vertex shader puts a vertex, x and y of -1 to 1 are the edges of
  the pixmap, y up, as the frag coord has it, and z of -1 to 1 is in view,
  the nearest seen. That is where `(mat4x4-frustum)` puts things.

* A varying is spread over a triangle with the perspective right.

* With `cull`, a triangle whose vertices go round clockwise, as seen, faces
  away and is left out.

* `x y x1 y1` is the part of the pixmap to draw, all of it if not given. So
  a frame can be drawn a part at a time, or by several tasks on a pixmap they
  share, each its own part, with a depth buffer each.

* The alpha `main` gives is how much of the pixel there is. At 0 the pixel
  is not drawn, and the depth buffer is left alone. At 1 it is written. In
  between it goes over what is there, as a pixel that `:canvas :plot` plots
  does, its alpha multiplied in with `:pixmap :to_premul`, the pixmap taken
  to hold pixels that have had theirs multiplied in, as a canvas does. The
  two ends are tested for first, they are the quick ways.

* A see through pixel is kept in the depth buffer as any other. So what is
  solid is drawn first, in any order, and then what is see through, the
  furthest first. `(. scene :draws ...)` gives its draws in that order.

* An object is taken to be solid, a closed surface, drawn with what faces
  away left out. So a see through one shows what is behind it, and not its
  own back faces through its front. That is a rule, not a thing to be done,
  to be looked at again if there is ever a need to draw with no cull.

* A triangle the near plane goes through, where z is -w, is cut by it, and
  what is in front is drawn, one triangle or two. The cut is made on the
  vertices as they were placed, before the divide by w, so the varyings of
  what is left are right. One wholly behind is left out.

* Calls add up, the depth buffer is what is nearest so far.

The spaces are those of OpenGL, which is what `lib/math/matrix.inc` makes
matrices for, `(mat4x4-frustum)` is its `glFrustum`.

* The eye is at the origin and looks down -z, x to the right, y up.

* After the divide by w, x and y of -1 to 1 are the edges of the pixmap, y
  up, and z of -1 is the near plane, 1 the far.

* The frag coord has its origin at the bottom left, y up.

* The front of a triangle is the side its vertices go round counter
  clockwise from, and a normal points out of the front.

The meshes of `lib/mesh/mesh.inc` are made that way round, and the teapot
file is.

The two shaders are a native function each, not one for the pair. The vertex
function places the vertices, and the pixel shader's function fills
triangles from placed vertices, whoever placed them. So a vertex shader is
assembled once however many pixel shaders it is used with. What ties a pair
is a short list, where in a placed vertex each varying of the pixel shader
is.

Each way of drawing the one picture draws it the same, to the bit: whole, in
parts, in strips each with a depth buffer of its own rows, in another order,
or with a triangle's vertices taken round.

A sphere of 6,240 triangles, 800 by 800, a colour for each pixel from a
varying, takes 2.5ms on one core of an Apple M4 Max with those facing away
left out, 4.4ms with them. On a Raspberry Pi 4, 23ms and 35ms.

### Triangles by strips

A frame of triangles is drawn by a child on each node, a strip of the rows
each, straight onto the pixels of the app's canvas, which are in shared
memory, `(canvas-shared)`. `lib/gpu/tris.inc`, on the jobs library,
`lib/task/jobs.inc`, as `lib/gpu/tile.inc` is for a pixel shader alone.
A child keeps the pixels it found, `(pixmap-attach)`, and finds them again
only for another key or size; a child that draws on a canvas does the same
by `(canvas-attach)`.

```vdu
(defq jobs (Jobs +shader_tris_child task_mbox reply_mbox '(64 3 0) :t))
(. jobs :add (map! (# (shader-strip vfile pfile ask_mbox (canvas-key canvas)
	width height (/ (* (!) height) 3) (/ (* (inc (!)) height) 3) :t draws)) '() 0 3))
```

* A job is a strip. It names the two shader files, and lists what is drawn,
  `draws`, each a `(mesh vblock pblock [y y1 tfiles sfiles])`, the number of
  a mesh, or `(mesh inst)` with the number of the mesh of its instances, the
  blocks of `(shader-pack)` for the two shaders, and, if the app knows, the
  rows of the frame the mesh may be on. A child whose strip is none of those
  rows does nothing for that mesh, it does not place its vertices.

* A job does not carry the meshes. A child that has not got one asks the app
  for it, the once, at the mailbox the app gave, and the app answers with
  `(shader-mesh-send msg verts)`, the vertices as the bytes of
  `(shader-verts-str)`. So a frame is a few small messages.

* A child has a depth buffer of its own, of just its rows. Only the pixels
  are shared.

* The inputs travel as the blocks a GPU takes, 32 bit floats. An app that
  also draws a frame itself gives its own draw the values from the blocks,
  `(shader-unpack)`, and then a frame by the farm and a frame by one task are
  the same to the bit. That holds because a pixel is worked out from where
  it is, not stepped to from its neighbour, whichever strip it is in.

* A strip for each child is the quickest, more strips than children is
  slower. Every strip has all the triangles of its meshes to look at before
  it draws a pixel.

* The children are best kept off the node of the app, the last argument of
  `(Jobs)`.

A frame of 20,000 triangles that cover a 900 by 900 canvas evenly takes one
task 12ms on an Apple M4 Max and 154ms on a Raspberry Pi 4. With 2, 3 and 4
children it is 8, 6 and 5ms, and 90, 73 and 64ms.

### Giving way

A native function gives the other tasks of its node a turn as it goes, a
shader does not hold a node for as long as it runs. The triangle fill counts
its work, a pixel is 1 and a triangle 32, and gives way every 16,384. A tile
of a pixel shader gives way every 4,096 pixels. The vertex function looks
at the clock every 256 vertices and gives way if its slice is up. It costs
next to nothing, all that such a function keeps from one pixel to the next
is in its frame, so at the top of a row there is nothing in a register to save.

### Triangles on the GPU

The same two shader files are drawn by the GPU of a node, through Metal on a
Mac and through Vulkan on a Raspberry Pi, `lib/gpu/render.inc` and the calls
of `lib/gpu/compute.inc`.

```vdu
(defq pair (shader-gpu-pair vertex pixel :t)
	mesh (gpu-mesh verts) target (gpu-target width height)
	frame (gpu-draw-frame (list (list pair mesh vblock pblock))))
(while (eql 0 (defq ticket (gpu-draw target frame))) (task-sleep 500))
(defq pixels (gpu-take-pixels ticket (* width height 4)))
```

`(shader-gpu-pair vertex pixel [cull flat])` gives a pair the GPU can draw
with, `:nil` if this node has none. One that is flat, or whose cull is `:flat`,
has no depth and one sample a pixel, not four, for a frame that is all a pixel
shader, see [`docs/ai_digest/render_farm.md`](render_farm.md). `(gpu-mesh verts)` puts the vertices of
a mesh on the GPU, the once, and a frame names the mesh and sends none of it.
`(gpu-draw-frame draws)` is a frame, a list of `(pair mesh vblock pblock
[pictures inst])`, and `(gpu-frame-jitter frame jx jy)` that very frame, moved
a part of a pixel, 16.16, x right and y up: the GPU moves its viewport so and
tells the pixel shader, `(jitter)`, so one frame made is given as several, each
moved its own way. `(gpu-draw target frame)` draws it into a target of
`(gpu-target width height)`, cleared first, what is nearest is what is seen.
It gives 0 while a pair is still being built, try again, `:nil` for a frame
that can not be drawn, and a ticket, of which `(gpu-take-pixels ticket len
[buf at])` has the pixels, into a block of shared memory if one is given.
With a third argument the target is the handle of a texture of the GUI, on
the node that has it, `(gpu-draw handle frame :t)`: the frame is drawn into
it where it is, nothing is read back, and the ticket has no pixels:
`(gpu-wait ticket)` is till the GPU is done with the draw, and `(gpu-take
ticket)` lets it go. A child waits so before it answers, so an app that
gives its next frame on the answer gives a slow GPU no more than it can do.

A pair is let go of with `(gpu-pair-free)`, a mesh with `(gpu-mesh-free)`, a
target with `(gpu-target-free)`. An app has none of these in it: a render
of `lib/gpu/render_farm.inc`, by the children of `lib/gpu/tris.inc` and
`lib/gpu/shade.inc`, makes them.

`(shader-msl-pair vertex pixel)` is the text, a vertex function and a
fragment function. The attrs of a vertex are `[[attribute(n)]]`, the
varyings `[[user(locn n)]]`, by their place in the vertex shader's list, and
a matrix is a `float4x4`. Where the vertex shader puts a vertex has z of -1
to 1, a GPU of this kind wants 0 to 1, so z is moved as it leaves the vertex
function. The frag coord of the pixel shader comes from where the pixel is
and the size of the target, y up. A pixel whose alpha is under 1 in 255 is
thrown away, and the color leaves the fragment function with its alpha
multiplied in, the driver blends the target that way. So the GPU has the
rule the native code has, though not its rounding, a see through pixel can
be a level out.

The host has the calls for it in its GPU table,
[`docs/ai_digest/host_interface.md`](host_interface.md). A pair is made from the code of the two
stages and a layout, a byte for how many attrs a vertex has, a byte for the
cull, and the pixel shader's blend, a byte for the floats of each attr, a
byte for how many pictures the pixel shader reads, a byte for how many of
the attrs are an instance's, and two bytes, a bit for each picture it reads
filtered,
and the driver makes a pipeline with a depth test, see Shades for the
blends. A frame is given to it as the one block, a count, then for each
thing drawn its pair, its mesh, the lengths of the two blocks, the blocks,
and its pictures. `src/host/gpu_sdl3.cpp`.

The edges of triangles are smoothed by the GPU's own means. The driver
draws a frame into a target with 4 samples a pixel, where the device has
that, and the texture the canvas shows gets what they come to. That texture
is the size the canvas is shown, as it always was. The native code gets its
smooth edges another way, a canvas with a scale is drawn at the size of its
pixmap, and scaled down.

The Mesh demo has CPU and GPU buttons, and the g key, to change between the
nodes and the GPU as it runs.

`(shader-spirv-pair vertex pixel)` is the same for Vulkan, a vertex module
and a fragment module, their words made here as the fragment shader's are.
The attrs and the varyings are at locations, the inputs of the vertex shader
are a block in set 1, those of the pixel shader in set 3, with the size of
the target at binding 1 of it, as SDL's GPU interface wants them. A matrix
is a matrix type, a column at a time in its block, and a matrix times a vec3
is by a 3 by 3 made of its first three columns. The modules pass
`spirv-val`.

On a Raspberry Pi 4 the Mesh demo, 900 by 900 as the nodes draw it, is 140
to 155ms a frame by one task and 62 to 98ms by three children. On its own
GPU it is 36ms a frame alone on one node and 40ms with four nodes up, which
is the 30 a second of the demo's timer, the GPU is busy for a frame in
several hundred. That is with see through pixels and 4 samples a pixel.

The GLSL back end has a pair too, `(shader-glsl-pair)`, see its section. No
host draws with it. Windows has been run, Martyn Blyss, the Mesh demo with
its GPU button.

## Textures

A pixel shader that draws triangles can read pictures.

This is `lib/gpu/shaders/moon_lit.shader`, less its comments.

```vdu
(deftexture surface)
(definput :vec3 sun haze above)
(definput :float rise bright)
(defvarying :vec2 uv)
(defvarying :vec3 facing)
(defun main :vec4 (:vec2 frag)
	(defq sky (mix haze above (pow rise 0.6))
		tint (:xyz (texture surface uv))
		lit (max (dot (normalize facing) sun) 0.0)
		thin (- 0.85 (* 0.5 (- 1.0 rise))))
	(vec4 (min (+ sky (* tint bright lit thin)) (vec3 1.0)) 1.0))
```

`(texture name uv)` is the pixel at `uv`, a `:vec4`, each channel 0.0 to 1.0.
(0,0) is the top left of the picture and (1,1) the bottom right. It is the
nearest pixel, there is no blend of neighbours, and a `uv` outside 0 to 1
wraps round, so a picture repeats. A texture can be read anywhere an
expression can be, it can not be given a value, and a name declared a texture
is nothing else. `(shader-textures program)` is the names, in the order they
were declared, which is the order they are given in.

`(deftexture name :mip)` reads the picture filtered: the four pixels round
the place blended, as much of each as it is near, the edges going round as
the picture repeats. On the GPU it is read from copies of the picture each
half the size, down to a pixel, that the GPU makes when the picture is put
there, two copies nearest the size a pixel of the frame covers blended, so a
picture far off is the mean of as much of it as a pixel covers and never
shimmers. Native code blends the four pixels of the picture as it is, with
no smaller copies, the bytes of all four in one 64 bit register, each byte
in 16 bits of its own, weighed of 256, so it is near the GPU's at the size
the picture is drawn at, and the frames of a picture drawn smaller are not
the same. `(shader-texture-mips program)` is a mask, a bit for each texture
read filtered, by where it is in the textures.

The same shader on each back end reads the same pixel. How the picture is
given differs:

* Native code, `(shader-vp-draw-tris)`: beside the
  inputs of the pixel shader, as `(name pixmap)`. The frame of the native
  code has four slots a texture after its inputs, where the pixels are, the
  width, the height and the bytes a row. A texture not given reads as
  nothing, black and clear.

* On the GPU, `(gpu-draw)`: a list of pictures as the fifth thing of
  a draw, `(pair mesh vblock pblock pictures)`, each from `(gpu-picture
  pixels width height [mips])`, a copy on the GPU of the pixels of a
  pixmap, a str of them or the block of a buf they are in, with its copies
  each half the size if mips. It is a copy: what is done to
  the pixels after is not seen, and it is let go of with
  `(gpu-picture-free)`.

* By strips, `(shader-strip)`: a list of textures as the sixth thing of a
  draw, each from `(shader-strip-texture canvas)`, the key and size of a
  canvas whose pixels are in shared memory, `(canvas-shared)`. A child
  attaches to the pixels by the key, the once. There is the one copy of the
  picture on the machine, however many nodes draw with it.
  `(shader-strip-picture canvas)` is a canvas of the same pixels in shared
  memory, for a picture that was loaded with its own, before its `(:swap)`.

In MSL a texture is a `texture2d<float>` and a sampler, args of the
fragment function at `[[texture(i)]]` and `[[sampler(i)]]`. In SPIR-V it is a
sampled image at set 2, binding i, read with `OpImageSampleImplicitLod`. In
GLSL it is a `sampler2D` uniform. The driver has two samplers, nearest and
repeat for a texture read as it is, and linear, between the copies too, and
repeat for one read filtered, with no more reads along a slant: eight times
the reads of a picture read many times a pixel cost more than what they
stood for. The layout a pair is made with has a byte for how many textures
the pixel shader has, after the bytes of the attrs, then the instances' and
two bytes of the mask, and one for how many buffers, and a frame has a handle for each, 8 bytes, after the
two blocks of a draw. A pair can have 16, `+shader_textures_most`, and a
seventeenth `deftexture` is an error. A picture read filtered is made on the GPU with
its copies, `(gpu-picture pixels width height mips)`, and a strip's child
makes it so for a pair that reads it filtered.

`tests/lib/gpu/shader_texture.lisp` holds the back ends to each other, and
`tests/lib/gpu/shader_mip.lisp` a picture read filtered by the CPU and the GPU.

### The moon of the Flight demo

`apps/demos/flight` has a moon by day in its sky, a globe that turns with
the Moon's map on it, NASA's, made 512 by 256, `lib/gpu/data/README.md`
says where it came from. The ball is a mesh with a `uv` at each vertex, the
vertex shader turns it and the pixel shader above lights it, seen through the
sky: the sky's colour where it is and the map's light where the sun is on it
added. It is one draw of a frame, a pair of its own, with the sky's, the
land's and the craft's. With no GPU it is a strip of the frame by each node
of the machine, the map in shared memory.

## Functions For Lisp To Call

A file with no `main` is not a shader. It is functions, each of which can be
made into a native function that Lisp calls as it calls any other.

```vdu
(defq program (shader-compile (shader-read (string-stream (cat
	"(defun place :vec4 (:mat4 m :vec4 p) (* m p))"
	"(defun mix3 :vec3 (:vec3 a b :float t) (+ (* a (- 1.0 t)) (* b t)))")))))
(defq place (shader-vp-func program 'place))
(place matrix point)
```

This is not ChrysaLisp being compiled, and it is not to be. The interpreter
and the small boot image are the core, and are good on their own. This is a
way in to what a machine has that the language can not reach by itself, its
native floating point today, and a GPU or an accelerator later, for the
work that is all numbers. It is the typed language of the shaders, with
args in place of a pixel or a vertex.

* `(shader-vp-func program name) -> func`. It is assembled the first time a
  CPU meets it, kept under `obj/` by a hash of its source, and bound by
  name, as a shader is.

* `(func arg ...)`. A `:float` is a double, an `:int` a num, a vector a doubles
  of its size, and a `:mat4` a doubles of 16, a row at a time, as
  `lib/math/matrix.inc` has a matrix. What comes back is one of those, made
  new. An arg is not changed.

* `(shader-func program name)` is what a function gives and takes,
  `(shader-funcs program)` all of them, and `(shader-stage program)` is
  `:func`.

Such a file has `defconst`, `defglobal` and `defun`. It has no `definput`,
`defattr` or `defvarying`, a function has args. A function of it can take a
matrix and give one, which a function of a shader can not. One that does is
for Lisp to call, not for another function of the file, a matrix is never
in registers to be handed on.

The native function has its frame on the stack. A number arg is copied to
it. A doubles arg is read where it is, by a register, the first three of
them, unless the function sets it, when it is copied, so no arg is ever
changed. A doubles that is given is made first and written straight into. It
checks how many args it has, their types, and the length of each doubles.

A product of matrices is worked out a row of the answer at a time, its four
numbers side by side so that none waits on another, which is how the
library's routine, written by hand, does it.

A call from Lisp, the answers the same to the bit.

| | a matrix by a matrix | by hand | a matrix by a vec4 | by hand |
|---|---|---|---|---|
| Apple M4 Max | 52ns | 51ns | 42ns | 43ns |
| 2018 x86_64 MacBook Pro | 112ns | 114ns | 97ns | 92ns |
| Raspberry Pi 4 | 518ns | 518ns | | |

An empty lambda called the same way is 49ns on the x86_64, so most of each
is the call. It was 156ns for the matrices there when each arg was copied
in, the product copied out twice, and one number worked out at a time.

`shader -t vp file` shows the VP of each function of such a file, as it
does of a shader.

The GLSL, MSL and SPIR-V back ends have no functions for Lisp. Work for a
GPU is a kernel.

## Buffers Of A Pixel Shader

A pixel shader can read arrays as well as pictures: a tree, a list of
lights, anything that is numbers and not colours.

```vdu
(defbuffer grid :int :read)
(defbuffer pool :int :read)
(definput :int across 1)

(defun main :vec4 (:vec2 frag)
	(defq at (elem-get grid (+ (* (int (:y frag)) across) (int (:x frag)))) c 0.0)
	(if (>= at 0)
		(setq c (/ (float (logand (elem-get pool at) 0xff)) 255.0)))
	(vec4 c c c 1.0))
```

* `(elem-get buf i)` is the element at i, a 32 bit float or int. It reads
  and never writes. A buffer is not a value, it can not be handed to a
  function; the functions of the file name it.

* At most 8, `+shader_buffers_most`. A `:write` one makes the file a kernel, and a
  vertex shader and functions for Lisp have none.

* **Nothing is bounds checked.** A place past the end is any number at all
  on a GPU, and on the CPU it may be the end of the node. A pointer that may
  be nowhere is tested by an `if` or a `cond` before what it leads to is read, and
  never by an `and`: SPIR-V works out both sides of one.

* An index does not go round at the ends, as a texture's place does.

* A field is taken out of an int by `>>` and then `logand`. `>>` keeps the sign,
  so the other way round, `<<` and then `>>`, is not the same on the CPU, whose
  ints are 64 bits in a register.

A buffer is quicker to read than a picture that holds the same ints: the
rays of a grid Voxel once had, a texture's four bytes put together as an int against the int itself,
the same frames to the byte, took 23 to 42 parts in 100 longer by the
texture on an M4 Max, 2026-12-29, and 6 to 34 with only the bytes wanted
taken from it. So ints go in a buffer.

What is read together is kept together, or a tree costs more than the array it
replaces. That grid's rays blended eight blocks that are most often of several cells. With them
kept by the cell each was behind a pointer of its own, and a frame took some 30 parts in
100 longer than from the flat array. In pieces of 4 by 4 by 4 of them, with a table small enough to
stay in the GPU's cache, it is 9 at most. Where the top level's ints were, in pairs, apart or in
tiles, made no difference that could be told. And a pointer for what is not kept that leads to one piece
of a default needs no test.

What is given for one in a render's draw, `lib/gpu/render_farm.inc`, is after
its pictures, `(list buf gen)`, a `:buf` of shared memory and its generation,
see [`docs/ai_digest/render_farm.md`](render_farm.md). To
`(shader-vp-frame)` it is a `:buf`, a floats or a str under its name, and one
not given is an error. To `(gpu-draw-frame)` it is a `(gpu-buffer size :t)`, after the
pictures. In MSL each is a `device const` pointer at `[[buffer(1 + i)]]` of a lone
shader and `[[buffer(2 + i)]]` of a pair, and in SPIR-V a block at set 2, at the
bindings after the textures'. In GLSL it is a `readonly buffer` of std430, and the
text is of `#version 430`. A host older than 8 has none, and
`(shader-gpu-pair)` gives `:nil` for a shader that has them.
`tests/lib/gpu/shader_buffer.lisp` holds the GPU, a farm and the task's own
frame to each other.

## Kernels

A file with a buffer it writes is a kernel. Its `main` is run once for each index of a
range, and reads and writes the buffers. On the GPU each index is a thread.
On the CPU the VP back end makes it a native function that runs the range in
a loop, and on the nodes of a farm each child runs a part of it.

```vdu
(defbuffer src :float :read)
(defbuffer dst :float :write)
(definput :float scale 2.0)

(defun main :void (:int i)
	(elem-set dst i (* (elem-get src i) scale)))
```

* `(defbuffer name :float|:int :read|:write)`. A buffer, 4 bytes an
  element, a 32 bit float or int. A kernel writes only those it has as
  `:write`. A buffer is not a value, it is only read and written by these.

* `(elem-get buf i)` is the element at i, `(elem-set buf i v)` sets it, a
  statement.

* `main` is `(defun main :void (:int i) ...)`. It gives nothing, and a
  bare `(return)` leaves it early. `:void` is for a kernel's main only.

* `logand`, `logior`, `logxor`, `<<` and `>>` are of ints. `>>` keeps the
  sign. `logand`, `logior` and `logxor` take two or more.

* `definput`, `defconst`, `defglobal` and the functions are as a shader
  has them. A kernel has no attrs, varyings or textures.

The range goes in the inputs block, two ints after the inputs,
`(shader-range program block from to)`. A thread of an index past its end
does nothing, so a range need not fill the last group.

On the GPU, `lib/gpu/kernel.inc`, over `lib/gpu/compute.inc` and the host's
GPU table, see [`docs/ai_digest/host_interface.md`](host_interface.md):

* `(shader-gpu-kernel program) -> :nil | kernel`. MSL text or a SPIR-V
  module, as `(gpu-format)` says, its entry `kernel_main`, in groups of 256
  threads, `+sh_kernel_threads`, or 64 on Metal, `+sh_metal_threads`, where a
  group is all on one core and a small kernel is to be enough of them for 40.
  :nil on a node with no GPU. The size of a group is a great deal to a Raspberry Pi 4's V3D, whose
  most it is: the surface shader's frame as a kernel, 640 by 480, is 3.8s
  there in groups of 16, 1.2s in groups of 64 and 0.57s in groups of 256,
  and a kernel that does next to nothing 21ms, 5ms and 3ms. Vulkan promises
  no more than 128, so a GPU of that least builds no kernel, and what uses
  one falls back to the CPU.

* `(shader-gpu-run program kernel block from to bufs) -> :t | :nil`. The
  range run and waited for, the node's other tasks have their turns
  meanwhile. block is `(shader-pack program vals)`, bufs a GPU buffer for each
  buffer in the order the program has them. A GPU binds those it reads before
  those it writes, MSL after the block, SPIR-V at set 0 and set 1 with the
  block at set 2, and that is sorted out here.

On the CPU, `lib/gpu/vp.inc`:

* `(shader-vp-kernel program) -> (kernel frame_size)`. Assembled the first
  time a CPU meets it and kept, as a shader is.

* `(shader-vp-run program native frame from to bufs)`. frame is
  `(shader-vp-frame program native vals)`, bufs a str for each buffer. A float
  is a 32 bit float, as on the GPU, which writes the same bytes.

Nothing is bounds checked, on the GPU or the CPU. Each buffer must be long
enough for the range.

### Long work in a thread

A thread does its loop one turn after another and waits for what each reads, so a
kernel takes as long as its longest thread, however few there are. On an M4 Max a
matrix of 256 rows by 2,048 took 31 microseconds with a thread a row, and one of 8,192
rows 45. Cut in parts of 256, an index each, and the parts added up by whoever uses
them, they are 6 and 27. What a thread reads at once, four floats or one, made no
difference, nor did the size of a group.

A chain of small kernels is given as a list, `(shader-gpu-batched)` and `(gpu-batch)`,
4 microseconds each where a dispatch of its own is 18. `lib/language/` is made so,
[`docs/ai_digest/language_model.md`](language_model.md).

### A product of two matrices

Big matrices are what a GPU is quickest at, if the numbers of each are worked out the
once for all that they are multiplied by. That takes memory a group of threads shares,
and waits, and on an Apple GPU its 8 by 8 matrices. A kernel that is such a product says
only what it is, and the compiler writes the rest:

```vdu
(defproduct work 2048)
(defun left :vec4 (:int block line k) ...)
(defun right :vec4 (:int block row k) ...)
(defun place :int (:int block line row) ...)
(defun wanted :bool (:int block) ...)
(defun upto :int (:int block) ...)
(defun start :float (:int block line row) ...)
```

* `(defproduct buffer count)`: each sum is of `count` numbers, a whole number of 64s, and
  goes in that buffer.

* A block is 8 lines of the one matrix by 32 rows of the other, `+product_lines` and
  `+product_rows`. `left` and `right` give four numbers of a line and of a row, from `k`
  on.

* `place` is where a sum goes, less than 0 nowhere, as at the end of a matrix that is no
  whole number of blocks. `wanted`, if there is one, is of a block none of which goes
  anywhere, and costs nothing.

* `upto`, if there is one, says how many of the `count` there are for a block. What
  `left` or `right` give past that is nothing, 0, and it is not gone through.

* `start`, if there is one, is what a sum begins with, 0 if not.

* It is run over its sums, lines by rows, block after block, by the same calls as any
  kernel. On Apple's GPUs a block is a group of 32 threads, `(shader-msl-product)`.
  Everywhere else it is an ordinary kernel, a sum an index.

It is for where the two are worked out or had from here and there. What the eight
queries of a token find in 2,048 places, each 256 numbers wide,
`lib/language/shaders/values.shader`, is 0.9 milliseconds for 256 tokens on an M4
Max, and was 19 with each number of it by itself. A block is as long as its `count`, so
where there are few of them a long one is cut in parts that are added up after.

**A few lines by a matrix of bytes** is a product of another form, as with few lines it
is how the bytes are read that takes the time. It says where things are, not what they
are:

```vdu
(defproduct work 512 :bytes work weights)
(defun left :int (:int block line) ...)
(defun right :int (:int block row) ...)
(defun scale :int (:int block row) ...)
(defun bias :int (:int block row) ...)
(defun lines :int (:int block) ...)
(defun place :int (:int block line row) ...)
```

* After `:bytes` are the buffer of floats the lines are in and that of ints the bytes
  are in, four to an int. `left` is where a line begins, the lines of a block all as far
  apart as its first two, and `right` where the bytes of a row do. A byte stands for
  a scale times it and a bias, which each run of 64 has its own of. Those are in the
  buffer of the bytes too, each the top half of a float, two to an int, and `scale` and
  `bias` say where a row's first ones are, in halves. The rows of a block are as far apart
  in each as its first two.

* A block is 8 lines by 8 rows, `+product_few` each way, and a group of 32 threads on
  Apple's GPUs: each reads 16 bytes at once, and the lines are had from where they are.
  All 8 lines are read, if `place` has a use for them or not, so there has to be
  something there.

* `lines`, if there is one, says how many lines of a block there are. No more than two,
  which are then the first two, are done a quicker way, where a row is a whole number of
  times 512 long: on an M4 Max 12,352 rows of 2,048 bytes are 55 microseconds by one line
  or two, and 70 by three to eight.

* On Apple's GPUs nothing goes by way of the memory the threads share. Each thread has two
  numbers of an 8 by 8 matrix in its registers, and puts there what it read itself, for
  this product and for one of numbers. Which two is not in Apple's book, so a node tries
  it the once, `(sh-lanes?)`, and if it were ever otherwise a product is made as any other
  kernel.

* With `:many` after the buffers it is of many lines, in blocks of 64 by 32 rows,
  `+product_many`, and a group of 128 threads that share the bytes: 5.8 thousand billion
  sums a second, where the few are 3.5.

* `(beside block)`, if there is one, is for blocks most of which have few lines. It says
  how many blocks there are before this one of the same lines by the rows before its
  own, which are a whole number of 4 in all, `+product_beside`. A thread with no line to
  do holds its registers all the same, so that a core has no room for another that has.
  Of blocks with no more than 16 lines the first then does the rows of four, and with no
  more than 32 of two, and the rest do nothing.

### Runs of numbers by turns

Some work is a sum over a run of numbers and then a change of each of them by that, once
or again and again: to bring a vector to a size, or a column of what an attention knows
through the tokens one after another. A thread that does it alone goes back to memory at
every turn for what it wrote at the last. It is said as what it is:

```vdu
(defturns run 128 told)
(defun place :int (:int i) ...)
(defun term :vec2 (:int i t :vec4 four :int k :vec4 by) ...)
(defun change :vec2 (:int i t :vec2 sum) ...)
(defun next :vec4 (:int i t :vec4 four :int k :vec4 by :vec2 change) ...)
(defun had :vec4 (:int i k) ...)
(defun kept :int (:int i) ...)
(defun turns :int (:int i) ...)
(defun by :vec4 (:int i t k) ...)
(defun tell :int (:int i t) ...)
```

* `(defturns buffer count [told])`: an index is a run of `count` numbers, a whole number of
  128s, which is at `place` in that buffer when it is done.

* When `t` turns are done `term` is what each four numbers from `k` on give, and the sum of
  those over the run is two numbers. `change` is what comes of it for turn `t`, worked out
  once, and `next` is what the four are after that turn.

* The rest need not be there. `had` is what four are to begin with, else what is in the
  buffer, and `kept` where in it those go as well. `turns` is how many there are, else one.
  `by` is four numbers that a turn goes by, a key say, read once for `+turns_team` runs side
  by side, so the same for each of those. With a buffer `told`, `tell` is where in it the
  first of the sum after `t` turns goes, less than 0 nowhere.

* On Apple's GPUs 32 threads have a run, or four of 128, in their registers, and the sums
  are over the threads, `(shader-msl-turns)`. Everywhere else it is an ordinary kernel, a
  run an index, which has its numbers in the buffer from turn to turn.

`lib/language/shaders/delta.shader`, 4,096 runs of 128 by eight turns, is 20 microseconds on
an M4 Max and was 54 with a thread a run.

A kernel whose index makes one number of little work is mostly the starting of threads:
eight to an index took a third of the time.

### A pixel shader as a kernel

A pixel shader gives the colour of a pixel, a kernel is run for each of a
range of indices and writes buffers. `(shader-pixel-kernel file) -> :nil |
program`, `lib/gpu/kernel.inc`, makes the one into the other in the language
itself, so no back end knows of it: the shader's `main` is kept as a function,
and the kernel's `main` takes the index of a pixel of a tile, row by row from
its top, works out its frag coord, has the function give its colour, and
writes it to a buffer as a 32 bit argb, clamped, its alpha full on. That is
the pixel `(shader-vp-argb)` gives, to the bit, `tests/lib/gpu/kernel.lisp`
holds the two together on the VP and on the GPU. The kernel's inputs are the
shader's own, so a block packed for the pixel shader unpacks into them, then
`tile_x` and `tile_y`, the top left of the tile in the frame, y down as a
canvas has it, `tile_w` its width and `tile_top` the height of the frame. Its
one buffer is the tile's pixels.

It is what lets the GPU be used as the nodes are. `lib/gpu/shade.inc` is the
GPU's side of `lib/gpu/tile.inc`, and the same job, `(shader-tile)`: an app has
a farm of many tile children for the CPU and a farm of one for the GPU,
`lib/task/jobs.inc` both, the one protocol. The GPU's child runs the kernel
over the tile, all of the frame as a rule, reads the pixels back, and writes
them to the app's pixels in shared memory, by their key, as a tile child
shades onto them; the app shows either frame with the same swap. The GPU is
the node's own, `lib/gpu/compute.inc`, not the GUI's, so the child is on any
node of the machine, kept off the app's, and holds nothing of the app's.

The frame is moved twice this way, read back from the GPU and uploaded to a
texture by the swap, where the GUI driver's own drawing, On The GPU, In The
GUI below, moves it none. The read back is straight onto the shared pixels:
`(gpu-read buffer offset len buf at)`, `lib/gpu/compute.inc`, has the host
copy what it read into the block of a buf from `at` on, so a tile as wide as
the frame, all of the frame as a rule, has no str made of it and no copy
after. A tile not so wide is read as a str and put there a row at a time.

The Surface demo this way, 640 by 480, against the GUI driver's own drawing
of it, frames a second:

| | The farm's child | The driver |
| :--- | ---: | ---: |
| Apple M4 Max | 59.8 | 58.3 |
| Intel MacBook Pro | 45 to 50 | 54 to 57 |
| Raspberry Pi 4 | 1.6 to 1.7 | 1.5 to 2.4 |

The M4 is as fast as the app asks for a frame, 60 a second. The driver's
figures for the two Macs are of the app as it was, run on the same hidden
desktop the same night; the Pi's are those of On The GPU, In The GUI below,
taken with a display, as a hidden desktop on Linux has no driver that draws
a shader. An answer gives the app's next frame at once when the last took a
tick of its timer or more, or the Intel Mac, a little over a tick a frame,
would draw every other tick, 30 a second.

The Mandelbrot app is a kernel, `apps/science/mandelbrot/kernel.shader`, and
a farm either way, the one job, a square of the picture. On the GPU the farm
is one task, `gpu.lisp`, its square the whole picture, one run, a pixel a
thread, in floats. With no GPU the children of the farm, `child.lisp`, run it
as native code in doubles, so they can go deeper than a float can. Its inputs
say where a square of the picture is and how wide, and a CPU child scans its
square a ring at a time from the edge in, a run of the kernel for each side,
and stops at a ring that is all inside the set. A CPU child reads the
kernel's text from the app's system by its @Source, `(shader-from-text)`.
Each child draws its square on the app's pixels, in shared memory. The farm
is closed when the other takes over, and when the picture has stood still
for 3 seconds, short of the 5 a child waits for work before it goes, so the
app never has a farm whose children may have gone; the next move makes a new
one. On an Apple M4 Max, 800 by 800 at the start, a picture is 4 to 5.4ms by
the GPU's child, 60ms the first, its kernel's build in that, and 54 to 57ms
by the 32 children of 16 nodes.

`tests/lib/gpu/kernel.lisp` runs one kernel on the CPU, on the VP and on
the GPU of the machine, and the three give the same bytes, on the M4 and
the x64 by MSL and on the Pi by SPIR-V.

## Using It

```vdu
(import "lib/gpu/glsl.inc")
(import "lib/gpu/vp.inc")

(defq program (shader-load "apps/demos/surface/surface.shader"))
```

`(shader-load file)` reads and checks a file. `(shader-compile forms)` does
the same for a list of forms, and `(shader-read stream)` gives the forms from
a stream. A fault in the source is thrown as an error with the form at fault.

The program is a list, `(inputs consts globals funcs stage key text)`, in
which every expression carries its type. That tree is all a back end is
given. The layout of it is in the comments at the head of `lib/gpu/shader.inc`.

## The shader Command

`shader` compiles a shader file and shows what it is compiled to, or writes
it to a file. It is how to see what each back end makes of a shader, and it
makes the language a tool for work that has nothing to do with ChrysaLisp,
a shader written once here and handed to a GLSL, a Metal or a Vulkan
program.

```code
shader apps/demos/surface/surface.shader
shader -t msl apps/demos/surface/surface.shader
shader -t spirv apps/demos/surface/surface.shader
shader -t spirv -o surface.spv apps/demos/surface/surface.shader
```

The targets, `-t`, are `glsl`, the default, `msl`, `spirv`, `vp`, the VP
assembler source of the native code back end, and `tree`, the checked and
typed tree every back end is given.
`-v` gives the vertex shader that goes with every fragment shader, for `msl`
and `spirv`. `-o file` writes to a file.

SPIR-V is a binary. With no `-o` it is shown as a listing, an instruction to
a line, its name and its words. With `-o` the module itself is written, as a
driver takes it, and `spirv-dis` will name the ids of it.

A shader used outside has to be given what ChrysaLisp gives it here. Each
back end's section says what that is, the uniforms of the GLSL, the buffer
of the MSL and the set and binding of the SPIR-V, all laid out as the inputs
block, and the frag coord with y going up.

## The GLSL Back End

`(shader-glsl-pair vertex pixel)` is the text of a vertex shader and a
fragment shader that go together, `(vertex_text fragment_text)`. The attrs
of a vertex are each an `attribute`, the varyings each a `varying`, by
name, and a matrix is a `mat4`. A varying the vertex shader does not set is 0.
Where it puts a vertex is `gl_Position` as it is, z of -1 to 1 is what
GL has. The fragment shader has the varyings the pixel shader reads, the
frag coord is GL's own, y up, a pixel whose alpha is under 1 in 255 is not
drawn, and the color leaves with its alpha multiplied in, as the other back
ends have it. Both halves are given the same precision, so that an input
the two both have links as the one uniform.

The pair of the Mesh demo, `mesh_vertex.shader` and `mesh_lit.shader`, was
given to `glslangValidator` on a Raspberry Pi 4, as GLSL ES 1.00 and as
desktop GLSL 1.20, each half alone and the two linked, with no error.
`shader -p lib/gpu/shaders/mesh_lit.shader lib/gpu/shaders/mesh_vertex.shader`
shows the two, and with `-t msl` or `-t spirv` the pair of those back ends. No
host draws with it, the SDL3 driver takes the Metal and the SPIR-V, so it
has been compiled and not run.

`(shader-glsl program)` gives the text of a fragment shader. Each input is a
uniform of the same name, each function is a function, `main` becomes
`shader_main`, and the `main` of the text sets the globals from the uniforms
and calls it with `gl_FragCoord.xy`. The text is written to compile as both
GLSL ES 1.00, which is WebGL, and desktop GLSL 1.20, but for a shader with
buffers, which is GLSL 4.30's, and the bit operators, which are of 1.30 and ES
3.00 on.

The text for the raymarch shader was compiled and run on the GPU of an Apple
M4 Max, in an offscreen context, and the pixels read back as floats. That is
how the CPU back end was checked, and six pixels of that render are in the
test module as its reference.

## The MSL Back End

`(shader-msl program)` gives the text of a fragment shader in the Metal
Shading Language, which is what the SDL3 GPU interface takes on a Mac. The
entry point is `fragment_main`.

MSL has no globals that can be set, and a function can not see the uniforms
of the entry point. So the shader is a struct. The inputs, constants and
globals are its members, the functions are its methods, and the entry point
copies the inputs in, sets the globals, and calls `shader_main`.

The inputs are one uniform buffer, at `[[buffer(0)]]`, a struct with packed
vectors and pad words that put each input at its offset in the inputs block.
So the host hands the block from `(shader-pack)` to the GPU as it is.

Every name of the shader is given a trailing `_`, so that it can not be a
word of MSL. `half` is a type there.

`(shader-msl-vertex)` gives the vertex shader that goes with every fragment
shader, one triangle that covers the target, entry point `vertex_main`. Its
uniform is the size of the target, and it gives each pixel its frag coord
with y going up, so a shader does not know that Metal counts y down.

This was run through the SDL3 GPU interface, SDL 3.4.16 on the Metal driver
of an Apple M4 Max, to a float texture and read back. Over the six settings
in the table below it agrees with OpenGL and with the CPU back end as closely
as they agree with each other. A 1024 by 768 frame, with the read back of
every pixel, takes 1.1 to 1.3ms. The first build of the shader by Metal takes
about 470ms, after that Metal has it cached and it takes 1ms.

The same run on a 2018 MacBook Pro, x86_64, with SDL 3.4.16 built from source,
gives the same picture, and takes 11.4ms for the 1024 by 768 frame and read
back. With the bump map on the two machines give quite different noise, 1,164
of 1,728 pixels differ by more than 0.01, the hash in the shader hangs on
how each GPU works out `sin`.

## The SPIR-V Back End

`(shader-spirv program)` gives a SPIR-V module, a fragment shader for Vulkan,
as SDL's GPU interface wants it, entry point `fragment_main`. It is the
binary, not text. No compiler is called on, there is no `glslc` to install,
the words of the module are made in Lisp, about 300 lines of it.

Every input, constant, global, parameter and local is a variable, read with
a load and set with a store, and the driver's own compiler makes registers of
them. The inputs are one uniform block, set 3 binding 0, with the offsets of
the inputs block, and are copied out of it at the start. Control flow is
structured, as SPIR-V has it, an `if` has a merge block, a `for` a merge block
and a continue block, and a `break` branches to the merge block of its loop.
The maths is the `GLSL.std.450` set, `mod` is `OpFMod`. Both sides of an `and`
and an `or` are worked out, where GLSL and MSL stop at the first that
settles it, and nothing in the language can tell the two apart but a function
that sets a global.

`(shader-spirv-vertex)` gives the vertex shader that goes with it, entry
point `vertex_main`, its uniform at set 1 binding 0. SDL's Vulkan driver has
y going up as its Metal driver does, so the two vertex shaders are the same
sums.

This was run on a Raspberry Pi 4, 2GB, Raspberry Pi OS on Debian 13, Mesa
26.2, SDL 3.4.16 built from source, on the Pi's own GPU, the V3D, through its
Vulkan driver, to a float texture and read back. `spirv-val` passes the
modules. The 64 by 48 raymarch frame is within 0.0025 of the CPU back end's
on every pixel, 3,072 of them. Mesa's software Vulkan driver, llvmpipe, gives
the same frame.

| | V3D | llvmpipe |
| :--- | ---: | ---: |
| First build of the shader | 17.9s | 0.9s |
| Build after that, from Mesa's cache | 1.4ms | 0.9s |
| 64 by 48 frame and read back | 6.0ms | 19.9ms |
| 640 by 480 frame and read back | 394ms | |

The first build is long. The V3D compiler takes 18 seconds over this shader,
once, then Mesa keeps the result on disk. It is not the form of the module.
The driver says what it is doing, `V3D_DEBUG=perf`, and it is this, it
compiles the shader, can not fit it in the registers the GPU has, and
compiles it again another way, three times in all, about six seconds each,
ending with 36 values spilled to memory. Every function of a SPIR-V module
is inlined, and this shader calls 42 times. The same module put through
`spirv-opt -O` first, which is what a GLSL compiler would hand over, takes 26
seconds. So nothing was changed in the back end. The driver builds the
shader on a thread of its own instead, see below, and the GUI carries on.

Every pixel the test suite checks was then run the same way, 42 of them, the
small shaders that test each operator, the loops, the function calls and the
inputs, as well as the six of the raymarch frame. On the Pi's GPU through
Vulkan, on its software Vulkan driver, and, as MSL, on an Apple M4 Max through
Metal, all 42 are within 0.00005 of what the CPU back end gives. No fault was
found in either back end.

Two things had to be found out to get SDL on to the V3D at all. The SDL3 of
Debian 13 is 3.2.10, and the GPU renderer the driver uses came with 3.4. And
a device SDL makes for itself asks for depth clamping, which the V3D does not
have, so SDL picks llvmpipe and says nothing. The sdl3 driver now makes its
own device, without the features it does not use.

With a TV on the Pi the GUI was then run on the sdl3 driver, and the shader
drawn into a canvas and read back, `(. canvas :swap +swap_read)`. The ten
pixels looked at are the same bytes the M4 gives. The surface demo in GPU
mode ran at 2 frames a second, 640 by 480, which fits the 394ms above,
and that was with nothing else able to draw, see the next section.

### A call is a copy

A GPU's driver puts each function in at every place it is called from, as a macro is, as
there is no stack worth the name to call with. What a function calls is put in with it, so
calls multiply on the way down: two on each of four levels are sixteen of the last. The
frame's shader of Voxel and the games at a table, `lib/nest/lit.shader`, was 74,000 words of
SPIR-V and 6.9 million so. Metal's compiler bore it. NVIDIA's, on Windows, was never done
with it, and took a gigabyte of memory a second till there was none.

Marking functions not to be put in, `DontInline`, had it built in three seconds, and the
GPU was then lost within a few more. So it is for the shader to be written small. What is
asked twice is asked in one place, in a loop:

```vdu
(for (r 0 2)
	(setq best (nest-run-off (if (= r 0) +nest_in_still +nest_in_moves) p best)))
```

What stands still and what moves, the sun and a wide lamp, what is put together and what is
cut from it, and every glimpse in a ray's way, were each two calls or three. By one each it
is 885,000 words, the picture the same but for what a hair's turn of a ray changes, and 3%
slower over 27 views of Voxel on an M4 Max. One was left as two: a shape of plain parts asked
by the loop of a solid's was a tenth slower, so it has a call of its own.

`tests/system/shaders` adds it up for every shader of the tree, and one of more than a
million words fails it. The next biggest are Water's, 650,000.

## On The GPU, Of A Node

A shader is drawn on the GPU by a task of a node, with the GPU that node has,
`src/host/gpu_sdl3.cpp`, any node of a host on SDL3, a desktop or not. An app
does not draw one itself. It has a farm of one, a child that does, given the
frame as a job, and a farm of many on the CPU given the same job in parts:
[`docs/ai_digest/render_farm.md`](render_farm.md) is the model.

* A pixel shader is run as a kernel, a pixel a thread, see Kernels below.
  `lib/gpu/shade.inc` is the GPU's child of a tile of a frame, and
  `lib/gpu/tile.inc` the CPU's. The pixels are read back onto the app's
  canvas, in shared memory. On the node that has the GUI a tile that is
  all of the frame is not a kernel: the shader is the pixel shader of a
  pair, its vertex shader `lib/gpu/shaders/frame_vertex.shader`, drawn
  over two triangles that cover the frame, straight into a texture the
  GUI shows, some rows at a time on a slow GPU so the desktop has its
  turn between, `render_farm.md` section 3. An app holds a `(Render-shade
  canvas file)`.

* A pair, a vertex shader and a pixel shader, draws triangles, see Triangles
  on the GPU above. `lib/gpu/tris.inc` has the two children of a strip of a
  frame, and `lib/gpu/render_farm.inc` an object an app holds that hides
  them, `(Render-tris canvas vfile pfile)`. `render_farm.md`, section 5,
  has the library.

On the node that has the GUI the GPU of the node is the GUI's own, the 2D
drawing is SDL's GPU renderer on the same device. So the child of a frame of
triangles draws there straight into a texture the GUI shows, and nothing is
read back. It draws into the texture of a canvas that is not on show,
`(canvas-target canvas)`, and when the frame is whole `(. canvas :exchange
that)` has the two canvases exchange their textures: what is shown is never a
frame part drawn, nor a texture nothing has been drawn into. On any other
node it draws to a target of its own and reads that back onto the app's
pixels. The child finds which for itself, and its answer says.

A pair or a kernel is built by the driver in its own time, on a thread, so
it is given at once and may not be ready: a draw or a dispatch says so, and
is tried again. On the Raspberry Pi 4 the first build of the raymarch shader
is 18 seconds, and the desktop carries on.

One draw into a texture of the GUI's is on the go at a time, and on a slow
GPU for the whole GUI, [`docs/ai_digest/host_interface.md`](host_interface.md)
has the rule. The GUI is drawn by the same GPU, and a GPU can not be stopped
part way through a draw, so draws that pile up stop the desktop.

To get at the pixels the GPU drew into a texture, swap the other way,
`(. canvas :swap +swap_read)`. A swap with a negative number reads the
texture back into the pixmap.

The driver of a GUI on SDL3 is `src/host/gui_sdl3.cpp`, built by `make` with
SDL3 found on the machine, or `make GUI=sdl3`. `make GUI=sdl` builds the
SDL2 driver, which has no texture the GPU can draw into, and an app's
triangles are then read back, or drawn by the CPU.

SDL2 and SDL3 share the names of their calls, so one program can not link
both, and the sdl3 GUI driver comes with an AUDIO driver of its own,
`src/host/audio_sdl3.cpp`. SDL3 gives it the device and reads a wav file, the
mixing is done by `src/host/mixer.h`, 32 voices, each with its pan, so there is no
mixer library to depend on.

## The VP Back End

`(shader-vp program)` gives a native function for the program.

```vdu
(defq native (shader-vp program)
	frame (shader-vp-frame program native '((time 2.0) (resolution (640.0 480.0))))
	pixels (shader-vp-argb native frame 0 0 640 480 480))
```

`(shader-vp-frame program native [vals])` gives the block of memory the native
function works in, with the values of the inputs written at the start of it,
from the same `(name value)` pairs the other back ends take.

`(shader-vp-argb native frame x y x1 y1 [height])` shades a tile and gives the
pixels as a string of 32 bit argb, clamped, which is what `(. canvas :tile)`
takes. If the height of the frame is given then row 0 is the top row, as a
canvas has it, and the shader still sees y going up.
`(shader-vp-pixels native frame x y x1 y1)` gives the pixels as a list of
`doubles`.

`(shader-vp-draw native frame pixmap x y x1 y1 [height alpha])` draws the
tile straight onto a 32 bit pixmap, where it belongs on it, with no string in
between. It gives `:nil`, and draws nothing, if the tile is not all inside
the pixmap.

A pixel from `(shader-vp-argb)` or `(shader-vp-draw)` has its alpha full on,
whatever `main` gave. The raymarch shader keeps a distance in its alpha. Give
`(shader-vp-draw)` a last arg of `:t` and the alpha is the one `main` gave,
for a shader that is to be seen through. A pixmap is premultiplied, so such a
shader gives its colour times its alpha.

### A small function is written in place

A function of the shader that is no more than `+sv_inline_most` instructions of VP is
written in place of each call of it, and what nothing calls then is left out, so
there is no price for a small one with a name: write them. What was given it is
in registers yet and is not loaded again, and what waits round the call stays in its
own. A program is laid out as one flat list of steps for it, statements and all,
`(sv-lin)`, as there is no stack for a compiler that calls itself. The numbers are
the same to the bit, each sum done as it was and in the order it was.

Only what `main` calls, or the function asked for by `(shader-vp-func)`, is made at all,
with room in the frame, that for one Lisp calls is on the stack.

Over all the tree's shaders there is a tenth less code, made in a quarter less time, and
the solver of `lib/physics/jointed.shader`, all small functions, takes half as long,
8.3 ms to 4.1 for 24 robots on an M4, 2026-12-27. The limit was found by timing that:
30 instructions 6.0 ms, 60 5.7, 120 4.1, 400 4.0.

### What a register holds is remembered

An int or a float that is in a register yet is not loaded again, and nor is the place of an
element worked out again, `(sv-place)`: `(elem-get buf at)`, `(elem-get buf (+ at 1))` and
`(elem-get buf (+ at 2))` with `at` a variable are one shift, one add and three loads. So
put where a row begins in a variable and read it by a number on from there; a place that is
a sum of two variables is worked out each time. It took the solver from 4.1 ms to 3.7.

### A shader as an image maker

A shader need not be a frame of a demo. The Molecule app draws each atom as a
picture of a lit ball, in a size for each distance, a few dozen of them, in
grey, and draws them in the colour of the atom. The ball is a shader,
`apps/science/molecule/atom.shader`. Clear outside the ball, and at
its edge the alpha is the share of the pixel the ball covers.

```vdu
(defq canvas (Canvas size size))
(shader-vp-draw native
	(shader-vp-frame program native (list (list 'resolution (list size size))))
	(getf canvas +canvas_pixmap 0) 0 0 size size size :t)
(. canvas :swap (+ +swap_write +pixmap_mode_greyscale +swap_flag_free))
```

The pixmap is uploaded as a greyscale texture, which is what lets it be drawn
in a colour, and is then let go. An image of 100 pixels across takes 0.18ms on
an Apple M4, and the shader 12ms to assemble the first time the machine sees
it. It was Lisp, a pixel at a time and three times the size to smooth the
edge, on a farm of children, with the images kept in files so as not to do it
twice. Molecule keeps the pixmap, in the shared pixmap cache of the node, so
that every Molecule that is open has the one image of a size.

The back end writes VP source, the same assembler source the rest of the
system is written in, and the assembler turns it into code for the CPU of the
node, ARM64, x86_64, RISC-V, or the VP64 of the emulator. The source and the
function are kept under `obj/`, in `lib/gpu/jit/`, named by a hash of the
source. The first task to ask for a program assembles it, under a lock, and
every task on that machine after that just binds to it. The raymarch shader
is about 2,330 lines of VP, assembles in 14ms, and is 10KB of ARM64 code.

### A file is known by a hash of it

The native code is a cache, and what it is kept under is a hash of the
source file, SHA-256, with the make of the back end, `(shader-make files)`,
which is a hash of the files the back end is written in. A change to a back
end is so a change of name, and what the old one made is not found, there
is no number to remember to change. So whether the code
for a file is there already is found out without a line of the file being
read as a program.

`(shader-load file)` takes the hash, and reads only the head of the file,
its inputs, its attrs and varyings, its kind, and what each function gives
and takes. That is all a caller of a function that is ready made needs, to
lay out its frame and its block of inputs. No body is read or checked, the
consts and globals of the program are `:lazy`.

`(shader-vp)`, `(shader-vp-vertex)`, `(shader-vp-fill)` and
`(shader-vp-func)` look for the function by its name. If it is there, with
the few numbers that are kept beside it, the size of its frame and where its
slots are, in a `.info` file, it is bound and that is all. The system's own
list of bound functions is a cache of that in turn. If it is not there the
program has the rest of it read and checked, `(shader-full program)`, the VP
is written and assembled, and the numbers kept, last, so that if they are
there the function is whole.

`(shader-full program)` is what any back end calls before it makes
something. It fills in the same program. A program from text,
`(shader-compile forms)`, is all there from the start, and has a key too.

What a back end makes of a pair for the GPU is kept the same way.
`(shader-gpu-pair)` keeps the Metal text or the SPIR-V modules of a vertex
and a pixel shader, by `shader-pair-text` (`lib/gpu/render.inc`), under the
hashes of the files and of the back end, and hands them to the driver the
next time with nothing of the files read. A kernel's text is made each
time it is asked for (`lib/gpu/kernel.inc`). What the driver then
does with them, its own compile, is its own to keep.

Everything works with `obj/<cpu>/<abi>/lib/gpu/jit/` cleared. It is slower
the once, as each function is made again. The tests are run that way and
the other.

Loading a file whose native code is there, the read and the function both.

| | Apple M4 Max, before | after | Raspberry Pi 4, before | after |
|---|---|---|---|---|
| the raymarch shader | 4.2ms | 0.14ms | 41ms | 1.0ms |
| the film shader | 1.4ms | 0.07ms | 15ms | 0.49ms |
| the Mesh pipeline, two files | 0.66ms | 0.07ms | 7.0ms | 0.51ms |

Before, the file was read, checked and its VP written every time, and only
the assembler was saved. What is left is the reader going over the file for
its head.

A function that is bound stays bound. If its file under `obj/` is taken
away or made again, a task that has it already still has the old one. A way
to make what is bound go stale is not here, it is one to do.

How the code is laid out.

* There is no recursion in the language, so every parameter and local of
  every function is given a slot of its own in one frame, 8 bytes for each
  float or int. The frame is the string the caller gives, so none of it is on
  the task's stack. The frame for the raymarch shader is 2,072 bytes.

* A function is a label, and a call is a `vp-call`. The args are stored to the
  parameter slots of the callee, and the result is read back from its result
  slot.

* A value being worked on is held in registers, a float in each of `:f0` to
  `:f15`, an int or bool in `:r2` to `:r10`. A `vec3` is three registers. Any
  that are live over a call of a function of the program are saved on the
  stack around it; over a call of `sys/math`, only those of what it may
  trash, `sys/math/trashes.inc`, `:r0` to `:r2` and `:f0` to `:f3`.

* `:r13` holds the frame and `:r12` the constants. A float literal is a
  constant in the function's table.

* An int that is a number, written there or a constant's, is in the
  instruction that adds, multiplies, masks or compares it, and is not loaded.
  A number in the sum that says which element of a buffer, `(elem-get state (+
  p 13))`, is in the load or the store. So a record's fields cost nothing to
  be named.

* A `(break)` is a jump, a `(return)` is a store and a jump, a test is a
  branch on the float or int compare. `and` and `or` stop at the first arg
  that settles them.

* `sin` `cos` `exp` `log`, `tanh` `asin` `acos` `atan` and `atan2` call the
  `:f_` functions of `:sys_math`, of the single as it is, the floats' own,
  so the two agree to the bit. `pow` alone is `:sys_math :d_pow`, of the
  double of the single, and the answer is made the nearest single. `floor`,
  `fract` and `mod` are built from a convert to int and back.

* What a register holds is known, a variable or a constant, till it is
  written, so one wanted again soon is not loaded again, and a variable of a
  function that nothing loads is not stored. After a label only what is known
  each way to it is.

* An expression that holds more than 16 floats at once, counting each
  component, has some that wait put by in the frame, and had back.

* A param that every call gives the same input, varying or constant is not
  passed, it is that one. A function given the sun, the sky and the eye by all
  that call it costs no more than one that reads them.

It has a limit the others do not: the ints of an expression are 9 at once at
the most, they are never put by.

A native function is 64KB at the most, and a long shader is split so none is
near it. Its functions are labels in the one native function while that is no
more than `+sv_piece_most` instructions. Past that its biggest functions are
each made a native function of its own, each with a copy of the small ones it
calls, till what is left is no more than that. All of them have the one frame,
so a call of one costs a link and its constants had back, and the picture is
the same. The solver of `lib/physics/jointed.shader` is three, 45, 16 and 7KB
on x86_64, whose code is half as big again as ARM64's, and Armour's
`building_lit.shader`, 69KB in one, is eleven, the biggest 43KB.

Its maths is IEEE singles, done by the CPU, as a GPU's is, so a divide by
zero gives an infinity as it does on a GPU.

## Do They Agree

The raymarch shader was rendered by both back ends at 48 by 36 over five
settings of its controls, and every pixel compared, CPU back end in doubles
against the GPU in 32 bit floats.

| Settings | Largest difference | Pixels over 0.01 |
|---|---|---|
| defaults, time 2.0, 64 by 48 | 0.0021 | 0 of 3072 |
| depth 2, reflection 0.5, occlusion 0.6 | 0.0107 | 1 of 1728 |
| depth 0, displace 0.02, shadow 128 | 0.0001 | 0 of 1728 |
| anti alias on, march 0.5 | 0.0036 | 0 of 1728 |
| adaptive anti alias, debug on, limit 8 | 0.0051 | 0 of 1728 |
| bump 0.005 | 0.1227 | 22 of 1728 |

The last is not a fault. The bump map is built on `fract(sin(n) * 43758.5453)`,
a hash that depends on the last bits of a float, so 32 bit and 64 bit maths
give different noise. Any two GPUs can differ there as well.

That table was of the back ends as they were then, in doubles. Since
2026-11-14 the VP back end works in 32 bit floats, as the GPU does, see 32 Bit
Floats below, and the Lisp back end that was the reference while the language
was made is gone: the tests check the native code against what is worked out
by hand, the matrix library, and itself drawn each way it can be.

The test module, 397 tests, passes on ARM64 macOS, ARM64 Linux on a Pi 4,
x86_64 macOS, RISC-V 64 and LoongArch 64 Linux under QEMU, and the VP64
emulator, so the VP back end has made working code through all five
translators.

## 32 Bit Floats

The VP back end works in 32 bit floats, singles, as a GPU does, so a picture
on the CPU is the picture on the GPU, and a demo that can draw on either
looks the same on both. The VP has single floats of their own, the `-ff` ops
of `:f0` to `:f15`, the same registers as the doubles `:d0` to `:d15`.

* Each op of a shader is a single op and gives the nearest single.

* A float in the frame is a single, the first 4 bytes of its 8 byte slot,
  loaded and stored as it is. An input is written there as the nearest
  single to what it is given, `(shader-vp-frame)`.

* What Lisp gives and is given, doubles reached by a register other than the
  frame's, the attrs and placed vertices of a vertex shader and the args and
  answer of a function for Lisp, stays doubles: a float of it is made the
  nearest single as it is loaded, and the double of the single as it is
  stored.

* A constant is the nearest single, kept as one.

* `sin`, `cos` and `pow` are the system's, of doubles, and the answer is made
  the nearest single.

* A byte of a texture is the nearest single to it over 255, as a GPU reads
  one.

* A byte of a pixel written is the nearest to 255 of the float, worked out in
  doubles where it is exact, as a GPU writes one. It had been the whole part,
  so the CPU picture was half a level darker than the GPU's.

The walk of the triangles, where a varying is worked out for a pixel from
the three vertices, is still in doubles, and its answers are made singles as
the pixel shader is given them.

The surface demo at 640 by 480, time 1.0, default settings, on one core of
an Apple M4 Max, was 899ms a frame in doubles and is 848ms in singles. Of its
307,200 pixels 2,672 are another color, 2,454 of them by 1 in a byte; the few
that are more are where a ray, a little off, meets another surface.

## How Fast

The raymarch shader, default settings, time 2.0, one core, the whole frame in
one call.

| Machine | CPU back end, 64 by 48 | VP back end, 64 by 48 | VP back end, 320 by 240 |
|---|---|---|---|
| Apple M4 Max | 322ms | 8.7ms | 219ms |
| MacBook Pro 2018, i9-8950HK | 530ms | 14.4ms | 377ms |
| Raspberry Pi 4 | 3,103ms | 36.9ms | 913ms |

Native code is 37 times as fast as the interpreter on the two Macs, and 84
times on the Pi. On the M4 one core shades about 350,000 pixels a second.

At 640 by 480 on one core of the M4, by what the controls ask for.

| Settings | Frame |
|---|---|
| depth 0, no occlusion | 413ms |
| defaults, depth 1 | 860ms |
| bump 0.005 | 1,053ms |
| depth 2 | 1,264ms |
| displace 0.02 | 2,299ms |
| anti alias, 4 samples a pixel | 3,392ms |

## The Inputs Block

The values of the inputs for a frame travel as one block of bytes, laid out by
the std140 rules of a GPU uniform block. A float is 32 bits, an int is 32
bits, a vector is 2, 3 or 4 floats, with a `vec2` on an 8 byte boundary and a
`vec3` or `vec4` on a 16 byte boundary.

* `(shader-layout program)` gives `(size (name type offset) ...)`.

* `(shader-pack program [vals])` gives the block, a string, from `(name
  value)` pairs, with the default for any input not named. A vector or a
  matrix given as a `doubles` or a `floats` is the quickest: it is made
  floats by the one `(nums-convert)` and written into the block by one
  call, where a list of numbers goes in a number at a time. What packs a
  program, its defaults and where each input is, is made the first time
  and kept in the program.

* `(shader-repack program block had vals)` gives what `(shader-pack
  program vals)` does, from the block `had` was packed to: when the two
  lists name the same inputs in the same order, only those whose value is
  not the very object that `had`'s is are packed, over a copy of the block,
  else it packs whole. Which those are is found by a native,
  `(inputs-moved)`, so what does not change is best kept, not made again. Draws one after another whose inputs are mostly the very
  same, many rocks under one view and eye, are packed the quicker.

* `(shader-unpack program block)` gives the `(name value)` pairs back.

This is how the controls of an app reach a shader. Each frame the app reads
its sliders, packs one block, and sends it with the request to draw. The
block for the raymarch shader is 64 bytes. A GPU service can hand the bytes
to the GPU as they are. The CPU back end unpacks them, so it shades from the
same 32 bit values the GPU would be given.

## The Demo

`apps/demos/surface` is the raymarch shader on screen, on the GPU, or with no
GPU. Either way its frames are drawn by a farm, of one child on the GPU, A
pixel shader as a kernel above, or of a child a node on the CPU, and a farm
lasts while it draws them: it is closed when the other takes over, and a new
one made when it is wanted again. This is how it draws with no GPU, the CPU
button.

The app reads the shader, and makes a slider for each input that has a range,
with its name and value. It knows nothing else of the shader, a new input in
the shader file is a new slider. It gives the two inputs that have no range,
`time` and `resolution`, itself.

Each frame it packs the inputs block and cuts the frame into tiles of 8 rows.
A farm of child tasks, one for each node, shades them. A child gets the native
function for the shader from the VP back end when it starts, and for each tile
unpacks the block into a frame, shades, and sends back the pixels. When the
last tile is in the frame is shown and the next one starts, with whatever the
sliders say by then.

On an Apple M4 Max, 16 nodes, a 640 by 480 frame at the default settings takes
from 76 to 96ms, 10 to 13 frames a second, with no GPU. The same demo on the
interpreted CPU back end took about 550ms for a 320 by 240 frame. Reading
and checking the shader, 212 lines with its import, 167 of its own, takes
about a millisecond.

The app is in the Demos list of the launcher, as surface.

## Limits

* A kernel's native code is made on the machine that wants it, so a farm's
  children are kept to the nodes of its own machine. For a child on another
  machine the native is to come from the originator, by its @Source.

* The VP back end never puts an int by, an expression that needs more than 9
  int registers at once is refused.

* The native functions are never removed from `obj/`, one is left for each
  version of each shader that has been run.

* Tasks that ask for the same native function at the same moment are held
  apart by the lock service, as files the tasks of a machine share are. The
  login app, the TUI and the test suite start it. With no `@Lock` service
  running, 16 children starting together from a cold cache read each other's
  half written files.

* A tile gives way to the other tasks of its node every 4,096 pixels, but a
  pixel that is a great deal of work is still a long time, so keep tiles
  small.

* The VP code is plain scalar code. Nothing is kept in a register between
  statements, no common terms are shared, and there is no SIMD.

## What Is Not Here Yet

* The sdl3 GUI driver has been run on Macs and on a Raspberry Pi 4 with no
  desktop, SDL on the bare display. It has not been run on a Linux desktop,
  X11 or Wayland. On Windows, where SDL gives it Vulkan, it has been run by
  Martyn Blyss, and the surface demo draws on the GPU there.

* Raylib is the fall back if SDL3 will not do for a host.

* The GLSL back end does not guard names against the reserved words of GLSL.

* Rendering as a service for a node with no GPU is deferred.

* No host draws triangles with the GLSL pair. They are drawn as native
  code, and on the GPU through Metal and Vulkan.

* A texture is read at its nearest pixel, or with `:mip` blended of the four
  round it; the native back end has no half-size copies.

* The Mesh demo has no textures, and there is no viewer of `.obj` files with
  their maps.

* Reading back a canvas the GPU has drawn triangles into,
  `(. canvas :swap +swap_read)`, ended the session of a test with no error.
  Not looked into.

* A shader gives four channels. One that makes a single channel image, a
  greyscale or a glyph, gives a grey and the texture is made in that mode
  from the pixmap. On the GPU a shader draws into a texture that is not of
  such a mode, so an image to be drawn in a colour is made by the VP back end
  for now.
