# Host Interface

The ChrysaLisp host interface is the bridge between the ChrysaLisp Virtual
Processor (VP) environment and the underlying native operating system and
hardware. It provides access to essential services like file I/O, memory
management, time, GUI rendering, and audio playback. This interface is
primarily defined by a set of C/C++ functions whose addresses are passed to the
ChrysaLisp `sys/load/init` function when a boot image is started.

## Host ABI Vtables

At boot time, `main.cpp` passes pointers to five "vtables" (arrays of
function pointers) to the ChrysaLisp environment, in this order: OS, GUI,
audio, net and GPU. One the host does not have, or did not find as it
started, is 0. These tables define the Host
Application Binary Interface (ABI) that ChrysaLisp code uses to interact with
the host.

```image
docs/diagrams/host_layers.cwb
```

1. **`host_os_funcs` (Platform Interface Implementation - PII - OS Layer):**

    * Defined in `src/host/pii_*.cpp` (platform-specific: `pii_darwin.cpp`,
      `pii_linux.cpp`, `pii_windows.cpp`).

    * This table provides core operating system services.

    * Functions include:

        * `exit`: Terminate the process.

        * `pii_stat`: Get file status (modification time, size, mode).

        * `pii_open`: Open a file.

        * `pii_close`: Close a file descriptor.

        * `pii_unlink`: Delete a file (used by `rm`).

        * `pii_read`: Read from a file descriptor.

        * `pii_write`: Write to a file descriptor.

        * `pii_mmap`: Map files or anonymous memory into address space.

        * `pii_munmap`: Unmap memory.

        * `pii_mprotect`: Change memory protection (e.g., to make code
          executable).

        * `pii_gettime`: Get current time in microseconds.

        * `pii_open_shared`: Open/create the shared memory of a link, a file
          in `/tmp` on macOS and Linux, Windows `CreateFileMapping`. It
          waits for the other end to make it. Used for inter-process links.

        * `pii_close_shared`: Close the shared memory of a link and take its
          name away, or with no name only close it. The guest end takes the
          name away as soon as both ends have it mapped,
          `docs/ai_digest/link_protocol.md`.

        * `pii_shm_open`: Shared memory that is only ever memory, POSIX
          `shm_open` or Windows `CreateFileMapping` with no file, so nothing
          is written to disk. One node makes it under a key, a 64 bit
          number, others on the machine find it by the key, and it never
          waits, one that is not there to be found is an error, and so is
          one that is there to be made. Its name is `clpx-` and the key in
          hex. Used for the pixels of a pixmap that several nodes draw on.

        * `pii_shm_close`: Close it. The node that made it lets go of the
          key as well, and the memory lasts till the last node has unmapped
          it. A node that is killed lets go of nothing, so on macOS and
          Linux each one is noted in `/tmp/chrysalisp_shm_<name>` with the
          pid of its maker, and the host program run as `chrysalisp
          -shm_sweep` lets go of those of the dead. `stop.sh` runs it.

        * `pii_host`: What the host program is, the text `cpu abi os`, as
          `arm64 ARM64 Darwin`, from what its compiler was told. `(cpu)`,
          `(abi)` and `(os)` are its three words. It is the host's own, on
          the emulator the boot image is VP64 and this is still the
          machine's. There were three files, `cpu`, `abi` and `os`, that the
          `Makefile` wrote and these read, they are gone. A fourth word says
          how new the host is, each call after the first set raising it by
          one: 2 `pii_kill`, 3 `pii_tick`, 4 `pii_rename`, 5 `pii_fsync`, 6
          `pii_post` and `pii_events`, 7 `host_audio_voice` and the audio
          table as it is, 8 the buffers of a pixel shader, 9
          `host_gpu_batch`, 10 `pii_ahead`. The kernel keeps it as it boots, and
          `(host-new? n)` asks it, so an older host is never called past
          the end of its table.

        * `pii_chmod`: Set the mode of a file, who may read, write and run
          it. On Windows only the owner's write bit counts: read only or
          not. Used by `sync`, a script sent is one that can be run.

        * `pii_flush_icache` (or `pii_clear_icache`): Ensure instruction cache
          coherency after writing/modifying code in memory.

        * `pii_dirlist`: List directory contents.

        * `pii_remove`: Remove a file or recursively a directory.

        * `pii_seek`: Seek within a file.

        * `pii_random`: Get cryptographically secure random bytes.

        * `pii_sleep`: Sleep for a specified number of microseconds, or till
          a thread of the host posts, whichever is first: the kernel sleeps
          here when it has nothing to run, and a post wakes it at once.

        * `pii_post`, `pii_events`: what the host's own threads have to say
          to the tasks of the node, `src/host/events.h`. The host can not
          interrupt a task, it has no way into the VP but the calls it is
          made, so a thread with something to say, a fence passed, a pair
          built, posts a mailbox id of this node and a value to a ring,
          `pii_post`, from any thread, -1 if the ring is full. The kernel
          takes what is in the ring each round of its loop, `pii_events`,
          as many as it asks into a buffer of two longs each, and mails
          each value to its mailbox, which the task waiting there reads as
          any mail. With the sleep above, it is as near an interrupt from
          the host as there is, and a job the host does for a task is said
          done without the task asking again and again. `(pii-post mbox
          value)` posts from a task.

2. **`host_gui_funcs` (GUI Layer):**

    * The specific implementation is chosen at compile time based on the `GUI`
      make variable, which sets the `_HOST_GUI` preprocessor define.

    * With no `GUI=` given the driver is `sdl3` if SDL3 is on the machine,
      else `sdl`.

    * `_HOST_GUI = 0` (`GUI=sdl`): Uses `src/host/gui_sdl.cpp`.
      This relies on the SDL2 library for windowing, event handling, and 2D
      rendering.

    * `_HOST_GUI = 1` (`GUI=fb`): Uses `src/host/gui_fb.c`. This is for direct
      Linux Framebuffer access, along with direct `/dev/tty` for keyboard and
      `/dev/input/mice` for mouse.

    * `_HOST_GUI = 2` (`GUI=raw`): Uses `src/host/gui_raw.cpp`. The drawing is
      done by the driver itself into a pixel buffer, and SDL2 is used only for
      the window, the events, and to show the buffer.

    * `_HOST_GUI = 3` (`GUI=sdl3`): Uses `src/host/gui_sdl3.cpp`. The GUI on
      SDL3, with SDL's GPU renderer for the 2D drawing. It is the one driver
      that can draw a shader on the GPU, see the shader calls below, for
      which it needs SDL 3.4 or later, on an older SDL3 it is built without.
      It runs on a desktop or, with no desktop, on the bare display of a
      Linux machine.

    * `_HOST_GUI = 4` (`GUI=raw3`): The raw driver, `src/host/gui_raw.cpp`,
      with SDL3 for the window and events in place of SDL2.

    * SDL2 and SDL3 give their calls the same names, so one program can not
      link both. `GUI=sdl` and `GUI=raw` are SDL2 programs, `GUI=sdl3` and
      `GUI=raw3` are SDL3 programs, each with the audio driver that goes with
      it.

    * Common functions provided by these drivers (interfacing with
      `service/gui/composite.vp` and `gui/ctx/*`):

        * `host_gui_init`: Initialize the GUI system (e.g., create window,
          renderer). Takes desired dimensions and flags.

        * `host_gui_deinit`: Shut down the GUI system.

        * `host_gui_box`: Draw an outline rectangle.

        * `host_gui_filled_box`: Draw a filled rectangle.

        * `host_gui_blit`: Copy/blend a texture (source drawable) to the
          screen/backbuffer. Handles transparency and color modulation based on
          texture mode.

        * `host_gui_set_clip`: Set the clipping rectangle for drawing
          operations.

        * `host_gui_set_color`: Set the current drawing color (RGBA).

        * `host_gui_set_texture_color`: Set the color modulation for a texture
          (used in glyph rendering).

        * `host_gui_destroy_texture`: Free a texture.

        * `host_gui_create_texture`: Create a texture from pixel data. Handles
          different modes (e.g., alpha-only for glyphs vs. full ARGB).

        * `host_gui_begin_composite`: (SDL) Sets render target to backbuffer.
          (FB/Raw) Might be a no-op.

        * `host_gui_end_composite`: (SDL) Resets render target. (FB/Raw) Might
          be a no-op.

        * `host_gui_flush`: Copies the relevant portion of the backbuffer to
          the visible screen.

        * `host_gui_resize`: Handles window resize events.

        * `host_gui_poll_event`: Polls for host system events (keyboard,
          mouse, window) and gives each as a `host_gui_event`, the one
          record every driver fills, see `src/host/gui_event.h` and
          `sys/pii/lisp.inc`. A pen or a finger is a pointer event of it,
          with an id, a kind, its buttons, each a bit of its own, and how
          hard it is pressed, its down and up when it touches and lifts,
          there can be many at once; the sdl3 driver gives them, see
          [`whiteboard.md`](whiteboard.md).

        * `host_gui_clip_put`, `host_gui_clip_get`, `host_gui_clip_free`: Put
          text on the host clipboard, get the text that is on it, and free
          what a get returned.

    * Two calls for a texture of the GPU. A driver that has none has them
      all the same, and answers 0. Only the sdl3 driver has, see
      [`docs/ai_digest/shader_language.md`](shader_language.md).

        * `host_gui_target_texture`: A texture of a width and height that
          the GPU driver can draw triangles into, and that blits as any
          other does. What it holds is not set till it is drawn into. It
          is lent to the GPU driver, below, by its handle: a handle that
          is not of one of these, or of one that has gone, is refused.

        * `host_gui_read_texture`: Read a texture back as 32 bit ARGB pixels,
          premultiplied, into memory of the width, height and stride given.
          Returns 1 if it could.

      One draw into such a texture is on the go at a time, and a draw
      waits for the GPU to be done with any other texture's, unless that
      was handed over only a moment ago: the GUI is drawn by the same GPU,
      which can not be stopped part way through a draw, so on a slow one
      draws that pile up stop the desktop. A texture that is refused has
      the next turn.

3. **`host_audio_funcs` (Audio Layer):**

    * The implementation is chosen by `_HOST_AUDIO`, which follows the GUI
      driver. `_HOST_AUDIO = 0` uses `src/host/audio_sdl.cpp`, on SDL2.
      `_HOST_AUDIO = 1` uses `src/host/audio_sdl3.cpp`, on SDL3. Neither needs a
      mixer library. `_HOST_AUDIO = 2` uses `src/host/audio_alsa.cpp`, on ALSA,
      for the frame buffer GUI, which has no SDL under it. A build with no audio
      driver has no table, and the audio service does not start.

    * The mixing is in `src/host/mixer.h`, which has no SDL in it, nor any other
      library. Sounds are held as float stereo at 44.1kHz, 64 play at once, and
      the mix is limited, not clipped. All that a sound is told as it is
      started, where in it to begin, how long to last, its envelope, how late,
      how loud, its side and its pitch, is done here to the sample,
      `docs/lisp/audio.md`. A driver on top of it does three things. It opens a
      device and, when the device wants more, calls `mixer_mix`. It reads a
      sound file into float stereo for `mixer_add`. And it holds a lock of its
      own round every call to the mixer. The SDL3 driver is those three and
      little else, and the SDL2 driver the same without a microphone.

    * A wav file is read by `src/host/wav.h`, which has no library in it
      either. PCM of 8, 16, 24 and 32 bits and 32 bit float, any number of
      channels, any rate, into the float stereo the mixer wants. The ALSA
      driver is 350 lines, `mixer.h`, `mic.h`, `aec.h`, `wav.h`, a thread
      that feeds the device and a lock, and it carries the microphone and
      echo canceller too. It is what a driver for a machine with no host
      under it would look like.

    * The mixing is on a thread of the host, the one the device calls on,
      and not a ChrysaLisp task. Tasks are co-operative, a task runs when
      the ones before it let go, and a sound device that is not fed in time
      is heard. A task that asked to be woken every 5ms on a node that was
      also shading tiles of the raymarch shader was up to 44ms late on an
      Apple M4 Max and 171ms late on a Raspberry Pi 4. A mixer that was a
      task would have to keep that much sound queued ahead, which is that
      much delay on every sound effect, and a task that held its node for a
      second would still break it.

    * Functions include:

        * `host_audio_init`: Initializes the audio system
          and opens the device.

        * `host_audio_deinit`: Shuts down the audio system.

        * `host_audio_add_sfx`: Loads a sound effect (currently only `.wav`)
          and returns a handle.

        * `host_audio_voice`: What is asked of a voice, a `MixerAsk` of
          `mixer.h`: play, hold, change, release or stop, the voice named by
          who asks. No answer but that it was whole.

        * `host_audio_remove_sfx`: Frees a loaded sound effect.

4. **`host_gpu_funcs` (GPU Compute):**

    * `src/host/gpu_sdl3.cpp`, in a host whose GUI driver is SDL3, `GUI=sdl3`.
      Any node of such a host has it, a desktop or not; 0 if SDL3 was not
      found as the host started. Its Lisp is `lib/gpu/compute.inc`, by one
      VP function, `sys/gpu/lisp_call`, `(gpu-call op ...)`, which makes the
      call on the kernel task's stack.

    * The device is made the first time it is wanted, with no window. SDL
      makes none till its video is up: a desktop has it up, a node with none
      has it up with no window, Cocoa as an app in the background on a Mac,
      which Metal wants, and the offscreen driver elsewhere. The GUI driver
      draws with the same device, `host_gpu_device()`, so a buffer and a
      texture are of one device, and a node that is to be a desktop starts
      its GUI before it is given work.

    * Work goes on the device's one queue in the order it is given: a
      write, a dispatch and a read of what it wrote follow one another with
      no wait between. A dispatch and a read give a ticket, polled.

    * On Vulkan each dispatch begins with a copy of its own, 4 bytes to a
      buffer nothing reads. The Raspberry Pi's driver, v3dv, has a queue of
      the hardware for kernels and another for copies, and has a kernel
      wait for the copies only when one is before it in the same command
      buffer: the barrier a command buffer ends with is not kept for the
      next that is submitted. A kernel given straight after a write could
      so run first, on what the buffer held before, when other programs
      kept the copies waiting. Its own copy has it wait for every copy
      before it, 70us a dispatch on a Pi 4. `V3D_DEBUG=sync` has that
      driver make every job wait for all before it, to tell such a fault
      from another. It is Mesa's issue 16937, with a program of 130 lines
      that shows it, one turn in sixteen wrong with four at once: when a
      Mesa with it fixed is what a Pi has, `order_copy` of
      `src/host/gpu_sdl3.cpp` can go.

    * Functions:

        * `host_gpu_format`: the language it takes, `+gpu_code`, none if no GPU.

        * `host_gpu_buffer_create`, `host_gpu_buffer_destroy`: a buffer of
          so many bytes a kernel reads and writes, and with a second arg
          that is not 0 one a pixel shader reads too, of a host of 8.

        * `host_gpu_buffer_write`: bytes into a buffer at an offset, queued.

        * `host_gpu_buffer_read`: bytes of a buffer at an offset, a ticket.

        * `host_gpu_done`: 1 if a ticket's work is over.

        * `host_gpu_notify`: a mailbox of this node told by a post,
          `pii_post`, when what a handle is of is over, by its kind,
          `+gpu_tell`: a ticket's work, a kernel built, or the pair that
          kept the last draw from being drawn, built. A ticket's fence is waited for by a
          thread of its own; a draw
          into the GUI driver's texture, whose fence the driver keeps for
          its own turns, has an empty command buffer given after it on the
          same queue, and that one's fence waited for and let go of by the
          thread; a kernel or a pair is posted by the thread that builds
          it, an atomic exchange of who is to be told so the builder or the
          asker posts, never both. 0 if it can not be: a draw that was kept
          by the GUI's texture, not by a pair. `(gpu-notify)`, which
          `(gpu-wait)`, `(gpu-dispatch)` and the GPU child's draws wait on.

        * `host_gpu_take`: a ticket let go of, waited for if not over, and
          what a read read copied out, to a str, a vector of numbers, or a
          place in the block of a buf, shared memory, `(gpu-read)`.

        * `host_gpu_kernel_create`, `host_gpu_kernel_destroy`: a kernel of
          MSL text or a SPIR-V module, its function `kernel_main`, and its
          layout, six numbers of 32 bits: how many buffers it reads, how many
          it reads and writes, 1 if it has a block of uniforms, and its
          threads x y z. It is built on a thread of its own, as a shader is.

        * `host_gpu_dispatch`: a kernel run over groups of its threads, with
          its buffers and uniforms. A ticket, 0 while the kernel is still
          being built, -1 if it did not build. The groups are three numbers
          of 32 bits by a pointer: a host call takes at most six args.

        * `host_gpu_batch`: a list of kernels, each with its buffers and
          uniforms after it, `+gpu_batched` of `sys/gpu/struct.inc`, run one
          after another and given to the GPU in one command buffer with one
          fence. A ticket of them all, 0 while any is still being built and
          none of them run, -1 if one can not be.

        * `host_gpu_pair_create`, `host_gpu_pair_destroy`: a vertex shader
          and a pixel shader that draw triangles, from the code of the two
          stages and a layout, a byte each: how many attrs a vertex has,
          the cull, how many floats each attr is, how many pictures the
          pixel shader reads, how many of the attrs, the last, are an
          instance's, two bytes of a bit for each picture read filtered, and
          how many buffers the pixel shader reads. Built on a thread, as a
          kernel is. With `+gpu_way_flat` over the cull the
          pair is flat: no depth buffer, a sample a pixel, and what it draws is put where
          it goes, not over what is there. A frame that is all a pixel
          shader is drawn with one. With `+gpu_way_exact` it has its depth,
          and is a sample a pixel put where it goes, for a colour that is a
          number. A frame is all of such pairs or has none; an older host
          draws it as any other.

        * `host_gpu_mesh_create`, `host_gpu_mesh_destroy`: the vertices of a
          mesh, kept on the GPU as floats, given as doubles.

        * `host_gpu_picture_create`, `host_gpu_picture_destroy`: a picture a
          pixel shader reads from, a copy of pixels of 32 bits.

        * `host_gpu_target_create`, `host_gpu_target_destroy`: a target of
          a width and height to draw into, with its depth buffer, and 4
          samples a pixel where the device has that.

        * `host_gpu_draw`: a frame of triangles drawn into a target,
          cleared first. The frame is a count, then for each thing drawn
          its pair, its mesh, the lengths of the blocks of the two shaders'
          inputs, the blocks, its pictures and then its buffers. Into a target of this
          driver's it gives a ticket, and a take has the pixels drawn. Or,
          told so, into a texture of the GUI driver's, by its handle, on a
          host whose GUI draws with this device: the frame is drawn where
          it is shown, nothing is read back, and its ticket has no pixels,
          `host_gpu_done` of it says when the GPU is over the draw, asked of
          the GUI driver, whose texture and fence it is, and
          `host_gpu_notify` tells. 0 is nothing
          drawn, a pair is still being built or the GUI's texture is not
          yet to be drawn into, and -1 a frame that can not be. A frame of
          flat pairs can be drawn the rows y to y1 of it only, the last two
          args, the rest of the target left as it was: a GPU can not be
          stopped part way through a draw, and the GUI is drawn by the same
          one, so a frame that takes a slow GPU long is given to it some
          rows at a time, and the GUI has its turn between.

    * Resources are where SDL has them for compute: MSL `[[buffer]]` is the
      uniform block first, then the buffers read, then those written;
      SPIR-V has the buffers read in set 0, those written in set 1, and the
      uniforms in set 2.

## Bootstrapping, Emulation, and the Install Process

ChrysaLisp has a clever bootstrapping mechanism that can involve a VP64
bytecode interpreter.

**`main.cpp` (The Host Program Entry Point):**

1. **Argument Parsing:**

    * It expects the path to a ChrysaLisp boot image as `argv[1]`.

    * It checks for an `-e` flag among the arguments.

2. **`-e` Flag (Emulator Mode):**

    * If `-e` is present, `run_emu` is set to `true`.

    * Crucially, `argv[1]` (the boot image path) is **overridden** to
      `obj/vp64/VP64/sys/boot_image`. This specific boot image is compiled for
      the `vp64` target (i.e., it's VP64 bytecode).

3. **Loading the Boot Image:**

    * `pii_open` opens the boot image file.

    * `pii_mmap` maps the file's content into memory.

4. **Execution Path Decision:**

    * **If `run_emu` is `true`:**

        * A new stack for the VP64 interpreter is allocated (`pii_mmap`).

        * The `vp64()` function (defined in `src/host/vp64.cpp`) is called. It's
          passed:

            * The memory address of the loaded VP64 boot image (`data`).

            * The newly allocated stack.

            * The original `argv` (with the potentially modified boot image
              path).

            * The host's tables, `host_os_funcs` to `host_gpu_funcs`.

        * `vp64()` then interprets the VP64 bytecode instructions from the
          boot image. When the bytecode executes a `call_abi` instruction
          (written `vp-call-abi` in VP), the interpreter uses the passed-in
          host function tables to call the appropriate native C/C++
          function.

    * **If `run_emu` is `false` (Native Mode):**

        * The loaded boot image (which must be native code for the host
          CPU/ABI) is made executable using `pii_mprotect(..., mmap_exec)`
          and `pii_flush_icache`.

        * The `main.cpp` then calls directly into the ChrysaLisp
          `sys/load/init` function within the boot image. The entry point
          address is hardcoded or read from a fixed offset in the boot image
          header (specifically, `data[5]` which is `fn_header_entry` if `data`
          is `uint16_t*`).

        * The `sys/load/init` function receives `argv` and the host function
          tables as arguments.

**The `vp64()` Interpreter (`src/host/vp64.cpp`):**

* This is a C++ function that implements a simple interpreter loop for VP64
  bytecode.

* It maintains a set of 16 virtual registers (`regs[16]`) and a program
  counter (`pc`).

* It fetches opcodes (which are `int16_t`), decodes them, and executes the
  corresponding operation on the virtual registers or memory (which is the
  host's memory space).

* The `call_abi` opcode (`vp-call-abi` in VP) is special: it looks up a
  function pointer in the host's tables, the one the VP code took it from
  and calls it, marshalling arguments from the virtual registers and
  placing the return value back into a virtual register.

**Install Process (`make install`):**

* The `Makefile`'s `install` target is: `clean hostenv host inst`.

* The `inst` target rule is: `./run_tui.sh -n 0 -i -e -f`.

* Let's break down the `run_tui.sh -n 0 -i -e -f` command:

    * `run_tui.sh`: This script (and on Windows `run_tui.bat`)
      launches the first node of a network, which starts the rest, fully
      connected and sized to the machine unless told otherwise.

    * `-i`: This tells `run_tui.sh` to set the initial script for the primary
      node (CPU 0) to `apps/tui/install.lisp` instead of the default
      `apps/tui/tui.lisp`.

    * `-e`: This is the crucial part for installation. It tells `main.cpp`
      (via `run_tui.sh` which passes arguments through) to use the emulator
      mode.

    * `-f`: Runs the primary node in the foreground.

* **Bootstrapping Sequence for Installation:**

    * `make install` triggers `run_tui.sh -e ... -i ...`.

    * `run_tui.sh` launches one `chrysalisp` (or `chrysalisp.exe`), and
      that node starts one more for each of the machine's other cores.

    * Each `chrysalisp` instance, due to the `-e` flag, loads
      `obj/vp64/VP64/sys/boot_image` and starts the `vp64()` interpreter.

    * The primary node's `vp64()` interpreter, after initializing, receives
      the `-run apps/tui/install.lisp` argument.

    * The Lisp environment within the emulated primary node then executes
      `apps/tui/install.lisp`.

    * `apps/tui/install.lisp` likely contains commands such as `(make all
      platforms boot)` or similar, which compiles all ChrysaLisp source code
      into *native* object files (`obj/$(CPU)/$(ABI)/...`) and creates
      native boot images.

* **Outcome:** The initial build and "installation" (compilation of the entire
  system into native code) of ChrysaLisp is performed by running the Lisp
  `make` command *inside the VP64 emulated environment*. After this,
  subsequent runs (without `-e`) can use the newly built native boot images.

## Run Scripts and Network Topologies

There are two launch scripts, `run.sh` for a desktop and `run_tui.sh` for a
terminal, and `run.bat` and `run_tui.bat` on Windows. They share `funcs.sh`,
and on Windows `launch.bat`.

The Windows launch is batch files alone. A node that starts more nodes
leaves their process numbers in a note, `/tmp/chrysalisp_<pid>.session`, on
every system, and the first node of a Windows launch says its own number in
a note the script names, so `launch.bat` finds the nodes of its session by
reading files, sees if one is up with `tasklist` and stops it with
`taskkill`, as `funcs.sh` does with `kill`. There were PowerShell scripts
for this, which found a node's children by asking Windows for each one's
parent. A script typed at a PowerShell prompt is refused by the execution
policy of a Windows desktop as it comes, where the same script run from a
batch file is not, so they worked only from the `.bat` files; they are gone.
All of the launch, the member and the install has been run under Wine's
`cmd`.

**A launch script starts one node.** It starts the first node, with no
links, and gives it a line of Lisp to run:

```code
./obj/$CPU/$ABI/$OS/chrysalisp obj/$CPU/$ABI/sys/boot_image $emu -run
	"(progn (node-net :ring 8) (import {service/gui/app.lisp}))"
```

A session can keep to itself, `./run.sh -a`, alone: its Net service does
not join the mesh by itself, as one does, `docs/intro/mesh.md`. It is told
as the user is, `*env_node_solo*`, and tells the nodes it starts. A run of
the tests is one, and so is each session a `rack` run starts.

A session can be some user's, `./run.sh -u name`, and not whoever last
signed on to the machine, the file `usr/current`. The first node is told
who in the form it runs, `*env_node_user*` in the environment all the
tasks of a node share, `usr/env.inc` looks there first, and `(node-start)`
tells each node it starts the same, as the first thing it runs. So two
sessions on one machine can be two users at once. A desktop of such a
session does not ask who, the login window is not shown. It is not
security, a node can read any user's folder.

A node takes three options itself, the kernel reads them: `-run`, a file
or a form to run, `-l`, the name of a shared memory link, and `-sid`, a
system id to have in place of the one the host has for the machine, up to
16 characters. Nodes given the same are a system of their own.

That node starts the others. `(node-net shape [cnt fronts kind script])` in
`sys/lisp.inc` works out the links of the shape, `(node-shape)`, makes a
name for each link, ???-???, six random base-36 characters about a dash,
starts each other node with the names of its links, `(node-start)` and the
host's `pii_spawn`, opens its own, and waits till the nodes are seen. Then
the script it was given is run. The other desktops of `-g` are the first of
the nodes it starts, nodes that run the GUI service.

There were launch scripts for each shape, `run_ring.sh`, `run_mesh.sh` and
the rest, twenty one files that worked out the same links in bash and again
in PowerShell. They are gone, the shapes are written once.

**Shapes:**

* `full`, the default: every node linked to every other. No more than 32.

* `ring`: node `n` to `n+1`, the last to the first.

* `star`: every node to node 0.

* `tree`: node `n` to the one above, `(n-1)/2`, a binary tree.

* `mesh`: `cnt` by `cnt`, each node to the next along and the next down,
  wrapping at the edges, four links a node.

* `cube`: `cnt` by `cnt` by `cnt`, the same in three dimensions, six links
  a node.

No more than 64 nodes. With no count, or 0, the shape is sized to the
machine, the largest with no more than a node for each processor.

**Arguments:**

* `-n <count>`: Number of nodes, the width of a mesh or a cube, 0 to size
  to the machine, the default.

* `-t <shape>`: `full`, `ring`, `star`, `tree`, `mesh` or `cube`.

* `-g <count>`: Number of desktops.

* `-s <script>`: The script the first node runs.

* `-e`: Run in emulator mode (passes `-e` to `chrysalisp`, and a
  node passes it on to those it starts).

* `-f`: Run the primary node in the foreground.

* `-i`: Run `apps/tui/install.lisp` on the primary node.

## Stop Scripts

* **A session stops itself.** The shell launch scripts keep the pid of the
  node they start. A node that starts more nodes, `(node-net)` or
  `(node-spawn)`, gives their links names of its own and leaves their pids
  and link names in
  `/tmp/chrysalisp_<pid>.session`. A session lives while it has a front, a
  way in, a terminal or a desktop. When the last front has gone the script,
  or a watch it leaves behind, stops the rest of the nodes and removes their
  link and session files. So two sessions on one machine do not meet, and
  stopping one leaves the other alone.

* **A desktop is a node.** There is one host program, `chrysalisp`, and
  every node is it. A node has a GUI and audio if the host found them as it
  started, SDL3 say, and a desktop is a node that runs the GUI service.
  `(node-spawn num kind script)` starts nodes, `:gui`, `:gui_hidden` (a
  desktop whose window is never seen, `-hidden`) or `:tui`, and gives each a
  script to run. `nodes -g 1` starts a desktop, on a terminal's network as
  well, and `nodes -t 1` adds a node with no front. A node exits when its
  GUI quits.

* **`stop.sh`:** Uses `killall chrysalisp -KILL` to forcefully terminate
  all ChrysaLisp node processes, whoever started
  them. It also removes link and session files from `/tmp/`. It is for when
  a session has not stopped itself.

* **`stop.bat`:** Uses `taskkill /IM chrysalisp.exe /F`.

These scripts provide a simple way to clean up all running ChrysaLisp
processes.

## Makefile Overview (`Makefile`)

* **Variables:**

    * `OS`, `CPU`, `ABI`: Determined by `uname` (or hardcoded for Windows in
      scripts).

    * `GUI`: Set externally, `make GUI=sdl` say. One of `sdl3`, `sdl`,
      `raw3`, `raw`, `fb` and `none`. Not given, it is `sdl3` if
      `pkg-config` knows of SDL3 or there is an `sdl3_prefix` file, else
      `sdl` if `sdl2-config` is there, else `none`, a host with no GUI and
      no audio, which needs no library to build or to run.

    * `HOST_GUI`: Preprocessor define set from `$(GUI)`, 0 for `sdl`, 1 for
      `fb`, 2 for `raw`, 3 for `sdl3`, 4 for `raw3`, and not defined for
      `none`.

    * `HOST_AUDIO`: Preprocessor define, 0 for the SDL2 driver, 1 for the SDL3
      driver, 2 for the ALSA driver. It follows the GUI driver, `GUI=fb` has the
      ALSA driver if `pkg-config` knows of ALSA, and none if it does not.

    * `SDL3_PREFIX`: The folder SDL3 is installed in, for a machine where
      `pkg-config` does not know of it, one built from source say. It is
      kept in the file `sdl3_prefix`, so it need be given only once.

* **Targets:**

    * `all`: Default, builds `hostenv` and `host`.

    * `host`: Builds the host program, `obj/$(CPU)/$(ABI)/$(OS)/chrysalisp`.

    * `hostenv`: Says which GUI driver is being built and makes the object
      directories. It removes the `cpu`, `os` and `abi` files an older
      build left, the host program now says what it is, `pii_host`.

    * `install`: Runs `clean`, `hostenv`, `host`, then `inst`. The `inst`
      rule executes `./run_tui.sh -n 0 -i -e -f`, performing the initial
      system compilation using the emulator as described above.

    * `snapshot`: Creates `snapshot.zip` containing the VP64 boot image and
      the pre-built Windows host program, `chrysalisp.exe`, for distribution.

    * `clean`: Removes all `obj` directories and unpacks `snapshot.zip` (to
      restore pre-built binaries and the VP64 boot image).

* **Compilation & Linking:**

    * Each GUI driver has an object folder of its own, so a change of `GUI=`
      builds that driver and links the host again, and a change back does
      not build it all a second time.

    * SDL2 builds take their flags from `sdl2-config`, and link SDL2. SDL3
      builds take theirs from `pkg-config sdl3`, or from `SDL3_PREFIX`, and do
      not link SDL3: the host loads it as it starts, `src/host/sdl3_load.h`, the
      one it was built with first, then the one the system finds by name, or
      only the one `CL_SDL3` names. Every call the drivers make of SDL3 is a
      pointer it finds. With no SDL3 the host runs on, with no GUI and no audio
      tables, as a terminal's node. `GUI=fb` links no SDL.

    * The `_HOST_GUI` and `_HOST_AUDIO` defines are passed to the compiler
      to select the correct host driver code.

* **Dependency Management:** `-include $(OBJ_FILES:.o=.d)` includes
  auto-generated dependency files.

This detailed host setup allows ChrysaLisp to be both bootstrapped on new
platforms using its own VP64 interpreter and then run natively for
performance, while providing a flexible way to interface with diverse host
system capabilities.
