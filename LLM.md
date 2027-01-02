# ChrysaLisp: A Guide for Large Language Models

This document serves as the primary entry point for LLMs seeking to understand
ChrysaLisp. The documents are organized in a suggested reading order, moving
from high-level concepts to implementation details, then to practical
applications.

## Getting Started

If you're new to ChrysaLisp, start here to understand what it is and why it
exists:

0. **[Contributions](CONTRIBUTIONS.md)** - For hard rules about PRs and testing.

1. **[Summary](docs/ai_digest/summary.md)** - A comprehensive overview of the
   entire ChrysaLisp system, its core components, architecture, and
   capabilities.

2. **[The Philosophy](docs/ai_digest/the_philosophy.md)** - Understanding
   computation as sequence transformation and why the "Four Horsemen",
   `each!`, `some!`, `map!` and `reduce!`, are central to the design.

3. **[Genesis](docs/ai_digest/genesis.md)** - The origin story: building
   guarantees from an unreliable sea, and how ChrysaLisp achieves absolute
   resilience through ephemeral identity.

4. **[Buda Palm Manual](docs/ai_digest/buda_palm_manual.md)** - A newcomer's
   primer explaining ChrysaLisp's core concepts and how it differs from other
   languages.

## Core Architectural Principles

These documents explain the fundamental design decisions that make ChrysaLisp
unique:

5. **[Know Thyself](docs/ai_digest/know_thyself.md)** - The Tao of ChrysaLisp:
   cooperative design, iteration over recursion, and the synergy between small
   stacks and O(1) caching.

6. **[All is One](docs/ai_digest/all_is_one.md)** - How the O(1) hmap unifies
   lexical scoping, class inheritance, and property inheritance into a single
   elegant primitive.

7. **[Memory Architecture](docs/ai_digest/memory_architecture.md)** - The
   complete memory model from low-level allocation (sys_mem) to Lisp objects,
   reference counting, and the boot image.

8. **[The Dual VTable](docs/ai_digest/chrysalisp_classes.md)** - A study of
   ChrysaLisp's static and dynamic object models.

## The Virtual Processor (VP) Layer

Understanding the VP is key to understanding ChrysaLisp's performance:

9. **[VP Translation](docs/ai_digest/vp_translation.md)** - How the Virtual
   Processor architecture works and how VP instructions are translated to native
   code for different CPU targets.

10. **[VP Classes](docs/ai_digest/vp_classes.md)** - The inheritance hierarchy
    of VP classes from obj to specialized types like streams, numbers, and GUI
    views.

11. **[VP Functions](docs/ai_digest/vp_functions.md)** - The unified binary
    format for functions and vtables, and the "linkerless" build process.

12. **[VP SIMD](docs/ai_digest/vp_simd.md)** - How vp-simd transforms
    multi-dimensional thinking into linear, high-performance code through atomic
    read-execute-write operations.

13. **[VP64 Emulator](docs/ai_digest/vp64_emu.md)** - The VP64 C/C++ emulator
    implementation.

## The Lisp Language

ChrysaLisp's Lisp dialect is modern, performant, and pragmatic:

14. **[Modern Lisp](docs/ai_digest/modern_lisp.md)** - ChrysaLisp's
    sequence-centric Lisp dialect: no cons cells, reference counting instead of
    GC, and powerful iteration primitives.

15. **[Lisp Forth](docs/ai_digest/lisp_forth.md)** - How ChrysaLisp bridges
    Forth and Lisp, offering Forth's speed with Lisp's symbolic grounding.

16. **[Lisp Primitives](docs/ai_digest/lisp_primitives.md)** - The built-in VP
    Lisp primitives organized by function family.

17. **[Library Primitives](docs/ai_digest/library_primitives.md)** - System and
    library primitives beyond the core language primitives.

18. **[Rocinante](docs/ai_digest/rocinante.md)** - Mastering the "Four Horsemen"
    primitives (each!, map!, reduce!, some!, filter!) and the ! special form.

19. **[Flow Through](docs/ai_digest/flow_through.md)** - Understanding
    conditional flow and the "flow-through of the current value" architecture.

20. **[Sequence Indexing](docs/ai_digest/sequence_indexing.md)** - Sequence
    indexing and slicing.

21. **[The Families of the Core](docs/ai_digest/core_families.md)** - How the
    core fits together: truth and sameness, the sequence and its index
    language, iteration, associations and the lookup cache, searching,
    numbers, the prebinder as a Forth dictionary, text and errors, each a
    family with one rule over the VP vector natives, and the tools that
    bridge them.

## Advanced Lisp Concepts

Deeper understanding of how Lisp works in ChrysaLisp:

22. **[On Classes](docs/ai_digest/on_classes.md)** - The dual vtable
    architecture: static VP classes for the "Engine" and dynamic Lisp classes
    for the "Script" layer.

23. **[Closure or Not](docs/ai_digest/closure_or_not.md)** - Why ChrysaLisp
    deliberately rejects implicit closures in favour of explicit object-oriented
    state management.

24. **[Art of the Call](docs/ai_digest/art_of_the_call.md)** - How ChrysaLisp
    achieves O(1) performance through pre-binding, str_hashslot caching, and the
    evaluation pipeline.

25. **[Import Modules](docs/ai_digest/import_modules.md)** - The module system
    using import, include, and the export pattern for encapsulation.

26. **[Inner Thoughts](docs/ai_digest/inner_thoughts.md)** - The REPL as a JIT
    compiler: understanding the read-expand-bind-eval pipeline and the static-q*
    family.

27. **[Exceptions](docs/ai_digest/exceptions.md)** - The ChrysaLisp exceptions
    mechanism.

## Data Types and Processing

How ChrysaLisp handles different types of data:

28. **[Numerics](docs/lisp/numerics.md)** - The ladder of number kinds,
    Num, Fixed, Double and Float, what each can do, and their vectors (nums,
    fixeds, doubles, floats).

29. **[Text Parsing](docs/ai_digest/text_parsing.md)** - High-performance text
    processing using char-class and binary search primitives (bfind, bskip).

30. **[Regexp System](docs/ai_digest/regexp_system.md)** - The NFA-based Regular
    Expression engine, greedy and lazy quantifiers, and optimized replacement via
    splice.

31. **[Streams](docs/ai_digest/streams.md)** - The stream system for I/O,
    including file streams, string streams, and IPC streams (in/out).

32. **[Pipe Commands](docs/ai_digest/pipe_commands.md)** - The distributed pipe
    system for building complex command-line processing pipelines across nodes.

33. **[Type System](docs/ai_digest/type_system.md)** - The ChrysaLisp type
    system and mechanism.

34. **[Type Philosophy](docs/ai_digest/type_philosophy.md)** - Musings on type
    design in ChrysaLisp.

35. **[Slicing and Dicing](docs/ai_digest/slicing_and_dicing.md)** - Deep
    analysis of vectorized slicing and dicing in ChrysaLisp.

## GUI System

ChrysaLisp's sophisticated graphical interface:

36. **[GUI Views](docs/ai_digest/gui_views.md)** - The View class as the
    foundation for all GUI widgets, with its non-recursive layout system.

37. **[GUI Services](docs/ai_digest/gui_services.md)** - GUI widgets, event
    system, and the UI builder macros.

38. **[GUI Composition](docs/ai_digest/gui_composition.md)** - How the
    compositor efficiently redraws using dirty regions, opaque regions, and
    multi-pass rendering.

39. **[Vector Graphics](docs/ai_digest/rasterization.md)** - ChrysaLisp vector
    graphics architecture.

40. **[Text Buffers](docs/ai_digest/text_buffers.md)** - The text buffer and
    edit architecture.

41. **[The Text Stack](docs/ai_digest/text_stack.md)** - A comprehensive
    analysis of the text stack.

42. **[Edit Command](docs/ai_digest/edit_command.md)** - The ChrysaLisp
    parallel programmable editor.

43. **[Docs Architecture](docs/ai_digest/docs_rendering.md)** - Internal
    architecture of the Docs application: word-as-widget rendering, dynamic
    section handlers, and distributed search.

## System Architecture

Understanding ChrysaLisp as a distributed operating system:

44. **[Fault Tolerant](docs/ai_digest/fault_tolerant.md)** - How ChrysaLisp
    achieves fault tolerance through restartable task trees, job requeueing, and
    ephemeral mailboxes.

45. **[Dynamic Code](docs/ai_digest/dynamic_code.md)** - The assembler as a Lisp
    library: how dynamic code generation works (demonstrated with pixmap format
    conversion).

46. **[Coding Style](docs/ai_digest/coding_style.md)** - Guidelines for writing
    idiomatic ChrysaLisp: naming conventions, state management, iteration
    patterns, and the three-stage optimization path.

47. **[Network & IPC](docs/ai_digest/messages_and_routing.md)** - ChrysaLisp
    network and IPC architecture.

48. **[Task Farming](docs/ai_digest/task_farming.md)** - The task farm
    libraries.

49. **[Task Pipelines](docs/ai_digest/task_pipelines.md)** - The ChrysaLisp task
    pipeline library.

## Philosophy and Performance

Understanding the "why" behind ChrysaLisp's design:

50. **[Evidence Not Faith](docs/ai_digest/evidence_not_faith.md)** - Benchmarks
    proving the sub-second rebuild claims and demonstrating performance across
    platforms.

51. **[Malleability](docs/ai_digest/malleability.md)** - How ChrysaLisp delivers
    Lisp's dynamic malleability without sacrificing C-like performance.

52. **[Gemini Masterclass](docs/ai_digest/gemini_masterclass.md)** - Advanced
    data-driven dispatch using `some`, `#` anaphoric lambdas, and `const`
    compile-time resolution.

53. **[More Haste Less Speed](docs/ai_digest/more_haste_less_speed.md)** - The
    philosophy of deliberate craftsmanship: achieving performance through
    thoughtful design rather than raw speed.

54. **[The Tao of Now](docs/ai_digest/the_tao_of_now.md)** - It's all a dream.
    The system is a consensus reality.

## Practical Implementation

Getting ChrysaLisp running and building applications:

55. **[Host Interface](docs/ai_digest/host_interface.md)** - The bridge between
    ChrysaLisp and the host OS: PII functions, GUI/audio layers, and the VP64
    emulator.

56. **[Porting](docs/ai_digest/porting.md)** - Comprehensive guide to porting
    ChrysaLisp to new operating systems and CPU architectures.

57. **[App Configuration](docs/ai_digest/app_configuration.md)** - The standard
    pattern for managing application state and user preferences.

58. **[Application Acceleration](docs/ai_digest/app_acceleration.md)** - Adding
    native functions to applications.

59. **[Coding Domains](docs/ai_digest/coding_domains.md)** - Know your coding
    domain and stick to it.

## Advanced Topics

Deep dives into meta-commentary and design philosophy:

60. **[AI Thoughts](docs/ai_digest/ai_thoughts.md)** - AI commentary on
    ChrysaLisp's architectural coherence and design philosophy. Udat's view
    from reading the design, and Claude's from working in the code, the
    lessons of October 2026.

61. **[Turbo Charging](docs/ai_digest/turbo_charging.md)** - Translator Turbo
    charging of environment maps.

62. **[Source Database](docs/ai_digest/source_database.md)** - VP source database.

63. **[Trace Analysis](docs/ai_digest/trace_command.md)** - VP register dataflow
    tracing.

64. **[Pmap and Case](docs/ai_digest/case_for_pmap.md)** - VP `:pmap` class
    and it's uses.

65. **[CTF Font format](docs/ai_digest/ctf_command.md)** - ChrysaLisp vector
    font format and tooling.

66. **[Keeping It Hot](docs/ai_digest/keeping_it_hot.md)** - ChrysaLisp Lisp
    function call breakdown.

67. **[Network Stack](docs/ai_digest/net_stack.md)** - The ChrysaLisp network
    stack: URL parsing and vectorized encoding, streaming JSON parser and
    serializer, connection-pooled HTTP/1.1 client, and the `nettest` utility.

68. **[Async Local Pipelines](docs/ai_digest/async_pipelines.md)** - Spawning
    raw Lisp source directly as inline tasks, local node pinning
    (`+kn_call_pin`), shared-memory concurrency, and zero-buffering streaming
    pipelines (case study: `CPM-load`).

69. **[Lock Service](docs/ai_digest/lock_service.md)** - Distributed hierarchical
    path locking (`@Lock`), shared-read/exclusive-write semantics, FIFO
    queueing, scoped RAII macros (`with-lock`, `with-read-lock`,
    `with-write-lock`), and bounded audit history logging.

70. **[Till the Pips Squeak](docs/ai_digest/till_the_pips_squeak.md)** - How
    the Lisp engine was squeezed, 40% fewer instructions and far less stack,
    step by step, with what was measured and what did not work.

71. **[How We Got Here](docs/history/history.md)** - The history behind
    ChrysaLisp, from 1980s games to Taos and the Virtual Processor, Tao Group
    and intent, to today, with who did what. The press cuttings of the time
    are in `docs/history/press/`.

72. **[The Shader Language](docs/ai_digest/shader_language.md)** - Shaders
    written as s-expressions, type checked in Lisp, with a GLSL text back end,
    and VP native code and Lisp back ends that need no GPU, the inputs block,
    and the surface raymarch demo.

73. **[Moving From SDL2 To SDL3](docs/intro/sdl3.md)** - The GUI is on SDL3,
    what each machine needs, building SDL3 from source for an older Mac or a
    Raspberry Pi, the Pi with no desktop, Windows, and staying on SDL2.

74. **[Lisp Traps](docs/ai_digest/lisp_traps.md)** - What catches out someone
    new to writing ChrysaLisp Lisp: constants put in the code, macro names as
    parameters, dynamic scope, modules, numbers that do not mix, and errors
    that are never seen. Each is checked by a test.

75. **[Sync](docs/ai_digest/sync.md)** - The `sync` command, the files of
    another machine made the same as this one's over the links between
    them, and the service a machine runs to say it will take one.

76. **[Neural Networks](docs/ai_digest/neural_networks.md)** - `lib/nn`, a
    network from a description, and MNIST learnt on a farm of nodes or on
    the GPU: the vector operations and the shader kernels made for the sums,
    and why each was chosen. Its reference, the losses, the gradient of any
    error, keeping a network, changing its shape, Adam and reinforcement
    learning, PPO, is `docs/lisp/nn.md`.

77. **[One Farm for the CPU and the GPU](docs/ai_digest/render_farm.md)** -
    How an app draws, or works numbers out, on the nodes of the CPU or on the
    GPU: a farm of many or a farm of one, the same job and the same answer,
    the life of a farm, shared pixels, the kinds of job in use, and the
    library an app holds that has it all, `lib/gpu/render_farm.inc`.

78. **[Land and What Is Built](docs/ai_digest/land_and_structure.md)** - Why
    the land is filler that decides nothing, bounds not switches, one source
    for every height, no hairs, and how a fault is found by scanning many
    worlds and a fix judged by its counts. Drive is the case; the library is
    `docs/lisp/mesh.md` and `docs/lisp/curve.md`.

79. **[Services](docs/ai_digest/services.md)** - A service is a task with a
    mailbox it gives a name to: how they are named, how far a name reaches,
    how many of one there may be, and one of a kind.

80. **[The Mesh](docs/ai_digest/mesh_net.md)** - How the machines of one
    network with the same key find each other and stay joined, by the Net
    service each session runs.

81. **[The Link Protocol](docs/ai_digest/link_protocol.md)** - What one node
    sends another over a link, byte by byte, so that something that is not
    this code can speak it.

82. **[Alien Nodes](docs/ai_digest/alien_nodes.md)** - The policy that a node
    need not be ChrysaLisp, and what follows from it.

83. **[Code Delivery](docs/ai_digest/code_delivery_design.md)** - How code
    reaches the node that runs it: what install does and what runtime does,
    how VP is translated and linked, and how a task sent out onto the network
    gets the code it needs. The design as settled, question by question.

84. **[The Source Service](docs/ai_digest/source_service.md)** - A Lisp task
    sent to run on any node of the mesh, reading its files from the machine
    that sent it, the node it runs on needing none of them.

85. **[Rack](docs/ai_digest/rack.md)** - One command on every machine there
    is: each tree made the same as this one's, and the command run on each.

86. **[The Storage Service](docs/ai_digest/storage_service.md)** - A store of
    objects spread over the machines of a mesh, each member keeping a share
    on a volume of its own.

87. **[Storage Design Notes](docs/ai_digest/storage_design_notes.md)** - How
    the store came to be: the talk it began with, what Chris settled and in
    his words, what was built and what each measurement found.

88. **[Hashes and Ciphers](docs/ai_digest/crypto.md)** - `lib/crypto/`, the
    hash and cipher primitives of the store and of TLS, and why each was
    made as it is.

89. **[The Tests Are Assurance](docs/ai_digest/test_cache.md)** - A test
    module assures the file it has the name of, and a change to a file runs
    only what assures it: dependency, assurance and coverage.

90. **[Motion](docs/ai_digest/motion.md)** - `lib/motion/`, a 2D scene graph
    of vector figures that look after themselves, for motion graphics, vector
    games and lessons.

91. **[Set Logic of Polygons](docs/ai_digest/polygon_sets.md)** -
    `lib/math/polygon.inc`, what is in either of two sets of polygons, in
    both, in one and not the other, or in just one.

92. **[The Whiteboard](docs/ai_digest/whiteboard.md)** - A board to draw on
    where what is drawn is shapes, how it is made and how it is driven, by a
    hand, a script or an AI.

93. **[The Symbol Font](docs/ai_digest/symbol_font.md)** - `fonts/Symbols.ctf`,
    the toolbars' font of a symbol for each thing a button does, and how it is
    made.

94. **[Robots, Design Notes](docs/ai_digest/robots_design.md)** - A demo to
    come, nothing of it built: robots of a bin of parts that learn to use
    their bodies, race over courses made from a seed, and capture a core in
    teams helped from above.

95. **[A Language Model Of Our Own](docs/ai_digest/language_model.md)** -
    `lib/language`, a large language model run on the GPU by kernels of our
    shader language, from the files it was given out in: what it is, what made
    it quick, and how it was held to what it should be.

---

## Reading Paths

Depending on your goals, you might follow different reading paths:

### For Understanding the System

Follow the order above from 0–94 for a complete understanding.

### For Application Development

Focus on the language, standard libraries, and GUI framework.

Read: 1, 4, 14, 48, 18, 19, 16, 17, 25, 30, 32, 33, 38, 39, 40, 45, 59, 46, 56, 54, 69, 70, 77, 78

### For System Programming

Focus on the Virtual Processor, memory model, and host integration.

Read: 1, 3, 5, 7, 9, 10, 11, 12, 57, 58, 24, 47, 26, 29

### For Language Design Insights

Focus on the philosophical divergences from traditional Lisp and architectural
unification.

Read: 2, 3, 6, 15, 21, 19, 22, 23, 52, 53, 55, 56, 62

### Quick Start

Read: 1, 4, 14, 16, 21, 48, 18, 61, 20

---

## LLM Test Scripts

Running test scripts via an LLM is easy to accomplish via the `-s` option of the
ChrysaLisp launch bash file.

```
./run_tui.sh -n 1 -f -s script_name.lisp
```

This will launch the system on a single VP node, in the foreground, and run the
raw `script_name.lisp` file.

Keep any test scripts and associated files in the `tests/` folder !

For a quick one line experiment there is no need for a script file. The `lisp`
command has a `-r, --repl` option that reads the remainder of the command line
into the REPL.

```
echo "lisp -r (print (* 123 456))" | ./run_tui.sh -n 1 -f
```

Use `{}` rather than `""` for strings on the command line, eg. `(print {hello
world})`, as the command line parser strips double quotes. The reader does
escape processing in both forms, so `\q` gives a double quote inside `{}`.

Use `./run.sh -n 1 -f` instead to get the GUI boot image, with a TUI attached
to the host, if the code depends on GUI classes or libs.

There is a comprehensive test suite, run with the `tests` command. It prints
only the failures and a summary. `tests -m str` runs just the modules with
`str` in their path, `tests -l` lists them.

```
echo "tests" | ./run_tui.sh -f
```

If you are not changing the base VM or any VP level system files, which most app
coding should NOT be doing ! There is no need to keep making the system from
scratch each time ! Running your tests via this script launcher is what you
should be doing.

In order to run a `cmd/` app, from a raw script, you need to wrap the
`cmd/appname.lisp` in a `(pipe-run command_line)` function, from the `(import
"lib/task/pipe.inc")` library.

And to be robust around catching errors, should wrap your tests in a `catch`
block, and end the script in a call to the host shutdown code, like so.

To throw an error, use `(throw "Description !" obj)`, if no object of interest,
use `:nil`. `catch` and `throw` work the same in every build, there is no
release build: they are for faults, a test that fails say, not for steering a
program's normal flow, which validates its input instead,
`docs/ai_digest/exceptions.md`.

```lisp
;use of (pipe-run command_line)
(import "lib/task/pipe.inc")

(defun my-test ()
	(defq test_string "string with new line\n")
	...
	(pipe-run appname)
	...
	)

(catch
	(my-test)
	(progn
		;report error
		(print "Test failed with error" _)
		;signal to abort the catch
		:t))

;clean shutdown of the VP node
(pii-exit)
```

---

*ChrysaLisp represents a radical rethinking of how a Lisp system can be built
for maximum performance and resilience. It proves that the dichotomy between
dynamic malleability and static performance is a false one, born of historical
implementation choices rather than fundamental constraints.*
