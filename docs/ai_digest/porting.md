# ChrysaLisp Porting Guide

**Version 1.0**

**Date: May 14, 2025**

## 1. Introduction

This guide provides a comprehensive overview of the process for porting
ChrysaLisp to new host operating systems, CPU architectures, and adapting to
different C/C++ compiler ABIs. ChrysaLisp's design, centered around a Virtual
Processor (VP) and a Platform Interface Implementation (PII), facilitates
portability.

**Scope:**

* Porting the host bootstrap environment (OS interaction, GUI/Audio
  abstraction).

* Creating a new VP-to-native code translator for a new CPU target.

* Considerations for different C/C++ compiler ABIs on the host.

**Porting Philosophy:**

ChrysaLisp aims for a high degree of hardware independence through its
Virtual Processor. The core of the system is written in VP assembly or Lisp
that compiles to VP. Porting primarily involves:

1. Implementing a PII layer that maps ChrysaLisp's required host OS
   interactions to the new target's system calls.

2. If targeting a new native CPU, creating a new VP instruction translator.

**Phased Approach:**

This guide recommends a phased approach for bringing up ChrysaLisp on a new,
unsupported platform:

1. **Phase 1: Host OS & ABI Porting for VP64 Emulator:**

    * Focus on getting the C++ bootstrap (`src/host/main.cpp`) to compile and
      run on the new host OS and C/C++ ABI.

    * Implement the PII layer for core OS functionalities.

    * Initially, target the existing VP64 emulator (`src/host/vp64.cpp`).
      This allows testing the PII, host build system, and basic ChrysaLisp
      functionality without needing a full native code translator.

    * Optionally, implement PII for GUI and Audio if these are desired and
      will use different underlying libraries on the new host.

2. **Phase 2: Native CPU Target Porting (if applicable):**

    * If the new platform has a CPU architecture not yet supported by a
      native translator, this phase involves creating a new VP instruction
      translator in `lib/trans/`.

This document will detail the steps and considerations for each phase.

```image
docs/diagrams/porting_phases.cwb
```

**Prerequisites:**

* Familiarity with the ChrysaLisp architecture (refer to
  [`memory_architecture.md`](memory_architecture.md), [`vp_translation.md`](vp_translation.md), [`host_os.md`](../reference/vp_classes/host_os.md), [`host_gui.md`](../reference/vp_classes/host_gui.md),
  [`host_audio.md`](../reference/vp_classes/host_audio.md)).

* Proficiency in C/C++ for the bootstrap and PII layer.

* Proficiency in VP assembly for the translator, and Lisp for the build
  system.

* A suitable C/C++ cross-compiler and development environment for the target
  platform.

* Access to the target hardware or a reliable emulator for testing.

---

## 2. Phase 1: Host OS & ABI Porting (for VP64 Emulator)

The goal of this phase is to run the ChrysaLisp system using the VP64
emulator on the new host OS. This means the ChrysaLisp Lisp code and VP
assembly will be interpreted by the emulator, but the emulator itself and
its interactions with the OS (file system, memory mapping, console I/O, GUI,
audio) must be native to the new host.

### 2.1. Understanding the Host Bootstrap and PII

* **`src/host/main.cpp`:** This is the main entry point when ChrysaLisp
  starts. It's a C++ program responsible for:

    * Loading the ChrysaLisp `boot_image` (which contains pre-compiled VP
      code).

    * Setting up the initial environment for the VP.

    * Passing tables of host function pointers (PII) to the ChrysaLisp
      system. These allow the VP code (and Lisp running on the VP) to
      interact with the host OS.

* **Platform Interface Implementation (PII):**

    * Located in `src/host/pii_*.cpp` files (e.g., `pii_linux.cpp`,
      `pii_darwin.cpp`).

    * Defines functions that implement the `host_os_funcs`, `host_gui_funcs`,
      and `host_audio_funcs` arrays.

    * `host_os_funcs`: Core OS services like file I/O, memory mapping, time,
      process exit (see [`host_os.md`](../reference/vp_classes/host_os.md)
      and the `src/host/pii_*.cpp` files).

    * `host_gui_funcs`: GUI operations like window creation, drawing
      primitives, event polling (see [`host_gui.md`](../reference/vp_classes/host_gui.md),
      `service/gui/class.inc`).

    * `host_audio_funcs`: Audio operations like init, play, stop (see
      [`host_audio.md`](../reference/vp_classes/host_audio.md), `service/audio/class.inc`).

### 2.2. Makefile Adaptations (`Makefile`)

The root `Makefile` needs to be modified (`Makefile.mingw` for Windows):

1. **OS and CPU Detection:**

    * Update the sections that detect `OS` (e.g., `uname`) and `CPU` (`uname
      -m`) to recognize your new target.

    * Define a new `ABI` symbol if necessary (e.g., `WIN64ARM` or use
      existing `ARM64` if the C/C++ ABI aligns with an existing ARM64 target
      like Linux/Arm64, though specific Windows calling conventions will
      still need care).

2. **Compiler and Linker Flags:**

    * Add new `CFLAGS` and `CPPFLAGS` specific to your target's cross-
      compiler. This includes:

        * `-D_HOST_GUI=<value>`: Set to the appropriate value if you're
          porting/using a specific GUI backend (0 for SDL, 1 for FB, 2 for
          RAW as per `gui_fb.c` and `gui_raw.cpp`). If no GUI, this might be
          undefined or a new value.

        * `-D_HOST_AUDIO=<value>`: Similar to `_HOST_GUI` for audio.

        * Include paths for system headers (e.g., Windows SDK).

        * Library paths and libraries to link against (e.g., core Windows
          libraries, GUI/audio libraries if not SDL).

3. **Object and Executable Paths:**

    * Define rules to place compiled objects in a new target-specific
      directory, e.g., `obj/$(CPU)/$(ABI)/$(OS)/`.

    * Ensure the host program, `chrysalisp`, is placed correctly. With no
      SDL on the new machine, `GUI=none` builds it with no GUI and no audio,
      which needs no library.

4. **PII Source File Selection:**

    * Ensure the Makefile selects your new PII C++ files (e.g.,
      `pii_myos_myarch.cpp`) for compilation when building for the new
      target.

### 2.3. Implementing PII Functions

This is the most substantial part of Phase 1. You need to create new `.cpp`
files in `src/host/` for your target OS/architecture, or adapt existing ones.

1. **Core OS Functions (`pii_myos_myarch.cpp`):**

    * Implement the functions of the `host_os_funcs` array, as
      `src/host/pii_linux.cpp` etc. do (see
      [`host_os.md`](../reference/vp_classes/host_os.md)). `src/host/pii.h`
      holds the shared structures. Examples:

        * `pii_open`, `pii_close`, `pii_read`, `pii_write`, `pii_seek`,
          `pii_stat`, `pii_remove`, `pii_unlink`, `pii_dirlist`: Use your
          host OS's native file system APIs.

        * `pii_mmap`, `pii_munmap`, `pii_mprotect`: Use host OS memory
          mapping and protection APIs. This is critical for loading and
          executing VP code.

        * `pii_gettime`: Use host OS time functions.

        * The exit slot, first in `host_os_funcs`: the C library's `exit`,
          `(void*)exit` in `src/host/pii_linux.cpp`, so there is nothing to
          write for it.

        * `pii_open_shared`, `pii_close_shared`: For inter-process
          communication via shared memory, if this mechanism is used by link
          drivers on the target (`sys/link/class.inc`).

        * `pii_flush_icache`: Essential for JIT-compiled code; use
          appropriate cache control primitives for the target CPU/OS.

        * `pii_random`, `pii_sleep`.

        * `pii_post`, `pii_events`, the ring of `src/host/events.h`: the
          host file includes it once, after its system headers and their
          defines (on Windows, first, it put mingw's own stdio in the
          program), and its `pii_sleep` returns at once if `ev_any()`, and
          otherwise waits on the ring, `ev_wait`, or on Windows the
          condition variable, so a post wakes a node asleep. It uses
          pthread, or SRWLOCK and CONDITION_VARIABLE on Windows: a new OS
          gives its lock and wait in the same few lines.

        * `pii_host`, its fourth word how new the host is, 6 with the ring.

    * Populate the `host_os_funcs` array with pointers to these
      implementations, in the order of `sys/pii/class.inc`, a new one last.

2. **GUI Functions (`gui_myos_myarch.cpp` - Optional):**

    * If you intend to have a native GUI (not TUI-only):

        * Implement functions declared in `service/gui/class.inc` and exposed
          via `host_gui_funcs` (see [`host_gui.md`](../reference/vp_classes/host_gui.md)).

        * This may involve:

            * Initializing the native graphics system.

            * Window creation and management.

            * Drawing primitives (box, filled_box, blit).

            * Texture management.

            * Event polling, each event given as a `host_gui_event`, the
              one record every driver fills, see `src/host/gui_event.h`
              and `sys/pii/lisp.inc`.

            * Clip rectangle management.

        * You might use a cross-platform library like SDL (compiled for your
          target) or directly use native APIs (e.g., Windows GDI/DirectX,
          Cocoa on macOS, X11 on Linux). The `gui_sdl.cpp`, `gui_fb.c`, and
          `gui_raw.cpp` provide examples of different backend approaches.

    * Populate `host_gui_funcs`. If no GUI, this array might be null or
      point to stub functions.

3. **Audio Functions (`audio_myos_myarch.cpp` - Optional):**

    * Similar to GUI, implement functions for `host_audio_funcs` (see
      [`host_audio.md`](../reference/vp_classes/host_audio.md), `service/audio/class.inc`) using native audio APIs or
      a library.

    * Populate `host_audio_funcs`.

### 2.4. Host C/C++ Compiler ABI Considerations

* The C++ bootstrap (`main.cpp`) and the PII functions you write will be
  compiled by your chosen host C/C++ compiler and will adhere to that
  compiler's ABI for the target platform (e.g., Windows ARM64 AAPCS).

* When VP code calls into the PII (via `vp-call-abi` which eventually
  resolves to a call through the `host_os_funcs` / `host_gui_funcs` /
  `host_audio_funcs` tables), the VP translator (or in this phase, the VP64
  emulator) must set up the call according to this *host C/C++ ABI*.

* A call of the host is the same VP on every platform. Its args are in
  `:r0 :r1 ...` in order, its answer comes back in `:r0`, and every other
  register is kept, as the host methods are declared, and `abi-call-table`
  in `sys/pii/class.inc` makes the call, a
  `vp-call-abi`. Where the ABI is, is the translator's `e_call_abi` routine
  in `lib/trans/<cpu>.vp`: it moves the args to the registers the ABI wants,
  pushes those that do not fit, keeps the registers the ABI trashes round
  the call, and lines the stack up as the ABI wants at the call itself,
  whatever it was: no function, VP or translated, keeps it aligned, the
  VP stack only ever holds whole words. On x86_64 the stack before is
  kept in the temp register of the call, one the ABI keeps, and put back
  after it.

    * For a new OS/ABI on a CPU there is already, add its case to that
      CPU's `e_call_abi`: its arg registers and the registers it trashes,
      as `lib/trans/x86_64.vp` has AMD64 and WIN64, one body, `(x64-body)`,
      built as the two translators `lib/trans/x86_64_amd64` and
      `lib/trans/x86_64_win64`. `lib/trans/vp.inc` binds the translator
      `(trans-name)` names, in `lib/asm/boot_image.inc`: `lib/trans/x86_64_<abi>`
      for x86_64, `lib/trans/<cpu>` for the rest, so a second ABI of
      another CPU needs a case added to `trans-name`.

    * The loader, `sys/load/init`, is called *by* the host, and starts with
      `vp-entry-abi`, the reverse: the translator's `e_entry_abi` moves
      the args from where the ABI has them to `:r0 :r1`, and sets up the VP
      stack if it is not the native one, as ARM64's is not.

    * The VP64 emulator (`src/host/vp64.cpp`) in its `call_abi` opcode
      handler performs the actual marshalling of arguments from VP
      registers to what a C function would expect, based on a generic
      understanding of C calling conventions (likely assuming a System V
      AMD64-like style for its existing targets if not explicitly checking
      `*abi*`). This part of the emulator might need to be made ABI-aware
      if the new target's C ABI is significantly different (e.g., regarding
      stack alignment, shadow space, or many floating-point/vector
      arguments). However, for basic integer/pointer arguments, common ABIs
      often have similarities for the first few arguments passed in
      registers.

### 2.5. Building and Testing the VP64 Emulator

1. **Compile `src/host/main.cpp` and PII files:** Use your cross-compiler
   and the updated Makefile.

2. **VP64 Emulator:** The `src/host/vp64.cpp` provides the VP64 emulator.
   The `main.cpp` will, based on command-line arguments or configuration
   (e.g., the `-e` flag in `run_tui.sh`), decide whether to JIT compile or
   emulate. For Phase 1, you'll force it to use the emulator.

    * The Makefile rule for `chrysalisp` might already have a
      way to build an emulator-only version, or you might need to add a
      compile-time flag (like the `run_emu` global in `main.cpp`).

3. **Obtain a `vp64` Boot Image:**

    * You'll need a `boot_image` compiled for the `vp64` target (i.e.,
      containing VP64 bytecode, not native code for another architecture).
      This is typically generated by `make CPU=vp64 ABI=VP64 boot` using a
      working ChrysaLisp environment on another machine.

4. **Run:**

    * Transfer `chrysalisp`, the `vp64` boot image, and the
      necessary ChrysaLisp directory structure (`cmd/`, `lib/`, `apps/`
      etc.) to your target environment.

    * Attempt to run it: `./chrysalisp obj/vp64/VP64/sys/boot_image -e ...
      [other args]`

5. **Test Basic Functionality:**

    * **Console I/O:** Can the TUI terminal start? Can you type commands?
      (Tests `pii_read`, `pii_write` for console).

    * **File System:** Can commands like `ls` (if ported or a simple `files`
      command) work? Can Lisp load files? (Tests PII file operations).

    * **Lisp REPL:** Start `lisp` and try simple expressions.

    * **GUI/Audio (if PII implemented):** Test basic GUI apps or audio
      playback.

At the end of Phase 1, you should have a ChrysaLisp system running on the
new host OS via the VP64 emulator. This validates your PII layer and host
bootstrap environment.

---

## 3. Phase 2: Native CPU Target Porting

If your target platform's CPU architecture is not one for which ChrysaLisp
already has a native code translator (e.g., x86-64, Arm64, RISC-V 64 as
implied by [`vp_translation.md`](vp_translation.md)), you will need to create one.

This involves writing a translator, in VP, from VP text to the native
machine code of your target CPU. The text is parsed into the translator's
records by `lib/trans/vp_parse.vp`, shared by every translator, and a
translator works on those records.

### 3.1. Understanding VP-to-Native Translation

* **[`vp_translation.md`](vp_translation.md):** This document is key. It describes the VP
  architecture (registers, instruction set), the VP text, its parse and
  the translators.

* **Translator Location:** Translators reside in `lib/trans/` as `.vp`
  files (e.g., `lib/trans/x86_64.vp`, `lib/trans/arm64.vp`). The
  translator is `lib/trans/<cpu>`, or `lib/trans/x86_64_amd64` and
  `lib/trans/x86_64_win64` for x86_64, as `(trans-name)` names it, and is
  built to `obj/<cpu>/<abi>/lib/trans/` under that name.

* **Core Components of a Translator File:**

    * **`(trans-driver)`:** from `lib/trans/trans.inc`, shared by all of
      them: the entry, the parse of the VP text to records by
      `lib/trans/vp_parse.vp`, the passes and the output.

    * **`reg_map`:** the target CPU's number of each VP register, `:r0` to
      `:rsp` then `:d0` to `:d15`, a byte each.

    * **A routine for each VP op:** registered with `(trans-handler 'add-rr
      'e_add_rr)` and so on. It gets its operands in `:r0` to `:r3`, the
      registers already in the CPU's numbers, and writes the native bytes
      with `emit8`, `emit16`, `emit32` or `emit64`.

* **`e_call_abi` routine:** This routine generates the native instruction
  sequence to call external C functions according to the target CPU's
  native C ABI (e.g., Windows on Arm64 AAPCS64). This is different from
  `vp-call` which uses ChrysaLisp's internal VP calling convention.

* **Multi-Pass Translation:** `(trans-driver)` handles this. It's needed to
  resolve forward branches and jumps. The passes repeat, re-emitting code
  and updating label addresses, until no label moves. A branch routine with
  a short and a long form sizes itself by the most it has had to reach, kept
  in its record, `+tri_m`, so it only grows.

### 3.2. Creating `lib/trans/mycpu.vp`

1. **Copy an Existing Translator:** Start by copying the nearest translator
   (e.g., `lib/trans/arm64.vp` if your target is ARM-based, or
   `riscv64.vp` if RISC-V based, or for most load/store CPUs with a link
   register) to `lib/trans/mycpu.vp`, and name its function
   `lib/trans/mycpu`, which `(trans-name)` gives for that CPU.

2. **Define `reg_map`:**

    * Map VP registers (`:r0` - `:r14`, `:rsp`, `:d0` - `:d15`) to the
      register numbers used by your target CPU, minding its ABI's register
      usage (e.g., argument registers, callee-saved, caller-saved, stack
      pointer, link register), and leave the temp registers the routines
      need out of it.

3. **Write the Op Routines:**

    * This is the most intensive part. For *each* VP op in `+vp_emit_ops`
      of `lib/asm/ops.inc` (see [`vp_vm.md`](../vm/vp_vm.md)), write a
      routine and register it with `(trans-handler)`. One with none makes the
      translator fail on any function that uses it.

    * A routine may trash `:r0` to `:r13`, never `:r14`, the state.

    * Write Lisp helpers that build the instruction encodings, as
      `rv64-r` and the rest in `riscv64.vp` do with `trans-emit`: the fixed
      fields are added up when the translator is built, the register and
      constant fields when it runs.

    * Every function a translator's file defines carries its prefix,
      `x64-`, `arm64-`, `rv64-`, `la64-`, `vp64-`, and the shared
      driver's `trans-`. A build worker keeps the functions of one file
      for the files it assembles after it.

    * A constant or an offset may be any 64 bit value: make one that does
      not fit an instruction some other way, a temp register say. Go to
      `h_none` only for what cannot be made, a shift by a constant outside
      0 to 63 or a branch out of reach.

    * Pay close attention to:

        * Instruction variants (e.g., register-register, register-
          immediate).

        * Operand sizes (byte, short, int, long/qword).

        * Sign extension for loads.

        * Addressing modes.

        * Conditional branch logic and offset calculation.

        * Stack operations (`vp-push`, `vp-pop`, `vp-alloc`, `vp-free`)
          must correctly manipulate the native stack pointer according to
          the ABI.

4. **Write `e_call_abi` and `e_entry_abi`:**

    * `e_call_abi` gets the VP call's operands, the target function's
      address and how many arguments there are. It must generate native
      code to:

        * Move arguments from VP registers to the locations specified by
          the target's C ABI (e.g., specific registers for the first N
          arguments, then the stack).

        * Keep the registers the ABI trashes round the call.

        * Align the stack if required by the ABI before the call.

        * Execute the native call instruction (e.g., `BL` on ARM, `CALL` on
          x86).

        * Handle the return value, moving it back to `:r0`, and restore the
          stack.

    * `e_entry_abi` is the reverse, for the loader the host calls.

5. **Stack Frame Setup (`stack-init`):**

    * The `stack-init` routine sets up the initial stack for a new
      task. It typically receives the stack pointer (`s`), the function
      entry point (`f`), and an argument (`x` usually 0). It needs to
      arrange the stack so that when `vp-ret` is eventually executed from
      the task's main function, it returns to a known exit routine. The
      `e_stack_init` routines of `arm64.vp` and `x86_64.vp` are examples.
      The details are architecture-specific.

6. **Save and Load State:**

    * Register routines for `save-state` and `load-state`, which
      push and pop the registers a task keeps besides the VP ones, the link
      register say, and `stack-init` leaves room for them. The task
      switch, `sys/task`, says only `vp-save-state` and `vp-load-state`, the
      same VP on every platform; with no such registers they are `h_nop`,
      as on x86_64 and VP64.

7. **Prepass:**

    * Every translator has a `prepass` routine, run on the parsed records
      before the passes. It may be just a `vp-ret`, as `vp64.vp`'s is.
      riscv64 and la64 use the generic call fusion, `(trans-call-fusion)`;
      arm64 and x86_64 have their own. Any fused op it makes goes in
      `lib/trans/trans_ops.inc`, so it has a number the records can hold.

### 3.3. Boot Image Generation and Testing

1. **Integrate with `cmd/make.lisp`:**

    * Add your new CPU and ABI symbols to the lists of supported platforms
      in `cmd/make.lisp` or `lib/asm/asm.inc` where these are defined (e.g.,
      `+supported_cpu`, `+supported_abi`).

    * Add `lib/trans/mycpu` to `+boot_extras` in
      `lib/asm/boot_image.inc`, so the VP64 boot image in `snapshot.zip`
      carries the translator and `make install` can translate to the new
      CPU. `lib/trans/vp.inc` binds it by `(trans-name)`, and the build counts
      `lib/trans/<cpu>.vp` among what that CPU's code depends on.

2. **Compile VP Code:** Use `make CPU=mycpu ABI=myabi` to compile some
   simple `.vp` files. Examine the generated object files
   (`obj/mycpu/myabi/...`) to ensure the machine code is correct.

3. **Generate Boot Image:** Run `make CPU=mycpu ABI=myabi boot`.

4. **Test on Target:**

    * Load the native `boot_image` using your ported `main.cpp` (which
      should now directly execute the translated native code, not the
      emulator).

    * Start with the TUI environment (`run_tui.sh` equivalent).

    * Test extensively, from basic Lisp operations to complex
      applications.

    * Use a native debugger for `mycpu` to step through generated code if
      issues arise.

---

## 4. Cross-Cutting Concerns

### 4.1. Lisp-Level Configuration

* **`class/lisp/root.inc` (or similar startup file):**

    * `class/lisp/root.inc` has the functions `(os)`, `(cpu)` and `(abi)`,
      which ask the host program what it was built for. `*cpu*` and
      `*abi*` are the build's parameters, defaulting to those functions
      (`compile` in `lib/asm/asm.inc`), so the build takes the new
      platform's names from the host program it is built with.

* **Conditional Code:** Review the Lisp codebase for any sections that are
  conditional on OS, CPU, or ABI, and add cases for your new platform if
  necessary. This is rare in most application-level Lisp code due to the VP
  abstraction but can occur in system libraries.

### 4.2. ChrysaLisp Build System (`cmd/make.lisp`)

As mentioned in 3.3.1, `cmd/make.lisp` needs to be aware of the new
platform:

* It uses the `*cpu*` and `*abi*` Lisp variables to determine output paths
  and bind the correct translator, `lib/trans/<cpu>` from `lib/trans/`, as
  `(trans-name)` names it.

* Ensure the `compile` function in `lib/asm/asm.inc` and the various
  `make-*` functions in `cmd/make.lisp` correctly handle the new platform
  identifiers when constructing paths and invoking the translator.

---

## 5. Testing and Debugging Strategies

* **Incremental Testing:**

    * **Phase 1:** Start by testing individual PII functions with small
      C/C++ test programs on the target host before integrating with the
      full VP64 emulator. Test console I/O, file I/O, memory mapping. Then
      test the VP64 emulator with a very simple "hello world" ChrysaLisp
      program.

    * **Phase 2:** Start by translating and testing very simple VP
      functions (e.g., return a constant). Gradually add more complex
      instructions: arithmetic, memory access, branches, then calls.

* **Disassembler:** Have a reliable disassembler for your target CPU to
  verify the machine code generated by your op routines.

* **Native Debugger:** Use GDB, LLDB, WinDbg, or your target's native
  debugger to:

    * Step through the C++ bootstrap (`main.cpp`) and PII functions.

    * Step through the generated native code from your translator.

* **ChrysaLisp Debug Tools:**

    * The bundle of a file in `obj/vp/`, `obj/vp/<file>`, is the VP text
      of its functions, the instructions the translator was given, to
      compare with what it made of them.

    * The `*build_emit*` flag (see [`vp_assignment.md`](../vm/vp_assignment.md))
      prints the VP text of each function as it is made.

* **VP64 Emulator as a Reference:** If a native translation behaves
  unexpectedly, compare its register states and memory effects with the
  VP64 emulator running the same VP code (requires the PII layer to be
  solid).

* **Small Test Cases:** Create minimal `.vp` files that exercise specific VP
  instructions or sequences to isolate issues in the translator.

---

## Conclusion

Porting ChrysaLisp is a complex task that requires a methodical approach.
By first focusing on the host OS PII layer with the VP64 emulator, potential
issues with basic OS interaction and C/C++ ABI can be resolved.
Subsequently, developing a new native CPU translator involves careful
implementation of its op routines and rigorous testing.

Adherence to ChrysaLisp's internal structures (PII function tables, VP
instruction set, translator framework) and thorough testing are crucial for
a successful port. Referencing existing PII implementations and translator
files for supported platforms will provide valuable guidance.
