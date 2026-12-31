# The ChrysaLisp Distributed Pipe System and Build Commands

ChrysaLisp features a powerful command-line environment that extends the
familiar concept of Unix-like pipes into a distributed computing paradigm.
This allows for complex data processing and system building tasks to be
orchestrated across multiple VP (Virtual Processor) nodes in a network. This
document explores the core concepts, key components, options processing, and
provides detailed examples using the `grep`, `forward`, and `make` commands.

## Core Concepts

1. **Individual Command Applications:**

    * Most command-line tools in ChrysaLisp are implemented as Lisp scripts
      (e.g., `cmd/grep.lisp`, `cmd/make.lisp`).

    * They typically follow the standard model of reading from standard input
      (stdin), writing to standard output (stdout), and writing errors to
      standard error (stderr).

    * They accept command-line arguments, which are parsed using a common
      options processing library.

    * When a command application is invoked, it runs as a ChrysaLisp task.

2. **Piping (`|` or `!`):**

    * Like Unix shells, ChrysaLisp allows the stdout of one command to be
      "piped" to the stdin of another. For example: `cat file.txt | grep
      "pattern" | sort`.

    * This creates a pipeline where data flows sequentially through a series
      of processing stages.

    * The `|` is the ditrubuted operator, `!` is the pining operator.

```image
docs/diagrams/pipe_line.cwb
```

3. **Distribution:**

    * **Pipeline Distribution:** Each command in a pipeline can potentially
      run as a separate task on a *different VP node* in the ChrysaLisp
      network. The system handles the transparent routing of data
      (stdout/stdin) between these distributed tasks.

    * **Task Distribution within Commands:** Some commands, particularly those
      designed for parallel processing (like `make` or `grep` in certain
      modes), can themselves spawn multiple worker tasks that may be
      distributed across available nodes to perform sub-operations in
      parallel.

## Key Components of the Pipe System

The distributed pipe functionality is primarily managed by components found in
`lib/task/pipe.inc` and `lib/task/cmd.inc`.

1. **`pipe-split cmdline_string -> ((mode cmd) ...)`** (from
   `lib/task/pipe.inc`):

    * This crucial Lisp function is responsible for parsing a raw command-line
      string into a list of command segments, each with its mode (run or pin).

    * It correctly handles quoted arguments, ensuring that pipe symbols (`|`)
      or other special characters within quotes are treated as part of an
      argument and not as pipeline separators.

    * For example, `pipe-split "grep -e \"hello | world\" file.txt | sort"`
      produces `((4 "grep -e \"hello | world\" file.txt") (4 "sort"))`, with
      the mode 4 for run and 3 for pin.

2. **The `Pipe` Lisp Class** (from `lib/task/pipe.inc`):

    * This class is the Lisp-level abstraction for creating and managing a
      single, potentially distributed, pipeline.

    * **Constructor `(Pipe cmdline_string [&optional
      user_select_mailboxes])`:**

        * Takes the full command line string (e.g., "cmd1 | cmd2").

        * Uses `pipe-split` to break it into individual commands.

        * For each command segment:

            * It constructs the path to the command's Lisp script (e.g.,
              "cmd/cmd1.lisp").

            * It calls `(open-pipe list_of_command_scripts)`, which launches
              each command as a new ChrysaLisp task. These tasks can be
              scheduled on any available node. `open-pipe` returns a list of
              `net_id`s, which are the *stdin* mailboxes for each launched
              command task.

            * **Wiring the Pipeline:** This is the most complex part. The
              constructor then iterates *backwards* through the launched
              tasks. For each task `N` and `N-1`:

                * It sends an initialization message to task `N`. This
                  message tells task `N` what mailbox to use for its stdout
                  (which will be the stdin mailbox of task `N+1`, or a final
                  output mailbox for the last command) and what mailbox to
                  use for its stderr.

                * Task `N` acknowledges this setup by sending its *actual*
                  stdout mailbox ID back.

                * This acknowledged stdout ID of task `N` is then used as the
                  target stdout for task `N-1`. This process effectively
                  connects `stdout` of task `N-1` to `stdin` of task `N`.

            * The `Pipe` object keeps track of the stderr streams of all
              commands in the pipeline and the final stdout stream of the
              last command.

    * **Methods:**

        * `:poll()`: Checks if there's any output available from any of the
          stderr streams or the final stdout stream, or from any
          `user_select_mailboxes`.

        * `:read()`: Reads available data from the pipeline (either an error
          message from a command's stderr or data from the final stdout).
          Returns `:t` if a user-supplied mailbox (from `user_select`) has
          data. Returns `:nil` if the pipe is closed.

        * `:write(string_data)`: Writes `string_data` to the stdin of the
          *first* command in the pipeline.

        * `:close()`: Initiates a graceful shutdown of the pipeline, waiting
          for the stdout and stderr streams to stop, with no time limit.

        A `Pipe` that is let go of without `:close()` ends its stdin and
        waits, with no time limit, for what the commands say to stop. That
        is at once for commands that end when their stdin does. For one
        that will not end, `:close()` or `:abort()` it, or the task waits
        for ever. If the output function throws, `pipe-run` aborts its pipe
        and throws the error on.

3. **`pipe-run cmdline_string [&optional output_function]`** (from
   `lib/task/pipe.inc`):

    * A convenience wrapper that creates a `Pipe` instance for the given
      `cmdline_string`, reads all data from its final stdout until the pipe
      closes, and calls `output_function` (defaulting to `print`) for each
      chunk of data received.

4. **`pipe-farm jobs_list [&optional retry_timeout]`** (from
   `lib/task/cmd.inc`):

    * **Purpose:** To execute a list of *independent* command-line jobs in
      parallel, distributing them across available nodes using a farm of
      worker tasks. This is different from the `Pipe` class, which manages a
      *sequential* flow of data through stages.

    * **Worker Task:** It uses a generic worker script, `lib/task/cmd.lisp`.

    * **Operation:**

        * It creates a `Jobs` object, `lib/task/jobs.inc`, with a herd
          size, so its workers are a `Local` farm, on the nodes of this
          machine.

        * The jobs library launches instances of `lib/task/cmd.lisp` on
          those nodes, and sends each a command string from the queue. The
          message starts with a unique key and a reply mailbox.

        * The `lib/task/cmd.lisp` worker executes the received command
          (using `pipe-run` internally, so each job can itself be a
          pipeline), captures its stdout/stderr, prefixes it with the key,
          and sends it back.

        * `pipe-farm` collects these results.

        * It includes fault tolerance: if a worker task becomes unresponsive
          (detected by a timer and the farm's `:refresh` mechanism), its job
          is requeued by the `destroy` callback and reassigned.

    * This is ideal for batch processing tasks that can run independently,
      like compiling multiple files or searching multiple files.

5. **`lib/task/cmd.lisp` (Generic Command Worker):**

    * The worker script launched by `pipe-farm` and potentially by other
      task-spawning mechanisms.

    * It waits for a message containing a command string, a reply key, and a
      reply mailbox.

    * It executes the command string using `(pipe-run command_string
      output_to_string_stream_lambda)`.

    * It captures all output (stdout and stderr from `pipe-run` if it errors)
      into a string.

    * It writes the `reply_key` at the front of the output, as one long,
      raw, then the captured output string.

    * It sends the combined string back to the specified reply mailbox.

    * It has an inactivity timeout; if it doesn't receive a job for a
      period, it exits.

## Options Processing (`lib/task/options.inc`)

ChrysaLisp command-line applications use a standardized library for parsing
options.

* **`optlist_definition`:** Each command defines a list that specifies its
  valid options. An entry in this list typically looks like:

    * `'( (list_of_aliases) handler_or_help_string )`

    * Example: `'( (("-h" "--help") "This help text.") (("-f" "--file")
      handle_file_option_func) )`

* **`options stdio_obj optlist_definition -> list_of_non_option_args | :nil`:**

    * This is the main parsing function.

    * It takes the application's `:stdio` object (to get command-line
      arguments via `stdio-get-args`) and its `optlist_definition`.

    * It uses `options-split` (which respects quoted arguments) to tokenize
      the raw argument string.

    * It iterates through the tokenized arguments:

        * If an argument starts with `-`, it's treated as an option.

        * `options-find` is used to look up the option in the
          `optlist_definition`. If not found, it typically defaults to
          looking for `-h`.

        * If the handler part of the found option entry is a string, it's
          printed as help text (using `options-print`), and parsing usually
          stops (returning `:nil`).

        * If the handler is a Lisp function, that function is called with the
          remaining arguments and the option string itself. The handler
          function is responsible for consuming any values associated with
          the option (e.g., the filename for `-o <filename>`) from the
          remaining arguments list and must return the updated list of
          remaining arguments.

    * Arguments not starting with `-` are collected as non-option arguments
      (e.g., file paths).

    * It returns the list of collected non-option arguments, or `:nil` if
      help was displayed or a parsing error occurred.

## Detailed Command Examples

1. **`grep` (`cmd/grep.lisp`)**

    * **Purpose:** Searches for patterns in text.

    * **Options Processing:** Defines an extensive `usage` list for options
      like `-e pattern`, `-f` (file mode), `-w` (whole words), `-x` (regexp
      mode), `-c` (coded pattern), `-m` (markdown mode), `-i`, `-v`, `-n`,
      `-k`, `-C num` and `-o`. The `-h` entry is the help string, printed
      by `options`; each other entry of the `usage` list names the variable
      it sets with `opt-str`, `opt-flag` or `opt-num` of
      `lib/task/options.inc`: `pattern`, `opt_f`, `opt_x` and the rest.

    * **Core Logic:**

        * Uses `(query pattern opt_w opt_x opt_i :t)` to get the pattern
          compiled, for lines.

        * `grep-blocks`: Reads a file 128KB of whole lines at a time,
          `read-lines`, and searches each as one text, `lines-matching`.
          The way of a file, but for `-m`, `-v` and `-C`, which look at
          every line.

        * `grep-stream`: Reads stdin line by line, so each is said as it
          comes, applies `(match? line meta)`, the line lowered with `-i`,
          and prints matching lines. Handles `-m` (markdown mode) by skipping "```"
          code blocks.

        * `grep-file`: If a match is found in a file, prints the filename
          and stops for that file. Also handles `-m`.

    * **Distribution:**

        * If `-f` (file mode) is used with multiple files, `grep` uses
          `pipe-farm`. It constructs new `grep` command lines for each input
          file (e.g., `grep -c -f -e <coded_pattern> <filepath>`) and passes
          these to `pipe-farm`. The `-c` flag ensures the pattern is passed
          in an encoded way to the worker `grep` instances. Each worker
          `grep` then runs in file mode on its assigned file and prints the
          filename if it matches. The main `grep` collects these filenames.

        * If not in `-f` mode, it processes files sequentially or stdin
          directly.

2. **`forward` (`cmd/forward.lisp`)**

    * **Purpose:** Scans Lisp source files for forward references to
      functions or macros.

    * **Options Processing:** Has a simple `usage` list, primarily for `-h`.

    * **Core Logic (`work` function):**

        * Performs a two-pass scan of a single Lisp file.

        * Pass 1: Reads the file as a parsed tree, `(tree-read)`, so what is
          in a comment or a string is not looked at, and collects all
          `(defun ...)` and `(defmacro ...)` definitions into `defs_map`
          (name -> line number) and every other use of a name into a list of
          uses, each with its line, the definition it is in and whether it
          heads its form.

        * Pass 2: Iterates through the uses. For each used name, if it's in
          `defs_map`, a use above its definition line and heading its form
          prints a forward reference warning, and a function in its own
          definition is told it "calls itself".

    * **Distribution:**

        * If multiple files are specified (or read from stdin), `forward`
          uses `pipe-farm`.

        * It constructs new `forward` command lines, each a batch of up to
          `-j` files, e.g. `forward -j 8 "file1.lisp" "file2.lisp"`, by
          `(farm-files)` of `lib/task/cmd.inc`, as every command with a `-j`
          does. With `-j 0`, the default, it decides, below.

        * Each worker `forward` instance processes its batch of files with
          the `work` function and prints any warnings. The main `forward`
          collects and prints this output.

3. **`make` (`cmd/make.lisp`)**

    * **Purpose:** The primary build tool for ChrysaLisp; compiles VP
      files, creates boot images, generates documentation.

    * **Options Processing:** Defines a `usage` list for targets like
      `all`, `boot`, `platforms`, `docs`, `it` (all-inclusive), `test`.

    * **Core Logic (Dispatch):** The `main` function parses these target
      flags and calls appropriate underlying functions, most of which are
      imported from `lib/asm/asm.inc` (e.g., `make`, `make-all`,
      `remake-all-platforms`) or defined locally (`make-docs`).

    * **Distribution:**

        * **Compilation (`compile` function from `lib/asm/asm.inc`):** The
          core `compile` function (called by various `make` targets) uses a
          `Local` farm (very similar to `pipe-farm`) to distribute the
          compilation of individual `.vp` files across available nodes.
          Worker tasks for compilation are instances of `lib/asm/asm.lisp`.

        * **Documentation Generation (`make-docs` subcommand):**

            * The `make-docs` function within `cmd/make.lisp` itself uses
              `pipe-farm` to execute other command-line tools (like `grep
              -h`, `cat -h`, etc.) with the `-h` option to capture their
              help output for inclusion in the [`commands.md`](../reference/commands.md) documentation.

            * The scanning of source files for doc strings is done by the
              `docs` command over all the files, which farms
              the work with `(farm-files)`, a batch for each node.

        * **Cross-Platform Builds (`make-platforms`, etc.):** These
          functions iterate through supported CPU/ABI combinations and
          invoke the single-platform build functions, effectively
          distributing the build process for different targets if the
          underlying `compile` uses the farm for each.

## Advanced Distribution Concepts

* **Layered Distribution:** ChrysaLisp demonstrates multiple layers of
  distribution:

    * **Pipeline Stages:** The `Pipe` class can distribute stages of a `cmd1
      | cmd2` pipeline to different nodes.

    * **Independent Job Farming:** `pipe-farm` (and the `Local` farm used by
      `compile`) distributes a set of independent jobs (command executions
      or file compilations) to a pool of worker tasks running on various
      nodes.

    * **Internal Task Spawning by Commands:** A command executed as part of
      a pipeline or by `pipe-farm` can *itself* be a complex application
      that spawns its own worker tasks for internal parallelism (e.g., a
      hypothetical parallel sorting command).

* **Network Transparency:** The underlying messaging system (`:sys_mail`) and
  task management (`:sys_task`, `open-task`) abstract away the network
  details, allowing tasks to communicate via `net_id`s regardless of their
  physical location on the VP network.

* **`Local` / `Farm` Classes:** These Lisp-level classes (from
  `lib/task/local.inc` or `lib/task/farm.inc`) provide a convenient
  abstraction for managing a pool of worker tasks, including launching,
  monitoring (via timestamps and `:refresh`), and restarting them.

## Error Handling and Robustness

* **`Pipe` Class:** If a command in the pipeline fails to launch during
  `Pipe` construction, it attempts to send abort signals to already launched
  commands. The `Pipe`'s `:read` method can detect when a stream component
  (stderr/stdout) has closed, allowing the controlling application to react.

* **A command that can not start:** There are two ways. A command with
  no file is found by the `Pipe` before anything is started, and the `Pipe`
  is `:nil`, "Pipe Error !" in a terminal. A command whose file is there
  and throws as it loads is another matter: its task has no `main`, so it
  never calls `(create-stdio)`, and the `Pipe` would wait for ever to hear
  it was up. So a command is started as a form, not as its file,
  `(import-cmd "cmd/name.lisp")`, a macro of `class/lisp/root.inc` that is
  a `(catch)` round the `(import)`. If the load throws, the
  handler, in the command's own task, takes its stdio from the pipe as its
  `main` would have, writes the error to its stderr, and the task goes. The
  terminal that ran it shows why, and gets its prompt back.

* **A command that never gives way:** An abort is a signal to the kernel of
  the command's node, and a kernel runs when its tasks let it. A command
  that works and never calls `(task-slice)`, reads, writes or sleeps lets
  nothing else on its node run, the abort with the rest. It can not be
  stopped from outside, that is what cooperative means. A long loop in a
  command calls `(task-slice)`.

* **`pipe-farm` / `Local` Farm:** The `destroy` callback (which requeues
  jobs) and the `:refresh` method (which detects timeouts and triggers
  restarts) provide a degree_ of fault tolerance for worker tasks.

* **`lib/task/cmd.lisp` (Worker):** Uses `(catch ...)` around `pipe-run` to
  capture errors from the executed command and send them back as part of the
  result string. It also has an inactivity timeout to self-terminate if
  orphaned.

* **Individual Commands:** Often print error messages to stderr or return
  specific exit codes/statuses, which can be captured if they are run within
  a `pipe-run` managed by `lib/task/cmd.lisp`.

## Conclusion

The ChrysaLisp distributed pipe system, coupled with its command-line
applications and options processing, provides a remarkably flexible and
powerful environment for both interactive use and complex, automated system
building tasks. The ability to seamlessly distribute pipeline stages or
parallelize independent jobs across a network, combined with robust options
parsing and fault-tolerant farm management, makes it a sophisticated
platform. Commands like `grep`, `forward`, and especially `make` serve as
excellent examples of how these distributed capabilities are leveraged to
perform significant work efficiently.
