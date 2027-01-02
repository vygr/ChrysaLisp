# :host_os

```image
docs/reference/vp_classes/host_os.cwb
```

## Lisp Bindings

### (pii-ahead path spans)

### (pii-alive pid) -> :nil | :t

### (pii-chmod path mode) -> 0 | -1

### (pii-cpus) -> num

### (pii-dirlist path) -> info

### (pii-exit)

### (pii-fstat path) -> :nil | (mtime fsize mode)

### (pii-fsync path)

### (pii-host) -> str

### (pii-kill pid)

### (pii-memory) -> bytes

### (pii-pid) -> pid

### (pii-post mbox value)

### (pii-read-char fd) -> char

### (pii-remove path) -> num

### (pii-rename path new_path)

### (pii-spawn args) -> pid | -1

### (pii-time) -> us

### (pii-write-char fd char) -> char

## VP methods

### :ahead -> :nil

### :alive -> :nil

### :chmod -> :nil

### :clear_icache -> :nil

### :close -> :nil

### :close_shared -> :nil

### :cpus -> :nil

### :dirlist -> :nil

### :events -> :nil

### :exit -> :nil

### :fsync -> :nil

### :gettime -> :nil

### :host -> :nil

### :kill -> :nil

### :memory -> :nil

### :mmap -> :nil

### :mprotect -> :nil

### :munmap -> :nil

### :open -> :nil

### :open_shared -> :nil

### :pid -> :nil

### :pii_ahead -> sys/pii/ahead

```code
inputs
:r0 = c string filename (pubyte)
:r1 = parts of it, where each is and how long (plong)
:r2 = how many (ulong)
outputs
:r0 = 0 if the file is there, else -1 (long)
trashes
:r0, :d0-:d15
info
those parts of a file are to be read soon, so the system is told of all
of them, and has the disk bring them side by side. Only a host that
says it is new enough has this, 10: (pii-ahead) of sys/lisp.inc asks
```

### :pii_alive -> sys/pii/alive

```code
inputs
:r0 = process id (long)
outputs
:r0 = 1 if running, else 0 (long)
trashes
:r0, :d0-:d15
info
is this process running ?
```

### :pii_chmod -> sys/pii/chmod

```code
inputs
:r0 = c string filename (pubyte)
:r1 = mode (ulong)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
info
set the mode of a file, who may read, write and run it
```

### :pii_clear_icache -> sys/pii/clear_icache

```code
inputs
:r0 = address (pubyte)
:r1 = length (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_close -> sys/pii/close

```code
inputs
:r0 = fd (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_close_shared -> sys/pii/close_shared

```code
inputs
:r0 = c string filename (pubyte), or 0 to only close it
:r1 = handle (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_cpus -> sys/pii/cpus

```code
outputs
:r0 = number of processors (long)
trashes
:r0, :d0-:d15
info
the number of processors this machine has online
```

### :pii_dirlist -> sys/pii/dirlist

```code
inputs
:r0 = c string pathname (pubyte)
:r1 = buffer pointer (ptr)
:r2 = buffer length (long)
outputs
:r0 = buffer length (long)
trashes
:r0, :d0-:d15
```

### :pii_events -> sys/pii/events

```code
inputs
:r0 = buffer, a mailbox id and a value each (plong)
:r1 = how many at most (ulong)
outputs
:r0 = how many (long)
trashes
:r0, :d0-:d15
info
the posts that wait, oldest first, taken: the kernel's each round of
its loop, which mails each. Only a host that says it is new enough
has this, 6, statics_sys_task_tick
```

### :pii_exit -> sys/pii/exit

```code
inputs
:r0 = code (long)
trashes
:r0, :d0-:d15
```

### :pii_fsync -> sys/pii/fsync

```code
inputs
:r0 = c string filename (pubyte)
outputs
:r0 = 0 if synced, else -1 (long)
trashes
:r0, :d0-:d15
info
what is written to the file made to reach the disk before it returns.
Only a host that says it is new enough has this, 5: (pii-fsync) of
sys/lisp.inc asks
```

### :pii_host -> sys/pii/host

```code
inputs
:r0 = buffer (pubyte)
:r1 = buffer length (ulong)
outputs
:r0 = length of what was written (long)
trashes
:r0, :d0-:d15
info
what this host program is, "cpu abi os", the names the build and the
object folders have for them
```

### :pii_kill -> sys/pii/kill

```code
inputs
:r0 = process id (long)
outputs
:r0 = 0 if told to end or not there, else -1 (long)
trashes
:r0, :d0-:d15
info
end a process that can not be asked to go. Only a host that says
it is new enough has this, see (pii-kill) in sys/lisp.inc
```

### :pii_memory -> sys/pii/memory

```code
outputs
:r0 = physical memory in bytes (long)
trashes
:r0, :d0-:d15
info
the physical memory this machine has
```

### :pii_mmap -> sys/pii/mmap

```code
inputs
:r0 = len (long)
:r1 = fd (long)
:r2 = mode (long)
outputs
:r0 = buffer (ptr)
trashes
:r0, :d0-:d15
```

### :pii_mprotect -> sys/pii/mprotect

```code
inputs
:r0 = buffer (ptr)
:r1 = len (long)
:r2 = prot (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_munmap -> sys/pii/munmap

```code
inputs
:r0 = buffer (ptr)
:r1 = len (long)
:r2 = mode (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_open -> sys/pii/open

```code
inputs
:r0 = c string filename (pubyte)
:r1 = mode (long)
outputs
:r0 = fd (long)
trashes
:r0, :d0-:d15
```

### :pii_open_shared -> sys/pii/open_shared

```code
inputs
:r0 = c string filename (pubyte)
:r1 = length (long)
outputs
:r0 = handle (long)
trashes
:r0, :d0-:d15
```

### :pii_pid -> sys/pii/pid

```code
outputs
:r0 = process id (long)
trashes
:r0, :d0-:d15
info
the process id of this node
```

### :pii_post -> sys/pii/post

```code
inputs
:r0 = mailbox id of this node (ulong)
:r1 = value (long)
outputs
:r0 = 0 if posted, else -1, too many wait (long)
trashes
:r0, :d0-:d15
info
value mailed to the mailbox by the kernel the next round of its loop,
as the host's own threads post what they have to say, src/host/
events.h. Only a host that says it is new enough has this, 6
```

### :pii_rand -> sys/pii/rand

```code
inputs
:r0 = data buffer pointer (pubyte)
:r1 = length (uint)
outputs
:r0 = data buffer pointer (pubyte)
trashes
:r0, :d0-:d15
```

### :pii_read -> sys/pii/read

```code
inputs
:r0 = fd (long)
:r1 = buffer (ptr)
:r2 = len (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_read_char -> sys/pii/read_char

```code
inputs
:r0 = fd (long)
outputs
:r0 = char (long), 0 if no char, -1 if EOF
trashes
:r0, :d0-:d15
```

### :pii_remove -> sys/pii/remove

```code
inputs
:r0 = c string filename (pubyte)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_rename -> sys/pii/rename

```code
inputs
:r0 = c string filename (pubyte)
:r1 = c string new filename (pubyte)
outputs
:r0 = 0 if renamed, else -1 (long)
trashes
:r0, :d0-:d15
info
the file given the new name, one of that name replaced, in one step
on the one file system. Only a host that says it is new enough has
this, 4: (pii-rename) of sys/lisp.inc asks
```

### :pii_save -> sys/pii/save

```code
inputs
:r0 = c string filename (pubyte)
:r1 = buffer (pubyte)
:r2 = len (long)
outputs
:r0 = 0 if all of it was written, else -1 (long)
trashes
:r0, :d0-:d15
info
the file is what is in the buffer and nothing else, made if it is
not there. One that was there is written over, not cut to nothing
first, which with many saving at once was most of what it cost
```

### :pii_seek -> sys/pii/seek

```code
inputs
:r0 = fd (long)
:r1 = offset (long)
:r2 = pos (long)
outputs
:r0 = -1 if error, else file position (long)
trashes
:r0, :d0-:d15
```

### :pii_shm_close -> sys/pii/shm_close

```code
inputs
:r0 = key (long)
:r1 = handle (long)
:r2 = 1 if this made it, and so lets go of the key (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_shm_open -> sys/pii/shm_open

```code
inputs
:r0 = key (long)
:r1 = length (long)
:r2 = 1 to make it, 0 to find it (long)
outputs
:r0 = handle (long), -1 if error
trashes
:r0, :d0-:d15
info
shared memory that is only ever memory, for :pii_mmap +mmap_shared.
It never waits, one that is not there to be found is an error, and
so is one that is there to be made
```

### :pii_spawn -> sys/pii/spawn

```code
inputs
:r0 = c string args (pubyte)
outputs
:r0 = process id, -1 if error (long)
trashes
:r0, :d0-:d15
info
start another node, this host and this boot image, with these args
```

### :pii_stat -> sys/pii/stat

```code
inputs
:r0 = c string filename (pubyte)
:r1 = stat buf (ptr)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_sysid -> sys/pii/sysid

```code
inputs
:r0 = data buffer pointer (pubyte)
:r1 = length (uint)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_tick -> sys/pii/tick

```code
outputs
:r0 = a count of usec that never goes back (long)
trashes
:r0, :d0-:d15
info
a clock that is cheap to ask, to say if a slice of time is up. It may
step by a part of a ms, and is not the time of day. Only a host
that says it is new enough has this, 3, and the kernel asks as it
starts: statics_sys_task_tick
```

### :pii_time -> sys/pii/time

```code
outputs
:r0 = time in usec (long)
trashes
:r0, :d0-:d15
```

### :pii_unlink -> sys/pii/unlink

```code
inputs
:r0 = c string filename (pubyte)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_write -> sys/pii/write

```code
inputs
:r0 = fd (long)
:r1 = buffer (pubyte)
:r2 = len (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_write_char -> sys/pii/write_char

```code
inputs
:r0 = fd (long)
:r1 = char (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_write_num -> sys/pii/write_num

```code
inputs
:r0 = fd (long)
:r1 = number (long)
:r2 = base (long)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :pii_write_str -> sys/pii/write_str

```code
inputs
:r0 = fd (long)
:r1 = c string (pubyte)
outputs
:r0 = error code (long)
trashes
:r0, :d0-:d15
```

### :post -> :nil

### :rand -> :nil

### :read -> :nil

### :remove -> :nil

### :rename -> :nil

### :save -> :nil

### :seek -> :nil

### :shm_close -> :nil

### :shm_open -> :nil

### :sleep -> :nil

### :spawn -> :nil

### :stat -> :nil

### :sysid -> :nil

### :tick -> :nil

### :unlink -> :nil

### :write -> :nil

