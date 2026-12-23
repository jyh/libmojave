# Changes

## Unreleased

### Fixed

- `Lm_channel` lost output that was added while an earlier write was
  pending. When a flush stopped part of the way (the descriptor does not
  block and gave `EAGAIN`, or the writer of `of_fun` raised), or `select`
  wrote only a part, or the output thread of a Windows pipe was still
  writing, anything output before the rest was written was dropped without
  an error. It is now kept and written after the rest.
  `test/test_channel_late_output.ml` checks it against a model.
- `Lm_channel.tell` counted the part of the buffer that such a flush had
  already written a second time.
- When the system took a part of a write and refused the rest (a file size
  limit, a reader that went away, a signal, a full disk), `Lm_channel` did
  not know of that part, and the next flush wrote it again. The part is now
  counted, and the next write meets the error. `Lm_channel.write` returns how
  much it wrote; it raised in that case.
  `test/test_channel_partial_write.ml` pins it.
- Output to a channel of `Lm_channel.of_string`, which has no output buffer,
  was cut short without an error when a writer from `set_io_functions` took
  only a part of it. The writer is now called again for the rest.
  `test/test_channel_of_string.ml` pins it.
- An output that wrote nothing dropped the input that was buffered and not
  read yet: any output to a channel of `Lm_channel.of_string`, which refuses
  it, and `output_string c ""` or a `write` of 0 bytes on a file channel. The
  next read met the end of the string, or skipped up to a buffer of the file.
  The input is now kept (`test/test_channel_of_string.ml`,
  `test/test_channel_fd.ml`), also when `output_buffer` or `write` refuses a
  range outside its string. An output of at least one byte to a file still
  discards it, since a file has one position.
- Output to a channel of `Lm_channel.of_fun` discarded the input that was read
  ahead, though its reader and writer share no position: a program that
  answered each line it read lost the lines that had come with it. The input
  is now kept (`test/test_channel_two_streams.ml`).
- `Lm_channel.loc` was wrong once the input functions had read more than one
  buffer (4096 bytes): after line 500 of a file it said line 34. It was wrong
  too on a pipe or socket channel: for both directions, after a `loc` while
  output was buffered, and for output only, once the output was flushed. The
  lexer keeps its own count and was right. `loc` is now the input's location
  on every channel that is not for output only, except a file with a
  descriptor, so a channel of `of_fun` that is only written to stays at line 1
  (`test/test_channel_two_streams.ml`, `test/test_channel_fd.ml`).
- Every location that `Lm_lexer` gave for a lexeme was wrong: it began where
  the lexer had stopped looking, not where the lexeme stands. For `let x`, the
  word `let` stood at characters 4-7 and not 0-3, and the last lexeme of a
  line on the next line. `lex`, `search` and `searchto` now give the place of
  the text that they take (`test/test_lexer_loc.ml`).
- When a lexer had to drop the text before the lexeme to make room in the
  buffer, and then matched nothing or met an `EAGAIN`, the next lexer took the
  middle of a line for its beginning: `^` matched there
  (`test/test_lexer_loc.ml`).
- `Lm_channel.input_line`, `input_entire_line` and `input_buffer` lost what
  they had taken when the reader raised before there was enough: with a
  descriptor that does not block, a line that came in two parts was read
  without its first part. It now stays in the channel, and the call can be
  tried again (`test/test_channel_input_whole.ml`).
- `Lm_channel.output_string` and `output_buffer` could take a part of the
  string and then raise, when the buffer filled and its flush was refused. A
  caller that tried again sent that part twice, and one that did not lost the
  rest. An output of up to 4096 bytes (the buffer) is now taken whole or not
  at all (`test/test_channel_late_output.ml`); of a longer one a part may
  still be taken, and `lm_channel.mli` says so.
- When the writer of a channel raised an exception other than `Unix_error`,
  `Lm_channel.close` left the descriptor open, and with system threads a
  `select` with no limit on a pipe channel did not return (on Unix, only for a
  channel that was created without a descriptor). `close` now closes the
  descriptor and raises the exception, and the channel counts as ready, so
  that the next flush raises it (`test/test_channel_late_output.ml`,
  `test/test_channel_writer_raises.ml`).
- On Windows, `Lm_channel.set_binary_mode` spoiled the output of a channel
  that was created in the other mode. After a switch to text, `"a\nb"` was
  written with bytes overwritten, and more than 2,048 bytes failed an
  assertion; after a switch to binary, bytes were written that were never
  output. `test/test_channel_set_mode.ml` checks it against a model.
- On Windows, input in text mode whose data ended in `"\r"` asked for one
  character more, to see whether a `"\n"` follows. The program waited for it
  before it saw the rest (a progress line that ends in `"\r"`), a `"\r\r\n"`
  that came in parts was not translated, and everything was lost when that
  read raised. The `"\r"` now waits in the channel for the next read
  (`test/test_channel_text_cr.ml`).
- `Lm_channel.set_io_functions` on a channel of `of_string ""`: the input
  functions gave `End_of_file` without asking the new reader, since the
  buffer of such a channel is the string, which has no room. A lexer on the
  same channel read it (`test/test_channel_text_cr.ml`). Before 1.1.0 this
  raised `Invalid_argument` (#99).
- On Windows with system threads, `Lm_channel.select` on a pipe channel that
  holds buffered output never saw the output written. `select` starts a
  thread to write it, but waited without releasing the lock of
  `Lm_thread_pool`, so the thread could not run: a `select` with a timeout
  used all of it and returned nothing, and one with no limit never returned.
  `select` now releases that lock while any such thread is at work, its own
  or one that an earlier `select` left behind. The program's own jobs in the
  pool can run during that wait too. With no such thread `select` waits as
  before, and so does a caller that does not hold the lock.
  `test/test_channel_pipe.ml` pins it.
- There, a `select` for writing with no limit never returned either when the
  reader of the pipe was gone: the thread's error was dropped and the write
  tried again every 50 ms. The channel now counts as ready, and the next
  flush raises the error.

### Tests

- Windows CI compares the tests' output with system threads too. It ran the
  tests in that profile and compared nothing, so `test_thread`,
  `test_thread_event`, `test_thread_pool` and `test_thread_state`, which
  exist only there, had never been checked on Windows. They pass; the one
  difference that it found is the first defect of `select` above, and reading
  that code found the others.
- `test/test_term_pty.ml` opens its pseudo-terminal itself (`posix_openpt`,
  `grantpt`, `unlockpt` and `ptsname` through `test_term_pty_stubs.c`) and
  sets its size with `TIOCSWINSZ`, as `stty` does. It ran five programs by
  name: `sh`, `uname` and `grep` (to choose `script`'s flags), `script(1)`
  and `stty`. opam-repository's CI ran 1.1.2's tests on Alpine 3.24 and
  Fedora 43, 44 and 45 images, where `script` is not found, and the test
  failed there with `Unix_error(ENOENT, "create_process", "script")`. The
  test now runs with `PATH` naming a directory that does not exist, so it
  fails on every platform if it ever looks a program up by name again. What
  it checks is unchanged.
- `test/test_term_pty.ml` ends with a message after 60 seconds when the child
  never finishes, where it waited for ever. The child no longer has the
  terminal as its controlling terminal, as it did under `script(1)`; nothing
  the test checks needs one.
- `test_inet`, `test_inet_leak` and `test_ssl_plain` are skipped, with a
  `SKIP:` line in the build log, where the environment refuses a TCP socket
  on 127.0.0.1. opam's sandbox on macOS allows only unix sockets, so binding
  to 127.0.0.1 fails there with `EPERM`. opam-repository's CI ran 1.1.2's
  tests in that sandbox on macOS, and the three tests failed there with
  `EPERM`. Each test first binds a plain socket with the `Unix` library
  (`test/loopback.ml`) before it calls libmojave, so a refusal
  from the library itself still fails the test. `skip_filter`
  skips a test only when its whole output is that one `SKIP:` line, and
  `test_skip_filter` pins which outputs it accepts. The three tests start
  again at every `@runtest`, so a skip in one build is not kept as a pass
  by the next build in the same `_build`.
- The README's table of tests is current again: it listed 91 of the 138 test
  files. `scripts/test_table.py --check` compares the table with `test/`, and
  CI runs it on every push and pull request. The script now calls a test a
  model check when it runs on the tests' generated cases, or names `Stdlib` as
  its oracle; it had listed 19 such tests as pins.
- `test_term_pty` is skipped in the same way, with a `SKIP:` line in the build
  log, where the environment refuses a pseudo-terminal. Besides the network,
  opam's sandbox on macOS denies writes outside a few directories, and to
  every device but `/dev/null` and `/dev/dtracehelper`, so opening a
  pseudo-terminal fails there with `EPERM` (`posix_openpt` here; `script(1)`'s
  `openpty` in 1.1.2). The test opens and closes one before it calls
  libmojave, and skips only when that fails with `EPERM` or `EACCES`; any
  other failure still fails the test. Run under opam's own `sandbox.sh`, 1.1.2
  fails four tests: the three above and this one. All four are now skipped
  there, and the rest of the suite passes.
- CI fails when a test is skipped (`scripts/no_skip.sh`). A skipped test passes
  the suite, so without this nothing would say that one of the four had
  stopped running.
- CI builds the package and runs its tests in two of the images in which
  opam-repository tests a release, `ocaml/opam` with Alpine 3.24 (OCaml 4.14)
  and with Fedora 45 (OCaml 5.4). 1.1.2's tests fail in both.

## 1.1.2 (2026-12-01)

### Fixed

- `Lm_command_util.read_eval_print` gave a command the wrong arguments when the
  line began with blanks: it cut the arguments from the line at the length of the
  command, so `"  echo a b"` ran `echo` with `["ho"; "a"; "b"]` and a leading tab
  with `["o"; "c"]`. It now trims the line first (`test_command_util`).
- `Lm_map.LmMakeList`'s `equal` compared each key's list of values but not
  the keys, so a table read equal to the same lists under other keys (286
  of 300 random tables). It now compares the keys too, as `LmMake`'s
  `equal` and both `forall2` do. Nothing in libmojave, metaprl or omake
  calls it (`test/test_map_model.ml`, which now also pins the rest of the
  family: `union` gives its function the larger table's list first,
  whichever order the tables were passed in, and `find_iter` returns some
  match, not the first by key).
- `Lm_mmap_pipe`: a second server started in the same directory as a live
  one with no client checks that the live one is alive by connecting and
  hanging up; the live server's next `open_client` then took that closed
  connection as its client, so it turned real clients away (busy) until
  its caller read end of file on that socket and called `close_client`.
  `open_client` now closes a connection whose peer has already hung up and
  returns `false`, as it does when busy. A peer that hangs up only after
  the accept is still taken (declared). The only caller is metaprl's
  ensemble outboard server, which is not built
  (`test/test_mmap_pipe_server.ml`). And `block` raised `ECONNRESET` on
  Linux when the server closed the connection with wake-up bytes from the
  client unread (macOS reads end of file there); it now returns `false`
  for both.
- `Lm_lexer` bracket expressions: a `[` that opens no class just before the
  closing `]` swallowed the `]` (`[[]` and `[a[]` failed with "character
  sequence is not terminated"), and a `-` just before the closing `]` began
  a range ending at the `]` (`[a-]` failed the same way). Both now read as
  POSIX does: `[[]` is `{[}`, `[a-]` is `{a, -}`. Patterns that parsed
  before are unchanged. `[:cntrl:]` now includes DEL (127), as C's
  `iscntrl` does; nothing in libmojave, metaprl or omake uses it
  (`test/test_lexer_charset.ml`).
- `Lm_thread.State`'s entry locks did not exclude under contention (pinned
  by `test/test_thread_state.ml`): `read_lock` and `write_lock` waited once
  without re-checking, and a release signalled a queued thread while a new
  arrival could take the lock first, so a writer could run beside a writer
  or beside readers. A release now grants the lock to the queued threads
  (one writer, or the readers up to the next writer) before waking them, a
  woken thread waits until it finds itself granted, and a new arrival
  queues whenever the lock is held or anyone is queued. Writers keep their
  precedence over readers that arrive after them.
- `Lm_map`'s `of_list` (the `LmMake` maps) built its tree straight from the
  list, so a list that was not sorted, or bound a key twice, gave a map whose
  `find` and `elements` were wrong (54 of 300 random lists came out right).
  It now sorts the list and keeps the last binding of a key, as `add` would;
  `Lm_set.of_list` already took any order. No caller in libmojave, metaprl
  or omake passed such a list.
- `Lm_inet.connect` left its socket open when the connection failed
  (refused, or no address of a name answered), one descriptor per failed
  call (20 of 20 in `test/test_inet_leak.ml`). It now closes the socket and
  raises the same exception. Windows takes the same path, unmeasured (the
  count reads `/dev/fd`).
- `Lm_map.LmMakeList.fold_map` (the multi-value maps) gave back each key's
  values in reverse order, so after it `find` returned the oldest value
  rather than the newest (120 of 300 maps unchanged by an identity map). No
  caller uses it.
- `Lm_splay_table`'s `intersectp` (in the method record `create` returns)
  missed common keys: its in-order walk stepped past the parent of every
  node without a right subtree, so keys held there were never compared
  (122 of 600 random pairs of tables answered false where they share a
  key). The walk now returns to that parent. Nothing in libmojave or
  metaprl calls it (`test/test_splay_table_model.ml`).
- `Lm_string_util.sub` and `blit` with the `string` debug flag on refused
  legal calls that end at the end of a buffer (`i + len < length` where
  Stdlib allows `<=`), raising `Failure` where `String.sub` and
  `Bytes.blit` succeed: 10 of 144 small `sub` calls and 100 of 3456 `blit`
  calls. Without the flag nothing changes (`test/test_string_debug.ml`).
- `Lm_glob` with a root other than the current directory: `glob` with
  `GlobCVSIgnore` read `<dir>/.cvsignore` from the current directory
  instead of `<root>/<dir>`, so its patterns were ignored; and the
  directory listings (`list_dirs`, `list_dirs_rec`, `subdirs_of_dirs`)
  asked whether `<dir>/<name>` was a directory, not `<root>/<dir>/<name>`,
  so `subdirs_of_dirs` found no subdirectory and the listings classed
  directories as files. Both now use the root, as the rest of the module
  does. With the root `.` nothing changes; no caller in libmojave or
  metaprl passes another (`test/test_glob_options.ml`).
- `Lm_arg`: an ambiguous inverted option (`--no-o` with `-on` and `-off`)
  reported "No such option" where the plain one reports "Ambiguous option
  specified"; the inverted lookup now keeps the lookup's own reason and
  adds that it was extracted from the inverted name
  (`test/test_arg_invert.ml`).
- `Lm_glob.tilde_collapse` checked that a known home directory was a prefix
  of the path but not that a separator followed it, so with home `/u/jo-c`
  the path `/u/jo-cx/y` became `~x/y`, which names another user's home. It
  also tried only one table entry (the largest not above the path in
  string order), so `/u/jo/x` stayed uncollapsed once `/u/jo-c` was in the
  table. It now takes the longest entry that is a prefix of the path and is
  followed by a separator or ends it (`test/test_glob_tilde.ml`, which reads
  only the running user's own account). omake's `tilde-collapse` calls it.
- `Lm_termsize.term_width` (and so `stdout_width` and `stderr_width`) gave
  `min_screen_width` (40) on a terminal that reports 0 columns — a
  pseudo-terminal nobody sized — instead of the width it was given (80 for
  `stdout_width`), so `Lm_arg`'s usage text and metaprl's proof printer
  wrapped at 40 there. 0 columns now means unknown (pinned by
  `test/test_term_pty.ml`).

- `Lm_channel.select` with a negative timeout returned at once with
  nothing ready when every channel was a socket — always the case on Unix,
  where every descriptor is selected as one — although its pipe branch
  reads a negative timeout as "no limit". It now waits, as `Unix.select`
  does (`test/test_channel_select.ml`). omake's `select` builtin passes its
  timeout straight through.
- `Lm_channel.write` into a string channel (`create_string`) wrote nothing
  and returned 0, where `output_string` and the other output functions
  append, so a caller writing until all bytes are taken looped forever.
  omake's `$(write ...)` builtin reaches it (through omake's own copy).
- Writing to an `Lm_channel.of_string` channel never returned:
  `output_string`, `output_char` and the other output functions spun
  forever, because such a channel has no output buffer and flushing frees no
  room; `write` returned 0, so a caller writing until all bytes are taken
  looped too. All of them now raise `Unix_error (EBADF, ...)`, as a
  read-only descriptor does; reading is unchanged. omake's `open-in-string`
  returns such a channel (`test/test_channel_of_string.ml`).
- `Lm_channel.seek` on a channel without a descriptor (a string channel)
  discarded the input not yet read before raising `EINVAL`, so the reads
  after a failed seek ended early. It now raises first and leaves the
  channel as it was.
- `Lm_channel.tell` on an input channel over a file, after a read, gave
  the descriptor's offset plus the read index, so after reading one short
  line it said 4099 where the position was 2 (103 of 193 random reads
  wrong). It now subtracts the input still buffered. Nothing in libmojave
  or metaprl calls it; omake's `$(tell)` reaches its own copy
  (`test/test_channel_fd.ml`).
- `Lm_filename_util.unescape_string` kept a single-quoted string open: after
  the first character inside `'…'` it scanned as if in double quotes, so the
  closing `'` was kept as text (`'ab'` gave `ab'`, `x'y'z` gave `xy'z`) and
  `\'` was not unescaped. Single quotes now close, and `\'` inside them gives
  `'` (`test/test_filename_rest.ml`). Double quotes are unchanged. Nothing in
  libmojave, metaprl or omake calls it.
- Under `--profile threads` (real threads), a forked child that read or
  wrote a channel before `exec` died with `Sys_error "Mutex.unlock:
  Operation not permitted"`: the main thread holds `Lm_thread_pool`'s lock
  outside `blocking_section`, and OCaml 5's mutexes refuse an unlock from a
  thread that does not own them, which a forked child's thread is not
  (OCaml 4's did not check). The child now starts with a fresh lock, held,
  and no workers, the first time it enters `blocking_section` or
  `resume_inner_section` (`test/test_channel_fork.ml`). The default profile
  (null threads) was not affected. Nothing in libmojave or metaprl forks.
- `Lm_parser` `build parser true` printed nothing: it raised `debug_parse`
  for the build, a flag that traces parsing only, so its "debug mode" had no
  effect since it was written (2004). It now raises `debug_parsegen`, the
  generator's own output, for the build and restores it after. omake's
  parser builtin passes its debug option to `build`
  (`test/test_parser_assoc.ml`).
- `Lm_uname.machine` read `"unknown"` on x86-64 Windows (measured on the
  Windows CI lane): the Win32 code knew only i?86, alpha and mips. AMD64
  now reads `x86_64` and ARM64 `aarch64`, the names Linux's `uname -m`
  uses (`test/test_uname.ml`).
- `Lm_string_util.tokens` and `tokens_std` ended a quote at any quote
  character, not the one that opened it, so a double-quoted string holding
  an apostrophe was split: `"it's here" x` gave `"it's` and `here" x`. A
  quote now ends at its own character (`test/test_tokens_model.ml`).
  `Lm_glob`'s ignore-file reader and metaprl's shell reach it through
  `tokens_std`; omake has its own copy.
- `Lm_rformat.format_quoted_string` left a backslash as it was: it neither
  escaped it nor quoted a string for holding one, so `x\" y` printed as
  `"x\\" y"`, which reads back as `x\` and a stray `y"`. A backslash now
  quotes the string and prints as `\\`; every quoted output reads back with
  OCaml's `%S` (`test/test_rformat_quote.ml`, 3000 strings). metaprl's
  display forms print variable and operator names through it.
- `Lm_filename_util.is_executable` (and so `which` and `where`) on Unix
  took a file with any execute bit the process could match as executable,
  so a file the process owns with mode `0o010` or `0o001` read as
  executable although the kernel refuses to run it (the owner's bits decide
  for the owner). It now decides as the kernel does: the owner's bits for
  the owner, else the group's for a member (the effective group included),
  else the others'; root needs any execute bit. Checked against
  `access X_OK` (`test/test_filename_exec.ml`); the group branch has no
  test file, and ACLs are not read.

### Tests

- `Lm_ncurses_display` with no display open (`test/test_ncurses_display_off.ml`):
  `display_active` is false, `stop_display` is a no-op (twice), and
  `update_status`, `putchar`, `putsubstr`, `getchar`, `flush` and a
  `make_formatter` formatter each raise `Failure "No ncurses display is
  open!"`, as the interface says. The module had no test. Not covered:
  opening a display (`start_display` calls `initscr`, which ends the process
  without a terminal), so `in_display`, `text_viewer` and `menu_select` need a
  pseudo-terminal.
- `Lm_thread_event` under threads (`test/test_thread_event.ml`): a `select`
  that completes on one channel leaves its entry queued on the other, and a
  later `send` or `receive` there skips it and meets the live peer (both
  directions); `poll (sequence_final [])` is `None`. No defect. Left
  unreached and stated: `always`'s block (its poll never fails), the
  unexported `_delay`, a second wait after a spurious wake-up, and the
  "Event.sync" failure, which only null threads reach.
- `Lm_string_util`'s token scanners against models
  (`test/test_tokens_model.ml`): `tokens_string`, `tokens_lex`,
  `tokens_data`, `tokens_add`, `tokens_atomic`, `tokens_break` and
  `tokens_flush` on random event sequences, and a string fed in pieces
  against the whole. Recorded: a backslash that ends a piece does not
  escape the next piece's first character.

- `Lm_channel` over a file and a pipe against a model
  (`test/test_channel_fd.ml`, Unix only): texts up to three buffers long
  written by random output steps (with `tell` after each) and read back by
  random input steps, `seek` and `tell`, through a file and through a pipe
  from a forked writer; then `select` over pipes, including input still
  buffered and end of file.
- `Lm_unix_util` on Unix (`test/test_unix_util_rest.ml`): `copy_file`
  (contents, mode, over a longer file, and three failures — a missing
  source, a missing destination directory, a directory as the source —
  that leave no descriptor open), `mkdirhier` (relative, absolute,
  simplified, through a regular file) and `ftruncate` at the current
  position. No defect.
- `Lm_channel` on strings against a model (`test/test_channel_model.ml`):
  `input_char`, `input_byte`, `input_line`, `input_entire_line`, `read`,
  `input_buffer` through `of_string` and `of_substring`, step by step, and
  the output functions through `create_string` (lm_channel.ml was at 42 %
  of its points under the tests). Recorded: `seek` and `tell` raise
  `EINVAL` on a string channel.
- `Lm_channel`'s text mode (`test/test_channel_text.ml`, a per-platform
  expected file): on Windows a write turns `\n` into `\r\n` and a read
  turns `\r\n` back, a lone `\r` kept, including a `\r\n` that straddles
  the 4096-byte fill; elsewhere the bytes pass unchanged. The Windows file
  was written from that contract and is checked by the Windows CI lanes.
- `Lm_lexer` bracket expressions and escapes against a model
  (`test/test_lexer_charset.ml`): random sets of characters, ranges,
  classes and escapes, each class against ASCII, and the escapes outside
  brackets. Recorded, not POSIX and not changed: an escape cannot start or
  end a range, `\8` reads as `\0` then `8`, `\x` reads every hex digit
  that follows.
- A forked child doing channel I/O, in both thread profiles
  (`test/test_channel_fork.ml`, Unix only).
- `Lm_printf.extra_formatting` (`test/test_printf_extra.ml`, Unix): two
  processes writing in turn through one formatter; the channel's bytes
  and the log's `[|PID: ...|]` entries (merged per process, closed at a
  newline or a change of process). Recorded as it stands: the channel
  also gets `\r\n` written as `\n`. Nothing calls it. No defect.
- `Lm_uname` (`test/test_uname.ml`): each field equals what the `uname`
  command prints for it (`-s -n -r -v -m`). On Windows, where there is no
  `uname` to compare with, each field must be non-empty and `sysname` start
  with `win`.
- `Lm_thread.State` with real threads (`test/test_thread_state.ml`,
  `--profile threads` only): a `private_val` forked into a child thread's
  new state, `shared_val`, `unlock` inside a write, readers queued behind a
  writer. Recorded, a defect not yet fixed: under contention the entry
  locks do not exclude. With 8 threads doing random reads and writes, a
  writer enters beside a writer, beside readers, and a reader beside a
  writer, on every run (roughly 60-250 of each in 2,400 steps). Fixed
  below.
- `Lm_glob` options no other test used (`test/test_glob_options.ml`, Unix
  only): `GlobNoBraces`, `GlobNoEscape`, `GlobNoTilde`, `GlobHomeDir`,
  `GlobIgnoreFun`, `GlobAllowFun`, `GlobCVSIgnore`, `GlobProperSubdirs`,
  over a fixture tree. Recorded: a backslash that escapes nothing
  separates path components (the Windows convention), so with
  `GlobNoEscape` `a\*` is `a/*`, and a name holding a backslash cannot be
  globbed.
- `Lm_rusage` (`test/test_rusage.ml`): after burning CPU, `getrusage_time`'s
  user time is positive and agrees with `Unix.times` and with `getrusage`;
  `RUSAGE_CHILDREN` grows once a child that burned CPU is waited for; a
  child that calls `setrlimit_time 1` and spins dies by `SIGXCPU`. On
  Windows the stubs return zeros and `setrlimit_time` does nothing, which
  `test/test_rusage.win32.expected` pins.
- `Lm_arg`'s inverted options and usage text (`test/test_arg_invert.ml`).
- `Lm_rformat_text`, `_html`, `_tex` (`test/test_rformat_paths.ml`): each
  backend's string, `Buffer.t` and channel printers give the same bytes, and
  `make_text_printer` the same text. `make_html_printer` and
  `make_tex_printer` do not: their printers keep the current line in a
  buffer that only the module's own print functions flush, and the
  returned printer has no way to flush it, so the last line is lost (all
  of a one-line document). Nothing calls those two; the test pins this as
  it is.
- `Lm_index`'s iterators against `fold_all` (`test/test_index_iter.ml`):
  `iter_all`, `map_all`, `mapi_all`, `fold_map_all`, and one level `iter`,
  `fold`, `map`, `mapi`, `fold_map`, on 400 random tries (2,867 pairs). No
  disagreement.
- `Lm_format` (`test/test_format_channel.ml`): `formatter_of_out_channel`
  and a buffer formatter retargeted with `pp_set_formatter_out_channel`
  write the same bytes as `formatter_of_buffer`, at margins 80, 20 and 8.
- `Lm_filename_util.filename_string` and `filename_path` (`test/test_filename_rest.ml`),
  on names without a drive letter.
- `Lm_splay_table`'s method record against a model
  (`test/test_splay_table_model.ml`): elements, `find_all`, `cardinal`,
  `mem_filt`, `not_mem_filt`, `intersectp`, union, `of_list` and
  `deletemax` on tables built by random histories.
- `Lm_termsize` and `Lm_ncurses` on a terminal (`test/test_term_pty.ml`):
  a child under `script(1)` sets the pseudo-terminal's size with `stty`;
  `term_size` reads it back, `term_width` and `stdout_width` are its columns
  but never under `min_screen_width` (40), and curses' `getmaxyx` agrees. On
  a 0 x 0 terminal `term_width` keeps the width it was given (see Fixed);
  curses falls back to a size of its own. On a pipe `term_size`
  fails and `term_width` keeps its argument. Not run on Windows.
- `Lm_set` against `Stdlib.Set` on random histories
  (`test/test_set_model.ml`): `add_list`, `subtract_list`, `range_fold`,
  `for_all`, `exists`, and `Make`'s `mem`, `add`, `remove`, `fold` and
  `partition` (which `S` declares to return the satisfying half). No
  disagreement; five mutants each turn their own line red.
- `Lm_map` against `Stdlib.Map` (`test/test_map_model.ml`): `of_list`,
  `elements`, `equal`, `find_key`, `forall`, `exists`, `find_iter`,
  `isect_mem`, `add_list`, `union`, `forall2`, `fold_map`, `filter_add`,
  `filter_remove`, `replace`, and the multi-value maps' `add`, `find`,
  `find_all`, `replace`, `add_list`, `data_all`, `fold_map`, on 300 random
  maps each (lm_map.ml was at 54 % of its points under the tests). Recorded
  as they are: `find_iter` returns some match, not the first by key, and
  `LmMakeList.filter_remove` that removes a key's newest value removes the
  key.
- `Lm_flags`'s printers and help sections (`test/test_flags.ml`):
  `print_std_flag_defaults` (sections, defaults, help text wrapped at the
  margin) and `print_std_flag_values` pinned by their output, a section's
  text set before and after its flags, and the type-mismatch and undefined
  branches of `set_bool`, `get_bool` and `get_int`. No defect.

## 1.1.1 (2026-11-01)

### Fixed

- `Lm_readline.readline` without GNU readline (every dune build: `READLINE`
  is never defined) read stdin with a fixed 1,023-byte `fgets`, so a line
  of 1,022 characters or more came back in pieces, the rest as further
  lines. metaprl's `mp` shell reads its input this way, and a command over
  that length failed to parse. It now reads the whole line, however long
  (`test/test_readline_long.ml`). Shorter lines, a last line with no
  newline, and end of file are unchanged.
- On the same path the line came back WITH its newline, while GNU readline
  returns it without. metaprl's shell is written for the second: its
  `\` line continuation tests the line's last character, so it never fired.
  `readline` now returns the line without its newline on both paths.
- `Lm_unix_util.getlk` passed its `Unix.lock_command` straight to `fcntl` as
  the lock type, though the two are numbered differently (and fcntl's
  numbers differ between platforms). On macOS `F_ULOCK`, `F_RLOCK` and
  `F_TRLOCK` failed with EINVAL and `F_LOCK` asked about a read lock. It now
  asks about a read lock for `F_RLOCK`/`F_TRLOCK`, a write lock otherwise,
  and refuses `F_ULOCK` (`test/test_getlk.ml`). Nothing in libmojave,
  metaprl or omake calls it.
- `Lm_mmap.to_bytes` wrote the block header's size in 4-byte words, so on a
  64-bit system the bytes it returned claimed twice the 8 MiB mapping and
  `Bytes.length` read past its end (a segfault). It now counts words of
  `sizeof(value)` bytes: the length is the mapping less one word and one byte
  (`test/test_mmap.ml`, which also reads back bytes written through it).
- `Lm_mmap_pipe.open_client` sent the client its accept byte and only then
  cleared the shared buffer's flags, so a client that wrote at once could
  have its first message erased (the server then read nothing). It now
  clears the flags first. Found by `test/test_mmap_pipe.ml` failing on CI;
  a delay placed between the two steps makes the old order fail every time
  and the new one pass.
- `Lm_mmap` on Windows reserved its write mapping (`SEC_RESERVE`) but recorded
  its size as 0, so `to_bytes` built a header of -1 words and the first
  `Bytes.length` faulted; and it released the mapped view with
  `VirtualFree`, which is never valid for one. It now maps the whole region
  committed, as on Unix, and releases the view with `UnmapViewOfFile` (#125;
  `test/test_mmap.ml` runs on Windows again).
- `Lm_ssl.shutdown` without SSL (every dune build) did nothing, while with
  SSL it closes the sending side after `SSL_shutdown`. A peer waiting for
  end of file after `shutdown` (metaprl's `http_simple`, `proxyedit`) waited
  until `close`. It now closes the sending side too
  (`test/test_ssl_plain.ml`, which drives the plain-socket path metaprl's
  browser server runs: listen, connect, accept, text both ways).

## 1.1.0 (2026-10-30)

### Fixed

- `Lm_rformat.format_quoted_string` printed only the first character of a
  string that needs quoting (`"two words"` was shown as `"t"`), and escaped a
  tab as `\r` (#23). It now prints the whole string, escaping a newline, a
  carriage return, a tab and a double quote. metaprl's display forms use it
  for variable and operator names (`refiner/reflib/dform.ml`,
  `simple_print.ml`).
- `Lm_list_util.remove_suffix` returned `[]` where the prefix is expected
  (`remove_suffix [1; 2; 3] [3]` was `[]`); it now returns `[1; 2]` (#25).
- `Lm_list_util.splitup n` made chunks of n+1 elements, last chunk first. It
  now makes chunks of at most n elements, in order (`splitup 2 [1; 2; 3]` is
  `[[1; 2]; [3]]`), and raises `Invalid_argument` for n <= 0 (#25). Nothing
  in libmojave or metaprl calls either function.
- `Lm_location.union_loc l1 l2` took `l1`'s start and `l2`'s end whatever
  their order, so the result need not cover both: `union_loc (2:4-2:9)
  (1:0-1:5)` was the backwards span `2:4-1:5`. It now takes the earlier start
  and the later end (#27). Its caller, `Lm_parser`'s semantic actions,
  unions a reduction's symbols from the last one down, so every reduction's
  location ran backwards: for `1+2` the `add` action received columns 2-1. It
  now receives 0-3 (`test/test_parser.ml` records each action's location).
- `%b` in `Lm_rprintf`/`Lm_format` (`Lm_make_printf`) passed the format
  `"%b"` and the string `"true"` or `"false"` to C's `snprintf`: glibc read
  `%b` as a binary unsigned int and printed the pointer's bits (undefined
  behaviour), macOS printed a literal `b`. The conversion is now formatted as
  `%s`, keeping flags and width: `"%7b|"` gives `"   true|"` (#32).
- `Lm_imp_dag.ImpDag.delete` never removed the node: it built the shrunk
  array without storing it, yet renumbered every edge list as if the node
  were gone, so the graph was corrupted (deleting `b` from `a->b->c, a->d`
  left `a` pointing at `c` and lost `d` from `sort`). It now removes the node
  and renumbers the remaining edges (#42). metaprl does not call `delete`.
- `Lm_interval_set.DenseIntervalSet` gave wrong answers for most set
  operations (#45), found by checking it against a brute-force model:
  `isect` always returned the empty set, `subtract` returned pieces of the
  second set, `union` kept duplicate and overlapping intervals (its
  `normalize` had been commented out by an unclosed comment), comparing a
  closed right bound with an open one returned "equal" for different
  points, and `of_interval` kept an empty interval such as `[14,6]` as if it
  had members. It now follows `CountableIntervalSet`, which agreed with the
  model throughout. Nothing in libmojave or metaprl instantiates either
  functor.
- `Lm_splay_linear_set` (#46), found by checking it against a list model
  beside `Lm_array_linear_set`, which agreed throughout:
  `append_list t1 l t2` used `t2` in place of `t1` and numbered the new
  elements one too low (`[1;2;3] [10;11] [7;8]` gave `[7;8;10;11;7;8]`);
  `lazy_sub_map f t i len` dropped element `i`; and the right part of
  `split` could not be indexed (`get` raised) because its offset had the
  wrong sign, while `fold` reported the indices of such a part unshifted.
- `Lm_flags`: setting a flag did not check its type, so an integer could be
  stored on a Boolean flag, which then failed every `get_bool`; it now
  raises `Failure` naming the flag's type. `flags_set_expr "nope=3"` on an
  undefined flag reported an invalid value; it now reports that the flag is
  not defined, as `"nope=true"` already did (#47).
- `Lm_file_util.parse_path dir name` reversed `dir`:
  `parse_path ["usr"; "lib"] "x"` was `["lib"; "usr"; "x"]`, and `..` removed
  the first directory instead of the last. It now keeps `dir` in order (#48).
  Nothing in libmojave, metaprl or omake passes a `dir`.
- `Lm_splay_set` (#49): `intersectp` answered `true` for any two sets of
  more than one element when the first was the smaller (it searched the
  first set for its own root), and `union` and `intersectp` compared keys
  with the polymorphic `compare` instead of `Ord.compare`, so under any other
  order they went wrong. `Lm_small_set` (#49): `add` and `of_list` kept
  duplicates while the set was a list (`add 25, 25, 9` had cardinal 3).
  Found by checking every `MinimalSetSig` implementation against a model;
  nothing in metaprl uses these three modules.
- `Lm_index` (#52): `mem_list` raised `Not_found` when an intermediate key was
  missing; it now answers `false`. `is_empty` was `false` for an index whose
  every key had been removed; it now checks the table. Nothing in metaprl
  uses `Lm_index` or the symbol indexes built on it.
- `Lm_serial_map.remove` of an absent key raised `Not_found`; it now returns
  the map unchanged, as `Lm_map` does (#54). Nothing uses `Lm_serial_map`.
- `Lm_splay_linear_set`, after #46 (#56): `collect` placed a part taken from
  another set without shifting its indices (whole parts, and parts that run
  to the end of their set), and `append_list` with an empty middle list
  (`join`) shifted the second set one place too far, so `get`, `split` and
  `fold` on such sets read the wrong element or raised `Invalid_argument
  "Linear_set.splay - index out of bounds"`. That exception is the one
  metaprl's proof census raised with `SEQ_SET = Lm_splay`.
- `Lm_rformat_tex` did not escape `~`, which TeX reads as a non-breaking
  space, so a literal tilde disappeared; it is now written `\char126` (#30).
- `Lm_format.bprintf` (and so `Lm_rprintf.bprintf`) wrote nothing: it printed
  to a formatter on the buffer and never flushed it. It now flushes at the
  end, as `Format.bprintf` did (#33).
- `Lm_format.sprintf` discarded the string a `%a` or `%t` printer returns
  (`sprintf "pair=%a" pp x` gave `"pair="`); it now prints it, as
  `Printf.sprintf` does (#33). A new functor `Lm_make_printf.MakePrintfResult`
  takes the arguments of `MakePrintf` plus `print_result`; `MakePrintf` is
  unchanged.
- `%S`, `%C` and `%B` raised `Invalid_argument "parse_spec"`. They now print
  as `Printf` does: an OCaml string or character literal, and a Boolean
  (#33). Nothing in libmojave or metaprl calls these with `%a`, `%t`, `%S`,
  `%C` or `%B`, and none calls `Lm_format.bprintf`.
- `Lm_thread_event`: a `choose` that blocked returned the value of its
  outermost `send` arm even when a different arm completed:
  `choose [receive c2; send c1 ()]`, completed by a sender on `c2`, returned
  the send arm's value and lost the received one. A send arm now sets the
  result only when its own write was taken (#34). metaprl's ensemble code
  chooses between events (`remote_ensemble.ml`).
- `Lm_thread_event.sync` and `poll` wrote two debugging lines to stderr
  (`Lm_thread_event.lock`, `Lm_thread_event.unlock`) on every call; they no
  longer do (#34).
- `Lm_thread_event`: a `sync` that failed (it raises `Invalid_argument
  "Event.sync"`) left its queued send or receive live, so a later peer
  completed against it: the value of a failed send could still be received,
  and a later send could hand its value to a receiver that had already given
  up. A finished `sync` now marks its entries performed (#39).
- `Lm_thread_event` waited on its condition variable once, so a spurious
  wakeup (which `Condition` allows) made `sync` raise. Under system threads
  it now waits until a peer has performed the communication (#39). No test
  can produce a spurious wakeup, so this half is not pinned; under null
  threads `sync` still waits once and raises, as pinned.
- `Lm_thread_shell.create_or_find id i`, when `(id, i)` did not exist,
  created `(id, n)` with `n` the first free number, so it never found what it
  created (`create_or_find "c" 5` twice gave `(c,1)` and `(c,2)`). It now
  creates `(id, i)` (#35). metaprl restores saved shell sessions with it
  (`support/shell/shell_current.ml`), so a saved session's number changed
  on restart.
- `Lm_digraph.coalesce_nodes n m` lost a self-loop on `m` and left the
  deleted `m` in `n`'s predecessors, so `in_degree n` counted it and `pred n`
  returned it (#57). `delete_node` removes the loop from `m`'s successor list
  but not its predecessor list, and coalesce read both after the deletion. It
  now reads them first and maps `m` to `n`: a loop on `m`, like an edge
  between the two, becomes a loop on `n`. Nothing in metaprl or omake uses
  `Lm_digraph`.
- `Lm_large_array.LargeArray.set` at an index past the end grew the array
  and dropped the value, so `set a 5 x` on a new array left `get a 5` the
  default (#58). In both `LargeArray` and `Lm_large_array_weak`, `set` and
  `get` at exactly `length a` raised `Invalid_argument "index out of
  bounds"` (or `"Weak.set"`), because the bound test was `i > length`; so
  `set a 0 x` raised on every new array. `set` now grows the array when
  `i >= length` and then stores; `get` past the end raises
  `Invalid_argument "LargeArray.get"`. The one user is
  `Lm_marshal_shared` (not in metaprl or omake). Not tested: the second
  level, used only for arrays longer than `Sys.max_array_length`; its bucket
  count `(i + max_length - 1) lsr max_shift` has the same boundary at an
  `i` that is a multiple of `max_length`.
- `Lm_splay_table` (#59): `union` put the second table's data for a shared
  key first when the second table had one node, and the first table's data
  first in every other case, so `find` and `find_all` on a union depended
  on the tables' shapes. The first table's data now always comes first.
  `union` also compared keys with polymorphic `compare` at two sites, not
  the table's own order: under a descending order 170 of 500 random unions
  lost or misordered keys. And `replace t k []` left a node with no data,
  so the table's next lookup or add raised `Invalid_argument
  "Splay_table.new_node : empty data"`; it now removes `k`, as `remove`
  does when a key's list empties. metaprl's users (`supinf.ml`,
  `itt_omega.ml`, `term_eq_table.ml`) are not affected: supinf's keys are
  non-negative integers ordered as `compare` orders them, and its `append`
  adds the two coefficients.
- `Lm_parser.remove_production`, removing a name's last production, left
  the name bound to no productions, so the grammar went on treating it as a
  nonterminal: a syntax-error message no longer listed it among the
  possible tokens (#63). The name is now unbound again, and the grammar
  equals the one that never had the production. `Lm_map`'s `mapi_all`,
  which keeps an emptied binding, is unchanged. Nothing in metaprl calls
  `remove_production`.
- `Lm_imp_dag.node_rel` cached a relation it found by search as an edge in
  its first node's own lists (#64). So a query changed what
  `node_out_edges`, `node_in_edges`, the sweeps and `sort` return, and the
  cached edge outlived a `delete`: after `node_rel a c` (a < c through b)
  and `delete b`, `node_rel a c` still answered `LessThan`. The cache now
  has its own fields, cleared whenever an edge is added or a node deleted.
  `node_rel`'s answers are unchanged otherwise; metaprl's callers
  (`mllib/precedence.ml`, `auto_tactic.ml`) use only `node_rel`.
- `Lm_big_int`, the bignum under `Lm_num` (#65):
  - `div_big_int` was one too small in magnitude when the divisor was 1 or
    -1 (`-32565696657 / -1` gave `32565696656`): its binary search ran
    below the dividend, which is the quotient for those divisors.
  - `mod_big_int` gave the remainder the sign of the quotient, so
    `a = b * (a / b) + a mod b` failed whenever the divisor was negative
    (`-34063 mod -8` was `7`). The remainder now has the dividend's sign,
    as OCaml's `mod` does and as `div_big_int` truncates.
  - A zero result could be negative (`-5 * 0`, and zero quotients and
    remainders), which prints `0` but is not equal to zero and compares
    below it. Zero results are now `+0`.
  - `to_int32` dropped the sign, and `of_int32 Int32.min_int` did not
    terminate.
  `Lm_num` computes small operands with OCaml's `/` and `mod` and hands
  the rest to `Lm_big_int`, and it makes any product with an operand of
  2^15 or more a `Lm_big_int`. So before this it disagreed with itself at
  small sizes: `(-17) mod (-10)` was `-7`, while `(40000 * 3) mod (-7)` was
  `-6` where OCaml's `mod` gives `6`, and a large value times `0` was not
  equal to `0`. Both paths now agree. Not changed: `integer_big_int` raises for magnitudes of 2^30
  and above, on any word size.
- `Lm_int_util.log2` did not terminate for arguments of 2^61 and above (on
  a 64-bit system): it searched for the first `1 lsl j` above the
  argument, and `1 lsl 62` is `min_int` (#66). The search now stops at the
  largest power of two. Its callers are `Lm_large_array` and
  `Lm_large_array_weak`, with `Sys.max_array_length` and with the index
  given to `set`, so `set a (1 lsl 61) x` reached it.
- `Lm_cycle_dag` (#67): `equate` with one known name added the other to
  the class's names but not to its table, so `find` on the new name raised
  `Not_found`, and a later `insert` could close a cycle through it without
  raising `Cycle`. An `insert` that raised `Cycle` had already added leaves
  for some of its children. And `equate x x` on a new name listed `x`
  twice. Now the new name is added to the table, `insert` checks every
  child before changing anything, and `equate x x` lists `x` once. Nothing
  in metaprl or omake uses `Lm_cycle_dag`.
- `Lm_hashtbl_util.add_hashtbl dst src` gave `dst` src's oldest value for a
  key with shadowed bindings, not its current one (#68): it walked every
  binding with `Hashtbl.iter`, which presents a key's bindings newest
  first, removing and re-adding each. It now copies each key's current
  value. Nothing in libmojave, metaprl or omake calls it.
- `Lm_loop` (#70): an edge into the root made `create` raise
  `Invalid_argument "index out of bounds"`, and a listed node that the
  root does not reach gave wrong immediate dominators (with `0 > 1`,
  `1 > 3` and an unreachable `2 > 3`, the idom of `3` was `0`, not `1`),
  and on some graphs overflowed the stack. The depth-first walk took
  `sdno = 0` to mean "not visited", which the root and every unreached
  node also have. It now keeps its own visited marks, the vertex array
  holds only the nodes it reached, and predecessors it did not reach are
  ignored. A brute-force model over 1,500 random graphs agrees, with
  edges into the root and unreachable nodes listed.
- `Lm_loop.loop_nest` (#73) raised `Invalid_argument "build_trace"` when
  no node hung under the root (a root with no successors), kept only
  each node's innermost back edge (so a node closing two loops left the
  outer one out), and built a loop's body along the latch's
  immediate-dominator chain (so the nodes on a branch inside a loop were
  put outside it). It now computes natural loops: the body of a header is
  the header and every node that reaches one of its latches without
  passing it, and each node sits in the innermost body containing it. A
  model of natural loops over 1,500 random graphs agrees.
- `Lm_db.append_entry` on a new file wrote its entries with no file header
  (#71). `find_entry` then found none of them, and the next `remove` or
  `remove_entry`, seeing no header, truncated the file to the header
  alone, discarding them. `append_entry` now writes the header first on an
  empty file. omake, the user, calls only `add` and `find`, which were
  right.
- `Lm_parser` ended a parse early (#77). A state holding one complete item
  whose lookahead is only end-of-input is reduced without reading a token,
  and the parse returned that reduction's value. That is right for the
  start production `prog -> S $eof`, but with `S -> a` the parser accepted
  `aa` and `ab` as `S(a)`, reading one token and never reducing `prog`; and
  with `prog -> a prog | b $eof` it returned the inner `prog` for `ab`. The
  parse now ends only when the start symbol is reduced onto an empty stack.
  metaprl's `filter_grammar` runs theory grammars through `Parser.parse`.
- `Lm_lexer`'s delimiters that look at the next character (`\>`, `\y`,
  `\B`) never matched at the end of a clause (#83): `a\>` matched
  neither `a` nor `a b`. The clause's final state is reached only after
  the next character is read, and was dropped there; it is now recorded
  as a match that ends before that character. The marshalled types are
  unchanged (metaprl's magic check hashes them).
- `Lm_lexer`: a delimiter that looks at the previous character right
  after one that looks at the next, with no character between (`a\>*`,
  `a\>\<`, `\<{1}`), raised `Invalid_argument "close_next"` when lexed
  (#83). `add_clause` now refuses such a clause with a `Failure` that
  says to write the look back first (both test one boundary: `\>\>` is
  `\>`, and `\>\<` never matches). An interval no longer re-enters its
  body once its count reaches the maximum, and `r{0}` never enters it;
  neither path could finish a match.
- C stubs and the collector (#84). `lm_uname` (run by `Lm_uname` at
  start-up) and `ml_getrusage` assigned `Field(v, i) = caml_copy_...(...)`,
  where the field's address may be taken before the allocation moves `v`;
  they use `Store_field`. `caml_term_size` (run by `Lm_termsize` at
  start-up, on stdout and stderr) left `caml_alloc_small`'s fields
  uninitialised across `caml_failwith`, which allocates whenever stdout
  is not a terminal; it sets them first. And on Unix `ml_getrusage`
  printed `User: ... System: ...` to stderr on every call; it no longer
  does.
- `Lm_rprintf` and `Lm_format` printed ints through a C `int` (#87), so
  any value outside 32 bits came out wrong: `%d` of `min_int` with
  `%00.3d` gave `000`, `%i` of `max_int` gave `-1`, `%x` of `-1` gave
  `ffffffff`. `ml_print_int` now reads an `intnat`, adds the length
  modifier OCaml uses for it, and prints `u x X o` from the int's bits
  masked to its width, as `Printf` does (`%x` of `-1` is
  `7fffffffffffffff`). metaprl calls `Lm_rprintf` in 11 files.
- `Lm_lexer` looped forever on a `$` or `\'` that can repeat (`a$*`,
  `a\'*`, `a($)+`) at the end of input (#88): the end marker never runs
  out and the machine kept a transition on it. A scan now stops when it
  would read the end marker again from a state it already read it from.
  metaprl's lexer clauses use `$` only inside brackets, as a character.
- `Lm_num` at the int edges (#89). An `Int` holding `min_int` (from
  `num_of_int`, or arithmetic that lands on it) overflowed: `neg_num`,
  `abs_num` and `div_num min_int (-1)` returned `min_int`; they now
  return the bignum. `power_num` with a negative exponent counted the
  exponent down and never reached zero (it looped, allocating); it now
  raises `Invalid_argument`. metaprl's integer arithmetic uses `Lm_num`.
- `Lm_string_util.equal_substring s1 off s2` with a negative `off` passed
  its range check and read `s1` at `off` with `String.unsafe_get`,
  outside the string; with an empty `s2` it answered true (#90). It is
  now false for a negative offset. Nothing in libmojave or metaprl calls
  it.
- `Lm_index.filter_remove` (and `filter_remove_i` and the `_entry` forms)
  removed the key when the filter returned `Some` and kept it unchanged on
  `None`, discarding `Some`'s value (#96): the opposite of
  `Lm_map.filter_remove`, and the only reading under which the type
  `'a -> 'a option` means nothing. It now follows `Lm_map`: `None`
  removes, `Some d` keeps the key with `d`; `remove` and `remove_entry`
  are unchanged in effect. The interface now says so. Nothing in
  libmojave or metaprl calls it.
- `Lm_symbol.string_of_ext_symbol` and `Lm_symbol_hash.string_of_ext_symbol`
  appended a symbol's number without the underscore `string_of_symbol`
  puts after a name that ends in a digit, so different symbols printed
  the same: `("x1", 2)` and `("x", 12)` were both `x12` (#97). They now
  print `string_of_symbol`'s form (`x1_2`), quoted as before when it has
  other characters. `Lm_symbol` also had two identical definitions of
  it. Nothing in libmojave or metaprl calls it.
- `Lm_channel`'s buffer refill (#99) asked the reader for 4,096 bytes
  whatever the buffer's size, and a string channel's buffer is the string
  itself, so after `set_io_functions` on a string channel reading raised
  `Invalid_argument`. On Windows, in text mode, a full read ending in `\r`
  read one more byte one past the buffer, so a CRLF file whose `\r\n`
  straddled a 4,096-byte boundary raised. The refill now reads into the
  buffer it has and, in text mode, leaves room for that byte, as the
  lexer's refill already did.
- `Lm_glob`: a negated class `[!...]` was passed to the regex engine as a
  class containing `!` (#100), so `glob "[!a]*.ml"` returned `a.ml`, the
  one file it should exclude, and `GlobIgnore`/`GlobAllow` patterns with
  one misbehaved the same way. It is now translated to `[^...]`.
- `Lm_format` against `Format` (#101): `pp_print_break n o` handed
  `Lm_rformat` its two strings in the wrong order, so a break not taken
  printed `o` spaces instead of `n`. A flush or `print_newline` with a
  vbox, hvbox or hovbox open raised "unbalanced buffer" (it closed one
  zone and no margins); it now ends every open box, as `Format` does, and
  `close_box` with no box open is ignored, as in `Format`. In
  `Lm_rformat`, a break in a zone that cannot break (a linear zone, which
  is what `Lm_format`'s hbox is) printed a single space whatever its
  text, so a cut in an hbox printed a space; it now prints the break's
  not-taken text, as `Lm_rformat` already did when printing a linear
  zone. metaprl's display forms go through `Lm_rformat`; the existing
  `Lm_rformat` pins are unchanged.
- `Lm_fs_case_sensitive.case_sensitive` on macOS (#102) read the volume's
  capabilities 4 bytes off — its result header was an `unsigned long`
  where `getattrlist` writes a 4-byte length — and so answered wrongly:
  "case-sensitive" for this machine's case-insensitive volume. It also
  kept a pointer into the OCaml string while the runtime lock was
  released. The header is now 4 bytes and packed, the path is copied
  first, and `ATTR_VOL_INFO` is set as `getattrlist` requires. macOS is
  the only platform where it is available, and CI does not run there:
  the test's check is local.
- `Lm_unix_util.copy_file` raised `Unix.fchmod not implemented` on
  Windows, so it never copied a file there (#102, found by the new test's
  Windows jobs). It now sets the mode with `Unix.chmod` after closing the
  file on Windows, and with `Unix.fchmod` elsewhere as before.
- `Lm_thread_pool` (threads profile, #105): `waitpid id` waited only while
  the job was running, so on a job still queued (any job just created:
  the workers cannot take one until the main thread waits) it returned
  before the job had run. It now waits while the job is queued or running.
  A worker woke the main thread only when a visible job finished, so
  `waitpid` on an invisible job (`create false`) that was running never
  woke; every job's end now wakes it. Nothing in libmojave or metaprl
  calls it.
- `Lm_big_int.big_int_of_string` (#106): a decimal string with a leading
  zero lost the digit after it (`"0123"` was 23, `"-0123"` -23): the test
  for a `0b`/`0o`/`0x` prefix skipped two characters whatever followed.
  And `"-0"` made a negative zero, which printed `0` and was zero by
  `is_zero_big_int` but was not `eq_big_int` to 0 and compared below it.
  Both fixed. `Lm_num.num_of_string`, which metaprl uses, already
  normalized `"-0"`.
- `Lm_rawint` (#91): the signed cast tested whether the 64-bit value was
  negative instead of sign-extending from the precision's top bit, so a
  signed 8-, 16- or 32-bit value out of range stayed out of range: every
  constructor (`of_int Int8 true 200` was 200, not -56) and every
  overflowing operation (`Int8 127 + 1` was 128, not -128). `of_string`
  did not cast at all (`Int8` unsigned `"-1"` was -1, not 255). For
  unsigned 64-bit values, `abs` negated, `div` and `rem` divided signed
  (`max / 2` was 0) and `compare`, `min` and `max` reversed two values
  above 2^63. A signed `field` ORed the sign mask in whatever the field's
  top bit (`field 5 0 4` was -11, not 5); `set_field` did not cast, and a
  64-bit field shifted by 64. Through the cast, `Lm_fmarshal` read a
  negative signed 8-, 16- or 32-bit rawint back as positive. All now
  follow C's conversions; `test/test_rawint_model.ml` checks them against
  an Int64 model. metaprl's MCC FIR theory
  (`theories/experimental/mcc/fir/type/m_rawint.ml`) reduces rawint
  arithmetic with these functions.
- `Lm_float80.to_int` (and so `Lm_rawfloat.to_int`) returned
  `Int_val(val)` where it needed `Val_long`: an untagged machine word, not
  an OCaml int (7.0 read as 1) (#92). It now returns the truncated value,
  through `intnat` rather than a 32-bit C `int`. `Lm_rawfloat.of_rawint`
  of an unsigned 64-bit value at or above 2^63 negated the signed value
  instead of adding 2^64 (2^64 - 1 gave 1.0). `Lm_float80.to_string`
  printed `%Lg`, six significant digits, so `of_string (to_string x)` lost
  `x`; it now prints the fewest digits that read back exactly, and
  `of_string` reads with `strtold` rather than `strtod`. metaprl's MCC FIR
  theory stores a rawfloat in a term this way. `Lm_float80.compare`
  answered -1 whenever either side was NaN, so it was not an order; NaN
  now equals itself and is below every other value, as in OCaml's
  `compare`.
- `Lm_marshal_buf.Buf` never terminated on a write (#94): `create` set the
  block's end to 0 and nothing reset it, so the first `write`,
  `write_int`, `write_int2` or `write_tag` found no room, started a new
  64 KB block and retried, forever (one `write_int` reached 34 GB in 5 s).
  Blocks now end at the block size; `to_static` keeps only the written
  part of each block; a word that does not fit starts a new block (it
  could run past the end), and the reader moves to the next block for
  one; `write_int2` retried as `write_int`, losing its tag. Nothing in
  libmojave or metaprl calls it (`Lm_marshal_shared.XMarshal`, its client,
  exports nothing).
- `Lm_string_util` (#95): `strpat buf start len pat` compared an absolute
  position with the relative `len`, so a search from `start > 0` stopped
  `start` characters early. `split_mime_string` tested for `len_b - 2`
  characters left where a delimiter needs `len_b + 2`, so it read past
  the end: a body without a final delimiter raised "index out of
  bounds" (metaprl's HTTP server splits multipart bodies with it); it
  now returns the parts found. `concat_argv`, `string_argv` and
  `quote_string` left a string unquoted when its quotes balanced (`a"b
  c"d`, `'a b'`), but `parse_args` honours only a double quote that opens
  a word and no single quotes, so the string split in two. They now
  quote any string with white space or a quote, unless it is wrapped in
  double quotes, which the interface passes through as already quoted.
- `Lm_lexer.union` numbered the second lexer's clauses in reverse order
  (#78), so between two of its own clauses that match the same text the
  other one won. With `choose = max`, which metaprl's `filter_grammar`
  uses, a lexer adding `[a-z]+` and then `let` lexed `let` as the keyword
  alone and as the identifier after a union. The second lexer's clauses
  now keep their order.
- `Lm_lexer.search` and `searchto` did not find the first occurrence of a
  match, as the interface says (#80). Among the matches that started
  before the first one ended, they took the one that ended last: `>>` in
  `>>>` was found at offset 1, `ab|bcd` in `abcd` gave `bcd`, and `<<` in
  `<<<x>>>` at offset 1. They now try a match at each offset from the
  start and take the first offset where one is found, the longest match
  there. metaprl's `filter_grammar` uses `searchto` to find the end of a
  quotation.
- `Lm_lexer`'s `\( \)` arguments (#82). The branches of an alternation
  number their groups from the same start (they must have equal counts,
  and the arity counts the first), but `lex` reported each group by its
  position in the whole expression: `\(a\)\(b\)|\(c\)\(d\)` (arity 2)
  gave `["", "", "c", "d"]` on `cd`. And a group that took no part in the
  match was left out, so `\(a\)*b` (arity 1) gave `[]` on `b`. The i'th
  group of the branch that matched is now argument i, and the arguments
  are padded with `""` to the arity, in `lex`, `search` and `searchto`.
  metaprl's one lexer group (a quoted string) is unchanged.

### Tests

- `Lm_list_util` is pinned (`test/test_list_util.ml`, #21): slicing,
  searching, maps and folds, two- and three-list operations, set-like
  operations and association lists, including their exceptions on empty
  lists, out-of-range indexes and mismatched lengths.
- `Lm_rformat` is pinned (`test/test_rformat.ml`, #22): documents built from
  each zone and break kind, rendered as text at widths 80, 20, 10 and 4, the
  calls a backend printer receives (including tags and invisible text),
  buffer cloning and clearing, zone depth, and a marshal round trip.
- `Lm_array_util` is pinned (`test/test_array_util.ml`, #24): searching,
  `replace`, appends, `sub_map`, `collect` and `distinct`, including their
  exceptions on empty arrays and out-of-range indexes.
- `Lm_location` is pinned (`test/test_location.ml`, #26): creation, `dest_loc`,
  `bogus_loc`, printing (one line and several), `compare` and `union_loc`.
- `Lm_splay_table` is pinned (`test/test_splay_table.ml`, #28), the table
  metaprl's refiner uses for term tables: every operation of `TableSig` on
  several insertion orders and repeated keys, `union`, and a 200-key table
  after insertions and removals.
- The `Lm_rformat` HTML and TeX backends are pinned
  (`test/test_rformat_backends.ml`, #29): documents with special characters,
  breaks, indentation, tags and invisible zones, rendered as HTML (with and
  without a tagger) and as TeX at two widths, and `Lm_rformat_html.escape`.
- `Lm_rprintf` and `Lm_ref_util` are pinned (`test/test_rprintf.ml`, #31):
  `sprintf`/`bprintf` on each conversion, compared with `Printf.sprintf`, the
  string channel `stdstr`, the list printers, `output_rbuffer` and boxes.
  #33 adds `bprintf` without `%a`, `%t`, a `%a` printer that calls `sprintf`,
  and padded `%S`/`%B`, pinned before the fix.
- `Lm_thread_event` is pinned under the `threads` profile
  (`test/test_thread_event.ml`, #34): channels, `poll`, `sync`, `wrap`,
  `choose`, `select`, `sequence` and `sequence_final`, including a blocked
  `choose` completed by a sender and by a receiver, with each arm order.
- `Lm_thread_shell` is pinned (`test/test_thread_shell.ml`, #35): job
  creation, hidden and visible jobs, `get_pids`, `make_pid`, `with_pid`,
  `with_current`, `set_pid` and `create_or_find`, in both thread profiles.
- `Lm_thread_event` is pinned under null threads too
  (`test/test_thread_event_null.ml`, #39): a blocking `sync` raises, and a
  failed `sync` leaves nothing for a later peer.
- `Lm_debug` is pinned (`test/test_debug.ml`, #36): creating, loading,
  setting and listing named flags, a flag set before it is created
  (`set_possible_debug`), `debug_level`, `set_debug_flags` and `timing_wrap`.
- `Lm_string_set` is pinned (`test/test_string_set.ml`, #37): both string
  orders (length first, and `Stdlib.compare`), and the multi-value tables
  (`Lm_map.LmMakeList`), which no test exercised before. `mapi_all` can leave
  a key bound to an empty list, where `mem` is true and `find` raises
  `Not_found`; it is pinned as it stands.
- `Lm_trace` is pinned (`test/test_trace.ml`, #38): conversions, the maps,
  folds and iterations with and without depth, `fold_map`, `header_nodes`,
  `special_nodes` and `pp_print`, on one tree of three levels.
- Both linear sets are checked on composed operations
  (`test/test_linear_set_compose.ml`, #56): sets built by random histories
  of every operation, as the refiner builds them.
- `Lm_array_linear_set` and `Lm_splay_linear_set` are checked against a list
  model (`test/test_linear_set.ml`, #46): every operation, and indexing the
  results of `split`, `concat`, `append_list` and `lazy_sub_map`.
- `Lm_flags` is pinned (`test/test_flags.ml`, #47): registering, getting and
  setting flags, and `name=value` expressions with their errors.
- `Lm_file_util` is pinned (`test/test_file_util.ml`, #48): path parsing and
  building, and reading, writing and finding files. A path list cannot
  express an absolute path, so `path_dir "/usr/lib/x"` is `"usr/lib"`; pinned
  as it stands.
- The `MinimalSetSig` implementations are checked against a model
  (`test/test_min_sets.ml`, #49): `Lm_set`, `Lm_splay_set` (in two orders),
  `Lm_hash_set` and `Lm_small_set` over two bases.
- `Lm_dlist` is checked against a model (`test/test_dlist.ml`, #50): 30,000
  random inserts and deletes over 8 handles, the list read four ways after
  each step.
- `Lm_bitmatrix` is checked against a model (`test/test_bitmatrix.ml`, #51):
  30,000 random adds, removes and queries on matrices of random size.
- `Lm_index` is pinned (`test/test_index.ml`, #52): chains, lookups at one
  and several levels, removal, `filter_add` and persistence.
- `Lm_listbuf` is checked against a list model (`test/test_listbuf.ml`, #53):
  5,000 random histories of every operation.
- `Lm_serial_map` is checked against a model (`test/test_serial_map.ml`, #54):
  15,000 random adds and removes against an association list in insertion
  order.
- `Lm_graph` is checked against a model (`test/test_graph.ml`, #55): 10,000
  random node and edge additions and deletions, with degrees, neighbours,
  queries and depth-first reachability after each.
- `Lm_int_set` is pinned (`test/test_int_set.ml`, #40): sets, tables and
  multi-value tables over keys that include `min_int` and `max_int`.
- `Lm_printf_rbuffer` is pinned (`test/test_printf_rbuffer.ml`, #41): a
  document printed at the default width of 80.
- `Lm_imp_dag` is pinned (`test/test_imp_dag.ml`, #42): building, roots,
  sort, the sweeps, `node_rel` and `delete`. `node_rel` cached a derived
  relation as an edge in its first node's lists, so a query changed what
  `node_out_edges`, `node_in_edges` and the sweeps return; fixed in #64.
- `Lm_symbol_matrix` is pinned (`test/test_symbol_matrix.ml`, #43): the pair
  set and the symmetric and asymmetric pair tables, including `copy`,
  `filter_add`, `filter_remove`, `map` and `fold`. `create 0` makes a table
  whose first `add` raises `Division_by_zero`; pinned as it stands.
- `Lm_inet` is pinned over loopback (`test/test_inet.ml`, #44): serving on
  an ephemeral port, connecting, accepting, data both ways, the peer and
  local ports, and connecting to a closed port.
- `Lm_interval_set` is checked against a brute-force model
  (`test/test_interval_set.ml`, #45): both functors, every set operation,
  12,000 generated cases; the test prints the number of disagreements per
  operation.
- `Lm_field_table` is checked against models (`test/test_field_table.ml`,
  #61): 4,500 random steps for each of `FieldTable` and `FieldMTable`, with
  lookups, the index order of `to_list`, the iterators, `replace_ext` and
  `map` after each.
- The rest of `Lm_hash` is checked against models (`test/test_hash_cons.ml`,
  #62): `MakeHashCons` (dense indices, `get`, `fold`, `map_array`),
  `MakeHashMarshalEq` with a fine and a coarse equality (items marshalled
  before use included), `compare_int_list` and `hash_int_list`.
- `Lm_big_int` is checked against native ints (`test/test_big_int.ml`,
  #65): 4,000 random pairs for each operation, the division identity,
  identities beyond native ints, and `Lm_num`'s two paths.
- `Lm_symbol_hash` is checked against `Lm_symbol` (`test/test_symbol_hash.ml`,
  #66) on 3,000 random names, marshalled symbols included, and
  `Lm_int_util.log2` against a floor log2 at every power of two and its
  neighbours.
- `Lm_cycle_dag` is checked against a model (`test/test_cycle_dag.ml`, #67):
  4,800 random insert and equate steps, with the cycle refusals, `find` and
  the order `sort` gives.
- `Lm_hashtbl_util` is checked against a model (`test/test_hashtbl_util.ml`,
  #68), on tables with shadowed bindings.
- `Lm_arg` is pinned (`test/test_arg.ml`, #69): 25 argument vectors under
  both option modes, with every effect of the spec and every exception.
- `Lm_loop`'s dominators are checked against a brute-force model
  (`test/test_loop.ml`, #70), and the loop nest of one graph is pinned.
- `Lm_db` is checked against a model over a scratch file (`test/test_db.ml`,
  #71), with the predicate API on fixed histories.
- `Lm_attribute` is pinned (`test/test_attribute.ml`, #72): two downward
  attributes compose in the order they are applied, and `dest_core` and
  `dest_up` cache their results.
- `Lm_parse_id` is pinned (`test/test_parse_id.ml`, #74): a CVS `$Id$`
  string with a doubled space is malformed, as is a short one.
- `Lm_format_util` and `Lm_print_util` are pinned (`test/test_print_utils.ml`,
  #76): paragraphs at a narrow margin, the y formatter, and separated lists.
- `Lm_digraph` is checked against a model (`test/test_digraph.ml`, #57):
  8,000 random steps, coalescing and multi-edges included, with degrees,
  successors, predecessors, queries, paths and the depth-first orders after
  each.
- `Lm_large_array` and `Lm_large_array_weak` are checked against a model
  (`test/test_large_array.ml`, #58): 3,000 random sets each, with indices at
  the sizes where the arrays grow.
- `Lm_splay_table.MakeTable` (through `Lm_table_util.MakeTable`) is checked
  against a model (`test/test_table_compose.ml`, #59): 6,000 random steps
  over a pool of tables, older versions re-checked after later steps, and
  500 unions under a descending order.
- `Lm_string_hash` (`Lm_hash.MakeHashMarshal` over strings) is checked
  against a model (`test/test_string_hash.ml`, #60): 3,000 random strings,
  some marshalled before use, and 8 pairs of distinct strings with the same
  `Hashtbl.hash`, with intern, equal, compare, sets and tables after each.
- `Lm_parser` is checked against an Earley recognizer
  (`test/test_parser_model.ml`, #77): 300 random grammars (145 build, the
  rest are refused with a conflict), every string of up to 5 tokens,
  acceptance and the derivation the actions build, the same after
  `remove_production` and `union`, and 2,000 random expressions against a
  precedence-climbing evaluator.
- `Lm_lexer`'s zero-width delimiters are checked against a model
  (`test/test_lexer_anchors.ml`, #83): `^ \< \> \y \B \``` over `a`,
  space and newline in the random lexers of `test_lexer_model.ml`. With
  only `^` and `` \` `` the model agreed on every check; the delimiters
  that look at the next character did not, fixed above. Clauses that
  `add_clause` refuses are checked against the model's own rule.
- Three C stubs are called many times under a small minor heap
  (`test/test_cstubs.ml`, #84); the hazards above depend on evaluation
  order and on where a collection falls, so the test guards the results
  and does not show the hazards.
- `Lm_rprintf` and `Lm_format` are checked against `Printf`
  (`test/test_printf_model.ml`, #87): 6,000 random conversions, limited
  to specs whose meaning OCaml and C agree on.
- `Lm_lexer`'s `$` and `\'` are checked against a model
  (`test/test_lexer_eof.ml`, #88): matching the end marker consumes no
  text and counts as one more unit of length.
- `Lm_num` is checked against a separate bignum (`test/test_num_model.ml`,
  #89), itself checked against native ints first.
- `Lm_string_util` is checked against references
  (`test/test_string_model.ml`, #90).
- `Lm_lexer` is checked against a brute-force matcher
  (`test/test_lexer_model.ml`, #78): 300 random lexers of up to 4 random
  regular expressions and `\'`, every string of up to 5 characters, one
  call and a whole tokenization, the same after `remove_clause` and
  `union`. At the end of the input `\'` wins over an empty match by any
  clause; the model does the same.
- `Lm_position` is pinned (`test/test_position.ml`, #79): each
  constructor's location and printed form with `debug_pos` off and on, and
  2,000 random chains whose `loc_of_pos` is the same either way. No
  defect.
- `Lm_lexer.search`, `searchto` and `matches` are checked against a model
  (`test/test_lexer_search.ml`, #80): the random lexers of
  `test_lexer_model.ml` on every string of up to 5 characters, one call
  and `searchto` repeated to the end, and quotation-like delimiters under
  `choose = max`.
- `Lm_parser`'s precedence and associativity are checked against a model
  (`test/test_parser_prec.ml`, #81): 300 random tables of 1-4 levels
  (left, right or nonassoc) over six binary operators, 40 random token
  strings each, the parse tree against a precedence-climbing parser,
  where two operators of one nonassoc level side by side are a syntax
  error. No defect.
- `Lm_lexer`'s arguments are pinned (`test/test_lexer_args.ml`, #82).

- `Lm_rawint` is checked against a model (`test/test_rawint_model.ml`,
  #91): 3,000 cases per operation over every precision and signedness,
  half of them edge values, against Int64 with C's wrap-around, and an
  `Lm_fmarshal` round trip. Division by zero raises `Division_by_zero`;
  shift counts outside the width are not compared.
- `Lm_rawfloat` and `Lm_float80` are checked against OCaml's floats
  (`test/test_rawfloat_model.ml`, #92): 3,000 cases per operation,
  arithmetic to within one ulp (long double is 80-bit on x86-64 Linux and
  64-bit on Apple Silicon and MSVC), conversions and comparisons exactly.
- `Lm_splay` is checked against its stated semantics
  (`test/test_splay.ml`, #93): on 2,000 random search trees, `splay` at an
  element, between elements, below all and above all keeps the elements
  and their order, puts the cut between the two sides, and leaves both
  sides search trees; `splay_max` and `splay_min` return the extreme and
  the rest. No defect (a mutant of the zig-zag case fails 292 trees).
  The same file checks `Lm_rformat_raw`'s channel printer against its
  buffer printer and takes `Lm_thread_util`'s printer lock twice.
- `Lm_marshal_buf.Buf` is checked by round trip (`test/test_marshal_buf.ml`,
  #94): 300 random sequences (53,745 values) of ints, int2s, tagged values
  and byte strings, some longer than a block, read back in order. Values
  outside a word's bits lose the bits that do not fit; a tag above 255
  raises `Invalid_argument`.

- `Lm_index` is checked against a model trie (`test/test_index_model.ml`,
  #96): 1,200 random sequences of every add and remove form, single level
  and along a path, plain and `_i`, compared after each step by every
  (path, datum) pair.

- `Lm_symbol` is checked by property (`test/test_symbol_model.ml`, #97):
  on 3,000 random symbols, `add` inverts `string_of_symbol` (how metaprl
  prints a variable and reads it back) and `string_of_ext_symbol`;
  `compare_pair`/`compare_triple` are lexicographic; `new_symbol` and its
  variants give unused numbers; `new_name_gen`, `reintern` and
  `is_interned`; and the printers by pin.
- `Lm_symbol` and `Lm_symbol_hash` document `add`, `is_interned` and
  `reintern` in their interfaces (#111). The two `reintern`s differ:
  `Lm_symbol.reintern` is `add (to_string v)` and drops the number,
  `Lm_symbol_hash.reintern` returns the table's copy after unmarshaling
  and keeps it. Nothing calls either.

- `Lm_arg`'s folding forms are checked against its plain ones
  (`test/test_arg_fold.ml`, #98): on 2,000 random argv vectors per spec
  mode, `fold_argv` with the `*Fold` specs logs the same effects,
  anonymous arguments and exceptions as `parse_argv`. No defect (a mutant
  that passes `SetFold` false fails 75 and 275 vectors). Also the
  anonymous function's "rest" answer, and `fold`/`parse` on the
  program's own argv.

- The rest of `Lm_channel` is checked (`test/test_channel_rest.ml`, #99):
  `of_substring`, `input_entire_line` and `of_fun` by model (2,000 cases
  each), and locations under `of_loc_string`, `set_line` and
  `create_loc_string`, `lex_buffer`, `descr`, `set_io_functions` and a
  text-mode read across a buffer boundary by pin.

- The rest of `Lm_glob` is checked (`test/test_glob_rest.ml`, #100):
  `regex_of_shell_pattern` against a brute-force shell matcher (4,000
  pairs), and `glob_argv`, `list_dirs`, `list_dirs_rec`,
  `subdirs_of_dirs`, the glob options, `tilde_collapse` and `gethomedir`
  by pin, with output the same on every platform.

- `Lm_format` is checked against `Stdlib.Format`
  (`test/test_format_model.ml`, #101): on 2,000 random sequences of boxes,
  prints, breaks, newlines and extra closes, the same text (white space
  aside) at margins 1000, 30 and 10, and no exception; exact output where
  no break is taken; the setters, getters and output functions by pin.

- `Lm_nocompare`, `Lm_id`, `Lm_fs_case_sensitive` and the portable part of
  `Lm_unix_util` are checked by property (`test/test_os_small.ml`, #102).

- `Lm_printf`'s own wrappers are pinned (`test/test_printf_rest.ml`, #103):
  `out_channel_of_formatter`, `pp_print_any_list`, `eflush` and the
  global output functions. The rest of `Lm_printf` is OCaml's `Format`.

- `Lm_symbol_hash` is checked by property (`test/test_symbol_hash_model.ml`,
  #104): `add` inverts `string_of_symbol`; `compare` is a total order
  agreeing with `eq`, and `eq` symbols hash alike; `compare_pair`,
  `compare_triple` and `compare_lists` are lexicographic; fresh symbols,
  `new_name_gen`, and `reintern` keeps the symbol. No defect (a mutant
  `reintern` that drops the number fails 2,029 of 3,000).

- `Lm_thread_pool` is tested in both profiles (`test/test_thread_pool.ml`,
  `test/test_thread_pool_null.ml`, #105).

- The rest of `Lm_num` and `Lm_big_int` is checked by property
  (`test/test_num_rest.ml`, #106): comparisons, `is_zero`, `integer_num`,
  `is_integer_num`, `is_integer_big_int`, `neg_big_int`, `of_string`,
  `quo_big_int`/`rem_big_int`.

- `Lm_graph`'s traversals are checked (`test/test_graph_dfs.ml`, #107): on
  300 random graphs, `dfs_list` is a preorder from its start, `dfs_iter`
  and `dfs_fold` follow it, and `iter`/`fold` visit each node of `list`
  once. No defect (a postorder `dfs_iter` fails 211 graphs).

- `Lm_interval_set`'s `is_singleton`, `dest_singleton`, `is_total`,
  `max_set`, `is_enum` and `to_enum` join its model test
  (`test/test_interval_set.ml`, #108). No defect (mutants making each
  predicate false fail 14 to 3,000 cases).

- `Lm_parser.create_prec_lt` is checked (`test/test_parser_prec.ml`, #109):
  the same random precedence tables built top-down with it parse the same
  12,000 inputs as the precedence-climbing model. No defect (a mutant that
  makes it `create_prec_gt` fails 2,087).

- `Lm_rformat`'s `format_bound`, `format_azone`, `format_hspace`,
  `format_depth`, `format_flush` and `format_flush_popm` are pinned
  (`test/test_rformat_rest.ml`, #110).

- The rest of `Lm_string_util` is checked (`test/test_string_rest.ml`,
  #95): `parse_args` against `concat_argv`, `string_argv` and
  `quote_string`, the hex-name round trip, `hexify_sub` and `strpat` by
  model (3,000 cases each), and the escapes, trims, MIME splitting,
  tokens, `prepend`, `string_of_file` and the checked `make`/`blit`/`get`
  by pin.

### Behaviour that the tests record and that may be a bug

- `Lm_rawfloat`'s precision is a tag only: a `Single` value is not rounded
  to single precision, and arithmetic on it is done in long double
  (`test/test_rawfloat_model.ml`). `rem` raises `Failure "Not supported"`.
  `Lm_float80.blit_float80` asserts that a long double is at least 10
  bytes, which aborts where it is 8 (Apple Silicon, MSVC); nothing calls
  it.
- The argv quoting in `Lm_string_util` copies a backslash as an escape
  already written, which `parse_args` then reads as one, so a string
  with a backslash does not round-trip; and `parse_args "a\\ b"` (an
  escaped space outside quotes) raises `Invalid_argument`
  (`test/test_string_rest.ml`).
- `Lm_symbol.make "010" 0` (an all-digit name with a leading zero, number
  0) prints as `010`, which `add` reads as `("0", 10)`; `add` never makes
  such a symbol (`test/test_symbol_model.ml`). `Lm_printf` opens a file
  (`open_out`) but has no `close_out`.
- `Lm_format` lays lines out with `Lm_rformat`'s zones, not `Format`'s
  boxes: its vbox, hvbox and hovbox are one kind of zone, so where lines
  break differs from `Format`. Its tab boxes, `print_tab`, `set_tab` and
  `print_if_newline` do nothing, and `max_boxes`, the ellipsis and
  `max_indent` are stored but not applied (`test/test_format_model.ml`).
  `Lm_rformat.format_flush` closes one zone, though its comment says all.
- `Lm_lexer`: a group under `?` (`x\(a\)?\(b\)`) is accepted by
  `add_clause` and fails at the first `lex` with "mismatched argument
  counts": `?` is an alternation with the empty string (#82).
- `Lm_lexer`: a delimiter that looks at the next character (`\>`, `\y`,
  `\B`) at the end of a clause never matches (#83): `a\>` matches
  neither `a` nor `a b`, while `a\> ` matches `a ` in `a b`. The lexer
  reaches the clause's final state only after it has read the next
  character, and does not count it as a match.
- `Lm_lexer`: a delimiter that looks at the previous character reached
  right after one that looks at the next, with no character between
  (`a\>*`, `a\>\<`), raises `Invalid_argument "close_next"` when it is
  lexed (#83).
- C code that no build here compiles, read and not tested (#85). The dune
  build never defines `SSL_ENABLED` or `FAM_ENABLED`; the OMake build sets
  `FAM_ENABLED` where inotify exists, and metaprl sets `SSL_ENABLED =
  false`. `lm_notify.c`'s `om_notify_monitor_directory` passes
  `String_val(v_name)` and a pointer into the connection's custom block
  to FAM inside `caml_enter_blocking_section`, where another thread's
  collection may move either; the name should be copied first and the
  connection held outside the OCaml heap. Nothing in libmojave or metaprl
  calls `Lm_notify` (omake has its own copy). `lm_ssl.c`'s real code is
  compiled by neither build and was not read for the collector's rules.
- `Lm_string_util.c_escaped` writes C escapes (octal `\042` for a double
  quote, `\b` for backspace) and `unescape` reads OCaml's (decimal
  `\ddd`, no `\b`), so the two do not round-trip (#90). metaprl's display
  forms use `c_escaped`.
- `Lm_field_table.FieldMTable` assumes each internal name is added once. Two
  entries with one internal name make `to_list` raise `Failure
  "FieldMTable.to_list: some fields are missing"`, and `find_int` returns the
  later entry (#61).
- `Lm_arg` (#69): an option argument that is not a number (`-n x` for an
  `Int` option) escapes as `Failure "int_of_string"` (or
  `"float_of_string"`), not as `BogusArg`, so a caller that catches
  `BogusArg` to print its usage gets an uncaught exception instead. A lone
  `-`, often a name for standard input, is refused as an ambiguous option.
  `Lm_arg`'s user is omake, which carries its own copy.

## 1.0.0 (2026-10-28)

The first release. It is the 2017 library, refreshed for OCaml 4.14 and 5.4.

libmojave builds again, on both. Nothing in the public API was removed,
except `Lm_dll` (see below).

### Building

- Builds on OCaml 4.14 and 5.4 (#3, #4). OCaml 5 removed or renamed parts
  of the standard library and the C runtime API that the 2017 code used:
  - `Pervasives` is now `Stdlib`.
  - The C stubs use the `caml_`-prefixed runtime names; `uerror` is
    `caml_uerror` from OCaml 5 on.
  - `Format.bprintf` and `get_all_formatter_output_functions` are restored in
    `Lm_printf` with their OCaml 4.14 definitions, and the out-functions
    record carries OCaml 5's `out_indent`.
  - `lm_mmap` writes its out-of-heap string header with
    `Caml_out_of_heap_header`.
- A dune build (`lib/`, `config/`) alongside OMake, producing the same 108
  modules and the same C stubs (#4). `config/discover.ml` repeats OMake's C
  configuration checks. The OMake build remains, because MetaPRL builds
  libmojave as an OMake subdirectory.
- `dune build --profile threads` selects the system thread implementation;
  the default is the null implementation, as in OMake (#7).
- Builds on Windows with MinGW (#8). That build found a 64-bit Windows bug:
  custom-block callbacks used `long`, which is 32 bits on Win64, where OCaml's
  `intnat` is 64. `ssl_info_hash` truncated the pointer it hashed, and the
  Win32 `socklen_t` did not match Winsock.
- Builds on Windows with MSVC too (#13). `WIN32` is now defined on Windows, as
  OMake does, so MSVC compiles the Win32 branches.
- Warning flags in numeric form. Warnings added in OCaml 4.13 and later (67,
  68, 69, 70) are not errors.

### Fixed

- `Lm_config.code` was a NULL pointer instead of `ByteCode` or `NativeCode`:
  its C stubs returned `Int_val(0)` and `Int_val(1)` where `Val_int` was
  meant, and both are a raw 0. OCaml 4 ignored a pointer outside its heap;
  OCaml 5's garbage collector follows it and crashes the first full
  collection in any program that links `Lm_config` (all of libmojave is
  linked with `-linkall`, as MetaPRL's camlp5 drivers do). Before the fix,
  the value was never equal to either constructor. `test/test_config.ml`
  checks it as bytecode and as native code.

- `Lm_ctype`'s six C primitives (`is_alnum`, `is_digit`, `is_graph`,
  `is_print`, `is_upper`, `set_locale`) were declared but defined nowhere in
  libmojave, so a program linking `Lm_ctype` failed to link. They are now in
  `cutil/lm_ctype.c`, newly written from the C standard's `<ctype.h>` and
  `setlocale`; `test_ctype` checks every ASCII character. They follow the C
  library's locale tables, so platforms can differ: under MSVC's C runtime
  `is_print '\t'` is true (MinGW, Linux and macOS say false), and the MSVC
  build compares against its own expected file.

### Tests

- Pinning tests in `test/` (#5, #6, #7, #9, #11, #16) for
  `Lm_string_util`, `Lm_filename_util`, `Lm_glob`, `Lm_symbol`, `Lm_set`,
  `Lm_map`, `Lm_printf`, `Lm_lexer`, `Lm_parser`, `Lm_num`, `Lm_channel`,
  `Lm_thread`, `Lm_hash` and `Lm_fmarshal`.
  `Lm_marshal_buf` and `Lm_marshal_shared` (C stubs) are not pinned.
  - Each test records a function's output on chosen inputs, as generated from
    the code at the time; the tests do not specify what the output should be.
  - Each test was shown to fail when the code it covers was changed.
  - They run on Linux (OCaml 4.14 and 5.4) and Windows. The filename and glob
    tests have separate expected output for Windows.

### Not built

- `Lm_dll`. Its C side redirects `caml_local_roots` for stub code, and on
  OCaml 5 `CAMLparam` no longer reads that variable.

### Behaviour that the tests record and that may be a bug

None of these was changed. A fix will show up as a change to an expected file.

- `Lm_string_util.unescape` has no hex escapes (`"\x41"` becomes `"x41"`).
- `Lm_string_util.parse_args_list` does not group single quotes, and raises on
  `a\ b`.
- `Lm_glob.is_glob_string "{a,b}"` is false, although `glob` expands braces.
- `Lm_glob.glob` raises `Failure "…: bad match"` when nothing matches.
- `Lm_symbol.to_string (add "x_1")` is `"x_"`.
- `Lm_num.is_integer_num` is false for an integer too large for an `int`.
- `Lm_num.to_int32` wraps silently.
- `Lm_channel.tell` and `seek` raise `Unix_error(EINVAL, …)` on a string
  channel.
- `Lm_parser` accepts only when the start production consumes the
  end-of-input token itself.
- `Lm_fmarshal` writes an `Int` as 32 bits, so `Int (-1)` reads back as
  `Int 4294967295` and `Int max_int` is truncated.
- `Lm_hash.HashCode` gives `add_int (-1)` and `add_int max_int` the same
  code.

### Repository

- Commit, branch-name and pull-request checks run on every push (#1, #2).
