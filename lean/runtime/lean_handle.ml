(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

open Lean_io_error

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

(* Handles: Lean's [IO.FS.Handle]. A handle has an input channel if it can read
   and an output channel if it can write. A handle that does both has two
   descriptors for the same open file, which share its position, and each
   channel has its own buffer. The handle therefore keeps track of the position
   that Lean sees, and [reading] records which channel holds it.

   Lean closes a handle, flushing it, as soon as it is unreachable, and programs
   rely on this: for example, to read back a file written with [IO.FS.withFile],
   to take again a file lock that the handle held, or to let a child process see
   the end of its input. There is no reference counting here, so writes are
   flushed immediately instead, and the descriptors of a handle are closed once
   a collection has found the handle unreachable. [pipe] is set for the ends of
   the pipes to and from child processes.

   Most handles are dropped soon after they are created, as are those that
   [IO.FS.readFile] and [IO.FS.writeFile] open. A handle dropped before the
   first minor collection after its creation is found unreachable by that
   collection, which is cheap. Before an operation whose outcome depends on
   whether a dropped handle is still open, the runtime therefore runs a minor
   collection if a handle has been created since the last one ([close_young]). A
   handle that has survived a collection is found by a major collection.

   A finaliser is run by the domain that created the handle, the next time that
   domain polls. That domain may be asleep, or blocked on something that waits
   for the descriptor to be closed. Every open handle is therefore also recorded
   weakly in [handles], and whichever domain collects closes the handles that
   the collection found unreachable ([sweep]). *)

type channels =
  | Reads of In_channel.t
  | Writes of Out_channel.t
  | Both of
      { input : In_channel.t;
        output : Out_channel.t;
        mutable reading : bool
      }

(* The descriptors of a handle, to which both its finaliser and [handles] refer
   without referring to the handle. Whichever of the two comes first closes
   them, once ([release]). [file_lock] records whether the file lock ([flock])
   is held. [writes_pipe] is set for a handle that writes to a pipe, which is
   either the pipe to the standard input of a child or a FIFO. The reader of the
   pipe may be waiting for the end of its input. *)
type files =
  { open_channels : channels;
    writes_pipe : bool;
    mutable closed : bool; [@atomic]
    mutable file_lock : bool [@atomic]
  }

(* [lock] is held for each operation on the channels, for a whole line or a
   whole [read], as C's streams are locked for a whole [getline] or [fread].
   [seekable] is false for a pipe, a terminal or any other file whose position
   the handle does not keep. [ended] is the end-of-file indicator of the input.

   A handle is an external object in Lean, which [Lean_copy] and
   [Lean_share_common] must not enter. Sharing could replace a mutable record of
   the handle, such as [ended], by an equal block that belongs to Lean code. It
   would then replace the handle by a copy, which does not keep the descriptors
   open. Each handle is therefore created with [Lean_mark.external_object]. *)
type handle =
  { channels : channels;
    files : files;
    pipe : bool;
    seekable : bool;
    ended : Lean_stream.end_of_input;
    lock : Mutex.t
  }

(* How many open handles hold a file lock, and how many write to a pipe. *)
let held_locks = Atomic.make 0

let written_pipes = Atomic.make 0

(* The number of handles closed so far. *)
let released = Atomic.make 0

let holds_lock files holds =
  if Atomic.Loc.exchange [%atomic.loc files.file_lock] holds <> holds
  then if holds then Atomic.incr held_locks else Atomic.decr held_locks

let awaited () = Atomic.get written_pipes > 0 || Atomic.get held_locks > 0

let input_of_channels = function
  | Reads input | Both { input; _ } -> Some input
  | Writes _ -> None

let output_of_channels = function
  | Writes output | Both { output; _ } -> Some output
  | Reads _ -> None

let release files =
  if not (Atomic.Loc.exchange [%atomic.loc files.closed] true)
  then (
    holds_lock files false;
    if files.writes_pipe then Atomic.decr written_pipes;
    Option.iter In_channel.close_noerr (input_of_channels files.open_channels);
    Option.iter Out_channel.close_noerr
      (output_of_channels files.open_channels);
    Atomic.incr released)

type registered =
  { owner : handle Weak.t;
    owned : files
  }

(* The open handles, with the number that there were at the last [sweep] and the
   number added since. *)
let handles : registered list Atomic.t = Atomic.make []

let any_open () = not (List.is_empty (Atomic.get handles))

let kept_handles = Atomic.make 0

let added_handles = Atomic.make 0

(* [sweep_lock] is held by a [sweep] while it closes the handles that it found,
   and [sweeps] counts the sweeps under way. A domain that has run out of
   descriptors waits for those sweeps before it tries again
   ([retry_out_of_files]). *)
let sweep_lock = Mutex.create ()

let sweeps = Atomic.make 0

(* Closes the handles that a collection has found unreachable. The list is only
   rebuilt if there are some. In either case, the next sweep by [register] is
   due once the list has doubled again. *)
let sweep () =
  let dropped entry = not (Weak.check entry.owner 0) in
  let rec closing () =
    let all = Atomic.get handles in
    if not (List.exists dropped all)
    then (
      Atomic.set kept_handles (List.length all);
      Atomic.set added_handles 0)
    else
      let dropped, kept = List.partition dropped all in
      if Atomic.compare_and_set handles all kept
      then (
        Atomic.set kept_handles (List.length kept);
        Atomic.set added_handles 0;
        List.iter (fun entry -> release entry.owned) dropped)
      else closing ()
  in
  Atomic.incr sweeps;
  Fun.protect
    ~finally:(fun () -> Atomic.decr sweeps)
    (fun () -> Mutex.protect sweep_lock closing)

(* [handles] is swept when it has grown to twice its size at the last sweep, so
   that it does not keep the handles closed by their finalisers indefinitely. On
   average, the creation of each handle pays for examining one other. *)
let rec register entry =
  let all = Atomic.get handles in
  if not (Atomic.compare_and_set handles all (entry :: all))
  then register entry
  else if
    Atomic.fetch_and_add added_handles 1 > Int.max 100 (Atomic.get kept_handles)
  then sweep ()

let close_unreachable () =
  Lean_task.collect ();
  sweep ()

(* The number of minor collections so far. A major collection ends with a minor
   one, so the number changes whenever a collection of either kind ends. *)
let collections () = (Gc.quick_stat ()).minor_collections

(* The value of [collections ()] when the newest handle was created, and at the
   last sweep by [sweep_if_collected]. *)
let newest_handle = Atomic.make (-1)

let swept_at = Atomic.make 0

(* Sweeps the handles if a collection has ended since they were last swept here.
   The collection may be one that the program's own allocation caused, or that
   [Lean_task] ran for its own purposes. *)
let sweep_if_collected () =
  let now = collections () in
  if Atomic.exchange swept_at now <> now then sweep ()

let close_young () =
  if Atomic.get newest_handle = collections () then Gc.minor ();
  sweep_if_collected ()

let close_unreachable_if_due () =
  if Atomic.get newest_handle = collections ()
  then Gc.minor ()
  else ignore (Lean_task.collect_if_due () : bool);
  sweep_if_collected ()

(* The number of handles created since the last collection, which is not exact
   when several domains create handles. Once there are [max_young_handles] of
   them, the next handle to be created first closes those that have been dropped
   ([close_young]). A program that opens many files in turn and allocates little
   would otherwise keep the descriptors of all the handles that it has dropped,
   and the buffers of their channels, until the minor heap is full or no
   descriptor is left. *)
let young_handles = Atomic.make 0

let max_young_handles = 256

let longest_wait = 1.

(* The channels of a handle may seek on a regular file or a block device.
   [lseek] also succeeds on other files, such as /dev/null, without moving to
   the requested position, which a channel treats as a failure. *)
let make_handle ?(pipe = false) channels =
  if Atomic.get young_handles >= max_young_handles then close_young ();
  let fd =
    match channels with
    | Reads input | Both { input; _ } -> Unix.descr_of_in_channel input
    | Writes output -> Unix.descr_of_out_channel output
  in
  let kind =
    match Unix.LargeFile.fstat fd with
    | stats -> Some stats.st_kind
    | exception Unix.Unix_error _ -> None
  in
  let seekable =
    (not pipe)
    &&
    match kind with
    | Some (S_REG | S_BLK) -> true
    | Some (S_DIR | S_CHR | S_LNK | S_FIFO | S_SOCK) | None -> false
  in
  let writes_pipe =
    (pipe || kind = Some Unix.S_FIFO)
    && Option.is_some (output_of_channels channels)
  in
  let files =
    { open_channels = channels; writes_pipe; closed = false; file_lock = false }
  in
  if writes_pipe then Atomic.incr written_pipes;
  let handle =
    Lean_mark.external_object
      { channels;
        files;
        pipe;
        seekable;
        ended = Lean_stream.end_of_input fd;
        lock = Mutex.create ()
      }
  in
  let owner = Weak.create 1 in
  Weak.set owner 0 (Some handle);
  register { owner; owned = files };
  (* The number is read after the handle has been allocated. If a collection ran
     in between, the handle is wrongly treated as young, which only costs a
     minor collection. *)
  let now = collections () in
  if Atomic.exchange newest_handle now = now
  then Atomic.incr young_handles
  else Atomic.set young_handles 1;
  (* Run once the weak pointer has been cleared. With [Gc.finalise], the
     finaliser would keep the handle alive, so that [sweep] would not see it
     dropped until the domain that created it had polled. *)
  Gc.finalise_last (fun () -> release files) handle;
  handle

let using (value : 'a) f =
  match f () with
  | result ->
    ignore (Sys.opaque_identity value : 'a);
    result
  | exception exn ->
    ignore (Sys.opaque_identity value : 'a);
    raise exn

let retry_out_of_files ?(out_of_files = is_out_of_files) f =
  let rec retry closed =
    match f () with
    | result -> result
    | exception e when out_of_files e ->
      (* A minor collection finds the handles that were dropped young, and costs
         little. A major collection, whose cost grows with the heap, only runs
         if that closed nothing. *)
      close_young ();
      if Atomic.get released = closed then close_unreachable ();
      if Atomic.get sweeps > 0 then Mutex.protect sweep_lock ignore;
      let now = Atomic.get released in
      if now = closed then raise e else retry now
  in
  retry (Atomic.get released)

(* [poll], which [Unix] does not provide and which works for any descriptor.
   Reports whether there is something to read from the descriptor, or the end of
   its input, waiting at most the given number of milliseconds. See
   [lean_file_stubs.c]. *)
external wait_readable : Unix.file_descr -> int -> bool = "lean_wait_readable"

(* As [wait_readable], waiting at most [timeout] seconds. *)
let readable fd ~timeout = wait_readable fd (Float.to_int (timeout *. 1000.))

(* Called by a read from a child process each time there is nothing to read yet
   (see [Lean_stream.read_bytes]). Waits for some time for the child to write or
   to exit, and returns in either case. The child may be waiting for the end of
   its own input, whose handle Lean would have closed when it was dropped. If
   nothing has arrived and an open handle may be awaited ([awaited]), the
   unreachable handles are therefore closed by a collection. This is done after
   a millisecond, and then periodically for as long as the read waits, with the
   interval doubling each time from a hundredth of a second up to
   [longest_wait], since another task may drop a handle in the meantime. The
   first millisecond gives the task that writes the input of the child, as in
   [IO.Process.output], time to finish and drop the handle. A collection run
   while that task still has the handle would move the handle to the major heap,
   where only a major collection finds it. *)
let wait_for_pipe channel =
  let descriptor = Unix.descr_of_in_channel channel in
  let timeout = ref 0. in
  fun () ->
    if not (readable descriptor ~timeout:!timeout)
    then
      if !timeout = 0.
      then timeout := 0.001
      else (
        if awaited () then close_unreachable_if_due ();
        timeout := Float.min longest_wait (Float.max 0.01 (2. *. !timeout)))

(* Channels for a descriptor of any kind, created in the same way as by
   [Stdlib]. [Unix.in_channel_of_descr] rejects a directory, which C's [fopen]
   opens (reading from it then fails). *)
external in_channel_of_descr : Unix.file_descr -> In_channel.t
  = "caml_ml_open_descriptor_in"

external out_channel_of_descr : Unix.file_descr -> Out_channel.t
  = "caml_ml_open_descriptor_out"

let handle_of_descr fd (flags : Unix.open_flag list) =
  match
    if List.mem Unix.O_RDWR flags
    then
      let output = Unix.dup ~cloexec:true fd in
      Both
        { input = in_channel_of_descr fd;
          output = out_channel_of_descr output;
          reading = true
        }
    else if List.mem Unix.O_WRONLY flags
    then Writes (out_channel_of_descr fd)
    else Reads (in_channel_of_descr fd)
  with
  | channels -> make_handle channels
  | exception exn ->
    Unix.close fd;
    raise exn

let pipe_to_child fd =
  make_handle ~pipe:true (Writes (Unix.out_channel_of_descr fd))

(* Reading from a child does not block in the channel, where nothing could be
   done for a child that waits for the end of its own input (see
   [wait_for_pipe]). Only this process has the end that it reads from, so making
   that end non-blocking does not affect the child. *)
let pipe_from_child fd =
  Unix.set_nonblock fd;
  make_handle ~pipe:true (Reads (Unix.in_channel_of_descr fd))

let open_handle path flags =
  protect ~file:path (fun () ->
      retry_out_of_files (fun () ->
          let fd = Unix.openfile path (Unix.O_CLOEXEC :: flags) 0o666 in
          handle_of_descr fd flags))

(* Lean's [IO.FS.Mode]. *)
type mode =
  | Read
  | Write
  | Write_new
  | Read_write
  | Append

let mode_of_int mode =
  match tag mode with
  | 0 -> Read
  | 1 -> Write
  | 2 -> Write_new
  | 3 -> Read_write
  | 4 -> Append
  | _ -> invalid_arg "Lean_handle.mode_of_int"

(* The flags that C's [fopen] gives to [open]. *)
let open_flags : mode -> Unix.open_flag list = function
  | Read -> [O_RDONLY]
  | Write -> [O_WRONLY; O_CREAT; O_TRUNC]
  | Write_new -> [O_WRONLY; O_CREAT; O_TRUNC; O_EXCL]
  | Read_write -> [O_RDWR]
  | Append -> [O_WRONLY; O_CREAT; O_APPEND]

let lean_io_prim_handle_mk path mode =
  without_nul [path] @@ fun () ->
  open_handle path (open_flags (mode_of_int mode))

(* Moves the input channel to [pos], discarding its buffered input, which the
   output channel may have overwritten. A seek within the buffer would keep the
   buffer, so the channel first seeks beyond it. *)
let resync_input channel pos =
  In_channel.seek channel (Int64.add pos (Int64.of_int 65537));
  In_channel.seek channel pos

(* Runs [f] on the channels of the handle with its lock held. *)
let locked handle f : _ io =
  using handle (fun () ->
      protect (fun () ->
          Mutex.protect handle.lock (fun () -> f handle.channels)))

let input_of handle f : _ io =
  locked handle (fun channels ->
      let input =
        match channels with
        | Reads input -> input
        | Both ({ input; output; reading } as both) ->
          if (not reading) && handle.seekable
          then (
            Out_channel.flush output;
            resync_input input (Out_channel.pos output));
          both.reading <- true;
          input
        | Writes _ -> raise (Unix.Unix_error (EBADF, "read", ""))
      in
      let wait = if handle.pipe then Some (wait_for_pipe input) else None in
      f ?wait input)

let output_of handle f : _ io =
  locked handle (fun channels ->
      let output =
        match channels with
        | Writes output -> output
        | Both ({ input; output; reading } as both) ->
          if reading && handle.seekable
          then Out_channel.seek output (In_channel.pos input);
          both.reading <- false;
          output
        | Reads _ -> raise (Unix.Unix_error (EBADF, "write", ""))
      in
      f output;
      Out_channel.flush output)

(* The position of a flushed handle. The position of the output is obtained from
   the system, because in append mode the system writes at the end of the file,
   wherever that is at the time, and the channel does not know where that
   was. *)
let position = function
  | Reads input | Both { input; reading = true; _ } -> In_channel.pos input
  | Writes output | Both { output; reading = false; _ } ->
    Unix.LargeFile.lseek (Unix.descr_of_out_channel output) 0L SEEK_CUR

(* The file descriptor that writes, if any. *)
let descriptor = function
  | Writes output | Both { output; _ } -> Unix.descr_of_out_channel output
  | Reads input -> Unix.descr_of_in_channel input

let lean_io_prim_handle_read handle count =
  match Lean_stream.usize_to_int count with
  | 0 -> Ok (Lean_sarray.Byte_array.empty ())
  | count ->
    input_of handle (fun ?wait input ->
        Lean_stream.read_bytes ?wait handle.ended input count)

let lean_io_prim_handle_get_line handle =
  input_of handle (fun ?wait input ->
      Lean_stream.read_line ?wait handle.ended input)

(* Writes [size] bytes to the handle with [output], then flushes it. *)
let write_with handle ~size output =
  match handle.channels with
  | Reads _ -> Lean_stream.no_writes ~size
  | Writes _ | Both _ -> output_of handle output

let lean_io_prim_handle_write handle bytes =
  write_with handle ~size:(Lean_sarray.size bytes) (fun output ->
      Lean_stream.output_byte_array output bytes)

let lean_io_prim_handle_put_str handle string =
  write_with handle ~size:(String.length string) (fun output ->
      Out_channel.output_string output string)

let lean_io_prim_handle_flush handle =
  locked handle (fun channels ->
      match channels with
      | Writes output | Both { output; _ } -> Out_channel.flush output
      | Reads _ -> ())

(* For a handle that cannot seek, only the system is asked to seek. As with C's
   [fseek], this fails for a pipe and succeeds for /dev/null, for example. A
   successful [fseek] clears the end-of-file indicator. *)
let lean_io_prim_handle_rewind handle =
  locked handle (fun channels ->
      (if not handle.seekable
       then
         ignore (Unix.LargeFile.lseek (descriptor channels) 0L SEEK_SET : int64)
       else
         match channels with
         | Reads input -> resync_input input 0L
         | Writes output -> Out_channel.seek output 0L
         | Both ({ input; output; _ } as both) ->
           Out_channel.seek output 0L;
           resync_input input 0L;
           both.reading <- true);
      Lean_stream.clear_end_of_input handle.ended)

(* [ftruncate] at the current position. Lean passes the result of C's [ftello],
   which is -1 for a file that has no position, such as a pipe. [ftruncate] then
   fails with [EINVAL]. *)
let lean_io_prim_handle_truncate handle =
  locked handle (fun channels ->
      (match channels with
      | Writes output | Both { output; _ } -> Out_channel.flush output
      | Reads _ -> ());
      let pos =
        try position channels with Unix.Unix_error (ESPIPE, _, _) -> -1L
      in
      Unix.LargeFile.ftruncate (descriptor channels) pos;
      match channels with
      | Reads input | Both { input; _ } -> resync_input input pos
      | Writes _ -> ())

let lean_io_prim_handle_is_tty handle =
  let tty =
    using handle (fun () ->
        match handle.channels with
        | Reads input | Both { input; _ } -> In_channel.isatty input
        | Writes output -> Out_channel.isatty output)
  in
  untag (Bool.to_int tty)

(* The operations of [flock], in the order of the table in
   [lean_file_stubs.c]. *)
type lock_operation =
  | Unlock
  | Shared
  | Exclusive

(* [flock], which [Unix] does not provide. The lock belongs to the open file,
   which the two descriptors of a handle share. The call does not wait for the
   lock. *)
external flock : Unix.file_descr -> lock_operation -> unit = "lean_flock"

let lock_for ~exclusive = if tag exclusive <> 0 then Exclusive else Shared

(* Whether [operation] could be done immediately. If not, the lock is held
   through another open file. *)
let try_flock handle operation =
  match flock (descriptor handle.channels) operation with
  | () ->
    holds_lock handle.files
      (match operation with Unlock -> false | Shared | Exclusive -> true);
    true
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false

(* The lock may be held by a handle that the program has dropped, which Lean
   would have closed, releasing the lock. If the lock is held and another handle
   of this process holds a lock, the unreachable handles are therefore closed by
   a collection before the lock is tried again. There is no other way to know
   whether that handle has been dropped in the meantime, so a program that
   repeatedly tries to take a lock held by another process, while itself holding
   another lock, collects each time. With [wait], the lock is then tried
   repeatedly, after a slightly longer delay each time, with a collection from
   time to time as in [Lean_process.wait_for_exit], since another task may drop
   a handle in the meantime. Nothing that other tasks need is held. Returns
   whether the lock was taken. *)
let lock handle operation ~wait =
  using handle (fun () ->
      let collected () =
        if Atomic.get held_locks > if handle.files.file_lock then 1 else 0
        then close_unreachable ()
        else close_unreachable_if_due ()
      in
      let rec poll ~delay ~until_collection ~interval =
        if not (try_flock handle operation)
        then
          if until_collection <= 0.
          then (
            close_unreachable_if_due ();
            poll ~delay ~until_collection:interval
              ~interval:(Float.min longest_wait (2. *. interval)))
          else (
            Unix.sleepf delay;
            poll
              ~delay:(Float.min 0.02 (1.5 *. delay))
              ~until_collection:(until_collection -. delay)
              ~interval)
      in
      try_flock handle operation
      || (collected ();
          try_flock handle operation)
      || wait
         &&
         (poll ~delay:0.001 ~until_collection:0.01 ~interval:0.02;
          true))

let lean_io_prim_handle_lock handle exclusive : unit io =
  protect (fun () ->
      ignore (lock handle (lock_for ~exclusive) ~wait:true : bool))

let lean_io_prim_handle_try_lock handle exclusive : bool io =
  protect (fun () -> lock handle (lock_for ~exclusive) ~wait:false)

let lean_io_prim_handle_unlock handle : unit io =
  using handle (fun () ->
      protect (fun () -> ignore (try_flock handle Unlock : bool)))
