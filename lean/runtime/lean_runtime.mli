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

(** The Lean runtime, for Lean code compiled by OxCaml.

    Each function named [lean_...] implements the Lean runtime function of the
    same name (see Lean's [lean.h]), with OxCaml values in place of Lean
    objects; those named after functions of C's mathematical library implement
    those, and those named [oxcaml_...] are for the compiler. The compiler
    finds all of them by name in this interface, and calls them as the
    [@[extern]] declarations in Lean say:

    - boxed Lean values are OxCaml values;

    - [UInt8], [UInt16], [UInt32], [Bool] and [Char] are [int#], and the signed
      [Int8], [Int16] and [Int32] are held in them as their bit patterns;

    - [UInt64] and [Int64] are [int64_u], [USize] and [ISize] are
      [nativeint_u], [Float] is [float#] and [Float32] is [float32_u];

    - erased and [Void] parameters are absent; a function left with no
      parameters takes [unit].

    This interface is for code that the compiler generates, not for OxCaml
    code: Lean's type checker has checked the calls, and the types here say
    how values are represented and little about what they are. OxCaml code
    uses [Lean_types] and the interfaces that the exporter generates.

    Some types here are more precise than those of the implementation, which
    takes any value: every array is an ['a lean_array] of what it holds, and
    slices and substrings have abstract types. *)

(** A Lean [Nat]: an immediate if it fits an OxCaml [int], and otherwise a block
    that only [Lean_nat] reads. *)
type nat = Obj.t

(** A Lean [Int], represented as a [nat] is. *)
type lean_int = Obj.t

(** A Lean [String.Slice]. *)
type slice = Lean_nat.slice

(** A Lean [Substring.Raw]. *)
type substring

(** The sum of two natural numbers: [Nat.add]. *)
val lean_nat_add : nat -> nat -> nat

(** A natural number plus one: [Nat.succ], which has no [@[extern]] but is
    Lean's [lean_nat_succ]. *)
val lean_nat_succ : nat -> nat

(** The difference of two natural numbers, and zero if the second is the
    greater: [Nat.sub]. *)
val lean_nat_sub : nat -> nat -> nat

(** A natural number minus one, and zero for zero: [Nat.pred]. *)
val lean_nat_pred : nat -> nat

(** The product of two natural numbers: [Nat.mul]. *)
val lean_nat_mul : nat -> nat -> nat

(** The quotient of two natural numbers, rounded down, and zero for a zero
    divisor: [Nat.div]. *)
val lean_nat_div : nat -> nat -> nat

(** The quotient of two natural numbers, the first a multiple of the second:
    [Nat.divExact]. Computed as [lean_nat_div]. *)
val lean_nat_div_exact : nat -> nat -> nat

(** The remainder of the division of two natural numbers, and the dividend for a
    zero divisor: [Nat.mod]. *)
val lean_nat_mod : nat -> nat -> nat

(** Whether two natural numbers are equal: [Nat.decEq] and [Nat.beq]. *)
val lean_nat_dec_eq : nat -> nat -> int#

(** Whether one natural number is less than another: [Nat.decLt]. *)
val lean_nat_dec_lt : nat -> nat -> int#

(** Whether one natural number is at most another: [Nat.decLe] and [Nat.ble]. *)
val lean_nat_dec_le : nat -> nat -> int#

(** The bitwise and of two natural numbers: [Nat.land]. *)
val lean_nat_land : nat -> nat -> nat

(** The bitwise or of two natural numbers: [Nat.lor]. *)
val lean_nat_lor : nat -> nat -> nat

(** The bitwise exclusive or of two natural numbers: [Nat.xor]. *)
val lean_nat_lxor : nat -> nat -> nat

(** The first natural number shifted left by the second: [Nat.shiftLeft]. An
    internal panic if a number other than zero is shifted by more than
    [2^32 - 1] bits. *)
val lean_nat_shiftl : nat -> nat -> nat

(** The first natural number shifted right by the second: [Nat.shiftRight]. *)
val lean_nat_shiftr : nat -> nat -> nat

(** The first natural number to the power of the second: [Nat.pow]. An internal
    panic for an exponent above [2^32 - 1], unless the base is zero or one. *)
val lean_nat_pow : nat -> nat -> nat

(** The first natural number to the power of the second, modulo the third, and
    without the modulo for a zero modulus: [Nat.powMod]. *)
val lean_nat_powmod : nat -> nat -> nat -> nat

(** The greatest common divisor of two natural numbers: [Nat.gcd]. *)
val lean_nat_gcd : nat -> nat -> nat

(** The position of the highest bit set of a natural number, and zero for zero:
    [Nat.log2]. *)
val lean_nat_log2 : nat -> nat

(** The number of trailing zero bits of a natural number, and zero for zero:
    [Nat.trailingZeros]. *)
val lean_nat_trailing_zeros : nat -> nat

(** The hash of a natural number: [Lean.Literal.natHash]. *)
val lean_nat_hash : nat -> int64_u

(** The decimal digits of a natural number, small or big: [Nat.bigToDecimal]. *)
val lean_nat_big_to_decimal : nat -> string

(** The natural number of a string of decimal digits, for the compiler's [Nat]
    literals that are not immediates, as Lean's [lean_cstr_to_nat]. An internal
    panic for any other string. *)
val oxcaml_cstr_to_nat : string -> nat

(** The natural number that a slice of decimal digits, with single underscores
    between them, denotes, or [None]: [String.Slice.toNat?]. *)
val lean_string_slice_to_nat : slice -> nat option

(** The number of bits of a word, 64: [System.Platform.getNumBits]. *)
val lean_system_platform_nbits : unit -> nat

(** The tag of a block, or the low 32 bits of the value of an immediate:
    [getObjTagNat]. *)
val lean_obj_tag_nat : Obj.t -> nat

(** A natural number as an integer: [Int.ofNat]. *)
val lean_nat_to_int : nat -> lean_int

(** [-(n + 1)] for a natural number [n]: [Int.negSucc]. *)
val lean_int_neg_succ_of_nat : nat -> lean_int

(** The negation of an integer: [Int.neg]. *)
val lean_int_neg : lean_int -> lean_int

(** The sum of two integers: [Int.add]. *)
val lean_int_add : lean_int -> lean_int -> lean_int

(** The difference of two integers: [Int.sub]. *)
val lean_int_sub : lean_int -> lean_int -> lean_int

(** The product of two integers: [Int.mul]. *)
val lean_int_mul : lean_int -> lean_int -> lean_int

(** The quotient of two integers, rounded towards zero, and zero for a zero
    divisor: [Int.tdiv]. *)
val lean_int_div : lean_int -> lean_int -> lean_int

(** The quotient of two integers, the first a multiple of the second:
    [Int.divExact]. Computed as [lean_int_div]. *)
val lean_int_div_exact : lean_int -> lean_int -> lean_int

(** The remainder of the division of two integers rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [Int.tmod]. *)
val lean_int_mod : lean_int -> lean_int -> lean_int

(** The Euclidean quotient of two integers, whose remainder is never negative,
    and zero for a zero divisor: [Int.ediv]. *)
val lean_int_ediv : lean_int -> lean_int -> lean_int

(** The Euclidean remainder of two integers, which is never negative, and the
    dividend for a zero divisor: [Int.emod]. *)
val lean_int_emod : lean_int -> lean_int -> lean_int

(** Whether two integers are equal: [Int.decEq]. *)
val lean_int_dec_eq : lean_int -> lean_int -> int#

(** Whether one integer is less than another: [Int.decLt]. *)
val lean_int_dec_lt : lean_int -> lean_int -> int#

(** Whether one integer is at most another: [Int.decLe]. *)
val lean_int_dec_le : lean_int -> lean_int -> int#

(** Whether an integer is not negative: [Int.decNonneg]. *)
val lean_int_dec_nonneg : lean_int -> int#

(** The absolute value of an integer, as a natural number: [Int.natAbs]. *)
val lean_nat_abs : lean_int -> nat

(** An integer as a natural number, and zero if it is negative, as Lean's
    [lean_int_to_nat]: [Int.toNat]. *)
val lean_int_to_nat : lean_int -> nat

(** The number of trailing zero bits of an integer, and zero for zero:
    [Int.trailingZeros]. *)
val lean_int_trailing_zeros : lean_int -> nat

(** The decimal form of an integer, small or big, with [-] if it is negative. No
    Lean declaration names it. *)
val lean_int_big_to_decimal : lean_int -> string

(** The integer of a string of decimal digits with an optional [-] before them,
    as Lean's [lean_cstr_to_int]. An internal panic for any other string. *)
val lean_cstr_to_int : string -> lean_int

(** The low 8 bits of a natural number, as a [UInt8]: [UInt8.ofNat] and
    [UInt8.ofNatLT]. *)
val lean_uint8_of_nat : nat -> int#

(** The low 16 bits of a natural number, as a [UInt16]: [UInt16.ofNat] and
    [UInt16.ofNatLT]. *)
val lean_uint16_of_nat : nat -> int#

(** The low 32 bits of a natural number, as a [UInt32]: [UInt32.ofNat] and
    [UInt32.ofNatLT]. *)
val lean_uint32_of_nat : nat -> int#

(** The low 64 bits of a natural number, as a [UInt64]: [UInt64.ofNat] and
    [UInt64.ofNatLT]. *)
val lean_uint64_of_nat : nat -> int64_u

(** The low 64 bits of a natural number, as a [USize]: [USize.ofNat] and
    [USize.ofNatLT]. *)
val lean_usize_of_nat : nat -> nativeint_u

(** A [UInt8] from a [BitVec 8], which is a natural number below [2^8] at run
    time: [UInt8.ofBitVec]. *)
val lean_uint8_of_nat_mk : nat -> int#

(** A [UInt16] from a [BitVec 16], which is a natural number below [2^16] at run
    time: [UInt16.ofBitVec]. *)
val lean_uint16_of_nat_mk : nat -> int#

(** A [UInt32] from a [BitVec 32], which is a natural number below [2^32] at run
    time: [UInt32.ofBitVec]. *)
val lean_uint32_of_nat_mk : nat -> int#

(** A [UInt64] from a [BitVec 64], which is a natural number below [2^64] at run
    time: [UInt64.ofBitVec]. *)
val lean_uint64_of_nat_mk : nat -> int64_u

(** A [USize] from a [BitVec 64], which is a natural number below [2^64] at run
    time: [USize.ofBitVec]. *)
val lean_usize_of_nat_mk : nat -> nativeint_u

(** The low 8 bits of a natural number, as an [Int8]: [Int8.ofNat]. *)
val lean_int8_of_nat : nat -> int#

(** The low 16 bits of a natural number, as an [Int16]: [Int16.ofNat]. *)
val lean_int16_of_nat : nat -> int#

(** The low 32 bits of a natural number, as an [Int32]: [Int32.ofNat]. *)
val lean_int32_of_nat : nat -> int#

(** The low 64 bits of a natural number, as an [Int64]: [Int64.ofNat]. *)
val lean_int64_of_nat : nat -> int64_u

(** The low 64 bits of a natural number, as an [ISize]: [ISize.ofNat]. *)
val lean_isize_of_nat : nat -> nativeint_u

(** The low 8 bits of an integer in two's complement, as an [Int8]:
    [Int8.ofInt]. *)
val lean_int8_of_int : lean_int -> int#

(** The low 16 bits of an integer in two's complement, as an [Int16]:
    [Int16.ofInt]. *)
val lean_int16_of_int : lean_int -> int#

(** The low 32 bits of an integer in two's complement, as an [Int32]:
    [Int32.ofInt]. *)
val lean_int32_of_int : lean_int -> int#

(** The low 64 bits of an integer in two's complement, as an [Int64]:
    [Int64.ofInt]. *)
val lean_int64_of_int : lean_int -> int64_u

(** The low 64 bits of an integer in two's complement, as an [ISize]:
    [ISize.ofInt]. *)
val lean_isize_of_int : lean_int -> nativeint_u

(** A [UInt8] as a natural number: [UInt8.toNat] and [UInt8.toBitVec]. *)
val lean_uint8_to_nat : int# -> nat

(** A [UInt16] as a natural number: [UInt16.toNat] and [UInt16.toBitVec]. *)
val lean_uint16_to_nat : int# -> nat

(** A [UInt32] as a natural number: [UInt32.toNat] and [UInt32.toBitVec]. *)
val lean_uint32_to_nat : int# -> nat

(** A [UInt64] as a natural number: [UInt64.toNat] and [UInt64.toBitVec]. *)
val lean_uint64_to_nat : int64_u -> nat

(** A [USize] as a natural number: [USize.toNat] and [USize.toBitVec]. *)
val lean_usize_to_nat : nativeint_u -> nat

(** An [Int8] as an integer: [Int8.toInt]. *)
val lean_int8_to_int : int# -> lean_int

(** An [Int16] as an integer: [Int16.toInt]. *)
val lean_int16_to_int : int# -> lean_int

(** An [Int32] as an integer: [Int32.toInt]. *)
val lean_int32_to_int : int# -> lean_int

(** An [Int64] as an integer: [Int64.toInt] and [Lean.Runtime.ofSmallInt64]. *)
val lean_int64_to_int_sint : int64_u -> lean_int

(** An [ISize] as an integer: [ISize.toInt]. *)
val lean_isize_to_int : nativeint_u -> lean_int

(** Lean's [IO.Error]: see [Lean_io.io_error]. *)
type io_error = Lean_io.io_error

(** The result of an [IO] action, laid out as Lean's [EST.Out]: see
    [Lean_io.io]. *)
type 'a io = ('a, io_error) result

(** A new reference that holds the value: [ST.Prim.mkRef]. *)
val lean_st_mk_ref : Obj.t -> Lean_ref.t

(** The value of a reference: [ST.Prim.Ref.get]. A shared reference that a
    [lean_st_ref_take] has emptied is waited for; reading one that is not shared
    then ends the program with Lean's internal panic "null reference read". *)
val lean_st_ref_get : Lean_ref.t -> Obj.t

(** Stores the value in a reference, which does not wait: [ST.Prim.Ref.put].
    After [lean_st_ref_take], this is how the reference is given back. What is
    stored in a shared reference is shared first. *)
val lean_st_ref_put : Lean_ref.t -> Obj.t -> unit

(** The value of a reference, which is empty until [lean_st_ref_put] fills it
    again: [ST.Prim.Ref.take]. Lean's [modify] is a take followed by a put,
    which is thus atomic on a shared reference: meanwhile reading, taking or
    swapping it waits. On a reference that is not shared, that ends the program
    with Lean's internal panic "null reference read". *)
val lean_st_ref_take : Lean_ref.t -> Obj.t

(** Whether two references are the same one, as 1 or 0: [ST.Prim.Ref.ptrEq]. *)
val lean_st_ref_ptr_eq : Lean_ref.t -> Lean_ref.t -> int#

(** Stores the value in a reference and returns the one it replaces:
    [ST.Prim.Ref.swap]. A shared reference that a [lean_st_ref_take] has emptied
    is waited for, and what is stored in it is shared first. *)
val lean_st_ref_swap : Lean_ref.t -> Obj.t -> Obj.t

(** Lean's [IO.FS.Stream]: see [Lean_io.stream]. *)
type stream = Lean_io.stream

(** The standard input of the task being run: [IO.getStdin]. Unless replaced, a
    stream that reads the standard input of the process, one task at a time,
    after flushing standard output. *)
val lean_get_stdin : unit -> stream

(** The standard output of the task being run: [IO.getStdout]. Unless replaced,
    a stream that writes the standard output of the process, one whole write at
    a time. *)
val lean_get_stdout : unit -> stream

(** The standard error of the task being run: [IO.getStderr]. Unless replaced, a
    stream that writes the standard error of the process, one whole write at a
    time, flushing each. *)
val lean_get_stderr : unit -> stream

(** Replaces the standard input of the task being run, and returns the old one:
    [IO.setStdin]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stdin : stream -> stream

(** Replaces the standard output of the task being run, and returns the old one:
    [IO.setStdout]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stdout : stream -> stream

(** Replaces the standard error of the task being run, and returns the old one:
    [IO.setStderr]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stderr : stream -> stream

(** Lean's [IO.FS.Handle]: see [Lean_io.handle]. *)
type handle = Lean_io.handle

(** Opens the file at a path in an [IO.FS.Mode] ([read], [write], [writeNew],
    [readWrite] or [append], numbered from 0), as C's [fopen] opens it:
    [IO.FS.Handle.mk]. Writes are flushed at once. The handle is closed some
    time after it becomes unreachable, once a collection has found it, rather
    than at once as in Lean. *)
val lean_io_prim_handle_mk : string -> int# -> handle io

(** Reads from a handle until there are that many bytes or the input ends, as
    C's [fread] does: [IO.FS.Handle.read]. *)
val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t io

(** The next line from a handle, with its terminator, or what is left at the end
    of the input, which is empty there: [IO.FS.Handle.getLine]. Invalid UTF-8
    becomes U+FFFD. *)
val lean_io_prim_handle_get_line : handle -> string io

(** Writes the bytes to a handle and flushes it: [IO.FS.Handle.write]. Writing
    nothing succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

(** Writes the string to a handle and flushes it: [IO.FS.Handle.putStr]. Writing
    nothing succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_put_str : handle -> string -> unit io

(** Flushes what has been written to a handle: [IO.FS.Handle.flush]. Writes are
    flushed at once anyway. *)
val lean_io_prim_handle_flush : handle -> unit io

(** Moves a handle to the start of its file: [IO.FS.Handle.rewind]. As C's
    [fseek], this fails on a pipe. *)
val lean_io_prim_handle_rewind : handle -> unit io

(** Truncates the file of a handle at the current position:
    [IO.FS.Handle.truncate]. *)
val lean_io_prim_handle_truncate : handle -> unit io

(** Whether a handle is a terminal, as 1 or 0: [IO.FS.Handle.isTty]. *)
val lean_io_prim_handle_is_tty : handle -> int#

(** Takes the file lock ([flock]) of a handle, exclusive if the flag is not 0,
    waiting until it can: [IO.FS.Handle.lock]. A handle of this program that has
    been dropped may hold the lock until a collection finds it, so this collects
    now and then. *)
val lean_io_prim_handle_lock : handle -> int# -> unit io

(** Takes the file lock ([flock]) of a handle, exclusive if the flag is not 0,
    if it can at once, and returns whether it did: [IO.FS.Handle.tryLock]. *)
val lean_io_prim_handle_try_lock : handle -> int# -> bool io

(** Releases the file lock ([flock]) of a handle: [IO.FS.Handle.unlock]. *)
val lean_io_prim_handle_unlock : handle -> unit io

(** Removes a file: [IO.FS.removeFile]. *)
val lean_io_remove_file : string -> unit io

(** Makes a directory: [IO.FS.createDir]. *)
val lean_io_create_dir : string -> unit io

(** Removes an empty directory: [IO.FS.removeDir]. *)
val lean_io_remove_dir : string -> unit io

(** Renames a file or directory, replacing the target: [IO.FS.rename]. *)
val lean_io_rename : string -> string -> unit io

(** Renames a file or directory atomically, failing if the target exists:
    [IO.FS.renameIfNew]. As in Lean, this fails where neither the system nor the
    file system can do that. *)
val lean_io_rename_if_new : string -> string -> unit io

(** Makes the second path a hard link to the file at the first:
    [IO.FS.hardLink]. *)
val lean_io_hard_link : string -> string -> unit io

(** Sets the permission bits of a file to the given mode:
    [IO.Prim.setAccessRights]. *)
val lean_chmod : string -> int# -> unit io

(** The working directory of the process: [IO.currentDir]. *)
val lean_io_current_dir : unit -> string io

(** The canonical absolute path of a file, with symbolic links resolved:
    [IO.FS.realPath]. As in Lean, any failure is reported as no such file. *)
val lean_io_realpath : string -> (string, io_error) result

(** The canonical absolute path of the program being run: [IO.appPath]. *)
val lean_io_app_path : unit -> (string, io_error) result

(** Lean's [IO.FS.SystemTime]: see [Lean_io.system_time]. *)
type system_time = Lean_io.system_time

(** Lean's [IO.FS.Metadata]: see [Lean_io.metadata]. *)
type metadata = Lean_io.metadata

(** The metadata of a file, following symbolic links:
    [System.FilePath.metadata]. The times are rounded to what a [float] can
    hold. *)
val lean_io_metadata : string -> metadata io

(** The metadata of a file, or of a symbolic link itself:
    [System.FilePath.symlinkMetadata]. The times are rounded to what a [float]
    holds. *)
val lean_io_symlink_metadata : string -> metadata io

(** Makes a new empty file that only its owner can read and write, in the
    directory for temporary files, and returns a handle that reads and writes
    it, and its path: [IO.FS.createTempFile]. *)
val lean_io_create_tempfile : unit -> (handle * string, io_error) result

(** Makes a new directory that only its owner can use, in the directory for
    temporary files, and returns its path: [IO.FS.createTempDir]. *)
val lean_io_create_tempdir : unit -> (string, io_error) result

(** The value of an environment variable, if it is set: [IO.getEnv]. A name that
    is empty, or contains ['='] or a NUL byte, has none. *)
val lean_io_getenv : string -> string option

(** The time in nanoseconds by a clock that is never set: [IO.monoNanosNow]. *)
val lean_io_mono_nanos_now : unit -> nat

(** The time in milliseconds by a clock that is never set: [IO.monoMsNow]. *)
val lean_io_mono_ms_now : unit -> nat

(** That many random bytes, from [/dev/urandom]: [IO.getRandomBytes]. *)
val lean_io_get_random_bytes : nativeint_u -> Lean_sarray.Byte_array.t io

(** Sleeps for at least that many milliseconds, by the clock of
    [lean_io_mono_ms_now], then calls the function: [dbgSleep]. *)
val lean_dbg_sleep : int# -> (unit -> 'a) -> 'a

(** Runs an action, then writes the message and how long the action took to the
    standard error of the task, after flushing standard output: [timeit]. *)
val lean_io_timeit : string -> (unit -> 'a io) -> 'a io

(** Runs an action, then writes the message to the standard error of the task,
    saying that allocation profiling data is not available, as Lean built
    without [RUNTIME_STATS] does: [allocprof]. *)
val lean_io_allocprof : string -> (unit -> 'a io) -> 'a io

(** Records that the modules have been initialised, after which
    [lean_io_initializing] is 0: Lean's runtime function of that name, which the
    [main] that Lean generates calls. *)
val lean_io_mark_end_initialization : unit -> unit

(** Whether the modules are still being initialised, as 1 or 0:
    [IO.initializing]. *)
val lean_io_initializing : unit -> int#

(** The heartbeats of the domain, modulo 2^64: [IO.getNumHeartbeats]. They are
    the number last set in the domain, by any task, plus the words that the
    domain has allocated in its minor heap since. Lean counts allocations in
    each thread. *)
val lean_io_get_num_heartbeats : unit -> nat

(** Sets the heartbeats of the domain, modulo 2^64: [IO.setNumHeartbeats]. *)
val lean_io_set_heartbeats : nat -> unit

(** The working directory of the process: [IO.Process.getCurrentDir]. *)
val lean_io_process_get_current_dir : unit -> string io

(** Changes the working directory of the process: [IO.Process.setCurrentDir]. *)
val lean_io_process_set_current_dir : string -> unit io

(** The identifier of the process: [IO.Process.getPID]. *)
val lean_io_process_get_pid : unit -> int#

(** An identifier of the thread: [IO.getTID]. It is the identifier of the
    process plus the number of the domain; a task of the pool may go on in
    another domain after it has waited for a task. *)
val lean_io_get_tid : unit -> int64_u

(** Lean's [IO.Process.StdioConfig]: see [Lean_io.stdio_config]. *)
type stdio_config = Lean_io.stdio_config

(** A child process, which Lean code does not see: see [Lean_io.process]. *)
type process = Lean_io.process

(** Lean's [IO.Process.Child]: see [Lean_io.child]. *)
type child = Lean_io.child

(** Waits for a child to exit and returns its exit code, 128 plus the number of
    the signal if a signal ended it: [IO.Process.Child.wait]. *)
val lean_io_process_child_wait : stdio_config -> child -> int io

(** The exit code of a child if it has exited, without waiting:
    [IO.Process.Child.tryWait]. [None] while another task waits for the child,
    which is then the one to find out. *)
val lean_io_process_child_try_wait : stdio_config -> child -> int option io

(** Sends [SIGKILL] to a child if the flag is not 0, [SIGTERM] otherwise:
    [IO.Process.Child.kill]. A child started with [setsid] is signalled with its
    process group, even after it has exited; another child that has exited and
    been waited for is not signalled. *)
val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

(** The process identifier of a child: [IO.Process.Child.pid]. *)
val lean_io_process_child_pid : stdio_config -> child -> int#

(** The standard input of a child, and the child without it:
    [IO.Process.Child.takeStdin]. The caller is to keep the child returned and
    drop the one given: the pipe is closed, and the child sees the end of its
    input, once a collection has found the handle unreachable. *)
val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Obj.t * child, 'a) result

(** Ends the program with the exit code, running the functions given to
    [at_exit] and flushing the standard channels: [IO.Process.exit]. It does not
    wait for tasks. *)
val lean_io_exit : int# -> 'a

(** Ends the process with the exit code at once, as C's [_Exit] does, running
    nothing and flushing nothing: [IO.Process.forceExit]. *)
val lean_io_force_exit : int# -> 'a

(** Lets tasks run in parallel, on a pool of domains; until then a task runs
    where it is created: Lean's runtime function of that name, which the [main]
    that Lean generates calls once the modules are initialised. *)
val lean_init_task_manager : unit -> unit

(** Lets the tasks that are queued or running finish, with [IO.checkCanceled]
    true in them, and ends the pool for good: Lean's runtime function of that
    name. It is also run when the program exits. *)
val lean_finalize_task_manager : unit -> unit

(** A task that has finished with the value: [Task.pure]. *)
val lean_task_pure : 'a -> 'a Lean_task.t

(** A task that runs the function, with the given [Task.Priority]: [Task.spawn].
    A priority above 8 gets a domain of its own. Unlike in Lean, a task that
    nothing refers to still runs. *)
val lean_task_spawn : (unit -> 'a) -> nat -> 'a Lean_task.t

(** The value of a task, waiting for it to finish: Lean's [lean_task_get], which
    borrows the task, and which is the same as [lean_task_get_own] here. *)
val lean_task_get : 'a Lean_task.t -> 'a

(** The value of a task, waiting for it to finish, or running it here if nothing
    has started it and it is not synchronous: [Task.get]. An exception that the
    task raised is raised again. *)
val lean_task_get_own : 'a Lean_task.t -> 'a

(** The task of the function applied to the value of a task, with the given
    priority: [Task.map]. If the flag is not 0, it is synchronous: it runs where
    that task finishes. *)
val lean_task_map :
  ('a -> 'b) -> 'a Lean_task.t -> nat -> int# -> 'b Lean_task.t

(** The task that the function returns for the value of a task, with the given
    priority: [Task.bind]. If the flag is not 0, the function is synchronous: it
    runs where that task finishes. *)
val lean_task_bind :
  'a Lean_task.t ->
  ('a -> 'b Lean_task.t) -> nat -> int# -> 'b Lean_task.t

(** A task that runs an action, with the given [Task.Priority]: [BaseIO.asTask].
    A priority above 8 gets a domain of its own. *)
val lean_io_as_task : (unit -> 'a) -> nat -> 'a Lean_task.t

(** The task of the action that the function returns for the value of a task,
    with the given priority: [BaseIO.mapTask]. If the flag is not 0, it is
    synchronous: it runs where that task finishes. *)
val lean_io_map_task :
  ('a -> unit -> 'b) ->
  'a Lean_task.t -> nat -> int# -> 'b Lean_task.t

(** The task that the action, which the function returns for the value of a
    task, returns, with the given priority: [BaseIO.bindTask]. If the flag is
    not 0, the action is synchronous: it runs where that task finishes. *)
val lean_io_bind_task :
  'a Lean_task.t ->
  ('a -> unit -> 'b Lean_task.t) -> nat -> int# -> 'b Lean_task.t

(** The value of a task, waiting for it to finish: [IO.wait]. *)
val lean_io_wait : 'a Lean_task.t -> 'a

(** The value of the first of a nonempty list of tasks to have finished, waiting
    for one if need be: [IO.waitAny]. *)
val lean_io_wait_any : 'a Lean_task.t list -> 'a

(** Asks a task that has not finished to stop: [IO.cancel]. The task sees it
    with [IO.checkCanceled]. *)
val lean_io_cancel : 'a Lean_task.t -> unit

(** The [IO.TaskState] of a task: 0 if it waits, 1 if it runs or is the task of
    a promise not yet resolved, 2 if it has finished: [IO.getTaskState]. *)
val lean_io_get_task_state : 'a Lean_task.t -> int#

(** A new promise, not yet resolved: [IO.Promise.new]. *)
val lean_io_promise_new : unit -> 'a Lean_task.promise

(** Resolves a promise to the value, unless it has been resolved already:
    [IO.Promise.resolve]. *)
val lean_io_promise_resolve : 'a -> 'a Lean_task.promise -> unit

(** The task of a promise, whose value is [none] if the promise is dropped
    before it is resolved: [IO.Promise.result?]. That happens some time after
    the drop, once a collection has found it, rather than at once as in Lean. *)
val lean_io_promise_result_opt :
  'a Lean_task.promise -> 'a option Lean_task.t

(** The value of a resolved promise; for one dropped unresolved, a panic, then
    an abort if [LEAN_ABORT_ON_PANIC] is set and otherwise blocking for ever:
    [IO.Option.getOrBlock!]. *)
val lean_option_get_or_block : Obj.t option -> Obj.t

(** Whether the task being run has been cancelled, or the program is ending, as
    1 or 0: [IO.checkCanceled]. Outside a task, 0. *)
val lean_io_check_canceled : unit -> int#

(** Shares a constant of a module, once it has been computed, so that every
    domain can reach it, and returns it. Not a function of Lean's runtime: the
    compiler calls it. *)
val oxcaml_mark_persistent : Obj.t -> Obj.t

(** The value of an action run when a module is initialised, shared as
    [oxcaml_mark_persistent] shares it. If the action failed, this prints
    "uncaught exception: " and the error, and ends the program with exit code 1,
    as the [main] that Lean generates does. Not a function of Lean's runtime:
    the compiler calls it. *)
val oxcaml_run_init : Obj.t io -> Obj.t

(** A Lean [Array] of elements of the given type: a [Lean_array.t], which
    does not say what it holds. Every array in this interface has this type,
    so that what is read from an array has the type of what was stored
    there. *)
type 'a lean_array

(** Reports a panic with the given message on Lean's standard error, with a
    backtrace unless [LEAN_BACKTRACE] is [0], then returns the default given
    first, or aborts if [LEAN_ABORT_ON_PANIC] is set, as Lean's [lean_panic_fn]
    does. *)
val lean_panic_fn : 'a -> string -> 'a

(** As [lean_panic_fn]: [panicCore]. *)
val lean_panic_fn_borrowed : 'a -> string -> 'a

(** An internal panic, for code that runs a [sorry]: [sorryAx]. *)
val lean_sorry : int# -> 'a

(** The sum of two [Float]s: [Float.add]. *)
val lean_float_add : float# -> float# -> float#

(** The difference of two [Float]s: [Float.sub]. *)
val lean_float_sub : float# -> float# -> float#

(** The product of two [Float]s: [Float.mul]. *)
val lean_float_mul : float# -> float# -> float#

(** The quotient of two [Float]s: [Float.div]. *)
val lean_float_div : float# -> float# -> float#

(** The negation of a [Float]: [Float.neg]. *)
val lean_float_negate : float# -> float#

(** Whether two [Float]s are equal, where a NaN is equal to nothing:
    [Float.beq]. *)
val lean_float_beq : float# -> float# -> int#

(** Whether one [Float] is less than another: [Float.decLt]. *)
val lean_float_decLt : float# -> float# -> int#

(** Whether one [Float] is at most another: [Float.decLe]. *)
val lean_float_decLe : float# -> float# -> int#

(** Whether a [Float] is a NaN: [Float.isNaN]. *)
val lean_float_isnan : float# -> int#

(** Whether a [Float] is neither infinite nor a NaN: [Float.isFinite]. *)
val lean_float_isfinite : float# -> int#

(** Whether a [Float] is infinite: [Float.isInf]. *)
val lean_float_isinf : float# -> int#

(** A [Float] rounded to the nearest [Float32]: [Float.toFloat32]. *)
val lean_float_to_float32 : float# -> float32_u

(** A [Float32] as a [Float], exactly: [Float32.toFloat]. *)
val lean_float32_to_float : float32_u -> float#

(** A [Float] as a [UInt8], rounded towards zero and saturating, and zero for a
    NaN: [Float.toUInt8]. *)
val lean_float_to_uint8 : float# -> int#

(** A [Float] as a [UInt16], rounded towards zero and saturating, and zero for a
    NaN: [Float.toUInt16]. *)
val lean_float_to_uint16 : float# -> int#

(** A [Float] as a [UInt32], rounded towards zero and saturating, and zero for a
    NaN: [Float.toUInt32]. *)
val lean_float_to_uint32 : float# -> int#

(** A [Float] as a [UInt64], rounded towards zero and saturating, and zero for a
    NaN: [Float.toUInt64]. *)
val lean_float_to_uint64 : float# -> int64_u

(** A [Float] as a [USize], rounded towards zero and saturating, and zero for a
    NaN: [Float.toUSize]. *)
val lean_float_to_usize : float# -> nativeint_u

(** A [Float] as an [Int8], rounded towards zero and saturating, and zero for a
    NaN: [Float.toInt8]. *)
val lean_float_to_int8 : float# -> int#

(** A [Float] as an [Int16], rounded towards zero and saturating, and zero for a
    NaN: [Float.toInt16]. *)
val lean_float_to_int16 : float# -> int#

(** A [Float] as an [Int32], rounded towards zero and saturating, and zero for a
    NaN: [Float.toInt32]. *)
val lean_float_to_int32 : float# -> int#

(** A [Float] as an [Int64], rounded towards zero and saturating, and zero for a
    NaN: [Float.toInt64]. *)
val lean_float_to_int64 : float# -> int64_u

(** A [Float] as an [ISize], rounded towards zero and saturating, and zero for a
    NaN: [Float.toISize]. *)
val lean_float_to_isize : float# -> nativeint_u

(** A [Float] in decimal with six digits after the point, or [NaN]:
    [Float.toString]. *)
val lean_float_to_string : float# -> string

(** The [Float] with the given bits, any NaN made the canonical quiet NaN:
    [Float.ofBits]. *)
val lean_float_of_bits : int64_u -> float#

(** The bits of a [Float], with the canonical quiet NaN for every NaN:
    [Float.toBits]. *)
val lean_float_to_bits : float# -> int64_u

(** A [Float] times two to the power of an integer, rounded once:
    [Float.scaleB]. Unlike Lean's, an exponent beyond 32 bits keeps NaNs,
    infinities and the sign of zero. *)
val lean_float_scaleb : float# -> lean_int -> float#

(** The mantissa and exponent of a [Float], the exponent zero for a NaN or an
    infinity: [Float.frExp]. *)
val lean_float_frexp : float# -> float * lean_int

(** The lesser of two [Float]s, a NaN if either is, and [-0.] below [0.]:
    [Float.minimum]. *)
val lean_float_minimum : float# -> float# -> float#

(** The greater of two [Float]s, a NaN if either is, and [0.] above [-0.]:
    [Float.maximum]. *)
val lean_float_maximum : float# -> float# -> float#

(** As [lean_float_minimum], except that a NaN gives way to a number:
    [Float.minimumNumber]. *)
val lean_float_minimum_number : float# -> float# -> float#

(** As [lean_float_maximum], except that a NaN gives way to a number:
    [Float.maximumNumber]. *)
val lean_float_maximum_number : float# -> float# -> float#

(** The sum of two [Float32]s: [Float32.add]. *)
val lean_float32_add : float32_u -> float32_u -> float32_u

(** The difference of two [Float32]s: [Float32.sub]. *)
val lean_float32_sub : float32_u -> float32_u -> float32_u

(** The product of two [Float32]s: [Float32.mul]. *)
val lean_float32_mul : float32_u -> float32_u -> float32_u

(** The quotient of two [Float32]s: [Float32.div]. *)
val lean_float32_div : float32_u -> float32_u -> float32_u

(** The negation of a [Float32]: [Float32.neg]. *)
val lean_float32_negate : float32_u -> float32_u

(** Whether two [Float32]s are equal, where a NaN is equal to nothing:
    [Float32.beq]. *)
val lean_float32_beq : float32_u -> float32_u -> int#

(** Whether one [Float32] is less than another: [Float32.decLt]. *)
val lean_float32_decLt : float32_u -> float32_u -> int#

(** Whether one [Float32] is at most another: [Float32.decLe]. *)
val lean_float32_decLe : float32_u -> float32_u -> int#

(** Whether a [Float32] is a NaN: [Float32.isNaN]. *)
val lean_float32_isnan : float32_u -> int#

(** Whether a [Float32] is neither infinite nor a NaN: [Float32.isFinite]. *)
val lean_float32_isfinite : float32_u -> int#

(** Whether a [Float32] is infinite: [Float32.isInf]. *)
val lean_float32_isinf : float32_u -> int#

(** A [Float32] as a [UInt8], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toUInt8]. *)
val lean_float32_to_uint8 : float32_u -> int#

(** A [Float32] as a [UInt16], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toUInt16]. *)
val lean_float32_to_uint16 : float32_u -> int#

(** A [Float32] as a [UInt32], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toUInt32]. *)
val lean_float32_to_uint32 : float32_u -> int#

(** A [Float32] as a [UInt64], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toUInt64]. *)
val lean_float32_to_uint64 : float32_u -> int64_u

(** A [Float32] as a [USize], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toUSize]. *)
val lean_float32_to_usize : float32_u -> nativeint_u

(** A [Float32] as an [Int8], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toInt8]. *)
val lean_float32_to_int8 : float32_u -> int#

(** A [Float32] as an [Int16], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toInt16]. *)
val lean_float32_to_int16 : float32_u -> int#

(** A [Float32] as an [Int32], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toInt32]. *)
val lean_float32_to_int32 : float32_u -> int#

(** A [Float32] as an [Int64], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toInt64]. *)
val lean_float32_to_int64 : float32_u -> int64_u

(** A [Float32] as an [ISize], rounded towards zero and saturating, and zero for
    a NaN: [Float32.toISize]. *)
val lean_float32_to_isize : float32_u -> nativeint_u

(** A [Float32] in decimal with six digits after the point, or [NaN]:
    [Float32.toString]. *)
val lean_float32_to_string : float32_u -> string

(** The [Float32] with the given bits, any NaN made the canonical quiet NaN:
    [Float32.ofBits]. *)
val lean_float32_of_bits : int# -> float32_u

(** The bits of a [Float32], with the canonical quiet NaN for every NaN:
    [Float32.toBits]. *)
val lean_float32_to_bits : float32_u -> int#

(** A [Float32] times two to the power of an integer, rounded once:
    [Float32.scaleB]. Unlike Lean's, an exponent beyond 32 bits keeps NaNs,
    infinities and the sign of zero. *)
val lean_float32_scaleb : float32_u -> lean_int -> float32_u

(** The mantissa and exponent of a [Float32], the exponent zero for a NaN or an
    infinity: [Float32.frExp]. *)
val lean_float32_frexp : float32_u -> float32 * lean_int

(** The lesser of two [Float32]s, a NaN if either is, and [-0.] below [0.]:
    [Float32.minimum]. *)
val lean_float32_minimum : float32_u -> float32_u -> float32_u

(** The greater of two [Float32]s, a NaN if either is, and [0.] above [-0.]:
    [Float32.maximum]. *)
val lean_float32_maximum : float32_u -> float32_u -> float32_u

(** As [lean_float32_minimum], except that a NaN gives way to a number:
    [Float32.minimumNumber]. *)
val lean_float32_minimum_number : float32_u -> float32_u -> float32_u

(** As [lean_float32_maximum], except that a NaN gives way to a number:
    [Float32.maximumNumber]. *)
val lean_float32_maximum_number : float32_u -> float32_u -> float32_u

(** The sum of two [UInt8]s, wrapping around: [UInt8.add]. *)
val lean_uint8_add : int# -> int# -> int#

(** The difference of two [UInt8]s, wrapping around: [UInt8.sub]. *)
val lean_uint8_sub : int# -> int# -> int#

(** The product of two [UInt8]s, wrapping around: [UInt8.mul]. *)
val lean_uint8_mul : int# -> int# -> int#

(** The quotient of two [UInt8]s, rounded down, and zero for a zero divisor:
    [UInt8.div]. *)
val lean_uint8_div : int# -> int# -> int#

(** The remainder of the division of two [UInt8]s, and the dividend for a zero
    divisor: [UInt8.mod]. *)
val lean_uint8_mod : int# -> int# -> int#

(** The bitwise and of two [UInt8]s: [UInt8.land]. *)
val lean_uint8_land : int# -> int# -> int#

(** The bitwise or of two [UInt8]s: [UInt8.lor]. *)
val lean_uint8_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt8]s: [UInt8.xor]. *)
val lean_uint8_xor : int# -> int# -> int#

(** The first [UInt8] shifted left by the second modulo 8 bits:
    [UInt8.shiftLeft]. *)
val lean_uint8_shift_left : int# -> int# -> int#

(** The first [UInt8] shifted right by the second modulo 8 bits:
    [UInt8.shiftRight]. *)
val lean_uint8_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt8]: [UInt8.complement]. *)
val lean_uint8_complement : int# -> int#

(** The negation of a [UInt8], wrapping around: [UInt8.neg]. *)
val lean_uint8_neg : int# -> int#

(** The position of the highest bit set of a [UInt8], and zero for zero:
    [UInt8.log2]. *)
val lean_uint8_log2 : int# -> int#

(** Whether two [UInt8]s are equal: [UInt8.decEq]. *)
val lean_uint8_dec_eq : int# -> int# -> int#

(** Whether one [UInt8] is less than another: [UInt8.decLt]. *)
val lean_uint8_dec_lt : int# -> int# -> int#

(** Whether one [UInt8] is at most another: [UInt8.decLe]. *)
val lean_uint8_dec_le : int# -> int# -> int#

(** A [UInt8] as the nearest [Float]: [UInt8.toFloat]. *)
val lean_uint8_to_float : int# -> float#

(** A [UInt8] as the nearest [Float32]: [UInt8.toFloat32]. *)
val lean_uint8_to_float32 : int# -> float32_u

(** A [UInt8] as a [UInt16] of the same value: [UInt8.toUInt16]. *)
val lean_uint8_to_uint16 : int# -> int#

(** A [UInt8] as a [UInt32] of the same value: [UInt8.toUInt32]. *)
val lean_uint8_to_uint32 : int# -> int#

(** A [UInt8] as a [UInt64] of the same value: [UInt8.toUInt64]. *)
val lean_uint8_to_uint64 : int# -> int64_u

(** A [UInt8] as a [USize] of the same value: [UInt8.toUSize]. *)
val lean_uint8_to_usize : int# -> nativeint_u

(** The sum of two [UInt16]s, wrapping around: [UInt16.add]. *)
val lean_uint16_add : int# -> int# -> int#

(** The difference of two [UInt16]s, wrapping around: [UInt16.sub]. *)
val lean_uint16_sub : int# -> int# -> int#

(** The product of two [UInt16]s, wrapping around: [UInt16.mul]. *)
val lean_uint16_mul : int# -> int# -> int#

(** The quotient of two [UInt16]s, rounded down, and zero for a zero divisor:
    [UInt16.div]. *)
val lean_uint16_div : int# -> int# -> int#

(** The remainder of the division of two [UInt16]s, and the dividend for a zero
    divisor: [UInt16.mod]. *)
val lean_uint16_mod : int# -> int# -> int#

(** The bitwise and of two [UInt16]s: [UInt16.land]. *)
val lean_uint16_land : int# -> int# -> int#

(** The bitwise or of two [UInt16]s: [UInt16.lor]. *)
val lean_uint16_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt16]s: [UInt16.xor]. *)
val lean_uint16_xor : int# -> int# -> int#

(** The first [UInt16] shifted left by the second modulo 16 bits:
    [UInt16.shiftLeft]. *)
val lean_uint16_shift_left : int# -> int# -> int#

(** The first [UInt16] shifted right by the second modulo 16 bits:
    [UInt16.shiftRight]. *)
val lean_uint16_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt16]: [UInt16.complement]. *)
val lean_uint16_complement : int# -> int#

(** The negation of a [UInt16], wrapping around: [UInt16.neg]. *)
val lean_uint16_neg : int# -> int#

(** The position of the highest bit set of a [UInt16], and zero for zero:
    [UInt16.log2]. *)
val lean_uint16_log2 : int# -> int#

(** Whether two [UInt16]s are equal: [UInt16.decEq]. *)
val lean_uint16_dec_eq : int# -> int# -> int#

(** Whether one [UInt16] is less than another: [UInt16.decLt]. *)
val lean_uint16_dec_lt : int# -> int# -> int#

(** Whether one [UInt16] is at most another: [UInt16.decLe]. *)
val lean_uint16_dec_le : int# -> int# -> int#

(** A [UInt16] as the nearest [Float]: [UInt16.toFloat]. *)
val lean_uint16_to_float : int# -> float#

(** A [UInt16] as the nearest [Float32]: [UInt16.toFloat32]. *)
val lean_uint16_to_float32 : int# -> float32_u

(** The low 8 bits of a [UInt16], as a [UInt8]: [UInt16.toUInt8]. *)
val lean_uint16_to_uint8 : int# -> int#

(** A [UInt16] as a [UInt32] of the same value: [UInt16.toUInt32]. *)
val lean_uint16_to_uint32 : int# -> int#

(** A [UInt16] as a [UInt64] of the same value: [UInt16.toUInt64]. *)
val lean_uint16_to_uint64 : int# -> int64_u

(** A [UInt16] as a [USize] of the same value: [UInt16.toUSize]. *)
val lean_uint16_to_usize : int# -> nativeint_u

(** The sum of two [UInt32]s, wrapping around: [UInt32.add]. *)
val lean_uint32_add : int# -> int# -> int#

(** The difference of two [UInt32]s, wrapping around: [UInt32.sub]. *)
val lean_uint32_sub : int# -> int# -> int#

(** The product of two [UInt32]s, wrapping around: [UInt32.mul]. *)
val lean_uint32_mul : int# -> int# -> int#

(** The quotient of two [UInt32]s, rounded down, and zero for a zero divisor:
    [UInt32.div]. *)
val lean_uint32_div : int# -> int# -> int#

(** The remainder of the division of two [UInt32]s, and the dividend for a zero
    divisor: [UInt32.mod]. *)
val lean_uint32_mod : int# -> int# -> int#

(** The bitwise and of two [UInt32]s: [UInt32.land]. *)
val lean_uint32_land : int# -> int# -> int#

(** The bitwise or of two [UInt32]s: [UInt32.lor]. *)
val lean_uint32_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt32]s: [UInt32.xor]. *)
val lean_uint32_xor : int# -> int# -> int#

(** The first [UInt32] shifted left by the second modulo 32 bits:
    [UInt32.shiftLeft]. *)
val lean_uint32_shift_left : int# -> int# -> int#

(** The first [UInt32] shifted right by the second modulo 32 bits:
    [UInt32.shiftRight]. *)
val lean_uint32_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt32]: [UInt32.complement]. *)
val lean_uint32_complement : int# -> int#

(** The negation of a [UInt32], wrapping around: [UInt32.neg]. *)
val lean_uint32_neg : int# -> int#

(** The position of the highest bit set of a [UInt32], and zero for zero:
    [UInt32.log2]. *)
val lean_uint32_log2 : int# -> int#

(** Whether two [UInt32]s are equal: [UInt32.decEq]. *)
val lean_uint32_dec_eq : int# -> int# -> int#

(** Whether one [UInt32] is less than another: [UInt32.decLt]. *)
val lean_uint32_dec_lt : int# -> int# -> int#

(** Whether one [UInt32] is at most another: [UInt32.decLe]. *)
val lean_uint32_dec_le : int# -> int# -> int#

(** A [UInt32] as the nearest [Float]: [UInt32.toFloat]. *)
val lean_uint32_to_float : int# -> float#

(** A [UInt32] as the nearest [Float32]: [UInt32.toFloat32]. *)
val lean_uint32_to_float32 : int# -> float32_u

(** The low 8 bits of a [UInt32], as a [UInt8]: [UInt32.toUInt8]. *)
val lean_uint32_to_uint8 : int# -> int#

(** The low 16 bits of a [UInt32], as a [UInt16]: [UInt32.toUInt16]. *)
val lean_uint32_to_uint16 : int# -> int#

(** A [UInt32] as a [UInt64] of the same value: [UInt32.toUInt64]. *)
val lean_uint32_to_uint64 : int# -> int64_u

(** A [UInt32] as a [USize] of the same value: [UInt32.toUSize]. *)
val lean_uint32_to_usize : int# -> nativeint_u

(** The sum of two [UInt64]s, wrapping around: [UInt64.add]. *)
val lean_uint64_add : int64_u -> int64_u -> int64_u

(** The difference of two [UInt64]s, wrapping around: [UInt64.sub]. *)
val lean_uint64_sub : int64_u -> int64_u -> int64_u

(** The product of two [UInt64]s, wrapping around: [UInt64.mul]. *)
val lean_uint64_mul : int64_u -> int64_u -> int64_u

(** The quotient of two [UInt64]s, rounded down, and zero for a zero divisor:
    [UInt64.div]. *)
val lean_uint64_div : int64_u -> int64_u -> int64_u

(** The remainder of the division of two [UInt64]s, and the dividend for a zero
    divisor: [UInt64.mod]. *)
val lean_uint64_mod : int64_u -> int64_u -> int64_u

(** The bitwise and of two [UInt64]s: [UInt64.land]. *)
val lean_uint64_land : int64_u -> int64_u -> int64_u

(** The bitwise or of two [UInt64]s: [UInt64.lor]. *)
val lean_uint64_lor : int64_u -> int64_u -> int64_u

(** The bitwise exclusive or of two [UInt64]s: [UInt64.xor]. *)
val lean_uint64_xor : int64_u -> int64_u -> int64_u

(** The first [UInt64] shifted left by the second modulo 64 bits:
    [UInt64.shiftLeft]. *)
val lean_uint64_shift_left : int64_u -> int64_u -> int64_u

(** The first [UInt64] shifted right by the second modulo 64 bits:
    [UInt64.shiftRight]. *)
val lean_uint64_shift_right : int64_u -> int64_u -> int64_u

(** The bitwise complement of a [UInt64]: [UInt64.complement]. *)
val lean_uint64_complement : int64_u -> int64_u

(** The negation of a [UInt64], wrapping around: [UInt64.neg]. *)
val lean_uint64_neg : int64_u -> int64_u

(** The position of the highest bit set of a [UInt64], and zero for zero:
    [UInt64.log2]. *)
val lean_uint64_log2 : int64_u -> int64_u

(** Whether two [UInt64]s are equal: [UInt64.decEq]. *)
val lean_uint64_dec_eq : int64_u -> int64_u -> int#

(** Whether one [UInt64] is less than another: [UInt64.decLt]. *)
val lean_uint64_dec_lt : int64_u -> int64_u -> int#

(** Whether one [UInt64] is at most another: [UInt64.decLe]. *)
val lean_uint64_dec_le : int64_u -> int64_u -> int#

(** A [UInt64] as the nearest [Float]: [UInt64.toFloat]. *)
val lean_uint64_to_float : int64_u -> float#

(** A [UInt64] as the nearest [Float32]: [UInt64.toFloat32]. *)
val lean_uint64_to_float32 : int64_u -> float32_u

(** The low 8 bits of a [UInt64], as a [UInt8]: [UInt64.toUInt8]. *)
val lean_uint64_to_uint8 : int64_u -> int#

(** The low 16 bits of a [UInt64], as a [UInt16]: [UInt64.toUInt16]. *)
val lean_uint64_to_uint16 : int64_u -> int#

(** The low 32 bits of a [UInt64], as a [UInt32]: [UInt64.toUInt32]. *)
val lean_uint64_to_uint32 : int64_u -> int#

(** A [UInt64] as a [USize] of the same value: [UInt64.toUSize]. *)
val lean_uint64_to_usize : int64_u -> nativeint_u

(** The sum of two [USize]s, wrapping around: [USize.add]. *)
val lean_usize_add : nativeint_u -> nativeint_u -> nativeint_u

(** The difference of two [USize]s, wrapping around: [USize.sub]. *)
val lean_usize_sub : nativeint_u -> nativeint_u -> nativeint_u

(** The product of two [USize]s, wrapping around: [USize.mul]. *)
val lean_usize_mul : nativeint_u -> nativeint_u -> nativeint_u

(** The quotient of two [USize]s, rounded down, and zero for a zero divisor:
    [USize.div]. *)
val lean_usize_div : nativeint_u -> nativeint_u -> nativeint_u

(** The remainder of the division of two [USize]s, and the dividend for a zero
    divisor: [USize.mod]. *)
val lean_usize_mod : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise and of two [USize]s: [USize.land]. *)
val lean_usize_land : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise or of two [USize]s: [USize.lor]. *)
val lean_usize_lor : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise exclusive or of two [USize]s: [USize.xor]. *)
val lean_usize_xor : nativeint_u -> nativeint_u -> nativeint_u

(** The first [USize] shifted left by the second modulo 64 bits:
    [USize.shiftLeft]. *)
val lean_usize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

(** The first [USize] shifted right by the second modulo 64 bits:
    [USize.shiftRight]. *)
val lean_usize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise complement of a [USize]: [USize.complement]. *)
val lean_usize_complement : nativeint_u -> nativeint_u

(** The negation of a [USize], wrapping around: [USize.neg]. *)
val lean_usize_neg : nativeint_u -> nativeint_u

(** The position of the highest bit set of a [USize], and zero for zero:
    [USize.log2]. *)
val lean_usize_log2 : nativeint_u -> nativeint_u

(** Whether two [USize]s are equal: [USize.decEq]. *)
val lean_usize_dec_eq : nativeint_u -> nativeint_u -> int#

(** Whether one [USize] is less than another: [USize.decLt]. *)
val lean_usize_dec_lt : nativeint_u -> nativeint_u -> int#

(** Whether one [USize] is at most another: [USize.decLe]. *)
val lean_usize_dec_le : nativeint_u -> nativeint_u -> int#

(** A [USize] as the nearest [Float]: [USize.toFloat]. *)
val lean_usize_to_float : nativeint_u -> float#

(** A [USize] as the nearest [Float32]: [USize.toFloat32]. *)
val lean_usize_to_float32 : nativeint_u -> float32_u

(** The low 8 bits of a [USize], as a [UInt8]: [USize.toUInt8]. *)
val lean_usize_to_uint8 : nativeint_u -> int#

(** The low 16 bits of a [USize], as a [UInt16]: [USize.toUInt16]. *)
val lean_usize_to_uint16 : nativeint_u -> int#

(** The low 32 bits of a [USize], as a [UInt32]: [USize.toUInt32]. *)
val lean_usize_to_uint32 : nativeint_u -> int#

(** A [USize] as a [UInt64] of the same value: [USize.toUInt64]. *)
val lean_usize_to_uint64 : nativeint_u -> int64_u

(** The sum of two [Int8]s, wrapping around: [Int8.add]. *)
val lean_int8_add : int# -> int# -> int#

(** The difference of two [Int8]s, wrapping around: [Int8.sub]. *)
val lean_int8_sub : int# -> int# -> int#

(** The product of two [Int8]s, wrapping around: [Int8.mul]. *)
val lean_int8_mul : int# -> int# -> int#

(** The quotient of two [Int8]s, rounded towards zero and wrapping around, and
    zero for a zero divisor: [Int8.div]. *)
val lean_int8_div : int# -> int# -> int#

(** The remainder of the division of two [Int8]s rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [Int8.mod]. *)
val lean_int8_mod : int# -> int# -> int#

(** The bitwise and of two [Int8]s: [Int8.land]. *)
val lean_int8_land : int# -> int# -> int#

(** The bitwise or of two [Int8]s: [Int8.lor]. *)
val lean_int8_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int8]s: [Int8.xor]. *)
val lean_int8_xor : int# -> int# -> int#

(** The first [Int8] shifted left by the second, modulo 8 bits:
    [Int8.shiftLeft]. *)
val lean_int8_shift_left : int# -> int# -> int#

(** The first [Int8] shifted right arithmetically by the second modulo 8 bits:
    [Int8.shiftRight]. *)
val lean_int8_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int8]: [Int8.complement]. *)
val lean_int8_complement : int# -> int#

(** The negation of an [Int8], wrapping around: [Int8.neg]. *)
val lean_int8_neg : int# -> int#

(** The absolute value of an [Int8], that of the least [Int8] wrapping around to
    itself: [Int8.abs]. *)
val lean_int8_abs : int# -> int#

(** Whether two [Int8]s are equal: [Int8.decEq]. *)
val lean_int8_dec_eq : int# -> int# -> int#

(** Whether one [Int8] is less than another: [Int8.decLt]. *)
val lean_int8_dec_lt : int# -> int# -> int#

(** Whether one [Int8] is at most another: [Int8.decLe]. *)
val lean_int8_dec_le : int# -> int# -> int#

(** An [Int8] as the nearest [Float]: [Int8.toFloat]. *)
val lean_int8_to_float : int# -> float#

(** An [Int8] as the nearest [Float32]: [Int8.toFloat32]. *)
val lean_int8_to_float32 : int# -> float32_u

(** An [Int8] as an [Int16] of the same value: [Int8.toInt16]. *)
val lean_int8_to_int16 : int# -> int#

(** An [Int8] as an [Int32] of the same value: [Int8.toInt32]. *)
val lean_int8_to_int32 : int# -> int#

(** An [Int8] as an [Int64] of the same value: [Int8.toInt64]. *)
val lean_int8_to_int64 : int# -> int64_u

(** An [Int8] as an [ISize] of the same value: [Int8.toISize]. *)
val lean_int8_to_isize : int# -> nativeint_u

(** The sum of two [Int16]s, wrapping around: [Int16.add]. *)
val lean_int16_add : int# -> int# -> int#

(** The difference of two [Int16]s, wrapping around: [Int16.sub]. *)
val lean_int16_sub : int# -> int# -> int#

(** The product of two [Int16]s, wrapping around: [Int16.mul]. *)
val lean_int16_mul : int# -> int# -> int#

(** The quotient of two [Int16]s, rounded towards zero and wrapping around, and
    zero for a zero divisor: [Int16.div]. *)
val lean_int16_div : int# -> int# -> int#

(** The remainder of the division of two [Int16]s rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [Int16.mod]. *)
val lean_int16_mod : int# -> int# -> int#

(** The bitwise and of two [Int16]s: [Int16.land]. *)
val lean_int16_land : int# -> int# -> int#

(** The bitwise or of two [Int16]s: [Int16.lor]. *)
val lean_int16_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int16]s: [Int16.xor]. *)
val lean_int16_xor : int# -> int# -> int#

(** The first [Int16] shifted left by the second modulo 16 bits:
    [Int16.shiftLeft]. *)
val lean_int16_shift_left : int# -> int# -> int#

(** The first [Int16] shifted right arithmetically by the second modulo 16 bits:
    [Int16.shiftRight]. *)
val lean_int16_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int16]: [Int16.complement]. *)
val lean_int16_complement : int# -> int#

(** The negation of an [Int16], wrapping around: [Int16.neg]. *)
val lean_int16_neg : int# -> int#

(** The absolute value of an [Int16], that of the least [Int16] wrapping around
    to itself: [Int16.abs]. *)
val lean_int16_abs : int# -> int#

(** Whether two [Int16]s are equal: [Int16.decEq]. *)
val lean_int16_dec_eq : int# -> int# -> int#

(** Whether one [Int16] is less than another: [Int16.decLt]. *)
val lean_int16_dec_lt : int# -> int# -> int#

(** Whether one [Int16] is at most another: [Int16.decLe]. *)
val lean_int16_dec_le : int# -> int# -> int#

(** An [Int16] as the nearest [Float]: [Int16.toFloat]. *)
val lean_int16_to_float : int# -> float#

(** An [Int16] as the nearest [Float32]: [Int16.toFloat32]. *)
val lean_int16_to_float32 : int# -> float32_u

(** The low 8 bits of an [Int16], as an [Int8]: [Int16.toInt8]. *)
val lean_int16_to_int8 : int# -> int#

(** An [Int16] as an [Int32] of the same value: [Int16.toInt32]. *)
val lean_int16_to_int32 : int# -> int#

(** An [Int16] as an [Int64] of the same value: [Int16.toInt64]. *)
val lean_int16_to_int64 : int# -> int64_u

(** An [Int16] as an [ISize] of the same value: [Int16.toISize]. *)
val lean_int16_to_isize : int# -> nativeint_u

(** The sum of two [Int32]s, wrapping around: [Int32.add]. *)
val lean_int32_add : int# -> int# -> int#

(** The difference of two [Int32]s, wrapping around: [Int32.sub]. *)
val lean_int32_sub : int# -> int# -> int#

(** The product of two [Int32]s, wrapping around: [Int32.mul]. *)
val lean_int32_mul : int# -> int# -> int#

(** The quotient of two [Int32]s, rounded towards zero and wrapping around, and
    zero for a zero divisor: [Int32.div]. *)
val lean_int32_div : int# -> int# -> int#

(** The remainder of the division of two [Int32]s rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [Int32.mod]. *)
val lean_int32_mod : int# -> int# -> int#

(** The bitwise and of two [Int32]s: [Int32.land]. *)
val lean_int32_land : int# -> int# -> int#

(** The bitwise or of two [Int32]s: [Int32.lor]. *)
val lean_int32_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int32]s: [Int32.xor]. *)
val lean_int32_xor : int# -> int# -> int#

(** The first [Int32] shifted left by the second modulo 32 bits:
    [Int32.shiftLeft]. *)
val lean_int32_shift_left : int# -> int# -> int#

(** The first [Int32] shifted right arithmetically by the second modulo 32 bits:
    [Int32.shiftRight]. *)
val lean_int32_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int32]: [Int32.complement]. *)
val lean_int32_complement : int# -> int#

(** The negation of an [Int32], wrapping around: [Int32.neg]. *)
val lean_int32_neg : int# -> int#

(** The absolute value of an [Int32], that of the least [Int32] wrapping around
    to itself: [Int32.abs]. *)
val lean_int32_abs : int# -> int#

(** Whether two [Int32]s are equal: [Int32.decEq]. *)
val lean_int32_dec_eq : int# -> int# -> int#

(** Whether one [Int32] is less than another: [Int32.decLt]. *)
val lean_int32_dec_lt : int# -> int# -> int#

(** Whether one [Int32] is at most another: [Int32.decLe]. *)
val lean_int32_dec_le : int# -> int# -> int#

(** An [Int32] as the nearest [Float]: [Int32.toFloat]. *)
val lean_int32_to_float : int# -> float#

(** An [Int32] as the nearest [Float32]: [Int32.toFloat32]. *)
val lean_int32_to_float32 : int# -> float32_u

(** The low 8 bits of an [Int32], as an [Int8]: [Int32.toInt8]. *)
val lean_int32_to_int8 : int# -> int#

(** The low 16 bits of an [Int32], as an [Int16]: [Int32.toInt16]. *)
val lean_int32_to_int16 : int# -> int#

(** An [Int32] as an [Int64] of the same value: [Int32.toInt64]. *)
val lean_int32_to_int64 : int# -> int64_u

(** An [Int32] as an [ISize] of the same value: [Int32.toISize]. *)
val lean_int32_to_isize : int# -> nativeint_u

(** The sum of two [Int64]s, wrapping around: [Int64.add]. *)
val lean_int64_add : int64_u -> int64_u -> int64_u

(** The difference of two [Int64]s, wrapping around: [Int64.sub]. *)
val lean_int64_sub : int64_u -> int64_u -> int64_u

(** The product of two [Int64]s, wrapping around: [Int64.mul]. *)
val lean_int64_mul : int64_u -> int64_u -> int64_u

(** The quotient of two [Int64]s, rounded towards zero and wrapping around, and
    zero for a zero divisor: [Int64.div]. *)
val lean_int64_div : int64_u -> int64_u -> int64_u

(** The remainder of the division of two [Int64]s rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [Int64.mod]. *)
val lean_int64_mod : int64_u -> int64_u -> int64_u

(** The bitwise and of two [Int64]s: [Int64.land]. *)
val lean_int64_land : int64_u -> int64_u -> int64_u

(** The bitwise or of two [Int64]s: [Int64.lor]. *)
val lean_int64_lor : int64_u -> int64_u -> int64_u

(** The bitwise exclusive or of two [Int64]s: [Int64.xor]. *)
val lean_int64_xor : int64_u -> int64_u -> int64_u

(** The first [Int64] shifted left by the second modulo 64 bits:
    [Int64.shiftLeft]. *)
val lean_int64_shift_left : int64_u -> int64_u -> int64_u

(** The first [Int64] shifted right arithmetically by the second modulo 64 bits:
    [Int64.shiftRight]. *)
val lean_int64_shift_right : int64_u -> int64_u -> int64_u

(** The bitwise complement of an [Int64]: [Int64.complement]. *)
val lean_int64_complement : int64_u -> int64_u

(** The negation of an [Int64], wrapping around: [Int64.neg]. *)
val lean_int64_neg : int64_u -> int64_u

(** The absolute value of an [Int64], that of the least [Int64] wrapping around
    to itself: [Int64.abs]. *)
val lean_int64_abs : int64_u -> int64_u

(** Whether two [Int64]s are equal: [Int64.decEq]. *)
val lean_int64_dec_eq : int64_u -> int64_u -> int#

(** Whether one [Int64] is less than another: [Int64.decLt]. *)
val lean_int64_dec_lt : int64_u -> int64_u -> int#

(** Whether one [Int64] is at most another: [Int64.decLe]. *)
val lean_int64_dec_le : int64_u -> int64_u -> int#

(** An [Int64] as the nearest [Float]: [Int64.toFloat]. *)
val lean_int64_to_float : int64_u -> float#

(** An [Int64] as the nearest [Float32]: [Int64.toFloat32]. *)
val lean_int64_to_float32 : int64_u -> float32_u

(** The low 8 bits of an [Int64], as an [Int8]: [Int64.toInt8]. *)
val lean_int64_to_int8 : int64_u -> int#

(** The low 16 bits of an [Int64], as an [Int16]: [Int64.toInt16]. *)
val lean_int64_to_int16 : int64_u -> int#

(** The low 32 bits of an [Int64], as an [Int32]: [Int64.toInt32]. *)
val lean_int64_to_int32 : int64_u -> int#

(** An [Int64] as an [ISize] of the same value: [Int64.toISize]. *)
val lean_int64_to_isize : int64_u -> nativeint_u

(** The sum of two [ISize]s, wrapping around: [ISize.add]. *)
val lean_isize_add : nativeint_u -> nativeint_u -> nativeint_u

(** The difference of two [ISize]s, wrapping around: [ISize.sub]. *)
val lean_isize_sub : nativeint_u -> nativeint_u -> nativeint_u

(** The product of two [ISize]s, wrapping around: [ISize.mul]. *)
val lean_isize_mul : nativeint_u -> nativeint_u -> nativeint_u

(** The quotient of two [ISize]s, rounded towards zero and wrapping around, and
    zero for a zero divisor: [ISize.div]. *)
val lean_isize_div : nativeint_u -> nativeint_u -> nativeint_u

(** The remainder of the division of two [ISize]s rounded towards zero, with the
    sign of the dividend, and the dividend for a zero divisor: [ISize.mod]. *)
val lean_isize_mod : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise and of two [ISize]s: [ISize.land]. *)
val lean_isize_land : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise or of two [ISize]s: [ISize.lor]. *)
val lean_isize_lor : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise exclusive or of two [ISize]s: [ISize.xor]. *)
val lean_isize_xor : nativeint_u -> nativeint_u -> nativeint_u

(** The first [ISize] shifted left by the second modulo 64 bits:
    [ISize.shiftLeft]. *)
val lean_isize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

(** The first [ISize] shifted right arithmetically by the second modulo 64 bits:
    [ISize.shiftRight]. *)
val lean_isize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise complement of an [ISize]: [ISize.complement]. *)
val lean_isize_complement : nativeint_u -> nativeint_u

(** The negation of an [ISize], wrapping around: [ISize.neg]. *)
val lean_isize_neg : nativeint_u -> nativeint_u

(** The absolute value of an [ISize], that of the least [ISize] wrapping around
    to itself: [ISize.abs]. *)
val lean_isize_abs : nativeint_u -> nativeint_u

(** Whether two [ISize]s are equal: [ISize.decEq]. *)
val lean_isize_dec_eq : nativeint_u -> nativeint_u -> int#

(** Whether one [ISize] is less than another: [ISize.decLt]. *)
val lean_isize_dec_lt : nativeint_u -> nativeint_u -> int#

(** Whether one [ISize] is at most another: [ISize.decLe]. *)
val lean_isize_dec_le : nativeint_u -> nativeint_u -> int#

(** An [ISize] as the nearest [Float]: [ISize.toFloat]. *)
val lean_isize_to_float : nativeint_u -> float#

(** An [ISize] as the nearest [Float32]: [ISize.toFloat32]. *)
val lean_isize_to_float32 : nativeint_u -> float32_u

(** The low 8 bits of an [ISize], as an [Int8]: [ISize.toInt8]. *)
val lean_isize_to_int8 : nativeint_u -> int#

(** The low 16 bits of an [ISize], as an [Int16]: [ISize.toInt16]. *)
val lean_isize_to_int16 : nativeint_u -> int#

(** The low 32 bits of an [ISize], as an [Int32]: [ISize.toInt32]. *)
val lean_isize_to_int32 : nativeint_u -> int#

(** An [ISize] as an [Int64] of the same value: [ISize.toInt64]. *)
val lean_isize_to_int64 : nativeint_u -> int64_u

(** The high 64 bits of the product of two [UInt64]s: [UInt64.mulHi]. *)
val lean_uint64_mul_hi : int64_u -> int64_u -> int64_u

(** The quotient of [hi * 2^64 + lo] by [d], for arguments [hi], [lo] and [d],
    wrapped to 64 bits, and zero for a zero divisor: [UInt64.divWide]. *)
val lean_uint64_div_wide : int64_u -> int64_u -> int64_u -> int64_u

(** The product of the first two [UInt64]s modulo the third, and the product
    wrapped to 64 bits for a zero modulus: [UInt64.mulMod]. *)
val lean_uint64_mul_mod : int64_u -> int64_u -> int64_u -> int64_u

(** [true] as 1 and [false] as 0, as a [UInt8]: [Bool.toUInt8]. *)
val lean_bool_to_uint8 : int# -> int#

(** [true] as 1 and [false] as 0, as a [UInt16]: [Bool.toUInt16]. *)
val lean_bool_to_uint16 : int# -> int#

(** [true] as 1 and [false] as 0, as a [UInt32]: [Bool.toUInt32]. *)
val lean_bool_to_uint32 : int# -> int#

(** [true] as 1 and [false] as 0, as a [UInt64]: [Bool.toUInt64]. *)
val lean_bool_to_uint64 : int# -> int64_u

(** [true] as 1 and [false] as 0, as a [USize]: [Bool.toUSize]. *)
val lean_bool_to_usize : int# -> nativeint_u

(** [true] as 1 and [false] as 0, as an [Int8]: [Bool.toInt8]. *)
val lean_bool_to_int8 : int# -> int#

(** [true] as 1 and [false] as 0, as an [Int16]: [Bool.toInt16]. *)
val lean_bool_to_int16 : int# -> int#

(** [true] as 1 and [false] as 0, as an [Int32]: [Bool.toInt32]. *)
val lean_bool_to_int32 : int# -> int#

(** [true] as 1 and [false] as 0, as an [Int64]: [Bool.toInt64]. *)
val lean_bool_to_int64 : int# -> int64_u

(** [true] as 1 and [false] as 0, as an [ISize]: [Bool.toISize]. *)
val lean_bool_to_isize : int# -> nativeint_u

(** The conjunction of two [Bool]s, both evaluated: [strictAnd]. *)
val lean_strict_and : int# -> int# -> int#

(** The disjunction of two [Bool]s, both evaluated: [strictOr]. *)
val lean_strict_or : int# -> int# -> int#

(** Two 64-bit hashes mixed into one: [mixHash]. *)
val lean_uint64_mix_hash : int64_u -> int64_u -> int64_u

(** Two 32-bit hashes mixed into one: [mixHash32]. *)
val lean_uint32_mix_hash : int# -> int# -> int#

(** The hash of the bytes of a string: [String.hash]. *)
val lean_string_hash : string -> int64_u

(** The number of characters of a string: [String.length]. *)
val lean_string_length : string -> nat

(** The number of bytes of a string: [String.utf8ByteSize]. *)
val lean_string_utf8_byte_size : string -> nat

(** The concatenation of two strings: [String.append]. *)
val lean_string_append : string -> string -> string

(** A string with a character added at the end: [String.push]. *)
val lean_string_push : string -> int# -> string

(** The string of a list of characters: [String.ofList]. *)
val lean_string_mk : int list -> string

(** The character at a byte position of a string, or ['A'] if no valid character
    starts there: [String.Pos.Raw.get]. *)
val lean_string_utf8_get : string -> nat -> int#

(** As [lean_string_utf8_get], for a position that Lean knows to be valid, which
    is checked all the same: [String.Pos.Raw.get']. *)
val lean_string_utf8_get_fast : string -> nat -> int#

(** The character at a byte position of a string, or [None] if no valid
    character starts there: [String.Pos.Raw.get?]. *)
val lean_string_utf8_get_opt : string -> nat -> int option

(** As [lean_string_utf8_get_opt], but a panic, with ['A'] as the result, if no
    valid character starts there: [String.Pos.Raw.get!]. *)
val lean_string_utf8_get_bang : string -> nat -> int#

(** The byte position after the character at a position of a string, and the
    position plus one at or beyond its end: [String.Pos.Raw.next]. *)
val lean_string_utf8_next : string -> nat -> nat

(** As [lean_string_utf8_next], for a position that Lean knows to be valid and
    not the end: [String.Pos.Raw.next']. *)
val lean_string_utf8_next_fast : string -> nat -> nat

(** The byte position of the character before a position of a string, zero for
    zero, and the position minus one beyond the end: [String.Pos.Raw.prev]. *)
val lean_string_utf8_prev : string -> nat -> nat

(** Whether a byte position is at or beyond the end of a string:
    [String.Pos.Raw.atEnd]. *)
val lean_string_utf8_at_end : string -> nat -> int#

(** The part of a string from one byte position to another:
    [String.Pos.Raw.extract]. Empty unless the first position starts a character
    before the second; it goes on to the end of the string if the second does
    not start a character. *)
val lean_string_utf8_extract : string -> nat -> nat -> string

(** The bytes of a string from one position to another, both clamped to the size
    of the string: [String.extract]. *)
val lean_string_utf8_extract_fast : string -> nat -> nat -> string

(** A string with the character at a byte position replaced, or the string
    itself if no character starts there: [String.Pos.Raw.set]. *)
val lean_string_utf8_set : string -> nat -> int# -> string

(** Whether a byte position starts a character of a string or is its end:
    [String.Pos.Raw.isValid]. *)
val lean_string_is_valid_pos : string -> nat -> int#

(** The byte at a position of a string, and zero out of bounds:
    [String.getUTF8Byte]. *)
val lean_string_get_byte_fast : string -> nat -> int#

(** As [lean_string_get_byte_fast], for a [USize] position:
    [String.Internal.ugetUTF8Byte]. *)
val lean_string_uget_byte_fast : string -> nativeint_u -> int#

(** Whether two strings are equal: [String.decEq]. *)
val lean_string_dec_eq : string -> string -> int#

(** Whether one string comes before another, comparing their bytes
    lexicographically: [String.decidableLT]. *)
val lean_string_dec_lt : string -> string -> int#

(** The [Ordering] of two strings, by their bytes, with [lt], [eq] and [gt] as
    0, 1 and 2: [String.compare]. *)
val lean_string_compare : string -> string -> int#

(** Whether two strings have the same bytes over a range, given an offset into
    each and a length; a range that does not fit is different:
    [String.Slice.Pattern.Internal.memcmpStr]. *)
val lean_string_memcmp : string -> string -> nat -> nat -> nat -> int#

(** As [lean_string_memcmp], whether the bytes of the first string come before
    those of the second: [String.Slice.Pattern.Internal.memcmpStrLt]. *)
val lean_string_memcmp_lt : string -> string -> nat -> nat -> nat -> int#

(** As [lean_string_memcmp], the [Ordering] of the two ranges of bytes:
    [String.Slice.Pattern.Internal.memcmpStrCompare]. *)
val lean_string_memcmp_compare :
  string -> string -> nat -> nat -> nat -> int#

(** The decimal digits of a [USize]: [USize.repr]. *)
val lean_string_of_usize : nativeint_u -> string

(** The string itself, as nothing checks linearity here: [String.markLinear]. *)
val lean_string_mark_linear : string -> string

(** The second string, since nothing checks linearity here:
    [String.propagateMark]. *)
val lean_string_propagate_mark : string -> string -> string

(** The hash of the bytes of a slice: [String.Slice.hash]. *)
val lean_slice_hash : slice -> int64_u

(** Whether a character of a string satisfies a predicate:
    [String.Internal.any]. *)
val lean_string_any : string -> (int -> bool) -> int#

(** Whether a string contains a character: [String.Internal.contains]. *)
val lean_string_contains : string -> int# -> int#

(** The characters of a string folded from the left: [String.Internal.foldl]. *)
val lean_string_foldl : ('a -> int -> 'a) -> 'a -> string -> 'a

(** Whether a string is empty: [String.Internal.isEmpty]. *)
val lean_string_isempty : string -> int#

(** The first character of a string, or ['A'] for the empty string:
    [String.Internal.front]. *)
val lean_string_front : string -> int#

(** Whether the first string is a prefix of the second:
    [String.Internal.isPrefixOf]. *)
val lean_string_isprefixof : string -> string -> int#

(** The byte position of the first occurrence of a character in a string, or its
    end: [String.Internal.posOf]. *)
val lean_string_posof : string -> int# -> nat

(** The byte position after the characters from a position of a string that
    satisfy a predicate: [String.Internal.nextWhile]. *)
val lean_string_nextwhile : string -> (int -> bool) -> nat -> nat

(** The number of characters of a string before a byte position:
    [String.Internal.offsetOfPos]. *)
val lean_string_offsetofpos : string -> nat -> nat

(** A string without as many of its first characters as the number given:
    [String.Internal.drop]. *)
val lean_string_drop : string -> nat -> string

(** A string without as many of its last characters as the number given:
    [String.Internal.dropRight]. *)
val lean_string_dropright : string -> nat -> string

(** A string with as many copies of a character as the number given added at the
    end: [String.Internal.pushn]. *)
val lean_string_pushn : string -> int# -> nat -> string

(** The strings of a list joined with a separator:
    [String.Internal.intercalate]. *)
val lean_string_intercalate : string -> string list -> string

(** A string without the spaces, tabs, line feeds and carriage returns at either
    end: [String.Internal.trim]. *)
val lean_string_trim : string -> string

(** A string with its first character made upper case if it is an ASCII letter:
    [String.Internal.capitalize]. *)
val lean_string_capitalize : string -> string

(** The lesser of two byte positions: [String.Pos.Raw.Internal.min]. *)
val lean_string_pos_min : nat -> nat -> nat

(** The difference of two byte positions, and zero if the second is the greater:
    [String.Pos.Raw.Internal.sub]. *)
val lean_string_pos_sub : nat -> nat -> nat

(** The part of its string that a substring delimits:
    [Substring.Raw.Internal.toString]. *)
val lean_substring_tostring : substring -> string

(** Whether the stop of a substring is not after its start:
    [Substring.Raw.Internal.isEmpty]. *)
val lean_substring_isempty : substring -> int#

(** The character at a byte position of a substring, relative to its start:
    [Substring.Raw.Internal.get]. *)
val lean_substring_get : substring -> nat -> int#

(** The first character of a substring: [Substring.Raw.Internal.front]. *)
val lean_substring_front : substring -> int#

(** The byte position of the character before a position of a substring, both
    relative to its start: [Substring.Raw.Internal.prev]. *)
val lean_substring_prev : substring -> nat -> nat

(** A substring without as many of its first characters as the number given:
    [Substring.Raw.Internal.drop]. *)
val lean_substring_drop : substring -> nat -> substring

(** The part of a substring between two byte positions relative to its start,
    clamped to its stop: [Substring.Raw.Internal.extract]. *)
val lean_substring_extract : substring -> nat -> nat -> substring

(** The longest start of a substring whose characters satisfy a predicate:
    [Substring.Raw.Internal.takeWhile]. *)
val lean_substring_takewhile : substring -> (int -> bool) -> substring

(** Whether every character of a substring satisfies a predicate:
    [Substring.Raw.Internal.all]. As in Lean, a panic, then [true], unless the
    positions of the substring are valid and in order. *)
val lean_substring_all : substring -> (int -> bool) -> int#

(** Whether two substrings have the same characters, once positions that are not
    valid have been moved to the end of the string:
    [Substring.Raw.Internal.beq]. *)
val lean_substring_beq : substring -> substring -> int#

(** The number of elements of an array, as a [Nat]: [Array.size]. *)
val lean_array_get_size : 'a lean_array -> nat

(** The number of elements of an array, as a [USize]: [Array.usize]. *)
val lean_array_size : 'a lean_array -> nativeint_u

(** The element of an array at an index that Lean knows to be in bounds:
    [Array.getInternal]. The index is checked all the same: one out of bounds
    ends the program. *)
val lean_array_fget : 'a lean_array -> nat -> 'a

(** As [lean_array_fget]: [Array.getInternalBorrowed]. *)
val lean_array_fget_borrowed : 'a lean_array -> nat -> 'a

(** As [lean_array_fget], for a [USize] index: [Array.uget]. *)
val lean_array_uget : 'a lean_array -> nativeint_u -> 'a

(** As [lean_array_uget]: [Array.ugetBorrowed]. *)
val lean_array_uget_borrowed : 'a lean_array -> nativeint_u -> 'a

(** The element of an array at an index, or the default given first, after a
    panic, if the index is out of bounds: [Array.get!Internal]. *)
val lean_array_get : 'a -> 'a lean_array -> nat -> 'a

(** As [lean_array_get]: [Array.get!InternalBorrowed]. *)
val lean_array_get_borrowed : 'a -> 'a lean_array -> nat -> 'a

(** An array with the element at an index that Lean knows to be in bounds
    replaced: [Array.set]. The index is checked all the same: one out of bounds
    ends the program. *)
val lean_array_fset : 'a lean_array -> nat -> 'a -> 'a lean_array

(** As [lean_array_fset], for a [USize] index: [Array.uset]. *)
val lean_array_uset : 'a lean_array -> nativeint_u -> 'a -> 'a lean_array

(** An array with the element at an index replaced, or the array itself, after a
    panic, if the index is out of bounds: [Array.set!]. *)
val lean_array_set : 'a lean_array -> nat -> 'a -> 'a lean_array

(** An array with an element added at the end: [Array.push]. *)
val lean_array_push : 'a lean_array -> 'a -> 'a lean_array

(** An array without its last element, and for the empty array the array itself:
    [Array.pop]. *)
val lean_array_pop : 'a lean_array -> 'a lean_array

(** An array with the elements at two indices swapped, or the array itself
    unless both are in bounds: [Array.swapIfInBounds]. *)
val lean_array_swap : 'a lean_array -> nat -> nat -> 'a lean_array

(** An array with the elements at two indices that Lean knows to be in bounds
    swapped: [Array.swap]. The indices are checked all the same: one out of
    bounds ends the program. *)
val lean_array_fswap : 'a lean_array -> nat -> nat -> 'a lean_array

(** An empty array with room for the given number of elements:
    [Array.emptyWithCapacity]. An internal panic where Lean could not allocate
    that many. *)
val lean_mk_empty_array_with_capacity : nat -> 'a lean_array

(** An array of as many copies of a value as the number given:
    [Array.replicate]. An internal panic where Lean could not allocate that
    many. *)
val lean_mk_array : nat -> 'a -> 'a lean_array

(** The array of the elements of a list: [Array.mk]. *)
val lean_array_mk : 'a list -> 'a lean_array

(** The list of the elements of an array: [Array.toList]. *)
val lean_array_to_list : 'a lean_array -> 'a list

(** The array itself, as nothing checks linearity here: [Array.markLinear]. *)
val lean_array_mark_linear : 'a lean_array -> 'a lean_array

(** The second array, since nothing checks linearity here:
    [Array.propagateMark]. *)
val lean_array_propagate_mark :
  'a lean_array -> 'b lean_array -> 'b lean_array

(** A Lean [ByteArray]: see [Lean_sarray.Byte_array]. *)
type byte_array = Lean_sarray.Byte_array.t

(** An empty byte array with room for the given number of bytes:
    [ByteArray.emptyWithCapacity]. An internal panic where Lean could not
    allocate that many. *)
val lean_mk_empty_byte_array : nat -> byte_array

(** The byte array of an array of [UInt8]s: [ByteArray.mk]. *)
val lean_byte_array_mk : int lean_array -> byte_array

(** The array of the bytes of a byte array: [ByteArray.data]. *)
val lean_byte_array_data : byte_array -> int lean_array

(** The number of bytes of a byte array, as a [Nat]: [ByteArray.size]. *)
val lean_byte_array_size : byte_array -> nat

(** The byte at a [USize] index that Lean knows to be in bounds:
    [ByteArray.uget]. The index is checked all the same: one out of bounds ends
    the program. *)
val lean_byte_array_uget : byte_array -> nativeint_u -> int#

(** The byte at an index that Lean knows to be in bounds: [ByteArray.get]. The
    index is checked all the same: one out of bounds ends the program. *)
val lean_byte_array_fget : byte_array -> nat -> int#

(** The byte at an index, or zero, after a panic, if the index is out of bounds:
    [ByteArray.get!]. *)
val lean_byte_array_get : byte_array -> nat -> int#

(** As [lean_byte_array_get], the byte as a [Nat]: [ByteArray.getAsNat!]. *)
val lean_byte_array_get_as_nat : byte_array -> nat -> nat

(** A byte array with the byte at a [USize] index that Lean knows to be in
    bounds replaced: [ByteArray.uset]. The index is checked all the same: one
    out of bounds ends the program. *)
val lean_byte_array_uset : byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with the byte at an index that Lean knows to be in bounds
    replaced: [ByteArray.set]. The index is checked all the same: one out of
    bounds ends the program. *)
val lean_byte_array_fset : byte_array -> nat -> int# -> byte_array

(** A byte array with the byte at an index replaced, or the byte array itself,
    after a panic, if the index is out of bounds: [ByteArray.set!]. *)
val lean_byte_array_set : byte_array -> nat -> int# -> byte_array

(** A byte array with a byte added at the end: [ByteArray.push]. *)
val lean_byte_array_push : byte_array -> int# -> byte_array

(** A byte array of as many copies of a byte as the number given:
    [ByteArray.replicate]. *)
val lean_byte_array_replicate : nat -> int# -> byte_array

(** The first bytes of a byte array, as many as the number given, or the byte
    array itself if it has no more: [ByteArray.shrink]. *)
val lean_byte_array_shrink : byte_array -> nat -> byte_array

(** For [src], [src_off], [dest], [dest_off], [len] and [exact]: [dest] with the
    [len] bytes of [src] from [src_off] written from [dest_off], [len] cut at
    the end of [src] and [dest_off] at the end of [dest], or [dest] itself if
    [src_off] is beyond the end of [src]: [ByteArray.copySlice]. [exact] does
    not matter here. *)
val lean_byte_array_copy_slice :
  byte_array -> nat -> byte_array -> nat -> nat -> int# -> byte_array

(** The hash of a byte array: [ByteArray.hash]. *)
val lean_byte_array_hash : byte_array -> int64_u

(** The lexicographic [Ordering] of two byte arrays: [ByteArray.compare]. *)
val lean_byte_array_compare : byte_array -> byte_array -> int#

(** Whether one byte array comes before another lexicographically:
    [ByteArray.decidableLT]. *)
val lean_byte_array_dec_lt : byte_array -> byte_array -> int#

(** Whether two byte arrays have the same bytes: [ByteArray.decEq] and
    [ByteArray.beq]. *)
val lean_sarray_dec_eq : byte_array -> byte_array -> int#

(** The [UInt16] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt16LE]. The position is checked: one out of bounds
    ends the program. *)
val lean_byte_array_uget_uint16_le : byte_array -> nativeint_u -> int#

(** The [UInt32] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt32LE]. The position is checked: one out of bounds
    ends the program. *)
val lean_byte_array_uget_uint32_le : byte_array -> nativeint_u -> int#

(** The [UInt64] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt64LE]. The position is checked: one out of bounds
    ends the program. *)
val lean_byte_array_uget_uint64_le : byte_array -> nativeint_u -> int64_u

(** A byte array with a [UInt16] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt16LE]. The position is checked: one out of
    bounds ends the program. *)
val lean_byte_array_uset_uint16_le :
  byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with a [UInt32] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt32LE]. The position is checked: one out of
    bounds ends the program. *)
val lean_byte_array_uset_uint32_le :
  byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with a [UInt64] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt64LE]. The position is checked: one out of
    bounds ends the program. *)
val lean_byte_array_uset_uint64_le :
  byte_array -> nativeint_u -> int64_u -> byte_array

(** The UTF-8 bytes of a string: [String.toByteArray]. *)
val lean_string_to_utf8 : string -> byte_array

(** The string of bytes that are valid UTF-8: [String.ofByteArray]. *)
val lean_string_from_utf8_unchecked : byte_array -> string

(** Whether a byte array is valid UTF-8: [ByteArray.validateUTF8]. *)
val lean_string_validate_utf8 : byte_array -> int#

(** A Lean [FloatArray]: see [Lean_sarray.Float_array]. *)
type float_array = Lean_sarray.Float_array.t

(** An empty float array with room for the given number of elements:
    [FloatArray.emptyWithCapacity]. An internal panic where Lean could not
    allocate that many. *)
val lean_mk_empty_float_array : nat -> float_array

(** The float array of an array of [Float]s: [FloatArray.mk]. *)
val lean_float_array_mk : float lean_array -> float_array

(** The array of the elements of a float array: [FloatArray.data]. *)
val lean_float_array_data : float_array -> float lean_array

(** The number of elements of a float array, as a [Nat]: [FloatArray.size]. *)
val lean_float_array_size : float_array -> nat

(** The element at a [USize] index that Lean knows to be in bounds:
    [FloatArray.uget]. The index is checked all the same: one out of bounds ends
    the program. *)
val lean_float_array_uget : float_array -> nativeint_u -> float#

(** The element at an index that Lean knows to be in bounds: [FloatArray.get].
    The index is checked all the same: one out of bounds ends the program. *)
val lean_float_array_fget : float_array -> nat -> float#

(** The element at an index, or zero, after a panic, if the index is out of
    bounds: [FloatArray.get!]. *)
val lean_float_array_get : float_array -> nat -> float#

(** A float array with the element at a [USize] index that Lean knows to be in
    bounds replaced: [FloatArray.uset]. The index is checked all the same: one
    out of bounds ends the program. *)
val lean_float_array_uset :
  float_array -> nativeint_u -> float# -> float_array

(** A float array with the element at an index that Lean knows to be in bounds
    replaced: [FloatArray.set]. The index is checked all the same: one out of
    bounds ends the program. *)
val lean_float_array_fset : float_array -> nat -> float# -> float_array

(** A float array with the element at an index replaced, or the float array
    itself, after a panic, if the index is out of bounds: [FloatArray.set!]. *)
val lean_float_array_set : float_array -> nat -> float# -> float_array

(** A float array with an element added at the end: [FloatArray.push]. *)
val lean_float_array_push : float_array -> float# -> float_array

(** The number of elements of a byte array or float array, as a [USize]:
    [ByteArray.usize] and [FloatArray.usize]. *)
val lean_sarray_size : ('a, 'b) Lean_sarray.t -> nativeint_u

(** The array itself, as nothing checks linearity here: [ByteArray.markLinear]
    and [FloatArray.markLinear]. *)
val lean_sarray_mark_linear :
  ('a, 'b) Lean_sarray.t -> ('a, 'b) Lean_sarray.t

(** The second array, as nothing checks linearity here:
    [ByteArray.propagateMark] and [FloatArray.propagateMark]. *)
val lean_sarray_propagate_mark :
  ('a, 'b) Lean_sarray.t -> ('c, 'd) Lean_sarray.t -> ('c, 'd) Lean_sarray.t

(** A thunk whose value the closure computes when it is first forced:
    [Thunk.mk]. *)
val lean_mk_thunk : (unit -> 'a) -> 'a Lean_thunk.t

(** A thunk that has its value already: [Thunk.pure]. *)
val lean_thunk_pure : 'a -> 'a Lean_thunk.t

(** The value of a thunk, computed the first time: [Thunk.get]. *)
val lean_thunk_get_own : 'a Lean_thunk.t -> 'a

(** Whether two names are equal: [Lean.Name.beq]. *)
val lean_name_eq : Lean_expr.name -> Lean_expr.name -> int#

(** The cached data of a level, from its hash, depth and whether it has
    metavariables and parameters: [Level.mkData]. A depth of 2^24 or more is an
    internal panic. *)
val lean_level_mk_data : int64_u -> nat -> int# -> int# -> int64_u

(** Whether two levels are equal, their hashes compared first: [Level.beq]. *)
val lean_level_eq : Lean_expr.level -> Lean_expr.level -> int#

(** The cached data of a term: the computed field [Expr.data]. *)
val lean_expr_data : Lean_expr.expr -> int64_u

(** The cached data of a term, from its hash, loose bound variable range,
    approximate depth (capped at 255) and four flags: [Expr.mkData]. A range of
    2^20 or more is an internal panic. *)
val lean_expr_mk_data :
  int# -> nat -> int# -> int# -> int# -> int# -> int# -> int64_u

(** The cached data of an application, from those of its function and argument:
    [Expr.mkAppData]. *)
val lean_expr_mk_app_data : int64_u -> int64_u -> int64_u

(** Whether the loose bound variable of the given index occurs in a term:
    [Expr.hasLooseBVar]. *)
val lean_expr_has_loose_bvar : Lean_expr.expr -> nat -> int#

(** [lean_expr_lift_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lifted by [d]: [Expr.liftLooseBVars]. A lifted index of
    2^20 - 1 or more is an internal panic; as in Lean, [e] is left as it is if
    [d] is 2^63 or more. *)
val lean_expr_lift_loose_bvars :
  Lean_expr.expr -> nat -> nat -> Lean_expr.expr

(** [lean_expr_lower_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lowered by [d], and [e] itself if [s < d]:
    [Expr.lowerLooseBVars]. *)
val lean_expr_lower_loose_bvars :
  Lean_expr.expr -> nat -> nat -> Lean_expr.expr

(** A term with its loose bound variable 0 replaced by the given term, and its
    other loose bound variables lowered by one: [Expr.instantiate1]. *)
val lean_expr_instantiate1 :
  Lean_expr.expr -> Lean_expr.expr -> Lean_expr.expr

(** A term with its loose bound variable [i] replaced by element [i] of the
    array, for each index [i] of the array, and its other loose bound variables
    lowered by the size of the array: [Expr.instantiate]. *)
val lean_expr_instantiate :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

(** As [lean_expr_instantiate] with the array reversed, so that loose bound
    variable 0 is replaced by its last element: [Expr.instantiateRev]. *)
val lean_expr_instantiate_rev :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

(** As [lean_expr_instantiate] with the elements of the array from a start index
    to a stop index (excluded): [Expr.instantiateRange]. An invalid range is an
    internal panic. *)
val lean_expr_instantiate_range :
  Lean_expr.expr ->
  nat -> nat -> Lean_expr.expr lean_array -> Lean_expr.expr

(** As [lean_expr_instantiate_range], with the range reversed:
    [Expr.instantiateRevRange]. *)
val lean_expr_instantiate_rev_range :
  Lean_expr.expr ->
  nat -> nat -> Lean_expr.expr lean_array -> Lean_expr.expr

(** A term with each free variable or metavariable that is an element of the
    array replaced by a bound variable, the last element by the innermost:
    [Expr.abstract]. *)
val lean_expr_abstract :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

(** As [lean_expr_abstract] with only the first [n] elements of the array, or
    all of them if there are fewer: [Expr.abstractRange]. *)
val lean_expr_abstract_range :
  Lean_expr.expr ->
  nat -> Lean_expr.expr lean_array -> Lean_expr.expr

(** Whether two terms are equal up to the names and kinds of binders:
    [Expr.eqv]. *)
val lean_expr_eqv : Lean_expr.expr -> Lean_expr.expr -> int#

(** Whether two terms are equal, the names and kinds of binders included:
    [Expr.equal]. *)
val lean_expr_equal : Lean_expr.expr -> Lean_expr.expr -> int#

(** As [lean_expr_eqv], giving up once the comparison has used up the budget:
    [Expr.eqvBudgeted]. The result is an [LBool]: 0 for false, 1 for true, 2 if
    undecided. Subterms are cached by depth where Lean uses reference counts, so
    the result can be undecided where Lean's is not, or the reverse. *)
val lean_expr_eqv_budgeted :
  Lean_expr.expr -> Lean_expr.expr -> nativeint_u -> int#

(** As [lean_expr_equal], with a budget as for [lean_expr_eqv_budgeted]:
    [Expr.equalBudgeted]. *)
val lean_expr_equal_budgeted :
  Lean_expr.expr -> Lean_expr.expr -> nativeint_u -> int#

(** A total order on terms that compares their hashes first: [Expr.quickLt].
    Unlike Lean's, it orders the integers and syntax in metadata. *)
val lean_expr_quick_lt : Lean_expr.expr -> Lean_expr.expr -> int#

(** A total order on terms by structure: [Expr.lt]. Unlike Lean's, it orders the
    integers and syntax in metadata. *)
val lean_expr_lt : Lean_expr.expr -> Lean_expr.expr -> int#

(** A term printed for debugging: [Expr.dbgToString]. *)
val lean_expr_dbg_to_string : Lean_expr.expr -> string

(** Prints a message on Lean's standard error, then returns what the closure
    returns: [dbgTrace]. *)
val lean_dbg_trace : string -> (unit -> 'a) -> 'a

(** Its second argument, with nothing printed: with no reference counts nothing
    is known to be shared. [dbgTraceIfShared]. *)
val lean_dbg_trace_if_shared : string -> 'a -> 'a

(** Prints a backtrace, of OxCaml's frames, on Lean's standard error, then
    returns what the closure returns: [dbgStackTrace]. *)
val lean_dbg_stack_trace : (unit -> 'a) -> 'a

(** A value, marked as shared with every domain: [Runtime.markPersistent]. *)
val lean_runtime_mark_persistent : 'a -> 'a

(** A value, marked as shared with every domain, as
    [lean_runtime_mark_persistent] does: [Runtime.markMultiThreaded]. *)
val lean_runtime_mark_multi_threaded : 'a -> 'a

(** Does nothing, as there are no reference counts: [Runtime.forget]. *)
val lean_runtime_forget : 'a -> unit

(** Does nothing, as there are no reference counts: [Runtime.hold]. *)
val lean_runtime_hold : 'a -> unit

(** Compacts the heap: [Runtime.releaseFreeMemory]. *)
val lean_runtime_release_free_memory : unit -> unit

(** Whether the program is Lean's stage 0, which is [false]:
    [Lean.Internal.isStage0]. *)
val lean_internal_is_stage0 : unit -> int#

(** Whether Lean has its LLVM back end, which is [false]:
    [Lean.Internal.hasLLVMBackend]. *)
val lean_internal_has_llvm_backend : unit -> int#

(** The number of domains that the machine can run in parallel:
    [System.Platform.Internal.getHardwareConcurrency]. *)
val lean_internal_get_hardware_concurrency : unit -> int#

(** Whether the runtime is built for Windows: [System.Platform.getIsWindows]. *)
val lean_system_platform_windows : unit -> int#

(** Whether the runtime is built for Emscripten, which is [false]:
    [System.Platform.getIsEmscripten]. *)
val lean_system_platform_emscripten : unit -> int#

(** Whether the runtime is built for macOS: [System.Platform.getIsOSX]. *)
val lean_system_platform_osx : unit -> int#

(** Whether the runtime is built for Linux: [System.Platform.getIsLinux]. *)
val lean_system_platform_linux : unit -> int#

(** A copy of everything reachable from a value, with no block in common with
    it, or an error that says what could not be copied: [Runtime.deepCopy]. *)
val lean_runtime_deep_copy : 'a -> 'a io

(** The arc cosine of a [Float], as C's [acos]: [Float.acos]. *)
val acos : float# -> float#

(** The inverse hyperbolic cosine of a [Float], as computed by C's [acosh]:
    [Float.acosh]. *)
val acosh : float# -> float#

(** The arc sine of a [Float], as C's [asin]: [Float.asin]. *)
val asin : float# -> float#

(** The inverse hyperbolic sine of a [Float], as C's [asinh]: [Float.asinh]. *)
val asinh : float# -> float#

(** The arc tangent of a [Float], as C's [atan]: [Float.atan]. *)
val atan : float# -> float#

(** The inverse hyperbolic tangent of a [Float], as computed by C's [atanh]:
    [Float.atanh]. *)
val atanh : float# -> float#

(** The cube root of a [Float], as C's [cbrt]: [Float.cbrt]. *)
val cbrt : float# -> float#

(** A [Float] rounded up to an integer, as C's [ceil]: [Float.ceil]. *)
val ceil : float# -> float#

(** The cosine of a [Float], as C's [cos]: [Float.cos]. *)
val cos : float# -> float#

(** The hyperbolic cosine of a [Float], as C's [cosh]: [Float.cosh]. *)
val cosh : float# -> float#

(** [e] to the power of a [Float], as C's [exp]: [Float.exp]. *)
val exp : float# -> float#

(** Two to the power of a [Float], as C's [exp2]: [Float.exp2]. *)
val exp2 : float# -> float#

(** A [Float] rounded down to an integer, as C's [floor]: [Float.floor]. *)
val floor : float# -> float#

(** The natural logarithm of a [Float], as C's [log]: [Float.log]. *)
val log : float# -> float#

(** The base-10 logarithm of a [Float], as C's [log10]: [Float.log10]. *)
val log10 : float# -> float#

(** The natural logarithm of one plus a [Float], as computed by C's [log1p]:
    [Float.log1p]. *)
val log1p : float# -> float#

(** The base-2 logarithm of a [Float], as C's [log2]: [Float.log2]. *)
val log2 : float# -> float#

(** A [Float] rounded to the nearest integer, halves away from zero, as C's
    [round]: [Float.round]. *)
val round : float# -> float#

(** The sine of a [Float], as C's [sin]: [Float.sin]. *)
val sin : float# -> float#

(** The hyperbolic sine of a [Float], as C's [sinh]: [Float.sinh]. *)
val sinh : float# -> float#

(** The square root of a [Float], as C's [sqrt]: [Float.sqrt]. *)
val sqrt : float# -> float#

(** The tangent of a [Float], as C's [tan]: [Float.tan]. *)
val tan : float# -> float#

(** The hyperbolic tangent of a [Float], as C's [tanh]: [Float.tanh]. *)
val tanh : float# -> float#

(** The absolute value of a [Float], as C's [fabs]: [Float.abs]. *)
val fabs : float# -> float#

(** The arc tangent of the first [Float] divided by the second, in the quadrant
    of that point, as C's [atan2]: [Float.atan2]. *)
val atan2 : float# -> float# -> float#

(** The first [Float] to the power of the second, as C's [pow]: [Float.pow]. *)
val pow : float# -> float# -> float#

(** The first [Float] times the second plus the third, rounded once, as C's
    [fma]: [Float.fma]. *)
val fma : float# -> float# -> float# -> float#

(** The arc cosine of a [Float32], as C's [acosf]: [Float32.acos]. *)
val acosf : float32_u -> float32_u

(** The inverse hyperbolic cosine of a [Float32], as C's [acoshf]:
    [Float32.acosh]. *)
val acoshf : float32_u -> float32_u

(** The arc sine of a [Float32], as C's [asinf]: [Float32.asin]. *)
val asinf : float32_u -> float32_u

(** The inverse hyperbolic sine of a [Float32], as C's [asinhf]:
    [Float32.asinh]. *)
val asinhf : float32_u -> float32_u

(** The arc tangent of a [Float32], as C's [atanf]: [Float32.atan]. *)
val atanf : float32_u -> float32_u

(** The inverse hyperbolic tangent of a [Float32], as C's [atanhf]:
    [Float32.atanh]. *)
val atanhf : float32_u -> float32_u

(** The cube root of a [Float32], as C's [cbrtf]: [Float32.cbrt]. *)
val cbrtf : float32_u -> float32_u

(** A [Float32] rounded up to an integer, as C's [ceilf]: [Float32.ceil]. *)
val ceilf : float32_u -> float32_u

(** The cosine of a [Float32], as C's [cosf]: [Float32.cos]. *)
val cosf : float32_u -> float32_u

(** The hyperbolic cosine of a [Float32], as C's [coshf]: [Float32.cosh]. *)
val coshf : float32_u -> float32_u

(** [e] to the power of a [Float32], as C's [expf]: [Float32.exp]. *)
val expf : float32_u -> float32_u

(** Two to the power of a [Float32], as C's [exp2f]: [Float32.exp2]. *)
val exp2f : float32_u -> float32_u

(** A [Float32] rounded down to an integer, as C's [floorf]: [Float32.floor]. *)
val floorf : float32_u -> float32_u

(** The natural logarithm of a [Float32], as C's [logf]: [Float32.log]. *)
val logf : float32_u -> float32_u

(** The base-10 logarithm of a [Float32], as C's [log10f]: [Float32.log10]. *)
val log10f : float32_u -> float32_u

(** The natural logarithm of one plus a [Float32], as C's [log1pf]:
    [Float32.log1p]. *)
val log1pf : float32_u -> float32_u

(** The base-2 logarithm of a [Float32], as C's [log2f]: [Float32.log2]. *)
val log2f : float32_u -> float32_u

(** A [Float32] rounded to the nearest integer, halves away from zero, as C's
    [roundf]: [Float32.round]. *)
val roundf : float32_u -> float32_u

(** The sine of a [Float32], as C's [sinf]: [Float32.sin]. *)
val sinf : float32_u -> float32_u

(** The hyperbolic sine of a [Float32], as C's [sinhf]: [Float32.sinh]. *)
val sinhf : float32_u -> float32_u

(** The square root of a [Float32], as C's [sqrtf]: [Float32.sqrt]. *)
val sqrtf : float32_u -> float32_u

(** The tangent of a [Float32], as C's [tanf]: [Float32.tan]. *)
val tanf : float32_u -> float32_u

(** The hyperbolic tangent of a [Float32], as C's [tanhf]: [Float32.tanh]. *)
val tanhf : float32_u -> float32_u

(** The absolute value of a [Float32], as C's [fabsf]: [Float32.abs]. *)
val fabsf : float32_u -> float32_u

(** The arc tangent of the first [Float32] divided by the second, in the
    quadrant of that point, as C's [atan2f]: [Float32.atan2]. *)
val atan2f : float32_u -> float32_u -> float32_u

(** The first [Float32] to the power of the second, as C's [powf]:
    [Float32.pow]. *)
val powf : float32_u -> float32_u -> float32_u

(** The first [Float32] times the second plus the third, rounded once, as C's
    [fmaf]: [Float32.fma]. *)
val fmaf : float32_u -> float32_u -> float32_u -> float32_u

(** The entries of a directory, each as the path of the directory and the name
    of the entry: [System.FilePath.readDir]. *)
val lean_io_read_dir : string -> (string * string) lean_array io

(** Lean's [IO.Process.SpawnArgs]. *)
type spawn_args

(** Starts a process as the arguments say: [IO.Process.spawn]. *)
val lean_io_process_spawn : spawn_args -> child io

(** A value with every two equal constructors, arrays, strings or numbers within
    it made the same block: [ShareCommon.shareCommon]. See
    [Lean_copy.share_common]. *)
val lean_sharecommon_quick : 'a -> 'a

(** A [Void] made from a value, which is [()] here: [ST.Internal.Void.mk]. *)
val lean_void_mk : 'a -> unit

(** For a function that this runtime lacks, under [-lean-stub-missing-externs]:
    raises [Failure] with the message. *)
val oxcaml_missing_extern : string -> Obj.t

(** As [oxcaml_missing_extern], for a closure that the compiler makes of such a
    function: raises [Failure] with the message when applied. *)
val oxcaml_missing_extern_closure : string -> Obj.t -> Obj.t

(** Whether a value is an immediate, as [isScalarObj] and
    [Lean.Runtime.isScalar] say. *)
val lean_is_scalar : 'a -> int#

(** Whether a value is known to have no other reference, which only an immediate
    is here: [isExclusiveUnsafe]. *)
val lean_is_exclusive_obj : 'a -> int#

(** An address for a value: [2n + 1] for an immediate [n], and eight times a
    number given to an object when first asked, which never changes and is never
    reused: [ptrAddrUnsafe]. *)
val lean_ptr_addr : 'a -> nativeint_u

(** The natural number of a numeral in syntax: decimal digits, with underscores
    anywhere, or [None]: [Lean.Syntax.decodeDecimalLit]. *)
val lean_decode_decimal_lit : string -> nat option

(** The major version of the Lean that this runtime goes with:
    [Lean.version.getMajor]. *)
val lean_version_get_major : unit -> nat

(** The minor version of the Lean that this runtime goes with:
    [Lean.version.getMinor]. *)
val lean_version_get_minor : unit -> nat

(** The patch version of the Lean that this runtime goes with:
    [Lean.version.getPatch]. *)
val lean_version_get_patch : unit -> nat

(** Whether the Lean that this runtime goes with is a release:
    [Lean.version.getIsRelease]. *)
val lean_version_get_is_release : unit -> int#

(** The special description of the version of the Lean that this runtime goes
    with: [Lean.version.getSpecialDesc]. *)
val lean_version_get_special_desc : unit -> string

(** The root of Lean's reference manual, which is empty as none is configured:
    [Lean.getManualRoot]. *)
val lean_manual_get_root : unit -> string

(** The Git hash of the Lean that this runtime goes with: [Lean.getGithash]. *)
val lean_get_githash : unit -> string

(** The target of the Lean that this runtime goes with, for this machine:
    [System.Platform.getTarget]. *)
val lean_system_platform_target : unit -> string
