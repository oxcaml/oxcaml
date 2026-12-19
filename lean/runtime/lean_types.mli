(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(** Types of Lean values, for OxCaml code that uses modules compiled from Lean.
*)

(** Natural numbers. *)
module Nat : sig
  (** A Lean [Nat]: an immediate if it fits an OxCaml [int], and otherwise a
      block that only [Lean_nat] reads. *)
  type t

  (** Raises [Invalid_argument] on a negative number. *)
  val of_int : int -> t

  (** [None] if the number does not fit. *)
  val to_int_opt : t -> int option

  (** Raises [Failure] if the number does not fit. *)
  val to_int : t -> int

  (** In decimal. *)
  val to_string : t -> string

  (** [None] unless the string is a non-empty sequence of decimal digits. *)
  val of_string : string -> t option
end

(** Integers. *)
module Int : sig
  (** A Lean [Int]: an immediate if it fits an OxCaml [int], and otherwise a
      block that only [Lean_nat] reads. *)
  type t

  (** The integer of the same value. *)
  val of_int : int -> t

  (** [None] if the number does not fit. *)
  val to_int_opt : t -> int option

  (** Raises [Failure] if the number does not fit. *)
  val to_int : t -> int

  (** In decimal. *)
  val to_string : t -> string

  (** [None] unless the string is a non-empty sequence of decimal digits,
      possibly after a minus sign. *)
  val of_string : string -> t option
end

(** Unicode scalar values. *)
module Char : sig
  (** A Lean [Char], whose value is that of the [Uchar.t]. *)
  type t = Uchar.t
end

(** Immutable arrays. *)
module Array : sig
  (** A Lean [Array] of elements of type ['a] (see [Lean_array]). It is never a
      flat float array: a float element is boxed. *)
  type 'a t

  (** The number of elements. *)
  val length : 'a t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : 'a t -> int -> 'a

  (** The array of the elements of the list, in order. *)
  val of_list : 'a list -> 'a t

  (** The list of the elements of the array, in order. *)
  val to_list : 'a t -> 'a list
end

module Byte_array : sig
  (** A Lean [ByteArray] (see [Lean_sarray]). *)
  type t

  (** The number of bytes. *)
  val length : t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : t -> int -> char

  (** A copy of the bytes of the array. *)
  val to_bytes : t -> bytes

  (** An array holding a copy of the bytes. *)
  val of_bytes : bytes -> t
end

module Float_array : sig
  (** A Lean [FloatArray] (see [Lean_sarray]). *)
  type t

  (** The number of elements. *)
  val length : t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : t -> int -> float

  (** A copy of the elements of the array. *)
  val to_floatarray : t -> floatarray

  (** An array holding a copy of the elements. *)
  val of_floatarray : floatarray -> t
end

module Thunk : sig
  (** A Lean [Thunk] whose value is of type ['a]. *)
  type 'a t
end

module Task : sig
  (** A Lean [Task] whose result is of type ['a]. *)
  type 'a t
end

(** What a program does once, before it runs Lean code. *)
module Program : sig
  (** To be called when the modules of the program have been initialised, by the
      entry point of a Lean program. From then on Lean code sees that
      initialisation is over (which Lean's [IO.initializing] reports), and the
      task manager starts: tasks can run in parallel on other domains rather
      than where they are created, unless the OxCaml runtime cannot make
      domains.

      It also sets up the process as Lean does: [SIGPIPE] is ignored, so that
      writing to a closed pipe is an error rather than the end of the program;
      an uncaught [Stack_overflow] aborts and an uncaught [Out_of_memory] is an
      internal panic. And it sets the size of the minor heap to 8M words, unless
      the program has chosen a size: with [s=] in [OCAMLRUNPARAM] or
      [CAMLRUNPARAM], with [-ocamlrunparam] at link time, or with [Gc.set]. A
      size chosen at link time or with [Gc.set] that is the OxCaml runtime's
      default, 1M words, cannot be told from no choice, and is replaced. *)
  val start : unit -> unit

  (** [start] for an OxCaml program that calls Lean code and keeps its own
      settings of the process: Lean code sees that initialisation is over and
      the task manager starts, but the signals, the handler of uncaught
      exceptions and the minor heap are left as they are. The domains that run
      tasks have the minor heap of the domain that calls this, or the one that
      the program started with if that is larger.

      Until this is called, Lean code that starts a process sets [SIGPIPE] to be
      ignored, as Lean does when a program starts: the initialisers of Lean
      modules run before the entry point of a Lean program calls [start]. A host
      whose Lean modules start processes as they are initialised finds [SIGPIPE]
      ignored, and can set it again after calling this. *)
  val start_in_host : unit -> unit

  (** [run main] runs [main], what the entry point of a Lean program does after
      [start]. As in Lean, a stack overflow on the main domain aborts and
      [Out_of_memory] is an internal panic, and the program does not wait for
      the tasks if [main] raises any other exception: it ends as OxCaml ends a
      program for an uncaught exception, but without letting the tasks finish.
  *)
  val run : (unit -> unit) -> unit

  (** Ends the program as Lean does when [main] returns an error, whose text is
      [message]: prints [uncaught exception: message] on standard error, if it
      can, and exits with status 1. *)
  val uncaught_error : string -> 'a

  (** The arguments of the program, without its name, as Lean's [main] takes
      them: valid UTF-8, each invalid sequence of bytes having become U+FFFD, as
      Lean's [lean_mk_string] makes them. *)
  val arguments : unit -> string list
end
