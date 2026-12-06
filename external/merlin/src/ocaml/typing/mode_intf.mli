(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                    Zesen Qian, Jane Street, London                     *)
(*                                                                        *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module Fmt = Format_doc
open Allowance

(* While all our lattices are bi-Heyting algebras (see [mode.ml]), the extra
   structure is not directly useful to the user, so we only expose the basic
   lattice structure. *)
module type Lattice = sig
  type t

  val min : t

  val max : t

  val le : t -> t -> bool

  (** [equal a b] is equivalent to [le a b && le b a], but defined separately
      for performance reasons *)
  val equal : t -> t -> bool

  val join : t -> t -> t

  val meet : t -> t -> t

  val print : Fmt.formatter -> t -> unit
end

module type Const = sig
  include Lattice

  val legacy : t

  val all : t list lazy_t
end

module type Const_product = sig
  include Const

  type 'a axis

  (** [min_with ax elt] returns [min] but with the axis [ax] set to [elt]. *)
  val min_with : 'a axis -> 'a -> t

  (** [max_with ax elt] returns [max] but with the axis [ax] set to [elt]. *)
  val max_with : 'a axis -> 'a -> t

  (** For interfacing with the user only; potentially slow. *)
  module Per_axis :
    Solver_intf.Lattices with type 'a obj := 'a axis and type 'a elt := 'a
end

type equate_step =
  | Left_le_right
  | Right_le_left

(* CR-soon zqian: remove [simple_error] such that all mode errors are printed
   with hints. *)

(** Simple mode error specific to axis whose carrier type is ['a]. [left] is the
    lower bound of actual mode and [right] is the upper bound of expected mode.
    [left <= right] is false, which is why the submode failed. *)
type 'a simple_error =
  { left : 'a;
    right : 'a
  }

type loosening =
  | Loosened
  | Not_loosened

type print_error_result =
  | Mode  (** A mode constant is printed *)
  | Mode_with_hint  (** A mode constant with hints is printed *)

type print_error = (Fmt.formatter -> print_error_result) simple_error

module type Common = sig
  module Const : Const

  type error

  (** Takes a submode [error] accompanied by a [pinpoint] of the original
      submode, returns an explaining printer for each side. Each printer prints
      either a mode constant name, or "[mode] because ...". The function assumes
      [pinpoint] is already printed, which allows simplifying its own printing.
      The caller is responsible for printing [pinpoint] and placing the result
      of this function in a suitable linguistic context. *)
  val print_error : Mode_hint.pinpoint -> error -> print_error

  type equate_error = equate_step * error

  type simple_error

  val to_simple_error : error -> simple_error

  type 'd t constraint 'd = 'l * 'r

  (* [allowed] and [disallowed] is from [Allowance], see Note [Allowance]
     in allowance.mli. *)

  (** Left-only mode *)
  type l = (allowed * disallowed) t

  (** Right-only mode *)
  type r = (disallowed * allowed) t

  (** Left-right mode *)
  type lr = (allowed * allowed) t

  include Allow_disallow with type (_, _, 'd) sided = 'd t

  val min : lr

  val max : lr

  val legacy : lr

  val generic_level : int

  val rigid_level : int

  val newvar : int -> ('l * 'r) t

  (* How to submode

     Naively, mode constraints need to be justified by some explanation (e.g. a
     location in the source code). For example, for function application [f e],
     we check that the mode of [e] is less than the mode of the parameter of
     [f], and this mode constraint can be justified by pointing to the location
     of [e] in the application. Such explanation should be made into an
     adjunction pair in [Mode_hint.morph] and applied to either modes, such that
     both modes are about the argument (or equivalently, both modes are about
     the parameter) . After the adjustment, the submode itself becomes
     self-evident and doesn't require any mode-related hint.

     However, while both modes can self-explain why they are high or low, they
     don't always know what the "thing" that they both describe is. This
     information is best known by the caller of submode, and encoded in the
     [pinpoint] argument passed to submode. *)

  (** Takes the actual and expected mode of something, check that the actual
      mode is less than the expected mode. In case of error, the error is
      returned and no mutation is done.

      The two modes should be hinted sufficently that the submode is
      self-evident. In particular, the two modes should be about the "same
      thing". See the notes [How to submode] for details. *)
  val submode :
    ?pp:Mode_hint.pinpoint ->
    (allowed * 'r) t ->
    ('l * allowed) t ->
    (unit, error) result
  (* CR-soon zqian: make [pp] mandatory *)

  (** Similar to [submode], but instead of returning an error, raise
      user-friendly errors directly, with [pinpoint] describing the thing whose
      actual and expected modes are being checked.

      If you need more than [pinpoint] as the context in the error message,
      consider [submode]. *)
  val submode_err :
    Mode_hint.pinpoint -> (allowed * 'r) t -> ('l * allowed) t -> unit

  val update_level : int -> ('l * 'r) t -> unit

  val generalize_topology : current_level:int -> ('l * 'r) t -> unit

  val generalize : current_level:int -> ('l * 'r) t -> unit

  val generalize_structure : current_level:int -> ('l * 'r) t -> unit

  (** Similar to [submode_err], but checks the two modes are equal by submoding
      in both directions. *)
  val equate_err : Mode_hint.pinpoint -> lr -> lr -> unit

  val equate : ?pp:Mode_hint.pinpoint -> lr -> lr -> (unit, equate_error) result

  (** Similiar to [submode], but crashes the compiler if errors. Use this
      function if the submode is guaranteed to succeed. *)
  val submode_exn :
    ?pp:Mode_hint.pinpoint -> (allowed * 'r) t -> ('l * allowed) t -> unit

  val equate_exn : lr -> lr -> unit

  val join : (allowed * 'r) t list -> left_only t

  val meet : ('l * allowed) t list -> right_only t

  val newvar_above : int -> (allowed * 'r) t -> ('l * 'r_) t * bool

  val newvar_below : int -> ('l * allowed) t -> ('l_ * 'r) t * bool

  (** Returns true if the mode is a constant or a mode variable at level 0 *)
  val check_const_or_level_0 : ('l * 'r) t -> bool

  val print : ?verbose:bool -> unit -> Fmt.formatter -> ('l * 'r) t -> unit

  (** Returns true if the mode includes a mode variable at generic level *)
  val check_generic : ('l * 'r) t -> bool

  (** zaps non-generic variables to ceil, raises a [Cannot_zap_generic] excetion
      if variable is generic *)
  val zap_to_ceil_exn : ('l * allowed) t -> Const.t

  (** zaps non-generic variables to floor, raises a [Cannot_zap_generic]
      excetion if variable is generic *)
  val zap_to_floor_exn : (allowed * 'r) t -> Const.t

  (** zaps non-generic variables to ceil, returns [None] if variable is generic.
  *)
  val zap_to_ceil : ('l * allowed) t -> Const.t option

  (** zaps non-generic variables to floor, returns [None] if variable is
      generic. *)
  val zap_to_floor : (allowed * 'r) t -> Const.t option
end

module type Common_axis = sig
  module Const : Const

  include
    Common
      with module Const := Const
       and type simple_error = Const.t simple_error

  type 'd hint_const constraint 'd = 'l * 'r

  val of_const : ?hint:'d hint_const -> Const.t -> 'd t

  type 'd hint_morph constraint 'd = 'l * 'r

  val apply_hint : 'd hint_morph -> 'd t -> 'd t
end

module type Axis = sig
  (** An axis with carrier type ['a] *)
  type 'a t

  (** Compare two axes in implication order. If A implies B, then A is before B.
      This is also observed by [printtyp]. *)
  val compare : 'a t -> 'b t -> int

  type packed = P : 'a t -> packed

  val print : Fmt.formatter -> 'a t -> unit

  (** List of all axes, ordered by [compare]. *)
  val all : packed list
end

module type Common_product = sig
  module Axis : Axis

  type 'a simple_axerror := 'a simple_error

  type simple_error = Error : 'a Axis.t * 'a simple_axerror -> simple_error

  module Const : Const_product with type 'a axis := 'a Axis.t

  include
    Common with type simple_error := simple_error and module Const := Const

  type 'd hint_const constraint 'd = 'l * 'r

  val of_const : ?hint:'d hint_const -> Const.t -> 'd t

  type 'd hint_morph constraint 'd = 'l * 'r

  val apply_hint : 'd hint_morph -> 'd t -> 'd t
end

(* These are needed for the destructive substitutions in [Common_axis], as we can't use
    [neg] within the substitution due to type checker limitations *)
type 'd neg_hint_const = 'd neg Mode_hint.const constraint 'd = _ * _

type 'd pos_hint_const = 'd pos Mode_hint.const constraint 'd = _ * _

type 'd neg_hint_morph = 'd neg Mode_hint.morph constraint 'd = _ * _

type 'd pos_hint_morph = 'd pos Mode_hint.morph constraint 'd = _ * _

module type Total = sig
  (** A lattice is a total order iff for any [a] [b], [a <= b] or [b <= a].

      If it's also finite, then the ordering can be represented as a monotone
      injection [ord] into [int], where [a <= b] iff [ord a <= ord b]. *)

  type t

  val ord : t -> int

  val min : t

  val max : t
end

module type S = sig
  module Lattices : sig
    module Total : functor (L : Total) -> sig
      val min : L.t

      val max : L.t

      val le : L.t -> L.t -> bool

      val equal : L.t -> L.t -> bool

      val join : L.t -> L.t -> L.t

      val meet : L.t -> L.t -> L.t
    end
  end

  (** Module for tests that validate internal mode lattice invariants. *)
  module For_testing : sig
    (** A failed internal invariant check. *)
    type error

    (** Print a detailed description of a failed check. *)
    val print_error : Fmt.formatter -> error -> unit

    (** Validates that morphism composition is sound.

        For a selected subset of generated pair of morphisms [f : b -> c] and
        [g : a -> b], this checks that [compose f g] and [fun x -> f (g x)]
        agree on every selected element of [a].

        The selected elements are either every possible lattice element (when
        [full] is [true]) or a smaller spanning set where each axis value is
        covered at least once, but every combination is not (when [full] is
        [false]). *)
    val check_composition_jobs :
      full:bool -> unit -> (unit -> (unit, error) result) list

    (** For the unit tests in oxcaml/tests/typing: the adjoints of morphism
        hints, used by the solver to explain the bounds that a constraint gives
        the other side. *)
    module Hint_morph : sig
      val left_adjoint :
        Mode_hint.pinpoint ->
        ('l * allowed) Mode_hint.morph ->
        Mode_hint.pinpoint * (allowed * disallowed) Mode_hint.morph

      val right_adjoint :
        Mode_hint.pinpoint ->
        (allowed * 'r) Mode_hint.morph ->
        Mode_hint.pinpoint * (disallowed * allowed) Mode_hint.morph
    end

    (** For the unit tests in oxcaml/tests/typing: the lattices and morphisms
        underlying the modes, and their generators used by
        [check_composition_jobs], so that the tests can check their laws. *)
    module Lattices_mono : sig
      type 'a obj

      type packed_obj = Obj : 'a obj -> packed_obj

      val all_objs : packed_obj list

      val print_obj : Fmt.formatter -> 'a obj -> unit

      val compare_obj : 'a obj -> 'b obj -> int

      val equal_obj : 'a obj -> 'b obj -> ('a, 'b) Misc.is_eq

      (** All the elements of an object if [full], a spanning subset otherwise.
      *)
      val get_elements : full:bool -> 'a obj -> 'a list

      val print : 'a obj -> Fmt.formatter -> 'a -> unit

      val le : 'a obj -> 'a -> 'a -> bool

      val equal : 'a obj -> 'a -> 'a -> bool

      val compare_total : 'a obj -> 'a -> 'a -> int

      val min : 'a obj -> 'a

      val max : 'a obj -> 'a

      val join : 'a obj -> 'a -> 'a -> 'a

      val meet : 'a obj -> 'a -> 'a -> 'a

      val imply : 'a obj -> 'a -> 'a -> 'a

      type ('a, 'b, 'd) morph

      type 'b to_ = To : ('a, 'b, neither) morph -> 'b to_

      (** Morphisms into an object, from the generators of
          [check_composition_jobs]. *)
      val morphs_to : full:bool -> 'b obj -> 'b to_ list

      val src : 'b obj -> ('a, 'b, 'd) morph -> 'a obj

      val apply : 'b obj -> ('a, 'b, 'd) morph -> 'a -> 'b

      val compose :
        'c obj -> ('b, 'c, 'd) morph -> ('a, 'b, 'd) morph -> ('a, 'c, 'd) morph

      val compare_morph :
        'b obj ->
        ('a0, 'b, 'l0 * 'r0) morph ->
        ('a1, 'b, 'l1 * 'r1) morph ->
        int

      val equal_morph :
        'b obj ->
        ('a0, 'b, 'l0 * 'r0) morph ->
        ('a1, 'b, 'l1 * 'r1) morph ->
        ('a0, 'a1) Misc.is_eq

      val print_morph : 'b obj -> Fmt.formatter -> ('a, 'b, 'd) morph -> unit

      module Axis : sig
        type ('p, 'r) t

        type 'p from = From : ('p, 'r) t -> 'p from

        val from : 'p obj -> 'p from list

        val proj : ('p, 'r) t -> 'p -> 'r

        val set : ('p, 'r) t -> 'r -> 'p -> 'p

        val equal : ('p, 'r0) t -> ('p, 'r1) t -> ('r0, 'r1) Misc.is_eq

        val print : Fmt.formatter -> ('p, 'r) t -> unit
      end

      val proj_obj : ('p, 'r) Axis.t -> 'p obj -> 'r obj

      module For_hint : sig
        type 'a responsible_axis =
          | None_responsible : 'a responsible_axis
          | All_responsible : 'a responsible_axis
          | Axis : ('a, 'a_x) Axis.t -> 'a responsible_axis

        val find_responsible_axis_all :
          ('a, 'b, 'l * 'r) morph -> 'a responsible_axis

        val find_responsible_axis_proj :
          ('a, 'b, 'l * 'r) morph -> ('b, 'b_ax) Axis.t -> 'a responsible_axis
      end
    end
  end

  val print_longident : (Fmt.formatter -> Longident.t -> unit) ref

  (* CR-someday zqian: find a better stroy to erase bounds (and hints) that incorporates
     into [disallow_*]. *)

  (** Remove hints from all variables that have been created. See the comments
      on [erase_hint] in [Solver_intf] for details. *)
  val erase_hints : unit -> unit

  (** Resets the counter allocating the (negative) ids of persistent copies of
      mode variables. (see [Subst.reset_additional_action_id]). *)
  val reset_persistent_id : unit -> unit

  module Hint = Mode_hint

  (** Prints a [pinpoint]. Say "a foo" if [definite] is [false], say "the foo"
      otherwise. Defaults to the latter. *)
  val print_pinpoint :
    Hint.pinpoint ->
    (definite:bool -> capitalize:bool -> Fmt.formatter -> unit) option

  (** Same as [print_pinpoint], but prints only the description, without the
      location. *)
  val print_pinpoint_desc :
    Hint.pinpoint_desc ->
    (definite:bool -> capitalize:bool -> Fmt.formatter -> unit) option

  type nonrec 'a simple_error = 'a simple_error

  type changes

  val undo_changes : changes -> unit

  val set_append_changes : (changes ref -> unit) -> unit

  type copy_scope

  val with_copy_scope : (copy_scope -> 'a) -> 'a

  type nonrec allowed = allowed

  type nonrec disallowed = disallowed

  type nonrec equate_step = equate_step

  type ('a, 'd) mode constraint 'd = 'l * 'r

  type ('a, 'b) monadic_comonadic =
    { monadic : 'a;
      comonadic : 'b
    }

  module type Common_axis_pos = sig
    module Const : Const

    include
      Common_axis
        with module Const := Const
         and type 'd t = (Const.t, 'd pos) mode
         and type 'd hint_const := 'd pos_hint_const
         and type 'd hint_morph := 'd pos_hint_morph
  end

  module type Common_axis_neg = sig
    module Const : Const

    include
      Common_axis
        with module Const := Const
         and type 'd t = (Const.t, 'd neg) mode
         and type 'd hint_const := 'd neg_hint_const
         and type 'd hint_morph := 'd neg_hint_morph
  end

  module Locality : sig
    module Const : sig
      type t =
        | Global
        | Local

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val global : lr

    val local : lr

    module Guts : sig
      (** This module exposes some functions that allow callers to inspect modes
          directly, which could be useful for error printing and dev tools (such
          as merlin). Any usage of this in type checking should be pondered. *)

      (** Returns [Some c] if the given mode has been constrained to constant
          [c]. see notes on [get_floor] in [solver_intf.mli] for cautions. *)
      val check_const : (allowed * allowed) t -> Const.t option

      (** Similar to [check_const] but doesn't run the further constraining
          needed for precise bounds. As a result, it is inexpensive and returns
          a conservative result. I.e., it might return [None] for
          fully-constrained modes. *)
      val check_const_conservative : ('l * 'r) t -> Const.t option
    end
  end

  module Regionality : sig
    module Const : sig
      type t =
        | Global
        | Regional
        | Local

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val global : lr

    val regional : lr

    val local : lr
  end

  module Linearity : sig
    module Const : sig
      type t =
        | Many
        | Once

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val many : lr

    val once : lr
  end

  module Portability : sig
    module Const : sig
      type t =
        | Portable
        | Shareable
        | Corruptible
        | Nonportable

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const
  end

  module Uniqueness : sig
    module Const : sig
      type t =
        | Unique
        | Aliased

      include Const with type t := t
    end

    include Common_axis_neg with module Const := Const

    val aliased : lr

    val unique : lr
  end

  module Contention : sig
    module Const : sig
      type t =
        | Uncontended
        | Corrupted
        | Shared
        | Contended

      include Const with type t := t
    end

    include Common_axis_neg with module Const := Const
  end

  module Forkable : sig
    module Const : sig
      type t =
        | Forkable
        | Unforkable

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val unforkable : lr

    val forkable : lr
  end

  module Yielding : sig
    module Const : sig
      type t =
        | Unyielding
        | Yielding

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val yielding : lr

    val unyielding : lr
  end

  module Statefulness : sig
    module Const : sig
      type t =
        | Stateless
        | Writing
        | Reading
        | Stateful

      include Const with type t := t
    end

    include Common_axis_pos with module Const := Const

    val stateless : lr

    val writing : lr

    val reading : lr

    val stateful : lr
  end

  module Visibility : sig
    module Const : sig
      type t =
        | Read_write
        | Read
        | Write
        | Immutable

      include Const with type t := t
    end

    include Common_axis_neg with module Const := Const

    val immutable : lr

    val read : lr

    val write : lr

    val read_write : lr
  end

  (* CR-soon zqian: rewrite other axes into this shape as well. *)
  module Staticity : sig
    type const =
      | Static
      | Dynamic

    include Common_axis_neg with type Const.t = const
  end

  type 'a comonadic_with =
    { areality : 'a;
      linearity : Linearity.Const.t;
      portability : Portability.Const.t;
      forkable : Forkable.Const.t;
      yielding : Yielding.Const.t;
      statefulness : Statefulness.Const.t
    }

  type monadic =
    { uniqueness : Uniqueness.Const.t;
      contention : Contention.Const.t;
      visibility : Visibility.Const.t;
      staticity : Staticity.Const.t
    }

  module Axis : sig
    (** ('p, 'r) t represents a projection from a product of type ['p] to an
        element of type ['r].

        NB: must listed in the order of axis implication. See [typemode.ml]. *)
    type ('p, 'r) t =
      | Areality : ('a comonadic_with, 'a) t
      | Forkable : ('areality comonadic_with, Forkable.Const.t) t
      | Yielding : ('areality comonadic_with, Yielding.Const.t) t
      | Linearity : ('areality comonadic_with, Linearity.Const.t) t
      | Statefulness : ('areality comonadic_with, Statefulness.Const.t) t
      | Portability : ('areality comonadic_with, Portability.Const.t) t
      | Uniqueness : (monadic, Uniqueness.Const.t) t
      | Visibility : (monadic, Visibility.Const.t) t
      | Contention : (monadic, Contention.Const.t) t
      | Staticity : (monadic, Staticity.Const.t) t

    val print : Fmt.formatter -> ('p, 'r) t -> unit

    val equal : ('p, 'r0) t -> ('p, 'r1) t -> ('r0, 'r1) Misc.is_eq
  end

  module type Mode := sig
    module Areality : Common_axis_pos

    module Monadic : sig
      include
        Common_product
          with type Const.t = monadic
           and type 'a Axis.t = (monadic, 'a) Axis.t
           and type 'd hint_morph := 'd neg_hint_morph
           and type 'd hint_const := 'd neg_hint_const

      val proj : 'a Axis.t -> ('r * 'l) t -> ('a, 'l * 'r) mode

      (** For interfacing with the user only; potentially slow. *)
      module Per_axis : sig
        val zap_to_floor : 'a Axis.t -> ('a, 'l * allowed) mode -> 'a

        val zap_to_ceil : 'a Axis.t -> ('a, allowed * 'r) mode -> 'a
      end

      val min_with : 'a Axis.t -> ('a, 'l * 'r) mode -> ('r * disallowed) t
    end

    module Comonadic : sig
      include
        Common_product
          with type Const.t = Areality.Const.t comonadic_with
           and type 'a Axis.t = (Areality.Const.t comonadic_with, 'a) Axis.t
           and type 'd hint_morph := 'd pos_hint_morph
           and type 'd hint_const := 'd pos_hint_const

      val proj : 'a Axis.t -> ('l * 'r) t -> ('a, 'l * 'r) mode

      (** For interfacing with the user only; potentially slow. *)
      module Per_axis : sig
        val zap_to_floor : 'a Axis.t -> ('a, allowed * 'r) mode -> 'a

        val zap_to_ceil : 'a Axis.t -> ('a, 'l * allowed) mode -> 'a
      end

      module Guts : sig
        (** Returns the precise floor of a mode. see notes on [get_floor] in
            [solver_intf.mli] for cautions. *)
        val get_floor : (allowed * 'r) t -> Const.t
      end

      val max_with : 'a Axis.t -> ('a, 'l * 'r) mode -> (disallowed * 'r) t
    end

    module Axis : sig
      (** Represents a mode axis in this product whose constant is ['a], and
          whose allowance is ['d1] given the product's allowance ['d0]. *)
      type 'a t =
        | Comonadic : 'a Comonadic.Axis.t -> 'a t
        | Monadic : 'a Monadic.Axis.t -> 'a t

      include Axis with type 'a t := 'a t
    end

    type ('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j) modes =
      { areality : 'a;
        linearity : 'b;
        uniqueness : 'c;
        portability : 'd;
        contention : 'e;
        forkable : 'f;
        yielding : 'g;
        statefulness : 'h;
        visibility : 'i;
        staticity : 'j
      }

    module Const : sig
      include
        Const
          with type t =
            ( Areality.Const.t,
              Linearity.Const.t,
              Uniqueness.Const.t,
              Portability.Const.t,
              Contention.Const.t,
              Forkable.Const.t,
              Yielding.Const.t,
              Statefulness.Const.t,
              Visibility.Const.t,
              Staticity.Const.t )
            modes

      module Option : sig
        type some = t

        type t =
          ( Areality.Const.t option,
            Linearity.Const.t option,
            Uniqueness.Const.t option,
            Portability.Const.t option,
            Contention.Const.t option,
            Forkable.Const.t option,
            Yielding.Const.t option,
            Statefulness.Const.t option,
            Visibility.Const.t option,
            Staticity.Const.t option )
          modes

        val none : t

        val value : t -> default:some -> some

        val print : Fmt.formatter -> t -> unit

        val proj : 'a Axis.t -> t -> 'a option

        val set : 'a Axis.t -> 'a option -> t -> t

        val partial_print : Fmt.formatter -> t -> unit
      end

      val is_max : 'a Axis.t -> 'a -> bool

      val is_min : 'a Axis.t -> 'a -> bool

      val split : t -> (Monadic.Const.t, Comonadic.Const.t) monadic_comonadic

      val merge : (Monadic.Const.t, Comonadic.Const.t) monadic_comonadic -> t

      (** [diff a b] returns [None] for axes where [a] and [b] match, and
          [Some a0] for axes where [a] is [a0] and [b] isn't. *)
      val diff : t -> t -> Option.t

      (** Similar to [With_locality.close_over] but for constants *)
      val close_over : t -> Comonadic.Const.t

      (** Similar to [With_locality.partial_apply] but for constants *)
      val partial_apply : t -> Comonadic.Const.t

      (** Similar to [comonadic_to_monadic_min] but for constants *)
      val comonadic_to_monadic_min : Comonadic.Const.t -> Monadic.Const.t

      (** Similar to [monadic_to_comonadic_min] but for constants *)
      val monadic_to_comonadic_min : Monadic.Const.t -> Comonadic.Const.t

      (** Prints a constant on any axis. *)
      val print_axis : 'a Axis.t -> Fmt.formatter -> 'a -> unit
    end

    (** Existentially holds a mode together with its axis. *)
    type atom = Atom : 'a Axis.t * 'a -> atom

    type error =
      | Monadic of Monadic.error
      | Comonadic of Comonadic.error

    type 'a simple_axerror := 'a simple_error

    type simple_error = Error : 'a Axis.t * 'a simple_axerror -> simple_error

    type 'd t = ('d Monadic.t, 'd Comonadic.t) monadic_comonadic

    (** Scope containing pending zap jobs *)
    type zap_scope

    val with_zap_scope : (zap_scope:zap_scope -> 'a) -> 'a

    val create_zap_scope : unit -> zap_scope

    val resolve_zap_scope : zap_scope -> unit

    (** Exposed subset of the monotone Lattices interface *)
    module C : sig
      type ('a, 'b, 'd) morph

      type 'a obj

      val le : 'a obj -> 'a -> 'a -> bool

      val equal_obj : 'a obj -> 'b obj -> ('a, 'b) Misc.is_eq

      val src : 'b obj -> ('a, 'b, 'd) morph -> 'a obj

      val id : ('a, 'a, 'd) morph

      val compose :
        'c obj -> ('b, 'c, 'd) morph -> ('a, 'b, 'd) morph -> ('a, 'c, 'd) morph

      val equal_morph :
        'b obj ->
        ('a0, 'b, 'l0 * 'r0) morph ->
        ('a1, 'b, 'l1 * 'r1) morph ->
        ('a0, 'a1) Misc.is_eq

      val compare_morph :
        'b obj ->
        ('a0, 'b, 'l0 * 'r0) morph ->
        ('a1, 'b, 'l1 * 'r1) morph ->
        int

      val left_adjoint :
        'b obj -> ('a, 'b, 'l * allowed) morph -> ('b, 'a, left_only) morph

      val disallow_right :
        ('a, 'b, 'l * 'r) morph -> ('a, 'b, 'l * disallowed) morph

      val apply : 'b obj -> ('a, 'b, 'd) morph -> 'a -> 'b

      val print_morph : 'b obj -> Fmt.formatter -> ('a, 'b, 'd) morph -> unit
    end

    (** The exposed description of modes *)
    module Desc : sig
      module Var : sig
        type 'a t

        type ('b, 'd) t_with_morph =
          | Amorphvar : 'a t * ('a, 'b, 'd) C.morph -> ('b, 'd) t_with_morph

        module Head : sig
          type 'a t =
            { desc_id : int;
              desc_upper : 'a;
              desc_lower : 'a;
              desc_vlower : ('a, left_only) t_with_morph list;
              desc_level : int
            }

          val equal : 'a t -> 'b t -> bool

          val hash : 'a t -> int
        end

        val force : 'a C.obj -> 'a t -> 'a Head.t
      end

      type ('b, 'd) morphvar =
        | Amorphvar : 'a Var.Head.t * ('a, 'b, 'd) C.morph -> ('b, 'd) morphvar

      type ('a, 'd) t =
        | Amode : 'a -> ('a, 'l * 'r) t
        | Amodevar : ('a, 'd) morphvar -> ('a, 'd) t
        | Amodejoin :
            'a * ('a, 'l * disallowed) morphvar list
            -> ('a, 'l * disallowed) t
        | Amodemeet :
            'a * ('a, disallowed * 'r) morphvar list
            -> ('a, disallowed * 'r) t

      val equal : 'a C.obj -> ('a, 'l * 'r) t -> ('a, 'l * 'r) t -> bool

      val print : 'a C.obj -> Fmt.formatter -> ('a, 'l * 'r) t -> unit
    end

    val obj_monadic : Monadic.Const.t C.obj

    val obj_comonadic : Comonadic.Const.t C.obj

    val get_comonadic_desc : 'd Comonadic.t -> (Comonadic.Const.t, 'd) Desc.t

    val get_monadic_desc :
      ('l * 'r) Monadic.t -> (Monadic.Const.t, 'r * 'l) Desc.t

    val meet_const_morph : 'a -> ('a, 'a, allowed * disallowed) C.morph

    val pretty_print_monadic_morph :
      (Fmt.formatter -> 'a -> unit) ->
      'a ->
      Fmt.formatter ->
      ('d, Monadic.Const.t, 'f) C.morph ->
      unit

    val pretty_print_comonadic_morph :
      (Fmt.formatter -> 'a -> unit) ->
      'a ->
      Fmt.formatter ->
      ('d, Comonadic.Const.t, 'f) C.morph ->
      unit

    include
      Common
        with module Const := Const
         and type error := error
         and type simple_error := simple_error
         and type 'd t := 'd t

    (* CR-soon zqian: take [?hint:(_, _) monadic_comonadic] instead. *)
    val of_const :
      ?hint_monadic:('l * 'r) neg Hint.const ->
      ?hint_comonadic:('l * 'r) pos Hint.const ->
      Const.t ->
      ('l * 'r) t

    val to_const_exn : lr -> Const.t

    val to_of_const_exn : lr -> lr

    module List : sig
      (* No new types exposed to avoid too many type names *)
      include Allow_disallow with type (_, _, 'd) sided = 'd t list
    end

    val proj_comonadic :
      'a Comonadic.Axis.t -> ('l * 'r) t -> ('a, 'l * 'r) mode

    val proj_monadic : 'a Monadic.Axis.t -> ('l * 'r) t -> ('a, 'r * 'l) mode

    val meet_const : Comonadic.Const.t -> ('l * 'r) t -> ('l * disallowed) t

    val join_const : Monadic.Const.t -> ('l * 'r) t -> (disallowed * 'r) t

    val meet_const_with :
      'a Comonadic.Axis.t -> 'a -> ('l * 'r) t -> ('l * disallowed) t

    val join_const_with :
      'a Monadic.Axis.t -> 'a -> ('l * 'r) t -> (disallowed * 'r) t

    (** [max_with ax elt] returns [max] but with the axis [ax] set to [elt]. *)
    val max_with_comonadic :
      'a Comonadic.Axis.t -> ('a, 'l * 'r) mode -> (disallowed * 'r) t

    (** [min_with ax elt] returns [min] but with the axis [ax] set to [elt]. *)
    val min_with_comonadic :
      'a Comonadic.Axis.t -> ('a, 'l * 'r) mode -> ('l * disallowed) t

    (** [min_with_monadic ax elt] returns [min] but with the monadic axis [ax]
        set to [elt]. *)
    val min_with_monadic :
      'a Monadic.Axis.t -> ('a, 'l * 'r) mode -> ('r * disallowed) t

    (** [max_with_monadic ax elt] returns [max] but with the monadic axis [ax]
        set to [elt]. *)
    val max_with_monadic :
      'a Monadic.Axis.t -> ('a, 'l * 'r) mode -> (disallowed * 'l) t

    (** Registers a mode in the scope, to be zapped to legacy when the scope is
        resolved. See [zap_to_legacy] for an explanation of [arg]. *)
    val add_mode_to_zap_scope :
      arg:bool -> (allowed * allowed) t -> zap_scope -> unit

    (** Zaps non-generic variables to legacy, raises a [Cannot_zap_generic]
        exception if a variable is generic. See [zap_to_legacy] for an
        explanation of [arg]. *)
    val zap_to_legacy_exn : arg:bool -> lr -> Const.t

    (** Zaps non-generic variables to legacy, returns [None] if a variable is
        generic.

        [arg] determines co-/contravariance, and is used to infer the most
        general mode for implied middle values on monadic axes.

        Consider:

        {[
          (* Implies [read shared]. *)
          let zap_arg_read (x @ read) = ()

          (* Implies [read uncontended]. *)
          let zap_ret_read x : _ @ read = ()
        ]} *)
    val zap_to_legacy : arg:bool -> lr -> Const.t option

    (** Zaps all variables to legacy (including generic variables): use with
        caution. See [zap_to_legacy] for an explanation of [arg]. *)
    val zap_to_legacy_force : ?commit:bool -> arg:bool -> lr -> Const.t

    val zap_to_floor_force : (allowed * 'r) t -> Const.t

    val zap_to_ceil_exn : ('l * allowed) t -> Const.t

    val zap_to_floor_exn : (allowed * 'r) t -> Const.t

    val comonadic_to_monadic_min :
      ?hint:('r * disallowed) neg Hint.morph ->
      ('l * 'r) Comonadic.t ->
      ('r * disallowed) Monadic.t

    val monadic_to_comonadic_max :
      ('r * disallowed) Monadic.t -> (disallowed * 'r) Comonadic.t

    (* The following two are about the scenario where we partially apply a
       function [A -> B -> C] to [A] and get back [B -> C]. The mode of the
       three are constrained. *)

    (** Returns the lower bound needed for [B -> C] in relation to [A] *)
    val close_over :
      (('l * allowed) Monadic.t, (allowed * 'r) Comonadic.t) monadic_comonadic ->
      l

    (** Returns the lower bound needed for [B -> C] in relation to [A -> B -> C]
    *)
    val partial_apply : (allowed * 'r) t -> l

    (** Copies a mode variable and its children from generic level to the
        current level *)
    val instantiate :
      copy_scope:copy_scope -> current_level:int -> ('l * 'r) t -> ('l * 'r) t

    (** Copies a mode variable and its children at generic level, preserving
        levels *)
    val copy_generic : copy_scope:copy_scope -> ('l * 'r) t -> ('l * 'r) t

    (** Deeply copies a mode variable and all its children, preserving levels.
        The copies receive negative ids (mirroring [Subst.newpersty] for types)
        and are suitable for storing in a cmi file. *)
    val copy_for_saving : copy_scope:copy_scope -> ('l * 'r) t -> ('l * 'r) t

    (** Deeply copies a mode variable and all its children, preserving levels.
        The copies receive positive ids. *)
    val copy_for_restoring : copy_scope:copy_scope -> ('l * 'r) t -> ('l * 'r) t

    module Guts : sig
      (** Returns [Some c] if the given mode has been constrained to constant
          [c]. see notes on [get_floor] in [solver_intf.mli] for cautions. *)
      val check_const : (allowed * allowed) t -> Const.t option

      (** Returns the precise ceiling of a mode. see notes on [get_ceil] in
          [solver_intf.mli] for cautions. *)
      val get_ceil : ('l * allowed) t -> Const.t

      (** [sub_loose m1 m2] checks that the loose upper bound of [m1] is below
          the loose lower bound of [m2]. This is a sound but incomplete
          approximation of [submode m1 m2] that neither zaps nor allocates. *)
      val sub_loose : ('l1 * 'r1) t -> ('l2 * 'r2) t -> bool

      (** Checks that a constant is within the precise bounds of a mode. see
          notes on [get_floor] in [solver_intf.mli] for cautions. *)
      val in_bounds : Const.t -> (allowed * allowed) t -> bool

      (** Zap a mode toward the floor of [towards]. Axes that are either
          strictly above or below [towards] end up as close as possible to the
          semantic lower bound of [towards]. Returns [None] if the mode is
          generic. *)
      val zap_towards_floor_of : lr -> towards:lr -> Const.t option

      (** Zap a mode toward the ceil of [towards]. Axes that are either strictly
          above or below [towards] end up as close as possible to the semantic
          upper bound of [towards]. Returns [None] if the mode is generic. *)
      val zap_towards_ceil_of : lr -> towards:lr -> Const.t option
    end
  end

  (** The most general mode. Used in most type checking, including in value
      bindings in [Env] *)
  module With_regionality : Mode with module Areality := Regionality

  (** The mode on arrow types. Compared to [With_regionality], it contains the
      [Locality] axis instead of [Regionality] axis, as arrow types are exposed
      to users and would be hard to understand if it involves [Regionality]. *)
  module With_locality : Mode with module Areality := Locality

  module Const : sig
    val with_locality_as_regionality :
      With_locality.Const.t -> With_regionality.Const.t

    val value_to_alloc_r2l : With_regionality.Const.t -> With_locality.Const.t

    val apply_implications :
      With_locality.Const.Option.t -> With_locality.Const.Option.t

    val erase_implications :
      With_locality.Const.t -> With_locality.Const.Option.t

    module Axis : sig
      val with_locality_as_regionality :
        With_locality.Axis.packed -> With_regionality.Axis.packed

      val is_areality :
        'a With_locality.Axis.t ->
        (('a, Locality.Const.t) Misc.eq, 'a With_regionality.Axis.t) Either.t
    end

    val locality_as_regionality : Locality.Const.t -> Regionality.Const.t
  end

  (** Inject locality into regionality *)
  val locality_as_regionality : Locality.l -> Regionality.l

  (** Similar to [locality_as_regionality], behaves as identity on other axes *)
  val with_locality_as_regionality :
    ?allocation:Hint.allocation ->
    ('l * 'r) With_locality.t ->
    ('l * 'r) With_regionality.t

  (** Similar to [local_to_regional], behaves as identity in other axes *)
  val with_locality_to_regionality_l2r :
    ('l * 'r) With_locality.t -> ('l * disallowed) With_regionality.t

  (** Similar to [regional_to_local], behaves as identity on other axes *)
  val with_regionality_to_locality_r2l :
    ('l * 'r) With_regionality.t -> ('l * 'r) With_locality.t

  (** Similar to [regional_to_global], behaves as identity on other axes *)
  val with_regionality_to_locality_r2g :
    ?allocation:Hint.allocation ->
    ('l * 'r) With_regionality.t ->
    (disallowed * 'r) With_locality.t

  module Modality : sig
    module Comonadic : sig
      module Atom : sig
        type 'a t =
          | Meet_const of 'a
              (** [Meet_const c] takes [x] and returns [meet c x]. [c] can be
                  [max] in which case it's the identity modality. *)
        [@@unboxed]
      end
    end

    module Monadic : sig
      module Atom : sig
        type 'a t =
          | Join_const of 'a
              (** [Join_const c] takes [x] and returns [join c x]. [c] can be
                  [min] in which case it's the identity modality. *)
        [@@unboxed]
      end
    end

    module Axis : sig
      type 'a t =
        | Monadic : 'a With_regionality.Monadic.Axis.t -> 'a Monadic.Atom.t t
        | Comonadic :
            'a With_regionality.Comonadic.Axis.t
            -> 'a Comonadic.Atom.t t

      type packed = P : 'a t -> packed

      val of_value : With_regionality.Axis.packed -> packed

      val to_value : packed -> With_regionality.Axis.packed

      val compare : packed -> packed -> int
    end

    type atom = Atom : 'a Axis.t * 'a -> atom

    (** For interfacing with the user only; potentially slow. *)
    module Per_axis : sig
      (** Test if the given modality is the identity modality. *)
      val is_id : 'a Axis.t -> 'a -> bool

      (** Test if the given modality is a constant modality. *)
      val is_constant : 'a Axis.t -> 'a -> bool

      val le : 'a Axis.t -> 'a -> 'a -> bool

      val print : 'a Axis.t -> Fmt.formatter -> 'a -> unit
    end

    type error = Error : 'a Axis.t * 'a simple_error -> error

    type nonrec equate_error = equate_step * error

    (* In the following we have both [Const.t] and [t]. The former is parameterized by
       constant modes and thus its behavior fully determined. It is what users read and
       write on constructor arguments, record fields and value descriptions in signatures.

       The latter is parameterized by variable modes and thus its behavior changes as the
       variable modes change. It is used in module type inference: structures are inferred
       to have a signature containing a list of value descriptions, each of which carries a
       modality. This modality depends on the mode of the value, which is a variable.
       Therefore, we parameterize the modality over the variable mode.

       Utilities are provided to convert between [Const.t] and [t], such as [of_const],
       [zap_to_id], [zap_to_floor], etc.. *)

    module Const : sig
      (** A modality that acts on [With_regionality] axes. Conceptually it is a
          record where individual fields can be [set] or [proj]. *)
      type t

      (** The identity modality. *)
      val id : t

      (** Test if the given modality is the identity modality. *)
      val is_id : t -> bool

      (* CR-soon zqian: make the [hint] below mandatory *)

      (** Apply a modality on left mode. *)
      val apply_left :
        ?is_contained_by:Hint.is_contained_by ->
        t ->
        (allowed * 'r) With_regionality.t ->
        With_regionality.l

      (** Apply a modality on right mode. *)
      val apply_right :
        ?is_contained_by:Hint.is_contained_by ->
        t ->
        ('l * allowed) With_regionality.t ->
        With_regionality.r

      (** [concat ~then t] returns the modality that is [then_] after [t]. *)
      val concat : then_:t -> t -> t

      (** Apply a modality on a constant *)
      val apply_const :
        t -> With_regionality.Const.t -> With_regionality.Const.t

      (** [set a t] overwrites an axis of [t] to be [a]. *)
      val set : 'a Axis.t -> 'a -> t -> t

      (** [proj ax t] projects out the axis [ax] of [t]. *)
      val proj : 'a Axis.t -> t -> 'a

      (** [diff t0 t1] returns a list of atoms in [t1] that are different than
          [t0]. *)
      val diff : t -> t -> atom list

      (** [equate t0 t1] checks that [t0 = t1]. Definition: [t0 = t1] iff
          [t0 <= t1] and [t1 <= t0]. *)
      val equate : t -> t -> (unit, equate_error) Result.t

      (** Printing for debugging. *)
      val print : Fmt.formatter -> t -> unit
    end

    (** A modality that acts on [With_regionality] modes. Conceptually it is a
        record where individual fields can be [set] or [proj]. *)
    type t

    (* CR-someday zqian: [undefined] is only used for [val_modalities] and
       [md_modalities]. Consider moving the logic there. *)

    (** The undefined modality. *)
    val undefined : t

    (** Check if the given modality is [undefined]. *)
    val is_undefined : t -> bool

    (* CR zqian: note that currently, [apply] and [sub] and [zap] are NOT
       coherent for comonadic axes. That is, we do NOT have
       [apply t m = Const.apply (zap t) m]. This is probably fine. *)

    (** Apply a modality on a left mode. The calller should ensure that
        [apply t m] is only called for [m >= md_mode] for inferred modalities.
    *)
    val apply_left :
      ?is_contained_by:Hint.is_contained_by ->
      t ->
      (allowed * 'r) With_regionality.t ->
      With_regionality.l

    (** [sub t0 t1] checks that [t0 <= t1]. Definition: [t0 <= t1] iff
        [forall a. t0(a) <= t1(a)].

        In case of failure, [Error (ax, {left; right})] is returned, where [ax]
        is the axis on which the modalities disagree. [left] is the projection
        of [t0] on [ax], and [right] is the projection of [t1] on [ax]. *)
    val sub : t -> t -> (unit, error) Result.t

    (** [equate t0 t1] checks that [t0 = t1]. Definition: [t0 = t1] iff
        [t0 <= t1] and [t1 <= t0]. *)
    val equate : t -> t -> (unit, equate_error) Result.t

    (** Printing for debugging. *)
    val print : Fmt.formatter -> t -> unit

    (** Given [md_mode] the mode of a module, and [mode] the mode of a value to
        be put in that module, return the inferred modality to be put on the
        value description in the inferred module type.

        The caller should ensure that for comonadic axes, [md_mode >= mode]. *)
    val infer : md_mode:With_regionality.lr -> mode:With_regionality.lr -> t

    (* The following zapping functions possibly mutate a potentially inferred
       modality [m] to a constant modality [c]. The constant modality is
       returned. The following coherence conditions hold:
       - [m <= c] always holds, even after further mutations to [m].
       - [c0 <= c1] always holds, where [c0] and [c1] are results of two
          abitrary zappings of some [m], even after further mutations to [m].
          Essentially that means [c0 = c1].

       NB: zapping an inferred modality will mutate both [md_mode] and [mode]
       to the degree sufficient to fix the modality, but the modes could
       remain unfixed.
    *)

    (** Zap an inferred modality towards identity modality. *)
    val zap_to_id : t -> Const.t

    (** Zap an inferred modality towards the lowest (strongest) modality. *)
    val zap_to_floor : t -> Const.t

    (** Asserts the given modality is a const modality, and returns it. *)
    val to_const_exn : t -> Const.t

    (** Checks if the given modality is a const modality *)
    val to_const_opt : t -> Const.t option

    (** Inject a constant modality. *)
    val of_const : Const.t -> t

    (** The top modality; [sub x max] succeeds for any [x]. *)
    val max : t
  end

  (** Some modes on an axis might be indistinguishable for values of some type,
      in which case the actual mode of values can be strenghthened (or
      equivalently the expected mode loosened) accordingly to make more programs
      mode-check. The capabilities/permissions to perform such adjustments are
      called mode crossing and depicted in this module.

      We define an ordering on the crossings: [t0 <= t1] iff [t0] allows more
      adjustments than [t1]. By this ordering, the currently representable
      crossings form a lattice:
      - The bottom crossing allows any adjustments on this axis, which
        trivializes the axis.
      - The top crossing allows no adjustments on this axis, which is the safe
        default.
      - Joining two crossings gives a crossing that's less permissive than both.
      - Meeting two crossings gives a crossing that's more permissive than both.
  *)
  module Crossing : sig
    module Monadic : sig
      module Atom : sig
        (** The mode crossing capability on a monadic axis whose carrier type is
            ['a]. Currently it has only one constructor and is thus unboxed. *)
        type 'a t =
          | Modality of 'a Modality.Monadic.Atom.t
              (** The mode crossing caused by a modality atom on an axis whose
                  carrier type is ['a]. For a concrete example, consider:
                  {[
                    type 'x r = { x : 'x @@ portable } [@@unboxed]
                  ]}
                  The type ['x r] can cross the portability axis. This is
                  represented as
                  [Modality (Meet_const Portable) : Portability.Const.t t]. *)
        [@@unboxed]
      end

      (** The mode crossing capability on the whole monadic fragment. *)
      type t

      include Lattice with type t := t

      (** Create a mode crossing on the monadic fragment from the collection of
          mode crossings on each monadic axes. *)
      val create :
        uniqueness:Uniqueness.Const.t Atom.t ->
        contention:Contention.Const.t Atom.t ->
        visibility:Visibility.Const.t Atom.t ->
        staticity:Staticity.Const.t Atom.t ->
        t

      (** Apply mode crossing on a right monadic [With_locality] fragment. *)
      val apply_right_with_locality :
        t ->
        (disallowed * 'r) With_locality.Monadic.t ->
        (disallowed * 'r) With_locality.Monadic.t
    end

    module Comonadic : sig
      module Atom : sig
        (** The mode crossing capability on a comonadic axis whose carrier type
            is ['a]. Currently it has only one constructor and is thus unboxed.
        *)
        type 'a t =
          | Modality of 'a Modality.Comonadic.Atom.t
              (** See comment on the similar constructor in [Monadic.Atom.t] *)
        [@@unboxed]
      end

      (** The mode crossing capability on the whole comonadic fragment. *)
      type t

      include Lattice with type t := t

      (** Create a mode crossing on the comonadic fragment from the collection
          of mode crossings on each comonadic axes. *)
      val create :
        regionality:Regionality.Const.t Atom.t ->
        linearity:Linearity.Const.t Atom.t ->
        portability:Portability.Const.t Atom.t ->
        forkable:Forkable.Const.t Atom.t ->
        yielding:Yielding.Const.t Atom.t ->
        statefulness:Statefulness.Const.t Atom.t ->
        t

      (** Create the mode crossing for a type whose values are always
          constructed at the given mode. *)
      val always_constructed_at : With_regionality.Comonadic.Const.t -> t

      (** Apply mode crossing on a left comonadic [With_locality] fragment. *)
      val apply_left_with_locality :
        t ->
        ('l * disallowed) With_locality.Comonadic.t ->
        ('l * disallowed) With_locality.Comonadic.t
    end

    (** The mode crossing capability on all axes, split into monadic and
        comonadic fragments. *)
    type t = (Monadic.t, Comonadic.t) monadic_comonadic

    module Axis : sig
      (** ['a t] specifies an axis whose mode crossing capability is represented
          as ['a] *)
      type 'a t =
        | Monadic : 'a With_regionality.Monadic.Axis.t -> 'a Monadic.Atom.t t
        | Comonadic :
            'a With_regionality.Comonadic.Axis.t
            -> 'a Comonadic.Atom.t t

      type packed = P : 'a t -> packed

      val of_modality : Modality.Axis.packed -> packed

      val to_modality : packed -> Modality.Axis.packed
    end

    (** For interfacing with the user only; potentially slow. *)
    module Per_axis :
      Solver_intf.Lattices with type 'a elt := 'a and type 'a obj := 'a Axis.t

    (** Convenience for creating a mode crossing capability on all axes, using a
        boolean for each axis where [true] means full crossing and [false] means
        no crossing. Alternatively, call [Monadic.create] and [Comonadic.create]
        and pack the results into a record of type [t]. *)
    val create :
      regionality:bool ->
      linearity:bool ->
      uniqueness:bool ->
      portability:bool ->
      contention:bool ->
      forkable:bool ->
      yielding:bool ->
      statefulness:bool ->
      visibility:bool ->
      staticity:bool ->
      t

    (** Project a mode crossing (of all axes) onto the specified axis. *)
    val proj : 'a Axis.t -> t -> 'a

    (** Set the specified axis to the specified crossing. *)
    val set : 'a Axis.t -> 'a -> t -> t

    include Lattice with type t := t

    (** [modality m t] gives the mode crossing of type [T] wrapped in modality
        [m] where [T] has mode crossing [t]. *)
    val modality : Modality.Const.t -> t -> t

    (** Takes a mode crossing [t], returns the modality needed to make [max]
        into [t]. More precisely, [to_modality] is the inverse of
        [modality _ max]. *)
    val to_modality : t -> Modality.Const.t

    (** Apply mode crossing on a left mode, making it stronger. *)
    val apply_left :
      t -> (allowed * 'r) With_regionality.t -> With_regionality.l

    (** Apply mode crossing on a right mode, making it more permissive. *)
    val apply_right :
      t -> ('l * allowed) With_regionality.t -> With_regionality.r

    (* We extend mode crossing on [With_regionality] to [With_locality] via
       [with_locality_as_regionality]. Concretely, two [With_locality] modes are
       indistinguishable if their images under [with_locality_as_regionality]
       are indistinguishable. Currently types cross locality either fully or
       fully not, and therefore [with_locality_as_regionality] seems
       sufficient. *)

    (** Similar to [apply_left] but for [With_locality] via
        [with_locality_as_regionality] *)
    val apply_left_with_locality : t -> With_locality.l -> With_locality.l

    (** Similar to [apply_right] but for [With_locality] via
        [with_locality_as_regionality] *)
    val apply_right_with_locality : t -> With_locality.r -> With_locality.r

    (** Apply mode crossong on the left comonadic fragment, and the right
        monadic fragment. *)
    val apply_left_right_with_locality :
      t ->
      (With_locality.Monadic.r, With_locality.Comonadic.l) monadic_comonadic ->
      (With_locality.Monadic.r, With_locality.Comonadic.l) monadic_comonadic

    (** Print the mode crossing by axis. Omit axes that do not cross. *)
    val print : Fmt.formatter -> t -> unit
  end

  module Typing_recovery_functions : sig
    type t =
      { log_and_raise : 'a. exn -> 'a;
        register_recoverable : (exn -> bool) -> unit
      }

    (** [Typing_recovery] should call this function to pass implementations of
        the functions in [t]. This circumvents a circular dependency issue. *)
    val set : t -> unit
  end
end
