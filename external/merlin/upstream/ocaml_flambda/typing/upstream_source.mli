(** Support for typechecking a file of upstream OCaml against libraries whose
    types carry modes; see {!Language_extension.is_upstream_source}. *)

(** The eta-expansion [fun x1 .. xn -> v x1 .. xn] of a value [v]. *)
type eta =
  { labels : Types.arg_label list;  (** The labels of [x1 .. xn]. *)
    erased_type : Types.type_expr
        (** The type of the expansion: the type of [v] with legacy modes on
            its first [n] arrows. *)
  }

(** What the caller does with an expansion. *)
type use =
  | Typed_expression
      (** The caller typechecks the expansion as an expression. A mode that
          inference has not decided yet counts as legacy: typechecking the
          expansion then constrains it, or fails. *)
  | Erased_type_only
      (** The caller gives the value [erased_type] without typechecking the
          expansion, so [eta] is all that checks the modes: there is no
          expansion if a mode on the first [n] arrows is not decided yet. *)

(** [eta env v ~use] is the eta-expansion that upstream code needs in order to
    use the value [v]. Take
    [Buffer.add_string : Buffer.t @ local -> string @ local -> unit]. The
    closure that it returns for one argument is allocated on the stack by its
    own code, so upstream code, which treats every closure as heap-allocated,
    cannot use it. The expansion [fun b s -> Buffer.add_string b s] is an
    ordinary function of type [Buffer.t -> string -> unit].

    The result is [None] if the arrows of the type of [v] have legacy modes,
    and also if no expansion can be used at legacy modes: a parameter that
    rejects legacy arguments (say [@ portable]), a result that is not legacy
    (say [@ local]), or a parameter or result that is not of layout value. It
    is [None] for a layout-polymorphic value too.

    The expansion stops at the first arrow that returns a function of its own
    rather than the rest of a curried function, such as
    [int -> (int -> int) @ portable]. Later arrows keep their modes. *)
val eta : Env.t -> Types.value_description -> use:use -> eta option
