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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* The Lean runtime, for Lean code compiled by OxCaml. See [lean_runtime.mli]
   for how the compiler calls these functions.

   The representations of Lean's types are described in [lean_nat.ml] ([Nat] and
   [Int]), [lean_string.ml] ([String]), [lean_sarray.ml] ([ByteArray] and
   [FloatArray]), [lean_array.ml] ([Array]) and [lean_thunk.ml] ([Thunk]).

   The functions that Lean code calls, here and in the modules included below,
   follow these rules:

   - The compiler only finds a function declared with [val]. It ignores an
   [external]. A C function is therefore wrapped in a function of OxCaml.

   - Every call from Lean code crosses a module boundary. A function whose body
   is a few operations, such as a test, a primitive and conversions between
   representations, is marked [@inline], so that a call compiles to those
   operations. A function that loops, allocates a string or calls C is not. A
   long path that an inlined function rarely takes is a separate function marked
   [@inline never].

   - A function that has a second name in Lean is bound to that name as a plain
   alias. *)

include Lean_nat
include Lean_io
include Lean_panic
include Lean_float
include Lean_fixed_int
include Lean_string
include Lean_arrays
include Lean_tasks
open Lean_prim

(* References *)

let[@inline] lean_st_mk_ref (a : Lean_value.t) = Lean_ref.make a

let[@inline] lean_st_ref_get (r : Lean_ref.t) = Lean_ref.get r

let[@inline] lean_st_ref_put (r : Lean_ref.t) (a : Lean_value.t) =
  Lean_ref.put r a

let[@inline] lean_st_ref_take (r : Lean_ref.t) = Lean_ref.take r

let[@inline] lean_st_ref_ptr_eq (a : Lean_ref.t) (b : Lean_ref.t) =
  of_bool (a == b)

let[@inline] lean_st_ref_swap (r : Lean_ref.t) (a : Lean_value.t) =
  Lean_ref.swap r a

(* Thunks *)

let lean_mk_thunk (f : unit -> 'a) = Lean_thunk.make f

let lean_thunk_pure (x : 'a) = Lean_thunk.pure x

let[@inline] lean_thunk_get_own (t : 'a Lean_thunk.t) = Lean_thunk.force t

(* Names *)

let lean_name_eq a b = of_bool (Lean_expr.name_eq a b)

(* Levels and expressions: see [lean_expr.ml]. *)

let lean_level_mk_data = Lean_expr.lean_level_mk_data

let lean_level_eq = Lean_expr.lean_level_eq

let lean_expr_data = Lean_expr.lean_expr_data

let lean_expr_mk_data = Lean_expr.lean_expr_mk_data

let lean_expr_mk_app_data = Lean_expr.lean_expr_mk_app_data

let lean_expr_has_loose_bvar = Lean_expr.lean_expr_has_loose_bvar

let lean_expr_lift_loose_bvars = Lean_expr.lean_expr_lift_loose_bvars

let lean_expr_lower_loose_bvars = Lean_expr.lean_expr_lower_loose_bvars

let lean_expr_instantiate1 = Lean_expr.lean_expr_instantiate1

(* An array of [Lean_arrays] is a [Lean_array.t], which is what [Lean_expr]
   takes. *)
external expr_array : Lean_expr.expr lean_array -> Lean_array.t = "%identity"

let[@inline] lean_expr_instantiate e subst =
  Lean_expr.lean_expr_instantiate e (expr_array subst)

let[@inline] lean_expr_instantiate_rev e subst =
  Lean_expr.lean_expr_instantiate_rev e (expr_array subst)

let[@inline] lean_expr_instantiate_range e first stop subst =
  Lean_expr.lean_expr_instantiate_range e first stop (expr_array subst)

let[@inline] lean_expr_instantiate_rev_range e first stop subst =
  Lean_expr.lean_expr_instantiate_rev_range e first stop (expr_array subst)

let[@inline] lean_expr_abstract e subst =
  Lean_expr.lean_expr_abstract e (expr_array subst)

let[@inline] lean_expr_abstract_range e n subst =
  Lean_expr.lean_expr_abstract_range e n (expr_array subst)

let lean_replace_expr = Lean_expr.lean_replace_expr

let lean_find_expr = Lean_expr.lean_find_expr

let lean_find_ext_expr = Lean_expr.lean_find_ext_expr

let lean_expr_instantiate_level_params =
  Lean_expr.lean_expr_instantiate_level_params

let lean_expr_eqv = Lean_expr.lean_expr_eqv

let lean_expr_equal = Lean_expr.lean_expr_equal

let lean_expr_eqv_budgeted = Lean_expr.lean_expr_eqv_budgeted

let lean_expr_equal_budgeted = Lean_expr.lean_expr_equal_budgeted

let lean_expr_quick_lt = Lean_expr.lean_expr_quick_lt

let lean_expr_lt = Lean_expr.lean_expr_lt

let lean_expr_dbg_to_string e =
  Lean_expr.dbg_to_string e ~panic:(fun msg -> lean_panic_fn () msg)

(* The primitives of Lean's [Std] library *)

(* Locks and condition variables: see [lean_sync.ml]. *)

let lean_io_basemutex_new () = Lean_sync.create ()

let lean_io_basemutex_lock lock = Lean_sync.lock lock Lean_sync.Exclusive

let lean_io_basemutex_try_lock lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Exclusive)

let lean_io_basemutex_unlock lock = Lean_sync.unlock lock

let lean_io_condvar_new () = Lean_sync.condition ()

let lean_io_condvar_wait condition lock = Lean_sync.wait condition lock

let lean_io_condvar_notify_one condition = Lean_sync.notify_one condition

let lean_io_condvar_notify_all condition = Lean_sync.notify_all condition

let lean_io_baserecmutex_new () = Lean_sync.create ()

let lean_io_baserecmutex_lock lock = Lean_sync.lock lock Lean_sync.Recursive

let lean_io_baserecmutex_try_lock lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Recursive)

let lean_io_baserecmutex_unlock lock = Lean_sync.unlock lock

let lean_io_basesharedmutex_new () = Lean_sync.create ()

let lean_io_basesharedmutex_write lock = Lean_sync.lock lock Lean_sync.Exclusive

let lean_io_basesharedmutex_try_write lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Exclusive)

let lean_io_basesharedmutex_unlock_write lock = Lean_sync.unlock lock

let lean_io_basesharedmutex_read lock = Lean_sync.lock lock Lean_sync.Shared

let lean_io_basesharedmutex_try_read lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Shared)

let lean_io_basesharedmutex_unlock_read lock = Lean_sync.unlock lock

(* The wall clock, which [Unix] only provides to the microsecond (see
   [lean_platform.c]). *)
external realtime_nanos : unit -> (int64[@unboxed])
  = "lean_realtime_nanos_bytecode" "lean_realtime_nanos"

(* A [Std.Time.Timestamp] is a pair of [Int]s: the seconds since the start of
   1970, and the nanoseconds since the start of that second. *)
let lean_get_current_time () : (lean_int * lean_int) io =
  let nanos = Int64.to_int (realtime_nanos ()) in
  Ok (int_of_int (nanos / 1_000_000_000), int_of_int (nanos mod 1_000_000_000))

(* Lean's runtime reads the time zones of Windows only when it is built for
   Windows. Otherwise, as here, these two functions return the errors below. *)

let lean_windows_get_next_transition (_ : string) (_ : int64_u) (_ : int#) :
    Lean_value.t option io =
  Error
    (Invalid_argument
       (None, "failed to get timezone, its windows only.", untag 22))

let lean_get_windows_local_timezone_id_at (_ : int64_u) : string io =
  Error
    (Invalid_argument (None, "timezone retrieval is Windows-only", untag 22))

(* The runtime and the platform *)

let lean_runtime_mark_persistent (a : 'a) = a

let lean_runtime_mark_multi_threaded (a : 'a) = a

let lean_runtime_forget (_ : 'a) = ()

let lean_runtime_hold (_ : 'a) = ()

let lean_runtime_release_free_memory () = Gc.compact ()

let lean_internal_is_stage0 () = of_bool false

let lean_internal_has_llvm_backend () = of_bool false

(* The processors that are online, as in Lean, including those that the process
   is not allowed to run on (see [lean_platform.c]). *)
external online_processors : unit -> int = "lean_online_processors" [@@noalloc]

let lean_internal_get_hardware_concurrency () = untag (online_processors ())

let lean_system_platform_windows () = of_bool Sys.win32

let lean_system_platform_emscripten () = of_bool false

let lean_system_platform_nbits () : nat = nat_of_int 64

(* As in Lean, these functions describe the platform that the runtime was built
   for, not the machine that it runs on. *)
let lean_system_platform_osx () = of_bool Lean_version.is_macos

let lean_system_platform_linux () = of_bool Lean_version.is_linux

(* The limits of the objects of Lean's own runtime. Only Lean's compiler reads
   them. It lays out constructors within these limits, and the code that the
   exporter writes has that layout, so the values are Lean's and not limits of
   OxCaml blocks. *)

let lean_closure_max_args () : nat = nat_of_int 16

let lean_get_max_ctor_num_objs () : nat = nat_of_int 255

let lean_get_max_ctor_scalars_size () : nat = nat_of_int 1023

let lean_get_max_ctor_tag () : nat = nat_of_int 243

let lean_get_usize_size () : nat = nat_of_int (Sys.word_size / 8)

(* A natural number is an immediate exactly when it fits in an OxCaml [int],
   which has one bit fewer than Lean's small natural numbers. *)
let lean_max_small_nat () : nat = nat_of_int max_int

(* The libraries that Lean's runtime links and this one does not. Lean returns
   0, or the empty string, when it is built without one of them. *)

let lean_libuv_version () : nat = nat_of_int 0

let lean_openssl_version () : nat = nat_of_int 0

let lean_openssl_linked_version () : nat = nat_of_int 0

let lean_cadical_signature () = ""

(* The options with which a C compiler compiles and links the C code that Lean
   generates. That code cannot be linked with this runtime, so there are no such
   options. *)

let lean_get_leanc_extra_flags () = ""

let lean_get_leanc_internal_flags () = ""

let lean_get_linker_flags (_ : int#) = ""

let lean_get_internal_linker_flags () = ""

(* How the runtime is built, and the defaults of Lean's command line. The
   runtime has no assertions to enable, and limits neither memory nor
   heartbeats. *)

let lean_internal_is_multi_thread () =
  of_bool (Lean_task_scheduler.max_domains > 1)

let lean_internal_is_debug () = of_bool false

let lean_internal_has_address_sanitizer () = of_bool false

let lean_internal_get_build_type () = "Release"

let lean_internal_get_default_max_memory () : nat = nat_of_int 0

let lean_internal_get_default_max_heartbeat () : nat = nat_of_int 0

let lean_internal_get_default_verbose () = of_bool true

(* [LEAN_BELIEVER_TRUST_LEVEL] in Lean's kernel. *)
let lean_internal_get_believer_trust_level () = untag 1024

let lean_runtime_deep_copy (a : 'a) : 'a io =
  match Lean_copy.copy (to_value a) with
  | Ok copy -> Ok (of_value copy)
  | Error message -> Error (User_error message)

(* Input and output functions that need arrays: see [Lean_file_system] and
   [Lean_process]. *)

let lean_io_read_dir path : (string * string) lean_array io =
  Result.map lean_array_mk (read_dir_entries path)

(* Lean's [IO.Process.SpawnArgs]. *)
type spawn_args =
  { stdio : stdio_config;
    cmd : string;
    args : string lean_array;
    cwd : string option;
    env : (string * string option) lean_array;
    inherit_env : int#;
    setsid : int#
  }

let lean_io_process_spawn (a : spawn_args) =
  spawn a.stdio ~cmd:a.cmd
    ~args:(lean_array_to_list a.args)
    ~cwd:a.cwd ~env:(lean_array_to_list a.env)
    ~inherit_env:(tag a.inherit_env <> 0)
    ~setsid:(tag a.setsid <> 0)

(* CR mshinwell: [ShareCommon.shareCommon] and [ShareCommon.State.shareCommon]
   return their argument. This is a correct result of both functions: only the
   sharing is lost. [Lean_share_common.share_common] and
   [Lean_share_common.share_common_in_state] are not called, because they visit
   a value as if Lean code had created all of it. An OxCaml client can apply an
   exported Lean function at an OxCaml type that has mutable values, such as a
   reference, [bytes] or an array. The visit cannot tell such a block from a
   Lean constructor or string. It would make one block of two equal ones, and a
   write to one would then change the other. The two functions can be called
   again once no such value can reach them. That is the case in a program that
   has no OxCaml client, which the driver knows at link time when every unit is
   compiled from Lean. It would also be the case if the type variables of
   generated interfaces had a kind that excludes mutable values. *)

let lean_sharecommon_quick (a : 'a) : 'a = a

let lean_state_sharecommon (_ : Lean_share_common.factory)
    (state : Lean_share_common.state) (a : 'a) : 'a * Lean_share_common.state =
  a, state

(* The two functions below read one block and change nothing. *)

let lean_sharecommon_eq a b = of_bool (Lean_share_common.equal a b)

let lean_sharecommon_hash a = int64_u_of_int (Lean_share_common.hash a)

let[@inline] lean_void_mk (_ : 'a) = ()

(* The replacement that the compiler uses, under [-lean-stub-missing-externs],
   for a function that is missing from this runtime. The function always raises.
   The branch that returns is never taken, but it prevents the optimiser from
   deducing that a call never returns and removing the code that follows it (see
   [fail_then] in [Lcnf_calls]).

   A module computes its constants when it is initialised, whether or not the
   program uses them. A failure at that point stops the program before [main],
   in a declaration that the program may not name, so the message states when
   the call was reached. [lean_io_initializing] holds until [Lean_program.start]
   or [Lean_program.start_in_host]. An OxCaml program that calls neither runs
   Lean code in that state long after the modules were initialised, so the
   message names [Lean_program.start]. *)
let[@inline never] oxcaml_missing_extern message : Lean_value.t =
  let message =
    if tag (lean_io_initializing ()) <> 0
    then
      message
      ^ "; the call was reached before Lean_program.start, which in a Lean \
         program is while its modules are initialised"
    else message
  in
  if Sys.opaque_identity true then failwith message else to_value 0

let oxcaml_missing_extern_closure message (_ : Lean_value.t) : Lean_value.t =
  oxcaml_missing_extern message

(* Object identity *)

let[@inline] lean_is_scalar (x : 'a) = of_bool (Obj.is_int (Obj.repr x))

(* Lean's tag, including that of an immediate, is a 32-bit [unsigned]. *)
let lean_obj_tag_nat (x : Lean_value.t) : nat =
  let x = Lean_value.to_obj x in
  if Obj.is_int x
  then nat_of_int ((Obj.obj x : int) land 0xffff_ffff)
  else nat_of_int (Obj.tag x)

(* Lean answers from the reference count of an object. There is no reference
   count here, so any object may be referred to from elsewhere. As in Lean, a
   scalar is exclusive. *)
let[@inline] lean_is_exclusive_obj (x : 'a) = lean_is_scalar x

(* Lean code stores addresses, for example as keys of hash tables, and expects
   the address of an object never to change: see [Lean_identity]. A scalar has
   the odd address [2n + 1], where [n] is its OxCaml immediate. Lean computes
   the address in the same way from the number that it boxes. That number is not
   [n] in two cases. For a negative [Int], Lean boxes the low 32 bits. For a
   constructor without fields of a type that also has constructors with fields,
   Lean boxes the index among all the constructors of the type, and [n] is the
   index among those without fields. The address of an object is eight times its
   number, as if it were aligned in memory.

   Two values therefore have the same address exactly when they are physically
   equal. The translator relies on this property. It compiles a comparison of
   two addresses that have no other use to physical equality, without a call to
   this function (see [Lcnf_to_flambda]). *)
let lean_ptr_addr (x : 'a) =
  let x = Sys.opaque_identity (Obj.repr x) in
  if Obj.is_int x
  then
    unbox_nativeint
      (Nativeint.add
         (Nativeint.shift_left (Nativeint.of_int (Obj.obj x : int)) 1)
         1n)
  else nativeint_u_of_int (8 * Lean_identity.id x)

(* Numerals in syntax: decimal digits, with underscores anywhere. *)

let lean_decode_decimal_lit s : nat option =
  let valid = String.for_all (fun c -> is_digit c || c = '_') s in
  let digits = String.concat "" (String.split_on_char '_' s) in
  if not valid
  then None
  else if String.equal digits ""
  then Some (nat_of_int 0)
  else nat_of_decimal digits

(* The version of Lean whose libraries this runtime corresponds to, and the
   target of that version for this machine: see [Lean_version]. *)

let lean_version_get_major () = nat_of_int Lean_version.major

let lean_version_get_minor () = nat_of_int Lean_version.minor

let lean_version_get_patch () = nat_of_int Lean_version.patch

let lean_version_get_is_release () = of_bool Lean_version.is_release

let lean_version_get_special_desc () = Lean_version.special_desc

(* No reference manual is configured. *)
let lean_manual_get_root () = ""

let lean_get_githash () = Lean_version.githash

let lean_system_platform_target () = Lean_version.target
