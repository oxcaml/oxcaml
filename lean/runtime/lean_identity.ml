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

(** Numbers that identify objects.

    Lean code takes the address of an object and expects it never to change: it
    uses addresses as keys of hash tables, for instance. Here the collector
    moves objects: a minor collection moves what survives it out of the minor
    heap, and a compaction of the major heap, which the runtime decides on by
    itself at the end of a major collection as well as when asked to, moves what
    is there. So the first time an object is asked for its identity it is given
    a number that is not an address, which a table remembers for as long as the
    object lives.

    The table numbers its entries, and has an index that finds an entry by the
    address of its object. Addresses are good for a while: those of the major
    heap until the next compaction, those of the minor heap until the next minor
    collection. A compaction begins by emptying the minor heaps, so a block that
    is still in the minor heap shows that nothing has moved since it was
    allocated; the index is brought up to date ([settle]) once it is found to
    have left.

    A collection can happen wherever something is allocated and, when another
    domain asks for it, in any loop. So what the index says counts only as
    follows: an entry that it gives is compared with the object itself, and an
    object is only taken to have no entry if nothing has moved since the index
    was last right. Bringing the index up to date allocates nothing, so that it
    does not bring the next compaction about however often the collector
    compacts; and if other domains make the collector compact faster than the
    index can follow, the entries are looked through one by one instead, which
    needs no address.

    The cost: an entry takes four words. The first request for an object appends
    an entry, and later ones look the address up in the index, under a lock;
    after a minor collection the next request indexes the entries added since
    the last one, and after a compaction it indexes every entry again. Entries
    of dead objects are removed as the table grows. *)

external pointer_as_int : Obj.t -> int = "%identity"

(** A number made from the address of [x]. The result of [pointer_as_int] is
    still the pointer, which is not a valid [int]; setting its lowest bit makes
    it one. *)
let[@inline] address_bits x = Sys.opaque_identity (pointer_as_int x) lor 1

external is_old : Obj.t -> bool = "caml_obj_is_shared" [@@noalloc]

let fresh_canary () = Obj.repr (Sys.opaque_identity (ref 0))

let compactions () = (Gc.quick_stat ()).compactions

(** The blocks that a table has entries for, by number of entry. [alive] and
    [address], which bring the index up to date, must not allocate. *)
module type Keys = sig
  type t

  val create : int -> t

  val set : t -> int -> Obj.t -> unit

  (** Whether the block of an entry is alive; an entry stays alive for as long
      as something else can reach its block, if not for ever. *)
  val alive : t -> int -> bool

  (** [address_bits] of the block of an entry that [alive] has just found alive,
      with nothing allocated since. *)
  val address : t -> int -> int

  (** Whether an entry is that of a block. *)
  val is : t -> int -> Obj.t -> bool

  (** [transfer src e dst d] copies entry [e] of [src] to entry [d] of [dst],
      which is empty. *)
  val transfer : t -> int -> t -> int -> unit

  (** [copy src dst n] copies the first [n] entries to entries of [dst] that are
      empty. *)
  val copy : t -> t -> int -> unit

  (** Whether entries can die. *)
  val die : bool
end

(** Keys that the table does not keep alive. *)
module Weak_keys : Keys = struct
  type t = Obj.t Weak.t

  (* Reading a weak array through [Weak.get] allocates, so the keys are read
     where the runtime keeps them (see [CAML_EPHE_FIRST_KEY] in
     runtime/caml/weak.h), for an address or a comparison only: a key is never
     held on to. A key that [Weak.check] accepts is a live block.

     A minor collection may leave a key locked, as [caml_ephe_locked], while the
     domain that collects puts it back, even after the others have resumed.
     [Weak.check] waits until it is put back, and nothing can lock it again
     before the next allocation. A locked key is a block of size zero, which is
     why one that is not [x] but is such a block is looked at again. *)
  let first_key = 2

  let[@inline] key (t : t) e = Obj.field (Obj.repr t) (first_key + e)

  let create n : t = Weak.create n

  let set t e x = Weak.set t e (Some x)

  let alive t e = Weak.check t e

  let[@inline] address t e = address_bits (key t e)

  let[@inline] is t e x =
    let k = key t e in
    if k == x
    then Weak.check t e
    else Obj.is_block k && Obj.size k = 0 && Weak.check t e && key t e == x

  let transfer src e dst d = Weak.blit src e dst d 1

  let copy src dst n = Weak.blit src 0 dst 0 n

  let die = true

  let () =
    let block = fresh_canary () in
    let t = create 2 in
    set t 1 block;
    let found = is t 1 block and empty = not (alive t 0) in
    if not (found && empty)
    then
      failwith
        (Printf.sprintf
           "Lean_identity: incompatible Weak.t layout in OCaml %s: expected \
            key 1 (field %d of the block) to be the key just set and key 0 to \
            be empty; key 1 is %s and key 0 is %s"
           Sys.ocaml_version (first_key + 1)
           (if found then "that key" else "not that key")
           (if empty then "empty" else "not empty"))
end

(** Keys that the table keeps alive. *)
module Strong_keys : Keys = struct
  type t = Obj.t array

  let create n : t = Array.make n (Obj.repr 0)

  let set (t : t) e x = t.(e) <- x

  let alive _ _ = true

  let[@inline] address (t : t) e = address_bits t.(e)

  let[@inline] is (t : t) e x = t.(e) == x

  let transfer (src : t) e (dst : t) d = dst.(d) <- src.(e)

  let copy (src : t) (dst : t) n = Array.blit src 0 dst 0 n

  let die = false
end

(** Tables from blocks to values, for one domain at a time. *)
module Table (Keys : Keys) = struct
  type t =
    { mutable keys : Keys.t;
      mutable values : Obj.t array;
      mutable count : int;
          (** The entries below [indexed] are in [index], under the addresses
              that their blocks had when [compactions_seen] was last read, or
              later. The others are the entries added since [canary] was
              allocated, whose blocks may be in a minor heap. *)
      mutable indexed : int;
          (** Open addressing, at most half full: an entry number plus one, or
              zero. An entry whose block has died may share its address with a
              later block. *)
      mutable index : int array;
      mutable shift : int;
          (** The entries that are not in [index], by the address their blocks
              had when [canary] was last seen in the minor heap. *)
      recent : (int, int) Hashtbl.t;
          (** A block that was in the minor heap when the addresses in [index]
              and [recent] were last known to be right, and stays there until
              something moves. *)
      mutable canary : Obj.t;
      mutable compactions_seen : int;
      mutable sweep_at : int
    }

  let no_value = Obj.repr 0

  let initial_bits = 6

  let create () =
    let capacity = 1 lsl initial_bits in
    { keys = Keys.create capacity;
      values = Array.make capacity no_value;
      count = 0;
      indexed = 0;
      index = Array.make (2 * capacity) 0;
      shift = Sys.int_size - initial_bits - 1;
      recent = Hashtbl.create 16;
      canary = fresh_canary ();
      compactions_seen = compactions ();
      sweep_at = 1024
    }

  let[@inline] value t e = t.values.(e)

  (** Whether a block may have moved since the addresses were last right. *)
  let[@inline] moved t = is_old t.canary

  let[@inline] slot t address =
    ((address lsr 3) * 0x9E3779B97F4A7C1) lsr t.shift

  let[@inline] next_slot t i = (i + 1) land (Array.length t.index - 1)

  (** Enters an entry in [index] under the address its block has now. *)
  let file t e =
    if Keys.alive t.keys e
    then (
      let i = ref (slot t (Keys.address t.keys e)) in
      while t.index.(!i) <> 0 do
        i := next_slot t !i
      done;
      t.index.(!i) <- e + 1)

  let clear_index t =
    Array.fill t.index 0 (Array.length t.index) 0;
    t.indexed <- 0

  (** Makes room for one more entry. *)
  let reserve t =
    let capacity = Array.length t.values in
    if t.count = capacity
    then (
      let keys = Keys.create (2 * capacity) in
      let values = Array.make (2 * capacity) no_value in
      let index = Array.make (4 * capacity) 0 in
      Keys.copy t.keys keys t.count;
      Array.blit t.values 0 values 0 t.count;
      t.keys <- keys;
      t.values <- values;
      t.index <- index;
      t.shift <- t.shift - 1;
      for e = 0 to t.indexed - 1 do
        file t e
      done)

  (** Removes the entries of dead blocks, which leaves nothing in the index.
      Only when no entry is in [recent]. *)
  let sweep t =
    (* The keys that are kept go to a new weak array, not to other entries of
       this one: in a major collection another domain may be clearing a dead key
       of this array, and would clear a live key put in its place. Keys are only
       ever written to empty entries, here as in [add] and [reserve]. *)
    let keys = Keys.create (Array.length t.values) in
    let kept = ref 0 in
    for e = 0 to t.count - 1 do
      if Keys.alive t.keys e
      then (
        Keys.transfer t.keys e keys !kept;
        t.values.(!kept) <- t.values.(e);
        incr kept)
    done;
    t.keys <- keys;
    Array.fill t.values !kept (t.count - !kept) no_value;
    t.count <- !kept;
    clear_index t

  (** After a collection: the blocks of the entries that are not in the index
      have left the minor heaps, and those of the others have moved if there was
      a compaction. Nothing is allocated once the number of compactions is
      known, so only a collection that another domain asks for can leave [moved]
      true again. *)
  let settle t =
    Hashtbl.reset t.recent;
    if Keys.die && t.count > t.sweep_at
    then (
      sweep t;
      t.sweep_at <- (2 * t.count) + 1024);
    t.canary <- fresh_canary ();
    let compactions = compactions () in
    if compactions <> t.compactions_seen
    then (
      clear_index t;
      t.compactions_seen <- compactions);
    while t.indexed < t.count do
      file t t.indexed;
      t.indexed <- t.indexed + 1
    done

  (** The entry of [x] according to the index, or a negative number. *)
  let probe t x =
    let address = address_bits x in
    let i = ref (slot t address) in
    let found = ref (-1) in
    while !found < 0 && t.index.(!i) <> 0 do
      let e = t.index.(!i) - 1 in
      if Keys.is t.keys e x then found := e else i := next_slot t !i
    done;
    if !found >= 0 || t.indexed = t.count
    then !found
    else
      match Hashtbl.find t.recent address with
      | e -> if Keys.is t.keys e x then e else -1
      | exception Not_found -> -1

  (** The entry of [x], or a negative number, whatever moves meanwhile. *)
  let scan t x =
    let found = ref (-1) in
    let e = ref 0 in
    while !found < 0 && !e < t.count do
      if Keys.is t.keys !e x then found := !e else incr e
    done;
    !found

  let absent = -1

  let absent_unsettled = -2

  (** The entry of [x], or else [absent] if nothing has moved since the index
      was last right, and [absent_unsettled] otherwise. The index is given up on
      after [patience] attempts that a collection disturbed. *)
  let rec locate t x patience =
    if moved t
    then
      if patience <= 0
      then
        let e = scan t x in
        if e >= 0 then e else absent_unsettled
      else (
        settle t;
        locate t x (patience - 1))
    else
      let e = probe t x in
      if e >= 0 || not (moved t) then e else locate t x (patience - 1)

  (** Adds an entry for [x], which has none, after [reserve] and [locate t x] =
      [where]. Whatever moves meanwhile, the entry is indexed in the next
      [settle], when its block must have left the minor heap. *)
  let add t x value where =
    let e = t.count in
    Keys.set t.keys e x;
    t.values.(e) <- value;
    t.count <- e + 1;
    if where = absent
    then Hashtbl.replace t.recent (address_bits x) e
    else if not (is_old x)
    then Gc.minor ()
end

(** How many times a request brings the index up to date before it looks through
    the entries instead. *)
let patience = ref 3

module For_testing = struct
  let without_index f =
    let saved = !patience in
    patience := 0;
    Fun.protect f ~finally:(fun () -> patience := saved)
end

module Weak_table = Table (Weak_keys)

let table = Weak_table.create ()

let lock = Mutex.create ()

let next_id = ref 1

let locked_id x =
  Weak_table.reserve table;
  let e = Weak_table.locate table x !patience in
  if e >= 0
  then (Obj.obj (Weak_table.value table e) : int)
  else
    let id = !next_id in
    next_id := id + 1;
    Weak_table.add table x (Obj.repr id) e;
    id

(** A number that identifies the block [x] for as long as it lives, the same in
    every domain. *)
let id (x : Obj.t) : int = Mutex.protect lock (fun () -> locked_id x)

(** A table from blocks to values, for one traversal by one domain. It holds on
    to its keys, and finds them by address in the same way as above. *)
module Map = struct
  module Strong_table = Table (Strong_keys)

  type 'a t = Strong_table.t

  let create () : 'a t = Strong_table.create ()

  let find (t : 'a t) key : 'a option =
    let e = Strong_table.locate t key !patience in
    if e >= 0 then Some (Obj.obj (Strong_table.value t e)) else None

  (** Adds a key that is not in the table. *)
  let add (t : 'a t) key (value : 'a) =
    Strong_table.reserve t;
    let e = Strong_table.locate t key !patience in
    if e < 0 then Strong_table.add t key (Obj.repr value) e
end
