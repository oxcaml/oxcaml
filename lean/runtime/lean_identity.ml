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

    Lean code takes the address of an object and expects it never to change, for
    instance when it uses addresses as keys of hash tables. Here the collector
    moves objects. A minor collection moves the surviving blocks out of the
    minor heap. A compaction of the major heap moves the blocks in it, and the
    runtime may decide to compact at the end of a major collection as well as on
    request. The first time the identity of an object is requested, the object
    is therefore given a number that is not an address. A table records this
    number for as long as the object is alive.

    The entries of the table are numbered, and an index finds an entry from the
    address of its object. An address remains valid only for a limited time: an
    address in the major heap until the next compaction, and an address in the
    minor heap until the next minor collection. A compaction begins by emptying
    the minor heaps. A block that is still in the minor heap therefore shows
    that nothing has moved since the block was allocated. The index is brought
    up to date ([settle]) once such a block is found to have left the minor
    heap.

    A collection can happen at any allocation and, when another domain requests
    one, at any point in a loop. The results of the index are therefore trusted
    only as follows. An entry found through the index is compared with the
    object itself, and an object is taken to have no entry only if nothing has
    moved since the index was last correct. Bringing the index up to date
    allocates nothing, so that it cannot itself trigger the next compaction,
    however often the collector compacts. If other domains cause compactions
    faster than the index can keep up, the entries are instead searched one by
    one, which requires no address.

    Costs: an entry takes four words. The first request for an object appends an
    entry, under a lock. Each domain also records the identities that it has
    obtained recently (see [cache]), and obtains them again without the lock.
    Any other request looks up the address in the index, under the lock. After a
    minor collection, the next such request indexes the entries added since the
    index was last brought up to date. After a compaction, it indexes every
    entry again. Entries of dead objects are removed as the table grows. *)

external pointer_as_int : Obj.t -> int = "%identity"

(** A number derived from the address of [x]. The result of [pointer_as_int] is
    still the pointer, which is not a valid [int]. Setting its lowest bit makes
    it one. *)
let[@inline] address_bits x = Sys.opaque_identity (pointer_as_int x) lor 1

external is_old : Obj.t -> bool = "caml_obj_is_shared" [@@noalloc]

let fresh_canary () = Obj.repr (Sys.opaque_identity (ref 0))

let compactions () = (Gc.quick_stat ()).compactions

(* Reading a weak array through [Weak.get] allocates, so the keys are read
   directly from the fields where the runtime stores them (see
   [CAML_EPHE_FIRST_KEY] in runtime/caml/weak.h). A key read in this way is used
   only for its address or for a comparison, and is never retained. *)
let first_key = 2

let[@inline] weak_key (keys : Obj.t Weak.t) i =
  Obj.field (Obj.repr keys) (first_key + i)

(** The blocks for which a table has entries, by entry number. [alive] and
    [address] are used to bring the index up to date, and must not allocate. *)
module type Keys = sig
  type t

  val create : int -> t

  val set : t -> int -> Obj.t -> unit

  (** Whether the block of an entry is alive. An entry stays alive for at least
      as long as something else can reach its block, possibly indefinitely. *)
  val alive : t -> int -> bool

  (** [address_bits] of the block of an entry. [alive] must have just found the
      entry alive, with nothing allocated since. *)
  val address : t -> int -> int

  (** Whether an entry is that of the given block. *)
  val is : t -> int -> Obj.t -> bool

  (** [transfer src e dst d] copies entry [e] of [src] to entry [d] of [dst],
      which must be empty. *)
  val transfer : t -> int -> t -> int -> unit

  (** [copy src dst n] copies the first [n] entries of [src] to the same entries
      of [dst], which must be empty. *)
  val copy : t -> t -> int -> unit

  (** Whether entries can die. *)
  val die : bool
end

(** Keys that the table does not keep alive. *)
module Weak_keys : Keys = struct
  (* The keys are in weak arrays of [chunk] keys each. While the collector
     sweeps ephemerons, [Weak.blit] examines every key of both of its arrays,
     whatever the number of keys that it copies (see [caml_ephe_clean] in
     runtime/weak.c). [transfer] copies one key. With all the keys in one array,
     [Table.sweep] would take time proportional to the square of the number of
     entries. *)
  type t = Obj.t Weak.t array

  let chunk_bits = 5

  let chunk = 1 lsl chunk_bits

  let chunks n = (n + chunk - 1) lsr chunk_bits

  let[@inline] array (t : t) e = t.(e lsr chunk_bits)

  let[@inline] offset e = e land (chunk - 1)

  (* A key that [Weak.check] accepts is a live block.

     A minor collection may leave a key locked, as [caml_ephe_locked], while the
     collecting domain restores it, even after the other domains have resumed.
     [Weak.check] waits until the key has been restored, and nothing can lock it
     again before the next allocation. A locked key is a block of size zero.
     This is why a key that is not [x] but is a block of size zero is examined
     again. *)
  let[@inline] key t e = weak_key (array t e) (offset e)

  let create n : t = Array.init (chunks n) (fun _ -> Weak.create chunk)

  let set t e x = Weak.set (array t e) (offset e) (Some x)

  let alive t e = Weak.check (array t e) (offset e)

  let[@inline] address t e = address_bits (key t e)

  let[@inline] is t e x =
    let k = key t e in
    if k == x
    then alive t e
    else Obj.is_block k && Obj.size k = 0 && alive t e && key t e == x

  let transfer src e dst d =
    Weak.blit (array src e) (offset e) (array dst d) (offset d) 1

  let copy (src : t) (dst : t) n =
    for i = 0 to chunks n - 1 do
      Weak.blit src.(i) 0 dst.(i) 0 chunk
    done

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
  type 'a t =
    { mutable keys : Keys.t;
      mutable values : 'a array;
      no_value : 'a;
          (** The contents of the entries of [values] that are not in use. *)
      mutable count : int;
      mutable indexed : int;
          (** The entries below [indexed] are in [index], under the addresses
              that their blocks had when [compactions_seen] was last read, or
              later. The other entries are those added since [canary] was
              allocated, and their blocks may be in a minor heap. *)
      mutable index : int array;
          (** An open-addressing hash table, at most half full. Each slot
              contains an entry number plus one, or zero if the slot is empty.
              An entry whose block has died may share its address with a later
              block. *)
      mutable shift : int;
      recent : (int, int) Hashtbl.t;
          (** The entries that are not in [index], by the address that their
              blocks had when [canary] was last seen in the minor heap. *)
      mutable canary : Obj.t;
          (** A block that was in the minor heap when the addresses in [index]
              and [recent] were last known to be correct. It stays there until
              something moves. *)
      mutable compactions_seen : int;
      mutable sweep_at : int
    }

  let initial_bits = 6

  let create no_value =
    let capacity = 1 lsl initial_bits in
    { keys = Keys.create capacity;
      values = Array.make capacity no_value;
      no_value;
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

  (** Whether a block may have moved since the addresses were last correct. *)
  let[@inline] moved t = is_old t.canary

  let[@inline] slot t address =
    ((address lsr 3) * 0x9E3779B97F4A7C1) lsr t.shift

  let[@inline] next_slot t i = (i + 1) land (Array.length t.index - 1)

  (** Files an entry in [index] under the current address of its block. *)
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
      let values = Array.make (2 * capacity) t.no_value in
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

  (** Removes the entries of dead blocks, leaving the index empty. Must only be
      called when [recent] is empty. *)
  let sweep t =
    (* The surviving keys are moved to a new weak array rather than to other
       entries of this one. During a major collection, another domain may be
       clearing a dead key of this array, and would clear a live key stored in
       its place. Keys are only ever written to empty entries, here as well as
       in [add] and [reserve]. *)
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
    Array.fill t.values !kept (t.count - !kept) t.no_value;
    t.count <- !kept;
    clear_index t

  (** Brings the index up to date after a collection. The blocks of the entries
      that are not in the index have left the minor heaps, and the blocks of the
      other entries have moved if there was a compaction. Nothing is allocated
      once the number of compactions is known, so only a collection requested by
      another domain can make [moved] true again. *)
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

  (** The entry of [x], or a negative number. The result is correct even if
      blocks move during the search. *)
  let scan t x =
    let found = ref (-1) in
    let e = ref 0 in
    while !found < 0 && !e < t.count do
      if Keys.is t.keys !e x then found := !e else incr e
    done;
    !found

  let absent = -1

  let absent_unsettled = -2

  (** The entry of [x] if it has one. Otherwise, [absent] if nothing has moved
      since the index was last correct, and [absent_unsettled] if something has.
      The index is abandoned after [patience] attempts that were disturbed by a
      collection. *)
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

  (** Adds an entry for [x], which must not have one. Must be called after
      [reserve], with [where] the result of [locate t x]. Even if blocks move in
      the meantime, the entry is indexed by the next [settle], by which time its
      block must have left the minor heap. *)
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

module Weak_table = Table (Weak_keys)

(* Protects [table], [next_id] and [patience]. *)
let lock = Mutex.create ()

let table = Weak_table.create 0

let next_id = ref 1

(** The number of times that a request brings the index up to date before it
    searches the entries one by one instead. *)
let patience = ref 3

let locked_id x =
  Weak_table.reserve table;
  let e = Weak_table.locate table x !patience in
  if e >= 0
  then Weak_table.value table e
  else
    let id = !next_id in
    next_id := id + 1;
    Weak_table.add table x id e;
    id

module For_testing = struct
  let without_index f =
    let exchange value =
      Mutex.protect lock (fun () ->
          let previous = !patience in
          patience := value;
          previous)
    in
    let saved = exchange 0 in
    Fun.protect f ~finally:(fun () -> ignore (exchange saved : int))
end

(** The identities that a domain has obtained recently. Each domain has a table
    of its own, which it consults before the shared table and without the lock.

    The table is an open-addressing hash table from the address of an object to
    its identity. A slot whose identity is zero has not been used since the
    table was created, and a slot in use is never written again. The table is
    replaced by an empty one when half of its slots are in use.

    The keys are weak. The collector updates a key when its object moves and
    clears the key when its object dies. A key that is physically equal to an
    object is therefore that object, whatever has moved since the key was
    stored. An object that has moved is not found under its new address. Its
    identity is then read from the shared table, and the object is entered
    again. *)
type cache =
  { mutable keys : Obj.t Weak.t;
    mutable ids : int array;
    mutable used : int
  }

let cache_bits = 12

let new_cache () =
  { keys = Weak.create (1 lsl cache_bits);
    ids = Array.make (1 lsl cache_bits) 0;
    used = 0
  }

let cache_key = (Domain.DLS.new_key [@alert "-unsafe_multidomain"]) new_cache

let[@inline] cache_slot x =
  ((address_bits x lsr 3) * 0x9E3779B97F4A7C1) lsr (Sys.int_size - cache_bits)

let[@inline] next_cache_slot i = (i + 1) land ((1 lsl cache_bits) - 1)

(** The identity of [x] if a search from slot [i] finds it, and zero otherwise.
*)
let rec cached keys ids x i =
  let id = Array.unsafe_get ids i in
  if id = 0 || weak_key keys i == x
  then id
  else cached keys ids x (next_cache_slot i)

(** Enters [x], which has the identity [id]. The key is stored before the
    identity, so that a slot never contains the identity of another key. If [x]
    moves after its slot has been computed, the entry is never found, which is
    harmless. *)
let remember cache x id =
  if 2 * cache.used >= Array.length cache.ids
  then (
    let empty = new_cache () in
    cache.keys <- empty.keys;
    cache.ids <- empty.ids;
    cache.used <- 0);
  let key = Some x in
  let keys = cache.keys and ids = cache.ids in
  let rec enter i =
    if ids.(i) = 0
    then (
      Weak.set keys i key;
      ids.(i) <- id;
      cache.used <- cache.used + 1)
    else if weak_key keys i != x
    then enter (next_cache_slot i)
  in
  enter (cache_slot x)

(** A number that identifies the block [x] for as long as the block is alive.
    The number is the same in every domain. *)
let id (x : Obj.t) : int =
  let cache = (Domain.DLS.get [@alert "-unsafe_multidomain"]) cache_key in
  let id = cached cache.keys cache.ids x (cache_slot x) in
  if id <> 0
  then id
  else
    let id = Mutex.protect lock (fun () -> locked_id x) in
    remember cache x id;
    id

(** A table from blocks to values, for a single traversal by a single domain.
    The table keeps its keys alive, and finds them by address in the same way as
    the table above. A value is stored as the option that [find] returns, so
    that [find] allocates nothing. *)
module Map = struct
  module Strong_table = Table (Strong_keys)

  type 'a t =
    { table : 'a option Strong_table.t;
      patience : int  (** The value of [patience] when the table was created. *)
    }

  let create () =
    { table = Strong_table.create None;
      patience = Mutex.protect lock (fun () -> !patience)
    }

  let find t key =
    let e = Strong_table.locate t.table key t.patience in
    if e >= 0 then Strong_table.value t.table e else None

  (** Adds a key that is not in the table. *)
  let add t key value =
    let value = Some value in
    Strong_table.reserve t.table;
    let e = Strong_table.locate t.table key t.patience in
    if e < 0 then Strong_table.add t.table key value e
end
