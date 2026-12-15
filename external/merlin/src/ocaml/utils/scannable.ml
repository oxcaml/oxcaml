(******************************************************************************
 *                                  OxCaml                                    *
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

module Class = struct
  type t = int

  let tagged_int = 1

  let null = 2

  let ooh_block = 4

  let heap_block = 8

  let create ~may_be_tagged_int ~may_be_null ~may_be_ooh_block
      ~may_be_heap_block =
    (if may_be_tagged_int then tagged_int else 0)
    lor (if may_be_null then null else 0)
    lor (if may_be_ooh_block then ooh_block else 0)
    lor if may_be_heap_block then heap_block else 0

  let all = List.init 16 Fun.id

  let bottom = 0

  let lub t1 t2 = t1 lor t2

  let glb t1 t2 = t1 land t2

  let le t1 t2 = t1 land lnot t2 = 0

  let may_be_tagged_int t = t land tagged_int <> 0

  let may_be_null t = t land null <> 0

  let may_be_ooh_block t = t land ooh_block <> 0

  let may_be_heap_block t = t land heap_block <> 0

  let is_tagged_int t = le t tagged_int

  let is_gc_ignorable t = not (may_be_heap_block t)

  let equal = Int.equal

  let compare = Int.compare

  let hash t = t

  let print ppf t =
    let names =
      List.filter_map
        (fun (bit, name) -> if t land bit <> 0 then Some name else None)
        [ tagged_int, "tagged_int";
          null, "null";
          ooh_block, "ooh_block";
          heap_block, "heap_block" ]
    in
    match names with
    | [] -> Format.pp_print_string ppf "bottom"
    | _ :: _ -> Format.pp_print_string ppf (String.concat "|" names)
end

module Block_location = struct
  type t =
    | Ooh
    | Heap
    | Ooh_or_heap

  let create ~may_be_ooh_block ~may_be_heap_block =
    match may_be_ooh_block, may_be_heap_block with
    | false, false -> None
    | true, false -> Some Ooh
    | false, true -> Some Heap
    | true, true -> Some Ooh_or_heap

  let may_be_ooh_block t =
    match t with Ooh | Ooh_or_heap -> true | Heap -> false

  let may_be_heap_block t =
    match t with Heap | Ooh_or_heap -> true | Ooh -> false

  let lub t1 t2 =
    match t1, t2 with
    | Ooh, Ooh -> Ooh
    | Heap, Heap -> Heap
    | (Ooh | Heap | Ooh_or_heap), (Ooh | Heap | Ooh_or_heap) -> Ooh_or_heap

  let glb t1 t2 =
    create
      ~may_be_ooh_block:(may_be_ooh_block t1 && may_be_ooh_block t2)
      ~may_be_heap_block:(may_be_heap_block t1 && may_be_heap_block t2)

  let le t1 t2 =
    match t1, t2 with
    | Ooh, (Ooh | Ooh_or_heap) | Heap, (Heap | Ooh_or_heap) -> true
    | Ooh_or_heap, Ooh_or_heap -> true
    | Ooh, Heap | Heap, Ooh | Ooh_or_heap, (Ooh | Heap) -> false

  let equal t1 t2 = le t1 t2 && le t2 t1
end

type 'ints tagged_ints =
  | No_tagged_ints
  | Tagged_ints of 'ints
  | Any_tagged_int

type 'shape blocks =
  | No_blocks
  | Blocks of
      { location : Block_location.t;
        shape : 'shape
      }

type ('ints, 'shape) t =
  { null : bool;
    tagged_ints : 'ints tagged_ints;
    blocks : 'shape blocks
  }

let to_class { null; tagged_ints; blocks } =
  let may_be_tagged_int =
    match tagged_ints with
    | No_tagged_ints -> false
    | Tagged_ints _ | Any_tagged_int -> true
  in
  let may_be_ooh_block, may_be_heap_block =
    match blocks with
    | No_blocks -> false, false
    | Blocks { location; shape = _ } ->
      ( Block_location.may_be_ooh_block location,
        Block_location.may_be_heap_block location )
  in
  Class.create ~may_be_tagged_int ~may_be_null:null ~may_be_ooh_block
    ~may_be_heap_block

let blocks_at ~may_be_ooh_block ~may_be_heap_block shape =
  match Block_location.create ~may_be_ooh_block ~may_be_heap_block with
  | None -> No_blocks
  | Some location -> Blocks { location; shape }

let of_class ~any_block cls =
  { null = Class.may_be_null cls;
    tagged_ints =
      (if Class.may_be_tagged_int cls then Any_tagged_int else No_tagged_ints);
    blocks =
      blocks_at
        ~may_be_ooh_block:(Class.may_be_ooh_block cls)
        ~may_be_heap_block:(Class.may_be_heap_block cls)
        any_block
  }

let restrict { null; tagged_ints; blocks } cls =
  { null = null && Class.may_be_null cls;
    tagged_ints =
      (if Class.may_be_tagged_int cls then tagged_ints else No_tagged_ints);
    blocks =
      (match blocks with
      | No_blocks -> No_blocks
      | Blocks { location; shape } ->
        blocks_at
          ~may_be_ooh_block:
            (Block_location.may_be_ooh_block location
            && Class.may_be_ooh_block cls)
          ~may_be_heap_block:
            (Block_location.may_be_heap_block location
            && Class.may_be_heap_block cls)
          shape)
  }

let lub ~lub_ints ~lub_shape t1 t2 =
  { null = t1.null || t2.null;
    tagged_ints =
      (match t1.tagged_ints, t2.tagged_ints with
      | No_tagged_ints, ints | ints, No_tagged_ints -> ints
      | Tagged_ints ints1, Tagged_ints ints2 ->
        Tagged_ints (lub_ints ints1 ints2)
      | Any_tagged_int, (Tagged_ints _ | Any_tagged_int)
      | Tagged_ints _, Any_tagged_int ->
        Any_tagged_int);
    blocks =
      (match t1.blocks, t2.blocks with
      | No_blocks, blocks | blocks, No_blocks -> blocks
      | ( Blocks { location = location1; shape = shape1 },
          Blocks { location = location2; shape = shape2 } ) ->
        Blocks
          { location = Block_location.lub location1 location2;
            shape = lub_shape shape1 shape2
          })
  }

let glb ~glb_ints ~glb_shape t1 t2 =
  { null = t1.null && t2.null;
    tagged_ints =
      (match t1.tagged_ints, t2.tagged_ints with
      | No_tagged_ints, (No_tagged_ints | Tagged_ints _ | Any_tagged_int)
      | (Tagged_ints _ | Any_tagged_int), No_tagged_ints ->
        No_tagged_ints
      | Any_tagged_int, ((Tagged_ints _ | Any_tagged_int) as ints)
      | (Tagged_ints _ as ints), Any_tagged_int ->
        ints
      | Tagged_ints ints1, Tagged_ints ints2 -> (
        match glb_ints ints1 ints2 with
        | None -> No_tagged_ints
        | Some ints -> Tagged_ints ints));
    blocks =
      (match t1.blocks, t2.blocks with
      | No_blocks, (No_blocks | Blocks _) | Blocks _, No_blocks -> No_blocks
      | ( Blocks { location = location1; shape = shape1 },
          Blocks { location = location2; shape = shape2 } ) -> (
        match Block_location.glb location1 location2 with
        | None -> No_blocks
        | Some location -> (
          match glb_shape shape1 shape2 with
          | None -> No_blocks
          | Some shape -> Blocks { location; shape })))
  }

let le ~le_ints ~le_shape t1 t2 =
  ((not t1.null) || t2.null)
  && (match t1.tagged_ints, t2.tagged_ints with
    | No_tagged_ints, (No_tagged_ints | Tagged_ints _ | Any_tagged_int)
    | (Tagged_ints _ | Any_tagged_int), Any_tagged_int ->
      true
    | Tagged_ints ints1, Tagged_ints ints2 -> le_ints ints1 ints2
    | (Tagged_ints _ | Any_tagged_int), No_tagged_ints
    | Any_tagged_int, Tagged_ints _ ->
      false)
  &&
  match t1.blocks, t2.blocks with
  | No_blocks, (No_blocks | Blocks _) -> true
  | Blocks _, No_blocks -> false
  | ( Blocks { location = location1; shape = shape1 },
      Blocks { location = location2; shape = shape2 } ) ->
    Block_location.le location1 location2 && le_shape shape1 shape2

let equal ~equal_ints ~equal_shape t1 t2 =
  Bool.equal t1.null t2.null
  && (match t1.tagged_ints, t2.tagged_ints with
    | No_tagged_ints, No_tagged_ints | Any_tagged_int, Any_tagged_int -> true
    | Tagged_ints ints1, Tagged_ints ints2 -> equal_ints ints1 ints2
    | No_tagged_ints, (Tagged_ints _ | Any_tagged_int)
    | Tagged_ints _, (No_tagged_ints | Any_tagged_int)
    | Any_tagged_int, (No_tagged_ints | Tagged_ints _) ->
      false)
  &&
  match t1.blocks, t2.blocks with
  | No_blocks, No_blocks -> true
  | ( Blocks { location = location1; shape = shape1 },
      Blocks { location = location2; shape = shape2 } ) ->
    Block_location.equal location1 location2 && equal_shape shape1 shape2
  | No_blocks, Blocks _ | Blocks _, No_blocks -> false

let map ~ints ~shape:map_shape { null; tagged_ints; blocks } =
  { null;
    tagged_ints =
      (match tagged_ints with
      | No_tagged_ints -> No_tagged_ints
      | Any_tagged_int -> Any_tagged_int
      | Tagged_ints tagged_ints -> Tagged_ints (ints tagged_ints));
    blocks =
      (match blocks with
      | No_blocks -> No_blocks
      | Blocks { location; shape } ->
        Blocks { location; shape = map_shape shape })
  }
