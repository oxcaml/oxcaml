/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*              Damien Doligez, projet Para, INRIA Rocquencourt           */
/*                                                                        */
/*   Copyright 1996 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#ifndef CAML_GC_H
#define CAML_GC_H


#include "config.h"
#include "mlvalues.h"

/* This depends on the layout of the header.  See [mlvalues.h]. */

#define Make_header_with_reserved(wosize, tag, color, reserved)      \
      (/*CAMLassert ((wosize) <= Max_wosize),*/                      \
       ((header_t) (Hd_reserved(reserved))                           \
                    + ((header_t) (wosize) << HEADER_WOSIZE_SHIFT)   \
                    + (color) /* colors are pre-shifted */           \
                    + (tag_t) (tag)))


#define Make_header(wosize, tag, color) \
        Make_header_with_reserved(wosize, tag, color, 0)

#ifdef CAML_INTERNALS


/* The default for [caml_init_local_arena_bsize] (see memory.c). */
#define Init_local_arena_bsize 4096

/* The number of arenas which a new [caml_local_arenas] has room for.
   Each arena is four times the size of the one before, so this allows for
   4**3 == 64 times the initial size. */
#define Init_local_arenas_capacity 4

struct caml_local_arena {
  char* base;
  uintnat length;
};

/* The local arenas of a stack, oldest first. [arenas] has room for
   [capacity] arenas, of which the first [count] exist. */
typedef struct caml_local_arenas {
  int count;
  int capacity;
  intnat next_length;
  struct caml_local_arena arenas[]; /* flexible array member */
} caml_local_arenas;

#define Local_arenas_bsize(capacity) \
  (sizeof(caml_local_arenas) + (capacity) * sizeof(struct caml_local_arena))

/* Neither a valid header nor value */
#define Local_uninit_hd Make_header(0, 0x42, NOT_MARKABLE)

#endif /* CAML_INTERNALS */

#endif /* CAML_GC_H */
