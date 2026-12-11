#define CAML_INTERNALS
#include "caml/domain.h"
#include "caml/signals.h"

static void (*previous_leave)(void);
static CAMLthread_local int tick_on_wakeup;

static void leave_blocking_section(void)
{
  previous_leave();
  if (tick_on_wakeup) {
    tick_on_wakeup = 0;
    atomic_store_release(&Caml_state->requested_tick, true);
    caml_interrupt_self();
  }
}

CAMLprim value test_install_wakeup_hook(value unit)
{
  previous_leave = caml_leave_blocking_section_hook;
  caml_leave_blocking_section_hook = leave_blocking_section;
  return Val_unit;
}

CAMLprim value test_tick_on_wakeup(value unit)
{
  tick_on_wakeup = 1;
  return Val_unit;
}
