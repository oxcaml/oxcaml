import re

# Trim trailing numbers on symbols.
#
def trim_basename(name):
    return re.sub(r"(caml.*)_[0-9]+", r"\1", name)

class PrintBacktrace (gdb.Command):
  """Print backtrace by walking GDB frames"""

  def __init__ (self):
    super (PrintBacktrace, self).__init__ ("print_backtrace", gdb.COMMAND_USER)

  def invoke (self, arg, from_tty):
    # GCC usually splits caml_startup_common in two and inlines one of the
    # parts (partial inlining), which gdb shows as two consecutive frames
    # of that name. Clang does not. Consecutive frames of that function are
    # printed once, so that both give the same backtrace.
    frame = gdb.selected_frame ()
    level = 0
    previous = None
    while (not (frame is None)):
        name = frame.name()
        if not (name == "caml_startup_common" and name == previous):
            print("frame %i: %s"% (level, trim_basename(name)))
            level += 1
        previous = name
        frame = frame.older()

PrintBacktrace ()

# Usage:
# (gdb) print-backtrace
