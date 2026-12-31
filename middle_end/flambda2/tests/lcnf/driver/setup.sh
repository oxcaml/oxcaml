# Sourced at the start of each check of this directory. A check compiles
# Lean code with the default Lean directory, _lean, as a user does. The
# directory starts as a copy of lean_seed (see dune), which contains the
# units of Lean's libraries that most checks need.
cp -R -L lean_seed _lean
chmod -R u+w _lean
