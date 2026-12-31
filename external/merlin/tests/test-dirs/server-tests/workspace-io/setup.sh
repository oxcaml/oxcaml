# Strip timestamps, normalize the stdlib path, and sort targets within each
# batch.
show_log () {
  LC_ALL=C awk '
    /^# / { close("sort"); sub(/^# [0-9.]* /, "# ") }
    /^# |^batch size:/ { print; fflush(); next }
    { sub("/.*/lib/ocaml/", "$STDLIB/"); print | "sort" }
  ' log
}
