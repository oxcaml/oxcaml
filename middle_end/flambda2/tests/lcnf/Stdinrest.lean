/-
                                   OxCaml
                                Jane Street

                                MIT License

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
  THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  DEALINGS IN THE SOFTWARE.
-/

/-! A program that ends leaves the standard input that it has not consumed
for the next reader of the same file, as in the shell command
`{ program; cat; } < file`. The program runs itself again in such a command.
The second program reads one line, and `cat` or `wc` reads the rest. -/

def main (args : List String) : IO Unit := do
  if args == ["one line"] then
    let line ← (← IO.getStdin).getLine
    IO.println s!"the program read {repr line}"
    return
  IO.FS.writeFile "stdinrest.short" "first\nsecond\nthird\n"
  -- Longer than any buffer, so that part of it is never read.
  let long := "the first line\n" ++ String.ofList (List.replicate 300000 'x')
  IO.FS.writeFile "stdinrest.long" long
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Stdinrest.lean"] else #[]
  for script in [
      "{ \"$0\" \"$@\"; cat; } < stdinrest.short",
      "{ \"$0\" \"$@\"; wc -c; } < stdinrest.long"] do
    let out ← IO.Process.output {
      cmd := "sh"
      args := #["-c", script, app.toString] ++ again ++ #["one line"] }
    IO.println s!"{out.exitCode} {repr out.stdout}"
  IO.FS.removeFile "stdinrest.short"
  IO.FS.removeFile "stdinrest.long"
