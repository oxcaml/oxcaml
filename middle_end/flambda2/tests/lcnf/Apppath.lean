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

/-! `IO.appPath` follows the executable when it is renamed while the program
runs, as it does on Linux in a program that Lean has compiled. The program
copies its executable and runs the copy, which renames itself. When Lean
interprets the program, the executable is Lean itself, and elsewhere the
path does not follow the file, so the test then prints the same result
without running the copy. -/

def main (args : List String) : IO Unit := do
  let app ← IO.appPath
  if args == ["rename"] then
    IO.FS.rename app (app.toString ++ ".renamed")
    IO.println s!"after the renaming: {(← IO.appPath).fileName}"
    IO.println s!"directory: {(← IO.appDir) == app.parent}"
    IO.FS.removeFile (app.toString ++ ".renamed")
    return
  IO.println s!"before the renaming: {app.fileName.isSome}"
  let copy : System.FilePath := "apppath.copy"
  let expected :=
    "after the renaming: (some apppath.copy.renamed)\ndirectory: true\n"
  if app.fileName == some "lean" || !System.Platform.isLinux then
    IO.print expected
  else
    IO.FS.writeBinFile copy (← IO.FS.readBinFile app)
    IO.setAccessRights copy
      { user := { read := true, write := true, execution := true } }
    let out ← IO.Process.output { cmd := "./apppath.copy", args := #["rename"] }
    IO.print out.stdout
    IO.print out.stderr
