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

/-! The directory in which `createTempFile` and `createTempDir` create their
files is named by the first of the variables TMPDIR, TMP, TEMP and TEMPDIR
that is set. An empty value is an error, and one trailing slash is ignored.
The program runs itself again with each setting. -/

def unset : Array (String × Option String) :=
  #[("TMPDIR", none), ("TMP", none), ("TEMP", none), ("TEMPDIR", none)]

/-- Creates a temporary file and a temporary directory, and prints where
they are and what their names look like. -/
def create : IO Unit := do
  let shape (path : System.FilePath) : String :=
    let name := path.fileName.getD ""
    s!"{path.parent} {name.take 4} {name.length} {name.take 6 == "tmp.XX"}"
  match ← IO.FS.createTempFile.toBaseIO with
  | .ok (_, path) =>
    IO.println s!"file: {shape path}"
    IO.FS.removeFile path
  | .error e => IO.println s!"file: {repr (toString e)}"
  match ← IO.FS.createTempDir.toBaseIO with
  | .ok path =>
    IO.println s!"directory: {shape path}"
    IO.FS.removeDir path
  | .error e => IO.println s!"directory: {repr (toString e)}"

def main (args : List String) : IO Unit := do
  if args == ["create"] then
    create
    return
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Tempdirs.lean"] else #[]
  IO.FS.createDirAll "tempdirs"
  for (name, value) in [("TMP", "tempdirs"), ("TEMPDIR", "tempdirs"),
      ("TMPDIR", "tempdirs/"), ("TMPDIR", "tempdirs//"), ("TMPDIR", "")] do
    let out ← IO.Process.output {
      cmd := app.toString
      args := again ++ #["create"]
      env := unset.push (name, some value) }
    IO.println s!"{name}={value}: exit code {out.exitCode} {repr out.stderr}"
    IO.print out.stdout
  IO.FS.removeDir "tempdirs"
