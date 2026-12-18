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

/-! Files and directories, with relative paths in the current directory. The
test removes the files that it creates. -/

open System (FilePath)

def describe : IO.Error → String
  | .alreadyExists f c d => s!"alreadyExists {f} {c} {d}"
  | .noFileOrDirectory f c d => s!"noFileOrDirectory {f} {c} {d}"
  | .inappropriateType f c d => s!"inappropriateType {f} {c} {d}"
  | .permissionDenied f c d => s!"permissionDenied {f} {c} {d}"
  | .invalidArgument f c d => s!"invalidArgument {f} {c} {d}"
  | .unsatisfiedConstraints _ d => s!"unsatisfiedConstraints {d}"
  | .unexpectedEof => "unexpectedEof"
  | .userError s => s!"userError {s}"
  | e => s!"other: {e}"

def attempt (name : String) (x : IO String) : IO Unit := do
  try IO.println s!"{name}: {← x}"
  catch e => IO.println s!"{name}: error {describe e}"

/-- Tasks that read lines from a shared handle each receive whole lines. No
line is assembled from characters read by several tasks. -/
def sharedLines (file : FilePath) (count : Nat) : IO String := do
  let lines := (Array.range count).map fun i => s!"line {i} of the file\n"
  IO.FS.writeFile file (lines.foldl (· ++ ·) "")
  let h ← IO.FS.Handle.mk file .read
  let reader : IO (Array String) := do
    let mut read := #[]
    repeat
      let line ← h.getLine
      if line.isEmpty then break
      read := read.push line
    return read
  let tasks ← (List.range 4).mapM fun _ =>
    IO.asTask (prio := .dedicated) reader
  let mut all : Array String := #[]
  for task in tasks do
    all := all ++ (← IO.ofExcept task.get)
  let whole := all.qsort (· < ·) == lines.qsort (· < ·)
  return s!"{all.size} lines, {if whole then "whole" else "broken"}"

def main : IO Unit := do
  let dir : FilePath := "files_test_dir"
  if ← dir.pathExists then IO.FS.removeDirAll dir
  IO.FS.createDir dir
  IO.println s!"isDir {← dir.isDir}"
  let file := dir / "a.txt"
  IO.FS.writeFile file "first line\nsecond line\nno newline"
  IO.println (← IO.FS.readFile file)
  IO.println (← IO.FS.lines file)
  let bin ← IO.FS.readBinFile file
  IO.println s!"{bin.size} bytes, first {bin[0]!}"
  IO.FS.writeBinFile (dir / "b.bin") (ByteArray.mk #[0, 1, 2, 255])
  IO.println (← IO.FS.readBinFile (dir / "b.bin")).toList
  -- Handles in each mode.
  IO.FS.withFile (dir / "c.txt") .write fun h => do
    h.putStrLn "one"
    h.putStr "two"
    h.write " three\n".toUTF8
  IO.FS.withFile (dir / "c.txt") .append fun h => h.putStrLn "four"
  IO.FS.withFile (dir / "c.txt") .read fun h => do
    IO.println s!"line {repr (← h.getLine)}"
    IO.println s!"read {String.fromUTF8! (← h.read 4)}"
    IO.println s!"rest {repr (← h.readToEnd)}"
    IO.println s!"at end {repr (← h.getLine)} {(← h.read 10).size}"
    h.rewind
    IO.println s!"rewound {repr (← h.getLine)}"
  IO.FS.withFile (dir / "c.txt") .readWrite fun h => do
    -- C needs a seek between reading and writing.
    h.putStr "ONE"
    h.flush
    h.rewind
    IO.println s!"rw line {repr (← h.getLine)}"
    h.rewind
    h.putStr "0"
    h.flush
    h.rewind
    IO.println s!"rw all {repr (← h.readToEnd)}"
  IO.FS.withFile (dir / "c.txt") .readWrite fun h => do
    let _ ← h.getLine
    h.truncate
  IO.println s!"truncated {repr (← IO.FS.readFile (dir / "c.txt"))}"
  -- In append mode, the position is the end of the file, which another
  -- handle may have moved.
  let appended := dir / "appended.txt"
  IO.FS.writeFile appended "abc"
  IO.FS.withFile appended .append fun h => do
    h.putStr "xy"
    h.flush
    h.truncate
    IO.println s!"append truncated {repr (← IO.FS.readFile appended)}"
    IO.FS.withFile appended .append fun h => h.putStr "z"
    h.putStr "w"
    h.flush
    h.truncate
    IO.println s!"after other {repr (← IO.FS.readFile appended)}"
    h.rewind
    h.truncate
    IO.println s!"rewound {repr (← IO.FS.readFile appended)}"
  attempt "writeNew existing"
    (do let _ ← IO.FS.Handle.mk (dir / "c.txt") .writeNew; pure "")
  IO.FS.withFile (dir / "d.txt") .writeNew fun h => h.putStr "new"
  IO.println (← IO.FS.readFile (dir / "d.txt"))
  attempt "write to read handle"
    (do (← IO.FS.Handle.mk file .read).putStr "x"; pure "")
  attempt "read from write handle"
    (do (← IO.FS.Handle.mk (dir / "e.txt") .write).getLine)
  -- Directories and metadata.
  IO.FS.createDirAll (dir / "sub" / "deeper")
  IO.FS.writeFile (dir / "sub" / "f.txt") "f"
  let entries ← dir.readDir
  let names := entries.map (·.fileName) |>.qsort (· < ·)
  IO.println names
  IO.println (entries.all (·.root == dir))
  let md ← file.metadata
  IO.println s!"size {md.byteSize} file {md.type == .file}"
  IO.println s!"dir {(← (dir / "sub").metadata).type == .dir}"
  IO.println s!"exists {← file.pathExists} {← (dir / "zz").pathExists}"
  IO.FS.rename (dir / "d.txt") (dir / "renamed.txt")
  IO.println s!"renamed {← (dir / "renamed.txt").pathExists}"
  IO.println s!"rel {(← IO.FS.realPath file).toString.endsWith "a.txt"}"
  IO.println s!"abs {(← IO.FS.realPath file).isAbsolute}"
  IO.println s!"cwd {(← IO.FS.realPath ".") == (← IO.currentDir)}"
  let walked ← dir.walkDir
  IO.println s!"walked {walked.size}"
  -- Sizes, links, access rights, renaming without replacing and locks.
  let sized := dir / "sized.txt"
  let linked := dir / "linked.txt"
  IO.FS.writeFile sized "0123456789"
  let md ← sized.metadata
  IO.println s!"sized {md.byteSize} links {md.numLinks}"
  IO.println s!"time {decide (md.modified.sec > 0)} {
    decide (md.accessed.sec > 0)}"
  IO.FS.hardLink sized linked
  IO.println s!"linked {(← sized.metadata).numLinks} {
    ← IO.FS.readFile linked}"
  attempt "hardLink existing" (do IO.FS.hardLink sized linked; pure "")
  attempt "hardLink missing"
    (do IO.FS.hardLink (dir / "missing") (dir / "other"); pure "")
  let subLinks := (← (dir / "sub").metadata).numLinks
  IO.println s!"dir links {decide (subLinks ≥ 2)}"
  IO.println s!"symlink metadata {(← sized.symlinkMetadata).type == .file}"
  IO.setAccessRights sized { user := { read := true } }
  attempt "write read-only" (do IO.FS.writeFile sized "x"; pure "")
  IO.setAccessRights sized { user := { read := true, write := true } }
  IO.FS.writeFile sized "writable"
  attempt "chmod missing"
    (do IO.setAccessRights (dir / "missing") {}; pure "")
  IO.FS.renameIfNew sized (dir / "fresh.txt")
  attempt "renameIfNew existing"
    (do IO.FS.renameIfNew (dir / "fresh.txt") linked; pure "")
  IO.println s!"fresh {← IO.FS.readFile (dir / "fresh.txt")} {
    ← sized.pathExists}"
  IO.FS.renameIfNew (dir / "sub" / "deeper") (dir / "deeper")
  IO.println s!"renamed dir {← (dir / "deeper").isDir}"
  IO.FS.withFile (dir / "fresh.txt") .readWrite fun h => do
    h.lock
    h.unlock
    IO.println s!"tryLock {← h.tryLock}"
    h.unlock
    h.lock (exclusive := false)
    IO.println s!"shared tryLock {← h.tryLock (exclusive := false)}"
    h.unlock
    IO.println s!"after locks {← h.getLine}"
  IO.println s!"shared handle: {← sharedLines (dir / "lines.txt") 20000}"
  -- Errors.
  attempt "missing" (IO.FS.readFile (dir / "missing"))
  attempt "directory" (IO.FS.readFile dir)
  attempt "createDir existing" (do IO.FS.createDir dir; pure "")
  attempt "removeDir nonempty" (do IO.FS.removeDir dir; pure "")
  attempt "readDir file" (do let _ ← file.readDir; pure "")
  attempt "metadata missing"
    (do let _ ← (dir / "missing").metadata; pure "")
  attempt "removeFile missing"
    (do IO.FS.removeFile (dir / "missing"); pure "")
  attempt "realPath missing"
    (do let _ ← IO.FS.realPath (dir / "missing"); pure "")
  attempt "user error" (throw (IO.userError "boom"))
  -- A path containing a NUL byte is rejected. It does not refer to the file
  -- named by the part before that byte.
  let nul : FilePath := file.toString ++ "\x00x"
  let other := dir / "other.txt"
  let refused (name : String) (x : IO Unit) : IO Unit := do
    try x; IO.println s!"{name}: done"
    catch e => IO.println s!"{name}: {(describe e).replace "\x00" "\\0"}"
  refused "mk" (discard <| IO.FS.Handle.mk nul .read)
  refused "mk append" (discard <| IO.FS.Handle.mk nul .append)
  refused "removeFile" (IO.FS.removeFile nul)
  refused "createDir" (IO.FS.createDir nul)
  refused "removeDir" (IO.FS.removeDir nul)
  refused "rename" (IO.FS.rename nul other)
  refused "rename to" (IO.FS.rename other nul)
  refused "renameIfNew" (IO.FS.renameIfNew nul other)
  refused "renameIfNew to" (IO.FS.renameIfNew other nul)
  refused "hardLink" (IO.FS.hardLink nul other)
  refused "hardLink to" (IO.FS.hardLink file nul)
  refused "setAccessRights" (IO.setAccessRights nul {})
  refused "readDir" (discard nul.readDir)
  refused "realPath" (discard <| IO.FS.realPath nul)
  refused "metadata" (discard nul.metadata)
  refused "symlinkMetadata" (discard nul.symlinkMetadata)
  IO.println s!"after NUL {← file.pathExists} {← other.pathExists} {
    (← file.metadata).numLinks} {← IO.FS.readFile file}"
  IO.FS.removeFile file
  IO.println s!"removed {← file.pathExists}"
  IO.FS.removeDirAll dir
  IO.println s!"all removed {← dir.pathExists}"
