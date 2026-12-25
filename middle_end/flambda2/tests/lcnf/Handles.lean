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

/-! Handles and streams used in the wrong direction, handles that both read
and write, temporary files, file names that are not valid UTF-8, and output
that the runtime reports through the standard streams of a task. -/

open System (FilePath)

def outcome (x : IO String) : IO String := do
  try x catch e => return s!"error {e}"

def main : IO Unit := do
  let dir : FilePath := "handles_test_dir"
  -- IO.FS.removeDirAll is not used, because it cannot refer to a file whose
  -- name is not valid UTF-8.
  let remove := do
    discard <| IO.Process.output { cmd := "rm", args := #["-rf", dir.toString] }
  remove
  IO.FS.createDir dir
  -- Reading and writing zero bytes succeed regardless of the direction of a
  -- handle or standard stream. Anything more fails with a bad file
  -- descriptor error.
  let file := dir / "a.txt"
  let out ← IO.FS.Handle.mk file .write
  let inp ← IO.FS.Handle.mk file .read
  IO.println (← outcome do return s!"{(← out.read 0).size}")
  IO.println (← outcome do return s!"{(← out.read 1).size}")
  IO.println (← outcome do return s!"{← out.getLine}")
  IO.println (← outcome do inp.putStr ""; return "wrote nothing")
  IO.println (← outcome do inp.putStr "x"; return "wrote")
  IO.println (← outcome do inp.write ByteArray.empty; return "wrote nothing")
  let stdout ← IO.getStdout
  let stdin ← IO.getStdin
  IO.println (← outcome do return s!"{(← stdout.read 0).size}")
  IO.println (← outcome do return s!"{(← stdout.read 1).size}")
  IO.println (← outcome do return s!"{← stdout.getLine}")
  IO.println (← outcome do stdin.putStr ""; return "wrote nothing")
  IO.println (← outcome do stdin.putStr "x"; return "wrote")
  -- A handle that reads and writes has one position.
  IO.FS.writeFile file "abcdef\n"
  let both ← IO.FS.Handle.mk file .readWrite
  IO.println (← both.read 2)
  both.putStr "XY"
  IO.println (← both.getLine)
  both.rewind
  IO.println (← both.getLine)
  -- The same for a pipe. Opening the pipe does not wait for the other end.
  let fifo := dir / "fifo"
  discard <| IO.Process.output { cmd := "mkfifo", args := #[fifo.toString] }
  let pipe ← IO.FS.Handle.mk fifo .readWrite
  pipe.putStrLn "through the pipe"
  pipe.flush
  IO.println (← pipe.getLine)
  -- A temporary file is open for reading and writing.
  let (temp, path) ← IO.FS.createTempFile
  temp.putStrLn "temporary"
  temp.rewind
  IO.println s!"{← temp.getLine}{← path.pathExists}"
  IO.FS.removeFile path
  -- Names obtained from the system are converted to valid UTF-8.
  discard <| IO.Process.output
    { cmd := "sh", args := #["-c", "touch \"$(printf 'pa\\377th')\" && \
        ln -s \"$(printf 'pa\\377th')\" link", "sh"], cwd := some dir }
  let names := (← dir.readDir).map (·.fileName) |>.qsort (· < ·)
  IO.println (names.map (·.toUTF8.data.toList))
  let real ← IO.FS.realPath (dir / "link")
  IO.println (real.fileName.map (·.toUTF8.data.toList))
  -- The heartbeat count returned is that of the calling thread or domain.
  let done : IO.Promise Unit ← IO.Promise.new
  IO.setNumHeartbeats (2^62)
  let worker ← BaseIO.asTask (prio := .dedicated) do
    IO.setNumHeartbeats 5
    done.resolve ()
  discard <| IO.wait done.result?
  IO.println (decide ((← IO.getNumHeartbeats) ≥ 2^62))
  discard <| IO.wait worker
  -- The output of allocProf goes to the standard error of the task.
  let (err, _) ← IO.FS.withIsolatedStreams (isolateStderr := true) do
    allocprof "profiled" (IO.println "in allocprof")
  IO.println (repr err)
  -- A device that is not a regular file. Writing then reading, and
  -- rewinding, succeed on /dev/null, which has no file position.
  let null ← IO.FS.Handle.mk "/dev/null" .readWrite
  null.putStr "ok"
  null.flush
  IO.println (← outcome do return s!"{repr (← null.getLine)}")
  IO.println (← outcome do null.rewind; return "rewound")
  let nullRead ← IO.FS.Handle.mk "/dev/null" .read
  IO.println (← outcome do nullRead.rewind; return "rewound")
  remove
