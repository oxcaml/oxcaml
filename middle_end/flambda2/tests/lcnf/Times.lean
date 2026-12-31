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

import Std.Time

/-! The primitives of `Std.Time`: the wall clock, and the functions for the
time zones of Windows, which return an error on other systems. The dates and
times are computed without them. The rules of the local time zone depend on
the machine, as does the error when it has none. -/

open Std.Time

def main : IO Unit := do
  let now ← Timestamp.now
  let seconds := now.toSecondsSinceUnixEpoch.val
  let nanos := now.val.nano.val
  -- Between the middle of 2025 and the end of 2099.
  IO.println s!"now {decide (1750000000 < seconds ∧ seconds < 4102444800)} \
    {decide (0 ≤ nanos ∧ nanos < 1000000000)}"
  try
    let rules ← Database.defaultGetLocalZoneRules
    IO.println s!"local zone: {rules.transitions.size} transitions"
  catch error =>
    IO.println s!"local zone: {error}"
  try
    IO.println (← Database.Windows.getLocalTimeZoneIdentifierAt 0)
  catch error =>
    IO.println s!"identifier: {error}"
  try
    let next ← Database.Windows.getNextTransition "UTC" 0 true
    IO.println s!"transition: {next.isSome}"
  catch error =>
    IO.println s!"transition: {error}"
  let date := PlainDate.ofYearMonthDayClip 2024 2 29
  let later := date.addDays 366
  IO.println s!"date {date} {later} {repr date.weekday} {later.dayOfYear} \
    {date.addMonthsClip 12} {date.year.isLeap}"
  let time := PlainTime.ofHourMinuteSeconds 23 59 58
  IO.println s!"time {time} {time.addSeconds 5}"
  let stamp := Timestamp.ofSecondsSinceUnixEpoch 1700000000
  let zoned := DateTime.ofTimestampWithZone stamp TimeZone.UTC
  IO.println s!"zoned {zoned} {zoned.format "yyyy-MM-dd'T'HH:mm:ss"} \
    {zoned.toISO8601String}"
