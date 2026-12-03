import Steams

open Steams Steams.Constants

def selfTest : IO UInt32 := do
  let mut failed := 0
  for (path, text, expected) in Fixtures.sources do
    let found := checkSource (parse path text)
    if found.length == expected then
      IO.println (messageFixturePassed path expected)
    else
      failed := failed + 1
      IO.println (messageFixtureFailed path expected found.length)
      for violation in found do IO.println (messageFixtureDetail violation.render)
  if failed == 0 then
    IO.println messageSelfTestPassed
    pure exitSuccess
  else
    IO.println (messageSelfTestFailed failed)
    pure exitFailed

def verify (directory : System.FilePath) : IO UInt32 := do
  unless (← directory.isDir) do
    IO.eprintln (messageNotDirectory directory.toString)
    return exitUsage
  let sources ← scanDirectory directory
  if sources.isEmpty then
    IO.eprintln (messageNoSources directory.toString)
    return exitFailed
  let violations := checkAll sources
  let count (inLayer : Layer → Bool) :=
    (sources.filter fun source => (classifyOwn source.name).any inLayer).length
  IO.println (messageSummary sources.length (count Layer.isPure) (count Layer.isIO)
    (count (· == .app)))
  for violation in violations do IO.println violation.render
  if violations.isEmpty then
    IO.println messageHolds
    pure exitSuccess
  else
    IO.println (messageViolationCount violations.length)
    pure exitFailed

def main (arguments : List String) : IO UInt32 :=
  if arguments == [selfTestFlag] then selfTest
  else match arguments with
    | [directory] => verify directory
    | [] => verify defaultSourceDirectory
    | _ => do
      IO.eprintln usage
      pure exitUsage
