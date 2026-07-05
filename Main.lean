
/-
  Terminal Wordle — a fully-Lean front-end for the engine.
  Same recursion-as-loop shape as the `cat` example: `loop` calls itself
  with a smaller `remaining`, and the base cases end the game.
-/
import Wordle
open Wordle

def emoji : Tile → String
  | .correct => "🟩"
  | .present => "🟨"
  | .absent  => "⬜"

def renderRow (guess : String) (tiles : Array Tile) : String :=
  let squares := String.join (tiles.toList.map emoji)
  let letters := " ".intercalate (guess.toUpper.toList.map (·.toString))
  s!"{squares}   {letters}"

def loadVocabulary (n : Nat) : IO (List String) := do
  let contents ← IO.FS.readFile "dictionary.txt"
  return contents.splitOn "\n" |>.map (·.trimAscii.toString) |>.filter (·.length == n)

def getRandomWord (words : List String) : IO String := do
  if words.isEmpty then
    return "EMPTY"
  let arr := words.toArray
  let i ← IO.rand 0 (arr.size - 1)
  return arr[i]!

partial def loop (answer : String) (wordLen : Nat) (remaining : Nat) : IO Unit := do
  if remaining == 0 then
    IO.println s!"Out of guesses — the word was {answer.toUpper}."
    return
  IO.print s!"Guess ({remaining} left): "
  let stdin ← IO.getStdin
  let guess := (← stdin.getLine).trimAscii.copy
  if guess.positions.length != wordLen then
    IO.println s!"Please enter a {wordLen}-letter word."
    loop answer wordLen remaining
  else
    let tiles := score answer guess
    IO.println (renderRow guess tiles)
    if isWin tiles then
      IO.println "You got it! 🎉"
    else
      loop answer wordLen (remaining - 1)

def main (args : List String) : IO Unit := do
  let wordLen := if args.isEmpty then 5 else args[0]!.toNat? |>.getD 5
  let vocabulary ← loadVocabulary wordLen
  let answer ← getRandomWord vocabulary
  IO.println s!"Wordle (Lean edition) — guess the {wordLen}-letter word.\n"
  loop answer wordLen 6
