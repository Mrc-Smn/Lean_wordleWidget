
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

partial def loop (answer : String) (remaining : Nat) : IO Unit := do
  if remaining == 0 then
    IO.println s!"Out of guesses — the word was {answer.toUpper}."
    return
  IO.print s!"Guess ({remaining} left): "
  let stdin ← IO.getStdin
  let guess := (← stdin.getLine).trimAscii.copy 
  if guess.positions.length != answer.length then
    IO.println s!"Please enter a {answer.length}-letter word."
    loop answer remaining
  else
    let tiles := score answer guess
    IO.println (renderRow guess tiles)
    if isWin tiles then
      IO.println "You got it! 🎉"
    else
      loop answer (remaining - 1)

def main : IO Unit := do
  let answer := "SLATE"   -- swap in your own word, or a random pick from a list
  IO.println s!"Wordle (Lean edition) — guess the {answer.length}-letter word.\n"
  loop answer 6



