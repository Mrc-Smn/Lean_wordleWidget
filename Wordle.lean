
/-
  Wordle engine — pure Lean.

  `score` matches standard Wordle behaviour, including the tricky part:
  greens are assigned first and consume a letter from the answer's "pool"
  before yellows are considered, so duplicate letters colour correctly.
  (Verified against known cases like ALLOY/LOLLY and EERIE/THERE.)
-/
namespace Wordle

/-- The colour of a tile after a guess is scored. -/
inductive Tile where
  | correct   -- 🟩 right letter, right position
  | present   -- 🟨 right letter, wrong position
  | absent    -- ⬜ letter not (or no longer) available in the answer
deriving Repr, DecidableEq, BEq, Inhabited

/-- Index of an A–Z letter (case-insensitive) as 0–25, or `none` for non-letters. -/
private def letterIndex? (c : Char) : Option Nat :=
  let n := c.toUpper.toNat
  if 65 ≤ n ∧ n ≤ 90 then some (n - 65) else none

/-- Score `guess` against `answer`, one `Tile` per guessed letter.

    Uses Lean's imperative-in-`do` features (`let mut`, `for`) inside the
    `Id` monad — the mutation is entirely local, so `score` is still a pure
    function: same inputs, same output, no effects. -/
def score (answer guess : String) : Array Tile := Id.run do
  let a := answer.toUpper.toList.toArray
  let g := guess.toUpper.toList.toArray
  let n := g.size
  let mut tiles  : Array Tile := (List.replicate n Tile.absent).toArray
  let mut counts : Array Nat  := (List.replicate 26 0).toArray
  -- tally the answer's letters into the pool
  for c in a do
    match letterIndex? c with
    | some i => counts := counts.set! i (counts[i]! + 1)
    | none   => pure ()
  -- pass 1: greens, each consuming one letter from the pool
  for i in [0:n] do
    if i < a.size then
      if g[i]! == a[i]! then
        tiles := tiles.set! i Tile.correct
        match letterIndex? g[i]! with
        | some k => counts := counts.set! k (counts[k]! - 1)
        | none   => pure ()
  -- pass 2: yellows, only while the pool still holds that letter
  for i in [0:n] do
    if tiles[i]! == Tile.absent then
      match letterIndex? g[i]! with
      | some k =>
        if counts[k]! > 0 then
          tiles := tiles.set! i Tile.present
          counts := counts.set! k (counts[k]! - 1)
      | none => pure ()
  return tiles

/-- Every tile green? -/
def isWin (tiles : Array Tile) : Bool := tiles.all (· == Tile.correct)

/-- Load words of exactly `n` letters from dictionary.txt. -/
def loadVocabulary (n : Nat) : IO (List String) := do
  let contents ← IO.FS.readFile "dictionary.txt"
  return contents.splitOn "\n" |>.map (·.trimAscii.toString) |>.filter (·.length == n)

/-- Pick a random word from a list, returns "EMPTY" if empty. -/
def getRandomWord (words : List String) : IO String := do
  if words.isEmpty then
    return "EMPTY"
  let arr := words.toArray
  let i ← IO.rand 0 (arr.size - 1)
  return arr[i]!

end Wordle


