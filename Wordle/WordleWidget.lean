import Lean
import Wordle
open Lean Server Wordle

structure ScoreParams where
  answer : String
  guess  : String
deriving FromJson, ToJson

structure ScoreResult where
  tiles : Array String   -- "correct" | "present" | "absent"
deriving FromJson, ToJson

structure RandomWordParams where
  wordLen : Nat
deriving FromJson, ToJson

structure RandomWordResult where
  word : String
deriving FromJson, ToJson

structure ValidateParams where
  guess   : String
  wordLen : Nat
deriving FromJson, ToJson

structure ValidateResult where
  valid  : Bool
  reason : String   -- "" when valid, else the message to show
deriving FromJson, ToJson

/-- The Lean side of the game. `@[server_rpc_method]` makes it callable from
    the widget's JavaScript by name (`'wordleScore'`). -/
@[server_rpc_method]
def wordleScore (p : ScoreParams) : RequestM (RequestTask ScoreResult) :=
  RequestM.asTask do
    let labels := (Wordle.score p.answer p.guess).map fun
      | .correct => "correct"
      | .present => "present"
      | .absent  => "absent"
    return { tiles := labels }

/-- Get a random word of given length from dictionary. -/
@[server_rpc_method]
def getRandomWordRPC (p : RandomWordParams) : RequestM (RequestTask RandomWordResult) :=
  RequestM.asTask do
    let words ← loadVocabulary p.wordLen
    let word ← getRandomWord words
    return { word }

/-- Validate a guess with the *same* guards as the terminal game
    (`Main.lean`): correct length, and membership in the dictionary. -/
@[server_rpc_method]
def validateGuess (p : ValidateParams) : RequestM (RequestTask ValidateResult) :=
  RequestM.asTask do
    let g := p.guess.trimAscii.copy
    if g.length != p.wordLen then
      return { valid := false, reason := s!"Please enter a {p.wordLen}-letter word." }
    let words ← loadVocabulary p.wordLen
    if g.toUpper ∈ words.map (·.toUpper) then
      return { valid := true, reason := "" }
    else
      return { valid := false, reason := "That's not a valid word." }


@[widget_module]
def wordleWidget : Widget.Module where
  javascript := "
import * as React from 'react';
import { useRpcSession } from '@leanprover/infoview';
const e = React.createElement;

const COLORS = { correct: '#6aaa64', present: '#c9b458', absent: '#787c7e' };

export default function (props) {
  const wordLen = props.wordLen ? Number(props.wordLen) : 5;
  const rs = useRpcSession();
  const [answer, setAnswer]   = React.useState(null);
  const [board, setBoard]     = React.useState([]);
  const [current, setCurrent] = React.useState('');
  const [msg, setMsg]         = React.useState('');
  const len = wordLen;

  React.useEffect(() => {
    if (!props.answer) {
      rs.call('getRandomWordRPC', { wordLen }).then(res => setAnswer(res.word.toUpperCase()));
    } else {
      setAnswer(props.answer.toUpperCase());
    }
  }, [props.answer, props.wordLen]);

  if (answer === null) return e('div', null, 'Loading...');

  const won  = board.some(r => r.tiles.every(t => t === 'correct'));
  const done = won || board.length >= 6;

  async function submit() {
    const g = current.toUpperCase();
    const v = await rs.call('validateGuess', { guess: g, wordLen: len });
    if (!v.valid) { setMsg(v.reason); return; }
    const res = await rs.call('wordleScore', { answer, guess: g });
    const row = { guess: g, tiles: res.tiles };
    const nb = [...board, row];
    setBoard(nb); setCurrent('');
    if (row.tiles.every(t => t === 'correct')) setMsg('You got it! 🎉');
    else if (nb.length >= 6) setMsg('Out of guesses — it was ' + answer);
    else setMsg('');
  }

  const tile = (ch, color, key) => e('div', { key,
    style: { width: 38, height: 38, display: 'flex', alignItems: 'center',
      justifyContent: 'center', margin: 2, color: 'white', fontWeight: 'bold',
      fontSize: 20, background: color, borderRadius: 4 } }, ch);

  const rows = board.map((r, i) =>
    e('div', { key: i, style: { display: 'flex' } },
      r.guess.split('').map((ch, j) =>
        tile(ch, COLORS[r.tiles[j]] || COLORS.absent, j))));

  return e('div', { style: { fontFamily: 'sans-serif', padding: 8 } },
    e('div', null, rows),
    !done && e('div', { style: { marginTop: 8 } },
      e('input', { value: current, maxLength: len,
        onChange: ev => setCurrent(ev.target.value),
        onKeyDown: ev => { if (ev.key === 'Enter') submit(); },
        style: { textTransform: 'uppercase', fontSize: 18, width: 130, padding: 4 } }),
      e('button', { onClick: submit, style: { marginLeft: 8, padding: '4px 10px' } }, 'Guess')),
    msg && e('div', { style: { marginTop: 10, fontWeight: 'bold' } }, msg));
}
"

-- Put your cursor here
#widget wordleWidget
