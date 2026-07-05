
/-
  Wordle as an infoview widget.

  Split, because Lean widgets can't hold React state or attach Lean
  functions as click handlers:
    • Lean owns the LOGIC — `wordleScore` (an RPC method wrapping the engine).
    • JavaScript/React owns the UI + state, and calls back into Lean per guess.

  Needs a recent Lean 4 toolchain and the VS Code Lean extension. No extra
  dependency: this uses core Lean widgets (`Widget.Module`), not ProofWidgets.
  Open this file, put the cursor on `#widget wordleWidget`, watch the infoview.
-/
import Lean
import Wordle
open Lean Server Wordle

/-- Sent from the widget to the scoring RPC. -/
structure ScoreParams where
  answer : String
  guess  : String
deriving FromJson, ToJson

/-- Returned to the widget: one label per tile. -/
structure ScoreResult where
  tiles : Array String   -- each is "correct" | "present" | "absent"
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

/-- The interactive board. All state lives in React; every submitted guess is
    scored by the Lean RPC above, so Lean stays the source of truth. -/
@[widget_module]
def wordleWidget : Widget.Module where
  javascript := "
import * as React from 'react';
import { useRpcSession } from '@leanprover/infoview';
const e = React.createElement;

const COLORS = { correct: '#6aaa64', present: '#c9b458', absent: '#787c7e' };

export default function (props) {
  const answer = (props.answer || 'SLATE').toUpperCase();
  const len = answer.length;
  const rs = useRpcSession();
  const [board, setBoard]     = React.useState([]);   // [{guess, tiles}]
  const [current, setCurrent] = React.useState('');
  const [msg, setMsg]         = React.useState('');

  const won  = board.some(r => r.tiles.every(t => t === 'correct'));
  const done = won || board.length >= 6;

  async function submit() {
    const g = current.toUpperCase();
    if (g.length !== len) { setMsg('Enter a ' + len + '-letter word'); return; }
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

-- Put your cursor on the next line; the board renders in the infoview panel.
#widget wordleWidget
