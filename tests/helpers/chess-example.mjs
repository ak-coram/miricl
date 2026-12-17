import assert from 'node:assert/strict';

// Both worksheets play 1. b4 e5 2. Bb2 Bxb4 3. Bxe5 Nf6. The exercise
// also lets the reader replace the final knight move with Nc6.
export function checkOrangutan(output, lastMove = 'Nf6') {
  assert.match(output, /chess\.js/u);
  assert.match(output, /\bChess\b/u);
  assert.match(output, /White to move/u);
  const rows = [...output.matchAll(/^\s*[1-8]\s*\|([^|\n]+)\|/gmu)]
    .map(match => match[1].replace(/\s/gu, ''));
  assert.deepEqual(rows, [
    lastMove === 'Nf6' ? 'rnbqk..r' : 'r.bqk.nr',
    'pppp.ppp',
    lastMove === 'Nf6' ? '.....n..' : '..n.....',
    '....B...', '.b......', '........', 'P.PPPPPP', 'RN.QKBNR',
  ], output);
}
