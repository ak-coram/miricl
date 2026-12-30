import {execFileSync} from 'node:child_process';
import {statSync} from 'node:fs';

export const upstream = new URL('../../miriel/upstream/', import.meta.url);
export function pinnedLispFiles() {
  return execFileSync('git', ['ls-files', '-z', '--', 'lisp/*.el'],
    {cwd: upstream, encoding: 'utf8'}).split('\0').filter(Boolean);
}

// Intersect the actual load history with the source pin. In particular,
// exclude generated libraries, loadup fragments and application commands.
export function reportHistory(target, history) {
  const files = pinnedLispFiles();
  const loaded = new Set(history.split('\n').map(line => line.replace(/^\/\.mirimacs\/[^/]+\//u, '')));
  let count = 0, bytes = 0, total = 0;
  for (const file of files) {
    const {size} = statSync(new URL(file, upstream));
    total += size;
    if (loaded.has(file)) {count++; bytes += size;}
  }
  const fraction = (n, d) => n + '/' + d + ' (' + (100 * n / d).toFixed(2) + '%)';
  console.log(target, 'load history covers', fraction(count, files.length), 'tracked Lisp files and',
    fraction(bytes, total), 'source bytes.');
}
