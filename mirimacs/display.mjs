// The guest uses character positions. Only the two displays use cell
// columns. Never put control bytes from a buffer or file name on the TTY.
function glyph(char, cell, tabWidth) {
  const code = char.codePointAt(0);
  if (code === 9) return ' '.repeat(tabWidth - cell % tabWidth);
  if (code < 32 || code === 127) return '^' + String.fromCharCode(code ^ 64);
  if (code >= 128 && code <= 159) return '\\x' + code.toString(16);
  return char;
}

function width(char) {
  // Approximate common terminal widths until Emacs's character tables load.
  if (/^[\x20-\x7e]/u.test(char)) return char.length;
  if (/[\p{Mark}\u200d]/u.test(char)) return 0;
  if (/[\uff61-\uff9f]/u.test(char)) return 1;
  return /[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}\p{Script=Hangul}\p{Emoji_Presentation}\u3000-\u303f\uff01-\uff60]/u.test(char) ? 2 : 1;
}

export function cells(text, count = Infinity, tabWidth = 8) {
  if (/^[ -~]*$/u.test(text)) return Math.min(count, text.length);
  let cell = 0;
  for (const char of text) {
    if (count-- === 0) break;
    cell += width(glyph(char, cell, tabWidth));
  }
  return cell;
}

export function characterAt(text, position, tabWidth = 8) {
  let cell = 0, index = 0;
  for (const char of text) {
    const size = width(glyph(char, cell, tabWidth));
    if (position < cell + size / 2) break;
    cell += size;
    index++;
  }
  return index;
}

function visible(text, start, end, tabWidth = 8, offsets) {
  if (/^[ -~]*$/u.test(text)) return text.slice(start, end);
  let line = '', cell = 0;
  offsets?.push(0);
  for (const char of text) {
    const piece = glyph(char, cell, tabWidth), next = cell + width(piece);
    if (next > end) break;
    if (cell >= start) line += piece;
    else if (next > start) line += ' '.repeat(next - start);
    offsets?.push(line.length);
    cell = next;
  }
  return line;
}

// Both Canvas and the terminal use this fixed palette. Other named faces
// use default text, and only the corresponding SGR codes reach the terminal.
const colors = new Map([
  ['font-lock-comment-face', 90], ['font-lock-comment-delimiter-face', 90],
  ['font-lock-string-face', 32], ['font-lock-regexp-face', 32],
  ['font-lock-doc-face', 36], ['font-lock-doc-markup-face', 96],
  ['font-lock-keyword-face', 95], ['font-lock-preprocessor-face', 95],
  ['font-lock-builtin-face', 35], ['font-lock-operator-face', 35],
  ['font-lock-function-name-face', 94], ['font-lock-function-call-face', 94],
  ['font-lock-variable-name-face', 93], ['font-lock-variable-use-face', 93],
  ['font-lock-property-name-face', 93], ['font-lock-property-use-face', 93],
  ['font-lock-type-face', 96], ['font-lock-constant-face', 33], ['font-lock-number-face', 33],
  ['font-lock-warning-face', 91], ['font-lock-negation-char-face', 91],
  ['font-lock-regexp-grouping-backslash', 33], ['font-lock-regexp-grouping-construct', 95],
  ['font-lock-escape-face', 33], ['font-lock-punctuation-face', 37],
  ['font-lock-bracket-face', 37], ['font-lock-delimiter-face', 37],
  ['font-lock-misc-punctuation-face', 37],
  ['warning', 91], ['error', 91], ['success', 92], ['shadow', 90], ['link', 94],
]);
export const faceColor = name => colors.get(name);

// Map raw scalar boundaries to printable UTF-16 offsets once per changed
// row. For plain ASCII the clipping origin alone gives that mapping.
function visibleFaces(runs, offsets, start, length) {
  const at = i => offsets.length ? offsets[i] ?? length : Math.min(length, Math.max(0, i - start));
  let visible, last = 0;
  for (let i = 0; i < runs.length; i += 3) {
    const from = runs[i], to = runs[i + 1], name = runs[i + 2];
    if (!Number.isSafeInteger(from) || !Number.isSafeInteger(to) || from < last || to <= from ||
        !colors.has(name)) continue;
    last = to;
    const a = at(from), b = at(to);
    if (a < b) (visible ??= []).push(a, b, name);
  }
  return visible;
}

// Convert a buffer column to a UTF-16 boundary in the clipped, printable
// string. Canvas and terminal string slices use the same offsets.
function screenOffset(raw, text, start, column, tabWidth) {
  const target = cells(raw, Math.max(0, column), tabWidth) - start;
  if (/^[ -~]*$/u.test(text)) return Math.max(0, Math.min(text.length, target));
  let cell = 0, offset = 0;
  for (const char of text) {
    const advance = width(char);
    if (advance && cell >= target) break;
    offset += char.length;
    cell += advance;
  }
  return offset;
}

// A change of top can also mean a buffer switch or an edit. Shift only
// when doing so preserves more rows, and still compare every reused row.
function scrollRows(before, after, shift) {
  if (!shift || shift >= before.length || -shift >= after.length) return 0;
  let saved = 0;
  for (let i = 0; i < after.length; i++) {
    if (after[i] === before[i + shift]) saved++;
    if (after[i] === before[i]) saved--;
  }
  return saved > 0 ? shift : 0;
}

function sameRuns(a, b) {
  if (a === b) return true;
  if (!a?.length) return !b?.length;
  return a.length === b?.length && a.every((v, i) => v === b[i]);
}

export function linePatch({lines, faces, top}, previous) {
  const before = previous?.lines ?? [];
  const patch = {scroll: 0, changes: [], length: lines.length};
  // An absent faceChanges drops the entire styling vector. An empty
  // patch on a styled screen preserves it, including on point motion.
  if (faces) patch.faceChanges = [];
  if (before === lines && previous.faces === faces && previous.top === top) return patch;
  const scroll = previous ? scrollRows(before, lines, top - previous.top) : 0;
  patch.scroll = scroll;
  for (let i = 0; i < lines.length; i++) {
    if (lines[i] !== before[i + scroll]) patch.changes.push([i, lines[i]]);
    if (faces && !sameRuns(faces[i], previous?.faces?.[i + scroll]))
      patch.faceChanges.push([i, faces[i]]);
  }
  return patch;
}

function patchRows(lines, scroll, length, changes) {
  // Move up before shrinking, down after growing. Every newly exposed
  // face row starts empty, including those left behind by copyWithin.
  if (scroll > 0) lines.copyWithin(0, scroll).fill(undefined, Math.max(0, lines.length - scroll));
  lines.length = length;
  if (scroll < 0) lines.copyWithin(-scroll, 0).fill(undefined, 0, -scroll);
  for (const [i, line] of changes) lines[i] = line;
  return lines;
}

export function applyPatch(lines, {scroll, changes, length, faceChanges}, faces) {
  patchRows(lines, scroll, length, changes);
  if (faceChanges) return patchRows(faces ?? [], scroll, length, faceChanges);
}

// The mode and echo lines stay fixed. Newly exposed rows have no match.
export function previousRow(i, rows, scroll) {
  if (i >= rows) return i;
  const j = i + scroll;
  return j >= 0 && j < rows ? j : -1;
}

export function layout(frame, columns, rows, previous) {
  const {lines, faces, top, row, column, mode, echo, region, tabWidth = 8} = frame;
  const cursor = row < rows ? cells(lines[row] ?? '', column, tabWidth) : cells(echo, column);
  const left = Math.max(0, cursor - columns + 1);
  const start = row < rows ? left : 0;
  const bottom = row < rows ? 0 : left;
  // Several patches can update the row vector between paints. Align to
  // the last painted snapshot independently of any one Worker message.
  const reuse = previous?.start === start && previous.columns === columns && previous.tabWidth === tabWidth &&
    previous.screen.length === rows + 2;
  const scroll = reuse ? scrollRows(previous.raw, lines, top - previous.top) : 0;
  const styles = faces && [];
  const screen = Array.from({length: rows}, (_, i) => {
    const j = i + scroll, runs = faces?.[i];
    if (reuse && j >= 0 && j < previous.raw.length && lines[i] === previous.raw[j] &&
        (!runs?.length || sameRuns(runs, previous.rawFaces?.[j]))) {
      if (runs?.length) styles[i] = previous.faces[j];
      return previous.screen[j];
    }
    const offsets = runs?.length ? [] : undefined;
    const text = visible(lines[i] ?? '', start, start + columns, tabWidth, offsets);
    if (offsets) styles[i] = visibleFaces(runs, offsets, start, text.length);
    return text;
  });
  screen.push(visible(mode, 0, columns), visible(echo, bottom, bottom + columns));
  const ranges = [];
  if (region) {
    const {fromRow, from, toRow, to} = region;
    for (let i = Math.max(0, fromRow); i <= toRow && i < rows && i < lines.length; i++) {
      const a = i === fromRow ? screenOffset(lines[i], screen[i], start, from, tabWidth) : 0;
      const b = i === toRow ? screenOffset(lines[i], screen[i], start, to, tabWidth) : screen[i].length;
      if (a < b) ranges[i] = [a, b];
    }
  }
  return {screen, ranges, faces: styles, rawFaces: faces?.slice(), row, column: cursor - left,
    start, raw: lines.slice(), columns, top, scroll, tabWidth};
}

// Keep native clipboard and IME events intact. Alt is Emacs Meta.
const special = new Map(Object.entries({
  Enter: 'RET', Escape: 'escape', Tab: 'TAB', Backspace: 'DEL', Delete: 'delete',
  Home: 'home', End: 'end', PageUp: 'prior', PageDown: 'next',
  ArrowUp: 'up', ArrowDown: 'down', ArrowLeft: 'left', ArrowRight: 'right',
}));
export function browserKey(event, prefix) {
  const {key, shiftKey} = event;
  if (event.isComposing || event.keyCode === 229 || event.metaKey ||
      event.getModifierState?.('AltGraph') || (shiftKey && key === 'Tab') ||
      (event.ctrlKey && shiftKey && key.toLowerCase() === 'v')) return;
  const ctrlKey = event.ctrlKey || prefix === 'Ctrl';
  const altKey = event.altKey || prefix === 'Meta';
  if (ctrlKey && shiftKey && !altKey && /^[cx]$/iu.test(key)) return 'C-S-' + key.toLowerCase();
  let name = special.get(key);
  if (!name) {
    if ([...key].length !== 1) return;
    name = ctrlKey ? key.toLowerCase() : key;
    if (ctrlKey && name === ' ') name = 'SPC';
  }
  return (ctrlKey ? 'C-' : '') + (altKey ? 'M-' : '') + name;
}
