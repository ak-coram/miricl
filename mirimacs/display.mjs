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

export function cells(text, count = Infinity, tabWidth = 8, origin = 0) {
  if (/^[ -~]*$/u.test(text)) return origin + Math.max(0, Math.min(count, text.length));
  let cell = origin;
  for (const char of text) {
    if (count-- <= 0) break;
    cell += width(glyph(char, cell, tabWidth));
  }
  return cell;
}

export function characterAt(text, position, tabWidth = 8, origin = 0, whole = false) {
  let cell = origin, index = 0;
  for (const char of text) {
    const size = width(glyph(char, cell, tabWidth));
    if (position < cell + (whole ? size : size / 2)) break;
    cell += size;
    index++;
  }
  return index;
}

// Window controls occupy whole cells. Preserve the fractional coordinate
// for text hits, where the nearest character boundary matters instead.
export function windowTarget(view, column, row) {
  const bottom = view?.rows;
  column = Math.floor(column);
  if (!view || column < 0 || column >= view.columns || row < 0 || row > bottom ||
      view.row > bottom) return;
  const win = view.windows ? view.windows.find(w => w.x <= column && column < w.x + w.width &&
    w.y <= row && row < w.y + w.height) : view;
  if (!win) return;
  const {x = 0, y = 0, columns, rows, height = rows + 1} = win;
  if (column === x + columns)
    return {x, y, column, row, axis: 'col', limit: view.columns, title: 'Drag to resize windows'};
  if (height <= rows || row !== y + rows) return;
  // A wide glyph that crosses the right edge is omitted. Treat that
  // last blank cell as ordinary mode line, including on click.
  const index = column - x < win.modeColumns ? characterAt(win.mode, column - x, 8, 0, true) : win.mode.length;
  const axis = row < bottom ? 'row' : undefined;
  const field = !win.noHighlight && win.modeFields?.find(([start, end]) => start <= index && index < end);
  let highlight;
  if (field) {
    const left = cells(win.mode, field[0]);
    const right = Math.min(win.modeColumns, cells(win.mode, field[1]));
    highlight = {row, left: x + left, width: right - left};
  }
  return {x, y, column, row, index, axis, highlight, limit: bottom + 1,
    help: [row, index, x].join(','), runs: win.modeFields};
}

// Keep the pane under the original press. Send absolute edges, so a
// dropped motion or a minimum size never accumulates a pointer offset.
export function startWindowDrag(target, send, button) {
  const {x, y, column, row, index = 0, axis, limit} = target;
  let last = (axis === 'col' ? column : row) + 1, moved = false;
  return (cx, cy, release = false) => {
    cx = Math.floor(cx);
    if (cx !== column || cy !== row) moved = true;
    if (release && !moved) send('window-click', [column, row, index, button].join(','));
    if (axis && button === 'mouse-1') {
      const edge = Math.max(0, Math.min(limit, (axis === 'col' ? cx : cy) + 1));
      if (edge !== last) {
        send(axis === 'col' ? 'window-width' : 'window-height', [x, y, edge].join(','));
        last = edge;
      }
    }
  };
}

function textWindow(view, column, row) {
  if (!view || column < 0 || column >= view.columns || row < 0 || row >= view.rows) return;
  const win = view.windows ? view.windows.find(w => w.x <= column && column < w.x + w.columns &&
    w.y <= row && row < w.y + w.rows) : view;
  if (!win?.raw.length) return;
  const {x = 0, y = 0, raw, leftMargin, textColumns} = win;
  if (column < x + leftMargin || column >= x + leftMargin + textColumns) return;
  const clip = win.trim?.[row - y];
  if ((win.emptyLines && row - y >= raw.length && column < x + 1) ||
      (clip && (column < x + clip.from || column >= x + clip.limit))) return;
  return win;
}

const pointers = new Map([
  ['text', 'text'], ['arrow', 'default'], ['vdrag', 'default'], ['modeline', 'default'],
  ['hand', 'pointer'], ['hdrag', 'ew-resize'], ['nhdrag', 'ns-resize'], ['hourglass', 'wait'],
]);

// Unlike click placement, hover belongs to the whole glyph, including
// the second cell of a wide character and the visible part of a tab.
export function bufferTarget(view, column, row) {
  const win = textWindow(view, column, row);
  if (!win?.hover || view.row > view.rows) return;
  const {x = 0, y = 0, tabWidth, leftMargin, textColumns} = win;
  const line = row - y, runs = win.hover[line];
  if (!runs?.length) return;
  const raw = win.raw[line], [origin, first] = win.clips?.[line] ?? [0, win.start];
  const index = characterAt(raw, column - x - leftMargin + first, tabWidth, origin, true);
  // Each run carries start, end, mouse-face group start (or false),
  // pointer name and whether the guest can supply help.
  const stride = 5;
  for (let i = 0; i < runs.length && runs[i] <= index; i += stride) {
    if (runs[i + 1] <= index) continue;
    const group = runs[i + 2], pointer = pointers.get(runs[i + 3]);
    let highlight;
    if (!win.noHighlight && Number.isSafeInteger(group)) {
      let end = i;
      while (runs[end + stride + 2] === group) end += stride;
      const clip = win.trim[line];
      const at = n => leftMargin + cells(raw, n, tabWidth, origin) - first;
      const left = Math.max(clip?.from ?? leftMargin, at(group));
      const right = Math.min(clip?.limit ?? leftMargin + textColumns, at(runs[end + 1]));
      if (left < right) highlight = {row, left: x + left, width: right - left};
    }
    return {cursor: pointer ?? (highlight ? 'pointer' : 'text'), highlight,
      help: runs[i + 4] ? [row, index, x].join(',') : undefined, runs};
  }
}

// Capture the original window and its painted cells until button 1 is
// released. Lisp resolves character offsets in that window's buffer.
export function mouseTarget(view, column, row) {
  const win = textWindow(view, column, row);
  if (!win) return;
  const {x = 0, y = 0, raw, start, tabWidth, leftMargin} = win;
  const coordinates = (line, index) => (y + line) + ',' + index + ',' + x;
  function position(column, row, encode = coordinates) {
    const line = Math.max(0, Math.min(row - y, raw.length - 1));
    const [origin, first] = win.clips?.[line] ?? [0, start];
    const cell = row < y ? 0 : row >= y + raw.length ? Infinity : column - x - leftMargin + first;
    return encode(line, characterAt(raw[line], cell, tabWidth, origin));
  }
  return {win, anchor: position(column, row), position};
}

export function startDrag(target, send) {
  if (!target) return;
  const {anchor, position} = target;
  send('down-mouse-1', anchor);
  let last = anchor;
  return (column, row, release = false) => {
    const end = position(column, row);
    if (release) {
      if (end === anchor) send('point', end);
      else send('drag-mouse-1', anchor + ';' + end);
    } else if (end !== last) {
      last = end;
      send('mouse-movement', anchor + ';' + end);
    }
  };
}

function visible(text, start, end, tabWidth = 8, offsets, origin = 0) {
  if (/^[ -~]*$/u.test(text)) return text.slice(start - origin, end - origin);
  let line = '', cell = origin;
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

// Named faces from the initial palette. Modes loaded later supply
// an Emacs terminal color index or a resolved RGB value.
const colors = new Map([
  ['mode-line', 7], ['mode-line-inactive', '2;7'],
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
const terminalIndex = name => Number.isInteger(name) && name >= 0 && name < 8;
export const faceColor = name => terminalIndex(name) ? 30 + name : colors.get(name);
export const rgb = name => typeof name === 'string' && /^#[0-9a-f]{6}$/iu.test(name);

const foreground = value => colors.has(value) || terminalIndex(value) || rgb(value);
function validFace(name) {
  if (!Array.isArray(name)) return foreground(name);
  const [fg, bg] = name;
  return name.length === 2 && (fg === false || foreground(fg)) && (terminalIndex(bg) || rgb(bg));
}

// Map raw scalar boundaries to printable UTF-16 offsets once per changed
// row. For plain ASCII the clipping origin alone gives that mapping.
function visibleFaces(runs, offsets, start, length, padding) {
  const at = i => offsets.length ? offsets[i] ?? length : Math.min(length, Math.max(0, i - start));
  let visible, last = 0;
  for (let i = 0; i < runs.length; i += 3) {
    const from = runs[i], to = runs[i + 1], name = runs[i + 2];
    if (!Number.isSafeInteger(from) || !Number.isSafeInteger(to) || from < last || to <= from ||
        !validFace(name)) continue;
    last = to;
    const a = at(from), b = at(to);
    if (a < b) (visible ??= []).push(a + padding, b + padding, name);
  }
  return visible;
}

// Convert a buffer column to a UTF-16 boundary in the clipped, printable
// string. Canvas and terminal string slices use the same offsets.
function screenOffset(raw, text, start, column, tabWidth, origin) {
  const target = cells(raw, Math.max(0, column), tabWidth, origin) - start;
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

export function linePatch({lines, faces, hover, top}, previous) {
  const before = previous?.lines ?? [];
  const patch = {scroll: 0, changes: [], length: lines.length};
  // An absent faceChanges drops the entire styling vector. An empty
  // patch on a styled screen preserves it, including on point motion.
  if (faces) patch.faceChanges = [];
  if (hover) patch.hoverChanges = [];
  if (before === lines && previous.faces === faces && previous.hover === hover && previous.top === top)
    return patch;
  const scroll = previous ? scrollRows(before, lines, top - previous.top) : 0;
  patch.scroll = scroll;
  for (let i = 0; i < lines.length; i++) {
    if (lines[i] !== before[i + scroll]) patch.changes.push([i, lines[i]]);
    if (faces && !sameRuns(faces[i], previous?.faces?.[i + scroll]))
      patch.faceChanges.push([i, faces[i]]);
    // A changed property can replace a help function without changing
    // its visible bounds. Preserve the row identity only on a clean row.
    if (hover && (hover[i] || undefined) !== (previous?.hover?.[i + scroll] || undefined))
      patch.hoverChanges.push([i, hover[i]]);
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

export function applyPatch(lines, {scroll, changes, length, faceChanges, hoverChanges}, faces, hover) {
  patchRows(lines, scroll, length, changes);
  if (hover) {
    if (hoverChanges) patchRows(hover, scroll, length, hoverChanges);
    else hover.length = 0;
  }
  if (faceChanges) return patchRows(faces ?? [], scroll, length, faceChanges);
}

// The mode and echo lines stay fixed. Newly exposed rows have no match.
export function previousRow(i, rows, scroll) {
  if (i >= rows) return i;
  const j = i + scroll;
  return j >= 0 && j < rows ? j : -1;
}

export function layout(frame, columns, rows, previous) {
  // The host reserves one echo row. A taller minibuffer borrows whole
  // rows from the body, even when the frame has several windows.
  const height = Math.min(rows, Math.max(1, frame.echoHeight ?? 1));
  const body = rows + 1 - height;
  if (previous?.rows !== body) previous = undefined;
  const view = frame.windows ? layoutWindows(frame, columns, body, previous) :
    layoutWindow(frame, columns, body, previous?.windows ? undefined : previous);
  const prompt = frame.windows ? frame.row === frame.height : frame.row >= body;
  if (prompt) layoutPrompt(view, frame, height, previous);
  else {
    view.screen.push(visible(frame.echo, 0, columns));
    while (view.screen.length < rows + 2) view.screen.push('');
  }
  return view;
}

function layoutPrompt(view, {echo, echoFaces: faces, column}, height, previous) {
  const {columns, screen} = view;
  const lines = echo.split('\n'), starts = [];
  let point = 0, offset = 0;
  for (const [i, line] of lines.entries()) {
    starts.push(offset);
    if (offset <= column) point = i;
    for (const char of line) ++offset;
    ++offset; // newline
  }
  const first = Math.max(0, point + 1 - height);
  let run = 0;
  for (let i = first; i < first + height; ++i) {
    const raw = lines[i] ?? '', base = starts[i] ?? offset;
    const cursor = i === point ? cells(raw, column - base) : 0;
    const left = Math.max(0, cursor + 1 - columns);
    const row = screen.length;
    if (i === point) {
      view.row = row;
      view.column = cursor - left;
    }
    const runs = [], limit = (starts[i + 1] ?? offset) - 1;
    while (run < faces?.length && faces[run] < limit) {
      const end = faces[run + 1];
      if (end > base) runs.push(Math.max(0, faces[run] - base), Math.min(end, limit) - base, faces[run + 2]);
      if (end > limit) break;
      run += 3;
    }
    const offsets = runs.length ? [] : undefined;
    const text = visible(raw, left, left + columns, 8, offsets);
    screen.push(text);
    const styles = offsets && visibleFaces(runs, offsets, left, text.length, 0);
    if (styles) view.faces[row] = sameRuns(styles, previous?.faces[row]) ? previous.faces[row] : styles;
  }
}

function boundary(frame, row, side) {
  const {fringe, lines} = frame;
  if (row >= lines.length) return frame.emptyLines && side === 'left' ? '~' : '';
  if (!fringe) return '';
  const first = row === 0 && fringe.first === side;
  const last = row === lines.length - 1 && fringe.last === side;
  if (first && last && fringe.begin && fringe.end) return side === 'left' ? '[' : ']';
  if (first) return !fringe.begin ? '↑' : side === 'left' ? '┌' : '┐';
  if (last) return !fringe.end ? '↓' : side === 'left' ? '└' : '┘';
  return '';
}

function layoutWindow(frame, columns, rows, previous, active = true) {
  const {lines, faces, top, row, column, mode, region, clips, overflow, fringe, emptyLines, tabWidth = 8} = frame;
  // The host can shrink before a resized frame arrives. Leave a text cell.
  const leftMargin = Math.min(frame.leftMargin ?? 0, Math.max(0, columns - 1));
  const textColumns = Math.max(1, columns - leftMargin - (frame.rightMargin ?? 0));
  const padding = ' '.repeat(leftMargin);
  // A scrolled row can start part-way through a tab or wide glyph.
  // Lisp supplies the glyph's original column and the first visible cell.
  const cursor = row < rows ? cells(lines[row] ?? '', column, tabWidth, clips?.[row]?.[0]) : 0;
  const left = row < rows && clips?.[row] ? clips[row][1] :
    Math.max(0, cursor - (row < rows ? textColumns : columns) + 1);
  const start = row < rows ? left : 0;
  const caret = row < rows ? Math.min(textColumns - 1, Math.max(0, cursor - left)) : cursor - left;
  const point = active && !frame.cursorHidden && row < rows ? caret : -1;
  const atRight = point >= 0 && (point === textColumns - 1 || (point === textColumns - 2 &&
    cells(lines[row] ?? '', column + 1, tabWidth, clips?.[row]?.[0]) >= left + textColumns));
  // Several patches can update the row vector between paints. Align to
  // the last painted snapshot independently of any one Worker message.
  const reuse = !clips && !previous?.clips && previous?.start === start && previous.columns === columns && previous.tabWidth === tabWidth &&
    previous.leftMargin === leftMargin && previous.textColumns === textColumns && previous.rows === rows;
  const scroll = reuse ? scrollRows(previous.raw, lines, top - previous.top) : 0;
  const trim = [], styles = [];
  const screen = Array.from({length: rows}, (_, i) => {
    const j = i + scroll, runs = faces?.[i], raw = lines[i] ?? '';
    if (reuse && j >= 0 && j < previous.raw.length && lines[i] === previous.raw[j] &&
        !fringe && !previous.fringe && !emptyLines && !previous.emptyLines &&
        !!overflow?.[i] === !!previous.overflow?.[j] && sameRuns(runs, previous.rawFaces?.[j]) &&
        (i !== row || !atRight) && (j !== previous.row || !previous.atRight)) {
      if (previous.faces?.[j]) styles[i] = previous.faces[j];
      if (previous.trim[j]) trim[i] = previous.trim[j];
      return previous.screen[j];
    }
    const offsets = runs?.length ? [] : undefined;
    const [origin, first] = clips?.[i] ?? [0, start];
    // Keep at least one editable cell. Never put a truncation glyph
    // under point, or slice the UTF-16 output to drop a wide character.
    const cutLeft = first > 0 && (origin > 0 || raw.length > 0) && textColumns > 1 && (i !== row || point !== 0);
    const clipped = overflow?.[i] || cells(raw, Infinity, tabWidth, origin) > first + textColumns;
    const cutRight = clipped && textColumns > 1 + Number(cutLeft) && (i !== row || !atRight);
    const begin = first + Number(cutLeft), from = leftMargin + Number(cutLeft);
    const text = visible(raw, begin, first + textColumns - Number(cutRight), tabWidth, offsets, origin);
    let runsOnScreen = offsets && visibleFaces(runs, offsets, begin - origin, text.length, from);
    const leftMark = boundary(frame, i, 'left');
    const rightMark = leftMargin + textColumns < columns && boundary(frame, i, 'right');
    let line = padding;
    if (cutLeft) (runsOnScreen ??= []).unshift(leftMargin, leftMargin + 1, 'left-truncation');
    if (leftMark && (leftMargin || i >= lines.length)) {
      line = padding.slice(1) + leftMark;
      const index = Math.max(0, leftMargin - 1);
      (runsOnScreen ??= []).unshift(index, index + 1, 'fringe');
    }
    if (cutLeft) line += '$';
    line += text;
    if (cutLeft || clipped || rightMark)
      trim[i] = {from, end: line.length, limit: clipped ? from + cells(text) : leftMargin + textColumns};
    if (cutRight || rightMark) {
      line += ' '.repeat(leftMargin + textColumns - cells(line) - Number(cutRight));
      if (cutRight) {
        (runsOnScreen ??= []).push(line.length, line.length + 1, 'right-truncation');
        line += '$';
      }
      if (rightMark) {
        (runsOnScreen ??= []).push(line.length, line.length + 1, 'fringe');
        line += rightMark;
      }
    }
    if (runsOnScreen)
      styles[i] = sameRuns(runsOnScreen, previous?.faces?.[j]) ? previous.faces[j] : runsOnScreen;
    return line;
  });
  screen.push(visible(mode, 0, columns));
  const ranges = [];
  if (region) {
    const {fromRow, from, toRow, to} = region;
    for (let i = Math.max(0, fromRow); i <= toRow && i < rows && i < lines.length; i++) {
      const [origin, first] = clips?.[i] ?? [0, start];
      const pad = trim[i]?.from ?? leftMargin, begin = first + pad - leftMargin;
      const text = screen[i].slice(pad, trim[i]?.end);
      const a = i === fromRow ? screenOffset(lines[i], text, begin, from, tabWidth, origin) : 0;
      const b = i === toRow ? screenOffset(lines[i], text, begin, to, tabWidth, origin) : text.length;
      if (a < b) ranges[i] = [a + pad, b + pad];
    }
  }
  return {screen, ranges, faces: styles, rawFaces: faces?.slice(), row, rows,
    mode, modeColumns: cells(screen[rows]), modeFields: frame.modeFields,
    hover: frame.hover?.slice(), noHighlight: frame.noHighlight,
    trim, fringe, emptyLines, overflow, atRight, column: row < rows ? leftMargin + caret : caret,
    start, clips, raw: lines.slice(), columns, leftMargin, textColumns, top, scroll, tabWidth};
}

// Lisp supplies rectangles in cells. Compose printable strings from left
// to right, translating face and region offsets only after clipping.
function layoutWindows(frame, columns, rows, previous) {
  const screen = Array(rows + 1).fill(''), faces = [], ranges = [], windows = [];
  let row, column;
  for (const pane of [frame, ...frame.windows].sort((a, b) => a.x - b.x)) {
    const {x, y, width, height} = pane;
    const border = x + width < columns;
    const body = Math.max(1, height - 1);
    const view = layoutWindow(pane, width - Number(border), body, undefined, pane === frame);
    windows.push({x, y, width, height, columns: view.columns, rows: body, mode: pane.mode,
      modeColumns: view.modeColumns, modeFields: pane.modeFields, start: view.start, clips: view.clips,
      trim: view.trim, emptyLines: view.emptyLines, hover: view.hover, noHighlight: view.noHighlight,
      leftMargin: view.leftMargin, textColumns: view.textColumns,
      raw: view.raw, tabWidth: view.tabWidth});
    if (pane === frame) {
      row = y + view.row;
      column = x + view.column;
    }
    for (let i = 0; i < height && y + i <= rows; ++i) {
      const r = y + i, offset = screen[r].length, mode = i === body;
      const line = view.screen[i], runs = view.faces?.[i];
      screen[r] += line + ' '.repeat(view.columns - cells(line));
      if (mode) {
        (faces[r] ??= []).push(offset, screen[r].length, pane === frame ? 'mode-line' : 'mode-line-inactive');
      } else {
        if (view.ranges[i]) ranges[r] = view.ranges[i].map(index => index + offset);
        for (let j = 0; j < (runs?.length ?? 0); j += 3)
          (faces[r] ??= []).push(offset + runs[j], offset + runs[j + 1], runs[j + 2]);
      }
      if (border) {
        const edge = screen[r].length;
        (faces[r] ??= []).push(edge, edge + 1, 'vertical-border');
        screen[r] += '|';
      }
    }
  }
  if (previous?.windows) for (const [i, runs] of faces.entries())
    if (sameRuns(runs, previous.faces[i])) faces[i] = previous.faces[i];
  return {screen, ranges, faces, row, rows, column, columns, windows, scroll: 0};
}

// The display owns the input queue. Return a wakeup through the same
// queue so a timer can never reenter a VM waiting on a host operation.
export function displayTimers(send) {
  let key, echo, timer;
  function wait(ms, callback) {
    // Node and browser timers take a signed 32-bit delay. Split longer
    // waits so they cannot wrap to an immediate timeout.
    let handle;
    function arm(remaining) {
      const span = Math.min(remaining, 0x7fffffff);
      handle = setTimeout(remaining > span ? () => arm(remaining - span) : callback, span);
    }
    arm(ms);
    return () => clearTimeout(handle);
  }
  return frame => {
    timer?.();
    timer = frame?.timerDelay == null ? undefined : wait(Number(frame.timerDelay), () => send('timer', ''));
    // Idle callbacks must not restart the delay of an unfinished key.
    if (key !== frame?.keyEcho) {
      echo?.();
      key = frame?.keyEcho;
      echo = key && wait(Number(frame.echoDelay), () => send('echo-keys', key));
    }
  };
}

// Keep these together so a desktop guest can translate native events
// in its isolated script using the same keyboard rules as the canvas.
export function browserKeys() {
  // Keep modifier bits on named keys. The command reader can then prefer
  // an explicit binding to Emacs shift translation.
  function namedKey(name, ctrl, meta, shift, superKey) {
    if (/^[Ff][1-9]\d*$/u.test(name) ||
        ((ctrl || meta || shift || superKey) && /^(?:left|right|up|down|home|end|prior|next|delete)$/u.test(name)))
      return (ctrl ? 'C-' : '') + (meta ? 'M-' : '') + (shift ? 'S-' : '') +
        (superKey ? 's-' : '') + '<' + name.toLowerCase() + '>';
  }

  // Keep native clipboard and IME events intact. Alt is Emacs Meta.
  const special = new Map(Object.entries({
    Enter: 'RET', Escape: 'escape', Tab: 'TAB', Backspace: 'DEL', Delete: 'delete',
    Home: 'home', End: 'end', PageUp: 'prior', PageDown: 'next',
    ArrowUp: 'up', ArrowDown: 'down', ArrowLeft: 'left', ArrowRight: 'right',
  }));
  function browserKey(event, prefix) {
    const {key, shiftKey} = event;
    if (event.isComposing || event.keyCode === 229 || event.metaKey ||
        event.getModifierState?.('AltGraph') || (shiftKey && key === 'Tab') ||
        (event.ctrlKey && shiftKey && key.toLowerCase() === 'v')) return;
    const ctrlKey = event.ctrlKey || prefix === 'Ctrl';
    const altKey = event.altKey || prefix === 'Meta';
    const superKey = prefix === 'Super';
    if (prefix && key === 'Escape') return 'escape';
    if (ctrlKey && shiftKey && /^[a-z]$/iu.test(key))
      return (altKey ? 'C-M-S-' : 'C-S-') + (superKey ? 's-' : '') + key.toLowerCase();
    let name = special.get(key);
    const named = namedKey(name ?? key, ctrlKey, altKey, shiftKey, superKey);
    if (named) return named;
    if (!name) {
      if ([...key].length !== 1) return;
      name = ctrlKey ? key.toLowerCase() : key;
      if ((ctrlKey || superKey) && name === ' ') name = 'SPC';
    }
    return (ctrlKey ? 'C-' : '') + (altKey ? 'M-' : '') + (superKey ? 's-' : '') + name;
  }
  return {namedKey, browserKey};
}

export const {namedKey, browserKey} = browserKeys();
