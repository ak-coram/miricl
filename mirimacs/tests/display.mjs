// node mirimacs/tests/display.mjs [build/mirimacs]
// With a site, also exercise the compiled editor through the TTY adapter.
import assert from 'node:assert/strict';
import {EventEmitter} from 'node:events';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {PassThrough} from 'node:stream';
import {setImmediate} from 'node:timers/promises';
import {pathToFileURL} from 'node:url';
import {applyPatch, browserKey, cells, characterAt, layout, linePatch} from '../display.mjs';
import {terminal} from '../terminal.mjs';

const frame = {top: 0, lines: ['abc', 'a\t😀界\x1b', ''], row: 1, column: 3, mode: '*scratch*', echo: ''};
const full = layout(frame, 20, 3);
assert.equal(full.screen[1], 'a       😀界^[');
assert.equal(full.column, 10);
assert.equal(characterAt(frame.lines[1], full.column), frame.column);
assert.equal(cells('e\u0301\t👀'), 10);
const narrow = layout({...frame, column: 4}, 5, 3);
assert.equal(narrow.screen[1], '😀界');
assert.equal(narrow.column, 4);
const region = {fromRow: 0, from: 1, toRow: 1, to: 3};
const selection = layout({...frame, region}, 20, 3);
const tabs = layout({...frame, region, tabWidth: 4}, 20, 3, selection);
assert.equal(tabs.column, 6);
assert.equal(tabs.screen[1].slice(...tabs.ranges[1]), 'a   😀');
assert.equal(characterAt(tabs.raw[1], 6, tabs.tabWidth), 3);
assert.equal(selection.screen[0].slice(...selection.ranges[0]), 'bc');
assert.equal(selection.screen[1].slice(...selection.ranges[1]), 'a       😀');
const clipped = layout({...frame, region, column: 4}, 5, 3);
assert.equal(clipped.screen[1].slice(...clipped.ranges[1]), '😀');
const echo = layout({...frame, row: 4, column: 6, echo: 'abcdef'}, 4, 3);
assert.equal(echo.screen.at(-1), 'def');
assert.equal(echo.column, 3);
assert.equal(echo.screen[0], 'abc');
const edited = {...frame, lines: frame.lines.slice()};
const original = layout(edited, 20, 3);
edited.lines[1] = 'changed';
assert.equal(layout(edited, 20, 3, original).screen[1], 'changed');

const keyword = 'font-lock-keyword-face', string = 'font-lock-string-face', comment = 'font-lock-comment-face';
{
  const faces = [[0, 1, keyword, 1, 3, string], [1, 2, string, 2, 3, comment, 3, 5, keyword]];
  const colored = layout({...frame, region, faces}, 20, 3);
  assert.deepEqual(colored.faces[0], faces[0]);
  assert.deepEqual(colored.faces[1], [1, 8, string, 8, 10, comment, 10, 13, keyword]);
  assert.deepEqual(colored.ranges, selection.ranges);
  const motion = layout({...frame, column: 2, faces}, 20, 3, colored);
  assert.equal(motion.faces[1], colored.faces[1], 'Moving point rebuilt the runs on an unchanged row.');
  const narrow = layout({...frame, column: 4, faces}, 5, 3, motion);
  assert.deepEqual(narrow.faces[1], [0, 2, comment, 2, 3, keyword]);
  assert.equal(narrow.faces[0], undefined);
  const tab = layout({...frame, faces}, 6, 3);
  assert.equal(tab.screen[1], '   😀');
  assert.deepEqual(tab.faces[1], [0, 3, string, 3, 5, comment]);
  const marks = layout({...frame, lines: ['e\u0301😀xx'], row: 0, column: 0,
    faces: [[0, 2, comment, 2, 3, string, 3, 5, keyword]]}, 4, 1);
  assert.deepEqual(marks.faces[0], [0, 2, comment, 2, 4, string, 4, 5, keyword]);
  const unknown = layout({...frame, faces: [[0, 1, 'constructor', 1, 2, 'region', 2, 3, 'unknown']]}, 20, 3);
  assert.equal(unknown.faces[0], undefined);
}

// The Worker sends styling separately. Scrolling reuses runs, property
// edits can leave the text untouched, and all styles can disappear.
{
  const buffer = [];
  let sent, faces;
  const receive = (top, lines, nextFaces) => {
    const next = {top, lines, faces: nextFaces};
    const patch = linePatch(next, sent);
    faces = applyPatch(buffer, patch, faces);
    assert.deepEqual(buffer, lines);
    for (let i = 0; i < lines.length; i++) assert.deepEqual(faces?.[i] ?? [], nextFaces?.[i] ?? []);
    sent = next;
    return patch;
  };
  const a = [0, 1, keyword], b = [0, 1, comment];
  receive(0, ['a', 'b', 'c'], [a, [], b]);
  const initial = layout({...frame, lines: buffer, faces}, 20, 3);
  const down = receive(1, ['b', 'c', 'd'], [[], b.slice(), []]);
  assert.deepEqual(down.faceChanges, []);
  const repaint = receive(1, ['b', 'c', 'd'], [[], a, []]);
  assert.deepEqual(repaint.changes, []);
  assert.deepEqual(repaint.faceChanges, [[1, a]]);
  const current = layout({...frame, top: 1, lines: buffer, faces}, 20, 3, initial);
  assert.deepEqual(current.faces[1], a);
  assert.deepEqual(initial.faces[2], b);
  receive(0, ['a', 'b', 'c', 'd'], [[], a, a, []]);
  receive(0, ['a', 'b', 'c', 'd'], [[], [], a, []]);
  receive(0, ['a', 'b', 'c']);
  assert.equal(faces, undefined);
  assert.deepEqual(receive(0, ['a', 'b', 'c'], [[], [], b]).faceChanges, [[2, b]]);
}

// Patch the same mutable vector through a burst. The display has only
// painted the first frame when the last one arrives.
{
  const buffer = [];
  let sent;
  function receive(top, lines) {
    const next = {top, lines};
    const patch = linePatch(next, sent);
    applyPatch(buffer, patch);
    assert.deepEqual(buffer, lines);
    sent = next;
    return patch.changes;
  }
  const wide = frame.lines[1];
  receive(0, ['first', 'second', wide, 'fourth']);
  const previous = layout({...frame, lines: buffer, row: 2}, 12, 4);
  assert.deepEqual(receive(1, ['second', wide, 'fourth', '']), [[3, '']]);
  assert.deepEqual(receive(2, [wide, 'fourth!', '', 'sixth']), [[1, 'fourth!'], [3, 'sixth']]);
  const now = {...frame, lines: buffer, top: 2, row: 0, region};
  const painted = layout(now, 12, 4, previous);
  assert.equal(painted.scroll, 2);
  assert.deepEqual(painted.screen, layout(now, 12, 4).screen);
  assert.equal(painted.screen[0].slice(...painted.ranges[0]), '       😀界');
  const clipped = layout({...now, column: 4}, 5, 4, painted);
  assert.equal(clipped.screen[0], '😀界');
  assert.equal(clipped.scroll, 0);
  // Shrink from the top, then grow upward. No stale or missing rows
  // should survive a resize, buffer change or a nonoverlapping jump.
  assert.deepEqual(receive(4, ['', 'sixth']), []);
  assert.deepEqual(receive(3, ['fourth!', '', 'sixth']), [[0, 'fourth!']]);
  receive(2, ['other', 'buffer', 'sixth']);
  receive(0, ['']);
  receive(500, ['one', 'two', 'three']);
}
for (const [event, value] of [
  [{key: 'x', ctrlKey: true}, 'C-x'], [{key: '/', ctrlKey: true}, 'C-/'],
  [{key: 'v', altKey: true}, 'M-v'], [{key: 'ö'}, 'ö'], [{key: '😀'}, '😀'],
  [{key: 'ArrowLeft'}, 'left'], [{key: 'Enter'}, 'RET'], [{key: 'Backspace'}, 'DEL'],
  [{key: 'C', ctrlKey: true, shiftKey: true}, 'C-S-c'], [{key: 'X', ctrlKey: true, shiftKey: true}, 'C-S-x'],
  [{key: 'v', ctrlKey: true, shiftKey: true}], [{key: 'a', isComposing: true}],
  [{key: 'Tab', shiftKey: true}], [{key: '@', getModifierState: name => name === 'AltGraph'}],
]) assert.equal(browserKey(event), value);
assert.equal(browserKey({key: 'w'}, 'Ctrl'), 'C-w');
assert.equal(browserKey({key: 'v'}, 'Meta'), 'M-v');

function tty() {
  const signals = new EventEmitter(), writes = [];
  const input = Object.assign(new PassThrough(), {isRaw: false, setRawMode(raw) {this.isRaw = raw;}});
  const output = Object.assign(new EventEmitter(), {columns: 80, rows: 24, write(text) {writes.push(text);}});
  return {input, output, signals, writes};
}

// A region can interrupt one face. Never pass a face name or raw
// control character through to the terminal, even on a styled row.
{
  const {input, output, signals, writes} = tty();
  const text = {...frame, row: 0, lines: ['aa😀bb\x1b\x9b', 'still']};
  const styled = {...text, faces: [[0, 5, keyword, 5, 6, '\x1b[2J', 6, 7, comment], [0, 5, string]]};
  const active = terminal({frame: {...styled, region: {fromRow: 0, from: 2, toRow: 0, to: 3}},
    async dispatch(kind, key) {
      if (key === 'p') return {...text, faces: [[], styled.faces[1]]};
      return {...styled, column: key === 'm' ? 1 : 0};
    }}, input, output, signals);
  const paint = async key => {input.write(key); await setImmediate(); await setImmediate();};
  const initial = writes.at(-1);
  assert.match(initial, /\x1b\[(\d+)maa\x1b\[0m\x1b\[7m😀\x1b\[0m\x1b\[\1mbb\x1b\[0m\^\[/u);
  assert.ok(initial.includes('\\x9b') && !initial.includes('\x9b'));
  await paint('r');
  assert.match(writes.at(-1), /\x1b\[\d+maa😀bb\x1b\[0m/u);
  assert.doesNotMatch(writes.at(-1), /\x1b\[2J|still/u);
  await paint('m');
  assert.doesNotMatch(writes.at(-1), /aa|still/u);
  await paint('p');
  assert.ok(writes.at(-1).includes('aa😀bb^[\\x9b'));
  assert.doesNotMatch(writes.at(-1), /still/u);
  input.end();
  await active;
}

// While output is blocked, scroll twice. The status lines and the
// highlight on the retained row should survive the single eventual paint.
{
  const {input, output, signals, writes} = tty();
  output.rows = 6;
  const lines = ['one', 'two', 'three', 'four', 'five', 'six'];
  let top = 0, selected = true;
  const at = top => ({...frame, top, lines: lines.slice(top, top + output.rows - 2),
    region: selected && {fromRow: 2 - top, from: 0, toRow: 2 - top, to: lines[2].length}});
  const active = terminal({frame: at(0), async dispatch(kind, key) {
    if (kind === 'key') top += key === 'd' ? 1 : -1;
    return at(top);
  }}, input, output, signals);
  const paint = async () => {await setImmediate(); await setImmediate();};
  assert.ok(writes.at(-1).includes('\x1b[7mthree\x1b[0m'));
  output.writableNeedDrain = true;
  input.write('d');
  await paint();
  input.write('d');
  await paint();
  output.writableNeedDrain = false;
  output.emit('drain');
  const down = writes.at(-1);
  assert.ok(down.includes('\x1b[1;4r') && down.includes('\x1b[2M\x1b[r'));
  assert.ok(down.includes('five') && down.includes('six'));
  assert.doesNotMatch(down, /three|four|scratch/u);
  selected = false;
  input.write('u');
  await paint();
  const up = writes.at(-1);
  assert.ok(up.includes('\x1b[1L\x1b[r') && up.includes('two'));
  assert.ok(up.includes('three') && !up.includes('\x1b[7mthree'));
  assert.doesNotMatch(up, /four|five|scratch/u);
  selected = true;
  output.rows++;
  output.emit('resize');
  await paint();
  assert.ok(writes.at(-1).includes('\x1b[7mthree\x1b[0m'));
  input.end();
  await active;
}

for (const result of ['quit', 'signal', 'error']) {
  const {input, output, signals, writes} = tty(), events = [];
  const editor = {frame, async dispatch(kind, value, columns, rows) {
    events.push([kind, value]);
    if (kind === 'resize') {assert.equal(rows, 20); assert.equal(columns, 64);}
    if (value === 'C-c') {
      if (result === 'error') throw Error('command failed');
      if (result === 'signal') signals.emit('SIGTERM', 'SIGTERM');
      return {quit: true};
    }
    return {...frame, row: 0};
  }};
  const active = terminal(editor, input, output, signals);
  assert.ok(input.isRaw);
  input.write('\x18\x06a\r\x1b');
  input.write('[D\x1bvö\x1f\x7f\x1b[20');
  input.write('0~a\x18\x03\r\n\x1b[A');
  for (const byte of Buffer.from('界😀')) input.write(Buffer.of(byte));
  input.write('\x1b[201~');
  await setImmediate();
  await setImmediate();
  assert.ok(!writes.at(-1).includes('*scratch*'), 'Moving point repainted the mode line.');
  output.columns = 64;
  output.rows = 22;
  output.emit('resize');
  input.write('\x18\x03');
  if (result === 'error') await assert.rejects(active, /command failed/u);
  else await active;
  assert.deepEqual(events, [
    ...['C-x', 'C-f', 'a', 'RET', 'left', 'M-v', 'ö', 'C-_', 'DEL'].map(key => ['key', key]),
    ['text', 'a\x18\x03\n\x1b[A界😀'], ['resize', ''], ['key', 'C-x'], ['key', 'C-c'],
  ]);
  assert.equal(input.isRaw, false);
  assert.ok(writes.at(-1).includes('\x1b[?2004l') && writes.at(-1).includes('\x1b[?1049l'));
  assert.ok(writes.some(text => text.includes('界^[')));
}
console.log('mirimacs key translation, display, bracketed paste and TTY cleanup passed.');

if (process.argv[2]) {
  const site = path.resolve(process.argv[2]);
  const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
  const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-tty-'));
  try {
    const file = path.join(directory, 'note.txt');
    await writeFile(file, 'original');
    const editor = await openEditor({target: 'node', image: path.join(site, 'mirimacs-node.wasm'),
      columns: 80, rows: 22, directory});
    const {input, output, signals} = tty();
    try {
      const active = terminal(editor, input, output, signals);
      input.write('\x18\x06note.txt\r');
      input.write('x\x1f\x1b[200~😀界\x1b[201~\x18\x13');
      input.end('\x18b*scratch*\r\x18\x06\x07\x18\x06note.txt\r\x18\x03');
      await active;
      assert.equal(input.isRaw, false);
      assert.equal(await readFile(file, 'utf8'), '😀界original');
    } finally {await editor.close();}
  } finally {await rm(directory, {recursive: true, force: true});}
  console.log('mirimacs Node application passed through the TTY adapter.');
}
