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
import {applyPatch, browserKey, bufferTarget, cells, characterAt, faceColor, layout, linePatch, mouseTarget,
  startDrag, startWindowDrag, windowTarget} from '../display.mjs';
import {terminal} from '../terminal.mjs';

{
  const clips = [[1, 3], [1, 3], [0, 0]];
  const shifted = layout({lines: ['\tb', '界bc', 'plain'], clips, top: 0, row: 0, column: 1,
    mode: '', echo: '', region: {fromRow: 0, from: 0, toRow: 0, to: 1},
    faces: [[1, 2, 'error']]}, 10, 3);
  assert.deepEqual(shifted.screen.slice(0, 3), ['$    b', '$c', 'plain']);
  assert.equal(shifted.column, 5);
  assert.deepEqual(shifted.ranges[0], [1, 5]);
  assert.deepEqual(shifted.faces[0].slice(-3), [5, 6, 'error']);
  assert.equal(mouseTarget(shifted, 0, 0), undefined);
  const hits = [];
  startDrag(mouseTarget(shifted, 5, 0), (...args) => hits.push(args))(5, 0, true);
  assert.deepEqual(hits, [['down-mouse-1', '0,1,0'], ['point', '0,1,0']]);
}

const frame = {top: 0, lines: ['abc', 'a\t😀界\x1b', ''], row: 1, column: 3, mode: '*scratch*', echo: ''};
{
  // A change in the pointer or help inside one mouse-face must leave
  // the highlight intact. The second cell of a wide glyph still owns it.
  const hover = [[0, 1, false, 'hand', false, 1, 2, false, false, true],
    [1, 2, 1, 'hourglass', false, 2, 3, 1, false, true, 3, 4, 3, 'text', false]];
  const view = layout({...frame, hover, leftMargin: 2}, 20, 3);
  assert.equal(bufferTarget(view, 1, 0), undefined);
  assert.equal(bufferTarget(view, 2.9, 0).cursor, 'pointer');
  assert.equal(bufferTarget(view, 3.9, 0).help, '0,1,0');
  assert.equal(bufferTarget(view, 4, 0), undefined);
  const tab = bufferTarget(view, 8, 1), emoji = bufferTarget(view, 11.9, 1);
  assert.equal(tab.cursor, 'wait');
  assert.equal(emoji.cursor, 'pointer');
  assert.equal(emoji.help, '1,2,0');
  assert.deepEqual(tab.highlight, {row: 1, left: 3, width: 9});
  assert.deepEqual(emoji.highlight, tab.highlight);
  const explicit = bufferTarget(view, 12, 1);
  assert.equal(explicit.cursor, 'text');
  assert.equal(explicit.highlight.width, 2);
  const off = layout({...frame, hover, noHighlight: true}, 20, 3);
  assert.equal(bufferTarget(off, 8, 1).highlight, undefined);
  assert.equal(bufferTarget(off, 8, 1).help, '1,2,0');
  const split = layout({...frame, x: 0, y: 0, width: 4, height: 4, row: 0, column: 0,
    windows: [{...frame, x: 4, y: 0, width: 6, height: 4, lines: ['\tabc'], row: 0, column: 1,
      clips: [[1, 3]], hover: [[0, 4, 0, false, true]]}]}, 10, 3);
  assert.equal(bufferTarget(split, 4, 0), undefined);
  assert.equal(bufferTarget(split, 9, 0), undefined);
  assert.equal(bufferTarget(split, 8, 0).help, '0,0,4');
  assert.deepEqual(bufferTarget(split, 8, 0).highlight, {row: 0, left: 5, width: 4});
}
const full = layout(frame, 20, 3);
assert.equal(full.screen[1], 'a       😀界^[');
assert.equal(full.column, 10);
assert.equal(characterAt(frame.lines[1], full.column), frame.column);
assert.equal(cells('e\u0301\t👀'), 10);
const narrow = layout({...frame, column: 4}, 6, 3);
assert.equal(narrow.screen[1], '$😀界');
assert.equal(narrow.column, 5);
const region = {fromRow: 0, from: 1, toRow: 1, to: 3};
const selection = layout({...frame, region}, 20, 3);
{
  const padded = layout({...frame, region, leftMargin: 2, rightMargin: 3,
    faces: [[0, 3, 'font-lock-keyword-face']]}, 20, 3, selection);
  assert.equal(padded.screen[0], '  abc');
  assert.equal(padded.column, full.column + 2);
  assert.equal(padded.screen[1].slice(...padded.ranges[1]), 'a       😀');
  assert.deepEqual(padded.faces[0], [2, 5, 'font-lock-keyword-face']);
  const events = [];
  const send = (...args) => events.push(args);
  assert.equal(mouseTarget(padded, 1, 0), undefined);
  assert.equal(mouseTarget(padded, 17, 0), undefined);
  startDrag(mouseTarget(padded, 2, 0), send)(5, 0, true);
  assert.deepEqual(events, [['down-mouse-1', '0,0,0'], ['drag-mouse-1', '0,0,0;0,3,0']]);
  assert.equal(layout(frame, 20, 3, padded).screen[0], 'abc');
}
const tabs = layout({...frame, region, tabWidth: 4}, 20, 3, selection);
assert.equal(tabs.column, 6);
assert.equal(tabs.screen[1].slice(...tabs.ranges[1]), 'a   😀');
assert.equal(characterAt(tabs.raw[1], 6, tabs.tabWidth), 3);
assert.equal(selection.screen[0].slice(...selection.ranges[0]), 'bc');
assert.equal(selection.screen[1].slice(...selection.ranges[1]), 'a       😀');
const clipped = layout({...frame, region, column: 4}, 6, 3);
assert.equal(clipped.screen[1].slice(...clipped.ranges[1]), '😀');
const echo = layout({...frame, row: 4, column: 6, echo: 'abcdef'}, 4, 3);
assert.equal(echo.screen.at(-1), 'def');
assert.equal(echo.column, 3);
assert.equal(echo.screen[0], 'abc');
{
  const selected = [false, '#887766'];
  const menu = {...frame, row: 3, column: 7, echoHeight: 3,
    echo: '2 M-x 界 \n😀one\ntwo\n', echoFaces: [0, 1, 'shadow', 9, 13, selected]};
  const view = layout(menu, 12, 4, selection);
  assert.deepEqual(view.screen.slice(2), ['*scratch*', '2 M-x 界 ', '😀one', 'two']);
  assert.deepEqual([view.row, view.column], [3, 8]);
  assert.deepEqual(view.faces[3], [0, 1, 'shadow']);
  assert.deepEqual(view.faces[4], [0, 5, selected]);
  assert.equal(mouseTarget(view, 0, 3), undefined);
  const kept = layout({...frame, echo: 'Quit', echoHeight: 3}, 12, 4, view);
  assert.deepEqual(kept.screen.slice(2), ['*scratch*', 'Quit', '', '']);
  assert.deepEqual(layout(frame, 12, 4, view).screen, layout(frame, 12, 4).screen);
  const scrolled = layout({...menu, column: 16}, 4, 2);
  assert.deepEqual(scrolled.screen.slice(-2), ['😀on', 'two']);
  assert.deepEqual([scrolled.row, scrolled.column], [3, 2]);
  const clipped = layout({...menu, echo: 'ab界c\n\x1b[2J', column: 4, echoFaces: [1, 7, 'error']}, 4, 3);
  assert.deepEqual(clipped.screen.slice(-3), ['界c', '^[[2', '']);
  assert.deepEqual(clipped.faces[2], [0, 2, 'error']);
  assert.deepEqual(clipped.faces[3], [0, 3, 'error']);
}
{
  const split = {...frame, x: 8, y: 0, width: 10, height: 3, column: 1, row: 0,
    lines: ['right'], faces: [[0, 5, 'font-lock-keyword-face']], region: {fromRow: 0, toRow: 0, from: 0, to: 5},
    windows: [{...frame, x: 0, y: 0, width: 8, height: 3, column: 0, row: 0, lines: ['界'],
      modeFields: [[1, 4]]}]};
  const view = layout(split, 18, 2);
  assert.equal(view.screen[0], '界     |right     ');
  assert.equal(view.column, 9);
  assert.equal(view.screen[0].slice(...view.ranges[0]), 'right');
  const at = view.faces[0].indexOf('font-lock-keyword-face');
  assert.equal(view.screen[0].slice(...view.faces[0].slice(at - 2, at)), 'right');
  assert.ok(view.faces[2].includes('mode-line-inactive') && view.faces[2].includes('mode-line'));
  const prompt = layout({...split, row: 3, column: 14, echo: 'Find file: abc'}, 18, 2);
  assert.equal(prompt.screen[3], 'Find file: abc');
  assert.equal(prompt.row, 3);
  assert.equal(prompt.column, 14);
  const menu = layout({...split, row: 3, column: 3, echoHeight: 2, echo: 'Go: \nCandidate'}, 18, 3);
  assert.deepEqual(menu.screen.slice(3), ['Go: ', 'Candidate']);
  assert.deepEqual([menu.row, menu.column], [3, 3]);
  assert.equal(windowTarget(prompt, 7, 0), undefined);
  assert.equal(windowTarget(view, 8, 0), undefined);
  assert.deepEqual(windowTarget(view, 2, 2).highlight, {left: 1, width: 3, row: 2});
  assert.equal(windowTarget(view, 10, 2).help, '2,2,8');
  const events = [], send = (...args) => events.push(args);
  const drag = startWindowDrag(windowTarget(view, 7.8, 1), send, 'mouse-1');
  drag(8.7, 1);
  drag(8.1, 0);
  drag(7.7, 0, true);
  assert.deepEqual(events, [['window-width', '0,0,9'], ['window-width', '0,0,8']]);
  const click = startWindowDrag(windowTarget(view, 10, 2), send, 'mouse-3');
  click(10, 2, true);
  assert.deepEqual(events.at(-1), ['window-click', '10,2,2,mouse-3']);
}
{
  // An edit beyond a full-width patch changes only the indicator.
  const exact = {...frame, lines: ['abcd', 'x界界', 'x\ty'], row: 0, column: 0,
    leftMargin: 1, rightMargin: 1, region: {fromRow: 0, from: 0, toRow: 1, to: 3}};
  const first = layout(exact, 6, 3);
  assert.equal(first.screen[0], ' abcd');
  const cut = layout({...exact, overflow: [true]}, 6, 3, first);
  assert.deepEqual(cut.screen.slice(0, 3), [' abc$', ' x界$', ' x  $']);
  assert.equal(cut.screen[0].slice(...cut.ranges[0]), 'abc');
  assert.equal(cut.screen[1].slice(...cut.ranges[1]), 'x界');
  assert.equal(mouseTarget(cut, 4, 0), undefined);
  assert.equal(mouseTarget(cut, 3, 2), undefined);
  assert.deepEqual(cut.raw, exact.lines);
  assert.equal(layout(exact, 6, 3, cut).screen[0], first.screen[0]);
  assert.equal(layout({...exact, overflow: [true], column: 3}, 6, 3, cut).screen[0], ' abcd');
  assert.equal(layout({...frame, row: 0, column: 0}, 1, 3).screen[0], 'a');
  const marked = {...exact, fringe: {first: 'left', last: 'right', begin: true, end: true},
    lines: ['abc', 'xyz'], emptyLines: true};
  const view = layout(marked, 6, 4);
  assert.deepEqual(view.screen.slice(0, 4), ['┌abc', ' xyz ┘', '~', '~']);
  const scrolled = layout({...marked, top: 1, fringe: {first: 'right', last: 'left'}}, 6, 4, view);
  assert.deepEqual(scrolled.screen.slice(0, 2), [' abc ↑', '↓xyz']);
  assert.equal(layout(exact, 6, 4, scrolled).screen[3].trim(), '');
  const mode = layout({...frame, mode: '--  界abc', modeFields: [[1, 2], [4, 7]]}, 20, 3);
  assert.equal(windowTarget(mode, 0, 3).highlight, undefined);
  assert.equal(windowTarget(mode, 1, 3).highlight.width, 1);
  assert.deepEqual(windowTarget(mode, 5, 3).highlight, {left: 4, width: 4, row: 3});
  assert.equal(windowTarget(mode, 5, 3).help, '3,4,0');
  assert.equal(windowTarget(mode, 8, 3).highlight, undefined);
  assert.equal(windowTarget(mode, 9, 3).highlight, undefined);
  const quiet = windowTarget({...mode, noHighlight: true}, 5, 3);
  assert.equal(quiet.highlight, undefined);
  assert.equal(quiet.help, '3,4,0');
  // Point can suppress the truncation sign, leaving a blank cell where
  // a wide glyph would not fit. Only painted glyphs have mouse actions.
  const narrow = layout({...frame, mode: '--  a界', modeFields: [[4, 6]], lines: ['abcde界'],
    row: 0, column: 5, hover: [[0, 6, 0, false, true]]}, 6, 1);
  assert.equal(bufferTarget(narrow, 4, 0).highlight.width, 5);
  assert.equal(bufferTarget(narrow, 5, 0), undefined);
  assert.equal(windowTarget(narrow, 4, 1).highlight.width, 1);
  const blank = windowTarget(narrow, 5, 1);
  assert.equal(blank.highlight, undefined);
  assert.ok(blank.index >= narrow.modeFields[0][1]);
}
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
  const narrow = layout({...frame, column: 4, faces}, 6, 3, motion);
  assert.deepEqual(narrow.faces[1].slice(-6), [1, 3, comment, 3, 4, keyword]);
  assert.ok(!narrow.faces[0].includes(keyword));
  const tab = layout({...frame, faces}, 6, 3);
  assert.equal(tab.screen[1], '$  😀');
  assert.deepEqual(tab.faces[1].slice(-6), [1, 3, string, 3, 5, comment]);
  const marks = layout({...frame, lines: ['e\u0301😀xx'], row: 0, column: 0,
    faces: [[0, 2, comment, 2, 3, string, 3, 5, keyword]]}, 4, 1);
  assert.deepEqual(marks.faces[0].slice(0, 6), [0, 2, comment, 2, 4, string]);
  assert.equal(marks.screen[0], 'e\u0301😀$');
  const unknown = layout({...frame, faces: [[0, 1, 'constructor', 1, 2, 'region', 2, 3, 'unknown']]}, 20, 3);
  assert.equal(unknown.faces[0], undefined);
  const resolved = layout({...frame, faces: [[0, 1, 0, 1, 2, '#ff0000', 2, 3, '#00ff00;']]}, 20, 3);
  assert.deepEqual(resolved.faces[0], [0, 1, 0, 1, 2, '#ff0000']);
  assert.equal(faceColor(0), 30);
  assert.equal(faceColor(7), 37);
  assert.equal(faceColor('1;31'), undefined);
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

// A point-only patch keeps the pending help. Property edits can replace
// a help function even when the characters and hit boundaries match.
{
  const lines = [], hover = [], hit = [0, 1, 0, false, true];
  const first = {lines: ['a', 'b', 'c'], hover: [false, hit, false], top: 0};
  const receive = (next, previous) => applyPatch(lines, linePatch(next, previous), undefined, hover);
  assert.deepEqual(linePatch(first).hoverChanges, [[1, hit]]);
  receive(first);
  receive({...first, column: 1}, first);
  assert.equal(hover[1], hit);
  const second = {lines: ['b', 'c', 'd'], hover: [hit, false, false], top: 1};
  receive(second, first);
  assert.equal(hover[0], hit);
  const edit = {...second, hover: [hit.slice(), false, false]};
  receive(edit, second);
  assert.notEqual(hover[0], hit);
  receive({...edit, hover: undefined}, edit);
  assert.equal(hover[0], undefined);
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
  const previous = layout({...frame, lines: buffer, row: 2}, 13, 4);
  assert.deepEqual(receive(1, ['second', wide, 'fourth', '']), [[3, '']]);
  assert.deepEqual(receive(2, [wide, 'fourth!', '', 'sixth']), [[1, 'fourth!'], [3, 'sixth']]);
  const now = {...frame, lines: buffer, top: 2, row: 0, region};
  const painted = layout(now, 13, 4, previous);
  assert.equal(painted.scroll, 2);
  assert.deepEqual(painted.screen, layout(now, 13, 4).screen);
  assert.equal(painted.screen[0].slice(...painted.ranges[0]), '       😀界');
  const clipped = layout({...now, column: 4}, 6, 4, painted);
  assert.equal(clipped.screen[0], '$😀界');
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
  [{key: 'F3'}, '<f3>'], [{key: 'F4'}, '<f4>'], [{key: 'F12', shiftKey: true}, 'S-<f12>'],
  [{key: 'F4', ctrlKey: true, altKey: true, shiftKey: true}, 'C-M-S-<f4>'],
  [{key: 'F4', metaKey: true}], [{key: 'F3', isComposing: true}],
  [{key: 'ArrowLeft', shiftKey: true}, 'S-<left>'], [{key: 'ArrowRight', ctrlKey: true, shiftKey: true}, 'C-S-<right>'],
  [{key: 'ArrowUp', ctrlKey: true}, 'C-<up>'], [{key: 'PageDown', shiftKey: true}, 'S-<next>'],
  [{key: 'End', shiftKey: true}, 'S-<end>'], [{key: 'F', ctrlKey: true, shiftKey: true}, 'C-S-f'],
  [{key: 'ArrowLeft'}, 'left'], [{key: 'Enter'}, 'RET'], [{key: 'Backspace'}, 'DEL'],
  [{key: 'Backspace', altKey: true}, 'M-DEL'],
  [{key: 'C', ctrlKey: true, shiftKey: true}, 'C-S-c'], [{key: 'X', ctrlKey: true, shiftKey: true}, 'C-S-x'],
  [{key: 'v', ctrlKey: true, shiftKey: true}], [{key: 'a', isComposing: true}],
  [{key: 'Tab', shiftKey: true}], [{key: '@', getModifierState: name => name === 'AltGraph'}],
]) assert.equal(browserKey(event), value);
assert.equal(browserKey({key: 'F3'}, 'Ctrl'), 'C-<f3>');
assert.equal(browserKey({key: 'w'}, 'Ctrl'), 'C-w');
assert.equal(browserKey({key: 'v'}, 'Meta'), 'M-v');
assert.equal(browserKey({key: 'v'}, 'Super'), 's-v');
assert.equal(browserKey({key: 'ArrowLeft'}, 'Super'), 's-<left>');
assert.equal(browserKey({key: ' '}, 'Super'), 's-SPC');
assert.equal(browserKey({key: 'Escape'}, 'Super'), 'escape');
assert.equal(browserKey({key: 'Tab'}, 'Meta'), 'M-TAB');

function tty() {
  const signals = new EventEmitter(), writes = [];
  const input = Object.assign(new PassThrough(), {isRaw: false, setRawMode(raw) {this.isRaw = raw;}});
  const output = Object.assign(new EventEmitter(), {columns: 80, rows: 24, write(text) {writes.push(text);}});
  return {input, output, signals, writes};
}

// The quit character interrupts a busy command but remains an ordinary
// key at a prompt.  Quoted paste data must never interrupt a command.
for (const [quit, key] of [['\x07', 'C-g'], ['\x1d', 'C-]']]) {
  const {input, output, signals} = tty(), events = [];
  const entered = Promise.withResolvers(), release = Promise.withResolvers();
  let busy = false;
  const active = terminal({frame,
    interrupt(code) {
      if (!busy || code !== quit.charCodeAt(0)) return false;
      busy = false;
      release.resolve();
      return true;
    },
    async dispatch(kind, value) {
      events.push([kind, value]);
      if (value === 'x') {
        busy = true;
        entered.resolve();
        await release.promise;
      }
      return frame;
    },
  }, input, output, signals);
  input.write('x');
  await entered.promise;
  input.write('\x1b[200~' + quit + '\x1b[201~');
  assert.ok(busy, 'Bracketed paste interrupted the command');
  input.write(quit);
  assert.ok(!busy, 'The terminal queued ' + key + ' behind the command it should quit');
  input.end('y' + quit);
  await active;
  assert.deepEqual(events, [['key', 'x'], ['text', quit], ['key', 'y'], ['key', key]]);
}

// Readline reports SS3 and CSI function and motion keys with normalized modifiers.
{
  const {input, output, signals} = tty(), events = [];
  const active = terminal({frame, async dispatch(kind, value) {
    events.push([kind, value]);
    return frame;
  }}, input, output, signals);
  input.write('\x1bOQ\x1bO');
  input.write('R\x1bOS\x1b[24~\x1b[1;5R\x1b[1;2S\x1b[1;8S');
  input.end('\x1b[1;2D\x1b[1;6C\x1b[1;4B\x1b[1;6H\x1b[5;2~\x1b[1;3C');
  await active;
  assert.deepEqual(events, ['<f2>', '<f3>', '<f4>', '<f12>', 'C-<f3>', 'S-<f4>', 'C-M-S-<f4>',
    'S-<left>', 'C-S-<right>', 'M-S-<down>', 'C-S-<home>', 'S-<prior>', 'M-<right>']
    .map(key => ['key', key]));
}

// The display reports the prefix after the requested pause. The editor
// decides if it still applies and what text to show.
{
  const {input, output, signals} = tty();
  const events = [];
  const active = terminal({frame, async dispatch(kind, key) {
    events.push([kind, key]);
    if (key === 'C-c') return {...frame, keyEcho: 'C-c ', echoDelay: 1n << 54n};
    return kind === 'key' ? {...frame, keyEcho: 'C-x ', echoDelay: 1} : {...frame, quit: true};
  }}, input, output, signals);
  input.write('\x03\x18');
  await active;
  assert.deepEqual(events, [['key', 'C-c'], ['key', 'C-x'], ['echo-keys', 'C-x ']]);
}

// A timer wakeup goes through the same queue as keys. An idle redraw
// must preserve the foreground and background of a matching delimiter.
{
  const {input, output, signals, writes} = tty(), events = [];
  const initial = {...frame, timerDelay: 0, lines: ['()'], faces: [[0, 1, [1, 6], 1, 2, [false, 0]]]};
  await terminal({frame: initial, async dispatch(kind) {
    events.push(kind);
    return {...frame, quit: true};
  }}, input, output, signals);
  assert.deepEqual(events, ['timer']);
  assert.match(writes.join(''), /\x1b\[31;46m\(\x1b\[0m\x1b\[40m\)/u);
}

// A child's output wakes an idle editor and waits behind a running
// command. No extra key or periodic timer should be needed.
{
  const {input, output, signals} = tty(), vm = {}, events = [];
  const start = Promise.withResolvers(), release = Promise.withResolvers();
  const active = terminal({vm, frame, async dispatch(kind) {
    events.push(kind);
    if (kind === 'key') {
      start.resolve();
      await release.promise;
      return frame;
    }
    return {quit: true};
  }}, input, output, signals);
  input.write('x');
  await start.promise;
  vm.onProcessReady();
  await setImmediate();
  assert.deepEqual(events, ['key']);
  release.resolve();
  await active;
  assert.deepEqual(events, ['key', 'timer']);
  assert.equal(vm.onProcessReady, undefined);
}

// Changing cursor visibility alone must reach the terminal. Keep it
// hidden across later repaints until the selected window requests it.
{
  const {input, output, signals, writes} = tty();
  const active = terminal({frame, async dispatch(kind, key) {
    return {...frame, cursorHidden: key !== 's', echo: key === 'h' ? '' : 'Updated'};
  }}, input, output, signals);
  const paint = async key => {input.write(key); await setImmediate(); await setImmediate();};
  await paint('h');
  assert.ok(writes.at(-1).includes('\x1b[?25l') && !writes.at(-1).includes('\x1b[?25h'));
  await paint('u');
  assert.ok(writes.at(-1).includes('Updated') && !writes.at(-1).includes('\x1b[?25h'));
  await paint('s');
  assert.ok(writes.at(-1).endsWith('\x1b[?25h'));
  input.end();
  await active;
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
      return {...styled, column: key === 'm' ? 1 : 0, redraw: key === 'd'};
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
  // A later cursor move can coalesce with a requested full repaint.
  await paint('dm');
  assert.match(writes.at(-1), /\x1b\[2J.*still/u);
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

const basic = (button, x, y) => '\x1b[M' + String.fromCharCode(button + 32, x + 32, y + 32);

// SGR reports can share a read with keys or span any number of reads.
// Drag backwards out of an inactive window, across a tab and a wide glyph.
{
  const {input, output, signals} = tty(), events = [];
  output.columns = 26;
  output.rows = 8;
  const split = {...frame, x: 0, y: 0, width: 9, height: 7, column: 0, row: 0, windows: [
    {...frame, x: 9, y: 0, width: 17, height: 3, column: 0, row: 0, lines: ['right']},
    {...frame, x: 9, y: 3, width: 17, height: 4, tabWidth: 4, lines: ['ab\t😀z', 'second']},
  ]};
  const active = terminal({frame: split, async dispatch(kind, value) {
    events.push([kind, value]);
    return split;
  }}, input, output, signals);
  input.write('a\x1b[<0;12;1M\x1b[<0;12;1m\x1b[D');
  for (const byte of Buffer.from('\x1b[<0;16;4M\x1b[<32;14;4M')) input.write(Buffer.of(byte));
  await setImmediate();
  assert.deepEqual(events, [
    ['key', 'a'], ['down-mouse-1', '0,2,9'], ['point', '0,2,9'], ['key', 'left'],
    ['down-mouse-1', '3,4,9'], ['mouse-movement', '3,4,9;3,3,9'],
  ]);
  events.length = 0;
  input.write('\x1b[<32;14;4M\x1b[<32;3;3M\x1b[<0;3;3m');
  input.write('\x1b[<64;5;1M\x1b[<65;5;1M');
  input.write('\x1b[<2;12;1M\x1b[<2;12;1m');
  input.write('\x1b[<0;12;8M\x1b[<0;12;8m\x1b[<0;12;8M\x1b[<0;13;8m');
  // Distinguish clicks from drags, even when motion finishes back at
  // the original divider or only the release changes coordinates.
  input.write('\x1b[<0;9;1M\x1b[<0;9;1m\x1b[<0;12;3M\x1b[<0;12;3m\x1b[<4;2;1M\x1b[<4;2;1m');
  input.write('\x1b[<0;9;1M\x1b[<32;13;');
  input.write('6M\x1b[<32;13;4M\x1b[<0;9;1m\x1b[<0;12;3M\x1b[<0;2;4m');
  input.write('\x1b[<17;20;7M\x1b[<17;20;7m');
  input.write(basic(17, 12, 3) + basic(19, 12, 3));
  input.write('\x1b[<0;9;1M');
  output.emit('resize');
  input.write('\x1b[<0;11;1m');
  input.write('\x1b[<0;0;1M\x1b[<0;;1M\x1b[<64;1;1;2M\x1b[<65;99999999999999999999;1M\x1b[<0;1\x1b[C');
  input.end('\x1b[200~\x1b[<0;2;1M\x1b[<0;2;1m\x1b[201~b');
  await active;
  assert.deepEqual(events, [
    ['mouse-movement', '3,4,9;3,0,9'], ['drag-mouse-1', '3,4,9;3,0,9'],
    ['wheel', '-1'], ['wheel', '1'], ['mouse-3', '0,2,9'], ['echo-area', ''],
    ['window-click', '8,0,0,mouse-1'], ['window-click', '11,2,2,mouse-1'],
    ['window-width', '0,0,13'], ['window-width', '0,0,9'], ['window-height', '9,0,4'],
    ['window-click', '19,6,9,C-mouse-2'], ['window-click', '11,2,2,C-mouse-2'],
    ['resize', ''], ['key', 'right'],
    ['text', '\x1b[<0;2;1M\x1b[<0;2;1m'], ['key', 'b'],
  ]);
}

// While a prompt is active the same cells belong to the minibuffer.
{
  const {input, output, signals} = tty(), events = [];
  output.columns = 300;
  const prompt = {...frame, row: output.rows - 1, column: 11, echo: 'Find file: '};
  const active = terminal({frame: prompt, async dispatch(kind, value) {
    events.push([kind, value]);
    return prompt;
  }}, input, output, signals);
  input.write('\x1b' + basic(0, 1, 1) + basic(32, 3, 1) + basic(3, 3, 1));
  input.write(basic(2, 1, 1) + basic(3, 1, 1));
  input.end('\x1b[<0;11;24M\x1b[<0;11;24m\x1b[<0;245;1M\x1b[<0;245;1m');
  await active;
  assert.deepEqual(events, [
    ['key', 'escape'], ['down-mouse-1', '0,0,0'], ['mouse-movement', '0,0,0;0,2,0'],
    ['drag-mouse-1', '0,0,0;0,2,0'], ['mouse-3', '0,0,0'],
    ['down-mouse-1', '0,3,0'], ['point', '0,3,0'],
  ]);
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
  for (const mode of [1049, 2004, 1002, 1006]) {
    assert.ok(writes[0].includes('\x1b[?' + mode + 'h'));
    assert.ok(writes.at(-1).includes('\x1b[?' + mode + 'l'));
  }
  assert.ok(writes.some(text => text.includes('界^[')));
}
console.log('mirimacs key translation, display, terminal mouse, bracketed paste and TTY cleanup passed.');

if (process.argv[2]) {
  const site = path.resolve(process.argv[2]);
  const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
  const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-tty-'));
  try {
    const file = path.join(directory, 'note.txt');
    await writeFile(file, 'prefixoriginal');
    const editor = await openEditor({target: 'node', image: path.join(site, 'mirimacs-node.wasm'),
      columns: 80, rows: 22, directory, file: 'note.txt'});
    const {input, output, signals} = tty();
    try {
      const active = terminal(editor, input, output, signals);
      // Select "prefix" backwards and kill it with C-w before editing.
      input.write('\x1b[<0;7;1M\x1b[<32;1;1M\x1b[<0;1;1m\x17');
      input.write('x\x1f\x1b[200~😀界\x1b[201~\x18\x13');
      input.end('\x18b*scratch*\r\x18\x06\x07\x18\x06note.txt\r\x18\x03');
      await active;
      assert.equal(input.isRaw, false);
      assert.equal(await readFile(file, 'utf8'), '😀界original');
    } finally {await editor.close();}
  } finally {await rm(directory, {recursive: true, force: true});}
  console.log('mirimacs Node application passed through the TTY adapter.');
}
