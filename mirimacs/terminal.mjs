import {constants} from 'node:os';
import {emitKeypressEvents} from 'node:readline';
import {faceColor, layout, mouseTarget, namedKey, previousRow, displayTimers,
  startDrag, startWindowDrag, windowTarget} from './display.mjs';

// Request SGR coordinates and motion only while a button is held.
const enter = '\x1b[?1049h\x1b[?2004h\x1b[?1006h\x1b[?1002h\x1b[?7l';
const leave = '\x1b[0m\x1b[?25h\x1b[?7h\x1b[?1002l\x1b[?1006l\x1b[?2004l\x1b[?1049l';
const move = (y, x = 0) => '\x1b[' + (y + 1) + ';' + (x + 1) + 'H';
const names = new Map(Object.entries({
  backspace: 'DEL', tab: 'TAB', return: 'RET', enter: 'RET', pageup: 'prior', pagedown: 'next',
}));

function decode(send, mouse, interrupt) {
  let paste, fields, basic;
  return (_, key) => {
    const {name, sequence, meta, ctrl, code} = key;
    if (paste !== undefined) {
      if (name !== 'paste-end') {
        paste += sequence;
        return;
      }
      // Readline can include a trailing literal ESC with the end sequence.
      paste += sequence.slice(0, -'\x1b[201~'.length);
      send('text', paste.replace(/\r\n?/gu, '\n'));
      paste = undefined;
      return;
    }
    // Readline delivers the mouse prefix as one keypress, then the
    // parameters individually. Accumulate only the three fields across
    // reads, keeping the Escape key if it preceded the report.
    if (code === '[<' || code === '[M') {
      if (sequence.startsWith('\x1b\x1b')) send('key', 'escape');
      basic = code === '[M';
      fields = basic ? [] : [undefined];
      return;
    }
    if (fields) {
      let release;
      if (basic) {
        // Emulators ignoring 1006 can still send CSI M and three
        // characters offset by 32. Button 3 means release.
        if (sequence.length === 1 && sequence.charCodeAt(0) >= 32) {
          fields.push(sequence === '\ufffd' ? NaN : sequence.charCodeAt(0) - 32);
          if (fields.length < 3) return;
          // A basic release can retain Shift, Meta or Control. The
          // original press already captured the button and modifiers.
          release = (fields[0] & ~(4 | 8 | 16)) === 3;
          if (release) fields[0] = 3;
        }
      } else if (/^\d$/u.test(sequence)) {
        fields[fields.length - 1] = (fields.at(-1) ?? 0) * 10 + Number(sequence);
        return;
      } else if (sequence === ';' && fields.length < 3) {fields.push(undefined); return;}
      else if (/^[\x20-\x3f]$/u.test(sequence)) {fields[0] = NaN; return;}
      else if (sequence === 'M' || sequence === 'm') release = sequence === 'm';
      const [button, x, y] = fields;
      fields = undefined;
      if (release !== undefined) {
        if (Number.isSafeInteger(button) && Number.isSafeInteger(x) && Number.isSafeInteger(y) && x && y)
          mouse(button, x - 1, y - 1, release);
        return;
      }
    }
    if (name === 'paste-start') {paste = ''; return;}
    if (name === 'paste-end' || name === 'undefined') return;
    // Lisp can change the quit character during a running command. Ask
    // before normalizing the key, keeping paste and mouse reports literal.
    if (sequence.length === 1 && interrupt(sequence.charCodeAt(0))) return;
    if (name === 'escape') {send('key', 'escape'); return;}
    let value = names.get(name) ?? (code ? name : sequence.slice(meta ? 1 : 0));
    const named = namedKey(value, ctrl, meta, key.shift);
    if (named) {send('key', named); return;}
    const control = value?.charCodeAt(0);
    if (control < 32)
      value = 'C-' + (control === 0 ? 'SPC' : String.fromCharCode(control ^ 64).toLowerCase());
    else if (ctrl) value = 'C-' + value;
    if (value) send('key', (meta ? 'M-' : '') + value);
  };
}

export function geometry(output) {
  return {columns: output.columns || 80, rows: Math.max(1, (output.rows || 24) - 2)};
}

// Region overrides the foreground. Color the sections on either side
// independently so a run crossing the selection resumes after it.
function colored(line, faces, start, end) {
  if (!faces) return line.slice(start, end);
  let text = '';
  for (let i = 0; i < faces.length && faces[i] < end; i += 3) {
    const a = Math.max(start, faces[i]), b = Math.min(end, faces[i + 1]);
    if (a >= b) continue;
    const style = faces[i + 2];
    const [fg, bg] = Array.isArray(style) ? style : [style];
    const code = faceColor(fg), fill = Number.isInteger(bg) ? 40 + bg : undefined;
    if (code === undefined && fill === undefined) continue;
    const sgr = code === undefined ? fill : fill === undefined ? code : code + ';' + fill;
    text += line.slice(start, a) + '\x1b[' + sgr + 'm' + line.slice(a, b) + '\x1b[0m';
    start = b;
  }
  return text + line.slice(start, end);
}

function draw(output, frame, previous, columns, rows) {
  const view = layout(frame, columns, rows, previous);
  const {screen, row, column, scroll} = view;
  rows = view.rows;
  if (previous?.rows !== rows) previous = undefined;
  let changes = previous ? '' : '\x1b[2J';
  if (frame.bell) changes += '\x07';
  // Delete or insert whole lines inside the text window. Reset the
  // margins before drawing either status line or returning to the user.
  if (scroll) changes += '\x1b[1;' + rows + 'r' + move(0) + '\x1b[' +
    Math.abs(scroll) + (scroll > 0 ? 'M' : 'L') + '\x1b[r';
  for (const [i, line] of screen.entries()) {
    const j = previousRow(i, rows, scroll);
    const range = view.ranges[i], old = previous?.ranges[j], faces = view.faces?.[i];
    if (line === previous?.screen[j] && faces === previous?.faces?.[j] &&
        range?.[0] === old?.[0] && range?.[1] === old?.[1]) continue;
    changes += move(i);
    if (i === rows && !view.windows) changes += '\x1b[7m';
    changes += '\x1b[2K';
    if (range) {
      const [a, b] = range;
      changes += colored(line, faces, 0, a) + '\x1b[7m' + line.slice(a, b) + '\x1b[0m' +
        colored(line, faces, b, line.length);
    } else changes += faces ? colored(line, faces, 0, line.length) : line;
    if (i === rows && !view.windows) changes += '\x1b[0m';
  }
  view.cursorHidden = !!frame.cursorHidden;
  if (changes || row !== previous?.row || column !== previous?.column ||
      view.cursorHidden !== previous?.cursorHidden) {
    const hide = changes || view.cursorHidden ? '\x1b[?25l' : '';
    const show = !view.cursorHidden && (changes || previous?.cursorHidden) ? '\x1b[?25h' : '';
    output.write(hide + changes + move(row, column) + show);
  }
  return view;
}

export async function terminal(editor, input = process.stdin, output = process.stdout, signals = process) {
  const raw = !!input.isRaw;
  const {promise, resolve, reject} = Promise.withResolvers();
  let pending = Promise.resolve(), stopped = false, previous, latest, scheduled, draining = false;
  let dispatching = false, redraw = false;
  const stop = error => {
    stopped = true;
    if (error) reject(error);
    else resolve();
  };
  const signal = name => {
    signals.exitCode = 128 + constants.signals[name];
    stop();
  };
  // Dispatch immediately in order. A chunk of keystrokes or a slow
  // terminal needs only the latest screen, including after a drain.
  const flush = () => {
    scheduled = undefined;
    if (stopped) return;
    if (output.writableNeedDrain) {
      draining = true;
      output.once('drain', flush);
      return;
    }
    draining = false;
    try {previous = draw(output, latest.frame, redraw ? undefined : previous, latest.columns, latest.rows);}
    catch (error) {stop(error);}
    redraw = false;
  };
  const send = (kind, value) => {
    const {columns, rows} = geometry(output);
    pending = pending.then(async () => {
      if (stopped) return;
      editor.onRedisplay = frame => {
        latest = {frame, columns, rows};
        if (frame.redraw) redraw = true;
        clearImmediate(scheduled);
        if (!draining) flush();
      };
      dispatching = true;
      const frame = await editor.dispatch(kind, value, columns, rows);
      dispatching = false;
      if (stopped) return;
      if (frame.quit) return stop();
      schedule(frame);
      latest = {frame, columns, rows};
      if (frame.redraw) redraw = true;
      if (kind === 'resize') previous = undefined;
      if (!draining) scheduled ??= setImmediate(flush);
    }).catch(stop);
  };
  const schedule = displayTimers(send);
  let drag, right, control;
  const resize = () => {drag = right = control = undefined; send('resize', '');};
  const end = () => pending.then(() => stop());
  const keypress = decode(send, (button, column, row, release) => {
    if (release) {
      // Basic reports identify a release with 3, SGR retains the button.
      if (control && (button === control.button || button === 3)) control.update(column, row, true);
      else if (button === 0 || button === 3) drag?.(column, row, true);
      if ((button === 2 || button === 3) && right && mouseTarget(previous, column, row)?.anchor === right)
        send('mouse-3', right);
      drag = right = control = undefined;
      return;
    }
    if (button <= 2 || button === 17) {
      drag = right = control = undefined;
      const target = windowTarget(previous, column, row);
      if (target && (target.axis !== 'col' || button === 0 || button === 17)) {
        const key = button === 17 ? 'C-mouse-2' : 'mouse-' + (button + 1);
        control = {button, update: startWindowDrag(target, send, key)};
        return;
      }
    }
    if (button === 0) {
      right = undefined;
      if (previous && row > previous.rows && row < previous.screen.length &&
          previous.row < previous.rows && column < previous.columns)
        drag = (x, y, up) => {if (up && column === x && row === y) send('echo-area', '');};
      else drag = startDrag(mouseTarget(previous, column, row), send);
    } else if (button === 2) {
      drag = undefined;
      right = mouseTarget(previous, column, row)?.anchor;
    } else if (control && button === (control.button | 32)) control.update(column, row);
    else if (button === 32) drag?.(column, row);
    else if (button === 64 || button === 65) send('wheel', button === 64 ? '-1' : '1');
  }, code => dispatching && editor.interrupt(code));
  const restore = () => {
    input.pause();
    input.setRawMode(raw);
    output.write(leave);
  };
  const interrupts = ['SIGINT', 'SIGTERM', 'SIGHUP'];
  for (const name of interrupts) signals.on(name, signal);
  signals.once('exit', restore);
  try {
    input.on('error', stop).on('end', end);
    output.on('error', stop).on('resize', resize);
    input.setRawMode(true);
    output.write(enter);
    const {columns, rows} = geometry(output);
    previous = draw(output, editor.frame, null, columns, rows);
    schedule(editor.frame);
    // At idle or inside read-event, use the same serialized wakeup as a
    // timer. A command waiting on a child has its own miriel semaphore.
    if (editor.vm) editor.vm.onProcessReady = () => send('timer', '');
    emitKeypressEvents(input);
    input.on('keypress', keypress);
    input.resume();
    await promise;
  } finally {
    for (const name of interrupts) signals.off(name, signal);
    signals.off('exit', restore);
    clearImmediate(scheduled);
    if (editor.vm) editor.vm.onProcessReady = undefined;
    editor.onRedisplay = undefined;
    schedule();
    input.off('keypress', keypress).off('error', stop).off('end', end);
    output.off('error', stop).off('resize', resize).off('drain', flush);
    restore();
  }
}
