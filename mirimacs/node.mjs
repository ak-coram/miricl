import {constants} from 'node:os';
import path from 'node:path';
import {emitKeypressEvents} from 'node:readline';
import {parseArgs} from 'node:util';
import {faceColor, layout, previousRow} from './display.mjs';

const enter = '\x1b[?1049h\x1b[?2004h\x1b[?7l';
const leave = '\x1b[0m\x1b[?25h\x1b[?7h\x1b[?2004l\x1b[?1049l';
const move = (y, x = 0) => '\x1b[' + (y + 1) + ';' + (x + 1) + 'H';
const names = new Map(Object.entries({
  backspace: 'DEL', tab: 'TAB', return: 'RET', enter: 'RET', pageup: 'prior', pagedown: 'next',
}));

function decode(send) {
  let paste;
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
    if (name === 'paste-start') {paste = ''; return;}
    if (name === 'paste-end' || name === 'undefined') return;
    if (name === 'escape') {send('key', 'escape'); return;}
    let value = names.get(name) ?? (code ? name : sequence.slice(meta ? 1 : 0));
    const control = value?.charCodeAt(0);
    if (control < 32)
      value = 'C-' + (control === 0 ? 'SPC' : String.fromCharCode(control ^ 64).toLowerCase());
    else if (ctrl) value = 'C-' + value;
    if (value) send('key', (meta ? 'M-' : '') + value);
  };
}

function geometry(output) {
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
    text += line.slice(start, a) + '\x1b[' + faceColor(faces[i + 2]) + 'm' + line.slice(a, b) + '\x1b[0m';
    start = b;
  }
  return text + line.slice(start, end);
}

function draw(output, frame, previous, columns, rows) {
  const view = layout(frame, columns, rows, previous);
  const {screen, row, column, scroll} = view;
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
    if (i === rows) changes += '\x1b[7m';
    changes += '\x1b[2K';
    if (range) {
      const [a, b] = range;
      changes += colored(line, faces, 0, a) + '\x1b[7m' + line.slice(a, b) + '\x1b[0m' +
        colored(line, faces, b, line.length);
    } else changes += faces ? colored(line, faces, 0, line.length) : line;
    if (i === rows) changes += '\x1b[0m';
  }
  if (changes || row !== previous?.row || column !== previous?.column)
    output.write(changes ? '\x1b[?25l' + changes + move(row, column) + '\x1b[?25h' : move(row, column));
  return view;
}

export async function terminal(editor, input = process.stdin, output = process.stdout, signals = process) {
  const raw = !!input.isRaw;
  const {promise, resolve, reject} = Promise.withResolvers();
  let pending = Promise.resolve(), stopped = false, previous, latest, scheduled, draining = false;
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
    try {previous = draw(output, latest.frame, previous, latest.columns, latest.rows);}
    catch (error) {stop(error);}
  };
  const send = (kind, value) => {
    const {columns, rows} = geometry(output);
    pending = pending.then(async () => {
      if (stopped) return;
      const frame = await editor.dispatch(kind, value, columns, rows);
      if (stopped) return;
      if (frame.quit) return stop();
      latest = {frame, columns, rows};
      if (kind === 'resize') previous = undefined;
      if (!draining) scheduled ??= setImmediate(flush);
    }).catch(stop);
  };
  const resize = () => send('resize', '');
  const end = () => pending.then(() => stop());
  const keypress = decode(send);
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
    emitKeypressEvents(input);
    input.on('keypress', keypress);
    input.resume();
    await promise;
  } finally {
    for (const name of interrupts) signals.off(name, signal);
    signals.off('exit', restore);
    clearImmediate(scheduled);
    input.off('keypress', keypress).off('error', stop).off('end', end);
    output.off('error', stop).off('resize', resize).off('drain', flush);
    restore();
  }
}

async function main() {
  const usage = 'Usage: node node.mjs [--directory DIR] [FILE]';
  const {values, positionals} = parseArgs({allowPositionals: true, options: {
    directory: {type: 'string'}, help: {type: 'boolean', short: 'h'},
  }});
  if (values.help) return console.log(usage);
  if (positionals.length > 1) throw Error(usage);
  if (!process.stdin.isTTY || !process.stdout.isTTY) throw Error('mirimacs requires an interactive terminal.');
  const {openEditor} = await import('./host.mjs');
  const image = path.join(import.meta.dirname, 'mirimacs-node.wasm');
  const editor = await openEditor({target: 'node', image, directory: values.directory,
    file: positionals[0]?.split(path.sep).join('/'), ...geometry(process.stdout)});
  try {await terminal(editor);}
  finally {await editor.close();}
}

if (import.meta.main) {
  try {await main();}
  catch (error) {
    console.error('mirimacs:', String(error.message ?? error).replace(/[\x00-\x1f\x7f-\x9f]/gu, '?'));
    process.exitCode = 1;
  }
}
