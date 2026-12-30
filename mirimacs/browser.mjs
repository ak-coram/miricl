import {applyPatch, browserKey, cells, characterAt, layout, startDrag} from './display.mjs';
import {canvasDisplay} from './canvas.mjs';

const byId = id => document.getElementById(id);
const lines = byId('lines'), input = byId('input'), mode = byId('mode'), echo = byId('echo');
const file = byId('file'), open = byId('open'), download = byId('download'), help = byId('help');
const ctrl = byId('ctrl'), meta = byId('meta');
const cursor = document.createElement('span');
cursor.className = 'cursor';
const canvas = canvasDisplay(byId('buffer'));
const worker = new Worker(new URL('./worker.mjs', import.meta.url), {type: 'module'});
const buffer = [];
let columns, rows, cell, view, latest, scheduled, faces, density;
let wheel = 0, pendingWheel;

function flushWheel() {
  const amount = Math.trunc(wheel);
  wheel -= amount;
  if (amount && !input.disabled) worker.postMessage({kind: 'wheel', value: String(amount), columns, rows});
}

function send(kind, value = '', width = columns, height = rows) {
  // Keep the tail of a wheel burst ahead of later keys or buffer changes.
  if (pendingWheel !== undefined) {
    cancelAnimationFrame(pendingWheel);
    pendingWheel = undefined;
    flushWheel();
  }
  worker.postMessage({kind, value, columns: width, rows: height});
}

function size() {
  cell = byId('measure').getBoundingClientRect();
  if (!cell.width || !cell.height) return;
  // Moving the window to another display can change the pixel ratio
  // without changing the viewport's dimensions in CSS pixels.
  if (!density?.matches) {
    density = matchMedia('(resolution: ' + devicePixelRatio + 'dppx)');
    density.addEventListener('change', size, {once: true});
  }
  canvas.resize(cell);
  const nextColumns = Math.max(1, Math.floor(lines.clientWidth / cell.width));
  const nextRows = Math.max(1, Math.floor(lines.clientHeight / cell.height));
  if (nextColumns === columns && nextRows === rows) return;
  send(rows === undefined ? 'start' : 'resize', '', nextColumns, nextRows);
  columns = nextColumns;
  rows = nextRows;
}
const resize = new ResizeObserver(size);

function draw() {
  scheduled = undefined;
  const {frame, columns: width, rows: height} = latest;
  const previous = view?.screen.length === height + 2 ? view : undefined;
  view = layout({...frame, lines: buffer, faces}, width, height, previous);
  const {screen, row, column} = view;
  canvas.draw(view);
  if (screen[height] !== previous?.screen[height] || view.faces?.[height] !== previous?.faces?.[height]) {
    const runs = view.faces?.[height];
    if (!view.windows || !runs) mode.textContent = screen[height];
    else {
      mode.replaceChildren();
      for (let i = 0; i < runs.length; i += 3) {
        const span = document.createElement('span');
        span.textContent = screen[height].slice(runs[i], runs[i + 1]);
        span.style.backgroundColor = 'var(--' + runs[i + 2] + ')';
        mode.append(span);
      }
    }
  }
  if (screen[height + 1] !== previous?.screen[height + 1]) echo.textContent = screen[height + 1];
  // Point-only motion repositions a single cursor without repainting text.
  const line = row < height ? lines : echo;
  if (cursor.parentNode !== line) line.append(cursor);
  cursor.style.top = row < height ? 'calc(' + row + ' * var(--line))' : '';
  const text = screen[row];
  const glyph = /[^ -~]/u.test(text) && [...text][characterAt(text, column)];
  const left = column * cell.width + 'px';
  cursor.style.left = left;
  cursor.style.width = (glyph ? Math.max(1, cells(glyph)) : 1) * cell.width + 'px';
  input.style.left = 'calc(var(--gutter) + ' + left + ')';
  input.style.top = row < height ? 'calc(' + row + ' * var(--line))' : 'auto';
  input.style.bottom = row < height ? 'auto' : '0';
}

function stop(message, state) {
  cancelAnimationFrame(scheduled);
  cancelAnimationFrame(pendingWheel);
  cursor.remove();
  document.body.dataset.state = state;
  input.disabled = open.disabled = download.disabled = ctrl.disabled = meta.disabled = true;
  echo.textContent = message;
  resize.disconnect();
  canvas?.close();
  density?.removeEventListener('change', size);
  worker.terminate();
}

worker.onerror = event => stop(event.message || 'Unable to start the editor worker.', 'failed');
worker.onmessage = ({data}) => {
  const {frame, error, fatal, kind, columns, rows} = data;
  if (fatal) return stop(error, 'failed');
  if (error) {
    if (scheduled !== undefined) {cancelAnimationFrame(scheduled); draw();}
    echo.textContent = error;
    if (view) view.screen[view.screen.length - 1] = error;
    return;
  }
  if (frame.quit) return stop('Editor closed. Reload to restart.', 'closed');
  if (frame.colors) {
    for (const [face, color] of Object.entries(frame.colors))
      if (color) byId('editor').style.setProperty('--' + face, color);
    canvas.redraw();
  }
  if (frame.bell) mode.animate([{filter: 'invert(1)'}, {filter: 'none'}], 160);
  // Apply every patch in order but paint once per refresh, even during a
  // burst of repeated keys. Startup and resize establish new geometry.
  faces = applyPatch(buffer, data, faces);
  latest = {frame, columns, rows};
  if (kind === 'start' || kind === 'resize') {cancelAnimationFrame(scheduled); draw();}
  else scheduled ??= requestAnimationFrame(draw);
  if (kind === 'start') {
    document.body.dataset.state = 'ready';
    open.disabled = download.disabled = false;
    if (!help.open) input.focus();
  }
  if (kind === 'export' && typeof frame.text === 'string') {
    const link = document.createElement('a');
    link.href = URL.createObjectURL(new Blob([frame.text], {type: 'text/plain;charset=utf-8'}));
    link.download = frame.name?.split('/').pop() || 'scratch.txt';
    link.click();
    delete frame.text;
    setTimeout(() => URL.revokeObjectURL(link.href));
  }
};

open.onclick = () => file.click();
file.oncancel = () => input.focus();
file.onchange = () => {
  if (file.files.length) send('import', file.files[0]);
  file.value = '';
  input.focus();
};
download.onclick = () => {send('export'); input.focus();};
// Show the URL for this deployment. Omit query parameters and fragments.
byId('app-command').textContent =
  "google-chrome --app='" + (location.origin + location.pathname).replaceAll("'", '%27') + "'";
byId('keys').onclick = () => help.showModal();
byId('dismiss').onclick = () => help.close();
help.onclose = () => input.focus();

byId('viewport').addEventListener('wheel', event => {
  if (!view || input.disabled || event.ctrlKey || event.metaKey || !event.deltaY) return;
  event.preventDefault();
  wheel += event.deltaY * (event.deltaMode === 1 ? 1 : event.deltaMode === 2 ? rows : 1 / cell.height);
  // Dispatch the first whole line immediately. Coalesce any remaining
  // deltas until the next refresh, retaining fractional trackpad motion.
  if (pendingWheel !== undefined || !Math.trunc(wheel)) return;
  flushWheel();
  pendingWheel = requestAnimationFrame(() => {
    pendingWheel = undefined;
    flushWheel();
  });
}, {passive: false});

let drag;
function pointerCell(event) {
  const box = lines.getBoundingClientRect();
  return [(event.clientX - box.left) / cell.width, Math.floor((event.clientY - box.top) / cell.height)];
}
lines.onpointerdown = event => {
  if (!view || input.disabled || event.button !== 0 || !event.isPrimary) return;
  event.preventDefault();
  input.focus({preventScroll: true});
  const update = startDrag(view, send, ...pointerCell(event));
  if (!update) return;
  lines.setPointerCapture(event.pointerId);
  drag = {id: event.pointerId, update};
};
lines.onpointermove = event => {
  if (drag?.id === event.pointerId) drag.update(...pointerCell(event));
};
lines.onpointerup = event => {
  if (drag?.id !== event.pointerId) return;
  drag.update(...pointerCell(event), true);
  drag = undefined;
};
lines.onlostpointercapture = event => {
  if (drag?.id === event.pointerId) drag = undefined;
};
echo.onclick = event => {
  if (!view || input.disabled || event.button !== 0 || event.altKey || event.ctrlKey ||
      event.metaKey || event.shiftKey) return;
  input.focus({preventScroll: true});
  if (view.row !== view.screen.length - 1) send('echo-area');
};

// Some reserved chords never reach a web page. Generate the same event
// from ordinary keys, with no keyboard capture outside the editor.
let prefix;
function arm(name) {
  prefix = name;
  ctrl.setAttribute('aria-pressed', String(prefix === 'Ctrl'));
  meta.setAttribute('aria-pressed', String(prefix === 'Meta'));
}
ctrl.onclick = () => {arm('Ctrl'); input.focus();};
meta.onclick = () => {arm('Meta'); input.focus();};
input.onblur = () => arm();
input.onkeydown = event => {
  if (!event.cancelable || event.isComposing || document.activeElement !== input) return;
  if (event.key === 'F2' && !event.ctrlKey && !event.altKey && !event.metaKey) {
    event.preventDefault();
    if (!event.repeat) arm(prefix === 'Ctrl' ? 'Meta' : prefix ? undefined : 'Ctrl');
    return;
  }
  const key = browserKey(event, prefix);
  if (!key) return;
  event.preventDefault();
  if (!prefix || key !== 'escape') send('key', key);
  if (prefix) arm();
};
input.onpaste = event => {
  if (!event.clipboardData) return;
  event.preventDefault();
  arm();
  send('text', event.clipboardData.getData('text/plain').replace(/\r\n?/gu, '\n'));
};
input.addEventListener('compositionstart', () => {arm(); input.classList.add('composing');});
input.addEventListener('compositionend', event => {
  input.classList.remove('composing');
  input.value = '';
  if (event.data) send('text', event.data);
});
input.onbeforeinput = event => {
  if (event.isComposing) return;
  const key = {deleteContentBackward: 'DEL', deleteContentForward: 'delete', insertLineBreak: 'RET'}[event.inputType];
  if (key) {event.preventDefault(); send('key', key);}
};
input.oninput = event => {
  if (event.isComposing) return;
  const text = input.value;
  input.value = '';
  if (text && !event.inputType?.includes('Composition')) {
    if (prefix && [...text].length === 1) send('key', browserKey({key: text}, prefix));
    else send('text', text);
    if (prefix) arm();
  }
};

if (canvas) {
  size();
  resize.observe(lines);
  resize.observe(byId('measure'));
} else stop('Canvas 2D text rendering is unavailable in this browser.', 'failed');
