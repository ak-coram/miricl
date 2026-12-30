// Exercise the packaged Canvas renderer without the VM or Worker.
// node mirimacs/tests/drawing.mjs [build/mirimacs] > build/mirimacs-drawing.json
import assert from 'node:assert/strict';
import path from 'node:path';
import {openBrowser} from '../../tests/editor-browser.mjs';
import {serve} from '../serve.mjs';

async function measureDrawing() {
  const {canvasDisplay} = await import('./canvas.mjs');
  const {layout} = await import('./display.mjs');
  const rows = 32, columns = 128;
  const css = document.createElement('link');
  css.rel = 'stylesheet';
  css.href = './style.css';
  await new Promise((resolve, reject) => {
    css.onload = resolve;
    css.onerror = reject;
    document.head.append(css);
  });
  document.body.innerHTML = '<main id="editor"><div id="lines"><canvas id="buffer"></canvas>' +
    '<span class="cursor"></span></div><span id="measure">0</span></main>';
  const surface = document.querySelector('#buffer'), caret = document.querySelector('.cursor');
  const cell = document.querySelector('#measure').getBoundingClientRect();
  const canvas = canvasDisplay(surface);
  canvas.resize(cell);

  const text = [], faces = [];
  for (let i = 0; i < 2 * rows; i++) {
    const name = 'fn-' + String(i).padStart(3, '0');
    text.push(('(defun ' + name + ' (x) (if x 123 "hello")) ;; ' + 'word '.repeat(24)).slice(0, columns));
    faces.push([1, 6, 'font-lock-keyword-face', 7, 13, 'font-lock-function-name-face',
      19, 21, 'font-lock-keyword-face', 24, 27, 'font-lock-number-face',
      28, 35, 'font-lock-string-face', 38, columns, 'font-lock-comment-face']);
  }
  let view;
  function paint(top, column, edited) {
    const lines = text.slice(top, top + rows);
    if (edited) lines[0] = lines[0].replace('123', '124');
    view = layout({lines, faces: faces.slice(top, top + rows), top, row: 0, column,
      mode: '', echo: ''}, columns, rows, view);
    canvas.draw(view);
    caret.style.left = view.column * cell.width + 'px';
  }
  const frame = () => new Promise(requestAnimationFrame);
  const result = {};
  paint(0, 27);
  for (const [name, action] of Object.entries({
    motion: forward => paint(0, forward ? 28 : 27),
    edit: forward => paint(0, 27, forward),
    scroll: forward => paint(forward ? 1 : 0, 27),
    page: forward => paint(forward ? rows : 0, 27),
  })) {
    const ticks = [];
    let previous = await frame();
    for (let i = 0; i < 80; ++i) {
      const start = performance.now();
      action(i % 2 === 0);
      surface.getBoundingClientRect();
      const elapsed = performance.now() - start;
      const next = await frame();
      if (i >= 16) ticks.push({submit: elapsed, interval: next - previous});
      previous = next;
    }
    const stats = {};
    for (const key of ['submit', 'interval']) {
      const sorted = ticks.map(t => t[key]).sort((a, b) => a - b);
      stats[key] = {median: sorted[32], p95: sorted[60], mean: sorted.reduce((a,b) => a + b) / 64};
    }
    result[name] = {stats, ticks};
  }
  canvas.close();
  return {cell: cell.width, rows, columns, result};
}

const server = await serve(path.resolve(process.argv[2] ?? 'build/mirimacs'));
let browser;
try {
  browser = await openBrowser();
  const url = 'http://127.0.0.1:' + server.address().port + '/style.css';
  const page = await browser.open(url);
  await page.wait('location.href === ' + JSON.stringify(url) + ' && document.readyState === "complete"');
  await page.command('Emulation.setDeviceMetricsOverride', {
    width: 1440, height: 900, deviceScaleFactor: 1, mobile: false,
  });
  const result = await page.evaluate('(' + measureDrawing.toString() + ')()');
  assert.deepEqual(browser.errors, []);
  console.log(JSON.stringify(result));
} finally {
  server.close();
  await browser?.close();
}
