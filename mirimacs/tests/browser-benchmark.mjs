// Chromium input -> Worker response -> display update and forced layout.
// The last sample includes scheduling to requestAnimationFrame. It does
// not measure scanout. Run separately from the build and correctness tests.
import assert from 'node:assert/strict';
import path from 'node:path';
import {openBrowser} from '../../tests/editor-browser.mjs';
import {serve} from '../serve.mjs';

async function samplePage(highlight) {
  const input = document.querySelector('#input'), lines = document.querySelector('#lines');
  const rows = Math.floor(lines.clientHeight / document.querySelector('#measure').getBoundingClientRect().height);
  const key = name => () => input.dispatchEvent(new KeyboardEvent('keydown', {key: name, cancelable: true}));
  const wheel = dy => () => lines.dispatchEvent(new WheelEvent('wheel', {
    deltaY: dy, deltaMode: 1, bubbles: true, cancelable: true,
  }));
  const clipboardData = new DataTransfer();
  clipboardData.setData('text/plain', Array.from({length: rows * 8}, (_, i) =>
    (highlight ? '(defun fn-' + i + ' (x) (if x 123 "hello")) ;; ' + 'word '.repeat(18)
      : 'line ' + i + ' ' + 'word '.repeat(24))).join('\n'));
  const paste = () => input.dispatchEvent(new ClipboardEvent('paste', {clipboardData, cancelable: true}));
  const measure = (action, allowEcho = false) => new Promise((resolve, reject) => {
    const receive = ({data}) => {
      if (data.kind === 'resize') return;
      window.editorWorker.removeEventListener('message', receive);
      if (data.error || (!allowEcho && data.frame.echo)) return reject(Error(data.error || data.frame.echo));
      const reply = performance.now();
      requestAnimationFrame(() => {
        lines.getBoundingClientRect();
        resolve({reply: reply - start, layout: performance.now() - start,
          changed: data.changes.length, characters: data.changes.reduce((sum, [, line]) => sum + line.length, 0),
          styled: data.faceChanges?.length ?? 0});
      });
    };
    window.editorWorker.addEventListener('message', receive);
    const start = performance.now();
    action();
  });
  const result = {rows, highlight, samples: {}};
  if (highlight) {
    key('F2')();
    key('F2')();
    for (const k of ['x', ...'mirimacs-highlight-mode']) await measure(key(k), true);
    result.activation = await measure(key('Enter'), true);
    if (!/enabled/i.test(document.querySelector('#echo').textContent))
      throw Error('Could not enable highlighting: ' + document.querySelector('#echo').textContent);
  }
  result.paste = await measure(paste);
  if (highlight && !result.paste.styled) throw Error('Expected highlighted text');
  for (const [name, actions] of Object.entries({
    typing: [key('x'), key('Backspace')], motion: [key('ArrowLeft'), key('ArrowRight')],
    scroll: [wheel(-1), wheel(1)],
  })) {
    const ticks = [];
    for (let i = 0; i < 40; ++i) for (const action of actions) {
      const sample = await measure(action);
      if (i >= 8) ticks.push(sample);
    }
    const stats = {};
    for (const metric of Object.keys(ticks[0])) {
      const values = ticks.map(tick => tick[metric]).sort((a, b) => a - b);
      stats[metric] = {median: values[Math.floor(values.length / 2)], p95: values[Math.floor(.95 * values.length)]};
    }
    result.samples[name] = {stats, ticks};
  }
  return result;
}

const server = await serve(path.resolve(process.argv[2] ?? 'build/mirimacs'));
let browser;
try {
  browser = await openBrowser();
  const page = await browser.open('about:blank');
  await page.command('Emulation.setDeviceMetricsOverride', {
    width: 1440, height: 900, deviceScaleFactor: 1, mobile: false,
  });
  // Observe the packaged Worker's real responses without instrumenting
  // the shipped application or adding a second VM.
  await page.command('Page.addScriptToEvaluateOnNewDocument', {source: `
    window.Worker = class extends Worker {
      constructor(...args) {super(...args); window.editorWorker = this;}
    };`});
  await page.command('Page.navigate', {url: 'http://127.0.0.1:' + server.address().port + '/'});
  await page.wait('document.body?.dataset.state === "ready"');
  const result = await page.evaluate('(' + samplePage.toString() + ')(' + process.argv.includes('--highlight') + ')');
  assert.ok(await page.evaluate('document.querySelector("#buffer") instanceof HTMLCanvasElement'));
  assert.deepEqual(browser.errors, []);
  console.log(JSON.stringify(result));
} finally {
  server.close();
  await browser?.close();
}
