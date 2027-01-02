// CHROMIUM=chromium node mirimacs/tests/browser.mjs [build/mirimacs]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {serve} from '../serve.mjs';
import {exercise} from './exercise.mjs';
import {reportHistory} from './history.mjs';
import {runWorker} from './worker.mjs';
import {testBrowserMcp} from './mcp-browser.mjs';
import path from 'node:path';
import {openBrowser} from '../../tests/editor-browser.mjs';

// Observe real draws, including row copies, without shipping a second
// representation of the buffer or adding a test interface to the editor.
function observeCanvas() {
  const proto = CanvasRenderingContext2D.prototype;
  const {fillRect, fillText, drawImage} = proto;
  const height = () => document.querySelector('#measure').getBoundingClientRect().height;
  const paint = window.paint = {rows: [], copies: 0};
  proto.fillRect = function(x, y, w, h) {
    if (this.canvas.id === 'buffer') {
      const row = Math.round(y / height());
      if (h > height() + 1) paint.rows = [];
      else if (this.fillStyle === getComputedStyle(this.canvas).getPropertyValue('--region').trim())
        paint.rows[row].selected = true;
      // Matching parentheses and other face backgrounds fill only part
      // of a row. Only a full-width clear starts a new text record.
      else if (x === 0 && h > height() / 2 && Math.round(w * devicePixelRatio) === this.canvas.width)
        paint.rows[row] = {text: '', runs: [], fills: new Map()};
      else if (h > height() / 2) paint.rows[row]?.fills.set(x, this.fillStyle);
    }
    return fillRect.apply(this, arguments);
  };
  proto.fillText = function(text, x, y) {
    if (this.canvas.id === 'buffer') {
      const row = paint.rows[Math.floor(y / height())];
      row.text += text;
      row.runs.push([text, this.fillStyle, row.fills.get(x)]);
    }
    return fillText.apply(this, arguments);
  };
  proto.drawImage = function(source, sx, sy, w, h, dx, dy) {
    if (this.canvas.id === 'buffer' && source === this.canvas) {
      const start = Math.round(sy / devicePixelRatio / height());
      const rows = Math.round(h / devicePixelRatio / height());
      paint.rows.copyWithin(Math.round(dy / height()), start, start + rows);
      paint.copies++;
    }
    return drawImage.apply(this, arguments);
  };
}

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const read = name => readFile(new URL(name, import.meta.url), 'utf8');
const server = await serve(site);
const libraryRequests = [];
const imageRequests = new Set();
server.on('request', request => {
  if (request.url === '/lisp.tar') libraryRequests.push(request.headers.range);
  if (request.url.startsWith('/mirimacs-browser.wasm')) imageRequests.add(request.url);
});
let browser, page;
try {
  browser = await openBrowser();
  page = await browser.open('about:blank');
  await page.command('Page.addScriptToEvaluateOnNewDocument', {source: '(' + observeCanvas.toString() + ')()'});
  await page.command('Page.navigate', {url: 'http://127.0.0.1:' + server.address().port + '/'});
  const {evaluate: js, command, wait} = page;
  const ready = async () => {
    await wait('document.body?.dataset.state === "ready" || document.body?.dataset.state === "failed"');
    assert.equal(await js('document.body.dataset.state'), 'ready', await js('document.getElementById("echo").textContent'));
  };
  await ready();
  assert.deepEqual([...imageRequests], ['/mirimacs-browser.wasm.gz']);
  assert.deepEqual(libraryRequests, []);
  const firstFrame = await js('performance.now()');
  const projection = await js(`(async () => {
    const {projectDocument} = await import('./web-reader.mjs');
    return projectDocument('<title>Title</title><p hidden>hidden</p><p onclick="ignored()">ok' +
      '<a href="next">Next</a><a href="data:,unsafe">Label</a></p>' +
      '<script>window.unexpected = true</script><form>form</form><iframe>frame</iframe>' +
      '<style>css</style><img src="/ignored">', 'https://example.org/doc/');
  })()`);
  assert.deepEqual(projection, {title: 'Title', tree: ['body', false,
    ['p', false, 'ok', ['a', 'https://example.org/doc/next', 'Next'], 'Label']]});
  assert.equal(await js('Boolean(window.unexpected)'), false);
  assert.equal(await js('document.querySelectorAll("#lines > canvas").length'), 1);
  assert.ok(await js('document.querySelector("#buffer").textContent.trim()'));
  await js(`globalThis.editorEvents = [];
    window.addEventListener('keydown', e => editorEvents.push([e.key, e.defaultPrevented]))`);
  const key = async (name, ctrl = false) => {
    const params = {key: name, modifiers: ctrl ? 2 : 0};
    if (/^[a-z]$/u.test(name)) params.windowsVirtualKeyCode = name.toUpperCase().charCodeAt(0);
    if (name.length === 1 && !ctrl) params.text = name;
    await command('Input.dispatchKeyEvent', {...params, type: 'keyDown'});
    await command('Input.dispatchKeyEvent', {...params, type: 'keyUp'});
  };
  const ctrl = name => key(name, true);
  const prefix = async name => {await key('F2'); await key(name);};
  const text = value => command('Input.insertText', {text: value});
  const commandByName = async name => {
    await key('F2'); await key('F2'); await key('x');
    await text(name); await key('Enter');
  };
  const line = (i, value) => wait('paint.rows[' + i + ']?.text === ' + JSON.stringify(value));
  const mode = value => wait('document.querySelector("#mode").textContent.includes(' + JSON.stringify(value) + ')');
  const prompt = 'Boolean(document.querySelector("#echo .cursor"))';
  const checkGeometry = async () => assert.ok(await js(`(() => {
    const box = selector => document.querySelector(selector).getBoundingClientRect();
    return box('#buffer').top === box('#lines').top && box('#buffer').left === box('#lines').left &&
      Math.abs(box('#echo').bottom - innerHeight) < 1;
  })()`), 'Canvas and cursor share an origin and the minibuffer reaches the bottom');
  await mode('*scratch*');
  const greeting = ';; Die Grenzen meiner Sprache bedeuten die Grenzen meiner Welt.';
  await line(0, greeting);
  await checkGeometry();
  assert.equal(await js('document.querySelector("#hint, header h1")'), null);
  assert.equal(await js('getComputedStyle(document.querySelector("#mode")).backgroundColor'), 'rgb(191, 191, 191)');
  assert.equal(await js('getComputedStyle(document.querySelector("#buffer")).getPropertyValue("--region").trim()'), '#eedc82');
  assert.equal(await js('document.activeElement.id'), 'input');
  assert.equal(await js('document.querySelector("#app-command").textContent'),
    "google-chrome --app='http://127.0.0.1:" + server.address().port + "/'");
  assert.ok(await js(`(() => {
    const button = document.querySelector('#keys');
    button.focus();
    const delivered = button.dispatchEvent(new KeyboardEvent('keydown', {key:'s', ctrlKey:true, cancelable:true, bubbles:true}));
    document.querySelector('#input').focus();
    return delivered;
  })()`), 'Toolbar intercepted a browser shortcut.');

  // Wait for redisplay from inside the expression. The Worker must
  // service the key even though this command never reads another event.
  await key('F2'); await key('F2'); await key(':');
  await text(await read('quit.el')); await key('Enter');
  await wait('document.querySelector("#echo").textContent === "Waiting for C-g"');
  await ctrl('g');
  await wait('document.querySelector("#echo").textContent === "Quit"');
  await mode('*scratch*');
  await commandByName('emacs-version');
  await wait('document.querySelector("#echo").textContent.includes("GNU Emacs")');
  await js('document.querySelector("#echo").click()');
  await mode('*Messages*');
  await wait('paint.rows.some(row => row.text.includes("GNU Emacs"))');
  await ctrl('x'); await key('b'); await text('*scra'); await key('Tab'); await key('Enter');
  await mode('*scratch*');
  await ctrl('x'); await ctrl('f');
  await wait(prompt);
  await checkGeometry();
  // A block with a transparent blending backdrop has the right DOM
  // position but can disappear completely. Compare the painted cursor
  // with the blank cell after it.
  const clip = await js(`(() => {
    const box = document.querySelector('#echo .cursor').getBoundingClientRect();
    return {x: box.x, y: box.y, width: 2 * box.width, height: box.height, scale: 1};
  })()`);
  const {data} = await command('Page.captureScreenshot', {clip});
  assert.ok(await js(`(async () => {
    const image = new Image();
    image.src = 'data:image/png;base64,${data}';
    await image.decode();
    const context = document.createElement('canvas').getContext('2d');
    context.drawImage(image, 0, 0);
    const sample = x => context.getImageData(image.width * x, image.height / 2, 1, 1).data.join();
    return sample(.25) !== sample(.75);
  })()`), 'Minibuffer point is visible against the prompt background');
  assert.deepEqual(await js('editorEvents.slice(-2)'), [['x', true], ['f', true]]);
  await ctrl('g');
  await wait('!' + prompt);
  await key('F2'); await key('F2');
  assert.equal(await js('document.querySelector("#meta").ariaPressed'), 'true');
  await key('Escape');
  assert.equal(await js('document.querySelector("#meta").ariaPressed'), 'false');
  assert.equal(await js('document.getElementById("super").textContent'), 's-');
  const pressSuper = async press => {
    await js(`(() => {
      document.getElementById('super').click();
      const post = Worker.prototype.postMessage;
      Worker.prototype.postMessage = function(event) {
        if (event.kind === 'key') {
          window.superEvent = event.value;
          Worker.prototype.postMessage = post;
        }
        return post.apply(this, arguments);
      };
    })()`);
    assert.equal(await js('document.getElementById("super").ariaPressed'), 'true');
    await press();
    assert.equal(await js('document.getElementById("super").ariaPressed'), 'false');
    return js('window.superEvent');
  };
  assert.equal(await pressSuper(() => key('z')), 's-z');
  assert.equal(await pressSuper(() => key('F2')), 's-<f2>');
  assert.equal(await pressSuper(() => js(`document.getElementById("input").dispatchEvent(
    new InputEvent("beforeinput", {inputType: "deleteContentBackward", cancelable: true}))`)), 's-DEL');
  await prefix('x'); await prefix('f');
  await wait(prompt);
  await text('note.txt'); await key('Enter');
  await mode('note.txt');
  await key('x'); await line(0, 'x');
  await ctrl('/'); await line(0, '');
  await key('A'); await key('ö'); await key('Enter');
  await js(`(() => {
    const input = document.getElementById('input'), clipboardData = new DataTransfer();
    clipboardData.setData('text/plain', '😀z');
    input.dispatchEvent(new ClipboardEvent('paste', {clipboardData, cancelable:true}));
    input.dispatchEvent(new CompositionEvent('compositionstart'));
    input.value = '界';
    input.dispatchEvent(new InputEvent('input', {isComposing:true, inputType:'insertCompositionText', data:'界'}));
    input.dispatchEvent(new CompositionEvent('compositionend', {data:'界'}));
  })()`);
  await line(0, 'Aö'); await line(1, '😀z界');
  await key('ArrowLeft'); await key('Backspace');
  await line(1, '😀界');
  await ctrl(' '); await ctrl('a');
  await wait(`paint.rows[1]?.selected && paint.rows[1].runs.some(([text]) => text === '😀')`);
  await ctrl('g');
  await wait(`!paint.rows.some(row => row.selected)`);
  const point = await js(`(() => {
    const box = document.querySelector('#lines').getBoundingClientRect();
    return {x: box.x + document.querySelector('#measure').getBoundingClientRect().width, y: box.y + 2};
  })()`);
  for (const type of ['mousePressed', 'mouseReleased'])
    await command('Input.dispatchMouseEvent', {...point, type, button: 'left', clickCount: 1});
  await key('q'); await line(0, 'Aqö');
  await key('Backspace'); await line(0, 'Aö');
  const end = await js(`(() => {
    const box = document.querySelector('#lines').getBoundingClientRect();
    const cell = document.querySelector('#measure').getBoundingClientRect();
    return {x: box.left + 2 * cell.width, y: box.top + cell.height + 2};
  })()`);
  const mouse = (type, where, button = 'left') => command('Input.dispatchMouseEvent',
    {...where, type, button, buttons: type === 'mouseReleased' ? 0 : button === 'right' ? 2 :
      button === 'middle' ? 4 : 1, clickCount: 1});
  await mouse('mousePressed', point);
  await mouse('mouseMoved', end);
  await wait('paint.rows[0]?.selected && paint.rows[1]?.selected');
  await js(`document.addEventListener('mouseup', ({target}) => {
    window.dragText = target.value.slice(target.selectionStart, target.selectionEnd);
  }, {once: true})`);
  await mouse('mouseReleased', end);
  assert.equal(await js('window.dragText'), 'ö\n😀');
  await prefix('w');
  await line(0, 'A界');
  await ctrl('y');
  await line(0, 'Aö'); await line(1, '😀界');
  for (const type of ['mousePressed', 'mouseReleased']) await mouse(type, point, 'right');
  await wait('paint.rows[0]?.selected && paint.rows[1]?.selected');
  for (const type of ['mousePressed', 'mouseReleased']) await mouse(type, point, 'right');
  await line(0, 'A界');
  await ctrl('a');
  // Headless Chromium has no X11 PRIMARY. Deliver text at the click
  // and verify that the editor uses the mouse position instead of point.
  await js(`(() => {
    const {x, y} = ${JSON.stringify(point)};
    const area = document.elementFromPoint(x, y), clipboardData = new DataTransfer();
    const options = {button: 1, pointerType: 'mouse', isPrimary: true, clientX: x, clientY: y, bubbles: true};
    area.dispatchEvent(new PointerEvent('pointerdown', options));
    area.dispatchEvent(new MouseEvent('auxclick', options));
    clipboardData.setData('text/plain', 'ö\\n😀');
    area.dispatchEvent(new ClipboardEvent('paste', {clipboardData, cancelable: true}));
  })()`);
  await line(0, 'Aö'); await line(1, '😀界');
  await js('document.querySelector("#ctrl").click()');
  await key('x'); await ctrl('s');
  assert.deepEqual(await js('editorEvents.at(-1)'), ['s', true]);
  await ctrl('x'); await key('b'); await text('*scratch*'); await key('Enter');
  await mode('*scratch*'); await line(0, greeting);
  await ctrl('x'); await key('k'); await text('note.txt'); await key('Enter');
  await wait('!' + prompt);
  await ctrl('x'); await ctrl('f'); await text('note.txt'); await key('Enter');
  await line(0, 'Aö'); await line(1, '😀界');
  const grid = await js(`(() => {
    const box = id => document.getElementById(id).getBoundingClientRect();
    return {left: box('lines').left, top: box('lines').top, bottom: box('mode').top,
      width: box('measure').width, height: box('measure').height};
  })()`);
  const at = (col, row) => ({x: grid.left + (col + .5) * grid.width,
    y: (row === undefined ? grid.bottom : grid.top + row * grid.height) + grid.height / 2});
  const pointer = ({x, y}) => js(`getComputedStyle(document.elementFromPoint(${x}, ${y})).cursor`);
  const hover = where => command('Input.dispatchMouseEvent', {...where, type: 'mouseMoved'});
  await commandByName('ibuffer');
  await mode('*Ibuffer*');
  const entry = await js(`(() => {
    const row = paint.rows.findIndex(line => line?.text.includes('note.txt'));
    return row < 0 ? null : [paint.rows[row].text.indexOf('note.txt'), row];
  })()`);
  assert.ok(entry, 'Ibuffer lists the visited file');
  await hover(at(...entry));
  assert.equal(await pointer(at(...entry)), 'pointer');
  await wait(`document.querySelector('#lines .mouse-face') &&
    document.getElementById('lines').title.includes('mouse-2')`);
  await hover(at(0, entry[1]));
  assert.equal(await pointer(at(0, entry[1])), 'text');
  assert.ok(await js(`!document.querySelector('#lines .mouse-face') && !document.getElementById('lines').title`));
  await ctrl('x'); await key('b'); await text('note.txt'); await key('Enter');
  await mode('note.txt');
  await hover(at(5));
  assert.equal(await pointer(at(5)), 'pointer');
  assert.ok(await js(`Boolean(document.querySelector('#mode .mouse-face'))`));
  await wait(`document.querySelector('#mode').title.includes('mouse-3')`);
  await hover(at(0));
  await wait(`document.querySelector('#mode').title.includes('writable')`);
  for (const type of ['mousePressed', 'mouseReleased']) await mouse(type, at(0));
  await wait(`document.querySelector('#mode').textContent.startsWith('%')`);
  for (const type of ['mousePressed', 'mouseReleased']) await mouse(type, at(0));
  await wait(`!document.querySelector('#mode').textContent.startsWith('%')`);
  await ctrl('x'); await key('3');
  const edge = `document.querySelector('#mode .divider')?.getBoundingClientRect().left`;
  await wait(edge);
  const x = await js(edge);
  const border = {x: x + grid.width / 2, y: at(0, 0).y};
  const pulled = {...border, x: border.x + 2 * grid.width};
  await hover(border);
  assert.equal(await pointer(border), 'col-resize');
  await mouse('mousePressed', border);
  await mouse('mouseMoved', pulled);
  assert.equal(await pointer(pulled), 'col-resize');
  await mouse('mouseReleased', pulled);
  await wait(edge + ' > ' + (x + grid.width));
  await hover(point);
  assert.equal(await pointer(point), 'text');
  await ctrl('x'); await key('2');
  const modeRow = `paint.rows.findIndex(row => row?.text.includes('note.txt'))`;
  await wait(modeRow + ' >= 0');
  const row = await js(modeRow);
  await hover(at(2, row));
  assert.equal(await pointer(at(2, row)), 'row-resize');
  await mouse('mousePressed', at(2, row));
  await mouse('mouseMoved', at(2, row + 1));
  await mouse('mouseReleased', at(2, row + 1));
  await wait(modeRow + ' === ' + (row + 1));
  assert.equal(await js('document.getElementById("selection").value'), '');
  assert.equal(await js('document.activeElement.id'), 'input');
  // Detect accidental middle-click paste even if PRIMARY is empty.
  await js(`document.getElementById('input').addEventListener('paste',
    () => { window.modeLinePaste = true; }, {once: true})`);
  for (const type of ['mousePressed', 'mouseReleased']) await mouse(type, at(2, row + 1), 'middle');
  await wait(`!${edge}`);
  assert.equal(await js('Boolean(window.modeLinePaste)'), false);
  await line(0, 'Aö'); await line(1, '😀界');
  const oldRows = await js('paint.rows.length');
  await command('Emulation.setDeviceMetricsOverride', {width: 390, height: 360, deviceScaleFactor: 1, mobile: false});
  await wait('paint.rows.length !== ' + oldRows);
  await checkGeometry();
  await line(1, '😀界');

  // Observe the object passed to the actual anchor without downloading
  // anything to the user's configured download directory.
  await js(`HTMLAnchorElement.prototype.click = function() {
    globalThis.exportName = this.download;
    fetch(this.href).then(response => response.text()).then(text => globalThis.exportText = text);
  }; document.getElementById('download').click()`);
  await wait('globalThis.exportText !== undefined');
  assert.equal(await js('exportName'), 'note.txt');
  assert.equal(await js('exportText'), 'Aö\n😀界');
  await js(`(() => {
    const input = document.getElementById('file'), data = new DataTransfer();
    data.items.add(new File([Uint8Array.of(0xff)], 'bad.txt'));
    input.files = data.files;
    input.dispatchEvent(new Event('change'));
  })()`);
  await wait('/UTF-8/i.test(document.querySelector("#echo").textContent)');
  // Repainting an unchanged editor must leave the import error readable.
  const narrowRows = await js('paint.rows.length');
  await command('Emulation.clearDeviceMetricsOverride');
  await wait('paint.rows.length !== ' + narrowRows);
  assert.match(await js('document.querySelector("#echo").textContent'), /UTF-8/i);
  await line(0, 'Aö');
  await js(`(() => {
    const input = document.getElementById('file'), data = new DataTransfer();
    data.items.add(new File(['<b>λ</b>'], 'import.txt'));
    input.files = data.files;
    input.dispatchEvent(new Event('change'));
  })()`);
  await mode('import.txt'); await line(0, '<b>λ</b>');
  assert.doesNotMatch(await js('document.querySelector("#echo").textContent'), /UTF-8/i);
  assert.equal(await js('document.querySelector("#lines b")'), null);
  await ctrl('x'); await ctrl('s');
  assert.ok(await js(`(() => {
    const target = document.getElementById('selection'), dataTransfer = new DataTransfer();
    const drag = type => new DragEvent(type, {bubbles: true, cancelable: true, dataTransfer});
    dataTransfer.items.add('leave text alone', 'text/plain');
    if (!target.dispatchEvent(drag('dragover'))) return false;
    dataTransfer.items.add(new File(['dropped 界'], 'dropped.txt'));
    return !target.dispatchEvent(drag('dragover')) && !target.dispatchEvent(drag('drop'));
  })()`));
  await mode('dropped.txt'); await line(0, 'dropped 界');
  assert.equal(await js('document.activeElement.id'), 'input');
  await ctrl('x'); await ctrl('s');
  await ctrl('x'); await ctrl('c');
  await wait('document.body.dataset.state === "closed"');
  assert.deepEqual(libraryRequests, [], 'Editor commands fetched Lisp source');
  // Test another instance without the UI. The harness is passed from this
  // process, and the Worker loads the exact public image and adapter.
  const params = {target: 'browser', editorSource: await read('editor.el'),
    expressions: await read('evaluate-expression.el'),
    nativeSource: await read('native-entry.lisp') + await read('native.lisp') + await read('preload.lisp') +
      await read('local-pipe.lisp'),
    eglotSource: await read('eglot.el'), lspSource: await read('lsp.el'),
    inferiorLispSource: await read('inferior-lisp.el'), sessionsSource: await read('sessions.el'),
    directorySource: await read('directories.el'),
    processUnavailable: await read('../../miriel/tests/process.unavailable.el'),
    charsetSource: await read('charset-map.el'), historySource: await read('history.lisp'),
    threadSources: [['miriel/threads.el', await read('../../miriel/tests/threads.el'), 'threads-ok'],
      ['mirimacs/threads.el', await read('threads.el'), 'editor-threads-ok']],
    facesSource: await read('faces.el'), webSource: await read('web.el'),
    webInputSource: await read('web-input.el'), webSearchSource: await read('web-search.el'),
    languagesSource: await read('languages.el'), oclosureSource: await read('oclosure.el')};
  const result = await runWorker(page, exercise, params);
  assert.ifError(result.error);
  assert.equal(result.target, 'browser');
  reportHistory('Browser', result.history);
  assert.ok(libraryRequests.length && libraryRequests.every(range => /^bytes=\d+-\d+$/u.test(range)));
  console.log('Browser Worker initialized native libraries and read an archived source file.');
  await page.reload(); await ready(); await mode('*scratch*');
  // The display must deliver the language server's reply without
  // another keystroke, including when completion crosses buffers.
  for (const [file, input, completed] of [
    ['first.el', '(buffer-substring-no-prop', '(buffer-substring-no-properties'],
    ['second.el', '(remove-list-of-text-prope', '(remove-list-of-text-properties'],
  ]) {
    await prefix('x'); await prefix('f'); await text(file); await key('Enter');
    await mode(file);
    await text(input); await key('F2'); await key('F2'); await key('Tab');
    // The canvas includes the left fringe reserved by Flymake.
    await wait('paint.rows[0]?.text.endsWith(' + JSON.stringify(completed) + ')');
    await mode('L1 C' + completed.length + ' ');
  }
  await prefix('x'); await prefix('f'); await text('note.txt'); await key('Enter');
  await mode('note.txt'); await line(0, '');
  const height = await js('paint.rows.length');
  const contents = Array.from({length: 3 * height}, (_, i) => 'row ' + i);
  await text(contents.join('\n'));
  await line(height - 1, contents.at(-1));
  await ctrl(' '); await ctrl('a');
  const highlighted = row => wait(`paint.rows.some(row => row.selected && row.text === ${JSON.stringify(row)})`);
  const wheel = dy => js(`document.querySelector('#viewport').dispatchEvent(
    new WheelEvent('wheel', {deltaY: ${dy}, deltaMode: 1, cancelable: true}))`);
  await highlighted(contents.at(-1));
  await wheel(-1);
  await line(0, contents.at(-height - 1));
  await line(height - 1, contents.at(-2));
  await highlighted(contents.at(-2));
  assert.ok(await js('paint.copies > 0'));
  await wheel(1);
  await line(0, contents.at(-height));
  await line(height - 1, contents.at(-1));
  await highlighted(contents.at(-1));
  await ctrl('g');
  await wait(`!paint.rows.some(row => row.selected)`);
  await ctrl('x'); await key('b'); await text('faces'); await key('Enter'); await mode('faces');
  await text('(defun test () "hello")');
  await commandByName('emacs-lisp-mode');
  const colored = 'paint.rows[0]?.runs.some(([text, color]) => text === "defun" && color === "#a020f0")';
  await wait(colored);
  await command('Emulation.setEmulatedMedia', {features: [{name: 'forced-colors', value: 'active'}]});
  await wait('matchMedia("(forced-colors: active)").matches && !' + colored);
  await line(0, '(defun test () "hello")');
  assert.equal(await js('new Set(paint.rows[0].runs.map(r => r[1])).size'), 1);
  await command('Emulation.setEmulatedMedia', {features: []});
  await wait(colored);
  await commandByName('font-lock-mode');
  await wait('!' + colored);
  await ctrl('a');
  await wait('document.querySelector("#lines > .cursor")?.style.left === "0px"');
  await key('λ');
  await line(0, 'λ(defun test () "hello")');
  await ctrl('x'); await key('3');
  await wait('Boolean(document.querySelector("#mode .divider"))');
  const click = await js(`(() => {
    const box = document.querySelector('#lines').getBoundingClientRect();
    return {x: box.left + box.width * .75, y: box.top + 4};
  })()`);
  for (const type of ['mousePressed', 'mouseReleased'])
    await command('Input.dispatchMouseEvent', {...click, type, button: 'left', clickCount: 1});
  await wait('parseFloat(document.querySelector("#lines > .cursor").style.left) > document.querySelector("#lines").clientWidth / 2');
  await ctrl('x'); await key('1');
  await wait('!document.querySelector("#mode .divider")');
  await command('Emulation.setDeviceMetricsOverride', {width: 620, height: 410, deviceScaleFactor: 2, mobile: false});
  await wait('document.querySelector("#buffer").width > 800');
  await checkGeometry();
  await line(0, 'λ(defun test () "hello")');
  assert.ok(await js(`(() => {
    const canvas = document.querySelector('#lines > canvas'), bounds = canvas.getBoundingClientRect();
    return canvas.width === Math.round(bounds.width * devicePixelRatio) &&
      canvas.height === Math.round(bounds.height * devicePixelRatio);
  })()`));
  await commandByName('set-frame-font');
  await wait(prompt);
  await text('bold 18px/1.5 monospace'); await key('Enter');
  await wait('document.querySelector("#measure").getBoundingClientRect().height === 27');
  await wait('document.querySelector("#buffer").getContext("2d").font.includes("18px")');
  await checkGeometry();
  await commandByName('set-frame-font');
  await wait(prompt);
  await text('invalid'); await key('Enter');
  await wait('document.querySelector("#echo").textContent.includes("CSS font")');
  assert.equal(await js('document.querySelector("#measure").getBoundingClientRect().height'), 27);
  // Follow an ordinary URL through the Worker into a real browser tab.
  // Use a same-origin asset to inspect the tab without booting an editor.
  const destination = await js(`(() => {
    const open = window.open;
    window.open = (...args) => {
      window.open = open;
      return window.openedTab = open.apply(window, args);
    };
    return new URL('style.css?tab', location.href).href;
  })()`);
  await commandByName('browse-url');
  await wait(prompt);
  await ctrl('a'); await ctrl('k');
  await text(destination); await key('Enter');
  await wait('window.openedTab?.location.href === ' + JSON.stringify(destination) +
    ' && openedTab.document.readyState === "complete"');
  assert.ok(await js('openedTab.opener === null && openedTab.document.referrer === ""'));
  await js('openedTab.close()');
  await command('Page.bringToFront');
  // An explicitly requested reader still uses the active editor.
  await commandByName('mirimacs-web-browse-url');
  await wait(prompt);
  await ctrl('a'); await ctrl('k');
  await text('http://127.0.0.1:' + server.address().port + '/'); await key('Enter');
  await mode('*web:');
  await wait('paint.rows.some(row => row.text.includes("Keyboard shortcuts"))');
  // Reader buffers participate in the ordinary command loop, including
  // search repeat, direction changes and restoration on quit.
  const search = label => wait('document.querySelector("#echo").textContent.trim() === ' + JSON.stringify(label));
  const highlightedHit = `paint.rows.some(row => row.text.includes("Keyboard shortcuts") &&
    row.runs.some(([text, , fill]) => text === "shortcuts" && fill))`;
  const start = await js('document.querySelector("#mode").textContent');
  await ctrl('s'); await text('shortcuts');
  await search('I-search: shortcuts');
  await wait(highlightedHit);
  const firstHit = await js('document.querySelector("#mode").textContent');
  assert.notEqual(firstHit, start);
  await ctrl('s');
  await wait('document.querySelector("#mode").textContent !== ' + JSON.stringify(firstHit));
  await search('I-search: shortcuts');
  await ctrl('r');
  await search('I-search backward: shortcuts');
  await ctrl('g');
  await wait('document.querySelector("#mode").textContent === ' + JSON.stringify(start));
  await wait('!' + highlightedHit);
  await ctrl('s'); await text('Keyboard'); await key('Enter');
  await wait('document.querySelector("#mode").textContent !== ' + JSON.stringify(start));
  // A blocked tab must offer a clickable link to the same destination.
  await js(`(() => {
    const open = window.open;
    window.open = () => {window.open = open; return null;};
  })()`);
  await key('&');
  await wait('document.querySelector("#external").open');
  assert.equal(await js('document.querySelector("#external-link").href'), await js('location.href'));
  assert.ok(await js(`(() => {
    const link = document.querySelector('#external-link');
    return link.target === '_blank' && link.relList.contains('noopener') && link.relList.contains('noreferrer');
  })()`));
  await ctrl('g');
  await wait('!document.querySelector("#external").open && document.activeElement.id === "input"');
  await ctrl('x'); await key('b'); await text('faces'); await key('Enter'); await mode('faces');
  await commandByName('dunnet');
  await mode('*dungeon*');
  await wait(`paint.rows.some(row => row.text === '>')`);
  assert.ok(await js(`(() => {
    const box = id => document.querySelector(id).getBoundingClientRect();
    const row = paint.rows.findIndex(row => row.text === '>');
    const cell = box('#measure'), canvas = box('#buffer'), cursor = box('#lines .cursor');
    return Math.abs(cursor.top - canvas.top - row * cell.height) < 1 &&
      Math.abs(cursor.left - canvas.left - cell.width) < 1;
  })()`), 'Point is directly after the Dunnet prompt');
  await testBrowserMcp(site, page);
  assert.deepEqual(browser.errors, []);
  console.log('mirimacs Worker, browser shortcuts, Unicode editing, file round trip and MCP passed.',
    'Ready observed at', Math.round(firstFrame), 'ms from navigation (50 ms polling).');
} catch (error) {
  if (page) console.error(await page.evaluate(`({state: document.body?.dataset.state, focus: document.activeElement?.id,
    screen: document.querySelector('#editor')?.innerText, events: globalThis.editorEvents?.slice(-5)})`));
  throw error;
} finally {
  server.close();
  await browser?.close();
}
