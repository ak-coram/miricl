// Exercise CodeMirror against the actual in-worker language server.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {pathToFileURL} from 'node:url';
import {openBrowser} from './editor-browser.mjs';
import {entry as jsEntry, files as jsFiles, javascriptCaller} from './lsp/js-definition.mjs';
import {startHost, testPorts} from './repl-bridge-fixture.mjs';

const ready = 'document.querySelector("#source")?.dataset.lsp === "ready" && !document.querySelector("#evaluate").disabled';
const source = 'document.getElementById("source")';

async function projectNavigation(browser, file, clj) {
  const project = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-worksheet-'));
  let host, page;
  try {
    const sources = 'src α', name = clj ? 'transform' : 'lsp-project-transform';
    const clojureFixture = file => readFileSync(new URL('../miriclj/tests/' + file, import.meta.url), 'utf8');
    const input = clj ? clojureFixture('lint-caller.clj').replace(/\r\n?/gu, '\n') : '(lsp-project-transform 1 2)';
    const fixture = clj
      ? clojureFixture('lint-provider.clj')
      : readFileSync(new URL('./lsp/project-provider.lisp', import.meta.url), 'utf8').split(/^;;; \w+\r?\n/mu)[2];
    const filename = clj ? 'lint/provider.clj' : 'provider #1.lisp';
    const write = async (name, text) => {
      const location = path.join(project, name);
      await fs.mkdir(path.dirname(location), {recursive: true});
      await fs.writeFile(location, text);
    };
    await fs.copyFile(file, path.join(project, 'index.html'));
    const manifest = path.join(project, 'deps.edn');
    if (clj) {
      await write('deps.edn', '{:paths ["' + sources + '"]}');
      // The same require resolves at the project root without deps.edn.
      await write(filename, fixture);
      await write(sources + '/sample/work.clj', clojureFixture('kondo/fixtures/completion-provider.clj'));
    }
    const provider = sources + '/' + filename;
    await write(provider, fixture.replace(/\r?\n/gu, '\r\n'));
    for (const [name, text] of Object.entries(jsFiles)) await write(name, text);
    host = await startHost('node', process.env.MIRICL_TEST_REPL ?? 'miricl-repl.wasm', 'dev-server', project);
    const url = 'http://127.0.0.1:' + testPorts.http + '/';
    page = await browser.open(url + '?dev=' + testPorts.websocket);
    const {wait, evaluate, command} = page;
    await wait(ready);
    const matches = (query = name) => evaluate(source + '.client.request("workspace/symbol", {query:' + JSON.stringify(query) +
      '}).then(items => items.map(item => item.location.uri))');
    // Neither server should discover unopened sources from a directory scan.
    assert.deepEqual(await matches(), []);
    const select = (text, cursor) => evaluate(source + '.value = ' + JSON.stringify(text) + '; ' + source + '.focus(); ' +
      source + '.setSelectionRange(' + cursor + ',' + cursor + ')');
    const press = async (key, windowsVirtualKeyCode) => {
      for (const type of ['keyDown', 'keyUp'])
        await command('Input.dispatchKeyEvent', {type, key, code: key, windowsVirtualKeyCode});
    };
    const preview = 'document.querySelector("#project-definition[open]")';
    if (clj) {
      const cursor = input.indexOf(name) + 2;
      await select(input, cursor);
      await press('F12', 123);
      await wait(preview + ' && getSelection().toString() === ' + JSON.stringify(name));
      assert.ok((await evaluate(preview + '.querySelector("h2").textContent')).includes(provider));
      assert.equal(await evaluate(preview + '.querySelector(".cm-content").isContentEditable'), false);
      await press('Escape', 27);
      await wait('!' + preview);
      assert.equal(await evaluate(source + '.value'), input);
      assert.equal(await evaluate(source + '.selectionStart'), cursor);
      assert.equal(await evaluate('document.querySelector("#history").childElementCount'), 0);
      assert.deepEqual(await matches(), ['file:///project/' + encodeURIComponent(sources) + '/' + filename]);
      assert.deepEqual(await matches('probe-one'), [], 'An unrelated namespace on :paths stays unopened');
      await write(provider, '; moved\n' + fixture);
      await press('F12', 123);
      await wait(preview + ' && getSelection().toString() === ' + JSON.stringify(name));
      await evaluate(preview + '.querySelector("button").click()');
      await wait('!' + preview);
      await fs.unlink(manifest);
      await press('F12', 123);
      await wait(preview + ' && getSelection().toString() === ' + JSON.stringify(name));
      assert.ok((await evaluate(preview + '.querySelector("h2").textContent')).startsWith(filename));
      await press('Escape', 27);
      await wait('!' + preview);
      assert.deepEqual(await matches(), ['file:///project/' + filename]);
      assert.deepEqual(await matches('probe-one'), []);
    } else {
      const local = fixture.replace(/\r\n?/gu, '\n') + '\n' + input;
      await select(local, local.lastIndexOf(name) + 2);
      await press('F12', 123);
      await wait(source + '.selectionStart === ' + local.indexOf(name));
      assert.equal(await evaluate(source + '.value'), local);
      assert.ok(await evaluate('!' + preview));
    }
    const caller = (await javascriptCaller(clj ? '.clj' : '.lisp')).replace(/\r\n?/gu, '\n');
    const member = caller.indexOf('render', caller.indexOf(clj ? 'w/render' : 'module-export'));
    assert.ok(member >= 0);
    await select(caller, member + 2);
    await press('F12', 123);
    await wait(preview + ' && getSelection().toString() === "render"');
    assert.ok((await evaluate(preview + '.querySelector("h2").textContent')).includes(jsEntry));
    assert.ok(await evaluate('!' + preview + '.querySelector(".cm-content [class*=tok-]")'));
    await press('Escape', 27);
    await wait('!' + preview);
    assert.equal(await evaluate(source + '.value'), caller);
    assert.equal(await evaluate('document.querySelector("#history").childElementCount'), 0);
    if (!clj) assert.deepEqual(await matches(), []);
    // A worksheet served without the development bridge has no file access.
    await command('Page.navigate', {url});
    await wait('!location.search && ' + ready);
    assert.deepEqual(await matches(), []);
    console.log(file, 'F12 navigation, read-only JavaScript preview and scratch isolation passed.');
  } finally {
    await page?.close();
    await host?.close();
    await fs.rm(project, {recursive: true, force: true});
  }
}

const browser = await openBrowser();
const files = process.argv.slice(2);
if (!files.length) files.push('repl/build/miricl.html', 'repl/build/miriclj.html');
try {
  for (const file of files) {
    const page = await browser.open('about:blank');
    const {command, evaluate: js, wait} = page;
    await command('Network.enable');
    await command('Network.emulateNetworkConditions',
      {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
    await command('Page.navigate', {url: pathToFileURL(path.resolve(file)).href});
    await wait(ready);
    const clj = await js('document.title.includes("Clojure")');
    const value = () => js(source + '.value');
    const key = async (key, code, windowsVirtualKeyCode, modifiers = 2) => {
      for (const type of ['keyDown', 'keyUp'])
        await command('Input.dispatchKeyEvent', {type, key, code, windowsVirtualKeyCode, modifiers});
    };
    const insert = text => command('Input.insertText', {text});
    const submit = () => key('Enter', 'Enter', 13);
    const set = text => js(source + '.value = ' + JSON.stringify(text) + '; ' + source + '.focus()');
    assert.equal(await value(), '');
    assert.equal(await js('document.querySelector("#shelf").getClientRects().length'), 0);
    await js(source + '.focus()');
    await insert('first\nsecond');
    await key('a', 'KeyA', 65);
    assert.equal(await js(source + '.selectionStart'), 6, 'Emacs beginning of line');
    await key('k', 'KeyK', 75);
    assert.equal(await value(), 'first\n', 'Emacs kill line');
    await key('p', 'KeyP', 80);
    await key('e', 'KeyE', 69);
    assert.equal(await js(source + '.selectionStart'), 5, 'Emacs previous line and end of line');

    const example = clj
      ? readFileSync(new URL('../miriclj/tests/kondo/fixtures/undefined.clj', import.meta.url), 'utf8')
        .split('\n').find(line => line.includes('asdasda'))
      : readFileSync(new URL('lsp/cl-resolution.lisp', import.meta.url), 'utf8').split(/^;;; \w+\r?\n/mu)[1];
    await set(example);
    const markers = '[...document.querySelectorAll("#source .cm-lintRange")].map(el => el.textContent)';
    await wait(markers + '.includes("sdasdasds")');
    assert.deepEqual(await js(markers), ['asdasda', 'sdasdasds']);

    // Sharing a lint example must work without ever submitting it.
    await js(`Object.defineProperty(navigator, 'clipboard', {configurable: true,
      value: {writeText: url => {window.sharedLink = url;}}});
      document.querySelector('#share').click()`);
    await wait('!!window.sharedLink');
    const linked = await browser.open(await js('window.sharedLink'));
    try {
      await linked.wait('document.querySelector("#source")?.dataset.lsp === "ready"');
      assert.equal(await linked.evaluate(source + '.value'), example);
      await linked.wait(markers + '.includes("sdasdasds")');
      assert.deepEqual(await linked.evaluate(markers), ['asdasda', 'sdasdasds']);
      assert.equal(await linked.evaluate('document.querySelector("#history").childElementCount'), 0);
      assert.equal(await linked.evaluate('document.querySelector("#resume-bar").hidden'), true);
      assert.equal(await linked.evaluate('document.querySelector("#evaluate").disabled'), false);
    } finally {await linked.close();}

    if (clj) {
      const fixture = name => readFileSync(new URL('../miriclj/tests/kondo/fixtures/' + name + '.clj',
        import.meta.url), 'utf8');
      await set(fixture('duplicate'));
      await wait('document.querySelector("#source .cm-lintRange-error")?.textContent === ":duplicate"');
      await set(fixture('repaired'));
      await wait('!document.querySelector("#source .cm-lintRange")');
    } else {
      await set('(loop :for x :in xs :do (format t "~A"))');
      await wait('document.querySelector("#source .cm-lintRange-warning")?.textContent === "~A"');
      await set('(loop :for x :in xs :do (format t "~A" x))');
      await wait('!document.querySelector("#source .cm-lintRange")');
    }

    {
      const select = (start, end = start) => js(source + '.setSelectionRange(' + start + ',' + end + ')');
      const expectInput = text => wait(source + '.value === ' + JSON.stringify(text));
      const reindent = () => key('\\', 'Backslash', 220, 3);
      const undo = () => key('z', 'KeyZ', 90);
      if (clj) {
        const aligned = readFileSync(new URL('lsp/destructure.clj', import.meta.url), 'utf8')
          .trimEnd().replaceAll('\r\n', '\n');
        const input = aligned.replace(/^ +d e f/mu, '       d e f');
        await set(input);
        await select(input.indexOf('d e f'));
        await reindent();
        await expectInput(aligned);
        assert.equal(await js(source + '.selectionStart'), aligned.indexOf('d e f'));
        await undo();
        await expectInput(input);
        await js('document.getElementById("reindent").click()');
        await expectInput(aligned);
        const joined = aligned.replace(/\n +d e f/u, 'd e f');
        await set(joined);
        await select(joined.indexOf('d e f'));
        await key('Enter', 'Enter', 13, 0);
        await expectInput(aligned);
        assert.equal(await js(source + '.selectionStart'), aligned.indexOf('d e f'));
        await undo();
        await expectInput(joined);
      }

      // Enter keeps the cursor ahead of the closing delimiters. The
      // server may need to correct the local stream mode's indentation.
      const examples = clj ? [['(let [x 1]', ')', 2], ['(defn scale [x]', ')', 2]]
        : [['(let ((x 1))', ')', 2], ['(flet ((foo (x)', ')))', 9]];
      for (const [prefix, closing, width] of examples) {
        await set(prefix + closing);
        await select(prefix.length);
        await key('Enter', 'Enter', 13, 0);
        const body = prefix + '\n' + ' '.repeat(width);
        await expectInput(body + closing);
        assert.equal(await js(source + '.selectionStart'), body.length, 'Cursor before the closing parentheses');
        await undo();
        await expectInput(prefix + closing);
      }

      const first = clj ? '(let [x 1]\n(+ x 2))' : '(let ((x 1))\n(+ x 2))';
      const second = clj ? '(clojure.core/let [y 3]\n(+ y 4))' : '(cl:LET* ((y 3))\n(+ y 4))';
      await set(first.replace('\n', '\n\t'));
      await js('document.getElementById("reindent").click()');
      await expectInput(first.replace('\n', '\n  '));
      const original = first + '\n' + second, formatted = original.replaceAll('\n(+', '\n  (+');
      const start = first.indexOf('(+'), end = first.length - 1;
      await set(original);
      await select(start + 3);
      const selected = `((input) => input.value.slice(input.selectionStart, input.selectionEnd))(${source})`;
      for (const text of ['x', '(+ x 2)', first, original]) {
        await key('i', 'KeyI', 73);
        await wait(selected + ' === ' + JSON.stringify(text));
      }
      await key('u', 'KeyU', 85);
      await wait(selected + ' === ' + JSON.stringify(first));
      // Dispatch two commands before the worker can answer either.
      await select(start + 3);
      await js(`for (let i = 0; i < 2; i++)
        ${source}.view.contentDOM.dispatchEvent(new KeyboardEvent('keydown',
          {key:'i', code:'KeyI', ctrlKey:true, bubbles:true, cancelable:true}))`);
      await wait(selected + ' === "(+ x 2)"');

      // Fold the first form, then reopen it. The input and the second
      // form remain intact even when the first body is hidden.
      await select(0);
      const marker = 'document.querySelector("#source .cm-foldGutter [title=\\"Fold line\\"]")';
      await wait('!!' + marker);
      await js(marker + '.click()');
      await wait('!!document.querySelector("#source .cm-foldPlaceholder")');
      assert.equal(await value(), original);
      await js('document.querySelector("#source .cm-foldPlaceholder").click()');
      await wait('!document.querySelector("#source .cm-foldPlaceholder")');
      assert.equal(await value(), original);
      await js(marker + '.click()');
      await wait('!!document.querySelector("#source .cm-foldPlaceholder")');
      await js(source + '.view.dispatch({changes: {from: 0, to: 1}})');
      await wait('!document.querySelector("#source .cm-foldPlaceholder")');
      assert.equal(await value(), original.slice(1));
      await set(original);

      await select(start);
      await reindent();
      await expectInput(original.replace('\n(+', '\n  (+'));
      assert.equal(await js(source + '.selectionStart'), start + 2);
      await undo();
      await expectInput(original);
      await select(end, start);
      await reindent();
      await expectInput(original.replace('\n(+', '\n  (+'));
      assert.deepEqual(await js('((s) => [s.anchor, s.head])(' + source + '.view.state.selection.main)'),
        [end + 2, start + 2], 'Reindenting keeps a backward selection on its original text');
      await key('F', 'KeyF', 70, 9);
      await expectInput(formatted);
      await set(original);
      await js('document.getElementById("reindent").click()');
      await expectInput(formatted);
      await undo();
      await expectInput(original);

      // Replace the input before the worker can answer. Wait for the
      // replacement's own diagnostics before inspecting its indentation.
      const newer = original.replace('(+ x 2)', clj ? '{:duplicate x :duplicate x}' : '(car x x)');
      await js('document.getElementById("reindent").click(); ' + source + '.value = ' + JSON.stringify(newer));
      await wait(markers + '.includes(' + JSON.stringify(clj ? ':duplicate' : 'car') + ')');
      assert.equal(await value(), newer, 'A stale formatting reply must leave a newer input alone');
    }

    const definition = clj ? '(defn worksheet-double "Double the value." [x] (* 2 x))'
      : '(defun worksheet-double (x) "Double the value." (* 2 x))';
    await set(definition);
    await submit();
    await wait('document.querySelector("#history li .entry-time") && ' + ready);
    assert.equal(await js('document.querySelector("#history .error")?.textContent'), undefined);
    await set('(worksheet-dou');
    await wait('document.querySelector("#source .cm-lintRange") !== null');
    await key(' ', 'Space', 32);
    await wait('document.querySelector(".cm-tooltip-autocomplete")?.textContent.includes("worksheet-double")');
    await wait('document.querySelector(".cm-lsp-completion-documentation")?.textContent.includes("Double the value.")');
    // CodeMirror ignores acceptance keys immediately after opening the menu.
    await delay(150);
    await key('Enter', 'Enter', 13, 0);
    assert.equal(await value(), '(worksheet-double');
    await insert(' 21)');
    await wait('!document.querySelector("#source .cm-lintRange")');
    await submit();
    await wait('document.querySelector("#history li:last-child pre:not(.input) .tok-number")?.textContent === "42"');
    assert.equal(await js('document.querySelector("#history li:last-child .input .tok-number").textContent'), '21');
    const form = await value();
    await set(definition + '\n' + form);
    await js(source + '.setSelectionRange(' + (definition.length + 4) + ', ' + (definition.length + 4) + ')');
    await key('F12', 'F12', 123, 0);
    await wait(source + '.selectionStart === ' + definition.indexOf('worksheet-double'));

    // The operator, its signature and help all come from the live VM.
    const operator = clj ? 'miriclj/js-export' : 'js:from-js';
    const help = JSON.stringify(clj ? 'named export' : 'double floats and BigInts');
    await set('(' + operator);
    await insert(' ');
    await wait(`document.querySelector(".cm-lsp-signature-documentation")?.textContent.includes(${help})`);
    await set('(' + operator + ')');
    const rect = await js(source + '.view.coordsAtPos(4)');
    await command('Input.dispatchMouseEvent', {type: 'mouseMoved', x: rect.left, y: (rect.top + rect.bottom) / 2});
    await wait(`document.querySelector(".cm-lsp-hover-tooltip")?.textContent.includes(${help})`);

    // Whitespace must be in the actual result, independent of CSS wrapping.
    const numbers = Array.from({length: 40}, (_, i) => i + 100).join(' ');
    await set(clj ? '[' + numbers + ']' : "'(" + numbers + ')');
    await submit();
    const result = 'Array.from(document.querySelectorAll("#history li:last-child pre:not(.input)"), p => p.textContent).join("\\n")';
    await wait(result + '.includes("139")');
    assert.match((await js(result)).trim(), /\d\s*\n\s*\d/u, 'Browser results are pretty-printed');

    for (const width of [1150, 360]) {
      await command('Emulation.setDeviceMetricsOverride', {width, height: 720, deviceScaleFactor: 1, mobile: width === 360});
      await set('; long form\n'.repeat(60) +
        (clj ? '(do (println "streamed") (+ 3 4))' : '(progn (write-line "streamed") (+ 3 4))'));
      await submit();
      await wait(result + '.trim().endsWith("7") && ' + result + '.includes("streamed") && document.querySelector("#history li:last-child .entry-time")');
      await wait('((h) => Math.abs(h.scrollHeight - h.scrollTop - h.clientHeight) <= 1)(document.querySelector("#history"))');
      assert.ok(await js(`(() => {
        const input = document.querySelector('#source').getBoundingClientRect();
        const history = document.querySelector('#history');
        return history.scrollTop > 0 && input.top >= 0 && input.height > 0 &&
          input.bottom < history.getBoundingClientRect().top && document.documentElement.scrollHeight <= innerHeight;
      })()`), 'Only the transcript scrolls past the input at width ' + width);
    }
    await page.reload();
    await wait(ready);
    assert.equal(await value(), '');
    assert.equal(await js('document.querySelector("#history").childElementCount'), 0);
    await js('document.querySelector("#saved-button").click(); document.querySelector(".session-delete").click()');
    assert.equal(await js('document.querySelectorAll(".session-open").length'), 0);
    await page.reload();
    await wait(ready);
    assert.equal(await js('document.querySelectorAll(".session-open").length'), 0, 'Deletion persists');
    await page.close();
    console.log(file, 'offline editing, indentation, selection, folding, completion, hover, signatures, diagnostics, definition, highlighting, scrolling and fresh sessions passed.');
    await projectNavigation(browser, file, clj);
  }
  assert.deepEqual(browser.errors, []);
} finally {await browser.close();}
