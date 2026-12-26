// Exercise CodeMirror against the actual in-worker language server.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import path from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {pathToFileURL} from 'node:url';
import {openBrowser} from './editor-browser.mjs';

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
    const ready = 'document.querySelector("#source")?.dataset.lsp === "ready" && !document.querySelector("#evaluate").disabled';
    await wait(ready);
    const clj = await js('document.title.includes("Clojure")');
    const source = 'document.getElementById("source")';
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
      assert.equal(await js('document.getElementById("reindent") === null'), true);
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

      const select = (start, end = start) => js(source + '.setSelectionRange(' + start + ',' + end + ')');
      const expectInput = text => wait(source + '.value === ' + JSON.stringify(text));
      const reindent = () => key('\\', 'Backslash', 220, 3);
      const undo = () => key('z', 'KeyZ', 90);
      // The local mode can handle LET immediately. In a FLET definition
      // the language server moves the body out from under the lambda list.
      for (const [prefix, closing, width] of [['(let ((x 1))', ')', 2], ['(flet ((foo (x)', ')))', 9]]) {
        await set(prefix + closing);
        await select(prefix.length);
        await key('Enter', 'Enter', 13, 0);
        const body = prefix + '\n' + ' '.repeat(width);
        await expectInput(body + closing);
        assert.equal(await js(source + '.selectionStart'), body.length, 'Cursor before the closing parentheses');
        await undo();
        await expectInput(prefix + closing);
      }

      const first = '(let ((x 1))\n(+ x 2))', second = '(cl:LET* ((y 3))\n(+ y 4))';
      const original = first + '\n' + second, formatted = original.replaceAll('\n(+', '\n  (+');
      const start = first.indexOf('(+'), end = first.length - 1;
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
      const newer = original.replace('(+ x 2)', '(car x x)');
      await js('document.getElementById("reindent").click(); ' + source + '.value = ' + JSON.stringify(newer));
      await wait('document.querySelector("#source .cm-lintRange-warning")?.textContent === "car"');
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
    console.log(file, 'offline Emacs keys, completion docs, hover, signatures, diagnostics, definition, highlighting, scrolling and fresh sessions passed.');
  }
  assert.deepEqual(browser.errors, []);
} finally {await browser.close();}
