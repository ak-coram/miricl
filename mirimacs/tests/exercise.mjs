// Runs in Node and inside a fresh Chromium Worker after the page UI exits.
export async function exercise({base, target, editorSource, nativeSource, charsetSource, directorySource, threadSources, facesSource,
  languagesSource, oclosureSource, historySource, directory, processUnavailable}) {
  const {openEditor} = await import(new URL('host.mjs', base));
  const image = new URL('mirimacs-' + target + '.wasm', base);
  const started = performance.now();
  const editor = await openEditor({target, image, directory, rows: 24, columns: 80});
  const ready = performance.now() - started;
  let frame = editor.frame;
  const check = (condition, name) => {
    if (!condition) throw Error(name + ' ' + JSON.stringify(frame));
  };
  async function send(...keys) {
    for (const key of keys)
      frame = await editor.dispatch(...(typeof key === 'string' ? ['key', key] : ['text', key.text]));
  }
  try {
    if (target === 'browser') {
      const {value} = await editor.vm.evaluateElisp(processUnavailable, {mode: 'native', file: 'process.unavailable.el'});
      check(/Subprocesses/u.test(value), 'Browser process error');
    }
    const {value} = await editor.vm.evaluateElisp(editorSource, {mode: 'native', file: 'editor.el'});
    check(value === ':' + target, 'Unexpected build target ' + value);
    await editor.vm.evaluateAsync(nativeSource, {source: '/tests/native.lisp', eof: true});
    const dirs = await editor.vm.evaluateElisp(directorySource, {mode: 'native', file: '/tests/directories.el'});
    check(dirs.value === 'directories-ok', 'Create private directories');
    const mapped = await editor.vm.evaluateElisp(charsetSource, {mode: 'native', file: '/tests/charset-map.el'});
    check(mapped.value === 'charset-map-ok', 'Lazy charset mappings');
    for (const [file, source, expected] of threadSources) {
      const {value} = await editor.vm.evaluateElisp(source, {mode: 'native', file, lexical: true});
      check(value === expected, 'Green threads in ' + file);
    }
    await send('C-c');
    check(frame.echo === 'Before redisplay', 'Pre-redisplay callback');
    await send('e');
    check(frame.echo === 'mirimacs-test-signal error', 'Command error and recovery');
    await send('C-c', 'w');
    check(frame.echo.includes('Queued from a hook'), 'Warning queued by the post-command hook');
    await send('C-c', 't');
    check(frame.lines[0] === 'λ', 'Live interactive function');
    await send('M-x', {text: 'emacs-vers'}, 'TAB');
    check(frame.echo === 'M-x emacs-version', 'Complete an installed command');
    await send('RET');
    check(frame.echo.includes('GNU Emacs 31.1') && frame.echo.includes(target), 'Version command');
    await send('M-:', {text: '(+ 40 2)'}, 'RET');
    check(frame.echo === '42', 'Live evaluation');
    await send('M-:', {text: '(eq (current-thr'}, 'TAB', {text: ') main-thread)'}, 'RET');
    check(frame.echo === 't', 'Main thread identity after editor callbacks');
    await send('C-h', 'e');
    check(frame.mode.includes('*Messages*') && frame.lines.includes('42'), 'View previous messages');
    await send('C-x', 'b', {text: '*scra'}, 'TAB', 'RET');
    check(frame.mode.includes('*scratch*'), 'Complete a buffer name');
    await send('C-a', 'C-SPC', 'C-e');
    check(frame.region.from === 0 && frame.region.to === 1, 'Visible active region');
    await send('C-w', 'C-y', 'C-y');
    check(!frame.region && frame.lines[0] === 'λλ', 'Mark, kill and yank');
    await send('RET', {text: 'one two three'}, 'M-b');
    check(frame.column === 8, 'Word motion');
    await send('C-a', 'C-s', {text: 'two'}, 'RET');
    check(frame.column === 7, 'Incremental search');
    await send('C-r', {text: 'one'}, 'C-g');
    check(frame.column === 7, 'Abort search');
    await send('C-x', 'C-c');
    check(!frame.quit && frame.row > 24, 'Unsaved changes must prompt');
    await send('C-g', 'C-x', 'b', {text: 'lines'}, 'RET');
    check(frame.mode.includes('lines') && frame.lines[0] === '', 'Switch buffer');
    await send('<f5>');
    check(frame.lines[0] === 'λ', 'Translated command sequence');
    await send('<f6>');
    check(frame.lines[0] === '', 'Translation function');
    await send('M-x', {text: 'cua-mode'}, 'RET');
    check(/enabled/iu.test(frame.echo), 'Enable CUA mode');
    await send({text: 'hello'}, 'C-a', 'C-SPC', 'C-e', 'C-c', 'C-v');
    check(frame.lines[0] === 'hellohello', 'CUA copy and yank');
    await send('C-a', 'C-SPC', 'C-e', {text: 'new'});
    check(frame.lines[0] === 'new' && !frame.region, 'Paste replaces CUA selection');
    await send('C-a', 'C-SPC', 'C-e', 'C-x', 'C-v', 'C-z');
    check(frame.lines[0] === '', 'CUA kill, yank and undo');
    await send('M-x', {text: 'cua-mode'}, 'RET');
    check(/disabled/iu.test(frame.echo), 'Disable CUA mode');
    await send('C-x', 'C-f', {text: 'sample.el'}, 'RET');
    check(frame.mode.includes('sample.el') && frame.mode.includes('Elisp'), 'Automatic Emacs Lisp mode');
    await send({text: '(buffer-substring-no-prop'}, 'M-TAB');
    check(frame.lines[0] === '(buffer-substring-no-properties', 'Complete an Elisp function at point');
    await send('C-a', 'C-k');
    const form = '(defun f (x) (if x 123 "string")) ;; hello';
    await send({text: form});
    check(JSON.stringify(frame.faces?.[0]) === JSON.stringify([
      1, 6, 'font-lock-keyword-face', 7, 8, 'font-lock-function-name-face',
      23, 31, 'font-lock-string-face', 34, 37, 'font-lock-comment-delimiter-face',
      37, 42, 'font-lock-comment-face',
    ]), 'Font Lock keyword faces');
    await send('C-a', 'x');
    check(frame.faces?.[0][0] === 2, 'Refontify edited line');
    await send('DEL', 'M-x', {text: 'font-lock-mode'}, 'RET');
    check(!frame.faces && frame.lines[0] === form, 'Clear generated faces');
    await send('M-x', {text: 'font-lock-mode'}, 'RET', 'C-e', {text: '\n"first\nsecond"\n;; comment'});
    check(frame.faces?.[2]?.includes('font-lock-string-face') &&
      frame.faces[3]?.includes('font-lock-comment-face'), 'Multiline syntax');
    await send('C-p', 'C-p', 'C-a', 'C-d');
    check(!frame.faces?.[2]?.includes('font-lock-string-face') || frame.faces[2][0] > 0,
      'Refontify after removing opening quote');
    await send('C-p', 'C-a', 'C-x', '2');
    check(frame.windows?.length === 1 && frame.windows[0].y === frame.height &&
      frame.height + frame.windows[0].height === 25, 'Split below');
    await send('C-e', 'C-x', 'o');
    check(frame.y > 0 && frame.column === 0 && frame.windows[0].column === form.length,
      'Independent window points');
    await send('x', 'C-x', '3');
    check(frame.windows?.length === 2 && frame.windows.every(win => win.lines[0] === ('x' + form).slice(0, win.width))
      && frame.windows.some(win => win.y === frame.y && win.x === frame.width), 'Nested split and shared edit');
    frame = await editor.dispatch('resize', '', 100, 30);
    check(frame.windows.some(win => win.width === 100) &&
      frame.windows.some(win => win.x + win.width === 100 && win.y + win.height === 31), 'Resize splits');
    frame = await editor.dispatch('point', '0,1,0');
    check(frame.y === 0 && frame.column === 1, 'Select window by position');
    frame = await editor.dispatch('drag-mouse-1', '0,9,0;0,2,0');
    check(frame.column === 2 && frame.region?.from === 2 && frame.region.to === 9, 'Drag backwards');
    frame = await editor.dispatch('point', '0,1,0');
    check(!frame.region && frame.column === 1, 'Click clears the region');
    await send('C-x', 'o', 'C-x', 'b', {text: 'lines'}, 'RET');
    check(frame.mode.includes('lines') && frame.windows.every(win => win.mode.includes('sample.el')),
      'Switch buffer in the selected window');
    await send('C-x', '0');
    check(frame.windows?.length === 1, 'Delete window');
    await send('C-x', '1');
    check(!frame.windows, 'Delete other windows');
    await send('C-h', 'h');
    check(frame.lines[0].includes('ways to write a "hello"') && frame.lines.some(line => line.includes('Grüß Gott')),
      'View the installed enriched HELLO file');
    await send('q');
    check(frame.mode.includes('sample.el'), 'Quit the HELLO view');
    await send('C-x', 'b', {text: 'lines'}, 'RET');
    await send('TAB', 'x', 'M-m');
    check(frame.column === 1 && frame.lines[0] === '\tx', 'Tab key and indentation');
    await send('M-\\');
    check(frame.column === 0 && frame.lines[0] === 'x', 'Delete horizontal space');
    await send('C-d');
    const text = 'abcd'.repeat(25000);
    await send({text});
    check(frame.column < 80 && frame.lines[0].length <= 80, 'Clip long lines');
    await send('C-a', 'z', 'C-e');
    check((await editor.dispatch('export')).text === 'z' + text, 'Edit long lines');
    await send('RET', {text: 'x\n'.repeat(1000)}, 'C-p');
    check(frame.lines.length === 24 && frame.lines[frame.row] === 'x', 'Scrolled viewport');
    frame = await editor.dispatch('wheel', '-1000');
    check(frame.lines[0] === 'z' + text.slice(0, 79) && frame.row === 23, 'Wheel scroll and keep point visible');
    const languages = await editor.vm.evaluateElisp(languagesSource, {mode: 'native', file: '/tests/languages.el'});
    check(languages.value === 'languages-ok', 'Multilingual libraries and Emacs character codes');
    const faces = await editor.vm.evaluateElisp(facesSource, {mode: 'native', file: '/tests/faces.el'});
    check(faces.value === 'faces-ok', 'Face attributes');
    const closures = await editor.vm.evaluateElisp(oclosureSource, {mode: 'native', file: '/tests/oclosure.el'});
    check(closures.value === 'oclosure-ok', 'Open closures');
    const {output: history} = await editor.vm.evaluateAsync(historySource, {source: '/tests/history.lisp', eof: true});
    return {target, ready, history};
  } catch (error) {
    throw Error((error.output?.slice(-500) ?? '') + (error.diagnostic?.text ?? error.message));
  } finally {await editor.close();}
}
