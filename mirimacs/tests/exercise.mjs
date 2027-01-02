// Runs in Node and inside a fresh Chromium Worker after the page UI exits.
export async function exercise({base, target, editorSource, nativeSource, charsetSource, directorySource, threadSources, facesSource,
  languagesSource, oclosureSource, historySource, webSource, webInputSource, webSearchSource,
  eglotSource, lspSource, inferiorLispSource, sessionsSource,
  directory, processUnavailable, expressions}) {
  const {openEditor} = await import(new URL('host.mjs', base));
  const {displayTimers} = await import(new URL('display.mjs', base));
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
    // Record attempts as well as failures. A library may catch a file error.
    const host = editor.vm.javascript.imports.mirimacs, source = host.source;
    const unexpected = new Set();
    let readingSource = false;
    host.source = async name => {
      if (readingSource && name === 'language/ethiopic.el') return source(name);
      unexpected.add(name);
      throw Error('Unexpected library source read ' + name);
    };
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
    let intermediate;
    editor.onRedisplay = view => {intermediate = view;};
    await send('C-c', 't');
    editor.onRedisplay = undefined;
    check(intermediate?.lines[0] === 'λ' && frame.lines[0] === 'λ' && !frame.echo,
      'Explicit redisplay during an interactive function and subsequent frame');
    const startedQuit = Promise.withResolvers();
    editor.onRedisplay = view => {if (view.echo === 'Waiting for quit') startedQuit.resolve(true);};
    const running = send('C-c', 'q');
    // The command sets C-k as the quit character on a controlling
    // terminal. The browser keeps C-g.
    const [quit, ordinary] = target === 'node' ? [11, 7] : [7, 11];
    check(await Promise.race([startedQuit.promise, running]) && !editor.interrupt(ordinary) &&
      editor.interrupt(quit) && editor.interrupt(), 'Request a quit twice before the command resumes');
    await running;
    editor.onRedisplay = undefined;
    check(frame.echo === 'Caught deferred quit' && !editor.interrupt(), 'Unwind before handling a deferred quit');
    await send('C-c', 'j', 'C-c');
    check(frame.timerDelay === 0, 'Request an idle wakeup after input');
    frame = await editor.dispatch('timer');
    const style = frame.faces?.[0]?.[2];
    check(style?.[0] === 'font-lock-string-face' && style[1] != null,
      'Merge overlay foreground and background on an idle callback');
    const beforeHelp = frame.column;
    if (target === 'browser') {
      check(frame.hover?.[0]?.length && await editor.dispatch('help-echo', '0,0,0') === 'Overlay help',
        'Call help with the hovered window, highest priority overlay and position');
    }
    await send('j');
    check(!frame.faces?.[0]?.length && !frame.hover?.[0]?.length &&
      frame.lines[0] === 'λ' && frame.column === beforeHelp,
      'Retain the key prefix and redraw after removing overlays');
    await send('M-x', {text: 'emacs-twø/one--v'}, 'left', 'M-DEL', 'M-DEL');
    check(frame.echo === 'M-x emacs-v' && frame.column === 'M-x emacs-'.length && frame.lines[0] === 'λ',
      'Kill words before point in the M-x minibuffer');
    await send('C-e', {text: 'ers'}, 'TAB');
    check(frame.echo === 'M-x emacs-version', 'Complete an installed command');
    await send('RET');
    const revision = editor.vm.elispFunction('mirimacs--runtime-version')();
    check(frame.echo.includes('GNU Emacs 31.1') && frame.echo.includes(target) &&
      frame.echo.includes(revision), 'Show the running build revision');
    await send('M-x', {text: 'draft'}, 'M-p');
    check(frame.echo === 'M-x emacs-version', 'Recall the completed command name');
    await send('M-n');
    check(frame.echo === 'M-x draft', 'Restore the pending command after browsing history');
    await send('C-g', 'M-x', 'up');
    check(frame.echo === 'M-x emacs-version', 'Do not record an aborted command');
    await send('down');
    check(frame.echo === 'M-x ', 'Return to the empty M-x input');
    await send('C-g', 'M-x', {text: 'version'}, 'RET');
    check(frame.echo.includes(revision), 'Show the same build revision via M-x version');
    const [sum, hideCursor, showCursor, thread] = expressions.trimEnd().split(/\r?\n/u);
    await send('M-:', {text: sum}, 'RET');
    check(frame.echo === '42', 'Live evaluation');
    await send('M-:', {text: hideCursor}, 'M-p');
    check(frame.echo === 'Eval: ' + sum, 'Recall the last evaluated expression');
    await send('M-n');
    check(frame.echo === 'Eval: ' + hideCursor, 'Restore the expression being edited');
    await send('C-g', 'M-:', 'up');
    check(frame.echo === 'Eval: ' + sum, 'Skip aborted expressions in history');
    await send('down', {text: hideCursor}, 'RET');
    check(frame.cursorHidden, 'Hide the cursor in the selected window');
    await send('M-:');
    check(!frame.cursorHidden, 'Keep the minibuffer cursor visible');
    await send({text: showCursor}, 'RET');
    check(!frame.cursorHidden && frame.row === 0, 'Restore the cursor in the selected window');
    // The tab in the transcript requests minibuffer completion.
    const [prefixText, suffixText] = thread.split('\t');
    await send('M-:', {text: prefixText}, 'TAB', {text: suffixText}, 'RET');
    check(frame.echo === 't', 'Main thread identity after editor callbacks');
    await send('C-c', 'y', {text: 'ab'}, 'C-b', 'x', 'RET', 'q', 'RET');
    check(frame.echo.includes('Second: q [No match]'), 'Invalid completion keeps the prompt open');
    await send('DEL', 'o', 'TAB', 'RET');
    check(frame.echo === 'axb/ONE' && frame.lines[0] === 'λ', 'Two minibuffer reads in one command');
    await send('M-x', {text: 'mirimacs-test-reader'}, 'RET', 'b', 'RET', 't', 'TAB');
    check(frame.echo === 'Second: TWO', 'Read from a command invoked by name');
    await send('C-g');
    check(frame.echo === 'Quit' && frame.row === 0 && frame.lines[0] === 'λ', 'Quit an active reader');
    await send('C-x', '8', 'RET', {text: '03bb'});
    check(frame.echo === 'Insert character (Unicode name or hex): 03bb', 'Prompt for a Unicode character');
    await send('C-g');
    check(frame.lines[0] === 'λ' && frame.row === 0, 'Cancel Unicode insertion');
    await send('C-x', '8', "'", 'e');
    check(frame.lines[0] === 'λé', 'Translate a multi-event ISO prefix in the command loop');
    await send('DEL');
    await send('C-q');
    check(!editor.interrupt(), 'A suspended reader takes C-g as input');
    await send('C-g');
    check(frame.lines[0] === 'λ\x07', 'Quote C-g without leaving a pending quit');
    await send('DEL');
    await send('C-q', '1', '0', '1', 'RET', 'C-q', '1', '0', '2', 'x');
    check(frame.lines[0] === 'λABx', 'Quoted character entry, RET and unread terminating key');
    await send('DEL', 'DEL', 'DEL');
    await send('M-x', {text: 'set-input-method'}, 'RET', {text: 'French-pr'}, 'TAB');
    check(frame.echo.endsWith('french-prefix'), 'Complete a registered input method');
    await send('RET', "'");
    check(frame.lines[0] === "λ'" && frame.echo.includes("'"), 'Show Quail guidance between keystrokes');
    await send('e', "'", 'DEL', 'C-\\', 'C-\\', "'", 'e');
    check(frame.lines[0] === 'λéé', 'Translate, cancel and reactivate an input method');
    await send('C-\\', 'DEL', 'DEL');
    check(frame.lines[0] === 'λ', 'Deactivate the input method and resume editing');
    await send('C-u', 'C-\\', {text: 'draft'}, 'M-p');
    check(frame.echo.endsWith(': french-prefix'), 'Recall the last selected input method');
    await send('M-n');
    check(frame.echo.endsWith(': draft'), 'Restore the pending input method name');
    await send('C-g', 'M-x', {text: 'set-input-method'}, 'RET', 'up');
    check(frame.echo.endsWith(': french-prefix'), 'Skip aborted input method names');
    await send('C-g');
    await send('C-x');
    check(!frame.echo && frame.keyEcho && frame.echoDelay === 1000, 'Wait to echo a prefix key');
    const prefix = frame.keyEcho;
    frame = await editor.dispatch('echo-keys', prefix);
    check(frame.echo === 'C-x- (C-h for help)' && !frame.keyEcho, 'Echo incomplete command with help');
    await send('C-g');
    frame = await editor.dispatch('echo-keys', prefix);
    check(!frame.echo.startsWith('C-x-'), 'Discard a canceled prefix echo');
    await send('C-h', 'e');
    check(frame.mode.includes('*Messages*') && frame.lines.includes('42'), 'View previous messages');
    await send('C-x', 'b', {text: '*scra'}, 'TAB', 'RET');
    check(frame.mode.includes('*scratch*'), 'Complete a buffer name');
    await send('S-<left>');
    check(frame.column === 0 && frame.region?.from === 0 && frame.region.to === 1, 'Shift selection');
    await send('right');
    check(frame.column === 1 && !frame.region, 'Unshifted motion deactivates the temporary region');
    await send('C-a', 'C-SPC', 'C-e');
    check(frame.region.from === 0 && frame.region.to === 1, 'Visible active region');
    await send('C-w', 'C-y', 'C-y');
    check(!frame.region && frame.lines[0] === 'λλ', 'Mark, kill and yank');
    await send('RET', {text: 'one two three two'}, 'M-b', 'M-b');
    check(frame.column === 8, 'Word motion');
    // Both displays consume patches painted during Isearch as well as
    // the lazy highlights produced by its timer.
    const background = column => {
      const runs = frame.faces?.[1] ?? [];
      for (let i = 0; i < runs.length; i += 3)
        if (runs[i] <= column && column < runs[i + 1] && Array.isArray(runs[i + 2]))
          return runs[i + 2][1];
    };
    await send('C-a', 'C-s', 't', 'w', 'o');
    const active = background(4);
    check(active != null && background(6) === active && background(7) == null,
      'Highlight the current match immediately');
    frame = await editor.dispatch('timer');
    const other = background(14);
    check(other != null && other !== active, 'Distinguish other visible matches');
    await send('C-s');
    check(background(4) === other && background(14) === active, 'Move the current Isearch highlight');
    await send('C-g');
    check(frame.column === 0 && !frame.faces?.[1]?.length, 'Clear both highlights and return on quit');
    await send('C-s', {text: 'two'}, 'RET');
    check(frame.column === 7 && !frame.faces?.[1]?.length && frame.lines[1] === 'one two three two',
      'Paste into Isearch and accept without editing the buffer');
    await send('C-r', {text: 'one'});
    check(background(0) === active, 'Highlight a backward match');
    await send('C-g');
    check(frame.column === 7 && !frame.faces?.[1]?.length, 'Abort backward search');
    await send('M-x', {text: 'search-forward'}, 'RET', {text: 'three'}, 'RET');
    check(frame.column === 13, 'Run a nonincremental search by name');
    await send('M-x', {text: 're-search-backward'}, 'RET', {text: 'draft'}, 'M-p');
    check(frame.echo === 'RE search backward: three', 'Recall search input from the minibuffer history');
    await send('M-n');
    check(frame.echo === 'RE search backward: draft', 'Restore the pending regexp');
    await send('C-g');
    await send('C-x', 'C-c');
    check(!frame.quit && frame.row > 24, 'Unsaved changes must prompt');
    await send('C-g', 'C-x', 'b', {text: 'lines'}, 'RET');
    check(frame.mode.includes('lines') && frame.lines[0] === '', 'Switch buffer');
    await send('<f5>');
    check(frame.lines[0] === 'λ', 'Translated command sequence');
    await send('<f6>');
    check(frame.lines[0] === '', 'Translation function');
    const lines = 'one\ntwo\nthree';
    await send({text: lines}, 'M-<', 'C-u', '2', 'C-k');
    check(frame.lines[0] === 'three', 'Kill two lines including their newlines');
    await send('C-k', 'C-y');
    check(frame.lines.slice(0, 3).join('\n') === lines, 'Yank consecutive line kills as one entry');
    await send('M-<', 'C-u', '3', 'C-k');
    await send('C-x', '(', 'C-u', '2', 'b', 'C-x', ')', 'C-x', 'e', 'e');
    check(frame.lines[0] === 'bbbbbb', 'Record a numeric prefix and repeat a keyboard macro');
    await send('<f3>', 'x', 'C-g', '<f4>');
    check(frame.lines[0] === 'bbbbbbxbb', 'Cancel the new macro and keep the previous one');
    await send('<f3>', '<f3>', '<f4>', '<f4>');
    check(frame.lines[0] === 'bbbbbbxbb01', 'Insert and advance the keyboard macro counter');
    await send('C-a', 'C-k', 'x', 'C-x', 'z', 'z', 'y');
    check(frame.lines[0] === 'xxxy', 'Repeat a command with C-x z and z');
    await send('C-a', 'M-x', {text: 'keymap-local-set'}, 'RET', '<f7>');
    check(frame.echo === 'Set key <f7> locally to command: ', 'Describe a key in the next prompt');
    await send({text: 'forward-char'}, 'RET', '<f7>');
    check(frame.column === 1 && frame.lines[0] === 'xxxy', 'Invoke a new local binding');
    await send('M-x', {text: 'keymap-local-unset'}, 'RET', '<f7>', '<f7>');
    check(frame.column === 1 && frame.lines[0] === 'xxxy', 'Remove the local binding');
    await send('C-a', 'C-k', 'M-x', {text: 'mirimacs-test-button'}, 'RET');
    if (target === 'browser') {
      check(frame.hover?.[0]?.length, 'Text button inherits mouse properties from its category');
      await send('C-x');
      const help = await editor.dispatch('help-echo', '0,2,0');
      check(help.includes('mouse-2'), 'Resolve text button help');
      frame = await editor.dispatch('echo-keys', frame.keyEcho);
      check(frame.echo.startsWith('C-x-') && frame.hover?.[0]?.length, 'Hover preserves the pending prefix');
      await send('C-g');
    }
    frame = await editor.dispatch('down-mouse-1', '0,2,0');
    check(frame.column === 6 && frame.lines[0] === 'Button', 'Press starts a gesture');
    frame = await editor.dispatch('point', '0,2,0');
    check(frame.echo === 'Followed Button', 'Follow a text button through mouse.el');
    await send('C-a', 'C-k');
    check(!frame.hover?.[0]?.length, 'Removing a text button clears its hit range');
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
    for (const lexical of [false, true]) {
      for (const [file, source] of [['lsp', lspSource], ['eglot', eglotSource],
        ['inferior-lisp', inferiorLispSource], ['sessions', sessionsSource], ['web', webSource],
        ['web-input', webInputSource], ['web-search', webSearchSource]]) {
        const test = await editor.vm.evaluateElisp(source, {mode: 'native', lexical, file: '/tests/' + file + '.el'});
        check(test.value === file + '-ok', 'Failed ' + file + ' with lexical binding ' + lexical);
      }
    }
    await send('C-x', 'C-f', {text: 'sample.el'}, 'RET');
    check(frame.mode.includes('sample.el') && frame.mode.includes('Elisp'), 'Automatic Emacs Lisp mode');
    const typed = '(buffer-substring-no-prop';
    await send({text: typed}, 'M-TAB');
    // The bare editor has no display to wake it for Eglot's pipe reply
    // and the timer that delivers the JSON-RPC continuation.
    async function waitForReply() {
      const {promise, resolve} = Promise.withResolvers();
      const schedule = displayTimers(resolve);
      editor.vm.onProcessReady = resolve;
      try {
        schedule(frame);
        await promise;
      } finally {
        schedule();
        editor.vm.onProcessReady = undefined;
      }
      frame = await editor.dispatch('timer');
    }
    while (frame.lines[0] === typed && !frame.echo && !frame.bell && frame.timerDelay != null)
      await waitForReply();
    check(frame.lines[0] === '(buffer-substring-no-properties', 'Complete an Elisp function at point');
    const diagnostics = editor.vm.elispFunction('mirimacs-test-eglot-status');
    await send('C-a', 'C-k', {text: '(mirimacs-unknown-function)'});
    while (frame.timerDelay != null && diagnostics() === 'pending') await waitForReply();
    check(diagnostics() === 'warning', 'Flymake warns on an unsaved paste without another key');
    await send('C-a', ';');
    while (frame.timerDelay != null && diagnostics() === 'pending') await waitForReply();
    check(diagnostics() === 'clear', 'Flymake clears the warning after a key comments out the call');
    await send('C-a', 'C-k');
    const form = '(defun f (x) (if x 123 "string")) ;; hello';
    await send({text: form});
    check(JSON.stringify(frame.faces?.[0]) === JSON.stringify([
      1, 6, 'font-lock-keyword-face', 7, 8, 'font-lock-function-name-face', 14, 16, 'font-lock-keyword-face',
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
    // Flymake can reserve a column for the diagnostic margin.
    check(frame.windows?.length === 2 && frame.windows.every(win =>
      win.lines[0] === ('x' + form).slice(0, win.width - (win.leftMargin ?? 0)))
      && frame.windows.some(win => win.y === frame.y && win.x === frame.width), 'Nested split and shared edit');
    frame = await editor.dispatch('resize', '', 100, 30);
    check(frame.windows.some(win => win.width === 100) &&
      frame.windows.some(win => win.x + win.width === 100 && win.y + win.height === 31), 'Resize splits');
    const adjust = async (kind, ...args) => {frame = await editor.dispatch(kind, args.join(','), 100, 30);};
    const {width, y, column} = frame;
    await adjust('window-width', 0, y, width + 4);
    check(frame.width === width + 4 && frame.y === y && frame.column === column &&
      frame.windows.some(win => win.x === width + 4 && win.x + win.width === 100), 'Drag a nested vertical divider');
    await adjust('window-height', 0, 0, y - 2);
    check(frame.width === width + 4 && frame.y === y - 2 && frame.column === column &&
      frame.windows.some(win => win.x > 0 && win.y === frame.y), 'Drag an inactive mode line above both children');
    await adjust('window-height', 0, 0, 31);
    const clamped = frame.y;
    await adjust('window-height', 0, 0, 30);
    check(frame.windows?.length === 2 && frame.y === clamped && clamped > y && !frame.echo,
      'Preserve both children at minimum height');
    await adjust('window-height', 0, 0, y);
    check(frame.y === y && frame.column === column, 'Reverse a drag after reaching the minimum');
    const upper = frame.windows.find(win => win.y === 0);
    await adjust('window-click', 2, y - 1, 2, 'mouse-1');
    check(frame.y === 0 && frame.column === upper.column, 'Select by mode line without moving point');
    await adjust('window-click', 0, y - 1, 0, 'mouse-1');
    check(frame.mode.startsWith('%'), 'Toggle read-only through the mode-line local map');
    await adjust('window-click', 0, y - 1, 0, 'mouse-1');
    check(!frame.mode.startsWith('%'), 'Restore writable buffer');
    await editor.dispatch('down-mouse-1', '0,1,0');
    frame = await editor.dispatch('point', '0,1,0');
    check(frame.y === 0 && frame.column === 1, 'Select window by position');
    await editor.dispatch('down-mouse-1', '0,9,0');
    frame = await editor.dispatch('drag-mouse-1', '0,9,0;0,2,0');
    check(frame.column === 2 && frame.region?.from === 2 && frame.region.to === 9, 'Drag backwards');
    await editor.dispatch('down-mouse-1', '0,1,0');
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
    await send({text: 'a\tb'}, 'C-b', 'C-u', '2', 'C-x', '<');
    check(frame.lines[0] === '\tb' && frame.column === 1, 'Scroll into a tab');
    await send('C-u', '2', 'C-x', '>');
    check(frame.lines[0] === 'a\tb' && frame.column === 2, 'Scroll back without moving point');
    await send('C-e', 'DEL', 'DEL', 'DEL');
    const text = 'abcd'.repeat(25000);
    await send({text});
    check(frame.column < 80 && frame.lines[0].length <= 80, 'Clip long lines');
    await send('C-a', 'z', 'C-e');
    check((await editor.dispatch('export')).text === 'z' + text, 'Edit long lines');
    await send('RET', {text: 'x\n'.repeat(1000)}, 'C-p');
    check(frame.lines.length === 24 && frame.lines[frame.row] === 'x', 'Scrolled viewport');
    frame = await editor.dispatch('wheel', '-1000');
    check(frame.lines[0] === 'z' + text.slice(0, 79) && frame.row === 23, 'Wheel scroll and keep point visible');
    check(frame.overflow?.[0], 'Report the hidden suffix of a clipped line');
    await send('C-a');
    check(frame.overflow?.[0], 'Keep the hidden suffix on a point-only frame');
    await send('C-v');
    check(frame.top === 22 && frame.row === 1 && !frame.echo, 'Scroll forward with two context lines');
    await send('M-v');
    check(frame.top === 0 && frame.row === 23 && !frame.echo, 'Scroll backward while retaining point');
    readingSource = true; // languages.el explicitly calls insert-file-contents.
    const languages = await editor.vm.evaluateElisp(languagesSource, {mode: 'native', file: '/tests/languages.el'});
    readingSource = false;
    check(languages.value === 'languages-ok', 'Multilingual libraries and Emacs character codes');
    const faces = await editor.vm.evaluateElisp(facesSource, {mode: 'native', file: '/tests/faces.el'});
    check(faces.value === 'faces-ok', 'Face attributes');
    const closures = await editor.vm.evaluateElisp(oclosureSource, {mode: 'native', file: '/tests/oclosure.el'});
    check(closures.value === 'oclosure-ok', 'Open closures');
    const {output: history} = await editor.vm.evaluateAsync(historySource, {source: '/tests/history.lisp', eof: true});
    check(!unexpected.size, 'Unexpected source reads ' + [...unexpected].join(', '));
    return {target, ready, history};
  } catch (error) {
    throw Error((error.output?.slice(-500) ?? '') + (error.diagnostic?.text ?? error.message));
  } finally {await editor.close();}
}
