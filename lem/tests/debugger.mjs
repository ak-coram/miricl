import assert from 'node:assert/strict';
import fs from 'node:fs/promises';

export async function testDebugger({lisp, queue, wait, key, providerIdle}) {
  await lisp(await fs.readFile(new URL('ide-debugger.lisp', import.meta.url), 'utf8'));
  await queue('(browser-debug-start)');
  await wait(async () => await lisp('(browser-debug-visible-p)') === 'T\n',
    'Debugger did not display the stopped region, locals and source');
  await key('e');
  await wait(async () => await lisp('(and (lem:active-prompt-window) t)') === 'T\n',
    'Debugger evaluation key did not open the expression prompt');
  await key('x');
  await key('Enter');
  await wait(async () => await lisp('(browser-debug-visible-p "=> 13")') === 'T\n',
    'Debugger did not evaluate in the selected lexical frame');
  await key('v');
  await wait(async () => await lisp('(browser-debug-at-source-p)') === 'T\n',
    'Debugger source key did not reach the failing call');
  await queue('(browser-debug-restart)');
  await wait(async () => await providerIdle() === 'T\n', 'Debugger restart did not finish');
  assert.equal(await lisp('(browser-debug-resumed-p)'), 'T\n',
    'Resuming should close the debugger and return the restart result');
  await queue('(browser-debug-finish)');
}
