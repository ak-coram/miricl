// Restore the actual image in a fresh matching VM. This is independent of any
// retained development REPL and never creates DOM resources.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {applicationCheck} from '../image.mjs';
const image = process.argv[2] ?? 'build/lem/miricl-lem.wasm';
const vm = await loadMiricl(await fs.readFile(image), {onOutput: text => process.stdout.write(text)});
let watchdog;
try {
  await vm.evaluateAsync(applicationCheck, {eof: true});
  await vm.evaluateAsync(await fs.readFile(new URL('checkpoint.lisp', import.meta.url), 'utf8'), {eof: true});
  await vm.evaluateAsync(await fs.readFile(new URL('backend.lisp', import.meta.url), 'utf8'), {eof: true});
  assert.equal((await vm.evaluateAsync('(lem-browser-tests:check-boundaries)', {eof:true})).output, 'T\n');
  assert.equal((await vm.evaluateAsync('(lem-browser-tests:check-popups)', {eof:true})).output, 'T\n');
  await vm.evaluateAsync(await fs.readFile(new URL('ide-services.lisp', import.meta.url), 'utf8'), {eof: true});
  assert.equal((await vm.evaluateAsync('(lem-browser-ide-service-tests:check-macroexpansion)', {eof:true})).output, 'T\n');
  assert.equal((await vm.evaluateAsync('(lem-browser-ide-service-tests:check-diagnostics)', {eof:true})).output, 'T\n');
  watchdog = setTimeout(() => { throw Error('Local Lisp session did not finish.'); }, 120000);
  const result = await vm.evaluateAsync(`
    (progn
    (let ((session (miricl-ide-services:make-session)))
      (unwind-protect
           (progn
             (assert (not (miricl-ide-services:session-worker-alive-p session)))
             (dolist (case '(("(values)" nil) ("(values nil)" (nil)) ("(values 7 nil :tail)" (7 nil :tail))))
               (let ((request (miricl-ide-services:submit session :eval (first case))))
                 (miricl-ide-services:join-session-worker session)
                 (assert (not (miricl-ide-services:session-worker-alive-p session)))
                 (assert (eq :ok (miricl-ide-services:request-state request)))
                 (assert (equal (second case) (miricl-ide-services:request-values request))))))
        (miricl-ide-services:close-session session)
        (miricl-ide-services:join-session-worker session)
        (assert (not (miricl-ide-services:session-worker-alive-p session)))))
    (assert (null (lem-lisp-mode/connection:current-connection)))
    t)`, {eof: true});
  assert.equal(result.output, 'T\n');
  assert.ok(vm.vm['core-checkpoint-safe'](), 'The restored application has no live worker thread.');
  console.log('LEM fresh restore: ready compiler, real ASDF graph, lazy provider, values and quiescent cleanup pass.');
} finally {clearTimeout(watchdog); vm.close();}
