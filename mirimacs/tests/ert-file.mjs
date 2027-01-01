// The browser editor owns a private filesystem. The Node editor would
// expose the user's files and programs to the original GNU test suites.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const read = file => readFileSync(new URL(file, import.meta.url), 'utf8');

async function restore(site, image) {
  const {editorImports} = await import(pathToFileURL(join(site, 'host.mjs')));
  return loadMiricl(image, {processDirectory: false, imports: editorImports()});
}

async function checkMode(vm, mode) {
  const result = await vm.evaluateAsync(read('ert-mode.lisp'), {source: '/ert-mode.lisp', eof: true});
  assert.equal((result.value ?? result.output).trim(), ':' + mode.toUpperCase());
}

export async function prepare(site, mode, files) {
  const vm = await restore(site, join(site, 'mirimacs-browser.wasm'));
  try {
    vm.mountFile('/mirimacs/tests/ert-mode', Buffer.from(mode));
    await checkMode(vm, mode);
    for (const file of files) vm.mountFile('/' + file, readFileSync(join('miriel/upstream', file)));
    const result = await vm.evaluateElisp(read('ert-suite.el'), {file: '/ert-suite.el', mode, load: true});
    assert(!result.incomplete && !result.aborted && !result.quit);
    return vm.saveImage();
  } finally {vm.close();}
}

export function diagnostic(error) {
  for (const text of [error?.diagnostic?.text, error?.message, error])
    if (typeof text === 'string' && text) return text;
  return 'No diagnostic text from the editor';
}

const outcomes = new Set(['pass', 'skip', 'expected-failure', 'unexpected', 'error']);

export async function runFile(vm, file, report) {
  const load = vm.elispFunction('mirimacs-ert-loader')();
  const list = vm.elispFunction('mirimacs-ert-list')();
  const run = vm.elispFunction('mirimacs-ert-runner')();
  let loaded = false;
  try {
    const result = await load('/' + file);
    if (typeof result === 'string') report({event: 'expected-failure', file, phase: 'load', details: result});
    else if (result === true) loaded = true;
    else throw Error('GNU test file did not load');
  } catch (error) {
    report({event: 'failure', file, phase: 'load', details: diagnostic(error)});
  }

  // An unhandled condition stops the load.  Earlier registrations remain
  // useful and the file failure remains part of the final result.
  const names = await list();
  if (!Array.isArray(names) || ![...names].every(name => typeof name === 'string') ||
      new Set(names).size !== names.length)
    throw Error('Invalid ERT test registry for ' + file);
  report({event: 'list', file, loaded, names});
  for (const name of names) {
    report({event: 'test', file, name});
    const start = performance.now();
    let status, details;
    try {
      ({status, details} = await run(name));
      if (!outcomes.has(status) || typeof details !== 'string')
        throw Error('Malformed result from GNU ERT');
    } catch (error) {
      status = 'error';
      details = diagnostic(error);
    }
    report({event: 'result', file, name, status, details, ms: Math.round(performance.now() - start)});
  }
}

if (import.meta.main) {
  const [site, image, mode, file] = process.argv.slice(2);
  let vm;
  try {
    vm = await restore(site, image);
    await checkMode(vm, mode);
    await vm.elispFunction('mirimacs--connect')('browser')('start', '/test/', 80, 24, '', '/nonexistent');
    await runFile(vm, file, event => process.send(event));
    process.send({event: 'complete', file});
  } catch (error) {
    process.send({event: 'failure', file, phase: 'suite', details: diagnostic(error)});
    process.exitCode = 1;
  } finally {vm?.close();}
}
