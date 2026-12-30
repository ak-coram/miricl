// node mirimacs/tests/process.mjs [build/mirimacs]
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {testProcessMount, testUnavailable} from '../../miriel/tests/process.mjs';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const image = path.join(site, 'mirimacs-node.wasm');
await testProcessMount(async directory =>
  (await openEditor({target: 'node', image, directory, file: 'work/example.el'})).vm,
  [new URL('process.el', import.meta.url), 'editor-process-ok'],
  [new URL('environment.el', import.meta.url), 'environment-ok']);

const browser = path.join(site, 'mirimacs-browser.wasm');
await testUnavailable((await openEditor({target: 'browser', image: browser})).vm);
console.log('mirimacs subprocess destinations and file name handlers passed.');
