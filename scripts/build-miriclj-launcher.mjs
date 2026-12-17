// Package the same Node image and browser relay as the miriclj terminal component.
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {writeLauncher} from './build-launcher.mjs';
import {extractComponentCore} from './miricl-loader.mjs';

const [runtime = '.', site = 'build/miriclj/site', output = 'build/launchers'] = process.argv.slice(2);
const component = await readFile(path.join(site, 'miriclj-repl.wasm'));
const notices = await Promise.all(['LICENSE', 'DEPENDENCY-LICENSES.txt'].map(
  name => readFile(path.join(site, name), 'utf8')));
await writeLauncher(output, 'miriclj', {
  main: await readFile(path.join(runtime, 'miricl.js')),
  language: Buffer.from('miriclj'),
  compiler: await readFile(new URL('../miriclj/load-core.lisp', import.meta.url)),
  image: extractComponentCore(component, 'miricl.node-compiler'),
  bridge: extractComponentCore(component, 'miricl.repl-bridge'),
  nrepl: await readFile(path.join(runtime, 'miriclj-nrepl.wasm')),
  startup: await readFile(new URL('../miriclj/nrepl/start.clj', import.meta.url)),
}, notices.join('\n\n'));
