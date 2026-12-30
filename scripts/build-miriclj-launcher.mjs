// Preload nREPL in the terminal image and reuse the component’s browser relay.
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {terminalImage, writeLauncher} from './build-launcher.mjs';
import {combineImages} from './editor-images.mjs';
import {miricljEditorAssets} from './build-miriclj-editor.mjs';
import {extractComponentCore} from './miricl-loader.mjs';

const [runtime = '.', site = 'build/miriclj/site', output = 'build/launchers'] = process.argv.slice(2);
const component = await readFile(path.join(site, 'miriclj-repl.wasm'));
const images = await miricljEditorAssets(runtime);
const nrepl = combineImages(images, 'nrepl');
// The terminal snapshot already contains these units, including the
// read-only Var queries and UTF-8 codec that the LSP frontend needs.
const manifest = JSON.parse(images.editors);
for (const key of manifest.nrepl) delete images[key];
images.editors = Buffer.from(JSON.stringify({lsp: manifest.lsp.filter(key => images[key])}));
const notices = await Promise.all(['LICENSE', 'DEPENDENCY-LICENSES.txt'].map(
  name => readFile(path.join(site, name), 'utf8')));
notices.push(await readFile(new URL('../editor/lsp/kondo/NOTICE', import.meta.url), 'utf8'));
await writeLauncher(output, 'miriclj', {
  main: await readFile(path.join(runtime, 'miricl.js')),
  language: Buffer.from('miriclj'),
  lint: Buffer.from(JSON.stringify({languageId: 'clojure', extensions: ['.clj', '.cljc', '.cljs']})),
  command: await readFile(new URL('../miriclj/launcher-command.lisp', import.meta.url)),
  compiler: await readFile(new URL('../miriclj/load-core.lisp', import.meta.url)),
  ...images,
  image: await terminalImage(extractComponentCore(component, 'miricl.node-compiler'), nrepl,
    new URL('../miriclj/launcher-image.lisp', import.meta.url)),
  bridge: extractComponentCore(component, 'miricl.repl-bridge'),
  startup: await readFile(new URL('../miriclj/nrepl/start.clj', import.meta.url)),
}, notices.join('\n\n'));
