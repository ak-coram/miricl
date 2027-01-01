// Package independent Wasm images for on-demand use in the Node launcher.
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {terminalImage} from './build-launcher.mjs';
import {miricljEditorAssets} from './build-miriclj-editor.mjs';
import {elispServer} from './build-miriel-editor.mjs';
import {combineImages, editorAssets} from './editor-images.mjs';
import {gzipImage} from './image-gzip.mjs';

const source = file => readFile(new URL('../' + file, import.meta.url));

async function stage(vm, file) {
  await vm.evaluateAsync((await source(file)).toString(), {source: '/' + file, eof: true});
}

export async function buildPageClojure(runtime, clojureSite) {
  const assets = await miricljEditorAssets(runtime);
  return terminalImage(path.join(clojureSite, 'miriclj-image.wasm.gz'),
    combineImages(assets, 'nrepl', 'lsp'), async vm => {
      // Compile both callbacks without opening a listening socket.
      vm.mountFile('/mirimacs/page-clojure.lisp', await source('mirimacs/page-clojure.lisp'));
      await stage(vm, 'mirimacs/build-unit.lisp');
      await stage(vm, 'mirimacs/build-page-clojure.lisp');
      const file = 'miriclj/nrepl/start.clj';
      const result = await vm.evaluateClojure((await source(file)).toString(), {mode: 'native', file});
      if (result.aborted || result.incomplete || result.namespace !== 'user')
        throw Error(result.diagnostic?.message ?? 'Could not compile ' + file);
    });
}

if (import.meta.main) {
  const [runtime = '.', site = 'build/mirimacs', clojureSite = 'build/miriclj/site',
    mirielSite = 'build/miriel/site'] = process.argv.slice(2);
  await mkdir(site, {recursive: true});
  async function save(name, bytes) {
    const compressed = gzipImage(bytes);
    await writeFile(path.join(site, name), compressed);
    console.log('Built', name, bytes.length, 'bytes,', compressed.length, 'compressed');
  }
  await save('miriclj.wasm.gz', await buildPageClojure(runtime, clojureSite));
  await save('miriel.wasm.gz', await buildPageLisp(runtime, mirielSite));
  const notices = [
    'miriclj.wasm.gz includes the miriclj runtime, nREPL and Clojure LSP library.',
    await readFile(path.join(clojureSite, 'DEPENDENCY-LICENSES.txt'), 'utf8'),
    await readFile(new URL('../editor/lsp/kondo/NOTICE', import.meta.url), 'utf8'),
    'miriel.wasm.gz includes the Common Lisp and Emacs Lisp runtimes, language servers, Swank and Slynk.',
    await readFile(path.join(mirielSite, 'DEPENDENCY-LICENSES.txt'), 'utf8'),
  ];
  await writeFile(path.join(site, 'RUNTIME-LICENSES.txt'), notices.join('\n\n'));
}

export async function buildPageLisp(runtime, mirielSite) {
  const library = combineImages(await editorAssets(runtime, 'miricl'), 'swank', 'slynk', 'lsp');
  return terminalImage(path.join(mirielSite, 'miriel.wasm'), library, async vm => {
    // Both languages share the page's VM. Use the same two independent
    // language servers as the editor, without its UI or local pipes.
    const files = [...elispServer, 'mirimacs/servers.lisp', 'mirimacs/page-lisp.lisp'];
    for (const file of files) vm.mountFile('/' + file, await source(file));
    vm.mountFile('/mirimacs/lsp-sources', Buffer.from(files.join('\n') + '\n'));
    await stage(vm, 'mirimacs/build-unit.lisp');
    await stage(vm, 'mirimacs/build-lsp.lisp');
  });
}
