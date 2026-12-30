// Only use the installation prepared by this application's ASDF system.
// Tree-shake each entry separately so the editor stays out of the worker.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createRequire} from 'node:module';
import {createHash} from 'node:crypto';
import {pathToFileURL} from 'node:url';
import {gzipSync} from 'node:zlib';

const root = import.meta.dirname;
const read = (file, encoding = 'utf8') => fs.readFile(path.join(root, file), encoding);
const data = bytes => gzipSync(bytes, {level: 9}).toString('base64');
const inline = source => source.replace(/<\/script/giu, '<\\/script');

export async function build(system, language) {
  try {await packageWorksheet(system, language);}
  catch (error) {console.error(error); throw error;}
}

async function packageWorksheet(system, language) {
  const clj = language === 'miriclj', elisp = language === 'miriel';
  const deps = path.join(root, 'deps', system + '-npm-modules');
  const modules = path.join(deps, 'node_modules');
  const require = createRequire(path.join(deps, 'package.json'));
  const tool = require.resolve('rolldown');
  if (!tool.startsWith(modules + path.sep)) throw Error('Run miricl --prepare-deps ' + system);
  const {rolldown} = await import(pathToFileURL(tool));
  const packages = new Set();
  const local = file => path.join(root, language, file);
  async function bundle(input, format = 'es') {
    const build = await rolldown({
      input, cwd: root, platform: 'browser', external: /^node:/u,
      resolve: {modules: [modules], alias: {'./examples.mjs': local('examples.mjs')}},
      onLog(level, log, next) {
        if (log.code === 'UNRESOLVED_IMPORT') throw Error(log.message);
        next(level, log);
      },
    });
    try {
      const {output} = await build.generate({format, codeSplitting: false, minify: true});
      const [chunk] = output;
      if (output.length !== 1 || chunk.type !== 'chunk' ||
          chunk.imports.length || chunk.dynamicImports.some(name => !name.startsWith('node:')))
        throw Error('Expected a self-contained browser entry for ' + input);
      for (const file of Object.keys(chunk.modules)) {
        const parts = path.relative(modules, file).split(path.sep);
        if (parts[0] !== '..') packages.add(parts.slice(0, parts[0].startsWith('@') ? 2 : 1).join('/'));
      }
      return chunk.code;
    } finally {await build.close();}
  }

  async function notices() {
    const texts = [await read('LICENSE')];
    for (const name of [...packages].sort()) {
      const directory = path.join(modules, name);
      for (const file of await fs.readdir(directory))
        if (/^(licen[cs]e|notice)(\.(md|txt))?$/iu.test(file))
          texts.push(name + '\n' + await fs.readFile(path.join(directory, file), 'utf8'));
    }
    return texts.join('\n\n');
  }
  const out = path.join(root, 'build');
  await fs.mkdir(out, {recursive: true});
  if (!language || language === 'miricl') {
    // The other applications supply their own examples, worker and page.
    const editor = await bundle(path.join(root, 'plain.mjs'), 'iife');
    const licenses = (await notices()).replaceAll('*/', '* /');
    await fs.writeFile(path.join(out, 'app.mjs'), editor + '\n' + await read('app.mjs') + '\n/*\n' + licenses + '\n*/\n');
    if (!language) return;
  }
  const client = await bundle(local('client.mjs'));
  const worker = await bundle(path.join(root, 'worker.mjs'), 'iife');
  const chess = elisp ? null : await bundle('chess.js');
  const image = clj ? 'miriclj-image.wasm.gz' : language + '.wasm';
  const bytes = await read(image, null);
  const library = await read(language + '-lsp.wasm', null);
  const {examples} = await import(pathToFileURL(local('examples.mjs')));
  const sources = {};
  for (const {file} of examples) sources[file] = await read(language + '/' + file);
  const licenses = [await notices()];
  if (!elisp) licenses.push(await read('editor-NOTICE.txt'));
  const noticesFile = elisp ? 'miriel-DEPENDENCY-LICENSES.txt' : 'DEPENDENCY-LICENSES.txt';
  if (clj || elisp) licenses.push(await read(noticesFile));
  const values = {
    STYLE: await read('worksheet.css') + await read('dialogs.css'), DEBUGGER: await read('debugger.html'),
    HEADER: await read(language + '/index.html'),
    TITLE: clj ? 'miriclj · Clojure worksheet' : elisp ? 'miriel · Emacs Lisp worksheet' : 'Common Lisp / miricl',
    LANGUAGE: clj ? 'Clojure' : elisp ? 'Emacs Lisp' : 'Common Lisp',
    INSPECTOR: language === 'miricl' ? await read('miricl/inspector.html') : '',
    WORKER: inline(worker), CLIENT: inline(client),
    EXAMPLES: JSON.stringify(sources).replaceAll('<', '\\u003c'),
    LSP: data(library), CHESS: chess ? data(chess) : '',
    CONNECT: await read('connect.lisp'),
    NOTICES: licenses.join('\n\n').replaceAll('--', '- -'),
  };
  const page = await read('index.html');
  function render(image) {
    return page.replace(/@@([A-Z]+)@@/gu, (marker, key) => {
      if (key === 'IMAGE') return image;
      if (!Object.hasOwn(values, key)) throw Error('Unknown template marker ' + marker);
      return values[key];
    });
  }
  await fs.writeFile(path.join(out, language + '.html'), render(clj ? bytes.toString('base64') : data(bytes)));
  if (clj || elisp) {
    // Serve a separately cacheable runtime for the hosted worksheet.
    const dest = path.join(out, language);
    await fs.mkdir(dest, {recursive: true});
    const assetVersion = createHash('sha256').update(bytes).digest('hex').slice(0, 16);
    const assets = ['index.html', image, 'miricl-loader.mjs', 'LICENSE', 'DEPENDENCY-LICENSES.txt'];
    for (const name of assets.slice(1))
      await fs.copyFile(path.join(root, name === 'DEPENDENCY-LICENSES.txt' ? noticesFile : name), path.join(dest, name));
    await fs.writeFile(path.join(dest, 'index.html'), render('./' + image + '?v=' + assetVersion));
    await fs.writeFile(path.join(dest, 'build.json'), JSON.stringify({assetVersion, assets}, null, 2) + '\n');
  }
}
