// Bundle development sources and their dynamic imports as a single offline
// module. Node builtins remain external and never enter the embedded adapter.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipImage} from './image-gzip.mjs';
import {rolldown} from 'rolldown';

export async function bundle(input, {plugins, define, inline = false, node = false} = {}) {
  const build = await rolldown({
    input: path.resolve(import.meta.dirname, input),
    platform: 'neutral',
    external: /^node:/u,
    plugins,
    transform: {define},
    onLog(level, log, handler) {
      if (log.code === 'UNRESOLVED_IMPORT') throw new Error(log.message);
      handler(level, log);
    },
  });
  try {
    const {output} = await build.generate({
      ...(inline ? {format: 'iife', name: 'MiriclLoader'} : {format: 'es'}),
      codeSplitting: false,
      minify: true,
    });
    const [chunk] = output;
    if (output.length !== 1 || chunk.type !== 'chunk' ||
        chunk.imports.some(id => !node || !id.startsWith('node:')) ||
        chunk.dynamicImports.some(id => !id.startsWith('node:')))
      throw new Error(`Expected one standalone module for ${input}.`);
    return chunk.code;
  } finally {
    await build.close();
  }
}

export function compressedAdapter(source) {
  return gzipImage(source);
}

// Extend exactly the adapter carried by the input image. Its local names
// are private, so the extension uses ESM imports even for a minified image.
export function clojureAdapterSource(source) {
  const id = 'miricl:adapter';
  return bundle('../miriclj/session.mjs', {plugins: [{
    name: 'image-adapter',
    resolveId(name) { if (name === id) return id; },
    load(name) { if (name === id) return source; },
  }]});
}

export function adapterSource({terminal = true, stringModule} = {}) {
  // The host builds the reader with the same packed vector layout as the image.
  const define = {'import.meta.miriclStringModule': stringModule ? JSON.stringify([...stringModule]) : 'undefined'};
  return bundle(terminal ? 'repl.mjs' : 'miricl.mjs', {node: terminal, define});
}

export function loaderSource() {
  return bundle('miricl-loader.mjs');
}

export async function inlineLoaderSource() {
  const source = await bundle('miricl-loader.mjs', {inline: true});
  if (/<\/script/iu.test(source)) throw new Error('Unexpected script terminator in loader.');
  return source + '\nconst {loadMiricl} = MiriclLoader;\n';
}

if (import.meta.main) {
  const [option, file, helper] = process.argv.slice(2);
  if (option === '--inline-loader') {
    process.stdout.write(await inlineLoaderSource());
  } else {
    const embedded = option === '--embedded';
    const output = path.resolve(embedded ? file ?? 'miricl-adapter.gz' : option ?? 'miricl.js');
    await fs.mkdir(path.dirname(output), {recursive: true});
    const stringModule = embedded && helper ? await fs.readFile(helper) : undefined;
    const text = await adapterSource({terminal: !embedded, stringModule});
    await fs.writeFile(output, embedded ? compressedAdapter(text) : text);
    if (!embedded) {
      await fs.writeFile(path.join(path.dirname(output), 'miricl-loader.mjs'), await loaderSource());
      const runtime = path.join(path.dirname(output), 'runtime');
      await fs.mkdir(runtime, {recursive: true});
      await fs.writeFile(path.join(runtime, 'compress-images.mjs'),
        await bundle('compress-images.mjs', {node: true}));
    }
    console.log(`Wrote ${output}`);
  }
}
