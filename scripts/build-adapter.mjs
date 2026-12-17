// Bundle development sources and their dynamic imports as a single offline
// module. Node builtins remain external and never enter the embedded adapter.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {rolldown} from 'rolldown';

async function bundle(input, {plugins, inline = false, node = false} = {}) {
  const build = await rolldown({
    input: path.resolve(import.meta.dirname, input),
    platform: 'neutral',
    external: /^node:/u,
    plugins,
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
  return gzipSync(source, {level: 9, memLevel: 7});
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

export function adapterSource({terminal = true} = {}) {
  return terminal ? bundle('repl.mjs', {node: true}) : bundle('miricl.mjs');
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
  const [option, file] = process.argv.slice(2);
  if (option === '--inline-loader') {
    process.stdout.write(await inlineLoaderSource());
  } else {
    const embedded = option === '--embedded';
    const output = path.resolve(embedded ? file ?? 'miricl-adapter.gz' : option ?? 'miricl.js');
    await fs.mkdir(path.dirname(output), {recursive: true});
    const text = await adapterSource({terminal: !embedded});
    await fs.writeFile(output, embedded ? compressedAdapter(text) : text);
    if (!embedded)
      await fs.writeFile(path.join(path.dirname(output), 'miricl-loader.mjs'), await loaderSource());
    console.log(`Wrote ${output}`);
  }
}
