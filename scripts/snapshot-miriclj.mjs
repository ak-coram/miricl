import {readFile} from 'node:fs/promises';
import {gunzipSync} from 'node:zlib';
import {clojureAdapterSource, compressedAdapter} from './build-adapter.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {wasmSections} from './wasm-size.mjs';

const asset = name => readFile(new URL('../miriclj/' + name, import.meta.url));

// Extend the adapter already in the snapshot, so saved copies retain the
// language API and always use the runtime that produced the image.
async function withClojureAdapter(image) {
  const bytes = Buffer.from(image.buffer, image.byteOffset, image.byteLength);
  const name = Buffer.from('miricl.adapter.gz');
  const sections = [...wasmSections(bytes, 'miriclj image')].filter(s => s.name === 'custom:' + name);
  if (sections.length !== 1) throw new Error('Expected one embedded MIRICL adapter.');
  const {start, end, payload} = sections[0];
  const adapter = compressedAdapter(await clojureAdapterSource(gunzipSync(payload).toString('utf8')));
  const header = [0];
  let length = 1 + name.length + adapter.length;
  while (length >= 128) {
    header.push((length & 127) | 128);
    length >>>= 7;
  }
  header.push(length, name.length);
  return Buffer.concat([bytes.subarray(0, start), Buffer.from(header), name, adapter, bytes.subarray(end)]);
}

export async function initializeMiriclj(runtime, overlay) {
  if (!WebAssembly.validate(overlay)) throw new Error('Invalid WebAssembly in miriclj.wasm.');
  const vm = await loadMiricl(runtime);
  try {
    await vm.evaluateAsync('(setq miricl-compiler:*compile-evaluations* nil)');
    for (const [file, bytes] of [['miriclj.wasm', overlay], ['wasi-repl.lisp', await asset('wasi-repl.lisp')],
      ['session.lisp', await asset('session.lisp')]]) {
      vm.mountFile('/' + file, bytes);
      await vm.evaluateAsync(`(progn (load "/${file}") (delete-file "/${file}") (values))`, {eof: true});
    }
    return withClojureAdapter(vm.saveImage());
  } finally {vm.close();}
}
