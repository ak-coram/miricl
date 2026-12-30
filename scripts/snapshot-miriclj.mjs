import {readFile} from 'node:fs/promises';
import {extendImageAdapter} from './build-adapter.mjs';
import {loadMiricl} from './miricl-loader.mjs';

const asset = name => readFile(new URL('../miriclj/' + name, import.meta.url));

export async function initializeMiriclj(runtime, overlay, target) {
  if (!WebAssembly.validate(overlay)) throw new Error('Invalid WebAssembly in miriclj.wasm.');
  const vm = await loadMiricl(runtime, {target});
  try {
    await vm.evaluateAsync('(setq miricl-compiler:*compile-evaluations* nil)');
    for (const [file, bytes] of [['miriclj.wasm', overlay], ['session.lisp', await asset('session.lisp')]]) {
      vm.mountFile('/' + file, bytes);
      await vm.evaluateAsync(`(progn (load "/${file}") (delete-file "/${file}") (values))`, {eof: true});
    }
    return extendImageAdapter(vm.saveImage(), '../miriclj/session.mjs');
  } finally {vm.close();}
}
