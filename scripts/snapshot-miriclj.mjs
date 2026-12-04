import {loadMiricl} from './miricl-loader.mjs';

// Use a clean runtime so the application image contains only the installed language.
export async function initializeMiriclj(runtime, overlay) {
  if (!WebAssembly.validate(overlay)) throw new Error('Invalid WebAssembly in miriclj.wasm.');
  const vm = await loadMiricl(runtime);
  try {
    vm.mountFile('/miriclj.wasm', overlay);
    await vm.evaluateAsync('(progn (setq miricl-compiler:*compile-evaluations* nil) (load "/miriclj.wasm") (delete-file "/miriclj.wasm") (values))', {eof: true});
    return vm.saveImage();
  } finally {vm.close();}
}
