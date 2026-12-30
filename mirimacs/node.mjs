// The shared npm shim has already consumed the Node prefix. The guest
// handles Emacs options and determines whether to enter the terminal.
import path from 'node:path';
import {openEditor} from './host.mjs';
import {geometry, terminal} from './terminal.mjs';

const image = path.join(import.meta.dirname, 'mirimacs-node.wasm');
const editor = await openEditor({target: 'node', image, ...geometry(process.stdout),
  onOutput: text => process.stdout.write(text)});
try {
  const launch = editor.vm.elispFunction('mirimacs--launcher')();
  const result = await launch(process.argv.slice(2), !!(process.stdin.isTTY && process.stdout.isTTY));
  if (result.error) throw Error(result.error.replace(/[\x00-\x1f\x7f-\x9f]/gu, '?'));
  if (result.terminal) {
    editor.frame = await editor.dispatch('resize');
    await terminal(editor);
  } else process.exitCode = result.status;
} finally {await editor.close();}
