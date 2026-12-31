// The shared npm shim has already consumed the Node prefix. The guest
// handles Emacs options and determines whether to enter the terminal.
import path from 'node:path';
import {readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import {openEditor} from './host.mjs';
import {geometry, terminal} from './terminal.mjs';

const image = path.join(import.meta.dirname, 'mirimacs-node.wasm');
if (process.argv[2] === '--mcp') {
  if (process.argv.length !== 3) throw Error('Run mirimacs --mcp in the project directory.');
  // Workers re-enter this module directly. As in the single-file launchers,
  // load the controller from a data URL so its queue belongs to the project.
  process.argv[1] = fileURLToPath(import.meta.url);
  const asset = key => readFileSync(key === 'image' ? image : new URL('./mcp/' + key, import.meta.url));
  const {runMcp} = await import('data:text/javascript;base64,' + asset('mcp').toString('base64'));
  await runMcp(asset, {
    launcher: 'mirimacs',
    open: (bytes, options) => openEditor({...options, target: 'node', image: bytes, directory: process.cwd()}),
  });
} else {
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
}
