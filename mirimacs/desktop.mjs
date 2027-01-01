import {openEditor} from './host.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {graphicalSession} from './graphical.mjs';
import {pageListener, serverServices} from './servers.mjs';
import {readFile} from 'node:fs/promises';

async function pageAssets(runtime, first) {
  const read = name => readFile(new URL(name, import.meta.url), 'base64');
  const image = await read(runtime === 'miriclj' ? './miriclj.wasm.gz' : './miriel.wasm.gz');
  const loader = first ? 'data:text/javascript;base64,' + await read('./nw/runtime.mjs') : undefined;
  return {image, loader};
}

// The launcher has selected the profile and passed the original arguments
// separately from Chromium switches. GNU startup gets them exactly once.
export function desktop({args, program}) {
  let session;
  return ({receive, webHost, external, clipboard}) => {
    if (session) throw Error('The editor already has a display.');
    const servers = serverServices(loadMiricl);
    session = graphicalSession({
      receive, external,
      webHost: webHost && (options => webHost({...options, pageAssets, pageListener})),
      open({columns, rows}) {
        return openEditor({target: 'node', canvas: true, clipboard, columns, rows, servers,
          image: new URL('./mirimacs-node.wasm', import.meta.url)});
      },
      async start(editor, {columns, rows}) {
        const exited = Promise.withResolvers();
        function exit(status) {
          exited.resolve({status, quit: true});
          return new Promise(() => {});
        }
        const result = await Promise.race([servers.launch(editor, args, false, exit, false, program), exited.promise]);
        if (result.error) throw Error(result.error);
        if (result.quit) {
          process.exitCode = result.status;
          return result;
        }
        return editor.dispatch('resize', '', columns, rows);
      },
    });
    return session;
  };
}
