import {openEditor} from './host.mjs';
import {graphicalSession} from './graphical.mjs';
import {serverServices} from './servers.mjs';

// The launcher has selected the profile and passed the original arguments
// separately from Chromium switches. GNU startup gets them exactly once.
export function desktop({args, program}) {
  let session;
  return ({receive, webHost, external}) => {
    if (session) throw Error('The editor already has a display.');
    const servers = serverServices();
    session = graphicalSession({
      receive, webHost, external,
      open({columns, rows}) {
        return openEditor({target: 'node', canvas: true, columns, rows, servers,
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
