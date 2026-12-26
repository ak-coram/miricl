import {commonLisp, indentation} from './indentation.mjs';
import {setup} from '../client.mjs';
import {worksheetInspector} from '../repl-inspector.mjs';
import {config, examples} from './examples.mjs';

setup(config, examples, commonLisp, {inspector: worksheetInspector,
  debuggerOptions: {inspectLocals: true}, lspExtensions: [indentation]});
await import('../app.mjs');
