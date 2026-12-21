import {commonLisp} from '@codemirror/legacy-modes/mode/commonlisp';
import {setup} from '../client.mjs';
import {worksheetInspector} from '../repl-inspector.mjs';
import {config, examples} from './examples.mjs';

setup(config, examples, commonLisp, {inspector: worksheetInspector, debuggerOptions: {inspectLocals: true}});
await import('../app.mjs');
