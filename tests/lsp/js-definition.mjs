import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';

export function javascriptCaller(extension) {
  return readFile(new URL('./js-definition' + extension, import.meta.url), 'utf8');
}

export const entry = 'deps/@entries-npm-modules/node_modules/widget/client.mjs';
export const privateFile = 'src/private λ.js', sidecar = 'deps/@entries-sources.json';
export const body = 'throw Error("must never execute");\r\n/* 😀 */ export function render() {}\r\n';
const digest = createHash('sha256').update(body).digest('hex');
const offset = body.indexOf('render');
export const row = (name, path, hidden = false) => [name, path, hidden, [['render', offset, offset + 6]], digest];
const publicIndex = JSON.stringify({system: null, modules: [row('widget/client', entry),
  row('outside', 'deps/../' + privateFile)]});
const privateIndex = JSON.stringify({system: 'tools', modules: [row('private-kit', privateFile, true)]});
export const files = {[entry]: body, [privateFile]: body, [sidecar]: publicIndex,
  'deps/tools-sources.json': privateIndex, 'deps/other-sources.json': '{}'};
