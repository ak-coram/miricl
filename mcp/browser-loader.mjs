// Served only by an MCP development server. Keep the application's loader,
// image, callbacks and ordinary terminal. Only a connected dev VM may attach.
import {loadMiricl as load, readMiriclFile} from './miricl-original-loader.mjs';
export * from './miricl-original-loader.mjs';
import {connect} from '/miricl-mcp-client.mjs';
import {guestOptions} from '/miricl-mcp-language.mjs';

export async function loadMiricl(source, options = {}) {
  if (!options.dev) return load(source, options);
  const image = await readMiriclFile(source);
  const dev = options.dev === true ? {} : options.dev;
  let vm, status, connection, generation = 0;
  async function attach() {
    const current = ++generation;
    connection?.close();
    connection = undefined;
    if (status !== 'connected' || !vm) return;
    const client = await connect(vm, {image, ...guestOptions(vm)});
    if (current === generation) connection = client;
    else client?.close();
  }
  vm = await load(image, {...options, dev: {...dev, onStatus(state) {
    status = state;
    dev.onStatus?.(state);
    if (vm) attach().catch(console.error);
  }}});
  attach().catch(console.error);
  return vm;
}
