import {copyFile, mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {bundle, loaderSource} from './build-adapter.mjs';
import {desktopOptions} from './mirimacs-options.mjs';

// The NW.js application root contains only the trusted window assets.
// node-main imports the Node host from the surrounding installation.
export async function writeDisplays(site) {
  const source = file => new URL('../mirimacs/' + file, import.meta.url);
  const write = (name, data) => writeFile(path.join(site, name), data);
  const copy = (name, input = name) => copyFile(source(input), path.join(site, name));
  await mkdir(path.join(site, 'nw'), {recursive: true});
  for (const name of ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'display.mjs', 'canvas.mjs',
    'surface.mjs', 'graphical.mjs', 'web-reader.mjs', 'host.mjs', 'terminal.mjs', 'desktop.mjs',
    'desktop-launch.mjs', 'nw/package.json', 'nw/main.cjs']) await copy(name);
  for (const name of ['index.html', 'style.css']) await copy('nw/' + name, name);
  await write('nw/browser.mjs', await bundle('../mirimacs/nw/window.mjs'));
  await write('nw/runtime.mjs', await bundle('../mirimacs/nw/runtime.mjs'));
  await write('desktop-options.json', JSON.stringify(desktopOptions(await readFile(source('command-line.el'), 'utf8'))));
  await copy('node.mjs', '../scripts/npm-bin.mjs');
  await copy('npm-run.mjs', 'node.mjs');
  await write('miricl-loader.mjs', await loaderSource());
  await write('node-files.mjs', await bundle('../mirimacs/node-files.mjs', {node: true}));
  await write('servers.mjs', await bundle('../mirimacs/servers.mjs', {node: true}));
}
