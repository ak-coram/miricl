import fs from 'node:fs';
import path from 'node:path';

export const unitDirectory = bundle => bundle.replace(/\.wasm$/, '') + '.units';

// Resolve existing parent directories as well as future output pathnames.
function physicalPath(name, directory = false) {
  const stat = fs.lstatSync(name, {throwIfNoEntry: false});
  if (!stat) return path.join(physicalPath(path.dirname(name), true), path.basename(name));
  if (directory && !fs.statSync(name).isDirectory())
    throw new Error(`ACL2 output requires a directory: ${name}`);
  return fs.realpathSync(name);
}

export function checkWritableFile(name) {
  const stat = fs.lstatSync(name, {throwIfNoEntry: false});
  if (stat && (!stat.isFile() || stat.nlink !== 1))
    throw new Error(`ACL2 output requires an ordinary, singly linked file: ${name}`);
}

function nativeFiles(output) {
  const at = name => path.join(path.dirname(output), name);
  return {output, runtime: at('runtime.wasm'), optimization: at('optimization.json'), retention: at('retention.txt')};
}

export function checkBuildPaths({image, report, portable, native, standalone = false}) {
  const destinations = [];
  let files;
  function add(name, kind) {
    if (!name) return;
    name = path.resolve(name);
    if (kind === 'output') checkWritableFile(name);
    const physical = physicalPath(name, kind === 'directory' || kind === 'statistics');
    for (const other of destinations) {
      if (physical === other.physical || physical.startsWith(other.physical + path.sep) ||
          (kind !== 'statistics' && other.physical.startsWith(physical + path.sep)))
        throw new Error(`ACL2 build paths overlap: ${other.name} and ${name}`);
    }
    destinations.push({name, physical});
    return physical;
  }
  const imagePath = add(image, 'input');
  if (report) {
    add(report, 'output');
    add(report + '.progress.json', 'output');
  }
  if (portable) {
    add(portable, standalone ? 'input' : 'output');
    if (!standalone) add(unitDirectory(portable), 'directory');
  }
  if (native) {
    files = nativeFiles(path.resolve(native));
    checkWritableFile(files.runtime);
    if (physicalPath(files.runtime) === imagePath) delete files.runtime;
    for (const file of Object.values(files)) add(file, 'output');
  }
  add(process.env.MIRICL_ACL2_PROFILE_DIRECTORY, 'directory');
  // Statistics uses UUID filenames, so this directory can contain the build.
  if (native) add(process.env.MIRICL_COMPILER_STATISTICS_DIRECTORY, 'statistics');
  return files;
}
