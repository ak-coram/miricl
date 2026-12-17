import {existsSync} from 'node:fs';
import path from 'node:path';

// Use the runtime distribution's bundled loader without requiring npm in
// packaging jobs. Application snapshots may live away from their runtime.
export function applicationLoaderPath(image) {
  const name = 'miricl-loader.mjs';
  const adjacent = path.join(path.dirname(image), name);
  if (existsSync(adjacent)) return adjacent;
  const built = path.resolve(import.meta.dirname, '..', name);
  // A standalone image can also be packaged from a source-only checkout.
  return existsSync(built) ? built : path.join(import.meta.dirname, name);
}
