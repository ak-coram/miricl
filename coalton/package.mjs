import fs from 'node:fs/promises';
import path from 'node:path';
import {examples} from './examples.mjs';

export async function prepare(output, build) {
  const startup = await fs.readFile(new URL('./startup.lisp', import.meta.url), 'utf8');
  const worker = path.join(output, 'worker.mjs');
  const code = await fs.readFile(worker, 'utf8');
  await fs.writeFile(worker, code.replace("'@@STARTUP@@'", () => JSON.stringify(startup)));
  build.examples = examples.length;
}
