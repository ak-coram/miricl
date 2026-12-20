import {readFileSync} from 'node:fs';
import {gunzipSync} from 'node:zlib';
import {runMiricl} from './main.mjs';

try {
  await runMiricl(key => gunzipSync(readFileSync(new URL(`./assets/${key}.gz`, import.meta.url))));
} catch (error) {
  console.error(error.message);
  process.exitCode = 1;
}
