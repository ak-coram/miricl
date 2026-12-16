// Run offline after node scripts/build-metaspec.mjs or an editor build.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import fs from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {metaSpecSource, renderMetaSpec} from '../scripts/build-metaspec.mjs';

globalThis.fetch = () => { throw new Error('Offline MetaSpec build tried to fetch data.'); };
const bytes = await metaSpecSource();
const directory = await fs.mkdtemp(path.join(tmpdir(), 'miricl-metaspec-check-'));
try {
  const cache = path.join(directory, 'input.sdoc');
  process.env.MIRICL_METASPEC = cache;
  await assert.rejects(renderMetaSpec(), /Missing MetaSpec data/u);
  await fs.writeFile(cache, bytes.subarray(0, -1));
  await assert.rejects(renderMetaSpec(), /Invalid length/u);
  const damaged = Buffer.from(bytes);
  damaged[0] ^= 1;
  await fs.writeFile(cache, damaged);
  await assert.rejects(renderMetaSpec(), /SHA-256/u);
  await fs.writeFile(cache, bytes);
  const dictionary = await renderMetaSpec();
  assert.ok(dictionary.length);
  assert.deepEqual(await renderMetaSpec(), dictionary);
  const fixtures = new URL('./fixtures/editor-metaspec.lisp', import.meta.url);
  execFileSync(process.env.SBCL ?? 'sbcl',
    ['--dynamic-space-size', process.env.MIRICL_SBCL_DYNAMIC_SPACE_SIZE ?? '8192',
      '--noinform', '--disable-debugger', '--script', fileURLToPath(fixtures)],
    {stdio: 'inherit'});
  console.log('Offline MetaSpec digest, bounded reader and reproducible rendering passed.');
} finally { await fs.rm(directory, {recursive: true, force: true}); }
