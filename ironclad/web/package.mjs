// The benchmark report names the exact runtime and library. Reject mismatched
// downloads before producing a page that would attribute results to them.
import fs from 'node:fs/promises';
import {createHash} from 'node:crypto';
import {gunzipSync} from 'node:zlib';
import {stageAssets} from './support/version-assets.mjs';

export async function build(files) {
  const metadata = JSON.parse(await fs.readFile('build.json', 'utf8'));
  if (metadata.backend !== 'native-wasm') throw new Error('Expected the native Ironclad bundle.');
  for (const [file, hash] of [['miricl.wasm.gz', metadata.imageSha256], ['ironclad.wasm.gz', metadata.coreSha256]]) {
    const bytes = gunzipSync(await fs.readFile(file), {maxOutputLength: 512 * 1024 * 1024});
    if (createHash('sha256').update(bytes).digest('hex') !== hash)
      throw new Error(file + ' does not match build.json. Use files from the same Ironclad build.');
  }
  await stageAssets('.', 'build/site', files);
}
