// Package downloads for static hosting without relying on Content-Encoding.
import fs from 'node:fs/promises';
import {gunzipSync} from 'node:zlib';
import {gzipImage} from './image-gzip.mjs';
if (!process.argv[2]) throw new Error('Usage: node compress-images.mjs IMAGE ...');
for (const file of process.argv.slice(2)) {
  const image = await fs.readFile(file);
  const output = file + '.gz';
  // The runtime and launcher jobs can already have supplied the worksheet
  // image. Reuse it only if it decodes to this exact build.
  const prior = await fs.readFile(output).catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (prior) {
    try {
      if (gunzipSync(prior, {maxOutputLength: Math.max(image.length, 1)}).equals(image)) continue;
    } catch (error) {
      if (!['Z_DATA_ERROR', 'Z_BUF_ERROR', 'ERR_BUFFER_TOO_LARGE'].includes(error.code)) throw error;
    }
  }
  await fs.writeFile(output, gzipImage(image));
}
