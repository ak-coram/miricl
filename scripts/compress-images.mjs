// Package local build images for static hosting without Content-Encoding.
import fs from 'node:fs/promises';
import {gzipImage} from './image-gzip.mjs';
if (!process.argv[2]) throw new Error('Usage: node compress-images.mjs IMAGE ...');
for (const file of process.argv.slice(2))
  await fs.writeFile(`${file}.gz`, gzipImage(await fs.readFile(file)));
