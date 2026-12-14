#!/usr/bin/env node
// Count section bytes (including headers) and compressed distribution sizes.
import fs from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import assert from 'node:assert/strict';
import {gzipSync, gunzipSync, brotliCompressSync, brotliDecompressSync, constants} from 'node:zlib';

const sectionNames = ['custom', 'type', 'import', 'function', 'table', 'memory',
  'global', 'export', 'start', 'element', 'code', 'data', 'data-count', 'tag'];
const componentSectionNames = ['custom', 'core-module', 'core-instance', 'core-type',
  'component', 'component-instance', 'alias', 'type', 'canonical', 'start', 'import', 'export'];

// Smaller deflate blocks help some snapshots, so compare both zlib outputs.
export function gzipSnapshot(bytes) {
  const standard = gzipSync(bytes, {level: 9});
  const smallerBlocks = gzipSync(bytes, {level: 9, memLevel: 6});
  return smallerBlocks.length < standard.length ? smallerBlocks : standard;
}

function readPayload(file) {
  const download = fs.readFileSync(file);
  return {download, bytes: file.endsWith('.gz') ? gunzipSync(download) : download};
}

function publishedSize(file, decompress, bytes) {
  const compressed = fs.readFileSync(file);
  let decoded;
  try {
    decoded = decompress(compressed, {maxOutputLength: Math.max(1, bytes.length)});
  } catch (cause) {
    throw new Error(`${file}: could not decode the published payload`, {cause});
  }
  assert.ok(decoded.equals(bytes), `${file}: published payload differs from the measured input`);
  return compressed.length;
}

function measureBytes(file, {bytes, download}, compression) {
  const gzipInput = file.endsWith('.gz');
  const base = gzipInput ? file.slice(0, -3) : file;
  const sizes = {file, rawBytes: bytes.length, downloadBytes: download.length};
  if (compression === 'published') {
    return {...sizes, gzipBytes: gzipInput ? download.length : publishedSize(base + '.gz', gunzipSync, bytes),
      brotliBytes: publishedSize(base + '.br', brotliDecompressSync, bytes)};
  }
  const gzip = gzipInput ? download : gzipSync(bytes, {level: 9});
  const brotli = brotliCompressSync(bytes, {params: {[constants.BROTLI_PARAM_QUALITY]: 11}});
  if (compression === 'write') {
    if (!gzipInput) fs.writeFileSync(base + '.gz', gzip);
    fs.writeFileSync(base + '.br', brotli);
  }
  return {...sizes, gzipBytes: gzip.length, brotliBytes: brotli.length};
}

// An existing gzip download stays byte-for-byte intact.
export function writeCompressedVariants(file) {
  return measureBytes(file, readPayload(file), 'write');
}

export function copyCompressedVariants(source, destination) {
  for (const extension of ['.gz', '.br'])
    fs.copyFileSync(source + extension, destination + extension);
}

// HTML pages are measured as complete files, including embedded Wasm and JS.
export function measureFile(file, {compression} = {}) {
  return measureBytes(file, readPayload(file), compression);
}

export function* wasmSections(bytes, file) {
  const component = bytes.subarray(0, 8).equals(Buffer.from([0, 97, 115, 109, 13, 0, 1, 0]));
  assert.ok(component || bytes.subarray(0, 8).equals(Buffer.from([0, 97, 115, 109, 1, 0, 0, 0])),
    `${file}: expected a WASM module or component`);
  let position = 8;
  const u32 = limit => {
    let value = 0;
    for (let shift = 0; shift < 35; shift += 7) {
      assert.ok(position < limit, `${file}: truncated section length`);
      const byte = bytes[position++];
      assert.ok(shift < 28 || byte < 16, `${file}: invalid section length`);
      value += (byte & 127) * 2 ** shift;
      if (byte < 128) return value;
    }
    throw new Error(`${file}: invalid section length`);
  };
  while (position < bytes.length) {
    const start = position;
    const id = bytes[position++];
    const length = u32(bytes.length);
    const end = position + length;
    assert.ok(end <= bytes.length, `${file}: truncated section`);
    let name = (component ? componentSectionNames : sectionNames)[id] ?? `section-${id}`;
    if (id === 0) {
      const nameLength = u32(end);
      assert.ok(position + nameLength <= end, `${file}: truncated custom section name`);
      name += `:${bytes.toString('utf8', position, position + nameLength)}`;
      position += nameLength;
    }
    yield {name, start, end, payload: bytes.subarray(position, end)};
    position = end;
  }
}

export function measureWasm(file, {compression} = {}) {
  const payload = readPayload(file);
  const sections = new Map([['header', {name: 'header', bytes: 8, count: 1}]]);
  for (const {name, start, end} of wasmSections(payload.bytes, file)) {
    const section = sections.get(name) ?? {name, bytes: 0, count: 0};
    section.bytes += end - start;
    section.count++;
    sections.set(name, section);
  }
  return {...measureBytes(file, payload, compression), sections: [...sections.values()]};
}

// Preserve distribution measurements with results, independently of the images.
export function measureWasmImages(binary) {
  const files = [binary];
  const companion = path.join(path.dirname(binary), 'miricl-repl.wasm');
  if (path.resolve(companion) !== path.resolve(binary) && fs.existsSync(companion)) files.push(companion);
  return files.map(file => {
    const {sections, ...sizes} = measureWasm(file);
    return sizes;
  });
}

if (process.argv[1] && import.meta.url === pathToFileURL(path.resolve(process.argv[1])).href) {
  const files = process.argv.slice(2);
  if (files[0] === '--write-compressed') {
    files.shift();
    if (!files.length) throw new Error('Usage: node wasm-size.mjs --write-compressed FILE ...');
    for (const file of files) {
      const {rawBytes, gzipBytes, brotliBytes} = writeCompressedVariants(file);
      console.log(`${file}: ${rawBytes} raw, ${gzipBytes} gzip, ${brotliBytes} Brotli bytes`);
    }
  } else {
    for (const file of files.length ? files : ['miricl.wasm']) {
      console.log(JSON.stringify(measureWasm(file), null, 2));
    }
  }
}
