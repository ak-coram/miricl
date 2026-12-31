#!/usr/bin/env node
// Count section bytes (including headers) and compressed distribution sizes.
import fs from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import assert from 'node:assert/strict';
import {gunzipSync} from 'node:zlib';

const sectionNames = ['custom', 'type', 'import', 'function', 'table', 'memory',
  'global', 'export', 'start', 'element', 'code', 'data', 'data-count', 'tag'];
const componentSectionNames = ['custom', 'core-module', 'core-instance', 'core-type',
  'component', 'component-instance', 'alias', 'type', 'canonical', 'start', 'import', 'export'];

function readPayload(file) {
  const download = fs.readFileSync(file);
  return {download, bytes: file.endsWith('.gz') ? gunzipSync(download) : download};
}

export function publishedGzip(file, bytes) {
  const compressed = fs.readFileSync(file);
  let decoded;
  try {
    decoded = gunzipSync(compressed, {maxOutputLength: Math.max(1, bytes.length)});
  } catch (cause) {
    throw new Error(`${file}: could not decode the published payload`, {cause});
  }
  assert.ok(decoded.equals(bytes), `${file}: published payload differs from the measured input`);
  return compressed;
}

// Measure only files that exist. A raw file may also have a separate,
// explicitly published gzip download. Never compress just to estimate it.
function measureBytes(file, {bytes, download}, compression) {
  const sizes = {file, rawBytes: bytes.length, downloadBytes: download.length};
  if (file.endsWith('.gz')) sizes.gzipBytes = download.length;
  else if (compression === 'published') sizes.gzipBytes = publishedGzip(file + '.gz', bytes).length;
  return sizes;
}

// HTML pages are measured as complete files, including embedded Wasm and JS.
export function measureFile(file, {compression} = {}) {
  if (!file.endsWith('.gz') && compression !== 'published') {
    const {size} = fs.statSync(file);
    return {file, rawBytes: size, downloadBytes: size};
  }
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
  for (const file of files.length ? files : ['miricl.wasm'])
    console.log(JSON.stringify(measureWasm(file), null, 2));
}
