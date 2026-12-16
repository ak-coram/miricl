// Download only on a cache miss. Render from an authenticated private copy
// so concurrent builds cannot change a file between verification and READ.
import {createHash} from 'node:crypto';
import {execFileSync} from 'node:child_process';
import fs from 'node:fs';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';

const root = fileURLToPath(new URL('../', import.meta.url));
export const metaspecVersion = '1.0.17';
export const metaspecDigest = 'b0538237ba0fd228186383424c2f14c3389fe2073a0b53ec02b3ae1607a0eba7';
const size = 4867848;
const name = `metaspec-${metaspecVersion}.sdoc`;

export function verifyMetaSpec(bytes) {
  if (bytes.length !== size || createHash('sha256').update(bytes).digest('hex') !== metaspecDigest)
    throw new Error(`Invalid length or SHA-256 for ${name}.`);
  return bytes;
}

export async function metaSpecSource() {
  const cache = process.env.MIRICL_METASPEC ?? path.join(root, 'build/editor', name);
  if (fs.existsSync(cache)) {
    const stat = fs.statSync(cache);
    if (!stat.isFile() || stat.size !== size) throw new Error(`Invalid length for ${cache}.`);
    return verifyMetaSpec(fs.readFileSync(cache));
  }
  if (process.env.MIRICL_METASPEC !== undefined) throw new Error(`Missing MetaSpec data at ${cache}.`);
  const response = await fetch('https://metaspec.dev/' + name, {signal: AbortSignal.timeout(60000)});
  if (!response.ok) throw new Error(`Cannot fetch ${name}: HTTP ${response.status}.`);
  const bytes = Buffer.alloc(size);
  let length = 0;
  for await (const chunk of response.body) {
    if (length + chunk.length > size) throw new Error(`Excessive data for ${name}.`);
    bytes.set(chunk, length);
    length += chunk.length;
  }
  verifyMetaSpec(bytes.subarray(0, length));
  fs.mkdirSync(path.dirname(cache), {recursive: true});
  const temporary = fs.mkdtempSync(path.join(path.dirname(cache), '.metaspec-'));
  try {
    fs.writeFileSync(path.join(temporary, name), bytes);
    fs.renameSync(path.join(temporary, name), cache);
  } finally { fs.rmSync(temporary, {recursive: true, force: true}); }
  return bytes;
}

export async function renderMetaSpec() {
  const bytes = await metaSpecSource();
  const work = fs.mkdtempSync(path.join(tmpdir(), 'miricl-metaspec-'));
  try {
    const input = path.join(work, name), output = path.join(work, 'dictionary');
    fs.writeFileSync(input, bytes);
    const heap = process.env.MIRICL_SBCL_DYNAMIC_SPACE_SIZE ?? '8192';
    if (!/^[1-9][0-9]*$/u.test(heap)) throw new Error('Invalid MIRICL_SBCL_DYNAMIC_SPACE_SIZE.');
    execFileSync(process.env.SBCL ?? 'sbcl',
      ['--dynamic-space-size', heap, '--noinform', '--disable-debugger',
       '--script', path.join(root, 'editor/render-metaspec.lisp'), input, output],
      {stdio: 'inherit'});
    return fs.readFileSync(output);
  } finally { fs.rmSync(work, {recursive: true, force: true}); }
}

// Prime the cache separately for offline builds. Always recheck the digest
// in the process that passes the data to the host Lisp reader.
if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  await metaSpecSource();
  console.log(`Verified ${name} (SHA-256 ${metaspecDigest}).`);
}
