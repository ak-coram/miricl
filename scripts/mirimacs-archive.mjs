// Deterministic ustar. All members in the pinned source tree are regular
// files with short ASCII names. The first member records their order and
// byte lengths, so readers can seek without scanning the individual headers.
import {writeFile} from 'node:fs/promises';

function header(name, size) {
  const block = Buffer.alloc(512);
  if (!/^[\x20-\x7e]+$/u.test(name) || name.length > 100)
    throw Error('Unsupported ustar name ' + name);
  block.write(name);
  const octal = (value, offset, digits) => {
    const text = value.toString(8).padStart(digits, '0');
    if (text.length > digits) throw Error('Ustar field overflow for ' + name);
    block.write(text, offset);
  };
  octal(0o644, 100, 7);
  octal(0, 108, 7);
  octal(0, 116, 7);
  octal(size, 124, 11);
  octal(0, 136, 11);
  block.fill(32, 148, 156);
  block.write('0', 156);
  block.write('ustar\0' + '00', 257);
  octal(block.reduce((sum, byte) => sum + byte, 0), 148, 6);
  block[154] = 0;
  return block;
}

export async function writeLibraries(file, sources) {
  const entries = [...sources.keys()].sort().map(name => [name, sources.get(name).length]);
  function* blocks() {
    function* member(name, bytes) {
      yield header(name, bytes.length);
      yield bytes;
      if (bytes.length % 512) yield Buffer.alloc(512 - bytes.length % 512);
    }
    yield* member('index.json', Buffer.from(JSON.stringify(entries)));
    for (const [name] of entries) yield* member('lisp/' + name, sources.get(name));
    yield Buffer.alloc(1024);
  }
  await writeFile(file, blocks());
}
