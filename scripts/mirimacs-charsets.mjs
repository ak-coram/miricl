// Build the tables used by international/characters.el and language/japanese.el.
// Follow the pinned rules in admin/{charsets,unidata}/Makefile.in. Run
// upstream awk generators only here, with no writes to the source tree.
import {execFileSync} from 'node:child_process';
import {copyFile, mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {gunzipSync} from 'node:zlib';

const copies = ['CP720', 'CP858', 'JISX213A', 'MULE-ethiopic', 'MULE-ipa',
  'MULE-is13194', 'MULE-lviscii', 'MULE-sisheng', 'MULE-tibetan', 'MULE-uviscii'];

function* records(file, text, pattern, skip) {
  for (const line of text.split(/\r?\n/u)) {
    if (!line || skip.test(line)) continue;
    const row = pattern.exec(line);
    if (!row) throw Error('Unsupported charset record in ' + file + ': ' + line);
    yield row;
  }
}

// compact.awk coalesces runs increasing in both code and Unicode.
function compact(pairs) {
  const hex = (n, width) => '0x' + n.toString(16).toUpperCase().padStart(width, '0');
  let text = '';
  for (let i = 0; i < pairs.length; i++) {
    const [start, unicode] = pairs[i];
    let end = start;
    while (pairs[i + 1]?.[0] === end + 1 && pairs[i + 1][1] === unicode + end - start + 1) {
      i++;
      end++;
    }
    const width = end < 256 ? 2 : 4;
    text += hex(start, width) + (end === start ? '' : '-' + hex(end, width)) + ' ' + hex(unicode, 4) + '\n';
  }
  return text;
}

function generate(cwd, name, files, input) {
  const script = name + '.awk';
  const text = execFileSync(process.env.AWK || 'awk', ['-f', script, ...files], {
    cwd, input, encoding: 'utf8', env: {...process.env, LC_ALL: 'C'}, maxBuffer: Infinity,
  });
  if (!text.length) throw Error('Empty output from ' + script);
  return text;
}

export async function packageCharsets(upstream, site) {
  const src = path.join(upstream, 'admin/charsets');
  const input = file => path.join(src, 'mapfiles', file);
  const output = name => path.join(site, 'charsets', name + '.map');
  await mkdir(path.join(site, 'charsets'), {recursive: true});
  for (const name of copies) await copyFile(input(name + '.map'), output(name));
  let count = copies.length;
  async function emit(name, source, pairs) {
    if (!pairs.length) throw Error('Empty charset ' + name + ' from ' + source);
    await writeFile(output(name), '# Generated from ' + source + '\n' + compact(pairs));
    count++;
  }

  // Only CNS planes 2–7 use this table. Planes 1 and 15 come from EUC-TW.
  const cns = 'cns2ucsdkw.txt';
  const planes = new Map();
  for (const [, plane, code, unicode] of records(cns, await readFile(input(cns), 'utf8'),
    /^C([2-7])-([0-9A-F]{4}) U\+([0-9A-F]{5})\b/u, /^C[1F]-/u)) {
    if (!planes.has(plane)) planes.set(plane, []);
    planes.get(plane).push([parseInt(code, 16), parseInt(unicode, 16)]);
  }
  const byCode = (a, b) => a[0] - b[0];
  for (const plane of '234567')
    await emit('CNS-' + plane, cns, (planes.get(plane) ?? []).sort(byCode));
  // Like mapconv UNICODE2, keep the sort keys and JIS codes in comments
  // until cp51932.awk has consumed them. The first code wins on duplicates.
  const source = await readFile(input('CP932.TXT'), 'utf8');
  const cp932 = Array.from(records('CP932.TXT', source,
    /^(0x[89A-F][0-9A-F]{3})\s+(0x[0-9A-F]{4})\s/u, /^(#|0x[0-9A-F]{2}\s)/u),
    ([, code, unicode]) => code + ' ' + unicode);
  const keyed = generate(src, 'cp932', [], cp932.join('\n') + '\n');
  const sorted = Array.from(records('cp932.awk', keyed,
    /^(0x[0-9A-F]{4}) (0x[0-9A-F]{4}) # ([0-4])(?: [0-9A-F]{4})?$/u, /^$/u))
    .sort((a, b) => a[3] - b[3]);
  await emit('CP932-2BYTE', 'CP932.TXT', sorted.map(([, code, value]) => [Number(code), Number(value)]));

  async function glibc(source, maps) {
    const bytes = await readFile(path.join(src, 'glibc', source + '.gz'));
    const text = gunzipSync(bytes).toString('utf8');
    const body = /^CHARMAP\r?\n([\s\S]*?)^END CHARMAP/mu.exec(text);
    if (!body) throw Error('Missing CHARMAP in ' + source);
    const pairs = [];
    for (const [, unicode, code] of records(source, body[1],
      /^<U([A-F0-9]{4,8})>\s+((?:\/x[0-9a-f]{2}){1,4})\s/u, /^%/u))
      pairs.push([parseInt(code.replaceAll('/x', ''), 16), parseInt(unicode, 16)]);
    pairs.sort(byCode);
    for (const [name, select] of Object.entries(maps))
      await emit(name, 'glibc/localedata/charmaps/' + source, select(pairs));
  }

  // GLIBC-2-7 strips any plane selector and the high bit of both EUC bytes.
  const euc = (pairs, prefix = 0) => pairs
    .filter(([code]) => (code >>> 16) === prefix && (code & 0xffff) >= 0xa000)
    .map(([code, value]) => [code & 0x7f7f, value]);
  const jis = pairs => euc(pairs).map(([code, c]) => [code, c === 0x2015 ? 0x2014 : c]);
  // The 2004 additions are a separate parent of the combined charset.
  const additions = new Set();
  for (const [, value] of records('JISX213A.map', await readFile(input('JISX213A.map'), 'utf8'),
    /^0x[0-9A-F]+ (0x[0-9A-F]+)$/u, /^#/u)) additions.add(Number(value));
  await glibc('EUC-JISX0213', {
    JISX2131: rows => jis(rows).filter(([, c]) => !additions.has(c))
      .map(([code, c]) => [code, c === 0x2299 ? 0x29bf : c]),
    JISX2132: rows => euc(rows, 0x8f),
  });
  await glibc('EUC-JP', {JISX0208: jis, JISX0212: rows => euc(rows, 0x8f)});
  await glibc('JIS_X0201', {JISX0201: rows => rows.filter(([code]) => code < 0xa0)
    .concat(Array.from({length: 0xdf - 0xa1 + 1}, (_, i) => [0xa1 + i, 0xff61 + i]))});
  await glibc('ISO-8859-6', {'8859-6': rows => rows});
  await glibc('EUC-KR', {KSC5601: euc});
  await glibc('EUC-TW', {'CNS-1': euc, 'CNS-F': rows => euc(rows, 0x8eaf)});
  await glibc('GB2312', {GB2312: euc});
  await glibc('BIG5', {BIG5: rows => rows.filter(([code]) => code >= 0xa000)});
  await glibc('BIG5-HKSCS', {'BIG5-HKSCS': rows => rows.filter(([code]) => code >= 0x8000)});
  const generated = [];
  const unidata = path.join(upstream, 'admin/unidata');
  await mkdir(path.join(site, 'lisp/international'), {recursive: true});
  async function library(dir, name, files, input) {
    const text = generate(dir, name === 'charscript' ? 'blocks' : name, files, input);
    const file = 'international/' + name + '.el';
    await writeFile(path.join(site, 'lisp', file), text);
    generated.push(file);
  }
  await library(unidata, 'charscript', ['Blocks.txt', 'emoji-data.txt']);
  await library(unidata, 'emoji-zwj', ['emoji-zwj-sequences.txt', 'emoji-sequences.txt']);
  await library(src, 'cp51932', [], sorted.map(row => row[0]).join('\n') + '\n');
  await library(src, 'eucjp-ms', [], gunzipSync(await readFile(path.join(src, 'glibc/EUC-JP-MS.gz'))));
  return {count, generated};
}
