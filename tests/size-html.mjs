#!/usr/bin/env node
// CHROMIUM=chromium node tests/size-html.mjs [build-directory] [report-directory]
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {pathToFileURL, fileURLToPath} from 'node:url';
import {spawnSync} from 'node:child_process';
import {gzipSync, gunzipSync, brotliCompressSync, brotliDecompressSync, constants} from 'node:zlib';
import {collectImageSizes, renderImageSizes} from '../scripts/build-size-html.mjs';
import {writeCompressedVariants} from '../scripts/wasm-size.mjs';
import {gzipImage} from '../scripts/image-gzip.mjs';

// Exercise the encoder independently of the size reports, including
// stored data, dictionary wraparound, overlapping copies and offset views.
async function checkGzip() {
  const buffer = Buffer.alloc(100000);
  let state = 17;
  for (let i = 0; i < 65537; i++) {
    state = Math.imul(state, 1664525) + 1013904223;
    buffer[i] = state >>> 24;
  }
  buffer.copy(buffer, 65537, 65537 - 32768, 65537);
  // Sparse alphabets with gaps in different parts of the code-length table.
  const sparse = buffer.subarray(0, 16384).map((x, i) =>
    i < 8192 ? (x & 31) * 3 : 128 + (x & 63) * 2);
  for (const input of [Buffer.alloc(0), Buffer.of(0xff), buffer.subarray(0, 65537),
    buffer.subarray(3), sparse, Buffer.from('abcab'.repeat(1000))]) {
    const original = Buffer.from(input);
    const compressed = gzipImage(input);
    assert.deepEqual(input, original);
    assert.deepEqual(gunzipSync(compressed), original);
    const decoded = new Blob([compressed]).stream().pipeThrough(new DecompressionStream('gzip'));
    assert.deepEqual(Buffer.from(await new Response(decoded).arrayBuffer()), original);
    assert.ok(compressed.length <= gzipSync(original, {level: 9}).length);
  }
}
await checkGzip();

function gzipBytes(name, download) {
  if (name.endsWith('.gz')) return download.length;
  return (name.endsWith('.wasm') ? gzipImage(download) : gzipSync(download, {level: 9})).length;
}

function checkMeasurements(report, directory) {
  for (const artifact of report.artifacts) {
    if (artifact.kind === 'application') {
      assert.ok(artifact.files.length, artifact.file + ': application payload must not be empty');
      const sizes = {rawBytes: 0, gzipBytes: 0, brotliBytes: 0, downloadBytes: 0};
      for (const file of artifact.files) {
        const download = fs.readFileSync(path.join(directory, file.file));
        const bytes = file.file.endsWith('.gz') ? gunzipSync(download) : download;
        const measured = {rawBytes: bytes.length, downloadBytes: download.length,
          gzipBytes: gzipBytes(file.file, download),
          brotliBytes: brotliCompressSync(bytes, {params: {[constants.BROTLI_PARAM_QUALITY]: 11}}).length};
        for (const key of Object.keys(sizes)) {
          assert.equal(file[key], measured[key], file.file);
          sizes[key] += measured[key];
        }
      }
      for (const key of Object.keys(sizes)) assert.equal(artifact[key], sizes[key]);
      continue;
    }
    const download = fs.readFileSync(path.join(directory, artifact.file));
    const bytes = artifact.file.endsWith('.gz') ? gunzipSync(download) : download;
    assert.equal(artifact.rawBytes, bytes.length, artifact.file);
    assert.equal(artifact.gzipBytes, gzipBytes(artifact.file, download), artifact.file);
    assert.equal(artifact.downloadBytes, download.length, artifact.file);
    assert.equal(artifact.brotliBytes, brotliCompressSync(bytes,
      {params: {[constants.BROTLI_PARAM_QUALITY]: 11}}).length, artifact.file);
    if (artifact.kind === 'wasm') {
      assert.equal(artifact.sections.reduce((sum, section) => sum + section.bytes, 0), artifact.rawBytes);
      assert.equal(new Set(artifact.sections.map(s => s.name)).size, artifact.sections.length,
        'Repeated Wasm section names must be combined');
    } else assert.equal(artifact.sections, undefined, 'HTML is measured as a complete file');
  }
}

function browserChecks(expected) {
  const check = (condition, message) => { if (!condition) throw new Error(message); };
  const output = document.createElement('output');
  output.id = 'browser-test-result';
  try {
    check(!globalThis.injected, 'Metadata executed as HTML or JavaScript');
    for (const artifact of expected) {
      const rows = document.querySelectorAll(`[data-artifact="${artifact.file}"]`);
      check(rows.length === 1, artifact.file + ': expected one measurement row');
      const row = rows[0];
      check(row?.closest('tbody')?.querySelector('.group'), artifact.file + ': missing report group');
      for (const key of ['rawBytes', 'gzipBytes', 'brotliBytes']) {
        const cell = row.querySelector(`[data-size="${key}"]`);
        check(cell.querySelector('small').textContent === `${artifact[key].toLocaleString('en-US')} bytes`, `${artifact.file}: incorrect ${key}`);
        check(cell.querySelector('strong').textContent === `${(artifact[key] / 1024).toFixed(2)} KiB`, 'Incorrect KiB conversion');
      }
    }
    const sections = document.querySelectorAll('.sections');
    for (const artifact of expected.filter(a => a.kind === 'wasm'))
      check([...sections].some(section => section.querySelector('summary').textContent.startsWith(artifact.file + ' —')),
        artifact.file + ': missing section breakdown');
    for (const section of sections) {
      const names = [...section.querySelectorAll('tbody th')].map(cell => cell.firstChild.textContent);
      check(new Set(names).size === names.length, 'Section chart has repeated names');
    }
    sections[0].querySelector('summary').click();
    check(sections[0].open && sections[0].querySelector('tbody tr'), 'Section breakdown did not open');
    check(document.documentElement.scrollWidth <= innerWidth, 'Page overflows the viewport');
    check(document.querySelector('a[download][href$=".json"]'), 'JSON download missing');
    check(document.querySelectorAll('img, iframe, link[href^="http"]').length === 0, 'External asset or injected markup');
    output.textContent = 'PASS';
  } catch (error) { output.textContent = `FAIL: ${error.message}`; }
  document.body.append(output);
}

const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'miricl-size-html-'));
try {
  const header = Buffer.from([0, 97, 115, 109, 1, 0, 0, 0]);
  fs.writeFileSync(path.join(directory, 'miricl-cold.wasm'), header);
  fs.writeFileSync(path.join(directory, 'miricl-interpreter.wasm'), header);
  const repeatedSections = Buffer.concat([header, Buffer.from([0, 2, 1, 120, 0, 2, 1, 120, 0, 34, 1, 121]),
    Buffer.alloc(32, 97)]);
  fs.writeFileSync(path.join(directory, 'miricl-repl.wasm'), repeatedSections);
  fs.writeFileSync(path.join(directory, 'miricl.wasm'), repeatedSections);
  fs.writeFileSync(path.join(directory, 'miricl-asdf.wasm'), repeatedSections);
  fs.writeFileSync(path.join(directory, 'miricl.html'), '<!doctype html><p>Complete REPL λ🙂</p>'.repeat(100));
  fs.writeFileSync(path.join(directory, 'todo.html'), '<script type="text/x-common-lisp">(print "TODO λ🙂")</script>'.repeat(150));
  fs.mkdirSync(path.join(directory, 'game-of-life/build'), {recursive: true});
  fs.writeFileSync(path.join(directory, 'game-of-life/build/index.html'), '<!doctype html><p>Life λ🙂</p>'.repeat(100));
  fs.writeFileSync(path.join(directory, 'game-of-life/build/miricl-loader.mjs'), 'export class Miricl {}');
  for (const file of ['miricl.wasm', 'game-of-life.wasm'])
    fs.writeFileSync(path.join(directory, 'game-of-life/build', file), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/maxima/site'), {recursive: true});
  for (const file of ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
    'miricl-loader.mjs', 'app-assets.mjs', 'maxima.mjs'])
    fs.writeFileSync(path.join(directory, 'build/maxima/site', file), 'Maxima fixture λ🙂'.repeat(20));
  for (const file of ['miricl.wasm', 'maxima.core'])
    fs.writeFileSync(path.join(directory, 'build/maxima/site', file), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/fricas/site'), {recursive: true});
  for (const file of ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
    'miricl-loader.mjs', 'app-assets.mjs', 'fricas.mjs', 'filesystem-archive.mjs', 'mounted-filesystem.mjs', 'filesystem.bin.gz'])
    fs.writeFileSync(path.join(directory, 'build/fricas/site', file), 'FriCAS fixture λ🙂'.repeat(20));
  for (const file of ['miricl.wasm', 'fricas.wasm'])
    fs.writeFileSync(path.join(directory, 'build/fricas/site', file), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/acl2/site'), {recursive: true});
  for (const file of ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
    'miricl-loader.mjs', 'app-assets.mjs', 'acl2.mjs', 'acl2-books.mjs', 'dev-filesystem.mjs', 'filesystem-archive.mjs', 'filesystem.bin.gz', 'build.json'])
    fs.writeFileSync(path.join(directory, 'build/acl2/site', file), 'ACL2 fixture λ🙂'.repeat(20));
  for (const file of ['miricl.wasm', 'acl2.wasm'])
    fs.writeFileSync(path.join(directory, 'build/acl2/site', file), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/acl2/books'), {recursive: true});
  fs.writeFileSync(path.join(directory, 'build/acl2/books/manifest.json'), '{}');
  fs.writeFileSync(path.join(directory, 'build/acl2/books/filesystem.bin.gz'), gzipSync('book sources'));
  fs.mkdirSync(path.join(directory, 'build/coalton/site'), {recursive: true});
  for (const file of ['index.html', 'client.mjs', 'repl-debugger.mjs', 'app.mjs', 'worker.mjs', 'examples.mjs', 'session-store.mjs', 'app-assets.mjs', 'coalton.mjs', 'miricl-loader.mjs', 'build.json'])
    fs.writeFileSync(path.join(directory, 'build/coalton/site', file), 'Coalton fixture λ🙂'.repeat(20));
  for (const file of ['miricl.wasm', 'coalton.wasm'])
    fs.writeFileSync(path.join(directory, 'build/coalton/site', file), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/mcclim/site'), {recursive: true});
  for (const file of ['index.html', 'app.mjs', 'startup.lisp', 'miricl-loader.mjs'])
    fs.writeFileSync(path.join(directory, 'build/mcclim/site', file), 'McCLIM fixture λ🙂');
  fs.writeFileSync(path.join(directory, 'build/mcclim/site/miricl-mcclim.wasm'), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/lem/site'), {recursive: true});
  for (const file of ['index.html', 'app.mjs', 'miricl-loader.mjs'])
    fs.writeFileSync(path.join(directory, 'build/lem/site', file), 'LEM fixture λ🙂');
  fs.writeFileSync(path.join(directory, 'build/lem/site/miricl-lem.wasm'), repeatedSections);
  const quilSite = path.join(directory, 'build/quil/site');
  fs.mkdirSync(quilSite, {recursive: true});
  for (const file of ['index.html', 'style.css', 'ui.mjs', 'worker.mjs', 'miricl-loader.mjs', 'NOTICES.txt'])
    fs.writeFileSync(path.join(quilSite, file), 'Quil fixture ' + file);
  fs.writeFileSync(path.join(quilSite, 'quil.wasm.gz'), gzipSync(repeatedSections));
  fs.mkdirSync(path.join(directory, 'build/clysm/site'), {recursive: true});
  fs.writeFileSync(path.join(directory, 'build/clysm/site/index.html'), '<p>Clysm bootstrap λ🙂</p>');
  fs.writeFileSync(path.join(directory, 'build/clysm/site/filesystem.bin.gz'), gzipSync('Clysm Lisp sources'));
  for (const app of ['build/lem/site', 'game-of-life/build', 'build/maxima/site', 'build/fricas/site', 'build/acl2/site', 'build/coalton/site', 'build/mcclim/site']) {
    for (const name of fs.readdirSync(path.join(directory, app))) {
      if (name.endsWith('.gz')) {
        const file = path.join(directory, app, name);
        fs.writeFileSync(file, gzipSync(fs.readFileSync(file), {level: 9}));
        continue;
      }
      if (!/\.(?:wasm|core)$/.test(name)) continue;
      const file = path.join(directory, app, name);
      fs.writeFileSync(file + '.gz', gzipSync(fs.readFileSync(file), {level: 9}));
      fs.rmSync(file);
    }
  }
  const miricljSite = path.join(directory, 'build/miriclj/site');
  fs.mkdirSync(miricljSite, {recursive: true});
  const helpers = ['dev-status.mjs', 'repl-development.mjs', 'repl-modules.mjs'];
  const languageAssets = ['index.html', ...helpers, 'examples/dispatch.clj', 'examples/chess.clj',
    'examples/chess.mjs', 'miriclj-image.wasm.gz'];
  for (const helper of helpers) fs.writeFileSync(path.join(miricljSite, helper), 'export {}');
  fs.mkdirSync(path.join(miricljSite, 'examples'));
  fs.writeFileSync(path.join(miricljSite, 'examples/dispatch.clj'), '(inc 41)');
  fs.writeFileSync(path.join(miricljSite, 'examples/chess.clj'), '(chess/Chess.)');
  fs.writeFileSync(path.join(miricljSite, 'examples/chess.mjs'), 'export class Chess {}');
  fs.writeFileSync(path.join(miricljSite, 'index.html'), '<p>miriclj</p>');
  fs.writeFileSync(path.join(miricljSite, 'miriclj-image.wasm.gz'), gzipSync(repeatedSections));
  const wasiArtifact = 'build/miriclj/site/miriclj-repl.wasm';
  const wasiCommand = path.join(directory, wasiArtifact);
  fs.writeFileSync(wasiCommand, Buffer.from([0, 97, 115, 109, 13, 0, 1, 0]));
  const manifest = path.join(miricljSite, 'build.json');
  for (const invalid of ['examples/../worker.mjs', 'examples/nested/worker.mjs', 'examples/app.js']) {
    fs.writeFileSync(manifest, JSON.stringify({assets: [...languageAssets, invalid]}));
    assert.throws(() => collectImageSizes(directory), /Invalid miriclj site asset list/);
  }
  fs.writeFileSync(manifest, JSON.stringify({assets: languageAssets}));
  const mirielSite = path.join(directory, 'build/miriel/site');
  fs.mkdirSync(mirielSite, {recursive: true});
  fs.writeFileSync(path.join(mirielSite, 'index.html'), '<p>miriel</p>');
  fs.writeFileSync(path.join(mirielSite, 'miriel.wasm'), repeatedSections);
  fs.copyFileSync(wasiCommand, path.join(mirielSite, 'miriel-repl.wasm'));
  fs.writeFileSync(path.join(mirielSite, 'build.json'), JSON.stringify({assets: ['index.html', 'miriel.wasm']}));
  const editorSite = path.join(directory, 'build/mirimacs/site');
  fs.mkdirSync(editorSite, {recursive: true});
  for (const asset of ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'canvas.mjs', 'display.mjs',
    'host.mjs', 'miricl-loader.mjs', 'lisp.tar']) fs.writeFileSync(path.join(editorSite, asset), asset);
  fs.writeFileSync(path.join(editorSite, 'mirimacs-browser.wasm'), repeatedSections);
  fs.writeFileSync(path.join(editorSite, '../mirimacs-node.wasm'), repeatedSections);
  fs.mkdirSync(path.join(directory, 'build/npm'), {recursive: true});
  const npmPackage = gzipSync(Buffer.from('test package'));
  fs.writeFileSync(path.join(directory, 'build/npm/mirimacs-1.0.0.tgz'), npmPackage);
  const bundles = new Map([['gocl', 'study.wasm'], ['goclj', 'study.wasm'], ['raftclj', 'raftclj.wasm']]);
  for (const [app, bundle] of bundles) {
    const root = path.join(directory, 'build', app);
    fs.mkdirSync(path.join(root, 'site'), {recursive: true});
    for (const file of ['index.html', app === 'raftclj' ? 'style.css' : 'go.css', 'miricl-loader.mjs', 'LICENSES.txt'])
      fs.writeFileSync(path.join(root, 'site', file), app + ' ' + file);
    fs.writeFileSync(path.join(root, 'site', bundle), repeatedSections);
    fs.writeFileSync(path.join(root, 'site', bundle + '.gz'), gzipImage(repeatedSections));
    if (app === 'gocl') fs.writeFileSync(path.join(root, 'site', 'miricl.wasm.gz'), gzipImage(repeatedSections));
    else fs.writeFileSync(path.join(root, 'site', 'miriclj-image.wasm.gz'), gzipSync(repeatedSections));
    fs.writeFileSync(path.join(root, 'index.html'), app + ' offline');
  }
  const base = collectImageSizes(directory);
  assert.doesNotThrow(() => renderImageSizes(base));
  const launchers = ['build/launchers/miricl', 'build/launchers/miriclj', 'build/launchers/miriel'];
  fs.mkdirSync(path.join(directory, 'build/launchers'));
  const record = key => `#@${key} ${gzipSync(key).toString('base64')}\n`;
  const mcp = file => record('mcp') + record('mcpProtocol') + (file.endsWith('miricl') ? record('mcpInspect') : '');
  for (const file of launchers)
    fs.writeFileSync(path.join(directory, file), '#!/bin/sh\n# ' + file + '\n' + record('image') + mcp(file));
  const editorLibraries = ['miricl-swank.wasm', 'miricl-slynk.wasm', 'miricl-lsp.wasm',
    'miriclj-nrepl.wasm', 'miriclj-lsp.wasm', 'build/miriel/site/miriel-lsp.wasm'];
  for (const file of editorLibraries)
    fs.writeFileSync(path.join(directory, file), Buffer.concat([header, Buffer.from([0, file.length + 1, file.length]), Buffer.from(file)]));
  const hostile = '</dd><script>globalThis.injected=true</script><img src=x onerror="globalThis.injected=true"> & λ🙂';
  const report = collectImageSizes(directory, {generatedAt: '2026-11-05T12:00:00.000Z',
    commit: hostile, runURL: 'https://example.com/run?a=1&b=2'});
  checkMeasurements(report, directory);
  for (const file of editorLibraries)
    assert.equal(report.artifacts.find(artifact => artifact.file === file)?.kind, 'wasm', file);
  assert.deepEqual(report.artifacts.filter(row => row.kind === 'launcher').map(row => row.file), launchers);
  for (const file of launchers) {
    const launcher = report.artifacts.find(row => row.file === file);
    assert.equal(launcher.mcpBytes, Buffer.byteLength(mcp(file)));
    assert.throws(() => renderImageSizes({...report, artifacts: report.artifacts.map(row =>
      row === launcher ? {...row, mcpBytes: row.rawBytes + 1} : row)}), /MCP byte count/);
  }
  const applications = report => report.artifacts.filter(artifact => artifact.kind === 'application');
  assert.deepEqual(applications(report), applications(base), 'Optional editor servers must not affect application totals');
  const miriclj = report.artifacts.find(artifact => artifact.file === 'miriclj/');
  assert.deepEqual(new Set(miriclj.files.map(file => path.posix.relative('build/miriclj/site', file.file))),
    new Set([...languageAssets, 'build.json']));
  const wasi = report.artifacts.find(artifact => artifact.file === wasiArtifact);
  assert.equal(wasi.kind, 'wasm');
  assert.equal(wasi.rawBytes, fs.statSync(wasiCommand).size);
  assert.match(renderImageSizes(report), /href="miriclj\/"/);
  assert.match(renderImageSizes(report), /href="miriel\/"/);
  assert.match(renderImageSizes(report), /href="mirimacs\/"/);
  const editor = report.artifacts.find(row => row.file === 'mirimacs/');
  assert.ok(editor.files.some(file => file.file.endsWith('/mirimacs-browser.wasm')));
  assert.ok(!editor.files.some(file => file.file.endsWith('lisp.tar') || file.file.endsWith('mirimacs-node.wasm')));
  assert.ok(report.artifacts.some(row => row.file === 'build/mirimacs/site/lisp.tar'));
  assert.equal(report.artifacts.find(row => row.file === 'build/mirimacs/mirimacs-node.wasm').npmBytes,
    npmPackage.length);
  assert.equal(report.artifacts.find(row => row.file === 'build/miriel/site/miriel-repl.wasm').rawBytes,
    fs.statSync(wasiCommand).size);
  assert(report.artifacts.find(row => row.file === 'miriel/').files.some(file => file.file === 'build/miriel/site/miriel.wasm'));
  for (const [app, bundle] of bundles) {
    const site = report.artifacts.find(row => row.file === app + '/');
    const image = 'build/' + app + '/site/' + bundle;
    assert.ok(site.files.some(row => row.file === image + '.gz'));
    assert.ok(renderImageSizes(report).includes(`href="${app}/"`));
    assert.equal(report.artifacts.find(row => row.file === image).kind, 'wasm');
    assert.equal(report.artifacts.find(row => row.file === 'build/' + app + '/index.html').kind, 'html');
  }
  const lem = report.artifacts.find(artifact => artifact.file === 'lem/');
  assert.ok(lem.files.some(file => file.file.endsWith('/miricl-lem.wasm.gz')));
  assert.ok(!lem.files.some(file => file.file.endsWith('/miricl.wasm.gz')), 'The embedded compiler is counted once');
  for (const file of ['app.mjs', 'miricl-loader.mjs'])
    assert.equal(report.artifacts.find(artifact => artifact.file === 'build/lem/site/' + file).rawBytes,
      fs.statSync(path.join(directory, 'build/lem/site', file)).size);
  assert.match(renderImageSizes(report), /href="lem\/"/);
  const quil = report.artifacts.find(artifact => artifact.file === 'quil/');
  for (const file of fs.readdirSync(quilSite))
    assert.ok(quil.files.some(row => row.file === 'build/quil/site/' + file), file);
  assert.match(renderImageSizes(report), /href="quil\/"/);
  assert.doesNotThrow(() => renderImageSizes({...report,
    artifacts: report.artifacts.filter(artifact => artifact.file !== 'lem/' && !artifact.file.startsWith('build/lem/'))}));
  const selectedRoot = path.join(directory, 'lem-only');
  fs.mkdirSync(selectedRoot); fs.copyFileSync(path.join(directory, 'miricl.wasm'), path.join(selectedRoot, 'miricl.wasm'));
  fs.cpSync(path.join(directory, 'build/lem/site'), path.join(selectedRoot, 'build/lem/site'), {recursive: true});
  const selectedLem = collectImageSizes(selectedRoot, {selection: 'lem'});
  checkMeasurements(selectedLem, selectedRoot);
  assert.doesNotThrow(() => renderImageSizes(selectedLem));
  assert.ok(selectedLem.artifacts.every(artifact => artifact.file === 'miricl.wasm' || artifact.file === 'lem/' || artifact.file.startsWith('build/lem/')));
  const checkpoint = path.join(directory, 'build/acl2/site/acl2-image.wasm.gz');
  fs.writeFileSync(checkpoint, gzipSync(repeatedSections));
  fs.writeFileSync(path.join(directory, 'build/acl2/site/build.json'), JSON.stringify({imageBytes: repeatedSections.length}));
  const restoredReport = collectImageSizes(directory);
  checkMeasurements(restoredReport, directory);
  assert.equal(restoredReport.artifacts.find(artifact => artifact.file.endsWith('/acl2-image.wasm.gz')).uncompressedBytes,
    repeatedSections.length);
  assert.match(renderImageSizes(restoredReport), /<a href="acl2\/">ACL2<\/a>/);
  const coaltonCheckpoint = path.join(directory, 'build/coalton/site/coalton-image.wasm.gz');
  fs.writeFileSync(coaltonCheckpoint, gzipSync(repeatedSections));
  fs.writeFileSync(path.join(directory, 'build/coalton/site/build.json'), JSON.stringify({snapshotBytes: repeatedSections.length}));
  const restoredCoalton = collectImageSizes(directory);
  checkMeasurements(restoredCoalton, directory);
  assert.equal(restoredCoalton.artifacts.find(artifact => artifact.file.endsWith('/coalton-image.wasm.gz')).uncompressedBytes,
    repeatedSections.length);
  assert.doesNotThrow(() => renderImageSizes(restoredCoalton));
  const payloads = new Set(restoredCoalton.artifacts.flatMap(artifact =>
    (artifact.files ?? [artifact]).map(file => file.file).filter(name => /\.(?:wasm|gz)$/.test(name))));
  for (const name of payloads) {
    const file = path.join(directory, name);
    const input = fs.readFileSync(file);
    const gzipInput = name.endsWith('.gz');
    const base = gzipInput ? file.slice(0, -3) : file;
    writeCompressedVariants(file);
    assert.deepEqual(fs.readFileSync(file), input);
    const bytes = gzipInput ? gunzipSync(input) : input;
    assert.deepEqual(gunzipSync(fs.readFileSync(base + '.gz')), bytes);
    assert.deepEqual(brotliDecompressSync(fs.readFileSync(base + '.br')), bytes);
  }
  const publishedOptions = {publishedPayloads: true, generatedAt: restoredCoalton.generatedAt};
  assert.deepEqual(collectImageSizes(directory, publishedOptions), restoredCoalton);
  const downloads = [...editorLibraries, ...launchers, 'build/quil/site/quil.wasm.gz'];
  for (const file of downloads) {
    const missing = path.join(directory, file);
    fs.renameSync(missing, missing + '.saved');
    assert.throws(() => collectImageSizes(directory, publishedOptions), error => error.message.includes(file));
    const partial = collectImageSizes(directory);
    for (const name of downloads)
      assert.equal(partial.artifacts.some(row => row.file === name), name !== file, name);
    fs.renameSync(missing + '.saved', missing);
  }
  const publishedRuntime = path.join(directory, 'miricl.wasm');
  const gzipVariant = publishedRuntime + '.gz', brotliVariant = publishedRuntime + '.br';
  const alternateGzip = gzipSync(repeatedSections, {level: 0});
  const alternateBrotli = brotliCompressSync(repeatedSections, {params: {[constants.BROTLI_PARAM_QUALITY]: 0}});
  assert.notEqual(alternateGzip.length, fs.statSync(gzipVariant).size);
  assert.notEqual(alternateBrotli.length, fs.statSync(brotliVariant).size);
  fs.writeFileSync(gzipVariant, alternateGzip);
  fs.writeFileSync(brotliVariant, alternateBrotli);
  const publishedRow = collectImageSizes(directory, publishedOptions).artifacts.find(artifact => artifact.file === 'miricl.wasm');
  assert.equal(publishedRow.gzipBytes, alternateGzip.length);
  assert.equal(publishedRow.brotliBytes, alternateBrotli.length);
  assert.equal(publishedRow.downloadBytes, repeatedSections.length);
  assert.deepEqual(collectImageSizes(directory, {generatedAt: restoredCoalton.generatedAt}), restoredCoalton);
  fs.writeFileSync(brotliVariant, brotliCompressSync(Buffer.alloc(repeatedSections.length)));
  assert.throws(() => collectImageSizes(directory, publishedOptions), /miricl\.wasm\.br.*differs/);
  fs.rmSync(brotliVariant);
  assert.throws(() => collectImageSizes(directory, publishedOptions), /miricl\.wasm\.br/);
  fs.rmSync(checkpoint);
  fs.rmSync(coaltonCheckpoint);
  const withoutAcl2 = {...report, artifacts: report.artifacts.filter(a => a.file !== 'acl2/' && !a.file.startsWith('build/acl2/'))};
  assert.doesNotThrow(() => renderImageSizes(withoutAcl2), 'Existing CI builds can omit the development ACL2 artifacts');
  assert.doesNotThrow(() => renderImageSizes({...withoutAcl2,
    artifacts: withoutAcl2.artifacts.filter(a => a.file !== 'coalton/' && !a.file.startsWith('build/coalton/'))}));
  const precompiled = report.artifacts.find(artifact => artifact.file === 'miricl.wasm');
  assert.deepEqual(precompiled.sections.find(s => s.name === 'custom:x'),
    {name: 'custom:x', bytes: 8, count: 2});
  assert.match(precompiled.description, /bootstrapped native compiler/);
  const hostileReport = structuredClone(report);
  hostileReport.artifacts[0].description = hostile;
  hostileReport.artifacts[0].sections[0].name = hostile;
  const html = renderImageSizes(hostileReport);
  assert.ok(!html.includes(hostile));
  assert.ok(!html.includes('<script>'), 'The report itself needs no JavaScript');
  assert.ok(!html.includes('@@'));
  assert.match(html, /run\?a=1&amp;b=2/);
  assert.ok(!renderImageSizes({...report, runURL: 'javascript:alert(1)'}).includes('javascript:'));
  assert.throws(() => renderImageSizes({...report, artifacts: []}), /Expected measurements/);
  assert.throws(() => renderImageSizes({...report, artifacts: report.artifacts.map(a => ({...a, rawBytes: -1}))}), /Invalid/);
  assert.throws(() => renderImageSizes(report, {replPage: 'javascript:alert(1)'}), /local filenames/);
  const corrupt = structuredClone(report);
  corrupt.artifacts[0].sections[0].bytes++;
  assert.throws(() => renderImageSizes(corrupt), /Section sizes/);
  const incorrectTotal = structuredClone(report);
  incorrectTotal.artifacts.find(a => a.kind === 'application').rawBytes++;
  assert.throws(() => renderImageSizes(incorrectTotal), /Application totals/);

  const builder = fileURLToPath(new URL('../scripts/build-size-html.mjs', import.meta.url));
  const generated = spawnSync(process.execPath, [builder, directory], {encoding: 'utf8'});
  assert.ifError(generated.error);
  assert.equal(generated.status, 0, generated.stderr);
  checkMeasurements(JSON.parse(fs.readFileSync(path.join(directory, 'image-sizes.json'), 'utf8')), directory);
  assert.match(fs.readFileSync(path.join(directory, 'image-sizes.html'), 'utf8'), /href="miricl.html"/);
  const localHtml = fs.readFileSync(path.join(directory, 'image-sizes.html'), 'utf8');
  assert.match(localHtml, /href="\.\/miricl\.wasm" download/);
  assert.match(localHtml, /href="\.\/build\/miriclj\/site\/miriclj-image\.wasm\.gz" download/);
  assert.doesNotMatch(localHtml, /href="\.\/miricl\.wasm\.br" download/);
  for (const file of launchers)
    assert.ok(localHtml.includes(`href="./${file}" download`), file);
  // CI assembles a flat site with each application in its own directory.
  const publicDir = path.join(directory, 'public');
  fs.mkdirSync(publicDir);
  fs.cpSync(path.join(directory, 'build/launchers'), path.join(publicDir, 'bin'), {recursive: true});
  const payloadFiles = new Set(report.artifacts.flatMap(row => (row.files ?? [row]).map(item => item.file)));
  for (const file of payloadFiles)
    if (/\.(?:wasm|gz)$/.test(file)) writeCompressedVariants(path.join(directory, file));
  for (const file of fs.readdirSync(directory).filter(name => /^miricl.*\.wasm(?:\.(?:gz|br))?$/.test(name)))
    fs.copyFileSync(path.join(directory, file), path.join(publicDir, file));
  fs.cpSync(path.join(directory, 'game-of-life/build'), path.join(publicDir, 'game-of-life'), {recursive: true});
  for (const app of fs.readdirSync(path.join(directory, 'build'))) {
    const site = path.join(directory, 'build', app, 'site');
    if (fs.existsSync(site)) fs.cpSync(site, path.join(publicDir, app), {recursive: true});
    if (bundles.has(app))
      fs.copyFileSync(path.join(directory, 'build', app, 'index.html'), path.join(publicDir, app, 'offline.html'));
  }
  const siteReport = path.join(publicDir, 'image-sizes.html');
  const siteBuild = spawnSync(process.execPath, [builder, '--published-payloads', '--site-layout', directory, siteReport, 'index.html'], {encoding: 'utf8'});
  assert.equal(siteBuild.status, 0, siteBuild.stderr);
  const siteHtml = fs.readFileSync(siteReport, 'utf8');
  assert.match(siteHtml, /href="\.\/mirimacs\/mirimacs-browser\.wasm\.br" download/);
  assert.doesNotMatch(siteHtml, /href="[^"]*mirimacs-node\.wasm"/);
  assert.ok(siteHtml.includes('downloads as ' + npmPackage.length + ' bytes'));
  const siteJson = JSON.parse(fs.readFileSync(path.join(publicDir, 'image-sizes.json'), 'utf8'));
  for (const file of editorLibraries) {
    assert.deepEqual(siteJson.artifacts.find(row => row.file === file), report.artifacts.find(row => row.file === file));
    const url = file.replace('build/miriel/site/', 'miriel/');
    for (const suffix of ['', '.gz', '.br']) assert.ok(siteHtml.includes(`href="./${url}${suffix}" download`), url + suffix);
  }
  for (const image of ['miriel.wasm', 'miriel-repl.wasm'])
    for (const suffix of ['', '.gz', '.br'])
      assert.ok(siteHtml.includes(`href="./miriel/${image}${suffix}" download`), image + suffix);
  for (const file of launchers) {
    const link = `href="./bin/${path.basename(file)}" download`;
    assert.ok(siteHtml.split('</tbody>')[0].includes(link), link);
    assert.ok(siteHtml.includes(`${mcp(file).length} bytes for MCP. Run <code>${path.basename(file)} --mcp</code>`));
  }
  for (const [app, bundle] of bundles)
    for (const file of ['offline.html', bundle, bundle + '.gz', bundle + '.br'])
      assert.ok(siteHtml.includes(`href="./${app}/${file}" download`), file);
  for (const target of ['miricl.wasm', 'miricl.wasm.gz', 'miricl.wasm.br', 'game-of-life/game-of-life.wasm.gz',
    'miriclj/miriclj-image.wasm.gz', 'miriclj/miriclj-image.wasm.br', 'maxima/maxima.core.gz',
    'quil/quil.wasm.gz', 'quil/quil.wasm.br'])
    assert.ok(siteHtml.includes(`href="./${target}" download`), target);
  for (const [, href] of siteHtml.matchAll(/href="([^"]+)" download/g))
    assert.ok(fs.statSync(path.resolve(publicDir, href)).isFile(), href);
  assert.match(renderImageSizes(report, {replPage: 'index.html'}), /href="index.html"/);
  const missing = path.join(directory, 'todo.html');
  fs.renameSync(missing, missing + '.saved');
  assert.throws(() => collectImageSizes(directory), /todo\.html/, 'Missing browser pages must not silently disappear');
  fs.renameSync(missing + '.saved', missing);

  const browserReports = [{html, report: hostileReport, width: 390}];
  if (process.argv[2]) {
    const build = path.resolve(process.argv[2]);
    const published = path.resolve(process.argv[3] ?? build);
    const actual = JSON.parse(fs.readFileSync(path.join(published, 'image-sizes.json'), 'utf8'));
    checkMeasurements(actual, build);
    browserReports.push({html: fs.readFileSync(path.join(published, 'image-sizes.html'), 'utf8'), report: actual, width: 1200});
  }
  for (const [index, page] of browserReports.entries()) {
    const file = path.join(directory, `browser-${index}.html`);
    const expected = page.report.artifacts.map(({file, kind, rawBytes, gzipBytes, brotliBytes}) => ({file, kind, rawBytes, gzipBytes, brotliBytes}));
    fs.writeFileSync(file, page.html.replace('</body>', `<script>(${browserChecks.toString()})(${JSON.stringify(expected)});</script></body>`));
    const browser = spawnSync(process.env.CHROMIUM ?? 'chromium', [
      '--headless', '--no-sandbox', '--disable-gpu', '--no-first-run',
      '--no-default-browser-check', '--disable-background-networking',
      '--host-resolver-rules=MAP * ~NOTFOUND', `--window-size=${page.width},844`,
      `--user-data-dir=${path.join(directory, `profile-${index}`)}`, '--dump-dom', pathToFileURL(file).href,
    ], {encoding: 'utf8', timeout: 30_000, maxBuffer: 4 * 1024 * 1024});
    assert.ifError(browser.error);
    assert.equal(browser.status, 0, browser.stderr);
    const result = browser.stdout.match(/<output id="browser-test-result">([^<]*)<\/output>/)?.[1];
    assert.equal(result, 'PASS', result ?? browser.stderr);
  }
  console.log('Image sizes: complete HTML and Wasm files, compression, section accounting, CLI, escaping, offline display, and mobile layout pass.');
} finally {
  fs.rmSync(directory, {recursive: true, force: true, maxRetries: 5, retryDelay: 100});
}
