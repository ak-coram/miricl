#!/usr/bin/env node
// node scripts/build-size-html.mjs [--published-payloads] [--site-layout] [build-directory] [output.html] [repl-page] [life-directory] [maxima-directory] [fricas-directory]
import fs from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {measureFile, measureWasm} from './wasm-size.mjs';

const runtime = [
  {file: 'miricl-cold.wasm', description: 'Cold interpreter and compiler for bootstrapping', kind: 'wasm'},
  {file: 'miricl-interpreter.wasm', description: 'Import-free interpreter with the compact HIR compiler', kind: 'wasm'},
  {file: 'miricl.wasm', description: 'Import-free interpreter with bootstrapped native compiler', kind: 'wasm'},
  {file: 'miricl-repl.wasm', description: 'Terminal REPL, precompiled compiler and development relay for Node and WASI', kind: 'wasm'},
  {file: 'miricl-asdf.wasm', description: 'Optional ASDF and UIOP library', kind: 'wasm'},
];
const launchers = [
  {file: 'build/launchers/miricl', kind: 'launcher',
    description: 'Common Lisp launcher for Node.js with ASDF, Quicklisp, Swank, Slynk and LSP'},
  {file: 'build/launchers/miriclj', kind: 'launcher',
    description: 'Clojure launcher for Node.js with nREPL and LSP'},
  {file: 'build/launchers/miriel', kind: 'launcher',
    description: 'Emacs Lisp launcher for Node.js with an interactive REPL, LSP and MCP'},
];
const clEditorLibraries = [
  {file: 'miricl-swank.wasm', description: 'Optional Swank server for SLIME', kind: 'wasm'},
  {file: 'miricl-slynk.wasm', description: 'Optional Slynk server for SLY', kind: 'wasm'},
  {file: 'miricl-lsp.wasm', description: 'Optional Common Lisp language server for LSP clients', kind: 'wasm'},
];
const cljEditorLibraries = [
  {file: 'miriclj-nrepl.wasm', description: 'Optional nREPL server for miriclj', kind: 'wasm'},
  {file: 'miriclj-lsp.wasm', description: 'Clojure language server with clj-kondo diagnostics', kind: 'wasm'},
];
const applications = [
  {file: 'miricl.html', description: 'Complete browser REPL page', kind: 'html'},
  {file: 'todo.html', description: 'Complete Common Lisp + CLOS TODO page', kind: 'html'},
  {file: 'game-of-life/', description: 'Game of Life — total HTML, loader, runtime image and application',
    kind: 'application', files: ['game-of-life/build/index.html', 'game-of-life/build/miricl-loader.mjs',
      'game-of-life/build/miricl.wasm.gz', 'game-of-life/build/game-of-life.wasm.gz']},
  {file: 'game-of-life/build/game-of-life.wasm.gz', description: 'Game of Life — Lisp payload only (included in total above)', kind: 'wasm'},
  {file: 'maxima/', description: 'Maxima — HTML, scripts, interpreter and optimized core',
    kind: 'application', files: ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
      'miricl-loader.mjs', 'app-assets.mjs', 'maxima.mjs', 'miricl.wasm.gz', 'maxima.core.gz'].map(file => `build/maxima/site/${file}`)},
  {file: 'build/maxima/site/maxima.core.gz', description: 'Maxima — optimized Lisp core (included in total above)', kind: 'wasm'},
  {file: 'fricas/', description: 'FriCAS — initial HTML, scripts, interpreter, optimized image and algebra filesystem',
    kind: 'application', files: ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
      'miricl-loader.mjs', 'app-assets.mjs', 'fricas.mjs', 'filesystem-archive.mjs', 'mounted-filesystem.mjs', 'miricl.wasm.gz', 'fricas.wasm.gz', 'filesystem.bin.gz'].map(file => `build/fricas/site/${file}`)},
  {file: 'build/fricas/site/fricas.wasm.gz', description: 'FriCAS — optimized Lisp payload (included in total above)', kind: 'wasm'},
];
const acl2Scripts = ['index.html', 'app.mjs', 'examples.mjs', 'session-store.mjs', 'worker.mjs',
  'miricl-loader.mjs', 'app-assets.mjs', 'acl2.mjs', 'acl2-books.mjs', 'dev-filesystem.mjs', 'filesystem-archive.mjs'];
const acl2Preview = [
  {file: 'acl2/', description: 'ACL2 — HTML, scripts, interpreter, native compiled core and system sources (bootstrap unverified)',
    kind: 'application', files: [...acl2Scripts,
      'miricl.wasm.gz', 'acl2.wasm.gz', 'filesystem.bin.gz'].map(file => `build/acl2/site/${file}`)},
  {file: 'build/acl2/site/acl2.wasm.gz', description: 'ACL2 — native compiled prover payload (included in total above; no initialized world)', kind: 'wasm'},
  {file: 'build/acl2/site/filesystem.bin.gz', description: 'ACL2 — compressed system sources (included in total above)', kind: 'data'},
];
const acl2ImageFile = 'acl2-image.wasm.gz';
const acl2Image = [
  {file: 'acl2/', description: 'ACL2 — HTML, scripts and initialized native prover image',
    kind: 'application', files: [...acl2Scripts, acl2ImageFile].map(file => `build/acl2/site/${file}`)},
  {file: `build/acl2/site/${acl2ImageFile}`, description: 'ACL2 — compressed initialized world and runtime (included in total above)', kind: 'data'},
];
const booksArtifact = {file: 'build/acl2/books/filesystem.bin.gz',
  description: 'ACL2 — selected math book sources and dependencies, separate on-demand download; no precompiled books', kind: 'data'};
const coaltonScripts = ['index.html', 'client.mjs', 'repl-debugger.mjs', 'app.mjs', 'worker.mjs', 'examples.mjs', 'session-store.mjs', 'app-assets.mjs', 'coalton.mjs',
  'miricl-loader.mjs', 'build.json'];
const coaltonArtifacts = [
  {file: 'coalton/', description: 'Lisp and Coalton REPL — scripts, examples, interpreter and native compiler and standard library',
    kind: 'application', files: [...coaltonScripts, 'miricl.wasm.gz', 'coalton.wasm.gz'].map(file => `build/coalton/site/${file}`)},
  {file: 'build/coalton/site/coalton.wasm.gz', description: 'Coalton — native compiled compiler and standard library (included in total above)', kind: 'wasm'},
];
const coaltonImageFile = 'coalton-image.wasm.gz';
const coaltonImage = [
  {file: 'coalton/', description: 'Lisp and Coalton REPL — scripts, examples and initialized native compiler and standard library',
    kind: 'application', files: [...coaltonScripts, coaltonImageFile].map(file => `build/coalton/site/${file}`)},
  {file: `build/coalton/site/${coaltonImageFile}`, description: 'Coalton — compressed initialized compiler, standard library and runtime (included in total above)', kind: 'data'},
];
const miricljImage = {file: 'build/miriclj/site/miriclj-image.wasm.gz', kind: 'wasm',
  description: 'miriclj — initialized language, runtime and compiler (included in total above)'};
const mirielImage = {file: 'build/miriel/site/miriel.wasm', kind: 'wasm',
  description: 'miriel — initialized Elisp libraries, runtime and compiler (included in total above)'};
const mirielWasi = {file: 'build/miriel/site/miriel-repl.wasm', kind: 'wasm',
  description: 'miriel — standalone Elisp REPL for Wasmtime'};
const mirielLsp = {file: 'build/miriel/site/miriel-lsp.wasm', kind: 'wasm',
  description: 'Emacs Lisp language server for miriel'};
const mirimacsNode = {file: 'build/mirimacs/mirimacs-node.wasm', kind: 'wasm',
  description: 'Terminal editor image for Node.js'};
function mirimacsBrowser(root) {
  const image = root + 'mirimacs-browser.wasm';
  return [
    {file: 'mirimacs/', kind: 'application', description: 'Browser editor at startup, including Emacs data files',
      files: ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'canvas.mjs', 'display.mjs',
        'host.mjs', 'miricl-loader.mjs', 'mirimacs-browser.wasm'].map(file => root + file)},
    {file: image, kind: 'wasm', description: 'Browser editor image (included in startup total)'},
    {file: root + 'lisp.tar', kind: 'data',
      description: 'Optional Emacs Lisp sources, fetched by byte range on demand'},
  ];
}
const miricljWasi = {file: 'build/miriclj/site/miriclj-repl.wasm', kind: 'wasm',
  description: 'miriclj — Clojure REPL for Node and Wasmtime'};
function bundledApp(name, bundle, css, runtime, description) {
  const image = `build/${name}/site/${bundle}`;
  const site = ['index.html', css, 'miricl-loader.mjs', runtime, 'LICENSES.txt'].map(file => `build/${name}/site/${file}`);
  return [
    {file: name + '/', kind: 'application', files: [...site, image + '.gz'],
      description: name + ' — ' + description + ', page, styles, runtime, loader and notices'},
    {file: image, kind: 'wasm', description: name + ' — compiled application (included in site total)'},
    {file: `build/${name}/index.html`, kind: 'html', description: name + ' — standalone offline download'},
  ];
}
const bundledApps = [
  bundledApp('gocl', 'study.wasm', 'go.css', 'miricl.wasm.gz', 'Go study with React'),
  bundledApp('goclj', 'study.wasm', 'go.css', 'miriclj-image.wasm.gz', 'Go study with React'),
  bundledApp('raftclj', 'raftclj.wasm', 'style.css', 'miriclj-image.wasm.gz', 'Raft simulation with PixiJS'),
];
const mcclimArtifacts = [
  {file: 'mcclim/', description: 'McCLIM — demonstrations page, scripts and reusable native Lisp image',
    kind: 'application', files: ['index.html', 'app.mjs', 'startup.lisp', 'miricl-loader.mjs', 'miricl-mcclim.wasm.gz']
      .map(file => `build/mcclim/site/${file}`)},
  {file: 'build/mcclim/site/miricl-mcclim.wasm.gz', description: 'McCLIM — native compiled library, demonstrations, resources and ready compiler (included in total above)', kind: 'wasm'},
];
const lemArtifacts = [
  {file: 'lem/', description: 'LEM — editor page, scripts and initialized guest-compiled Lisp image',
    kind: 'application', files: ['index.html', 'app.mjs', 'miricl-loader.mjs', 'miricl-lem.wasm.gz']
      .map(file => `build/lem/site/${file}`)},
  {file: 'build/lem/site/miricl-lem.wasm.gz', description: 'LEM — complete editor, Lisp services, sources, ASDF and ready compiler (included in total above)', kind: 'wasm'},
  {file: 'build/lem/site/app.mjs', description: 'LEM — application JavaScript (included in total above)', kind: 'javascript'},
  {file: 'build/lem/site/miricl-loader.mjs', description: 'LEM — JavaScript image loader (included in total above)', kind: 'javascript'},
];
const quilImage = {file: 'build/quil/site/quil.wasm.gz', kind: 'wasm',
  description: 'Quil — initialized QVM, quilc and miricl runtime (included in total above)'};
const quilSite = {file: 'quil/', kind: 'application',
  description: 'Quil — editor, worker, loader, notices and simulator image',
  files: ['index.html', 'style.css', 'ui.mjs', 'worker.mjs', 'miricl-loader.mjs', 'NOTICES.txt']
    .map(file => `build/quil/site/${file}`).concat(quilImage.file)};
const clysmArtifacts = [
  {file: 'clysm/', description: 'Clysm — minimal REPL, MIRICL bootstrap image and compressed Common Lisp sources',
    kind: 'application', files: ['index.html', 'filesystem.bin.gz'].map(file => `build/clysm/site/${file}`)},
  {file: 'build/clysm/site/filesystem.bin.gz', description: 'Clysm — compressed compiler and runtime sources (included in total above)', kind: 'data'},
];
const artifactDefinitions = [...runtime, ...clEditorLibraries, ...applications, ...acl2Preview, ...acl2Image, booksArtifact,
  ...coaltonArtifacts, ...coaltonImage, miricljImage, miricljWasi, mirielImage, mirielWasi, mirielLsp,
  ...cljEditorLibraries, ...bundledApps.flat(), mirimacsNode,
  ...mcclimArtifacts, ...lemArtifacts, quilSite, quilImage, ...clysmArtifacts];
const escape = value => String(value ?? '').replace(/[&<>"']/g,
  char => ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[char]));
const number = value => value.toLocaleString('en-US');
const kib = value => `${(value / 1024).toFixed(2)} KiB`;
const size = value => `<strong>${kib(value)}</strong><small>${number(value)} bytes</small>`;
const webURL = value => /^https?:\/\//.test(value ?? '');

// writeLauncher stores each asset as one gzip/base64 record. Count the
// actual download bytes, including names and newlines, once per launcher.
function embeddedMcpBytes(file) {
  const launcher = fs.readFileSync(file, 'latin1');
  let bytes = 0;
  for (const [record] of launcher.matchAll(/^#@mcp\w* [^\r\n]*(?:\r?\n|$)/gm)) bytes += record.length;
  return bytes;
}

export function collectImageSizes(directory, {commit = '', runURL = '', generatedAt = new Date().toISOString(), selection, publishedPayloads = false, measuredFiles,
  applicationDirectory = path.join(directory, 'game-of-life'),
  maximaDirectory = path.join(directory, 'build/maxima/site'),
  fricasDirectory = path.join(directory, 'build/fricas/site'),
  acl2Directory = path.join(directory, 'build/acl2/site'),
  coaltonDirectory = path.join(directory, 'build/coalton/site'),
  mcclimDirectory = path.join(directory, 'build/mcclim/site'),
  lemDirectory = path.join(directory, 'build/lem/site'),
  clysmDirectory = path.join(directory, 'build/clysm/site'),
  acl2BooksDirectory = path.join(directory, 'build/acl2/books')} = {}) {
  if (selection !== undefined && selection !== 'lem') throw new Error('Unknown size report selection.');
  const wasm = new Set(artifactDefinitions
    .filter(artifact => artifact.kind === 'wasm').map(artifact => artifact.file));
  const browserEditor = mirimacsBrowser(fs.existsSync(path.join(directory, 'build/mirimacs/site'))
    ? 'build/mirimacs/site/' : 'build/mirimacs/');
  wasm.add(browserEditor[1].file);
  const measurements = new Map();
  const measure = (name, kind) => {
    const file = name.startsWith('game-of-life/')
      ? path.join(applicationDirectory, name.slice('game-of-life/'.length))
      : name.startsWith('build/acl2/site/') ? path.join(acl2Directory, name.slice('build/acl2/site/'.length))
      : name.startsWith('build/acl2/books/') ? path.join(acl2BooksDirectory, name.slice('build/acl2/books/'.length))
      : name.startsWith('build/coalton/site/') ? path.join(coaltonDirectory, name.slice('build/coalton/site/'.length))
      : name.startsWith('build/clysm/site/') ? path.join(clysmDirectory, name.slice('build/clysm/site/'.length))
      : name.startsWith('build/lem/site/') ? path.join(lemDirectory, name.slice('build/lem/site/'.length))
      : name.startsWith('build/mcclim/site/') ? path.join(mcclimDirectory, name.slice('build/mcclim/site/'.length))
      : name.startsWith('build/fricas/site/') ? path.join(fricasDirectory, name.slice('build/fricas/site/'.length))
      : name.startsWith('build/maxima/site/') ? path.join(maximaDirectory, name.slice('build/maxima/site/'.length)) : path.join(directory, name);
    if (!measurements.has(name)) {
      const compression = publishedPayloads && name !== mirimacsNode.file && /\.(?:wasm|gz)$/.test(name)
        ? 'published' : undefined;
      measurements.set(name, (wasm.has(name) ? measureWasm : measureFile)(file, {compression}));
      measuredFiles?.set(name, file);
    }
    const {sections, ...sizes} = measurements.get(name);
    if (kind === 'launcher') sizes.mcpBytes = embeddedMcpBytes(file);
    if (name === mirimacsNode.file) {
      const packages = fs.globSync('build/npm/mirimacs-*.tgz', {cwd: directory});
      if (packages.length === 1) sizes.npmBytes = fs.statSync(path.join(directory, packages[0])).size;
      else if (publishedPayloads) throw Error('Expected one mirimacs npm package.');
    }
    return {...sizes, ...(kind === 'wasm' ? {sections} : {}), file: name};
  };
  let acl2Artifacts = [];
  const acl2Manifest = path.join(acl2Directory, 'build.json');
  if (selection !== 'lem' && fs.existsSync(acl2Manifest)) {
    acl2Artifacts = acl2Preview;
    if (fs.existsSync(path.join(acl2Directory, acl2ImageFile))) {
      const {imageBytes} = JSON.parse(fs.readFileSync(acl2Manifest, 'utf8'));
      if (!Number.isSafeInteger(imageBytes) || imageBytes < 1) throw new Error('Expected the uncompressed ACL2 image size.');
      const [application, archive] = acl2Image;
      acl2Artifacts = [application, {...archive, uncompressedBytes: imageBytes,
        description: `ACL2 — initialized world and runtime, ${number(imageBytes)} bytes before gzip (archive included in total above)`}];
    }
  }
  let selectedCoalton = [];
  const coaltonManifest = path.join(coaltonDirectory, 'build.json');
  if (selection !== 'lem' && fs.existsSync(coaltonManifest)) {
    selectedCoalton = coaltonArtifacts;
    if (fs.existsSync(path.join(coaltonDirectory, coaltonImageFile))) {
      const {snapshotBytes} = JSON.parse(fs.readFileSync(coaltonManifest, 'utf8'));
      if (!Number.isSafeInteger(snapshotBytes) || snapshotBytes < 1) throw new Error('Expected the uncompressed Coalton image size.');
      const [application, archive] = coaltonImage;
      selectedCoalton = [application, {...archive, uncompressedBytes: snapshotBytes}];
    }
  }
  // Local builds can produce these downloads independently.
  const includeDownload = ({file}) => publishedPayloads || fs.existsSync(path.join(directory, file));
  function worksheet(name, image, description, ...downloads) {
    const root = 'build/' + name + '/site/';
    const manifest = path.join(directory, root, 'build.json');
    if (selection === 'lem' || !fs.existsSync(manifest)) return [];
    const {assets} = JSON.parse(fs.readFileSync(manifest, 'utf8'));
    if (!Array.isArray(assets) || !assets.includes('index.html') || !assets.includes(path.basename(image.file)) ||
        [miricljWasi, mirielWasi, mirielLsp, ...cljEditorLibraries, ...clEditorLibraries].some(({file}) => assets.includes(path.basename(file))) ||
        !assets.every(name => typeof name === 'string' &&
          /^(?:[a-z0-9][a-z0-9._-]*|examples\/[a-z0-9][a-z0-9_-]*\.(?:clj|mjs))$/i.test(name)) ||
        new Set(assets).size !== assets.length || assets.includes('build.json'))
      throw new Error('Invalid ' + name + ' site asset list.');
    return [{file: name + '/', kind: 'application', description,
      files: [...assets, 'build.json'].map(asset => root + asset)}, image, ...downloads.filter(includeDownload)];
  }
  const miricljArtifacts = worksheet('miriclj', miricljImage,
    'miriclj — Clojure REPL, compiler, persistent collections, examples and debugger', miricljWasi);
  const mirielArtifacts = worksheet('miriel', mirielImage,
    'miriel — Emacs Lisp REPL, compiler, examples and debugger', mirielWasi, mirielLsp);
  const selected = selection === 'lem' ? [runtime.find(artifact => artifact.file === 'miricl.wasm'), ...lemArtifacts] : [
      ...runtime, ...launchers.filter(includeDownload), ...clEditorLibraries.filter(includeDownload), ...applications,
      ...bundledApps.filter(([, image]) => fs.existsSync(path.join(directory, image.file))).flat(),
      ...acl2Artifacts,
      ...(fs.existsSync(path.join(acl2BooksDirectory, 'manifest.json')) ? [booksArtifact] : []),
      ...selectedCoalton, ...miricljArtifacts, ...mirielArtifacts, ...cljEditorLibraries.filter(includeDownload),
      ...(includeDownload(browserEditor[1]) ? browserEditor : []),
      ...[mirimacsNode].filter(includeDownload),
      ...(includeDownload(quilImage) ? [quilSite, quilImage] : []),
      ...(fs.existsSync(path.join(clysmDirectory, 'index.html')) ? clysmArtifacts : []),
      ...(fs.existsSync(path.join(mcclimDirectory, 'miricl-mcclim.wasm.gz')) ? mcclimArtifacts : []),
      ...(fs.existsSync(path.join(lemDirectory, 'miricl-lem.wasm.gz')) ? lemArtifacts : [])];
  return {schemaVersion: 1, generatedAt, commit, runURL, ...(selection ? {selection} : {}),
    compression: {imageGzip: 'miricl', gzipLevel: 9, brotliQuality: 11, brotliMode: 'generic'},
    tools: {node: process.versions.node, zlib: process.versions.zlib, brotli: process.versions.brotli},
    artifacts: selected.map(({files: names, ...artifact}) => {
      if (!names) return {...measure(artifact.file, artifact.kind), ...artifact};
      const files = names.map(name => measure(name));
      const totals = Object.fromEntries(['rawBytes', 'gzipBytes', 'brotliBytes', 'downloadBytes'].map(key =>
        [key, files.reduce((sum, file) => sum + file[key], 0)]));
      return {...artifact, ...totals, files};
    })};
}

function imageDownloads(report, measuredFiles, outputDirectory, siteLayout, publishedPayloads) {
  const links = new Map();
  for (const {file, kind} of report.artifacts) {
    if (siteLayout && file === mirimacsNode.file) continue;
    const image = kind === 'wasm' || file.endsWith('.wasm.gz');
    if (!image && kind !== 'launcher' && !bundledApps.some(([, , offline]) => offline.file === file)) continue;
    const source = measuredFiles.get(file);
    const served = siteLayout
      ? path.join(outputDirectory, file.replace(/^build\/launchers\//, 'bin/')
        .replace(/^build\/([^/]+)\/index\.html$/, '$1/offline.html')
        .replace(/^game-of-life\/build\//, 'game-of-life/')
        .replace(/^build\/([^/]+)\/site\//, '$1/'))
      : source;
    const url = filename => {
      if (!fs.statSync(filename).isFile()) throw new Error(`Missing image download: ${filename}`);
      return './' + path.relative(outputDirectory, filename).split(path.sep).map(encodeURIComponent).join('/');
    };
    const entry = {file: url(served)};
    if (publishedPayloads && image) {
      const base = served.replace(/\.gz$/, '');
      entry.gzip = url(base + '.gz');
      entry.brotli = url(base + '.br');
    }
    links.set(file, entry);
  }
  return links;
}

export function renderImageSizes(report, {replPage = 'miricl.html', jsonPage = 'image-sizes.json', downloads = new Map()} = {}) {
  const required = report.selection === 'lem' ? [{file: 'miricl.wasm'}, ...lemArtifacts] : [...runtime, ...applications];
  if (report.schemaVersion !== 1 || !Array.isArray(report.artifacts)
    || (report.selection !== undefined && report.selection !== 'lem')
    || required.some(required => !report.artifacts.some(artifact => artifact.file === required.file)))
    throw new Error('Expected measurements for the required build artifacts.');
  for (const artifact of report.artifacts) {
    if (artifact.kind === 'launcher' && (!Number.isSafeInteger(artifact.mcpBytes) ||
        artifact.mcpBytes < 0 || artifact.mcpBytes > artifact.rawBytes))
      throw new Error('Invalid launcher MCP byte count.');
    for (const key of ['rawBytes', 'gzipBytes', 'brotliBytes',
      ...(artifact.downloadBytes === undefined ? [] : ['downloadBytes'])]) {
      if (!Number.isSafeInteger(artifact[key]) || artifact[key] < 0) throw new Error(`Invalid ${key}.`);
      if (artifact.kind === 'application' && (!Array.isArray(artifact.files)
        || artifact.files.some(file => !Number.isSafeInteger(file[key]) || file[key] < 0)
        || artifact.files.reduce((sum, file) => sum + file[key], 0) !== artifact[key]))
        throw new Error(`Application totals do not match ${artifact.file}.`);
    }
  }
  // Links are generated locally; reject executable or external URL schemes.
  if (![replPage, jsonPage].every(value => /^[\w.-]+$/.test(value)))
    throw new Error('Related pages must be local filenames.');
  const download = (href, content) => href ? `<a href="${escape(href)}" download>${content}</a>` : content;
  const row = artifact => {
    const links = downloads.get(artifact.file);
    const mcp = artifact.kind === 'launcher' && artifact.mcpBytes
      ? `<small>Includes ${number(artifact.mcpBytes)} bytes for MCP. Run <code>${escape(path.basename(artifact.file))} --mcp</code> to start it.</small>` : '';
    const npm = artifact.file === mirimacsNode.file && Number.isSafeInteger(artifact.npmBytes)
      ? `<small>The complete npm package with launcher and Lisp sources downloads as ${number(artifact.npmBytes)} bytes.</small>` : '';
    return `<tr data-artifact="${escape(artifact.file)}">
    <th scope="row">${download(links?.file, `<code>${escape(artifact.file)}</code>`)}<small>${escape(artifact.description)}</small>${mcp}${npm}</th>
    <td data-size="rawBytes">${size(artifact.rawBytes)}</td>
    <td data-size="downloadBytes">${size(artifact.downloadBytes ?? artifact.rawBytes)}</td>
    <td data-size="gzipBytes">${download(links?.gzip, size(artifact.gzipBytes))}</td>
    <td data-size="brotliBytes">${download(links?.brotli, size(artifact.brotliBytes))}</td>
  </tr>`;
  };
  const initializedAcl2 = report.artifacts.some(artifact => artifact.file.endsWith('/' + acl2ImageFile));
  const isMiriclj = ({file}) => file === 'miriclj/' || file.startsWith('build/miriclj/') ||
    cljEditorLibraries.some(library => file === library.file);
  const rows = [
    ['Runtime files', artifact => artifact.kind === 'launcher' ||
      (artifact.kind === 'wasm' && !artifact.file.includes('/') && !isMiriclj(artifact))],
    ['Standalone applications', artifact => artifact.kind === 'html' && !artifact.file.includes('/')],
    ['Game of Life', artifact => artifact.file.startsWith('game-of-life/')],
    ['Bundled applications', artifact => bundledApps.some(app => app.some(entry => entry.file === artifact.file))],
    ['FriCAS', artifact => artifact.file === 'fricas/' || artifact.file.startsWith('build/fricas/')],
    ['Maxima', artifact => artifact.file === 'maxima/' || artifact.file.startsWith('build/maxima/')],
    [initializedAcl2 ? 'ACL2' : 'ACL2 (development preview)', artifact => artifact.file === 'acl2/' || artifact.file.startsWith('build/acl2/')],
    ['Coalton', artifact => artifact.file === 'coalton/' || artifact.file.startsWith('build/coalton/')],
    ['miriclj', isMiriclj],
    ['miriel', artifact => artifact.file === 'miriel/' || artifact.file.startsWith('build/miriel/')],
    ['mirimacs', artifact => artifact.file === 'mirimacs/' || artifact.file.startsWith('build/mirimacs/')],
    ['Clysm', artifact => artifact.file === 'clysm/' || artifact.file.startsWith('build/clysm/')],
    ['LEM', artifact => artifact.file === 'lem/' || artifact.file.startsWith('build/lem/')],
    ['McCLIM', artifact => artifact.file === 'mcclim/' || artifact.file.startsWith('build/mcclim/')],
    ['Quil', artifact => artifact.file === 'quil/' || artifact.file.startsWith('build/quil/')],
  ].filter(([, matches]) => report.artifacts.some(matches)).map(([title, matches]) => `<tbody><tr class="group"><th colspan="5" scope="rowgroup">${title}</th></tr>\n` +
    report.artifacts.filter(matches).map(row).join('\n') + '</tbody>').join('\n');
  const sections = report.artifacts.filter(artifact => artifact.kind === 'wasm').map(artifact => {
    if (!Array.isArray(artifact.sections) || artifact.sections.some(section =>
      !Number.isSafeInteger(section.bytes) || section.bytes < 0)
      || artifact.sections.reduce((sum, section) => sum + section.bytes, 0) !== artifact.rawBytes)
      throw new Error(`Section sizes do not match ${artifact.file}.`);
    const sectionRows = [...artifact.sections].sort((a, b) => b.bytes - a.bytes).map(section => {
      const share = artifact.rawBytes ? 100 * section.bytes / artifact.rawBytes : 0;
      return `<tr><th scope="row">${escape(section.name)}${section.count > 1 ? `<small>${number(section.count)} sections combined</small>` : ''}</th><td>${number(section.bytes)}</td>
        <td class="share"><span class="bar" style="--share:${share.toFixed(3)}%" aria-hidden="true"></span><span>${share.toFixed(1)}%</span></td></tr>`;
    }).join('\n');
    return `<details class="sections"><summary>${escape(artifact.file)} — raw section sizes</summary>
      <div class="table-wrap"><table><thead><tr><th scope="col">Section</th><th scope="col">Bytes</th><th scope="col">Share of image</th></tr></thead>
      <tbody>${sectionRows}</tbody></table></div></details>`;
  }).join('\n');
  const commit = report.commit ? `<dt>Commit</dt><dd><code>${escape(report.commit)}</code></dd>` : '';
  const metadata = `<dl><dt>Measured at</dt><dd>${escape(report.generatedAt)} (UTC)</dd>${commit}
    <dt>Compression tools</dt><dd>Node ${escape(report.tools?.node)} · zlib ${escape(report.tools?.zlib)}</dd></dl>
    ${webURL(report.runURL) ? `<p><a href="${escape(report.runURL)}">Workflow run</a></p>` : ''}`;
  const replacements = {'@@ROWS@@': rows, '@@SECTIONS@@': sections, '@@METADATA@@': metadata,
    '@@ACL2@@': report.artifacts.some(artifact => artifact.file === 'acl2/')
      ? `<a href="acl2/">${initializedAcl2 ? 'ACL2' : 'ACL2 preview'}</a>` : '',
    '@@COALTON@@': report.artifacts.some(artifact => artifact.file === 'coalton/') ? '<a href="coalton/">Lisp + Coalton REPL</a>' : '',
    '@@MIRICLJ@@': report.artifacts.some(a => a.file === 'miriclj/') ? '<a href="miriclj/">miriclj Clojure REPL</a>' : '',
    '@@MIRIEL@@': report.artifacts.some(a => a.file === 'miriel/') ? '<a href="miriel/">miriel Emacs Lisp REPL</a>' : '',
    '@@MIRIMACS@@': report.artifacts.some(a => a.file === 'mirimacs/') ? '<a href="mirimacs/">mirimacs editor</a>' : '',
    '@@BUNDLES@@': bundledApps.map(([site]) => report.artifacts.some(a => a.file === site.file)
      ? `<a href="${site.file}">${site.file.slice(0, -1)}</a>` : '').join(''),
    '@@LEM@@': report.artifacts.some(artifact => artifact.file === 'lem/') ? '<a href="lem/">LEM Lisp editor</a>' : '',
    '@@MCCLIM@@': report.artifacts.some(artifact => artifact.file === 'mcclim/') ? '<a href="mcclim/">McCLIM</a>' : '',
    '@@QUIL@@': report.artifacts.some(artifact => artifact.file === 'quil/') ? '<a href="quil/">Quil</a>' : '',
    '@@REPL@@': escape(replPage), '@@JSON@@': escape(jsonPage)};
  const template = fs.readFileSync(new URL('./image-sizes.html', import.meta.url), 'utf8');
  return template.replace(/@@[A-Z0-9]+@@/g, marker => {
    if (!Object.hasOwn(replacements, marker)) throw new Error(`Unknown template marker: ${marker}`);
    return replacements[marker];
  });
}

if (process.argv[1] && import.meta.url === pathToFileURL(path.resolve(process.argv[1])).href) {
  const args = process.argv.slice(2), publishedPayloads = args[0] === '--published-payloads';
  if (publishedPayloads) args.shift();
  const siteLayout = args[0] === '--site-layout';
  if (siteLayout) args.shift();
  const lemOnly = args[0] === '--lem';
  if (lemOnly) args.shift();
  const directory = args[0] ?? '.';
  const output = args[1] ?? path.join(directory, 'image-sizes.html');
  if (!output.endsWith('.html')) throw new Error('Output filename must end in .html.');
  const json = output.slice(0, -5) + '.json';
  const runURL = process.env.GITHUB_RUN_ID && process.env.GITHUB_REPOSITORY
    ? `${process.env.GITHUB_SERVER_URL ?? 'https://github.com'}/${process.env.GITHUB_REPOSITORY}/actions/runs/${process.env.GITHUB_RUN_ID}` : '';
  const measuredFiles = new Map();
  const report = collectImageSizes(directory, {commit: process.env.GITHUB_SHA, runURL, publishedPayloads, measuredFiles,
    ...(lemOnly ? {selection: 'lem', ...(args[3] ? {lemDirectory: args[3]} : {})} : {
      ...(args[3] ? {applicationDirectory: args[3]} : {}),
      ...(args[4] ? {maximaDirectory: args[4]} : {}),
      ...(args[5] ? {fricasDirectory: args[5]} : {})})});
  const downloads = imageDownloads(report, measuredFiles, path.dirname(path.resolve(output)), siteLayout, publishedPayloads);
  const html = renderImageSizes(report, {replPage: args[2] ?? 'miricl.html', jsonPage: path.basename(json), downloads});
  fs.mkdirSync(path.dirname(path.resolve(output)), {recursive: true});
  fs.writeFileSync(json, JSON.stringify(report, null, 2) + '\n');
  fs.writeFileSync(output, html);
  console.log(`Wrote ${output} and ${json} (${report.artifacts.length} measured artifacts).`);
}
