export function renderImageSizesPage({rows, sections, metadata, replPage, jsonPage,
  bundles, acl2, coalton, miriclj, miriel, mirimacs, mcclim, lem, quil}) {
  return `<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <meta name="description" content="Build measurements for miricl's Wasm interpreter and complete browser pages, including gzip and Brotli sizes.">
  <link rel="icon" href="data:,">
  <title>miricl — Image sizes</title>
  <style>
    :root { color-scheme: light; --paper: #ffffea; --tag: #eaffff; --select: #eeee9e;
      --border: #8888cc; --ink: #000; --muted: #454557; }
    * { box-sizing: border-box; }
    body { margin: 0; padding: 20px; background: var(--border); color: var(--ink);
      font: 14px/1.55 "Lucida Console", "DejaVu Sans Mono", monospace; }
    ::selection { background: var(--select); color: var(--ink); }
    main { max-width: 1100px; margin: auto; border: 1px solid black; background: var(--paper);
      min-height: calc(100dvh - 40px); display: flex; flex-direction: column; }
    header, footer, summary, thead { background: var(--tag); }
    header { padding: 10px 16px; border-bottom: 1px solid black; display: flex;
      flex-wrap: wrap; gap: 8px 24px; align-items: baseline; }
    header strong { margin-right: auto; }
    nav { display: flex; flex-wrap: wrap; gap: 8px 18px; }
    a { color: #000099; }
    :focus-visible { outline: 2px solid #000099; outline-offset: 2px; }
    .workspace { padding: 24px; flex: 1; min-width: 0; }
    h1 { font-size: 28px; font-weight: normal; margin: 0 0 8px; }
    h2 { font: inherit; font-weight: bold; margin: 28px 0 10px; }
    p { margin: 8px 0 18px; }
    .table-wrap { overflow-x: auto; border: 1px solid var(--border); }
    table { width: 100%; border-collapse: collapse; font-variant-numeric: tabular-nums; }
    th, td { padding: 12px; text-align: right; vertical-align: top; }
    th:first-child { text-align: left; }
    tbody tr + tr { border-top: 1px solid var(--border); }
    tbody th { font-weight: normal; }
    .group th { text-align: left; background: var(--tag); font-weight: bold; padding: 6px 12px; }
    td strong { font-weight: normal; white-space: nowrap; }
    code { font: inherit; overflow-wrap: anywhere; }
    small { display: block; font-size: 12px; color: var(--muted); }
    td small { white-space: nowrap; }
    .note { color: var(--muted); margin-top: 14px; }
    details { border: 1px solid var(--border); margin-top: 12px; }
    summary { cursor: pointer; padding: 8px 12px; overflow-wrap: anywhere; }
    summary:hover { background: var(--select); }
    details .table-wrap { border: 0; border-top: 1px solid var(--border); }
    .sections th, .sections td { padding: 6px 12px; }
    .share { position: relative; width: 45%; }
    .share span:last-child { position: relative; }
    .bar { position: absolute; inset: 4px auto 4px 0; width: var(--share); background: var(--select); }
    dl { display: grid; grid-template-columns: max-content minmax(0, 1fr); gap: 6px 24px; }
    dd { margin: 0; overflow-wrap: anywhere; }
    footer { border-top: 1px solid black; padding: 8px 16px; color: var(--muted); font-size: 12px; }
    @media (max-width: 640px) {
      body { padding: 6px; font-size: 13px; }
      main { min-height: calc(100dvh - 12px); }
      .workspace { padding: 18px 12px; }
      th, td { padding: 10px 7px; }
      #artifact-sizes { min-width: 600px; }
      dl { grid-template-columns: 1fr; gap: 2px; }
      dd { margin-bottom: 8px; }
    }
  </style>
</head>
<body>
<main>
  <header><strong>miricl / Image sizes</strong><nav aria-label="Related pages">
    <a href="${replPage}">REPL</a><a href="todo.html">TODO</a><a href="game-of-life/">Game of Life</a>${bundles}<a href="maxima/">Maxima</a><a href="fricas/">FriCAS</a>${acl2}${coalton}${miriclj}${miriel}${mirimacs}${mcclim} ${lem} ${quil}<a href="ansi-results.html">ANSI results</a><a href="https://github.com/ak-coram/miricl">miricl GitHub</a>
  </nav></header>
  <div class="workspace">
    <h1>Image sizes</h1>
    <p>Select an image filename to download it. Linked gzip and Brotli sizes download the corresponding compressed files.</p>
    <div class="table-wrap" role="region" aria-label="Artifact sizes" tabindex="0">
      <table id="artifact-sizes"><caption hidden>Raw, gzip and Brotli sizes of generated artifacts</caption>
        <thead><tr><th scope="col">Artifact</th><th scope="col">Raw</th><th scope="col">Download</th><th scope="col">Gzip</th><th scope="col">Brotli</th></tr></thead>
        ${rows}
      </table>
    </div>
    <p class="note">The REPL and TODO HTML pages are standalone files, including their interpreter and adapter.
      Game of Life serves separate HTML, small JavaScript loader, runtime image with its adapter, and application FASL files.
      Its total sums those files, compressing each separately. The Lisp payload row is already included in that total.
      Maxima's total includes its startup assets and optimized Lisp core.
      FriCAS's total includes the complete on-demand algebra library and command help.
      Maxima documentation and test suites are excluded from its distribution.
      On GitHub Pages, the REPL is named <code>index.html</code>.</p>
    <p class="note"><code>miricl-cold.wasm</code> contains the interpreter and compiler source, compiled on first use.
      <code>miricl.wasm</code> includes the size-optimized native compiler and defaults to compiled evaluation in browsers and Node.
      <code>miricl-repl.wasm</code> includes the precompiled compiler and development relay for Node and WASI.
      <code>miricl-asdf.wasm</code> is the optional ASDF and UIOP library, with its complete interface retained.
      Game of Life currently retains all definitions because dynamic function lookup triggers
      conservative retention. Its size reduction comes from compaction and sharing.</p>
    <p class="note">Maxima retains its complete dynamic environment for arbitrary REPL expressions and package loading.
      The optimizer compacts constants and code and removes compiler indexes; it does not restrict the available mathematics.</p>
    <p class="note">When an ACL2 build is present, its total includes the native compiled core, runtime and compressed system sources.
      The native core does not yet contain an initialized logical world; prover bootstrap remains unverified.
      Selected math book sources and their dependencies are a separate download, fetched on first access and compiled by the user on demand.
      Each included source file is at most 2,000,000 bytes. Already compressed archives are measured as served files.</p>
    <h2>How these sizes are measured</h2>
    <p>Raw sizes are uncompressed lengths. Download sizes are the shipped files without additional HTTP compression.
      Images use the miricl gzip encoder. Other files use gzip level 9. Brotli uses quality 11. Gzipped assets are measured before and after decompression, without compressing them twice.
      The web server chooses which compression to serve. 1 KiB = 1,024 bytes.</p>
    <h2>Inside the Wasm images</h2>
    <p>Section sizes include their binary headers. Repeated section names are combined;
      each byte is counted once. The file header is listed separately.</p>
    ${sections}
    <h2>Build</h2>
    ${metadata}
    <p><a href="${jsonPage}" download>Download measurements as JSON</a></p>
    <p>Build this report locally with <code>just build-sizes</code>.</p>
  </div>
  <footer>Measured from build artifacts. This page works offline and needs no JavaScript.</footer>
</main>
</body>
</html>
`;
}
