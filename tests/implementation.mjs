// MIRICL host and runtime contracts beyond ANSI Common Lisp.
// node tests/implementation.mjs [miricl.wasm] [miricl-repl.wasm]
// The matching miricl-interpreter.wasm must be beside the selected image.
// The optional second image also exercises Wasmtime's stack-switching adapter.
// Hostless source evaluation uses miricl-interpreter.wasm beside IMAGE.wasm.
const [image = 'miricl.wasm', wasi, ...extra] = process.argv.slice(2);
if (extra.length) throw new Error('Expected [IMAGE.wasm] [WASI-REPL.wasm]');
for (const name of ['transport', 'filesystem-archive', 'mounted-filesystem', 'dev-filesystem',
                    'hir-debugger', 'diagnostics', 'diagnostic-view', 'source-locations', 'definition-metadata',
                    'argument-diagnostics', 'threads', 'continuations',
                    'package-locks', 'package-local-nicknames', 'hash-placement', 'hash-custom', 'hash-growth',
                    'adapter-source', 'image-loader', 'js-modules', 'js-bindings', 'js-interop']) {
  const usesWasi = ['threads', 'hash-custom', 'js-modules', 'js-interop'].includes(name) && wasi;
  console.log(`Implementation: ${name} (${image}${usesWasi ? `; ${wasi}` : ''})`);
  await import(`./implementation/${name}.mjs`);
}
console.log('Implementation checks passed.');
