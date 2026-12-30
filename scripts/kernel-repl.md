Start each host REPL once, then submit ordinary Lisp files to it. Definitions,
compiler caches and fixtures remain live. The workspace queue also works when
the host REPL and its clients have separate sandbox `/tmp` directories.

```sh
node scripts/kernel-repl.mjs start runtime-host host
node scripts/kernel-repl.mjs start runtime-source wasm miricl-cold.wasm
node scripts/kernel-repl.mjs start compiler-measurement native miricl.wasm
node scripts/kernel-repl.mjs submit runtime-host build/kernel-migration/experiment.lisp
node scripts/kernel-repl.mjs result runtime-host REQUEST-ID
```

`start` stays running. Run `submit` and `result` as separate commands; no
interactive tool input is needed. A project host uses LOAD with printing
enabled and catches errors at the request boundary. Plain `sbcl`, `ecl`,
`ccl` and `miser` sessions retain package and REPL history. The
[miricl-mcp server](../mcp/README.org) uses this queue and can also start
miriclj or miriel sessions, inspect live native functions and page through output.
Results and logs live in `build/kernel-repl/NAME/INSTANCE`. Keep the full
request ID printed by `submit` for retries. Each boot gets a fresh inbox.
Use a unique session name. SBCL loads MIRICL through ASDF once; `SBCL` and
`QUICKLISP_SETUP` override its executable/setup path. Its compilation cache
needs the same filesystem access as an ordinary project build.

For an integration snapshot, set `MIRICL_PROJECT_DIRECTORY` to its source
directory when starting the host session. This registers that directory before
loading ASDF, so source lookups and kernel emission use the frozen files while
other sessions continue editing the workspace. Requests still run from the
workspace and can write the usual build artifacts.
For a Wasm session, the same variable selects the source compiler files loaded
at startup; the mounted working directory remains the workspace.

The Wasm session disables automatic compilation and selects the interpreted
source compiler. With an interpreter-only image it loads the eight missing
compiler source files once; with a cold image it reloads `wasm-compiler.lisp`.
Neither path bootstraps the native compiler. It evaluates
request text directly, so compiler-source changes can be reloaded by submitting
the source file itself. Reload other affected compiler files explicitly; use a
matching fresh image after native runtime/import/representation changes.
Explicit COMPILE-NATIVE still emits real Wasm. Host requests can call
MIRICL-CROSS:COMPILE-LAMBDA, COMPILE-MODULE or RUNTIME-KERNEL-WAT directly and
reload edited backend definitions without bootstrapping the guest compiler.

The `native` session loads an existing precompiled compiler image with its embedded
adapter and preserves its installed compiler and evaluation policy. It rejects
an image whose compiler is not ready, and does not load source compiler overrides
or bootstrap another generation. Use it for compiler throughput measurements and
matching precompiled-image validation.
