# Recipes use Bash quoting and argument forwarding, including on Windows.
# Git for Windows provides Bash; run just from Git Bash or put it on PATH.
set shell := ['bash', '-euo', 'pipefail', '-c']

# Override these with environment variables or `just name=value <recipe>`.
sbcl := env('SBCL', 'sbcl')
host_sbcl := quote(sbcl) + ' --dynamic-space-size ' + quote(env('MIRICL_SBCL_DYNAMIC_SPACE_SIZE', '8192'))
node := env('NODE', 'node')
wasmtime := env('WASMTIME', 'wasmtime')
quicklisp := env('QUICKLISP_SETUP', home_directory() / 'quicklisp/setup.lisp')
build_dir := env('MIRICL_BUILD_DIR', '.')
interpreter := build_dir / 'miricl.wasm'
cold := build_dir / 'miricl-cold.wasm'
wasi_repl := build_dir / 'miricl-repl.wasm'
precompiled := build_dir / 'miricl.wasm'
interpreter_only := build_dir / 'miricl-interpreter.wasm'
asdf_image := build_dir / 'miricl-asdf.wasm'
clojure_dir := 'build/miriclj'
elisp_site := 'build/miriel/site'
mirimacs_site := 'build/mirimacs'
nrepl := build_dir / 'miriclj-nrepl.wasm'
lspdev_binary := if os() == 'windows' { 'build/lspdev.exe' } else { 'build/lspdev' }
lspdev := env('LSPDEV', lspdev_binary)
lsp_check := 'NODE=' + quote(node) + ' ' + quote(lspdev) + ' check --spec 3.18 --client all --timeout 5m'
lsp_launcher := if os() == 'windows' { 'sh ./build/launchers/' } else { './build/launchers/' }
editor_node := 'MIRICL_TEST_LAUNCHER=' + quote(build_dir / 'miricl.js') + ' ' + quote(node)

# List available commands.
default:
    @just --list

# Build the editors and the Node launcher's on-demand language runtimes.
build-mirimacs: _js-tools _mirimacs-miriclj build-editors split-editors build-miriel-image && _package-mirimacs-runtimes
    {{ quote(node) }} scripts/build-mirimacs.mjs {{ quote(precompiled) }} {{ quote(mirimacs_site) }}

# Build the portable Clojure image against the same runtime and ASDF as the editor.
_mirimacs-miriclj: _link-miriclj
    {{ quote(node) }} scripts/build-miriclj.mjs

_package-mirimacs-runtimes:
    {{ quote(node) }} scripts/build-mirimacs-runtimes.mjs {{ quote(build_dir) }} {{ quote(mirimacs_site) }} {{ quote(clojure_dir / 'site') }} {{ quote(elisp_site) }}

[positional-arguments]
mirimacs *args:
    {{ quote(node) }} {{ quote(mirimacs_site / 'node.mjs') }} "$@"

serve-mirimacs:
    {{ quote(node) }} mirimacs/serve.mjs {{ quote(mirimacs_site) }}

# CI and the separate GNU ERT workflow share the same mirimacs build.
test-mirimacs: _test-mirimacs-editor _test-mirimacs-ert _test-mirimacs-adapters _test-mirimacs-browser (_test-mirimacs-applications "node") (_test-mirimacs-applications "browser")
    {{ quote(node) }} mirimacs/tests/ert-suite.mjs {{ quote(mirimacs_site) }}

_test-mirimacs-editor:
    {{ quote(node) }} mirimacs/tests/launcher.mjs {{ quote(mirimacs_site / 'node.mjs') }}
    {{ quote(node) }} mirimacs/tests/servers.mjs {{ quote(mirimacs_site) }}
    {{ quote(node) }} mirimacs/tests/run.mjs {{ quote(mirimacs_site) }}
    {{ quote(node) }} mirimacs/tests/files.mjs {{ quote(mirimacs_site) }}

_test-mirimacs-ert:
    {{ quote(node) }} mirimacs/tests/ert.mjs {{ quote(mirimacs_site / 'mirimacs-node.wasm') }}

_test-mirimacs-adapters:
    {{ quote(node) }} mirimacs/tests/desktop-launch.mjs
    {{ quote(node) }} mirimacs/tests/desktop.mjs {{ quote(mirimacs_site) }}
    {{ quote(node) }} mirimacs/tests/web-reader.mjs
    {{ quote(node) }} mirimacs/tests/web-input.mjs
    {{ quote(node) }} mirimacs/tests/display.mjs {{ quote(mirimacs_site) }}
    {{ quote(node) }} mirimacs/tests/canvas.mjs
    {{ quote(node) }} mirimacs/tests/process.mjs {{ quote(mirimacs_site) }}

_test-mirimacs-browser:
    {{ quote(node) }} mirimacs/tests/sources.mjs {{ quote(mirimacs_site) }}
    {{ quote(node) }} mirimacs/tests/browser.mjs {{ quote(mirimacs_site) }}

_test-mirimacs-applications target:
    {{ quote(node) }} mirimacs/tests/applications.mjs {{ quote(mirimacs_site) }} {{ quote(target) }}

# Use matching miricl images and ASDF, plus the miriel/upstream gitlink.
# The offline worksheet is built by the public Common Lisp launcher.
build-miriel: build-miriel-js build-miriel-wasi

build-miriel-js: _build-miriel-tools build-miriel-html

_build-miriel-tools: build-miriel-image build-miriel-lsp build-miriel-launcher

build-miriel-wasi: _js-tools
    {{ quote(node) }} scripts/build-miriel.mjs {{ quote(precompiled) }} {{ quote(elisp_site) }} --wasi
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script miriel/build-wasi.lisp {{ quote(wasi_repl) }}

build-miriel-image: _js-tools
    {{ quote(node) }} scripts/build-miriel.mjs {{ quote(precompiled) }} {{ quote(elisp_site) }}

build-miriel-lsp:
    {{ quote(node) }} scripts/build-miriel-editor.mjs lsp {{ quote(elisp_site / 'miriel.wasm') }} {{ quote(elisp_site / 'miriel-lsp.wasm') }} {{ quote(asdf_image) }}

build-miriel-launcher: _js-tools
    {{ quote(node) }} scripts/build-miriel-launcher.mjs {{ quote(build_dir) }} {{ quote(elisp_site) }}

build-miriel-html:
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(elisp_site) }}/{miriel,miriel-lsp}.wasm
    cp {{ quote(elisp_site) }}/{miricl-loader.mjs,miriel.wasm.gz,miriel-lsp.wasm.gz} repl/
    cp {{ quote(elisp_site) }}/DEPENDENCY-LICENSES.txt repl/miriel-DEPENDENCY-LICENSES.txt
    {{quote(just_executable())}} _worksheet miriel-repl
    cp repl/build/miriel/{index.html,build.json} {{ quote(elisp_site) }}/

test-miriel: _test-miriel-tools _test-miriel-html

_test-miriel-tools:
    {{ quote(node) }} miriel/tests/run.mjs
    {{ quote(node) }} miriel/tests/process.mjs
    {{ quote(node) }} miriel/tests/wasi.mjs
    {{ quote(node) }} miriel/tests/ert.mjs
    {{ quote(node) }} miriel/benchmarks/run.mjs --check
    {{ quote(node) }} tests/lsp-elisp.mjs
    {{ quote(node) }} miriel/tests/launcher.mjs
    MIRICL_BUILD_DIR={{ quote(build_dir) }} {{ quote(node) }} tests/mcp.mjs miriel miriel-hir
    {{ quote(node) }} tests/mcp-launcher.mjs --language miriel

_test-miriel-html:
    {{ quote(node) }} tests/browser-miriel.mjs

[positional-arguments]
bench-miriel *options:
    {{ quote(node) }} miriel/benchmarks/run.mjs "$@"

# Build the Clojure images before packaging the standalone worksheet.
[positional-arguments]
build-miriclj *options: setup-miriclj && build-miriclj-wasi build-miriclj-lsp build-miriclj-html
    {{ quote(node) }} scripts/build-miriclj.mjs "$@"

[positional-arguments]
build-miriclj-image *options: setup-miriclj && build-miriclj-wasi
    {{ quote(node) }} scripts/build-miriclj.mjs "$@"

setup-miriclj: build asdf-init build-asdf _link-miriclj

_link-miriclj:
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script scripts/setup-application.lisp {{ quote(absolute_path("miriclj")) }} miriclj {{ quote(absolute_path(build_dir)) }} {{ quote(node) }}

build-miriclj-wasi:
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script miriclj/build-wasi.lisp {{ quote(wasi_repl) }}

miriclj-wasi:
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y build/miriclj/miriclj-repl.wasm

# Serve the worksheet and relay Clojure terminal and TCP input to its browser VM.
miriclj-dev:
    @echo 'Open http://127.0.0.1:8000/index.html?dev to connect the Clojure worksheet.'
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y -S inherit-network=y --dir build/miriclj/site::. build/miriclj/miriclj-repl.wasm --dev-server --repl-bridge

test-miriclj-runtime:
    {{ quote(node) }} miriclj/tests/run.mjs
    {{ quote(node) }} miriclj/tests/required-library.mjs
    {{ quote(node) }} miriclj/tests/library.mjs
    {{ quote(node) }} miriclj/tests/snapshot.mjs
    {{ quote(node) }} miriclj/tests/wasi.mjs

test-miriclj: test-miriclj-runtime
    {{ quote(node) }} miriclj/browser-test.mjs

# Initialize every submodule recursively at the revisions pinned by this repository.
init-submodules:
    git submodule update --init --recursive

# Fetch and check out the latest upstream revision of every submodule, recursively.
update-submodules:
    git submodule update --init --recursive --remote

# Build the runtime, compiler-free interpreter, precompiled compiler and WASI REPL.
build: _js-tools
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script scripts/build-wasm.lisp {{ quote(build_dir) }}

# Build tooling is local to this checkout. Applications install their own copies.
_js-tools:
    @if [[ ! -f node_modules/rolldown/package.json || ! -f node_modules/@npmcli/arborist/package.json ]]; then npm ci --ignore-scripts; fi

# Report the base images and any optional libraries present in the same directory.
size: build image-sizes

image-sizes:
    files=({{ quote(cold) }} {{ quote(interpreter_only) }} {{ quote(precompiled) }} {{ quote(wasi_repl) }}); \
    for file in {{ quote(build_dir) }}/{miricl-asdf,miricl-swank,miricl-slynk,miricl-lsp,miriclj-nrepl,miriclj-lsp}.wasm \
                {{ quote(build_dir) }}/editor-images/{miricl,miriclj}/*.wasm; do \
      if [[ -f "$file" ]]; then files+=("$file"); fi; \
    done; \
    {{ quote(node) }} scripts/wasm-size.mjs "${files[@]}"

# Build each optional library against existing matching runtime and ASDF images.
build-swank:
    {{ quote(node) }} scripts/build-editor.mjs swank {{ quote(precompiled) }} {{ quote(build_dir / 'miricl-swank.wasm') }} {{ quote(asdf_image) }}

build-slynk:
    {{ quote(node) }} scripts/build-editor.mjs slynk {{ quote(precompiled) }} {{ quote(build_dir / 'miricl-slynk.wasm') }} {{ quote(asdf_image) }}

build-lsp:
    {{ quote(node) }} scripts/build-editor.mjs lsp {{ quote(precompiled) }} {{ quote(build_dir / 'miricl-lsp.wasm') }} {{ quote(asdf_image) }}

build-nrepl:
    {{ quote(node) }} scripts/build-miriclj-editor.mjs nrepl {{ quote(clojure_dir / 'site/miriclj-image.wasm.gz') }} {{ quote(nrepl) }} {{ quote(asdf_image) }}

build-miriclj-lsp:
    {{ quote(node) }} scripts/build-miriclj-editor.mjs lsp {{ quote(clojure_dir / 'site/miriclj-image.wasm.gz') }} {{ quote(build_dir / 'miriclj-lsp.wasm') }} {{ quote(asdf_image) }}

build-editors: build-swank build-slynk build-lsp build-nrepl build-miriclj-lsp

# Split the existing libraries into replaceable images for packaging.
split-editors: split-miricl-editors split-miriclj-editors

split-miricl-editors:
    {{ quote(node) }} scripts/editor-images.mjs miricl {{ quote(build_dir) }}

split-miriclj-editors:
    {{ quote(node) }} scripts/build-miriclj-editor.mjs split {{ quote(build_dir) }}

# Package single-file Node commands from existing matching runtime and editor images.
build-launcher: _js-tools
    {{ quote(node) }} scripts/build-launcher.mjs {{ quote(build_dir) }}

build-miriclj-launcher: _js-tools
    {{ quote(node) }} scripts/build-miriclj-launcher.mjs {{ quote(build_dir) }} {{ quote(clojure_dir / 'site') }}

# Build installable npm tarballs from the launchers and Node editor.
pack-npm version launchers='build/launchers':
    {{ quote(node) }} scripts/build-npm.mjs {{ quote(version) }} {{ quote(launchers) }} {{ quote(mirimacs_site) }}
    npm pack --offline --ignore-scripts --pack-destination build/npm ./build/npm/miricl ./build/npm/miriclj ./build/npm/miriel ./build/npm/mirimacs

test-launcher shell='sh':
    {{ quote(node) }} tests/launcher.mjs build/launchers {{ quote(shell) }}
    {{ quote(node) }} tests/build-target-cache.mjs build/launchers {{ quote(shell) }}

test-miriclj-launcher shell='sh':
    {{ quote(node) }} miriclj/tests/launcher.mjs build/launchers {{ quote(shell) }}

# Check named MCP sessions without rebuilding their images.
[positional-arguments]
test-mcp *kinds:
    {{ quote(node) }} tests/mcp.mjs "$@"

test-mcp-launchers directory='build/launchers' mode='sh':
    {{ quote(node) }} tests/mcp-launcher.mjs {{ quote(directory) }} {{ quote(mode) }}

# Use the existing development apps with a local Chromium.
[positional-arguments]
test-mcp-browser *apps:
    {{ quote(node) }} tests/mcp-control.mjs
    {{ quote(node) }} tests/mcp-browser.mjs "$@"

# Build the pinned upstream checker once, or select a binary with LSPDEV.
_lspdev:
    @if [[ {{ quote(lspdev) }} == {{ quote(lspdev_binary) }} ]]; then \
      go -C tests/lspdev build -mod=readonly -o ../../{{ quote(lspdev_binary) }} ./cmd/lspdev; \
    fi

# Probe the packaged servers with the same Go study in each language.
test-lsp: test-miricl-lsp test-miriclj-lsp

test-miricl-lsp: _lspdev
    {{ lsp_check }} --workspace gocl --include '*.lisp' -- {{ lsp_launcher }}miricl --lsp

test-miricl-lints:
    {{ quote(node) }} tests/lsp-common-lisp.mjs {{ quote(build_dir) }}
    {{ quote(node) }} tests/lsp-cl-ranges.mjs {{ quote(build_dir / 'miricl.wasm') }} {{ quote(build_dir / 'miricl-lsp.wasm') }}
    {{ quote(node) }} tests/lsp-project.mjs miricl {{ quote(build_dir / 'miricl.wasm') }} {{ quote(build_dir / 'miricl-lsp.wasm') }}
    {{ quote(node) }} tests/lsp-javascript.mjs miricl {{ quote(build_dir / 'miricl.wasm') }} {{ quote(build_dir / 'miricl-lsp.wasm') }}

test-miriclj-lsp: _lspdev
    {{ lsp_check }} --workspace goclj --include 'src/goclj/*.clj' -- {{ lsp_launcher }}miriclj --directory goclj --lsp

# Run the pinned clj-kondo subset and exercise the built LSP in Node.
test-miriclj-kondo:
    {{ quote(node) }} miriclj/tests/kondo/upstream.mjs {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} miriclj/tests/kondo/lsp.mjs node {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} tests/lsp-clj-ranges.mjs build/miriclj/site/miriclj-image.wasm.gz {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} miriclj/tests/lsp-indent.mjs build/miriclj/site/miriclj-image.wasm.gz {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} tests/lsp-project.mjs miriclj build/miriclj/site/miriclj-image.wasm.gz {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} tests/lsp-javascript.mjs miriclj build/miriclj/site/miriclj-image.wasm.gz {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    {{ quote(node) }} miriclj/tests/lsp-deps.mjs build/miriclj/site/miriclj-image.wasm.gz {{ quote(build_dir / 'miriclj-lsp.wasm') }}

test-miriclj-kondo-browser:
    {{ quote(node) }} miriclj/tests/kondo/lsp.mjs browser {{ quote(build_dir / 'miriclj-lsp.wasm') }}

# Test actual distribution commands. The browser cases require Chromium.
test-editor-transport runtime='node':
    {{ editor_node }} tests/dev-status.mjs {{ quote(precompiled) }} {{ quote(wasi_repl) }} {{ quote(runtime) }}
    for mode in local browser; do {{ editor_node }} tests/editor-loopback.mjs {{ quote(precompiled) }} {{ quote(wasi_repl) }} {{ quote(runtime) }} "$mode"; done

test-editor-libraries:
    {{ quote(node) }} tests/editor-metaspec.mjs
    {{ quote(node) }} tests/editor-libraries.mjs {{ quote(build_dir) }}
    {{ quote(node) }} tests/editor-help.mjs {{ quote(build_dir) }}
    {{ quote(node) }} tests/editor-compilation.mjs {{ quote(build_dir) }}
    {{ quote(node) }} tests/editor-save.mjs {{ quote(build_dir) }}

test-editor-rpc runtime='node' mode='local':
    {{ editor_node }} tests/editor-rpc.mjs {{ quote(build_dir) }} {{ quote(build_dir) }} {{ quote(runtime) }} {{ quote(mode) }}
    if [[ {{ quote(mode) }} == browser ]]; then {{ editor_node }} tests/editor-reload.mjs {{ quote(build_dir) }} {{ quote(build_dir) }} {{ quote(runtime) }} browser; fi
    if [[ {{ quote(mode) }} == browser ]]; then \
      {{ quote(node) }} scripts/compress-images.mjs {{ quote(build_dir) }}/{miricl,miricl-asdf,miricl-swank,miricl-slynk}.wasm; \
      {{ editor_node }} tests/editor-examples.mjs miricl {{ quote(build_dir) }} {{ quote(runtime) }}; \
    fi

# Run the pinned clients in clean Emacs sessions.
test-editor-clients runtime='node' mode='local' servers='both':
    {{ editor_node }} tests/editor-clients.mjs {{ quote(build_dir) }} {{ quote(build_dir) }} {{ quote(runtime) }} {{ quote(mode) }} {{ quote(servers) }}

test-editor-reconnect runtime='node' servers='both':
    {{ editor_node }} tests/editor-reconnect.mjs {{ quote(build_dir) }} {{ quote(build_dir) }} {{ quote(runtime) }} browser {{ quote(servers) }}

test-nrepl:
    {{ quote(node) }} miriclj/tests/js-modules.mjs {{ quote(clojure_dir / 'site/miriclj-image.wasm.gz') }} {{ quote(nrepl) }}
    {{ quote(node) }} miriclj/tests/nrepl/library.mjs {{ quote(clojure_dir / 'site/miriclj-image.wasm.gz') }} {{ quote(nrepl) }} {{ quote(asdf_image) }}
    {{ editor_node }} miriclj/tests/nrepl/application.mjs {{ quote(clojure_dir / 'site/miriclj-repl.wasm') }} {{ quote(nrepl) }}
    {{ editor_node }} miriclj/browser-test.mjs {{ quote(clojure_dir / 'site') }} {{ quote(nrepl) }}
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(nrepl) }}
    for runtime in node wasmtime; do {{ editor_node }} tests/editor-examples.mjs miriclj {{ quote(build_dir) }} "$runtime" {{ quote(clojure_dir / 'site') }}; done

# Inventory migrated CL kernels and remaining runtime WAT source definitions.
runtime-rewrite-progress output='build/runtime-rewrite-progress.json':
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script scripts/runtime-rewrite-progress.lisp {{ quote(output) }}

# The checkout stages distribution files. The app builds with a public launcher.
_worksheet system:
    cd repl && export PATH="$PWD/../build/launchers:$PATH" NODE={{ quote(node) }} && miricl --prepare-deps {{system}} && miricl --script build.lisp {{system}}

# Build the CodeMirror editor for Maxima, FriCAS, ACL2 and Coalton.
build-worksheet-input: (_worksheet 'worksheet')

# Use existing, matching runtime and LSP images for both worksheets.
build-html:
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(build_dir) }}/{miricl,miricl-lsp}.wasm
    cp {{ quote(build_dir) }}/{miricl-loader.mjs,miricl.wasm.gz,miricl-lsp.wasm.gz} repl/
    cp editor/NOTICE repl/editor-NOTICE.txt
    {{quote(just_executable())}} _worksheet miricl-repl
    cp repl/build/miricl.html {{ quote(build_dir) }}/miricl.html

build-miriclj-html:
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(build_dir / 'miriclj-lsp.wasm') }}
    cp {{ quote(build_dir) }}/miriclj-lsp.wasm.gz {{ quote(clojure_dir) }}/site/{miricl-loader.mjs,miriclj-image.wasm.gz,DEPENDENCY-LICENSES.txt} repl/
    cp editor/lsp/kondo/NOTICE repl/editor-NOTICE.txt
    {{quote(just_executable())}} _worksheet miriclj-repl
    cp repl/build/miriclj/{index.html,build.json} {{ quote(clojure_dir) }}/site/

# Build the standalone CLOS TODO application (todo.html).
build-todo:
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(interpreter_only) }}
    cp {{ quote(interpreter_only + '.gz') }} {{ quote(build_dir / 'miricl-loader.mjs') }} todo/
    cd todo && PATH="$PWD/../build/launchers:$PATH" NODE={{ quote(node) }} miricl --script build.lisp
    cp todo/build/todo.html {{ quote(build_dir / 'todo.html') }}

# Package Clysm sources; opening the standalone page bootstraps its REPL in MIRICL.
build-clysm:
    {{ quote(node) }} scripts/build-clysm.mjs {{ quote(precompiled) }} build/clysm/site

# Compile Ironclad and package its browser benchmark app with the matching runtime.
build-ironclad:
    SBCL={{ quote(sbcl) }} {{ quote(node) }} scripts/build-ironclad.mjs {{ quote(precompiled) }} build/ironclad/site

# Serve an existing Ironclad benchmark build over loopback.
serve-ironclad port='8000':
    {{ quote(node) }} ironclad/serve.mjs build/ironclad/site {{ quote(port) }}

# Package QVM and quilc with existing matching runtime and ASDF images.
build-quil:
    {{ quote(node) }} scripts/build-quil.mjs {{ quote(precompiled) }} {{ quote(asdf_image) }} build/quil/site

# Exercise the built Quil page under its GitHub Pages path in Chromium.
test-quil:
    {{ quote(node) }} tests/browser-quil.mjs build/quil/site/index.html

# Preview the static Quil files over loopback.
serve-quil port='8000':
    {{ quote(node) }} ironclad/serve.mjs build/quil/site {{ quote(port) }}

# Check the packaged page offline, including its browser-time compiler bootstrap.
test-clysm:
    {{ quote(node) }} tests/clysm-packaging.mjs
    {{ quote(node) }} tests/browser-clysm.mjs build/clysm/site/index.html

# Stage the distribution and install the app's local Quicklisp dependencies.
setup-game-of-life:
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(precompiled) }} {{ quote(asdf_image) }}
    cp --remove-destination {{ quote(build_dir) }}/{miricl.wasm.gz,miricl-asdf.wasm.gz,miricl-repl.wasm,miricl-loader.mjs} game-of-life/
    cd game-of-life && PATH="$PWD/../build/launchers:$PATH" NODE={{ quote(node) }} miricl --script prepare.lisp

# Prepare each app with its own local npm project and matching launcher.
setup-gocl:
    @if [[ ! -s build/launchers/miricl ]]; then {{quote(just_executable())}} build-asdf build-swank build-slynk build-lsp build-launcher; fi
    cd gocl && NODE={{ quote(node) }} ../build/launchers/miricl --prepare-deps gocl
    {{ quote(node) }} scripts/compress-images.mjs {{ quote(precompiled) }} {{ quote(asdf_image) }}
    cp {{ quote(build_dir) }}/{miricl.wasm.gz,miricl-asdf.wasm.gz,miricl-loader.mjs} gocl/

_setup-miriclj-app app:
    @if [[ ! -s build/launchers/miriclj ]]; then {{quote(just_executable())}} build-miriclj-image build-nrepl build-miriclj-lsp build-miriclj-launcher; fi
    cd {{ quote(app) }} && NODE={{ quote(node) }} ../build/launchers/miriclj --prepare-deps
    cp build/miriclj/site/{miriclj-image.wasm.gz,miricl-loader.mjs,DEPENDENCY-LICENSES.txt} {{ quote(app) }}/

setup-goclj: (_setup-miriclj-app "goclj")

setup-raftclj: (_setup-miriclj-app "raftclj")

dev-gocl:
    @echo 'Open http://127.0.0.1:8000/dev.html'
    NODE={{ quote(node) }} build/launchers/miricl --directory gocl --dev-server

dev-goclj:
    @echo 'Open http://127.0.0.1:8000/dev.html'
    NODE={{ quote(node) }} build/launchers/miriclj --directory goclj --dev-server

dev-raftclj:
    @echo 'Open http://127.0.0.1:8000/index.html?dev'
    NODE={{ quote(node) }} build/launchers/miriclj --directory raftclj --dev-server

build-gocl: setup-gocl
    cd gocl && NODE={{ quote(node) }} ../build/launchers/miricl --bundle gocl --output study.wasm.gz
    cd gocl && {{ quote(node) }} package.mjs ../build/gocl

build-goclj: setup-goclj
    cd goclj && NODE={{ quote(node) }} ../build/launchers/miriclj --bundle src/goclj/app.clj --native --output study.wasm.gz
    cd goclj && {{ quote(node) }} package.mjs ../build/goclj

build-raftclj: setup-raftclj
    cd raftclj && NODE={{ quote(node) }} ../build/launchers/miriclj --bundle raft.clj cluster.clj view.clj app.clj --native --output raftclj.wasm.gz
    cd raftclj && {{ quote(node) }} package.mjs ../build/raftclj

test-gocl: build-gocl
    {{ quote(node) }} tests/go-model.mjs gocl {{ quote(build_dir) }}
    {{ quote(node) }} tests/browser-go.mjs gocl

test-goclj: build-goclj
    {{ quote(node) }} tests/go-model.mjs goclj
    {{ quote(node) }} tests/browser-go.mjs goclj

test-raftclj: build-raftclj
    cd raftclj && NODE={{ quote(node) }} ../build/launchers/miriclj -i raft.clj -i cluster.clj test.clj
    {{ quote(node) }} tests/browser-raftclj.mjs

# Build Game of Life with separate HTML, adapter, runtime and application files.
build-game-of-life: setup-game-of-life
    PATH="$PWD/build/launchers:$PATH" NODE={{quote(node)}} {{quote(just_executable())}} --justfile game-of-life/justfile build

# Benchmark real application and runtime sizes, including a fresh optimized load.
benchmark-game-of-life: build-game-of-life
    {{ quote(node) }} scripts/benchmark-game-of-life.mjs game-of-life

# Check source loading and interaction through the browser's precompiled compiler.
test-game-of-life-dev: setup-game-of-life
    {{ quote(node) }} tests/browser-game-of-life.mjs game-of-life/dev.html --dev

# Clone pinned Coalton dependencies into this workspace when absent.
prepare-coalton:
    {{ quote(node) }} scripts/prepare-coalton.mjs

# Build the complete interactive compiler and standard library as native Wasm.
build-coalton: build-worksheet-input build build-asdf prepare-coalton
    {{ quote(node) }} scripts/probe-coalton.mjs {{ quote(precompiled) }} build/coalton/compile.json
    {{ quote(node) }} scripts/optimize-coalton.mjs {{ quote(precompiled) }}
    {{ quote(node) }} scripts/snapshot-coalton.mjs {{ quote(precompiled) }} build/coalton/coalton.wasm build/coalton/coalton-image.wasm
    {{ quote(node) }} scripts/build-coalton.mjs {{ quote(precompiled) }} build/coalton/coalton.wasm build/coalton/site --initialized-image build/coalton/coalton-image.wasm build/coalton/coalton-image.wasm.json

test-coalton:
    {{ quote(node) }} tests/coalton-examples.mjs
    {{ quote(node) }} tests/coalton-host.mjs {{ quote(precompiled) }}
    {{ quote(node) }} tests/coalton-session.mjs build/coalton/coalton-image.wasm --snapshot
    {{ quote(node) }} tests/coalton-repl-session.mjs build/coalton/coalton-image.wasm --snapshot

# Report raw and download sizes for the Wasm images and HTML pages.
build-sizes: build build-asdf build-lsp build-html build-todo build-game-of-life build-maxima build-fricas
    {{ quote(node) }} scripts/build-size-html.mjs {{ quote(build_dir) }} {{ quote(build_dir / 'image-sizes.html') }} miricl.html {{ quote(absolute_path('game-of-life')) }}

# Check size accounting and the standalone report in a browser.
test-size-html:
    {{ quote(node) }} tests/size-html.mjs

# Run the compact core checks against existing matching build artifacts.
test: test-soundness test-implementation test-optimizations

# Compile and load the bootstrap host system afresh with SBCL.
test-host:
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --script scripts/check-host-compilation.lisp

# Check compiler boundaries, serialization recovery and optimization soundness.
test-soundness:
    {{ quote(node) }} tests/soundness.mjs {{ quote(precompiled) }}

# Check general optimization capabilities, including TCO on the Node target.
test-optimizations:
    {{ quote(node) }} tests/optimizations.mjs {{ quote(precompiled) }}

# Check target-specific threading, object transport and virtual filesystems.
test-implementation:
    {{ quote(node) }} tests/implementation.mjs {{ quote(precompiled) }}

# Include the native WASI stack-switching adapter in the platform checks.
test-implementation-wasi:
    {{ quote(node) }} tests/implementation.mjs {{ quote(precompiled) }} {{ quote(wasi_repl) }}

# Start a local terminal REPL without network listeners.
repl: build
    {{ quote(node) }} scripts/repl.mjs {{ quote(interpreter) }}

# Start the WASI terminal with the working directory mounted read-write.
repl-wasi: build
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y --dir .::. {{ quote(wasi_repl) }}

# Connect the terminal to an interpreter in a webapp, without HTTP or TCP REPL.
browser-repl: build
    {{ quote(node) }} scripts/repl.mjs {{ quote(wasi_repl) }} --browser-repl

browser-repl-wasi: build
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y -S inherit-network=y {{ quote(wasi_repl) }} --browser-repl

# Relay a TCP REPL to an interpreter inside a webapp (Node's built-in sockets).
repl-bridge: build
    {{ quote(node) }} scripts/repl.mjs {{ quote(wasi_repl) }} --repl-bridge

# The same relay using WASI 0.3 sockets, with no Node dependency.
repl-bridge-wasi: build
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y -S inherit-network=y {{ quote(wasi_repl) }} --repl-bridge

# Connect the terminal and serve a local webapp at http://127.0.0.1:8000/.
dev-server directory='.' : build
    {{ quote(node) }} scripts/repl.mjs {{ quote(wasi_repl) }} --dev-server --directory={{ quote(directory) }}

# Serve a directory with WASI 0.3 filesystem and socket capabilities.
dev-server-wasi directory='.' : build
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y -S inherit-network=y --dir {{ quote(directory + '::.') }} {{ quote(wasi_repl) }} --dev-server

# Serve local files and enable the TCP REPL listener together.
dev-server-repl-bridge directory='.' : build
    {{ quote(node) }} scripts/repl.mjs {{ quote(wasi_repl) }} --dev-server --repl-bridge --directory={{ quote(directory) }}

dev-server-repl-bridge-wasi directory='.' : build
    {{ quote(wasmtime) }} run -W stack-switching=y -S p3=y -S http=y -S inherit-network=y --dir {{ quote(directory + '::.') }} {{ quote(wasi_repl) }} --dev-server --repl-bridge

# Start the Common Lisp host REPL backed by Wasmtime.
repl-host:
    {{ host_sbcl }} --noinform --load {{ quote(quicklisp) }} --eval '(require :asdf)' --eval '(asdf:load-asd (truename "miricl.asd"))' --eval '(ql:quickload :miricl)' --eval '(miricl:repl)' --quit

# Check TODO interactions, persistence, offline startup, and mobile layout.
test-todo: build-todo
    {{ quote(node) }} tests/browser-todo.mjs {{ quote(build_dir / 'todo.html') }}

# Exercise both standalone production variants in Chromium, offline.
test-game-of-life: build-game-of-life
    {{ quote(node) }} tests/browser-game-of-life.mjs game-of-life/build/index.html

# Check ANSI accounting and recovery from load errors and hanging tests.
test-ansi-runner: build
    {{ quote(node) }} tests/ansi-runner.mjs {{ quote(interpreter_only) }}
    {{ quote(node) }} tests/ansi-upstream-runner.mjs {{ quote(interpreter_only) }}
    {{ quote(node) }} tests/ansi-compiler-runner.mjs {{ quote(precompiled) }}

# Initialize the pinned upstream ANSI test submodule.
ansi-init:
    git submodule update --init tests/ansi-test

# Initialize the pinned ASDF/UIOP and Quicklisp client sources.
asdf-init:
    git submodule update --init vendor/asdf vendor/quicklisp-client

# Probe ACL2 bootstrap in the guest; port mode uses the MIRICL host adaptations.
# Requires vendor/acl2 to be present locally.
probe-acl2 mode='upstream': build
    {{ quote(node) }} scripts/probe-acl2.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2' / (mode + '.json')) }} {{ quote(mode) }}

# Emit and measure portable ACL2 FASLs; logical-world initialization is separate.
compile-acl2: build
    {{ quote(node) }} scripts/probe-acl2.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/fasl.json') }} fasl {{ quote(build_dir / 'build/acl2/acl2.wasm') }}

test-acl2-host: build
    {{ quote(node) }} tests/acl2-host.mjs {{ quote(precompiled) }}
    {{ quote(node) }} tests/acl2-invariant-risk.mjs {{ quote(precompiled) }}
    {{ quote(node) }} tests/acl2-fnnames.mjs {{ quote(precompiled) }}
    {{ quote(node) }} tests/acl2-session.mjs {{ quote(precompiled) }}

# Compile the complete dynamic prover to native Wasm on the default stack.
compile-acl2-native: build
    {{ quote(node) }} scripts/probe-acl2.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/fasl.json') }} fasl {{ quote(build_dir / 'build/acl2/acl2.wasm') }} {{ quote(build_dir / 'build/acl2/acl2-native.wasm') }}

# Initialize and verify the native prover before packaging it for the browser.
build-acl2: build-worksheet-input compile-acl2-native build-acl2-books
    {{ quote(node) }} tests/acl2-native.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/acl2-native.wasm') }} {{ quote(build_dir / 'build/acl2/native-tests.json') }} {{ quote(build_dir / 'build/acl2/acl2-image.wasm') }}
    {{ quote(node) }} scripts/build-acl2.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/acl2-native.wasm') }} {{ quote(build_dir / 'build/acl2/site') }} --initialized-image {{ quote(build_dir / 'build/acl2/acl2-image.wasm') }} {{ quote(build_dir / 'build/acl2/native-tests.json') }}

# Build the UI without a prover core; evaluation stays disabled in this preview.
preview-acl2: build-worksheet-input build build-acl2-books
    {{ quote(node) }} scripts/build-acl2.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/acl2.wasm') }} {{ quote(build_dir / 'build/acl2/preview') }} --frontend-only

test-acl2-frontend: preview-acl2
    {{ quote(node) }} tests/acl2-session.mjs {{ quote(precompiled) }}
    {{ quote(node) }} tests/browser-acl2-app.mjs {{ quote(build_dir / 'build/acl2/preview') }}

# Package selected math sources separately; users certify/compile in the browser.
build-acl2-books:
    {{ quote(node) }} scripts/build-acl2-books.mjs {{ quote(build_dir / 'build/acl2/books') }}

test-acl2-books: build build-acl2-books
    {{ quote(node) }} tests/acl2-books.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/acl2/books') }}

# Initialize the pinned canonical Maxima sources.
maxima-init:
    git submodule update --init vendor/maxima

# Load Maxima from source and check representative algebra; upstream/compile probe build paths.
probe-maxima mode='source': build maxima-init
    {{ quote(node) }} scripts/probe-maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima' / (mode + '.json')) }} {{ quote(mode) }}

# Exercise the same Maxima core offline inside a Chromium worker.
test-maxima-browser: build-maxima
    {{ quote(node) }} tests/browser-maxima-app.mjs {{ quote(build_dir / 'build/maxima/site') }}

# Check documented mathematics and representative upstream regressions.
test-maxima-examples: build-maxima
    MIRICL_MAXIMA_DOCS={{ quote(build_dir / 'build/maxima/doc/info') }} {{ quote(node) }} tests/maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima/maxima-optimized.wasm') }}
    MIRICL_MAXIMA_CORE={{ quote(build_dir / 'build/maxima/maxima-optimized.wasm') }} {{ quote(node) }} scripts/probe-maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima/core-tests.json') }} suite rtest13s

# Compile Maxima and assemble a static browser REPL without docs or tests.
build-maxima: build-worksheet-input (probe-maxima 'compile')
    {{ quote(node) }} scripts/optimize-maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima/maxima.wasm') }} {{ quote(build_dir / 'build/maxima/maxima-optimized.wasm') }}
    {{ quote(node) }} scripts/build-maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima/maxima-optimized.wasm') }} {{ quote(build_dir / 'build/maxima/site') }}

# Includes upstream's known-failure accounting; failures produce a JSON report.
test-maxima: build-maxima
    MIRICL_MAXIMA_DOCS={{ quote(build_dir / 'build/maxima/doc/info') }} MIRICL_MAXIMA_CORE={{ quote(build_dir / 'build/maxima/maxima-optimized.wasm') }} MIRICL_MAXIMA_TIMEOUT_MS=7200000 {{ quote(node) }} scripts/probe-maxima.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/maxima/suite.json') }} suite

# Initialize and prepare canonical FriCAS Lisp and algebra databases with SBCL.
fricas-init:
    git submodule update --init vendor/fricas

prepare-fricas: fricas-init
    {{ quote(node) }} scripts/prepare-fricas.mjs {{ quote(build_dir / 'build/fricas/native') }}

# Compile FriCAS in MIRICL and validate a fresh load.
probe-fricas: build prepare-fricas
    {{ quote(node) }} scripts/probe-fricas.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/fricas/native') }} {{ quote(build_dir / 'build/fricas/compile.json') }}

# Optimize the dynamic interpreter and assemble the browser workbench.
build-fricas: build-worksheet-input probe-fricas
    {{ quote(node) }} scripts/optimize-fricas.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/fricas/fricas.wasm') }} {{ quote(build_dir / 'build/fricas/fricas-optimized.wasm') }} {{ quote(build_dir / 'build/fricas/native') }}
    {{ quote(node) }} scripts/build-fricas.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/fricas/fricas-optimized.wasm') }} {{ quote(build_dir / 'build/fricas/native') }} {{ quote(build_dir / 'build/fricas/site') }}

# Documented examples, complete selected upstream suites, persistence and offline UI.
test-fricas: build-fricas
    {{ quote(node) }} tests/fricas.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'build/fricas/fricas-optimized.wasm') }} {{ quote(build_dir / 'build/fricas/native') }} {{ quote(build_dir / 'build/fricas/tests.json') }}
    {{ quote(node) }} tests/browser-fricas-app.mjs {{ quote(build_dir / 'build/fricas/site') }}

# Assemble the optional guest ASDF library from a patched source copy.
build-asdf: build
    {{ quote(node) }} scripts/build-asdf.mjs {{ quote(build_dir / 'build/asdf') }} {{ quote(interpreter) }} {{ quote(build_dir / 'miricl-asdf.wasm') }}

# Run the default ANSI profile, or pass upstream paths and runner options.
[positional-arguments]
ansi *files: build
    {{ quote(node) }} tests/ansi.mjs {{ quote(interpreter_only) }} "$@"

# Run ANSI bodies through the native compiler; unsupported forms fail.
[positional-arguments]
ansi-compiler *files: build
    MIRICL_ANSI_REPORT={{ quote(env('MIRICL_ANSI_REPORT', build_dir / 'ansi-compiler-results.json')) }} {{ quote(node) }} tests/ansi.mjs {{ quote(precompiled) }} --compiler "$@"

# Run the full upstream ANSI suite through the native compiler.
[positional-arguments]
full-ansi-compiler *options: build
    SBCL={{ quote(sbcl) }} MIRICL_ANSI_REPORT={{ quote(env('MIRICL_ANSI_REPORT', build_dir / 'ansi-compiler-results.json')) }} {{ quote(node) }} tests/ansi.mjs {{ quote(precompiled) }} --full --compiler "$@"

# Load the upstream ANSI driver and run every test in one WASM interpreter.
[positional-arguments]
ansi-full *options: build
    SBCL={{ quote(sbcl) }} {{ quote(node) }} tests/ansi.mjs {{ quote(interpreter_only) }} --full "$@"

alias full-ansi := ansi-full

# Build a standalone HTML page from an existing full ANSI JSON report.
ansi-html report=(env('MIRICL_ANSI_REPORT', 'ansi-results.json')):
    {{ quote(node) }} scripts/build-ansi-html.mjs {{ quote(report) }} {{ quote(build_dir / 'ansi-results.html') }}

# Check report accounting, escaping, and offline browser interactions.
test-ansi-html:
    {{ quote(node) }} tests/ansi-html.mjs

# Run selected ANSI files with the incremental upstream cons helpers.
[positional-arguments]
ansi-cons +files: build
    {{ quote(node) }} tests/ansi.mjs {{ quote(interpreter_only) }} --helpers=cons "$@"

# Build the separate LEM editor from checked pins using the guest compiler.
# Uses existing matching runtime/ASDF artifacts; no compiler bootstrap is repeated.
build-lem:
    {{ quote(node) }} lem/image.mjs {{ quote(precompiled) }} {{ quote(build_dir / 'miricl-asdf.wasm') }} build/lem/miricl-lem.wasm
    {{ quote(node) }} lem/page.mjs build/lem/miricl-lem.wasm build/lem/site

test-lem:
    {{ quote(node) }} --test lem/tests/sources.mjs
    {{ quote(node) }} lem/tests/image.mjs build/lem/miricl-lem.wasm
    {{ quote(node) }} lem/tests/browser.mjs build/lem/site
