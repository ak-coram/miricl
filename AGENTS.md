# miricl working rules

## At the start and after handoffs

1. Read applicable AGENTS.md files in full from disk. Recover the user's
   goal, constraints, corrections and unfinished work. Discover MCP tools
   and check the working tree before edits.
2. **Use MCP REPLs for Lisp diagnosis and verification.** For CI failures,
   check run, revision, host, assertion, prerequisite state and intervening
   fixes. Group by cause. Assign parallel cases immediately when requested.
3. Check permissions before acting. Continue through status questions while
   requested work remains. Run the [final checks](#before-reporting-completion)
   before declaring success.

## Before accessing or changing anything

- **Get explicit approval** for each local Git state change (including staging)
  and each remote Git operation (including submodule updates). Implementation,
  integration, publication or deployment requests confer no Git approval.
  Read-only GitHub queries via `gh` (including CI logs and artifact downloads)
  are not remote Git operations. Use them without asking. Read-only local
  inspection and clean clones of requested remotes inside this workspace are
  also allowed, including for requested submodule additions.
- Stay in the workspace and task-created temporary directories. Other
  folders, including the user's home and other projects, require explicit
  permission. Exclude submodules from discovery by default. Use specific
  paths or `git grep --no-recurse-submodules`. Search only relevant paths
  within a needed submodule.
- GNU Emacs sources and tests are read-only. Compile, load and test originals.
  Never patch, rewrite copies or ship modified versions. Fix our own code
  and keep local tests outside upstream.
- No Python or Python dependencies. New dependencies, including tooling,
  require explicit approval. Before adding a fixed cutoff, explain its need,
  effect and alternatives and get confirmation. Prefer full input, bounded
  memory and genuine resource errors.
- Preserve scope and workflow. Add no unrequested features, flags, modes
  or alternate builds. Keep probes, intermediate artifacts and
  per-run evidence in temporary or ignored build directories.

## Lisp diagnosis and verification

Read implementation and tests. Trace callers, data flow and state ownership
across affected modes and hosts. Before proposing extensions, identify
affected files and functions, existing mechanisms to reuse and why new
ones are needed. Probe unresolved choices.

1. Begin with [miricl-mcp](mcp/README.org) `repl_sessions` in the same
   checkout across clients. Check project, kind, instance, advancing
   heartbeat, version, `imageId`, changed inputs and loaded definitions.
   Verify liveness. Versions can be null or identical across images.
   Reconnect if `server.restartRequired`.
2. Reuse a suitable session or `repl_start` on a matching existing image
   (project-relative `image`). Run the smallest failing case or necessary
   sequence via `repl_eval`. Inspect state. Reload changed definitions and
   callers. Repeat the probe in that session and verify it reached the new
   code. If sealed calls or restored state still reach old code, reload
   callers or test the callee directly and report the gap.
3. Pass `name`, `instance` and `code` or a UTF-8 project `file`. Give stateful
   requests a unique `key`. For slow work use `waitMs: 0` and poll
   `repl_result` by original name and ID. Timeouts don't cancel work.
   Readiness can lag. Recover lost receipts with identical input, instance
   and key. Never retry blindly. Inspect results and state after errors.
   Only `repl_stop` your own matching instance. Retain the baseline and
   start a separate session for a rebuilt image.
4. **Before building**, identify what live probes cannot verify. For CI
   failures leave shard reruns, full suites and builds to CI unless the user
   asks. Never rebuild images or recompile whole units just to check edits.
   If a task requires a local build (imports, layouts, restoration), first
   explain why and build only the affected artifact. Honor user limits.
   Without a matching image, report precompiled confirmation pending.

### Choosing tools

- Checkout server `node mcp/server.mjs`. Packaged launchers with `--mcp`
  use their own images. Use `host` for the SBCL cross-compiler, `wasm` for
  source compiler edits, `native` for the precompiled compiler, `interpreter`
  for an image as loaded. Use `sbcl`, `ecl`, `ccl`, `miser` for plain Lisp,
  `miriclj` or `miriel` for their languages. Compare `-hir` and native as
  applicable. Check all `repl_compare` results and `notStarted`.
- For editor internals and focused GNU ERT use `interpreter` with the
  mirimacs image and `miriel:eval-source` for Elisp. Check imports, filesystem,
  archive and fixtures in `mirimacs/tests/{run,ert}.mjs`. For missing capabilities
  (e.g. launcher stdin), identify the gap and use the smallest existing
  harness for that check only. No custom servers or queues. Without MCP use
  the [shared file queue](scripts/kernel-repl.md).
- Live editor Elisp uses `mirimacs --mcp`. For prepared browser apps use
  `dev_start` or reuse `--dev-server --mcp`. Confirm connected state and app
  readiness. Pass `browser.id` as `browserId`. Reload discards state and
  changes ID. Recheck readiness. Disconnects leave effects uncertain.
- Work from checkout files without querying Emacs for open or dirty buffers.
  Use `lispm` for Emacs, selections or live buffers. For existing SLY/Slynk
  images confirm listener and identity via `slynkmcp`'s `lisp_connection_info`
  before introspection. Leave unrelated sessions alone.
- Inspect installed code via `repl_inspect` (package and symbol separately,
  summary then entry and worker). Use `image_size` with matching file and
  baseline. With `hexana` summarize the local module, check proposals and
  inspect indices, disassembly and call graph on the worker's actual module.
  Use `wasm-mcp` for specs and confirm target support.

## Parallel work

- When parallelism is requested, keep all available agent slots busy while
  independent work remains. Delegate fixes **and** focused REPL tests.
  At each handoff check status, collect evidence, dispatch the next case
  and review the returned work. Use one writer per area.
- Only the coordinator starts or restarts agents. Workers never delegate.
  Retire finished roles. Use a fresh, descriptively named agent for each
  new task. Resume only the original assignment. A finished worker needs
  `followup_task` to restart.
- The coordinator launches and owns shared REPL processes and grants one
  heavy-work token at a time. Workers attach through shared clients.
  Share compatible sessions. Start separate sessions **before potential
  conflicts** in definitions, globals, fixtures or pending work.
- Before adding sessions or heavy work, check CPU and available memory
  against peak use across agents, Node, Wasm and browsers. Leave interactive
  headroom, cap resources where supported and add no load under pressure.
  Keep the token until completion even after timeouts or stale status.
  Waiting workers can trace code. Avoid duplicate builds and bootstraps.
  Reuse payloads and idle REPLs. Never close or reload just to reduce counts.
- Hand off rules, user overrides, scope, source and token owners, evidence
  paths, endpoints, project, name, instance, image ID, loaded state, pending
  IDs and browser ID. Verify ownership and liveness after transfer. Handles
  may be lost. Ensure worker restarts preserve sessions without reloading.
- For team optimization the coordinator handles workflow. Separate
  investigation/implementation, measurement and semantic review. Each
  iteration starts with evidence and written handoffs. Rotate every role
  to fresh context for independent verification before implementation,
  review and validation. End worker contexts each iteration. Use concise
  handoffs and `fork_turns=none` where available.

## Project contracts

Miricl targets Wasm for interactive Common Lisp development, dynamic extension
and compact whole-program compilation. Aim for full ANSI compliance. Use
declared and inferred types to improve speed and size.

- Keep miricl independent of miriclj. Keep Clojure code, reader conditionals
  and dependencies out of miricl. Miriclj may use miricl.
- Use Common Lisp for both compilers, native linking and bootstrap algorithms.
  Keep Lisp in Lisp files, including packaging, builds and tests. Pass data
  to functions or generate code with macros or forms and the Lisp printer.
  String templates are for JavaScript output only.
- Prefer Lisp and the interop bridge. Add JavaScript only for concrete bridge
  limitations or substantial measured benefits. It may host the interpreter
  and bootstrap, adapters, tests and packaging. Reuse Node tooling for
  substantial size, performance or maintenance benefits.
- Target browsers first. Use Wasmtime for tests and the default REPL.
  Follow the Common Lisp WAT integration style. Use stable Wasm/WASI
  features including WasmGC. The sole experimental exception is native
  stack switching for green threads, including its flag and current lack
  of ARM support in the WASI adapter.

### Language semantics

Before implementing **Common Lisp** functions check the
[HyperSpec](https://www.lispworks.com/documentation/HyperSpec/Front/index.htm)
for arguments, result types, multiple values, copying, sharing, effects
and exceptions. Base tests on ANSI and documented miricl extensions.
Avoid constraints on unspecified choices, undefined behavior or private
representations, aliasing, introspection and helper structure.

Use standardized operation identity. Package membership alone is insufficient.
Check each operation's extension rights under ANSI. You may rely on
standard definitions where rebinding is undefined (e.g. CL:EQL).
Preserve callbacks, permitted method extensions and documented runtime hooks.
You may use ANSI consistency permissions (INLINE, same file, recursion,
declarations). Avoid unnecessary guards or blanket limits to
local, sealed or inlined functions. Reachability alone grants no permission.
Otherwise use the prevailing definition. Honor NOTINLINE and its required
out-of-line calls.

Preserve entry interrupts, cooperative loop responsiveness and specified
scheduling and debugging. Bounded algorithms can change internal polling.
A non-signaling proof never removes an observable required checkpoint.

For **Emacs Lisp** target the latest stable GNU Emacs. Before changing miriel
behavior check matching tests and the [Elisp manual](https://www.gnu.org/software/emacs/manual/html_node/elisp/index.html),
also the [CL extensions manual](https://www.gnu.org/software/emacs/manual/html_node/cl/index.html)
for `cl-lib`. Check syntax, evaluation, bindings, inputs, results, identity,
sharing, effects and errors. Keep ANSI differences in miriel. If unclear,
inspect GNU code and tests and compare via `emacs -Q --batch`. Report version
and dialect. Separate observations from guarantees.

Test both binding modes. Honor `lexical-binding`, default unmarked files to
dynamic, preserve selections' dialect and start Node REPLs lexical like IELM.
Respect special variables and the optional environment of `eval`.

### Input validation

Validate structure, types, bounds and cycles in untrusted forms, expansions,
public IR and serialized data before unchecked code regardless of declarations,
proofs or SAFETY 0. Check physical WasmGC shape before headers or tag extraction.
Test private arrays and other non-object GC values. Signal useful Lisp
conditions naming invalid input and reason. Verify rejection and recovery
without traps, hangs or corruption.

Validate proof metadata independently. Canonical layouts and immutable flags
cannot authenticate it. Bind privileges to validated executable entries via
runtime-owned identity or equivalent authority. Recheck final code after
rewriting and outlining, wrappers and arity copies. Strip transient permissions
on serialization unless loading restores authority.

### Shipping

- Compile all shipped target code ahead of time to native Wasm by default.
  Include the full corpus, dependencies, optional, platform and generated
  code in startup images. Both mirimacs images contain the entire editor
  and GNU Elisp corpus. Defer only initialization. Use general native fallback
  code. Never silently interpret source, HIR or bytecode or compile bundled
  code at runtime. Preserve intentional interpreter/HIR modes, interactive
  edits and interpreted bootstrap.
- Reconcile the full inventory against installed code in a freshly restored
  shipping image. Trace actual callees through wrappers, indirect calls,
  closures, callbacks, initializers, dispatch, methods and generated helpers.
  Detect interpretation and compilation on first use, cold, error and fallback
  paths. A temporary compilation, native entry or COMPILED-FUNCTION-P alone
  proves no coverage. Fail and identify unexplained gaps. Report unverified
  coverage as unfinished. Document narrow exceptions with code, targets,
  rationale, evidence, tradeoffs and tests in coverage reports. Compiler
  failures and unsupported forms are bugs.
- Public images, including compiler-free interpreters, embed and retain
  on save a matching self-contained compressed JS adapter. Align loaders
  and docs. Preserve the lightweight interpreter. Limit the default
  precompiled browser image to **1,474,560 raw bytes** including all
  embedded data. Measure matching complete images with compiler payload.
  Label historical sizes and estimates. Cold images and helpers cannot
  certify the budget. Use the project's gzip encoder for Wasm downloads.
  Link to `.wasm.gz` in docs except for WASI. Only compress artifacts
  used in compressed form. Report raw and actual download sizes separately.
  Match compression settings. Never compress just to measure.
  Report adapter growth separately when changed or material.
- Keep only current generated formats for images, snapshots, FASLs, native
  modules and serialized compiler data. Remove obsolete readers, adapters,
  migrations and compatibility tests. Format changes require matching rebuilds.
  Preserve validation, loading, save/restore, round trips and rejection/recovery.

## Compiler and runtime work

### Bootstrap and reloads

- Release and explicit bootstrap validation must build the interpreter,
  run the compiler interpreted inside Wasm, then self-compile it natively.
  Retain this correctness and performance benchmark. Measure interpreted
  bootstrap separately from native throughput. Use matching host-cross-built
  images for routine local checks, including apps and browsers. Record build
  mode. Host tooling is for bootstrap, kernels and iteration. Share compiler
  sources and passes. Run development and application compilation inside
  Wasm. Keep shipped images independent of host tools.
- Default SBCL builds, checks and persistent host REPLs to
  `--dynamic-space-size 8192`, including CI. Local override
  `MIRICL_SBCL_DYNAMIC_SPACE_SIZE` is in MiB. Keep other CI runner defaults.
  LOAD host requests from files inside HANDLER-CASE to catch reader errors.
- In persistent SBCL load MIRICL, reload backend definitions and emit with
  `MIRICL-CROSS:COMPILE-LAMBDA` or `COMPILE-MODULE`. Compare the actual
  worker to equivalent SBCL DISASSEMBLE. Supply target macro/load-time
  adapters explicitly. Host expansion, types and layout cannot establish
  target semantics or dependency availability.
- `wasm` loads compiler sources with `*compile-evaluations*` nil and
  `*compiler-state*` :interpreted. Use COMPILE-NATIVE directly. Inspect
  optimized bytes by actual index with `miricl-compiler::disassemble-native`
  without changing DEBUG. Test primitive redefinitions that could break
  the source compiler in a sealed native image or isolate planner queries.
- Preserve baseline callables, matching bytes and literal graphs. Reloads
  leave existing workers and packed guest sources unchanged. Refresh source,
  symbol, code and registration tables together. Preserve private identities
  using the namespace-aware codec and verify on restore. Use a fresh host
  if removed registrations or layouts could survive. Check linker and
  bootstrap registration in a fresh compiled image before changing tests.
- WAT/import changes require a matching cold image. Layout/bootstrap changes
  may require fresh sessions. For runtime-only rebuilds clear the affected
  MIRICL cache (`*interpreter-wasm*`, `*interpreter-wasm-compact*`,
  `*interpreter-only-wasm*` or `*interpreter-native-compiler-wasm*`).
  Payload keys miss WAT edits. Reuse compiled payloads and native app bundles
  until measurements justify rebuilding the app.
- Port measured runtime slices to ordinary cross-compiled Common Lisp above
  a small representation/platform substrate. Use sealed block compilation
  and inline private helpers. Prefer direct Wasm for hot primitives,
  allocation and traversal. Finish ports first. Optimize during migration
  only for substantial slowdowns vs equivalent SBCL. Measure emitted code,
  performance and image sizes. Report results and group affected functions,
  proposals and evidence in temporary records.

### Optimization and proofs

- Derive generic decisions from Common Lisp semantics, types, values and
  control/data flow. Share decisions across direct, file and bundle builds.
  Whole-program analysis may establish additional facts. Never special-case
  applications or benchmarks. Audit all consumers, complementary proofs,
  affected ANSI families, representations, policies and result demands
  across compiler and runtime. Cover all eligible cases together, share
  mechanisms and test representative paths. Record concrete semantic,
  backend or measured cost barriers and evidence for remaining cases.
- Target compact browsers by default at `(optimize (space 2) (speed 1))`.
  Make optimizations effective there through shared lowering and cost models.
  Higher SPACE favors shared helpers and conservative inlining. Higher SPEED
  allows measured specialization and duplication. At parity favor gains in
  both, then smaller code. Keep sound wins in both at every level, including
  eliminating checks, dead code and boxing. Users may favor speed locally.
  Annotate shipped hot paths selectively. Distinguish policy from heuristics.
- Caller policy controls growth. Preserve callee semantics. INLINE strongly
  encourages bounded expansion, NOTINLINE vetoes it. Estimate after
  simplification including imports, literals and shared helpers across
  emitted modules. COMPILATION-SPEED controls analysis separately. SPEED and
  SPACE never imply lower SAFETY or DEBUG, STRIP or changed visibility or
  redefinition rules.
- Keep a small, sound, bounded proof engine for optimizations. Share target
  type rules and standard function contracts across inference, conditional
  queries and lowering. Extend those before adding fact stores. Keep cheap
  general rules. Bound depth and total work. Unknowns, incomplete traversal
  and exhausted budgets give no proof. Keep ordinary execution. Never invoke
  arbitrary DEFTYPE or SATISFIES for opaque types.
- Propagate declared and inferred types, singleton values, integer intervals
  and predicates within functions, through closed module calls and returns
  and across programs where ownership and visibility permit. Include outside
  callers for exports and escapes. Invalidate dependent facts on mutation,
  aliasing, capture or HIR changes.
- Seed executable proofs only from checks actually emitted at the relevant
  observation. Track every dependent SSA operand. Discard rejected checks,
  facts and plans together. Complete bounded reachability before pruning
  edges. Logical ranges do not prove physical i31 representation.
- Prove signaling, callbacks, allocation, mutation, polling and result counts
  separately. Primary demand cannot establish a single result. Preserve
  operand effects and order, multiple values, numeric contagion, bignum
  promotion, errors and traps. Validate checked default lowering with typed
  regressions. Use executable proofs at positive SAFETY. Only admit permitted
  declaration-only facts under the separate SAFETY 0 policy.
- Cache locations and values distinctly. Handle root/table replacement and
  restoration. Shallow copies guarantee neither ownership nor immutability.
  Preserve literals, sharing and serialization. After callbacks or polls,
  revalidate owner, backing roots, epochs and hooks before dispatch. On
  failure use current live dispatch including new custom discriminators.
  Prefer runtime selection over unauthenticated targets or skip masks.

### Evidence for optimization

- Start with actual code, disassembly, available statistics and a small
  representative reproducer. Iterate on one mechanism in persistent REPLs.
  Verify installed modules, entries and reachable helpers including generated
  methods and fallback paths. Confirm promising results with the precompiled
  compiler. Evaluate speed, size and compilation cost including runtime support.
- General operations (calls, slots, dispatch) need focused semantic tests and
  measurements only, regardless of complexity. Retain narrow specializations
  only when application corpus gains in speed, compile time or size justify
  their complexity and default image cost.
  Identify benefiting applications and paths, regressions, site counts and
  applied/candidate counts plus rate. Separate retries and provisional plans.
  Missing denominator means unknown rate. At checkpoints verify instrumentation
  and pass coverage on fresh application code, including accepted and declined
  decisions. Verify eligibility and collection before inferring zero use.
  Typed examples, bootstrap and benchmarks alone cannot prove application gain.
- Use `benchmarks/` and its minimal runner. Match inputs, policies, native
  helper coverage and sealing. Preserve original workloads and success criteria.
  Verify retained calls for out-of-line measurements. Exclude input construction
  unless it is the operation under study.
  Vary inputs, control flow and effects independently. Exercise real dispatch
  classes, hits, subclass misses, changing working sets and ordinary fallbacks.
  Separate avoided work from faster execution. Disclose slower paths.
- Warm each JIT candidate and branch. Use separate equivalent drivers if shared
  feedback or inlining distorts results. Inspect traces or code on anomalies.
  Calibrate to clock resolution. Exclude builds, compression, profiling and
  unrelated setup. Record provenance, modes, inlining, raw ticks, iterations,
  results, variance and full timings. Report loop floors separately. Unrolling
  and overhead subtraction are diagnostic. Remeasure final code before claims.
- Reserve costly validation for major checkpoints. Group separable provisional
  changes. Compare matched precompiled images and original unscaled workloads.
  Investigate large gaps in calling conventions, representation and lowering.
  Measure the compiled compiler on fixed original sources for speed and output
  size. Validate and instantiate output without installing another generation.
  Periodically check the application corpus, cl-bench, Clojure benchmarks and
  full Maxima, FriCAS, ACL2 and Coalton compilations.

## Tests and documentation

- Merge overlapping rules here. Use `wc -c AGENTS.md` to check the whole
  file fits the startup budget (32,768 bytes observed here).
- Prefer relevant upstream and ANSI tests. Check coverage
  before adding or restoring local tests. Add focused regressions for gaps
  and project contracts. Remove duplicates when upstream covers them. Fix
  stale tests and setup errors without weakening behavioral requirements.
- Test observable contracts. Derive expectations from inputs. Avoid incidental
  inventories, counts, order, formatting, timings, private IR or opcodes.
  Run ANSI cases interpreted and compiled. Preserve application tests.
  Keep core additions focused on soundness and recovery, runtime/host behavior
  (threads, scheduling, interrupts, cleanup, filesystems, adapters) and compiler
  capabilities (tail calls, values, effects, inlining, retained recursion).
  WASI lacks runtime code loading. Exclude compiler optimization tests including
  TCO there, keeping applicable runtime and implementation checks.
- Use matching compiler, runtime and adapter artifacts. Confirm changes on
  matching precompiled images. Keep unsaveable host values out of REPL history
  and warm state immediately before save/restore checks. Verify callbacks fired
  and lazy state survived setup before diagnosing invalidation failures.
- Prefer Org for docs, plans and handoffs. Use lowercase miricl, miriclj,
  miriel and mirimacs except at sentence start. Preserve identifiers and quotes.
  Show launchers directly on PATH and cover PowerShell and Unix file operations.
  Document stable budgets. Keep per-build figures out of handwritten docs
  throughout the project. Link reports or measurement commands instead.
- Keep `compiler.org` a concise present-tense architecture guide. Read the
  surrounding section and source comments first. Leave accurate text alone.
  Explain each mechanism once by stage and scope, covering interfaces,
  representation, algorithm, validation, contracts, tradeoffs, fallback and
  limits. Rewrite stale sections and cross-reference shared rules. Keep opcode
  and helper details in code comments. Exclude history, plans, results, coverage
  and handoffs. Reread affected sections standalone for clarity and repetition.

## Before reporting completion

1. Recheck the user's instructions and reread applicable AGENTS.md rules from
   disk. Check actual actions, worker results and changes against each rule.
2. Inspect `git status --short`, `git diff` and `git diff --cached`. Read new
   files too. Include docs, tests, build scripts and user-facing options.
   Preserve unrelated edits. Correct your own violations and recheck the result.
3. Verify focused cases on the final definitions. Run `git diff --check` and
   `git diff --cached --check`. Before declaring CI readiness run
   `node tests/compiler-report.mjs` from the root and confirm success.
   Keep the optimization catalog aligned with counters, decisions and coverage.
4. Report actual results, build mode, what ran on reloaded code, remaining
   failures, unresolved conflicts and checks still pending or deferred to CI.
