# Goals

This project has two main goals: provide an interactive development
environment for developing Common Lisp programs targetting Wasm and a
whole program optimizing compiler also targetting Wasm. The host
Common Lisp system is intented to bootstrap the interpreter running
inside the Wasm environment.

While providing an interactive environment for development, the
intention is to ship small and efficient binaries using the
compiler. The interpreter / compiler can also be used to extend
programs dynamically at runtime.

The Common Lisp type system shall be used for optimization and for
generating smaller binaries.

The long-term goal is a compiler with advanced type analysis and
inference. Build type-based optimizations as foundations that become
more useful as declared and inferred type information improves.

Full ANSI Common Lisp compliance is important.

# Designing extensions

Keep changes within the user's requested scope. Do not introduce unrequested
features, flags, modes, alternate builds or workflows for implementation
convenience. Keep experiments and intermediate artifacts in temporary or
ignored build directories. Preserve the existing user-facing workflow unless
the user requests a change or the task requires it.

Before reporting changes as complete, reread the applicable AGENTS.md rules
and check the actual changes against them. Review staged and unstaged diffs
and new files, including documentation, tests, build scripts and user-facing
options. Correct violations in your own work, preserve unrelated user changes,
and report any unresolved conflicts or checks you could not perform.

Before proposing an extension, read the current implementation and its tests.
Trace calls and data flow from the relevant entry points, including who owns
and updates the state. Check differences across affected hosts and modes.
Look for related functionality elsewhere in the project before declaring a
gap. Identify the files and functions the proposal would change. Explain
what can be reused and why any new mechanism is needed. If the code leaves
a design decision uncertain, run a focused check and flag anything still
unverified.

# Development tools

Prefer the local MCP tools when available. Discover the enabled tools
at the start of the task. The [miricl-mcp guide](mcp/README.org) covers
startup, tool arguments, return fields and tests. Use the same project
directory across clients so they can find the same sessions.

## Editor and live Lisp sessions

- Work from the files in the checkout. Do not query Emacs for open
  buffers or unsaved edits before reading or editing files. Use `lispm`
  when the task specifically concerns Emacs, a selection or a live buffer.
- Use `miricl-mcp` for repeatable experiments. Begin with `repl_sessions`.
  Check the project, kind, instance, heartbeat, version, imageId, changed
  inputs and loaded definitions before reusing a session. An unconfirmed
  session needs a fresh liveness check. A pending request may still be
  executing. In multi-agent work the coordinator owns shared REPLs and
  the workload token. Hand off the name, instance, loaded state, outstanding
  request IDs and browser ID if relevant. Workers attach to those sessions.
- The checkout server runs with `node mcp/server.mjs`. For `repl_start`,
  choose `host` for the SBCL cross-compiler, `wasm` for interpreted compiler
  sources in a cold VM, `native` for an existing precompiled Wasm compiler
  or `interpreter` for an image as loaded. Use `sbcl`, `ecl`, `ccl` or
  `miser` for plain native Lisp, `miriclj` or `miriclj-hir` for Clojure
  and `miriel` or `miriel-hir` for Emacs Lisp.
  The packaged `miricl --mcp`, `miriclj --mcp`, `miriel --mcp` and
  `mirimacs --mcp` default to their own images. Without MCP use the
  [shared file queue](scripts/kernel-repl.md).
- For a specific build, pass a project-relative `image` to `repl_start`.
  Development versions can be null. Compare image IDs even when revision
  strings agree. A changed file on disk does not update the live compiler.
  Start a distinct session for a rebuilt image and retain the baseline.
  Refresh the MCP client connection if `server.restartRequired` is true.
- Use `repl_eval` with `name`, `instance` and either `code` or a UTF-8
  project `file`. Put longer experiments in ignored build files. Give a
  stateful request a unique `key`. Use `waitMs: 0` for slow work and poll
  `repl_result` with the original name and ID. If the receipt was lost,
  repeat the identical input with the same instance and key. Never
  resubmit blindly. Check the actual result and live state after errors.
  Close only sessions you own with `repl_stop` and the matching instance.
- Use `slynkmcp` when the task concerns an existing SLY/Slynk image.
  Confirm its identity with `lisp_connection_info` before working in it.
  Use `lisp_arglist`, `lisp_find_definition`, `lisp_macroexpand` and
  `lisp_describe_symbol` for discovery. A configured Slynk client still
  needs a running listener. Avoid mutating an unrelated editor session.

## REPL-first development

Prefer a short feedback loop for all Lisp work. Start with a small
reproducer in a persistent session, inspect the live state, reload the
changed definitions and affected callers, and rerun the reproducer in
that session. Turn the result into a focused regression test. Reuse
matching images and restore a clean copy when a test needs isolation.
Leave full builds and end-to-end validation to CI by default.

- Use the SBCL host REPL for cross-compiler changes and a Wasm session
  for guest behavior. Use the source compiler when redefining its internals.
- Use the miriclj or miriel REPL for the corresponding language. Compare
  HIR and native execution when relevant. Check both Elisp binding modes.
- Use `mirimacs --mcp` for Elisp in a live editor. For browser work,
  use `dev_start` and evaluate against the connected page's editor.
  For Common Lisp editor internals or focused GNU ERT cases, reuse a
  Node VM with the matching editor image, imports and library archive.
  See `mirimacs/tests/run.mjs` and `mirimacs/tests/ert.mjs` for setup,
  then use `vm.evaluateAsync` for Common Lisp and `vm.evaluateElisp` for Elisp.

Verify that the failing path actually uses the reloaded definitions.
Sealed calls and saved startup state can retain earlier behavior. If a
local rebuild is necessary, explain what the live session cannot verify
and rebuild only the affected artifact. Examples include changed runtime
imports, object layouts and startup or image restoration behavior. Report
which checks used reloaded code and which still await CI.

## Comparisons and browser checks

- `repl_compare` evaluates one input sequentially in the named sessions
  of a single language. Check each result and `notStarted`. Printed
  representations can differ. ANSI semantics govern Common Lisp behavior.
- Use `repl_inspect` with separate package and symbol names in a miricl
  compiler session. Start with `summary`, then request `entry` and `worker`
  for the installed code. For long results use `field`, `contains`,
  `offset` and `limit` on the call or later on `repl_result` by ID.
  Compare matching artifacts with `image_size` using `file` and `baseline`.
- Use `hexana` on local Wasm files. Start with `summarize_module` and
  `list_required_proposals`. Use `functions_for_indices`,
  `disassemble_function` and `get_function_call_graph` on the module that
  actually contains the worker. Use `wasm-mcp` for specification lookups
  such as `instruction_get` and `type_get`. Confirm support in the target
  runtime and retain the project's stable-feature policy.
- For a prepared browser app use `dev_start` with `{"directory":"gocl"}`,
  `{"directory":"goclj","browser":"headless"}` or
  `{"directory":"build/mirimacs"}`. An existing combined
  `--dev-server --mcp` launcher already owns a development session.
  Check `repl_sessions` for `browser.state` equal to `connected`, then pass
  `browser.id` as `browserId` to `repl_eval`. Check app readiness in the
  page before relying on its state. `dev_reload` discards live page state
  and returns a replacement ID. Recheck the app after reload. A lost
  connection during evaluation leaves effects uncertain.

# Implementation language and bootstrap

Keep miricl independent of miriclj. Miriclj may use miricl facilities.
Keep Clojure-specific code and dependencies out of miricl, including
reader-conditional branches in Common Lisp source files.

Keep the compiler and cross-compiler in Common Lisp, including native module
linking and bootstrap algorithms. Keep Lisp programs in Lisp source files rather
than JavaScript strings. Prefer Lisp for runtime and application logic, including
calls to host APIs through the existing interop bridge. Add JavaScript only when
the bridge cannot meet a concrete requirement or when measurements show a
substantial benefit. JavaScript may host the interpreter, including bootstrap,
and support platform adapters, tests and distribution packaging. Reuse existing Node
tooling when it provides substantial, concrete size, performance or maintenance
benefits. Do not add dependencies without the user's explicit approval, including
runtime, build, development, test and CI tooling dependencies.

String-replacement template files are permitted only for JavaScript output.
For Lisp code generation, use macros or construct Lisp forms and write them
with the Lisp printer. Pass data to ordinary functions when possible. This
rule applies to build scripts, packaging and tests as well as shipped code.

Preserve the interpreted Wasm compiler stage before
native self-compilation rather than compiling the whole compiler on the host.

# Ahead-of-time native compilation

Compile all shipped target code ahead of time to native Wasm by default.
This applies across the repository, including miricl's own runtime, standard
library and compiler, miriclj, miriel, mirimacs and every application and
target. Ship the complete corpus in the startup image, including dependencies,
optional and platform-specific libraries and generated code. Both mirimacs
startup images must contain the whole editor and the entire Emacs Lisp corpus.
Initialization may wait until first use. Compilation may not.

Follow execution through wrappers, indirect calls, closures, callbacks,
initializers, generic dispatch, methods and generated helpers. Cold paths,
error handling and fallbacks must also run natively. A failed optimization
may select a general native implementation. Never silently fall back to
interpreting source, HIR or bytecode, or compiling bundled code at run time.

Verify the complete input inventory against the installed code in a freshly
restored shipping image. Trace actual callees and exercise first use and
fallback paths with unexpected interpretation and compilation detected.
Source availability, successful compilation in a temporary VM, a native
entry point or COMPILED-FUNCTION-P alone cannot establish coverage. Fail
the coverage check and identify each unexplained gap. Report unverified
coverage as unfinished work.

Keep the required interpreted bootstrap stage, deliberate interpreter and
HIR modes, and interactive evaluation of new code and edits. These purposes
do not justify interpreted fallbacks in native execution. Exceptions require
a concrete reason. Document the exact code and targets affected, why native
compilation is unsuitable, the evidence and tradeoff, and how the exception
is tested. Keep each exception narrow and visible in coverage reports.
An unsupported form or compiler failure alone is a bug to fix.

# Runtime image distribution

Public runtime images, including compiler-free interpreter images, carry a matching,
self-contained compressed JS adapter. Saved images retain that adapter, and all
embedded bytes count toward raw image size budgets. Users should not have to match
a separate full adapter to an image. Keep app loaders and distribution documentation
consistent with this contract.

Report complete image sizes without repeating that the adapter is included.
Mention the adapter separately when its size changes or it affects the comparison.
Only compress artifacts that are actually consumed in compressed form.
Use those artifacts for compressed sizes. Never run a compressor solely to
produce a size or ratio.

# Artifact compatibility

Compatibility between compiler versions is not required for any generated
artifacts, images, snapshots, FASLs, native modules, or serialized compiler
data. Keep only the formats produced and consumed by the current compiler
and runtime; remove obsolete readers, adapters, migration paths, and
compatibility tests. Rebuild artifacts with matching compiler and runtime
versions when formats change. Preserve input validation and current-version
loading, save/restore, round-trip, and rejection/recovery tests.

# Type proofs for optimization

Build a small, compiler-integrated proof engine around Common Lisp type
system semantics. Its scope is deriving facts that justify optimizations,
not general theorem proving. Share the target's type rules between inference,
proof queries and lowering instead of maintaining separate approximations.

Use declared and inferred types, singleton values, integer intervals,
predicates and control/data flow to establish facts. Propagate them within
functions, across closed module calls and returns, and through whole-program
analysis where ownership and visibility permit. Exported or escaping functions
must account for outside callers. Mutable state, aliases, capture and changes
to the HIR must invalidate facts that depend on them.

Proofs must be sound but may be incomplete. Bound reasoning depth and total
work; an unknown relationship or exhausted budget supplies no proof and keeps
the ordinary implementation. Respect target Common Lisp semantics rather
than assuming the host's type relationships or numeric representation.
Opaque type specifiers must not trigger arbitrary DEFTYPE expansion or
SATISFIES execution inside the proof engine.

Reuse the standard-function contract metadata and target type rules. Extend
conditional proof queries and their lowering consumers before adding another
fact inventory. Missing facts are unknown. Prove signaling, callbacks,
allocation, mutable effects and result counts separately. Proving an arithmetic
or list operation non-signaling does not make its polling path non-signaling
or unobservable. Primary-value demand does not prove that a callee returns
exactly one value.

When adding or extending an optimization, audit its uses across the
compiler and runtime. Consider other optimization passes that can consume
its facts or use its mechanism, existing and complementary proofs that
can unlock more cases, and all affected ANSI functions, operation families,
representations, policies and result demands. Apply the mechanism to the
eligible cases in the same batch, share the implementation, and validate
representative cases across the affected paths. Close known opportunities
the mechanism already supports before finishing the batch. Record concrete
semantic, backend or measured cost barriers for cases that need a distinct
mechanism, with evidence sufficient to resume that work.

Executable proof seeds must describe checks actually emitted at the relevant
observation, not stronger declarations. Track every SSA operand on which a
refinement depends. Discard speculative checks, facts and dependent lowering
plans together when admission fails. Complete bounded reachability before
excluding control-flow edges; an incomplete traversal supplies no proof.
Logical integer range does not establish physical i31 representation, and an
unchecked extractor is not an input validator.

Apply proven facts under the relevant declaration, safety and redefinition
contracts. Preserve operand effects and order, multiple values, numeric
contagion, bignum promotion, and observable errors and traps. Structural input
validation remains mandatory before unchecked compiler internals; an
optimization proof does not replace boundary checks.

Build and validate proof-based lowering for checked application code at
the default compiler policy. Use executable facts to enable the same
lowering at positive SAFETY when they establish its obligations. Treat
SAFETY 0 as a separate policy that can also admit declaration-only facts
where the language and compiler permit them.

Keep the engine small enough to ship with the compiler. Retain inexpensive
general proof rules that may become more useful as type information improves.
Use typed regression cases during development. Optimizations that consume
proofs follow the same evidence rules as other optimizations.
At major milestones, measure speed and generated size with the compiled
compiler compiling a fixed corpus of original compiler sources. Validate
and instantiate its output without installing further compiler generations.
Periodically compare full Maxima, FriCAS, ACL2 and Coalton compilations.

# Common Lisp semantics

ANSI Common Lisp is the authority for language semantics, not the current
implementation. Preserve defined ANSI behavior and its permitted extensions and
redefinitions. Do not turn accidental current behavior or private implementation
details into additional optimization contracts. Where ANSI leaves a result
unspecified, do not require a particular accidental choice; behavior with undefined
consequences need not be supported. In particular, optimizations may rely on the
standard definitions of COMMON-LISP functions: redefining or binding CL:EQL and
other standard functions where ANSI specifies undefined consequences need not be
supported or guarded.
Use standardized operation identity rather than package membership alone.
Apply the extension permissions specified for each operation; do not infer
permission solely from its implementation mechanism.
Fixed standard operators do not make user callbacks, permitted method extensions
or documented runtime hooks immutable. This does not relax
the redefinition and identity requirements ANSI actually imposes on ordinary
user functions, or the
contracts of explicit MIRICL extensions such as scheduling and debugging where
those contracts are actually specified. Private internal interfaces, object
representations and aliasing, nonstandard introspection, and helper-call structure
do not become public contracts merely because the current implementation exposes
them. Absence of explicit permission does not by itself require preserving such
details. Tests must follow this distinction rather than constrain optimizations to
incidental behavior.

A new bounded runtime algorithm need not reproduce its predecessor's internal
helper calls or exact polling inventory. Preserve actual operation-entry interrupt
handling, cooperative responsiveness at applicable loop boundaries, and specified
public scheduling and debugging guarantees. This does not make an existing
operation's required observable checkpoints removable merely because its ordinary
work is proved non-signaling. Structural validation of untrusted boundary inputs
remains mandatory.

Optimizations may use every compile-time and runtime consistency assumption
ANSI permits, including the applicable INLINE, same-file, recursive-call and
declaration rules. Do not impose stronger redefinition guarantees, add
redefinition guards ANSI does not require, or restrict proof propagation
categorically to local, sealed or inlined functions. Outside those ANSI
permissions, preserve the prevailing runtime definition. Honor NOTINLINE exactly
as ANSI specifies, including its required out-of-line calls. Reachability alone
does not establish an ANSI permission. Tests must not make undefined or
unspecified redefinition behavior an optimization constraint. Preserve
explicitly documented MIRICL extension contracts separately.

Consult the [Common Lisp HyperSpec](https://www.lispworks.com/documentation/HyperSpec/Front/index.htm)
when implementing Common Lisp functions. Check the relevant entries
for argument and return types, multiple values, copying and sharing,
side effects, and exceptional situations before implementing them.
Use those requirements to guide the implementation and regression tests.

# Emacs Lisp semantics

Treat the upstream GNU Emacs Lisp corpus and its tests as read-only
throughout the project. Compile, load and test the original sources.
Do not patch them in place, rewrite copies during the build or ship
modified versions. Fix compatibility and performance in our compiler,
runtime, editor or build tooling. Keep project-specific tests here,
outside the upstream checkout.

Target the latest stable GNU Emacs release for miriel's core Emacs Lisp.
Use the matching manual and tests when the online edition differs.
Consult the [GNU Emacs Lisp Reference Manual](https://www.gnu.org/software/emacs/manual/html_node/elisp/index.html)
before implementing or changing Emacs Lisp behavior in miriel. For `cl-lib`,
also consult the [GNU Emacs Common Lisp Extensions manual](https://www.gnu.org/software/emacs/manual/html_node/cl/index.html).
Check the relevant sections for syntax, binding and evaluation rules,
argument and return values, identity and sharing, side effects and
signaled errors. Use these requirements to guide implementation and
regression tests. Keep differences from ANSI Common Lisp in miriel.

Keep [lexical binding](https://www.gnu.org/software/emacs/manual/html_node/elisp/Selecting-Lisp-Dialect.html)
opt-in for files. Honor the `lexical-binding` declaration, use dynamic
binding for unmarked files and preserve the source dialect when evaluating
a selection. Mirror IELM in the Node.js REPL by starting in lexical mode.
Respect special variables in lexical code and the optional lexical
environment of `eval`. Test both binding modes.

When the manuals leave behavior unclear, check the corresponding GNU Emacs
source and tests and run a focused example with `emacs -Q --batch`. Record
the Emacs version and binding mode when reporting the result. Distinguish
observed behavior from documented guarantees.

# Input validation

Do not introduce arbitrary limits. If a fixed cutoff appears necessary,
explain the concrete reason, what happens at the cutoff and the alternatives,
then get the user's confirmation before adding it. Prefer processing the
full input with bounded memory and reporting genuine resource failures.

Treat user input as untrusted, including source forms, macroexpansion
results, public compiler IR, and serialized data. Validate structure,
types, bounds, and cycles at the boundaries before passing data to
unchecked internals, especially code compiled with safety level 0.
Type declarations and safety 0 are not substitutes for input validation.

Reject malformed input with useful Lisp conditions identifying the
offending input and the reason. It must not cause host/Wasm traps,
hangs from malformed structures, or corrupt subsequent compiler use.
Add regression coverage for malformed input and recovery after rejection.

Compiler proof metadata is a claim to validate, not authority to skip checks.
WasmGC types are canonical across modules; a matching layout or immutable flag
does not authenticate a proof. Bind runtime permissions to the actual validated
executable entry using runtime-owned identity or equivalent authority. Recheck
final code after rewriting and outlining, audit wrappers and arity copies, and
strip transient permissions during serialization unless loading reestablishes
their authority. Ordinary structural validation remains independent.

Check the physical WasmGC shape before reading an object header or using an
unchecked tag extractor. Include private arrays and other non-object GC values
in malformed-boundary checks; rejection must produce a useful Lisp condition
and leave the runtime usable.

# Performance

On shared development machines, preserve ample memory and CPU headroom for
interactive use. Check available memory and current resource use before
starting heavy work, accounting for aggregate usage and peak memory across
all agents and child Node, Wasm and browser processes. Size concurrent work
to the measured resource budget and cap resources where supported; do not
start additional workloads under resource pressure. Avoid duplicate full
builds and compiler bootstraps. Keep persistent REPLs and reuse compiled
payloads for fast iteration. Idle REPLs are not active workloads; do not
close them or reload reusable state merely to reduce process counts.

Default miricl's SBCL host builds, checks and persistent host REPLs to an
8 GiB dynamic space (--dynamic-space-size 8192), including in CI. Set
MIRICL_SBCL_DYNAMIC_SPACE_SIZE in MiB to override it locally. Continue to
size concurrent work against available memory. Use the runner and runtime
defaults for other CI process and heap limits.

Keep the complete default precompiled browser image within 1,474,560 raw bytes,
the capacity of a 3.5-inch high-density floppy disk. Count the embedded adapter
in that limit and track download compression separately. Preserve the
compiler-free image for lightweight scripting.

Cold-runtime sizes and standalone helper modules do not certify the default
precompiled compiler image budget. Measure matching complete artifacts including
the compiler payload; historical images and estimates remain explicitly labeled.
Compare compression with identical settings and report JavaScript adapter growth
separately from Wasm image growth.

Design optimization policy around compact browser deployment by default:
`(optimize (space 2) (speed 1))`. Give users local control over measured hot
paths, for example `(optimize (speed 3) (space 1))`. Make useful optimizations
available and effective at the default levels. Invest in compiler analysis,
shared lowering and cost modeling to make paths fit the default policy.
When SPACE exceeds SPEED,
favor shared helpers, conservative inlining and little code duplication. When
SPEED exceeds SPACE, allow larger inlining budgets, specialization and code
duplication where they plausibly reduce execution time. At equal priorities,
prefer changes improving both and resolve uncertain tradeoffs toward smaller
code. Keep sound optimizations that improve both size and speed available at
every policy level, including proof-based removal of checks, dead code and
redundant boxing.

Inlining growth follows the caller's policy, while preserving the callee's
semantic contracts. INLINE strongly encourages expansion within bounded work
and growth limits; NOTINLINE vetoes it. Estimate growth after simplification
and account for complete emitted modules, including imports, literals and
retained shared helpers, rather than relying only on source-form counts.
COMPILATION-SPEED independently controls analysis effort. SPEED and SPACE must
not implicitly lower SAFETY or DEBUG, change redefinition/visibility contracts,
or imply STRIP. The image budget applies to the default shipped image. Users
can deliberately trade space for speed in their programs.
Keep the shipped interpreter/compiler compact and annotate measured hot paths
selectively. This is the intended policy; distinguish it from heuristics that
do not yet implement these controls.

During the runtime migration, prioritize completing ports. Compare generated
code and performance with equivalent SBCL code; optimize further during a port
only when generated code is substantially slower. Describe enduring speed and
size tradeoffs in the relevant architecture section of `compiler.org` when
they explain a current design constraint. Keep affected functions, proposed
optimizations and measurements together in temporary experiment records so
later work can prioritize mechanisms benefiting many functions. Report results
to the user.

The long-term runtime direction is ordinary Common Lisp cross-compiled on the
bootstrap host by MIRICL, above a small native substrate for representation and platform
operations. Migrate measured runtime slices incrementally, preserving target
semantics and comparing emitted code with SBCL. Host macro expansion, type
relationships and object representations are not target contracts. Measure
raw image size and any compressed download size alongside performance. Host tooling must not
become a dependency of the shipped interpreter or application images.
Compile migrated runtime code as sealed modules with block compilation and
private helper inlining. Keep checked boundaries before SAFETY 0 internals.
The host compiler path is bootstrap tooling; development and application
compilation belong in the compiler running inside Wasm. Share compiler sources
and passes rather than building an independent host application compiler.
Retain the full Wasm bootstrap path: build the interpreter, run the compiler
interpreted inside it, then compile that compiler to native Wasm. This remains
a required benchmark of interpreter performance and correctness; do not replace
it with host compilation of the full compiler to bypass the interpreted stage.
Host cross-compilation remains useful for runtime kernels and fast iteration.
Use a matching host-cross-compiled image for routine local testing and
debugging, including application and browser checks. Rebuild that image
when runtime changes require it. Record the image's build mode in the
results. Reserve the full interpreted-then-native Wasm bootstrap for
release builds and explicit bootstrap validation.
Measure interpreted bootstrap separately from native compiler throughput.
Keep a persistent SBCL REPL for the host cross-compiler too. After loading
MIRICL, use MIRICL-CROSS:COMPILE-LAMBDA or COMPILE-MODULE to emit target code
directly, reload edited backend definitions, and compare the actual Wasm worker
with SBCL DISASSEMBLE on the equivalent CL. This loop needs no guest compiler
bootstrap or image rebuild. Supply target macro/load-time adapters explicitly;
an accepted host expansion is not evidence that its dependencies exist in Wasm.

In multi-agent work, the coordinator must launch and own persistent SBCL and
Wasm REPL tool processes. Workers must attach through shared clients and hand
off connection endpoints and loaded session state. Worker interruption or
restart must not terminate these REPLs; a shared mailbox or socket does not
detach a process's lifetime from its owning agent. Verify that a restarted
worker can reuse the existing sessions without rebuilding or reloading them.

In multi-agent optimization work, keep the coordinator on coordination and
workflow, with investigation/implementation, measurement and semantic-review
roles. For each iteration, initial workers gather evidence and write handoffs;
rotate every role to fresh context for independent verification before
implementation, review and validation. Use one source writer per area and an
explicit serial token for heavy workloads. Waiting roles can investigate future
questions without launching competing workloads.

Only the coordinator may create or restart agents. Workers must not spawn
sub-agents or delegate work to other agents. Keep the team bounded and retire
roles when their work is complete. Never repurpose a worker for a different
task. Start a fresh agent with a name that describes the new assignment and
give it a focused handoff. Resume an existing worker only to continue its
original assignment. Finish worker contexts at the end of each
optimization iteration and use fresh contexts for the next, without inherited
conversation history (fork_turns=none where available). Give replacement workers
concise task packets and evidence paths rather than the full accumulated
transcript: include the project instructions, current user overrides, source
ownership, session endpoints and loaded state, and workload-token ownership.

Check worker status when handing off work. A message to a completed worker does
not restart it; use a dispatch operation that starts a turn, such as
followup_task. Across conversation handoffs, verify advancing REPL heartbeats
and loaded-state markers before requests; a stale status file can still say
ready. Root-local process handles and ownership may not transfer. A client
timeout does not cancel server work, and readiness can lag a completed response:
wait by request identity rather than blindly resubmitting. The workload token
remains authoritative when status does not track a host-side operation.

For compiler and Lisp runtime experiments, prefer a persistent Wasm REPL with
the source compiler over rebuilding images for each edit. Start the ordinary
cold compiler image with `node scripts/repl.mjs miricl-cold.wasm --directory .`, set
`miricl-compiler:*compile-evaluations*` to NIL and
`miricl-compiler::*compiler-state*` to `:interpreted`, then LOAD the affected
compiler source (for example, `/wasm-compiler.lisp`). Explicit COMPILE-NATIVE
still emits and instantiates Wasm without bootstrapping the compiler. Reload
edited definitions, inspect their generated code and run warmed small benchmarks
in the same session. For optimized code whose DEBUG policy omits a listing,
use `miricl-compiler::disassemble-native` on the emitted bytes and actual
function index rather than changing the optimization policy to inspect it.
Precompiled compiler modules can retain sealed internal function bindings, so
redefining one global function there may not update its callers. Use the source
compiler for this loop. Runtime WAT/import changes require rebuilding a matching
cold image, and representation/bootstrap changes may require a fresh session.
The source compiler itself uses live Lisp definitions. Tests that temporarily
replace primitives used by the compiler must run against the sealed native
image, or isolate their planner queries: replacing those dependencies can also
break the source compiler during the test. Preserve the redefinition regression;
do not weaken it to accommodate the REPL workflow.
When rebuilding runtime code in a persistent host REPL, clear the matching
image cache explicitly: `*interpreter-wasm*` / `*interpreter-wasm-compact*`,
`*interpreter-only-wasm*`, or `*interpreter-native-compiler-wasm*` in MIRICL.
The native image cache keys its compiler payload, so reloading a runtime WAT
generator alone does not invalidate it. Keep the compiled payload to avoid
repeating compiler bootstrap for runtime-only changes.
When a source file also defines record layouts or registration tables, reload
the affected definitions while preserving the target's existing private symbol
identities. Successful small emissions do not establish that linker and
bootstrap registrations were reloaded consistently; check those paths in a
fresh compiled image before changing their tests.

Host backend reloads do not refresh packed guest compiler sources. Refresh
their source, symbol and code tables coherently; use a fresh host when removed
layouts or registrations could survive a reload. Transfer private symbols
between sessions with the current namespace-aware codec, not printed names.
Verify restored identities against the destination runtime. Retain matching
native bytes and literal graphs together for reuse in runtime-only iterations.

Send host REPL requests as files LOADed inside HANDLER-CASE, so reader errors
(including unknown package nicknames) are caught rather than terminating SBCL.
Preserve baseline callable objects and matching emitted bytes before reloading
definitions. Existing native workers do not change with a backend reload, and
recompiling a baseline may require runtime imports absent from its old image.

Verify the actual installed entry, module and reachable hot helpers when
claiming native performance. Re-emitting an equivalent expression or checking
COMPILED-FUNCTION-P alone is insufficient. An interpreted compiler frontend can
emit native workers; native drivers and methods do not establish that generated
effective methods or fallback helpers are native.

Confirm promising changes with the precompiled compiler before relying on
them. Measure native compiler performance separately from interpreted
compilation.

For JIT measurements, warm every candidate and representative branch before
collecting samples. A shared benchmark dispatcher can make candidates compete
for the same inlining budget; use equivalent separate drivers when that would
distort the comparison. Alternating sample order alone does not remove warmup
or feedback bias. Inspect generated code or JIT traces when tiny-case results
contradict the emitted operations.

Compare equivalent sources and policies, retain complete driver timings, and
report loop floors separately. Matched unrolled drivers and overhead subtraction
are diagnostic; neither replaces the original success criterion. Calibrate
sample duration against clock resolution and retain raw ticks, iterations,
results and sample variation. Keep builds, compression and profiling out of
retained timing windows. Measure cache misses, alternating working sets and
ordinary fallback paths as well as favorable hits; a small hit gain does not
justify a large common-path regression. Structural simplification is not evidence
of a speedup without measurement.

Choose small diagnostic cases that exercise the operation or workload
under study. A convenient numeric example does not establish that
integer-specialized generic dispatch is common. Distinguish nominal type
declarations from actual dispatch classes, and measure genuine guard hits as
well as subclass misses. Match native helper coverage, helper sealing domains
and policies between candidates, not just the outer drivers.

Keep the feedback loop small while prototyping optimizations. Start with
the actual code and disassembly. Use existing workload statistics when useful.
Reproduce the gap with a small representative case and iterate on one
generic mechanism in persistent sessions. Run focused semantic checks
throughout. Preserve the original workload and its success criterion.

Reserve expensive checks for major milestones. Integrate promising
prototypes provisionally so they can share one checkpoint. Keep changes
separable so their effects can be measured and individual optimizations
removed. Compare matched precompiled builds and complete image sizes.
Rerun the original unscaled workloads. A diagnostic gain does not establish
an improvement to the original workload. Use large remaining gaps to
investigate calling conventions, representation and lowering costs.
Use the application corpus, cl-bench and the Clojure benchmarks for
periodic project-wide regression checks.

Optimize broadly useful common paths. Disclose slower paths and judge their
importance using representative measurements. Avoid narrow specializations
aimed solely at erasing a synthetic regression. Rerun the relevant cases
on the final implementation before attributing earlier measurements to it.
Report broader validation deferred to CI as pending. Cold image size and
focused native executions alone cannot establish full compiler validation.

Caches over mutable state must distinguish a location from its current value.
Account for replacement of backing tables or roots, including initialization
before image restoration. Shallow copying a literal container does not freeze
its elements or establish ownership for every constructor path. Preserve quoted
data, sharing and serialization semantics when considering cached references.

Keep dispatch selection and invocation in a valid interval. After callbacks or
polls, recheck the actual owner, backing roots, epochs and applicable hooks
before committing. A failed check must return to live dispatch, including a
replacement custom discriminator, rather than continuing through an earlier
default branch. Prefer runtime-owned selection to unauthenticated stored
targets or caller-supplied skip masks.

Reuse an existing native application bundle for runtime-only experiments.
Rebuild the application after measured changes justify it.

Keep compiler optimizations generic: derive them from Common Lisp
semantics, types, values, and control/data flow. Libraries and
applications, including Game of Life, Maxima and FriCAS are benchmarks
rather than compiler special cases.

Do not game benchmarks. Target costs shared by ordinary programs at the
default compiler levels. Measure the original workload alongside independent
cases that vary inputs, control flow and observable effects while exercising
the mechanism being optimized. Report gains from eliminating or replacing
work separately from gains in performing that work.

Share optimization decisions across direct compilation, files and
bundles. The same facts and policy should yield the same decisions.
Whole-program analysis can enable additional optimizations when it
establishes more facts. Evaluate speed, size and compilation cost
across the entire implementation, including shared runtime support.

For general improvements to basic language operations such as slot access,
generic dispatch and ordinary function calls, focused measurements and
semantic tests suffice. No application examples, corpus runs, site counts
or application rates are required. This applies even when implementing
the general operation is complex.

Require application evidence when a specialization depends on a narrow
pattern of types, values or control flow whose usefulness is uncertain.
For example, loops are common, but a particular unboxing strategy sped
up benchmark loops without benefiting the applications we measured.
Check whether ordinary programs meet the strategy's preconditions and
benefit when it applies. Reject changes tailored to a benchmark, such
as the Ironclad optimizations that produced gains only in that suite.

For these specializations, verify at major checkpoints which passes ran
on fresh application code and which build paths the instrumentation covered.
Check representative accepted and declined decisions, reusing existing
tests where possible. Before using a zero to justify removal,
confirm that the pass could apply and the report captured its outcomes.
A missing denominator, disabled pass, cached input or incomplete
collection cannot establish zero uses.

Retain such specializations only when the application corpus shows gains
in execution speed, compilation time or generated size that justify the
added complexity and cost in the default image. Identify the applications
and code paths that benefit.
Report regressions as well as gains. Evaluate the number of applications
that benefit, the number of sites optimized and the application rate
(applied decisions divided by candidates considered). Report both counts
with the rate. A high rate on a handful of candidates can have little
impact, and a rare site can dominate execution. Separate retries and
provisional plans from retained transformations. Leave the rate unknown
when the candidate count is missing.

Compiler bootstrap, typed fixtures and standalone benchmarks can guide
investigation and expose regressions. Alone they do not establish an
application benefit.

Prefer direct Wasm implementations for performance-critical functions,
especially frequently used primitives and allocation or traversal
loops. Follow the project's Common Lisp WAT integration style for direct
Wasm implementations. Compile less frequently used functions to native
Wasm too. Infrequent use alone does not justify interpretation.

# Testing

Prefer the project's upstream test suite for each port. Check upstream
coverage before adding a local test. When an upstream test already covers
the behavior, run that test in the relevant modes instead of duplicating
it locally. Keep local tests focused on gaps and project-specific contracts
such as host integration, image restoration and error recovery. Remove
redundant local cases when the upstream suite takes over their coverage.

Before declaring changes ready for CI, run `node tests/compiler-report.mjs`
from the repository root and confirm it passes. Keep the optimization
catalog in sync with raw counters, decisions and coverage in the compiler.

Keep ANSI tests as the language conformance suite in both interpreter and
compiler modes. Preserve application-specific tests. Keep the additional
local core suite small and focused on contracts ANSI does not already cover;
check existing ANSI coverage before adding or recovering a test.

Core coverage has three categories:

- Basic soundness: validation of untrusted compiler inputs, public IR and
  serialized data; useful conditions and recovery after rejection; sound
  optimization proofs, mutation/redefinition contracts, and current-format
  serialization round trips.
- Implementation-specific behavior: green threads, scheduling, synchronization,
  interruption and cleanup; Wasm and host adapter integration; virtual,
  mounted and development filesystems; platform boundaries and error recovery.
- Compiler optimization capabilities: general observable assumptions such as
  deep tail calls without stack exhaustion, preservation of values and effects,
  and safe inlining and retained recursive frames. Prefer behavioral checks
  over MIRICL-specific IR layouts, opcode/import/local inventories, exact
  instruction counts or timing thresholds.

WASI cannot load generated code at runtime and is exempt from all compiler
optimization tests, including TCO requirements. Keep applicable WASI runtime
and implementation tests separate from compiler optimization checks.

Use matching compiler, runtime and adapter artifacts. Local core checks run
against existing builds; rebuild explicitly when needed rather than making
every test command repeat compiler bootstrap. Use the persistent source
compiler loop for focused diagnosis and confirm changes in the matching
precompiled image. Keep running relevant tests and fix failures without
weakening their behavioral requirements; distinguish stale artifacts and
test setup mistakes from implementation defects.

In REPL save/restore tests, keep host callbacks and other unsaveable host values
out of retained REPL history. Warm the intended state immediately before the
observation or save, without intervening helpers that invalidate it. Diagnose
harness and history-retention failures before changing runtime contracts.

Callback and invalidation fixtures must establish that the intended transition
actually occurred. Check that the hook fired and the required lazy state still
exists immediately before the observation; setup or class lookup can eagerly
consume it. Distinguish a callback that never ran from a stale-dispatch defect.

Maintain reusable compiler/runtime benchmark programs and their minimal runner
in benchmarks/. Prefer extending the shared corpus over duplicating harnesses.
Keep Lisp benchmark programs in Lisp source files, compare equivalent inputs
and policies, and verify actual retained calls when measuring out-of-line call
performance. Keep input construction outside traversal/application timings
unless construction is the operation being measured. Record compilation modes,
inlining settings, complete results, raw samples and artifact/source provenance.
Small diagnostic cases complement the original workloads and application
benchmarks; performance measurements are not semantic proofs or conformance
thresholds. Keep one-off scripts, generated artifacts and per-run measurements
in temporary or ignored build directories. Report complete raw image sizes,
actual compressed downloads and JavaScript adapter growth separately.

# Documentation

Keep measured image, dependency and download sizes, compression ratios
and other per-build results out of hand-written documentation throughout
the repository. Link to the generated report or give the command that
measures the current build. Document stable budgets and format limits
where they are part of the contract.

Spell the project names `miricl`, `miriclj`, `miriel` and `mirimacs` in
lowercase. At the start of a sentence, `Miricl`, `Miriclj`, `Miriel` and
`Mirimacs` are also fine. Preserve the exact case of code identifiers and
quoted output.

In application READMEs and examples, assume the `miricl`, `miriclj` and `miriel`
launchers are on `PATH`. Invoke them directly by name without a shell
prefix. Support Windows PowerShell as well as Unix shells when showing
platform-specific file operations.

Prefer Org files (`.org`) over Markdown for project documentation, plans,
and successor prompts.

## Maintaining `compiler.org`

Keep `compiler.org` a concise, present-tense guide to the compiler's
architecture, interfaces, representations, algorithms, input validation,
semantic contracts and limits.

Before editing, read the surrounding section and relevant source comments.
If the guide already explains the design accurately, leave it unchanged.
Adding another operation covered by an existing rule needs no new entry.

Give each mechanism one home, organized by compilation stage and scope
(for example, whole-program or local optimization). When the design changes,
rewrite the existing explanation. Merge related cases and remove superseded
text. Explain the common rule, when it applies, what it preserves and when
it falls back. Cross-reference that rule elsewhere. Do not append a paragraph
per change, helper or fast path.

Keep implementation details such as opcode sequences, guard order and helper
interactions in comments beside the code. Fix missing or stale comments there.
Keep development history, plans, measurements, test and coverage reports,
application validation status and handoffs out of the guide. Report results
to the user and keep per-run evidence in temporary or ignored directories.

Before finishing, reread each affected section without the diff. Cut repetition
and check that a reader unfamiliar with the change can understand the design,
its safety requirements and its limits.

# Style

Test intended behavior and success criteria, not incidental details of the
current implementation or environment. Avoid fixed counts, exact inventories,
ordering, sizes or cosmetic values unless they are part of the contract being
tested. Check that required results are present and correct, allow unrelated
additions, and derive expectations from the actual inputs or configuration
where possible. For example, a test suite should verify that all discovered
tests succeed rather than require a hardcoded number of tests. Keep relevant
checks consistent with changes so stale assumptions do not waste CI runs.

Wasm supports a Lisp-style syntax, the intention is to integrate Wasm
modules into the Common Lisp source code using reader macros, regular
macros and hand over compilation and some optimizations to the
wasmtime library.

The Wasmtime runtime also serves for running tests, the REPL by
default. The main target is the browser. Use only stable WASM and WASI
features; do not rely on experimental proposals or features requiring
experimental runtime flags. Advanced, stable WASM features such as
WasmGC should be used where applicable.

Explicit exception: native WASM stack switching is permitted for green
threads. Its experimental runtime flag and the current lack of ARM
support in the WASI adapter are accepted for now. This exception does
not permit other unstable WASM or WASI features.

# Other

Do not use Python or introduce Python dependencies. Use the project's
Common Lisp and JavaScript/Node.js tooling for implementation, tests, and
benchmarking.

Cloning repositories into clean checkouts is generally allowed without
asking, including clones needed for a requested submodule addition.
Use the requested remote and keep checkouts inside this workspace;
do not reuse repositories from other projects unless the user
explicitly asks.

Do not search, browse, or inspect folders unrelated to the project
you are working on without explicit permission. This applies to all
files and folders, not just Git repositories, including the user's
home directory and other projects. Limit file discovery to the active
project workspace and temporary directories created for the current
task, unless the user authorizes another specific location.

Exclude submodule contents from repository-wide searches and file discovery
by default. Some submodules are large enough that scanning them disrupts
interactive use of the shared disk. Prefer explicit project files or
directories. For a broad search of tracked project sources, use
`git grep --no-recurse-submodules`. When a task needs a submodule, restrict
the search to the relevant paths within that submodule.

Other remote Git operations, including push, pull, fetch, and submodule
updates that access a remote, require the user's explicit approval.

Except for creating a clean clone, local Git operations that change
repository state require the user's explicit approval for the specific
action. This includes staging,
commits, amends, rebases, merges, cherry-picks, resets, restores,
branch changes, and worktree changes. Read-only local inspection is
allowed. Requests to implement, integrate, publish, or deploy work do
not imply Git approval.

When you're told to keep working, don't stop at arbitrary points: keep
working indefinitely as long there are any parts of the task
remaining.
