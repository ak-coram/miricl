// Assemble the independent scope linters with their dependencies. The main
// source adapter verifies the same files against the pinned checkout.
export function analysisSources({read, section, local}) {
  const [utils, config, namespace, analysis] = local('analysis').split(/\n(?=\(ns )/);
  if (!analysis?.includes(';; Pinned rules')) throw Error('Review analysis source boundaries.');
  const helpers = read('utils'), options = read('config'), ns = read('namespace');
  const rules = read('linters'), analyzer = read('analyzer');
  // Some findings live in the middle of analyzer passes with JVM or
  // project-wide dependencies. Import just the complete test/report form
  // in its enclosing definition. The editor already traversed the children.
  let adapter = analysis;
  function localRule(marker, first, next, start, end) {
    const body = section(analyzer, first, next);
    const form = section(body, start, end);
    if (!adapter.includes(marker)) throw Error('Missing local analysis marker ' + marker);
    adapter = adapter.replace(marker, () => form);
  }
  localRule(';; Parameter check', '(defn extract-bindings', '(defn analyze-in-ns ',
    '                 (when (and (contains? @fn-dupes sym)', '                 (swap! fn-dupes conj sym)');
  localRule(';; Quoted test', '(defn analyze-case ', '(defn init-tag',
    '              (let [t (:tag dupe)]', '              (when (symbol? (:value dupe))');
  localRule(';; Duplicate test', '(defn analyze-case ', '(defn init-tag',
    '                (when (seen-local s-dupe)', '                (when (seq more)');
  localRule(';; If argument count', '(defn analyze-if\n', '(defn analyze-if-not',
    '    (when-let [[expr msg linter]', '    (let [[condition & clauses] args');
  localRule(';; Missing body', '(defn analyze-when ', '(defn analyze-clojure-string-replace ',
    '      (findings/reg-finding!', '      (analyze-children (in-branch-ctx');
  localRule(';; Missing clause', '(defn analyze-try ', '(defn- method-arities-by-name ',
    '          (when-not has-catch-or-finally?', '          analyzed))');
  localRule(';; Let check', '(defn analyze-like-let', '(defn analyze-let ',
    '    (when (and current-let', '    (when bv-node');
  localRule(';; Do check', '(defn analyze-do ', '(defn lint-two-forms-binding-vector!',
    '  (let [parent-call (second callstack)', '  (analyze-children ctx');
  localRule(';; Recur check', '(defn analyze-recur ', '(defn analyze-letfn ',
    '  (let [filename (:filename ctx)', '  (analyze-children ctx');
  return [
    ['analysis/utils', utils
      + section(helpers, '(defn linter-disabled? ', '(defn ns-lang')
      + section(helpers, '(defmacro one-of ', '(defn ctx-with-bindings ')
      + section(helpers, '(defn- reduce-map', '(defn assoc-new')
      + section(helpers, "(defn some'\n", '(defn resolve-ns ')
      + section(helpers, '(defn export-ns-sym ', '(def ^:dynamic *ctx*')],
    ['analysis/config', config
      + section(options, '(defn skip?\n', '(defn lint-as [')
      + section(options, '(defn unused-namespace-excluded-config ', '(defn unresolved-namespace-excluded-config ')
      + section(options, '(defn unused-private-var-excluded ', '(defn refer-excluded? ')
      + section(options, '(defn unused-binding-excluded-config ', '(defn used-underscored-binding-excluded-config ')],
    ['analysis/namespace', namespace
      + section(ns, '(defn lint-duplicate-requires!', '(defn lint-unsorted-required-namespaces!')
      + section(ns, '(defn list-namespaces ', '(defn reg-used-import!')],
    ['analysis', adapter.replace(';; Pinned rules', () =>
      section(rules, '(defn reg-unused-namespaces!', '(defn reg-refer-alls!')
      + section(rules, '(defn lint-unused-bindings!', '(defn lint-keyword-bindings!')
      + section(rules, '(defn lint-unused-private-vars!', '(defn lint-unresolved-symbols!')
      + section(rules, '(defn reg-private-call!', '(defn reg-redundant-fn-wrapper!')
      + section(rules, '(defn lint-unused-imports!', '(defn lint-unresolved-namespaces!')
      + section(rules, '(defn lint-single-operand-comparison', '(defn lint-redundant-nested-call')
      + section(read('analyzer/namespace'), '(defn- lint-duplicate-refers! ', '(defn analyze-libspec')
      + section(analyzer, '(defn lint-even-forms-bindings! ', '(defn analyze-like-let')
      + section(analyzer, '(defn lint-two-forms-binding-vector! ', '(defn nil-literal-condition?')
      + section(analyzer, '(defn first-callstack-elt-ignoring-macros', '(defn analyze-recur ')
      + section(analyzer, '(defn- lint-unused-value ', "#_(requiring-resolve 'clojure.set/union)")
      + section(analyzer, '(defn lint-map-call! ', '(defn analyze-binding-call ')
      + section(analyzer, '(defn lint-symbol-call! ', '(def default-cfg-in-tag ')
      + section(analyzer, '(defn extract-arity-info ', '(defn analyze-defn\n'))],
  ];
}
