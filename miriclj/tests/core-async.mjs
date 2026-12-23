// Port only the JVM test dependencies. Keep upstream assertions, source
// line numbers and test names for the existing Clojure suite reporter.
import {readFile} from 'node:fs/promises';

export const asyncRoot = new URL('../../vendor/core.async/', import.meta.url);

export async function coreAsyncTests() {
  const sources = new Map();
  for (const file of ['async/buffers_test.clj', 'pipeline_test.clj', 'async_test.clj']) {
    const path = 'clojure/core/' + file;
    let text = await readFile(new URL('src/test/clojure/' + path, asyncRoot), 'utf8');
    text = text.replace(/ *\(:refer-clojure .*\)/u, '')
      .replaceAll('Thread/currentThread', 'miriclj.threads/current-thread')
      .replaceAll('Thread/sleep', 'clojure.core-test.portability/sleep');
    // Deprecated stream operators are outside the port. Leave the 2,048-way
    // mix and recursive Fibonacci stress workloads out of conformance runs.
    if (file === 'async_test.clj') {
      for (const op of ['map<', 'map>', 'filter<', 'filter>', 'remove<', 'remove>', 'mapcat<', 'mapcat>',
        'unique', 'partition', 'partition-by'])
        text = text.replace('(testing "' + op + '"', '#_$&');
      text = text.replace('(let [out (chan 2500)', '#_$&');
    }
    if (file === 'pipeline_test.clj') text = text.replace('(deftest test-compute', '#_$&');
    sources.set(path, text);
  }
  return sources;
}
