// Adapt only the mounted copies of the pinned JVM core.async sources.
// Require unique anchors so a submodule update cannot silently skip a port.
import {readFile} from 'node:fs/promises';

const local = file => readFile(new URL('./ports/' + file + '.clj', import.meta.url), 'utf8');
const upstream = file => readFile(new URL('../vendor/core.async/src/main/clojure/clojure/core/' +
  file + '.clj', import.meta.url), 'utf8');

async function port(file) {
  let text = await upstream(file);
  function anchor(token) {
    const start = text.indexOf(token);
    if (start < 0 || text.lastIndexOf(token) !== start)
      throw new Error('Review the core.async port of ' + file + ' at ' + token);
    return start;
  }
  function splice(first, next, replacement = '') {
    const start = anchor(first), end = next ? anchor(next) : text.length;
    if (end < start) throw new Error('Unexpected source order in ' + file);
    text = text.slice(0, start) + replacement + '\n' + text.slice(end);
  }
  function replace(token, replacement, count = 1) {
    if (text.split(token).length !== count + 1)
      throw new Error('Review the core.async port of ' + file + ' at ' + token);
    text = text.replaceAll(token, () => replacement);
  }

  switch (file) {
    case 'async/impl/buffers':
      splice('  (:import', '(deftype FixedBuffer', ')\n' + await local('buffers'));
      splice('(defn datafy-buffer', null);
      replace('^LinkedList buf', '^:unsynchronized-mutable buf', 3);
      replace('(LinkedList.)', '#queue []', 3);
      replace('(.size buf)', '(count buf)', 6);
      replace('(.removeLast buf)', '(dequeue! buf)', 3);
      replace('(.addFirst buf itm)', '(enqueue! buf itm)', 3);
      replace('\n  Counted\n', '\n  clojure.lang.Counted\n', 4);
      break;
    case 'async/impl/channels':
      splice('  (:require', '(defn box', await local('channels-ns'));
      replace('reify IDeref', 'reify clojure.lang.IDeref');
      splice('(defprotocol MMC', '(defn appm');
      splice('(ManyToManyChannel.', '(let [add!', '(make-channel buf');
      splice('(deftype ManyToManyChannel', '(defn- handle', await local('channels'));
      splice('(extend-protocol', null);
      break;
    case 'async':
      // Restore the namespace for subsequent application sources and the REPL.
      splice(';;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; deprecated', null, '(ns user)');
      splice('(defmacro defblockingop', '(defblockingop <!!');
      splice('(ns clojure.core.async', '(defn fn-handler', await local('async'));
      splice('(defn <!\n', '(defn take!');
      splice('(defn >!\n', '(def ^:private nop');
      splice('(defonce ^:private ^AtomicLong', '(defn- alt-flag');
      replace('(.incrementAndGet id-gen)', '(swap! id-gen inc)');
      replace('     Lock\n', '     mutex/Lock\n', 3);
      replace('(unchecked-inc i)', '(inc i)');
      splice('(defn alts!\n', '(defn do-alt [');
      splice('(defn ioc-alts!', '(defn offer!');
      splice('(defmacro go\n', '(defn thread-call');
      splice('(defmacro go-loop', '(defmacro go-loop', await local('go'));
      replace('(Arrays/copyOf rets cnt)', '(aclone rets)');
      break;
  }
  return text;
}

export async function coreAsyncSources() {
  const sources = new Map();
  for (const name of ['protocols', 'buffers', 'mutex', 'dispatch', 'channels', 'timers']) {
    const file = 'async/impl/' + name;
    sources.set('/clojure/core/' + file + '.clj',
      ['mutex', 'dispatch', 'timers'].includes(name) ? await local(name) : await port(file));
  }
  sources.set('/clojure/core/async.clj', await port('async'));
  return sources;
}
