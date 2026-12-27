import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

export async function checkCountedResults(image) {
  const vm = await loadMiricl(await readFile(image));
  const evaluate = source => vm.evaluate(source, {eof: true}).output;
  const section = (id, content) => [id, content.length, ...content];
  const localGet = index => [0x20, index, 0xfb, 0x1a, 0xfb, 0x17, 0x6d];
  const content = bytes => [bytes.length + 1, 0, ...bytes];
  const foreign = new WebAssembly.Instance(new WebAssembly.Module(Uint8Array.from([
    0, 97, 115, 109, 1, 0, 0, 0,
    // The two canonical eqref storage types differ in element mutability.
    ...section(1, [4, 0x5e, 0x6d, 0, 0x5e, 0x6d, 1,
      0x60, 1, 0x6f, 1, 0x6f, 0x60, 0, 1, 0x6f]),
    ...section(3, [3, 2, 3, 3]),
    ...section(7, [3, 4, 109, 97, 107, 101, 0, 0,
       5, 115, 104, 111, 114, 116, 0, 1, 7, 112, 114, 105, 118, 97, 116, 101, 0, 2]),
    ...section(10, [3,
      ...content([0xd0, 0x6d, 0xd0, 0x6d, ...localGet(0),
        0xd0, 0x6d, 0xd0, 0x6d, 0xd0, 0x6d, 0xd0, 0x6d,
        0xfb, 8, 0, 7, 0xfb, 0x1b, 0x0b]),
      ...content([0x41, 0, 0xfb, 7, 0, 0xfb, 0x1b, 0x0b]),
      ...content([0x41, 0, 0xfb, 7, 1, 0xfb, 0x1b, 0x0b])]),
  ]))).exports;

  const project = vm.vm['native-captured-result-ref'];
  const materialize = vm.vm['native-captured-extra-list'];
  const return8 = vm.vm['native-return-counted8'];
  const token = vm.javascript.makeText('result carrier reference');
  const ordinary = foreign.make(token);
  const malformedSlot = foreign.make(foreign.private());
  const reject = (...operations) => {
    for (const operation of operations) assert.throws(() => {
      try {operation();}
      catch (cause) {
        assert.ok(cause instanceof WebAssembly.Exception, 'Malformed ingress signaled a Lisp condition');
        throw vm.failure(cause);
      }
    }, error => error.code > 0 && error.message.length > 0);
    assert.equal(evaluate('(+ 41 1)'), '42\n');
    assert.equal(project(ordinary, 3, 4), token);
  };

  const cons = vm.vm['native-cons'];
  const list = items => items.reduceRight((tail, item) => cons(item, tail), null);
  const object = expression => {
    const saved = vm.javascript.callback;
    let closure;
    vm.javascript.callback = function (value) {closure = value; return saved.call(this, value);};
    try {evaluate(`(js:callback (lambda () ${expression})) (values)`);}
    finally {vm.javascript.callback = saved;}
    assert.ok(closure);
    return vm.vm['native-call0'](closure);
  };

  try {
    const ieeeCapture = vm.vm['native-ieee-captured'];
    const emptyResult = object('(lambda () (values))');
    const nilResult = object('(lambda () (values nil))');
    const fixedWorker = object('(lambda (left right) (values left nil right))');
    // Both control transports check mode, context, thunks and binding
    // spines, including ignored slots and nested option lists.
    const control = vm.vm['native-control'], signal = vm.vm['native-restart-signal'];
    const environment = vm.vm['native-environment'], hidden = foreign.private();
    for (const flag of [0, 8]) {
      reject(() => control(environment(), flag + 16, nilResult, null, null),
        () => signal(environment(), flag + 4, list([token]), null),
        () => control(hidden, flag, nilResult, null, null),
        () => control(environment(), flag, hidden, null, null),
        () => control(environment(), flag, nilResult, null, hidden),
        () => control(environment(), flag + 1, nilResult, list([nilResult]), null),
        () => control(environment(), flag + 4, nilResult, list([null, nilResult, list([null, hidden])]), null),
        () => signal(environment(), flag, list([token]), cons(null, hidden)));
    }
    assert.deepEqual(vm.javascript.list(control(environment(), 0, nilResult, null, null), x => x), [null]);
    assert.equal(control(environment(), 8, emptyResult, null, null), null);
    assert.equal(signal(environment(), 8, list([token]), null), null);
    const fixedOperands = [fixedWorker, token, 3, null, null];
    for (const fixedCapture of [vm.vm['native-fixed-call-captured'], ieeeCapture]) {
      assert.deepEqual(fixedCapture(emptyResult, null, null, null, null, 0), [null, null, null, null, 0]);
      assert.deepEqual(fixedCapture(nilResult, null, null, null, null, 0), [null, null, null, null, 1]);
      for (const invalid of [{}, foreign.private()]) {
        for (let index = 0; index < fixedOperands.length; ++index) {
          const operands = fixedOperands.slice();
          operands[index] = invalid;
          reject(() => fixedCapture(...operands, 2));
        }
      }
      for (const arity of [-1, 5, 8]) reject(() => fixedCapture(...fixedOperands, arity));
      assert.deepEqual(fixedCapture(...fixedOperands, 2), [token, null, 3, null, 3]);
    }
    // Supplied, ignored and padding slots all cross the same raw boundary.
    const compactCall = vm.vm['native-compact-call'];
    const compactCapture = vm.vm['native-compact-call-captured'];
    const compactTail = vm.vm['native-compact-tail'];
    const values = object("#'values");
    for (const count of [0, 1, 2, 3]) {
      for (let i = count; i < 4; i++)
        reject(() => ieeeCapture(values, ...Array(4).fill(null).with(i, token), count));
    }
    const firstOfFive = object("(miricl-compiler:compile-native '(lambda (a b c d e) (declare (ignore b c d e)) a))");
    const slots = [token, null, 3, null, token, null, null, null];
    for (const [call, flags] of [[compactCall, 5], [compactCall, 37], [compactCapture, 5], [compactTail, 5]]) {
      reject(() => call(token, ...slots, flags));
      for (const invalid of [{}, foreign.private()]) {
        reject(() => call(invalid, ...slots, flags));
        for (const index of [0, 4, 5, 7])
          reject(() => call(firstOfFive, ...slots.with(index, invalid), flags));
      }
    }
    for (const bad of [-1, 4, 9, 36, 41, 69]) reject(() => compactCall(values, ...slots, bad));
    for (const call of [compactCapture, compactTail])
      for (const bad of [-1, 4, 9, 37, 69]) reject(() => call(values, ...slots, bad));
    assert.deepEqual(vm.javascript.list(compactCall(values, ...slots, 5), x => x), slots.slice(0, 5));
    assert.equal(compactCall(values, ...slots, 37), token);
    for (const arity of [5, 8])
      assert.deepEqual(vm.javascript.list(compactTail(object("#'list"), ...slots, arity), x => x),
        slots.slice(0, arity));
    const captured = compactCapture(values, ...slots, 5);
    assert.deepEqual(captured.slice(0, 3), [token, null, 3]);
    assert.equal(captured[4], 5);
    assert.equal(project(captured[3], 4, captured[4]), token);
    // Reject malformed packets at construction. VALUES then exposes the
    // exact supplied count and order through both ordinary call paths.
    const prepare = vm.vm['native-prepare32'];
    const preparedCall = vm.vm['native-prepared-call'];
    const preparedCapture = vm.vm['native-prepared-captured'];
    for (const [width, build] of [[16, vm.vm['native-args16']], [32, vm.vm['native-args32']], [32, prepare]]) {
      const minimum = width / 2 + 1, empty = Array(width).fill(null);
      for (const bad of [-0x80000000, -1, minimum - 1, width + 1, 0x7fffffff])
        reject(() => build(bad, ...empty));
      for (const index of [minimum, width - 1])
        reject(() => build(minimum, ...empty.with(index, token)));
      for (const count of [minimum, width]) {
        const supplied = Array.from({length: count}, (_, i) => i).with(1, null).with(-1, token);
        const args = [...supplied, ...Array(width - count).fill(null)];
        for (const invalid of [{}, foreign.private()])
          for (const index of [0, count - 1])
            reject(() => build(count, ...args.with(index, invalid)));
        const fresh = () => build(count, ...args);
        const full = build === prepare ? preparedCall(values, fresh(), 0) : vm.vm['native-call'](null, values, fresh());
        const listed = vm.javascript.list(full, x => x);
        const result = build === prepare ? preparedCapture(values, fresh()) : vm.vm['native-call-captured'](null, values, fresh());
        assert.equal(listed.length, count);
        assert.equal(result[4], count);
        supplied.forEach((value, i) => {
          assert.equal(listed[i], value);
          assert.equal(i < 3 ? result[i] : project(result[3], i, count), value);
        });
        if (build === prepare) {
          // A key names one pending packet. A new preparation replaces it,
          // and even a rejected invocation consumes it.
          const previous = fresh(), current = fresh();
          assert.deepEqual(vm.javascript.list(preparedCall(values, current, 4), x => x), supplied);
          reject(() => preparedCapture(values, current));
          reject(() => preparedCall(values, previous, 0));
          // Even a failed replacement invalidates the old key. Try it
          // before the recovery evaluation can prepare another packet.
          for (const malformed of [
            () => prepare(minimum - 1, ...empty),
            () => prepare(count, ...args.with(count >> 1, foreign.private())),
          ]) {
            const stale = fresh();
            reject(malformed, () => preparedCapture(values, stale));
          }
          for (const flags of [-1, 3, 7]) {
            const key = fresh();
            reject(() => preparedCall(values, key, flags), () => preparedCall(values, key, 0));
          }
          for (const flags of [1, 2, 5, 6]) assert.equal(preparedCall(values, fresh(), flags), supplied[0]);
        }
      }
    }
    assert.equal(evaluate(`(progn
      (defgeneric counted-results-fixture (left right))
      (defmethod counted-results-fixture ((left integer) right) (values right nil left))
      (let ((project (miricl-compiler:compile-native
                       '(lambda (target left right)
                          (multiple-value-bind (a b c d) (funcall target left right)
                            (list a b c d))))))
        (funcall project #'counted-results-fixture 9 :primary)))`),
      '(:PRIMARY NIL 9 NIL)\n');
    assert.equal(evaluate(`(progn
      (defgeneric counted-results-eql (object))
      (defmethod counted-results-eql ((object (eql :point))) (values :point nil :third))
      (defmethod counted-results-eql (object) (values :ordinary object))
      (let ((project (miricl-compiler:compile-native
                       '(lambda (target key)
                          (multiple-value-bind (a b c) (funcall target key) (list a b c))))))
        (dotimes (index 12)
          (assert (equal (funcall project #'counted-results-eql :point) '(:point nil :third)))
          (assert (equal (funcall project #'counted-results-eql index) (list :ordinary index nil))))
        t))`), 'T\n');

    // If a checked collector fails, the generated catch still owns the
    // frame. Require exceptional cleanup to succeed before testing recovery.
    const enter = vm.vm['native-frame-enter'], leave = vm.vm['native-frame-leave'];
    const capture = vm.vm['native-frame-captured'];
    const rejectedLeave = operation => reject(() => {
      const [depth, saved] = enter(firstOfFive);
      try {operation(depth, saved);}
      catch (error) {
        assert.equal(leave(null, depth, saved, 0), null);
        throw error;
      }
    });
    for (const collect of [capture, (p, d, s) => leave(p, d, s, 2)]) {
      reject(() => collect(token, -1, null));
      rejectedLeave((d, s) => collect(token, d + 1, s));
      for (const bad of [{}, foreign.private(), ordinary]) {
        rejectedLeave((d, s) => collect(bad, d, s));
        rejectedLeave((d, s) => collect(token, d, bad));
      }
      rejectedLeave((d, s) => collect(vm.vm['native-return2'](token, foreign.private()), d, s));
    }
    rejectedLeave((d, s) => leave(token, d, s, 3));
    const frames = Array.from({length: 73}, () => enter(firstOfFive));
    return8(...slots, slots.length);
    while (frames.length > 1) leave(null, ...frames.pop(), 0);
    const group = capture(token, ...frames.pop());
    assert.equal(group[4], slots.length);
    assert.equal(project(group[3], 4, group[4]), token);
    assert.deepEqual(capture(null, ...enter(firstOfFive)), [null, null, null, null, 1]);

    const legacy = list([null, null, token, null, null, null, token, null, null]);
    const cycle = object('(let ((x (list nil nil nil))) (setf (cdddr x) x) x)');
    const dotted = cons(null, cons(null, token));
    const badElement = list([null, null, foreign.private()]);
    const badTail = cons(null, cons(null, foreign.private()));
    for (const malformed of [cycle, dotted, badElement, badTail, null]) {
      reject(() => project(malformed, 3, 4));
      reject(() => project(malformed, 4, 4));
      reject(() => materialize(malformed, 4));
    }
    reject(() => project(legacy, 9, 9));
    reject(() => materialize(legacy, 11));
    assert.equal(project(legacy, 3, 10), token);
    assert.equal(project(legacy, 7, 10), token);
    assert.equal(project(legacy, 10, 10), null);
    assert.equal(materialize(legacy, 10), legacy);

    assert.equal(project(ordinary, 3, 4), token);
    assert.equal(project(ordinary, 4, 4), null);
    assert.equal(vm.vm['native-argument'](materialize(ordinary, 4), 2), token);
    for (const operation of [
      () => project(foreign.short(), 3, 4),
      () => project(malformedSlot, 3, 4),
      () => project(foreign.private(), 3, 4),
      () => project(ordinary, 3, -1),
      () => project(ordinary, 3, 9),
      () => project(ordinary, 2, 4),
      () => materialize(malformedSlot, 4),
      () => materialize(foreign.short(), 4),
      () => materialize(null, 4),
      () => return8(token, null, null, token, null, null, null, foreign.private(), 4),
      () => return8(token, null, null, token, null, null, null, null, 9),
    ]) reject(operation);
    assert.equal(return8(token, null, null, token, null, null, null, null, 4), token);
    assert.equal(evaluate('(multiple-value-list (values 1 nil 3 4 5 6 7 8))'), '(1 NIL 3 4 5 6 7 8)\n');
    // Keep normal dispatch polls inactive. The worker enables scheduling
    // after publishing the carrier and at the exact observation under test.
    const marker = object(await readFile(new URL('./fixtures/carrier-interrupt.lisp', import.meta.url), 'utf8'));
    const queueMarker = (defer = false, cell = null, replacement = null) =>
      vm.vm['native-call3'](marker, defer ? vm.javascript.true : null, cell, replacement);
    const name = value => [value.length, ...new TextEncoder().encode(value)];
    const imported = (id, type) => [...name('m'), ...name(id), ...type];
    const integer = n => [0x41, n, 0xfb, 0x1c, 0xfb, 0x1b];
    const bytes = Uint8Array.from([
      0, 97, 115, 109, 1, 0, 0, 0,
      ...section(1, [3,
        0x60, 9, ...Array(8).fill(0x6f), 0x7f, 1, 0x6f,
        0x60, 0, 0, 0x60, 2, 0x6f, 0x6f, 1, 0x6f]),
      ...section(2, [3, ...imported('return8', [0, 0]), ...imported('observe', [0, 1]),
        ...imported('active', [3, 0x7f, 1])]),
      ...section(3, [1, 2]),
      ...section(7, [1, ...name('entry'), 0, 2]),
      ...section(10, [1, ...content([
        ...[11, 12, 13, 14, 15, 16, 17, 18].flatMap(integer),
        0x41, 8, 0x10, 0,                 // Publish the eight values.
        0x41, 1, 0x24, 0, 0x10, 1,       // Enable scheduling only for the observed operation.
        0x41, 0, 0x24, 0, 0x0b,          // Leave the original primary on the stack.
      ])]),
    ]);
    const active = vm.vm['thread-active'], module = new WebAssembly.Module(bytes);
    const captureAfterPublishing = (observe, call = worker => vm.vm['native-call-captured1'](worker, null)) => {
      const {entry} = new WebAssembly.Instance(module, {m: {return8, observe, active}}).exports;
      const worker = vm.vm['native-function'](entry, null, null, bytes.length);
      vm.vm['thread-enter'](0); vm.vm['thread-main-state'](0);
      try { return call(worker); }
      finally {
        active.value = 0;
        vm.vm['thread-save']();
        vm.vm['thread-main-state'](1);
      }
    };
    // The packet entry has a valid primary and publishes an invalid secondary.
    for (const collect of [
      worker => ieeeCapture(worker, null, null, null, null, 1),
      worker => vm.vm['native-call-captured1'](worker, null),
      worker => vm.vm['native-call-values1'](worker, null),
      worker => vm.vm['native-apply-captured-list'](worker, list([null])),
    ]) {
      for (const publish of [() => vm.vm['native-return2'](token, foreign.private()),
                             () => vm.vm['native-return3'](token, null, foreign.private())]) {
        let fired = false;
        reject(() => captureAfterPublishing(() => {
          fired = true;
          publish();
        }, collect));
        assert.ok(fired);
      }
      const after = captureAfterPublishing(() => {}, collect);
      assert.deepEqual(after.slice(0, 3), [11, 12, 13]);
      assert.equal(after[4], 8);
      assert.equal(project(after[3], 7, after[4]), 18);
    }
    queueMarker();
    const [primary, second, third, storage, count] = captureAfterPublishing(vm.vm['native-poll']);
    assert.deepEqual([primary, second, third, count], [11, 12, 13, 8]);
    assert.deepEqual([3, 4, 5, 6, 7].map(index => project(storage, index, count)), [14, 15, 16, 17, 18]);
    assert.equal(evaluate('*carrier-ambient-mark*'), ':RAN\n');

    // Interrupt delivery edits the caller's last argument cell. Each result
    // must keep its identity, including across a second read after the edit.
    for (const fn of [object("#'values-list"), object("(lambda (xs) (apply #'values xs))")]) {
      const last = cons(token, null);
      const args = [1, 2, 3, 4, 5, 6, 7, 8].reduceRight((tail, item) => cons(item, tail), last);
      const [, , , extra, n] = vm.vm['native-call-captured1'](fn, args);
      assert.equal(n, 9);
      queueMarker(true, last, 42);
      assert.equal(vm.vm['native-argument'](last, 0), token);
      const interrupted = captureAfterPublishing(() => {
        assert.equal(project(extra, 8, n), token);
      });
      assert.equal(vm.vm['native-argument'](last, 0), 42);
      assert.equal(project(extra, 8, n), token);
      assert.equal(project(interrupted[3], 7, interrupted[4]), 18);
    }

    // The worker keeps its own primary on the stack. Observe the predicate's
    // primary at its return and capture the rest of the live group immediately.
    const callStandard2 = vm.vm['native-standard-call2'];
    const immediate = n => vm.vm['native-integer-flow-box'](n, 1, null);
    const cases = [[token, token, vm.javascript.true], [immediate(1n), immediate(2n), null]];
    for (const predicate of ['equal', 'equalp']) {
      const code = Number(evaluate(`(miricl-compiler::native-canonical-builtin-code '${predicate})`).trim());
      for (const [left, right, expected] of cases) {
        for (const pending of [false, true]) {
          if (pending) queueMarker(true); // The marker is due at the second entry checkpoint.
          let result;
          const [, ...rest] = captureAfterPublishing(() => { result = callStandard2(code, left, right); });
          assert.deepEqual([result, ...rest], [expected, null, null, null, 1], `${predicate} returns one value.`);
          if (pending) assert.equal(evaluate('*carrier-ambient-mark*'), ':RAN\n');
        }
      }
    }
    console.log('Soundness: raw captured results reject malformed references and retain values across interrupt delivery.');
  } finally {
    vm.close();
  }
}
