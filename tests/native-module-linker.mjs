// Build-time linking must preserve transfer tags and function index spaces.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';

const suffixCallCount = 32;
const regionCount = 16;
const storageHandlerCount = 24;
const word = value => {
  const bytes = [];
  do {const byte = value & 127; value >>>= 7; bytes.push(byte | (value ? 128 : 0));} while (value);
  return bytes;
};
const name = value => {const bytes = [...new TextEncoder().encode(value)]; return [...word(bytes.length), ...bytes];};
const section = (kind, bytes) => [kind, ...word(bytes.length), ...bytes];
const body = instructions => {const bytes = [0, ...instructions, 0x0b]; return [...word(bytes.length), ...bytes];};
const fixture = ({tagName = 'transfer', payload = false, catchIndex = 0} = {}) => {
  const throwing = [...(payload ? [0xd0, 0x6f] : []), 0x08, 0];
  const comparisons = [...Array.from({length: 10}, (_, index) => [3, 0x46 + index]),
    ...Array.from({length: 10}, (_, index) => [4, 0x51 + index])];
  return Uint8Array.from([
    0, 97, 115, 109, 1, 0, 0, 0,
    ...section(1, [6, 0x60, 1, 0x6f, 1, 0x6f,
      0x60, 2, 0x6f, 0x6f, 1, 0x6f,
      0x60, payload ? 1 : 0, ...(payload ? [0x6f] : []), 0,
      0x60, 2, 0x7f, 0x7f, 1, 0x7f, 0x60, 2, 0x7e, 0x7e, 1, 0x7f,
      0x60, 1, 0x7f, 1, 0x7e]),
    // The tag sits between two function imports but occupies no function slot.
    ...section(2, [3, ...name('m'), ...name('before'), 0, 0,
      ...name('m'), ...name(tagName), 4, 0, 2,
      ...name('m'), ...name('after'), 0, 0]),
    ...section(3, [3 + comparisons.length, 1, 1, ...comparisons.map(([type]) => type), 5]),
    ...section(7, [1, ...name('entry'), 0, 3]),
    ...section(10, [3 + comparisons.length,
      ...body([0x20, 0, 0x10, 0, 0x10, 1]),
      ...body([0x20, 1, 0xd1, 0x04, 0x40, ...throwing, 0x0b,
        0x02, payload ? 0x6f : 0x40,
        0x1f, 0x40, 1, 0, catchIndex, 0, ...throwing, 0x0b,
        ...(payload ? [0xd0, 0x6f] : []), 0x0b, ...(payload ? [0x1a] : []),
        0x20, 0, 0x20, 1, 0x10, 2]),
      ...comparisons.flatMap(([, opcode]) => body([0x20, 0, 0x20, 1, opcode])),
      ...body([0x20, 0, 0xad]),
    ]),
  ]);
};
const check = bytes => {
  const transfer = new WebAssembly.Tag({parameters: []}), events = [];
  const original = {original: true}, before = {before: true}, after = {after: true};
  const module = new WebAssembly.Instance(new WebAssembly.Module(bytes), {m: {
    transfer,
    before(value) {events.push('before'); assert.equal(value, original); return before;},
    after(value) {events.push('after'); assert.equal(value, before); return after;},
  }});
  assert.equal(module.exports.entry(original, original), after);
  assert.deepEqual(events, ['before', 'after']);
  assert.throws(() => module.exports.entry(original, null),
    error => error instanceof WebAssembly.Exception && error.is(transfer));
  assert.deepEqual(events, ['before', 'after'], 'An uncaught transfer skips subsequent calls.');
  assert.equal(module.exports.entry(original, original), after, 'A caught call still works after propagation.');
  return module.exports;
};

// The counter emitter uses immediate references, i32 steps and i64-valued
// branches. Exercise those together through the production linker, including
// promotion and a general fallback whose effects must not be speculated.
const counterImports = `
  (import "m" "wide" (func $native-wide (param i64) (result externref)))
  (import "m" "step" (func $native-step (param externref i32) (result externref)))`;
const counterFixture = `(module ${counterImports}
  (func (export "entry") (param externref externref) (result externref)
    (local $small i31ref) (local $value i32) (local $step i32) (local $result i64)
    local.get 1 any.convert_extern ref.cast (ref i31) i31.get_s local.set $step
    local.get 0 any.convert_extern ref.test (ref i31)
    if (result externref)
      local.get 0 any.convert_extern ref.cast (ref i31) local.tee $small
      i31.get_s local.set $value
      local.get $step i32.const 1 i32.eq
      if (result i64)
        local.get $value i32.const 1 i32.add i64.extend_i32_s
      else
        local.get $value i32.const 1 i32.sub i64.extend_i32_s
      end
      local.set $result
      local.get $value
      local.get $step i32.const 1 i32.eq
      if (result i32) i32.const 1073741823 else i32.const -1073741824 end
      i32.eq
      if (result externref)
        local.get $result call $native-wide
      else
        local.get $result i32.wrap_i64 ref.i31 extern.convert_any
      end
    else
      local.get 0 local.get $step call $native-step
    end))`;
const checkCounters = bytes => {
  const events = [], failure = new Error('step callback');
  const entry = new WebAssembly.Instance(new WebAssembly.Module(bytes), {m: {
    wide(value) {events.push(['wide', value]); return value;},
    step(value, direction) {
      events.push(['step', value, direction]);
      if (value === failure) throw failure;
      return value + BigInt(direction);
    },
  }}).exports.entry;
  for (const [input, direction, expected] of [[0, 1, 1], [0, -1, -1],
    [1073741823, 1, 1073741824n], [-1073741824, -1, -1073741825n]]) {
    events.length = 0;
    assert.equal(entry(input, direction), expected);
    assert.deepEqual(events, typeof expected === 'bigint' ? [['wide', expected]] : []);
  }
  for (const input of [1n << 40n, 1n << 100n]) {
    events.length = 0;
    assert.equal(entry(input, 1), input + 1n);
    assert.deepEqual(events, [['step', input, 1]]);
  }
  assert.throws(() => entry(failure, 1), error => error === failure);
  assert.equal(entry(40, 1), 41, 'A failed generic step leaves immediate arithmetic usable.');
};

// Exercise the shared body optimizer through real module decoding and writing.
// Copies have repeated consumers, so keeping a value on the stack alone cannot
// remove their traffic. Joins retain locals used after the first load; other
// entries invalidate copy and join facts deliberately.
const comparisonNames = ['eq', 'ne', 'lt_s', 'lt_u', 'gt_s', 'gt_u', 'le_s', 'le_u', 'ge_s', 'ge_u'];
const wrappingConstants = [0n, -1n, 0x7fffffffn, 0x80000000n, 0xffffffffn,
  0x100000000n, -0x100000001n, -(1n << 63n), (1n << 63n) - 1n];
const optimizerFixture = `(module
  (type $box (struct (field i32)))
  (type $identity (func (param i32) (result i32)))
  (import "m" "hook" (func $hook (param externref) (result externref)))
  (import "m" "fail" (func $fail))
  (import "m" "i32-hook" (func $i32-hook (param i32) (result i32)))
  (import "m" "i64-hook" (func $i64-hook (param i64) (result i64)))
  ;; Only the inner void label is targeted; its surviving alias must remain.
  (func (export "alias-void") (param i32 externref) (result externref)
    block $outer block $inner
      local.get 0 br_if $inner local.get 1 call $hook drop
    end end local.get 1)
  (func (export "alias-chain") (param i32 externref externref) (result externref)
    block $outer (result externref)
      block $middle (result externref)
        block $inner (result externref)
          local.get 1
          local.get 0 i32.eqz br_if $inner
          local.get 0 i32.const 1 i32.eq br_if $middle
          local.get 0 i32.const 2 i32.eq br_if $outer
          drop local.get 2 call $hook
        end
      end
    end)
  (func (export "alias-table") (param i32 externref externref) (result externref externref)
    block $surround (result externref)
      block $outer (result externref)
        block $inner (result externref)
          local.get 1 local.get 0 br_table $inner $outer $surround
        end
      end
    end local.get 2)
  (func (export "alias-function") (param i32) (result i32)
    block $outer (result i32) block $inner (result i32)
      i32.const 17 local.get 0 br_table $inner $outer 2
    end end i32.const 1 i32.add)
  (func (export "alias-trap") (param i32) (result i32)
    block (result i32) block (result i32)
      i32.const 17 call $i32-hook local.get 0 i32.div_s
    end end)
  (func (export "alias-unreachable") (param i32) (result i32)
    block $outer (result i32) block $inner (result i32)
      loop $again
        local.get 0 i32.eqz if unreachable end
        local.get 0 i32.const 1 i32.eq if i32.const 17 br $inner end
        local.get 0 i32.const 2 i32.eq if i32.const 29 br $outer end
        local.get 0 i32.const 1 i32.sub local.set 0 br $again
      end unreachable
    end end)
  ;; Indexed signatures can have parameters or several results. They remain
  ;; checked ordinary control frames rather than supplying literal-type proof.
  (func (export "alias-parameters") (param i32) (result i32)
    local.get 0 block (type $identity) block (type $identity) end end)
  (func (export "alias-multiple") (param i32 externref) (result externref i32)
    block $outer (result externref i32) block $inner (result externref i32)
      local.get 1 i32.const 29 local.get 0 br_table $inner $outer
    end end)
  (func (export "alias-landing") (param externref) (result externref)
    block $outer block $inner
      try_table (catch_all $inner) call $fail end unreachable
    end end local.get 0)
  (func (export "alias-reference") (param externref)
    block $outer block $inner local.get 0 br_on_null $outer drop end end
    local.get 0 call $hook drop)
  ${wrappingConstants.map((value, index) => `(func (export "wrap-${index}") (result i32)
    i64.const ${value} i32.wrap_i64)`).join('\n')}
  ${['i32', 'i64'].flatMap(type => comparisonNames.map(name => `
    (func (export "negate-${type}-${name}") (param ${type} ${type}) (result i32)
      local.get 0 call $${type}-hook local.get 1 call $${type}-hook ${type}.${name} i32.eqz)`)).join('\n')}
  ${['i32', 'i64'].map(type => `
    (func (export "zero-${type}") (param ${type}) (result i32)
      local.get 0 call $${type}-hook ${type}.const 0 ${type}.eq)
    (func (export "zero-branch-${type}") (param ${type}) (result i32)
      block (result i32)
        local.get 0 call $${type}-hook ${type}.const 0 ${type}.eq
        if (result i32) i32.const 17 else i32.const 29 end
      end)`).join('\n')}
  (func (export "zero-pair") (param i32 i64) (result i32 i32)
    local.get 0 call $i32-hook i32.const 0 i32.eq
    local.get 1 call $i64-hook i64.const 0 i64.eq)
  (func (export "opaque-zero") (param i32) (result i32)
    v128.const i32x4 0x00460041 0 0 0 drop
    local.get 0 i32.const 0 i32.eq)
  (func (export "zero-f64") (param f64) (result i32)
    local.get 0 f64.const 0 f64.eq)
  (func (export "zero-trap") (param i32) (result i32)
    i32.const 17 local.get 0 i32.div_s i32.const 0 i32.eq)
  (func (export "extend-signed") (param i32) (result i32)
    local.get 0 call $i32-hook i64.extend_i32_s i32.wrap_i64)
  (func (export "extend-unsigned") (param i32) (result i32)
    local.get 0 call $i32-hook i64.extend_i32_u i32.wrap_i64)
  (func (export "truth-if") (param i32) (result i32)
    local.get 0 i32.eqz i32.eqz if (result i32) i32.const 17 else i32.const 29 end)
  (func (export "truth-branch") (param i32) (result i32)
    block $done (result i32)
      i32.const 17 local.get 0 i32.eqz i32.eqz br_if $done drop i32.const 29
    end)
  (func (export "truth-value") (param i32) (result i32)
    local.get 0 i32.eqz i32.eqz)
  (func (export "negate-float-lt") (param f64 f64) (result i32)
    local.get 0 local.get 1 f64.lt i32.eqz)
  (func (export "trapping-comparison") (param i32 i32) (result i32)
    i32.const 17 local.get 0 i32.div_s local.get 1 i32.eq i32.eqz)
  (func (export "copies") (param externref externref) (result externref externref)
    (local externref)
    local.get 0 local.set 2 local.get 2 local.get 2)
  (func (export "source-write") (param externref externref) (result externref externref)
    (local externref)
    local.get 0 local.set 2 local.get 1 local.set 0 local.get 2 local.get 0)
  (func (export "copy-write") (param externref externref) (result externref externref)
    (local externref)
    local.get 0 local.set 2 local.get 1 local.set 2 local.get 2 local.get 2)
  (func (export "branch") (param i32 externref externref) (result externref externref)
    (local externref)
    local.get 1 local.set 3
    local.get 0 if local.get 2 local.set 1 end
    local.get 3 local.get 1)
  (func (export "loop") (param i32 externref externref) (result externref externref)
    (local externref)
    local.get 1 local.set 3
    block loop
      local.get 0 i32.eqz br_if 1
      local.get 2 local.set 1
      local.get 0 i32.const 1 i32.sub local.set 0 br 0
    end end
    local.get 3 local.get 1)
  (func (export "calls") (param externref externref) (result externref externref)
    (local externref)
    local.get 0 local.set 2 local.get 0 call $hook drop local.get 2 local.get 2)
  (func (export "landing") (param externref externref) (result externref)
    (local externref)
    local.get 0 local.set 2
    block $caught
      try_table (catch_all $caught)
        local.get 1 local.set 0 call $fail
      end
    end
    local.get 2)
  (func (export "ref-branch") (param externref externref) (result externref externref)
    (local externref)
    local.get 0 local.set 2
    block
      local.get 1 br_on_null 0 local.set 0
    end
    local.get 2 local.get 0)
  ;; Several exits and a real fallthrough; the local remains live after its
  ;; first postjoin GET, so materializing only the stack value is insufficient.
  (func (export "join") (param i32 externref externref) (result externref externref)
    (local externref)
    block $done
      local.get 0 i32.eqz
      if local.get 1 local.set 3 br $done end
      local.get 0 i32.const 1 i32.eq
      if local.get 2 local.set 3 br $done end
      local.get 1 local.set 3
    end
    local.get 3 local.get 3)
  ;; A branch crosses IF, LOOP and BLOCK frames; another path iterates before
  ;; reaching the same branch, while zero takes the explicit fallthrough.
  (func (export "nested") (param i32 externref externref) (result externref externref)
    (local externref)
    block $done
      block $inner
        loop $again
          local.get 0 i32.eqz if br $inner end
          local.get 0 i32.const 1 i32.eq
          if local.get 1 local.set 3 br $done end
          local.get 0 i32.const 1 i32.sub local.set 0
          br $again
        end
      end
      local.get 2 local.set 3
    end
    local.get 3 local.get 3)
  ;; A conditional edge cannot carry the value left by removing its earlier
  ;; store: its condition is the top operand, and untaken paths still need it.
  (func (export "conditional") (param i32 externref externref) (result externref externref)
    (local externref)
    block $done
      local.get 1 local.set 3
      local.get 0 br_if $done
      local.get 2 local.set 3
    end
    local.get 3 local.get 3)
  (func (export "table") (param i32 externref externref) (result externref externref)
    (local externref)
    block $done
      block $fallthrough
        local.get 1 local.set 3
        local.get 0 br_table $done $fallthrough
      end
      local.get 2 local.set 3
    end
    local.get 3 local.get 3)
  ;; The exception edge enters the join without supplying an operand-stack
  ;; result; it still observes the local assigned before the throwing call.
  (func (export "landing-join") (param externref externref) (result externref)
    (local externref)
    local.get 1 local.set 2
    block $done
      try_table (catch_all $done)
        local.get 0 local.set 2 call $fail
      end
      local.get 1 local.set 2 br $done
    end
    local.get 2)
  ;; Preserve an operand inherited from outside the result block as well as
  ;; the block's newly produced nullable reference result.
  (func (export "inherited-stack") (param i32 externref externref) (result externref externref)
    (local externref)
    local.get 1
    block $done
      local.get 0 if local.get 1 local.set 3 br $done end
      local.get 2 local.set 3
    end
    local.get 3)
  (func (export "initialized") (param i32 i32) (result i32)
    (local (ref $box) (ref $box))
    local.get 0 struct.new $box local.set 2
    local.get 2 local.set 3
    local.get 1 struct.new $box local.set 2
    local.get 3 struct.get $box 0))`;

const checkOptimized = bytes => {
  assert.ok(WebAssembly.validate(bytes), 'The optimized module must validate.');
  const original = {original: true}, replacement = {replacement: true};
  const failure = new Error('optimizer callback'), events = [];
  let reenter = true, throwing = false, entries;
  entries = new WebAssembly.Instance(new WebAssembly.Module(bytes), {m: {
    'i32-hook'(value) {events.push(value); if (throwing) throw failure; return value;},
    'i64-hook'(value) {events.push(value); if (throwing) throw failure; return value;},
    hook(value) {
      events.push(value);
      if (throwing) throw failure;
      if (reenter) {
        reenter = false;
        assert.deepEqual(entries.calls(replacement, original), [replacement, replacement]);
        reenter = true;
      }
      return replacement;
    },
    fail() {throw failure;},
  }}).exports;
  wrappingConstants.forEach((value, index) =>
    assert.equal(entries[`wrap-${index}`](), Number(BigInt.asIntN(32, value))));
  const compare = (name, left, right, width) => {
    if (name.endsWith('_u')) {
      left = BigInt.asUintN(width, BigInt(left)); right = BigInt.asUintN(width, BigInt(right));
    }
    switch (name.split('_')[0]) {
      case 'eq': return left === right;
      case 'ne': return left !== right;
      case 'lt': return left < right;
      case 'gt': return left > right;
      case 'le': return left <= right;
      case 'ge': return left >= right;
    }
    throw new Error('Unknown comparison');
  };
  for (const [type, width, inputs] of [
    ['i32', 32, [-2147483648, -1, 0, 1, 2, 2147483647]],
    ['i64', 64, [-(1n << 63n), -1n, 0n, 1n, 2n, (1n << 63n) - 1n]],
  ]) {
    for (const input of inputs) {
      events.length = 0;
      assert.equal(entries[`zero-${type}`](input), Number(input === (type === 'i64' ? 0n : 0)));
      assert.deepEqual(events, [input], 'Zero equality retains the operand callback.');
      events.length = 0;
      assert.equal(entries[`zero-branch-${type}`](input), input ? 29 : 17);
      assert.deepEqual(events, [input]);
    }
    throwing = true; events.length = 0;
    assert.throws(() => entries[`zero-${type}`](inputs[0]), error => error === failure);
    assert.deepEqual(events, [inputs[0]]);
    throwing = false;
    for (const name of comparisonNames) for (const left of inputs) for (const right of inputs) {
      events.length = 0;
      assert.equal(entries[`negate-${type}-${name}`](left, right), Number(!compare(name, left, right, width)));
      assert.deepEqual(events, [left, right], 'Comparison operands retain their callback order.');
    }
    throwing = true; events.length = 0;
    assert.throws(() => entries[`negate-${type}-eq`](inputs[0], inputs[1]), error => error === failure);
    assert.deepEqual(events, [inputs[0]], 'A failing operand skips the later callback.');
    throwing = false;
  }
  for (const input of [-2147483648, -1, 0, 1, 2, 2147483647]) {
    assert.equal(entries['truth-if'](input), input ? 17 : 29);
    assert.equal(entries['truth-branch'](input), input ? 17 : 29);
    assert.equal(entries['truth-value'](input), Number(input !== 0), 'A value context retains boolean normalization.');
    for (const kind of ['signed', 'unsigned']) {
      events.length = 0;
      assert.equal(entries[`extend-${kind}`](input), input);
      assert.deepEqual(events, [input]);
    }
  }
  for (const left of [NaN, -Infinity, -0, 0, Infinity]) for (const right of [NaN, -1, 0, 1])
    assert.equal(entries['negate-float-lt'](left, right), Number(!(left < right)));
  for (const input of [-2147483648, -1, 0, 1, 2147483647])
    assert.equal(entries['opaque-zero'](input), Number(input === 0), 'Unsupported bodies retain behavior.');
  for (const [left, right] of [[0, 0n], [-1, 0n], [0, 1n], [1, -1n]]) {
    events.length = 0;
    assert.deepEqual(entries['zero-pair'](left, right), [Number(left === 0), Number(right === 0n)]);
    assert.deepEqual(events, [left, right], 'Several zero comparisons retain values and operand order.');
  }
  for (const input of [NaN, -Infinity, -1, -0, 0, 1, Infinity])
    assert.equal(entries['zero-f64'](input), Number(input === 0), 'Integer folding does not alter float comparisons.');
  assert.throws(() => entries['zero-trap'](0), WebAssembly.RuntimeError);
  assert.equal(entries['zero-trap'](17), 0);
  assert.equal(entries['zero-trap'](18), 1, 'Zero equality remains usable after an operand trap.');
  assert.throws(() => entries['trapping-comparison'](0, 17), WebAssembly.RuntimeError);
  assert.equal(entries['trapping-comparison'](1, 17), 0, 'Comparison remains usable after an operand trap.');
  events.length = 0;
  assert.deepEqual(entries.copies(original, replacement), [original, original]);
  assert.deepEqual(entries['source-write'](original, replacement), [original, replacement]);
  assert.deepEqual(entries['copy-write'](original, replacement), [replacement, replacement]);
  for (const flag of [0, 1]) {
    assert.deepEqual(entries.branch(flag, original, replacement), [original, flag ? replacement : original]);
    assert.deepEqual(entries.loop(flag * 3, original, replacement), [original, flag ? replacement : original]);
  }
  assert.deepEqual(entries.calls(original, replacement), [original, original]);
  assert.deepEqual(events, [original, replacement]);
  throwing = true;
  assert.throws(() => entries.calls(original, replacement), error => error === failure);
  throwing = false;
  assert.deepEqual(entries.calls(original, replacement), [original, original]);
  assert.equal(entries.landing(original, replacement), original, 'A landing pad observes the saved copy.');
  assert.deepEqual(entries['ref-branch'](original, replacement), [original, replacement]);
  assert.deepEqual(entries['ref-branch'](original, null), [original, original]);
  for (const flag of [0, 1, 2]) {
    const joined = flag === 1 ? replacement : original;
    assert.deepEqual(entries.join(flag, original, replacement), [joined, joined]);
    const nullable = flag === 1 ? replacement : null;
    assert.deepEqual(entries.join(flag, null, replacement), [nullable, nullable]);
    const nested = flag ? original : replacement;
    assert.deepEqual(entries.nested(flag, original, replacement), [nested, nested]);
    const conditional = flag ? original : replacement;
    assert.deepEqual(entries.conditional(flag, original, replacement), [conditional, conditional]);
    const table = flag === 0 ? original : replacement;
    assert.deepEqual(entries.table(flag, original, replacement), [table, table]);
    assert.deepEqual(entries['inherited-stack'](flag, original, replacement), [original, flag ? original : replacement]);
  }
  assert.equal(entries['landing-join'](original, replacement), original, 'A landing pad retains the pre-join assignment.');
  assert.equal(entries.initialized(17, 29), 17, 'Non-defaultable references retain their initialization.');
  reenter = false;
  for (const flag of [0, 1, 2, 3]) {
    events.length = 0;
    assert.equal(entries['alias-void'](flag, original), original);
    assert.deepEqual(events, flag ? [] : [original]);
    events.length = 0;
    assert.equal(entries['alias-chain'](flag, original, replacement), flag < 3 ? original : replacement);
    assert.deepEqual(events, flag < 3 ? [] : [replacement]);
    assert.deepEqual(entries['alias-table'](flag, original, replacement), [original, replacement]);
    assert.equal(entries['alias-function'](flag), flag < 2 ? 18 : 17);
    assert.deepEqual(entries['alias-multiple'](flag, original), [original, 29]);
    assert.equal(entries['alias-parameters'](flag), flag);
    if (flag) assert.equal(entries['alias-unreachable'](flag), flag === 1 ? 17 : 29);
  }
  assert.throws(() => entries['alias-unreachable'](0), WebAssembly.RuntimeError);
  assert.equal(entries['alias-unreachable'](1), 17);
  events.length = 0;
  assert.throws(() => entries['alias-trap'](0), WebAssembly.RuntimeError);
  assert.deepEqual(events, [17], 'The operand callback precedes a division trap.');
  events.length = 0; throwing = true;
  assert.throws(() => entries['alias-trap'](1), error => error === failure);
  assert.deepEqual(events, [17]);
  throwing = false;
  assert.equal(entries['alias-trap'](1), 17, 'Aliased control remains usable after a failed callback.');
  assert.equal(entries['alias-landing'](original), original);
  for (const value of [original, null]) {
    events.length = 0;
    entries['alias-reference'](value);
    assert.deepEqual(events, [value], 'A reference branch retains its landing depth and following effect.');
  }
};

// Each fold is a repeated semantic unit whose length changes with its input
// list. Local simplification first removes the saved copy. Sharing must still
// find profitable boundaries and preserve the callback and both return values.
const outlineInputs = [0n, -1n, 0x123456789abcdefn, -(1n << 63n), (1n << 63n) - 1n];
// Include enough independent short folds for sharing to repay the complete
// helper cost. The two-operand case exercises short-region discovery; longer
// folds retain the large-region checks after local simplification.
const outlineNames = Array.from({length: 64}, (_, i) => `fold-${i}`);
// Give the first fold the ordinary application policy in an otherwise SPACE 3 module.
const outlinePolicy = [...word(outlineNames.length), ...outlineNames.map((_, i) => 16 + 4 * (i ? 3 : 2) + 1)]
  .map(byte => `\\${byte.toString(16).padStart(2, '0')}`).join('');
const outlineOperands = count => Array.from({length: count}, (_, i) =>
  0x123456789abcdefn ^ (BigInt(i + 1) * 0x100000001n));
const outliningFixture = count => `(module
  (@custom "miricl.policy" "${outlinePolicy}")
  (import "m" "hook" (func $hook (param i64) (result i64)))
  ${outlineNames.map((name, i) => `
    (func (export "${name}") (param i64) (result i64 i32) (local i64)
      local.get 0 local.set 1 local.get 1
      ${outlineOperands(count).map(value => `i64.const ${value} i64.xor`).join('\n')}
      call $hook i32.const ${i})`).join('\n')})`;

// A host countdown bounds execution even if outlining loses the loop-carried
// store. Its only later dynamic read precedes that store in textual order.
const outliningLoopFixture = count => `(module
  (@custom "miricl.policy" "${outlinePolicy}")
  (import "m" "hook" (func $hook (param i64) (result i64)))
  (import "m" "tick" (func $tick (param i32) (result i32)))
  ${outlineNames.map((name, i) => `
    (func (export "${name}") (param i64) (result i64 i32) (local i64 i64)
      (block $exit (loop $again
        local.get 0 local.set 1
        i32.const ${i} call $tick i32.eqz br_if $exit
        local.get 0 local.set 2 local.get 2
        ${outlineOperands(count).map(value => `i64.const ${value} i64.xor`).join('\n')}
        call $hook local.set 0 br $again))
      local.get 1 i32.const ${i})`).join('\n')})`;

const callPairRepetitions = 224;
const callPair = 'local.get 0 local.get 1 call $divide call $subtract';
const callPairFixture = `(module
  (@custom "miricl.policy" "\\05\\1d\\00\\1d\\00\\1d")
  (tag $transfer (param i32))
  (global $counter (export "counter") (mut i32) (i32.const 0))
  (func $divide (export "native-literal") (param i32) (result i32)
    (local $saved i32)
    local.get 0 local.tee $saved
    if
      local.get 0 call $numerator local.set 0
    else
      i32.const 10 local.set 0
    end
    local.get 0 local.get $saved i32.div_s)
  (func $subtract (export "native-eq-test") (param i32 i32) (result i32)
    global.get $counter i32.const 1 i32.add global.set $counter
    local.get 0 i32.const -1 i32.eq
    if local.get 1 throw $transfer end
    local.get 0 local.get 1 i32.sub)
  (func $caller (export "caller") (param i32 i32) (result i32)
    ${`local.get 0 if ${callPair} drop end\n`.repeat(callPairRepetitions - 1)}
    ${callPair})
  (func (export "catch") (param i32 i32) (result i32)
    (block $caught (result i32)
      (try_table (catch $transfer $caught)
        local.get 0 local.get 1 call $caller return)
      unreachable))
  (func $numerator (param i32) (result i32)
    local.get 0 i32.const -9 i32.eq
    if i32.const 77 throw $transfer end
    i32.const 10))
`;

// The first function dirties a private i32 slot. The second must observe
// its own zero-initialized slot even when both bodies share a frame.
const unaryCallPairFixture = `(module
  (@custom "miricl.policy" "\\03\\1d\\1d\\1d")
  (func $offset (export "native-literal") (param i64) (result i32) (local i32)
    local.get 0 i32.wrap_i64 if i32.const 17 local.set 1 end
    local.get 0 i32.wrap_i64 local.get 1 i32.add)
  (func $difference (export "native-eq-test") (param i32 i32 i32) (result i32) (local i32)
    local.get 2 i32.eqz if i32.const 5 local.set 3 end
    local.get 0 local.get 1 i32.sub local.set 0
    local.get 2 local.get 0 i32.sub local.get 3 i32.add)
  (func (export "caller") (param i32 i32 i64) (result i32)
    i32.const 0
    ${'local.get 0 local.get 1 local.get 2 call $offset call $difference i32.eqz i32.add\n'.repeat(callPairRepetitions)}))`;

function checkUnaryCallPairs(bytes) {
  const {caller} = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
  assert.equal(caller(25, 3, 5n), callPairRepetitions);
  assert.equal(caller(42, 3, 5n), 0);
  assert.equal(caller(2, -3, 0n), callPairRepetitions);
  assert.equal(caller(3, 25, 5n), 0);
  assert.equal(caller(25, 3, 5n), callPairRepetitions);
}

function checkCallPairs(bytes) {
  const {caller, catch: catchTransfer, counter} = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
  assert.equal(caller(12, 2), 7);
  assert.equal(counter.value, callPairRepetitions);
  assert.throws(() => caller(12, 0), WebAssembly.RuntimeError);
  assert.equal(catchTransfer(12, -9), 77);
  assert.equal(counter.value, callPairRepetitions);
  assert.equal(catchTransfer(-1, 2), 5);
  assert.equal(counter.value, callPairRepetitions + 1);
  assert.equal(caller(-12, 5), -14);
  assert.equal(counter.value, 2 * callPairRepetitions + 1);
}

const checkOutliningLoops = (bytes, count) => {
  assert.ok(WebAssembly.validate(bytes), 'Every loop outlining variant must validate.');
  const folded = input => outlineOperands(count).reduce((value, operand) => value ^ operand, input);
  const expected = (input, steps, token) => {
    const trace = [];
    let state = input;
    for (let i = 0; i < steps; i++) {
      trace.push(['tick', token, true], ['hook', folded(state)]);
      state = BigInt.asIntN(64, folded(state) + 17n);
    }
    trace.push(['tick', token, false]);
    return {value: [state, token], trace};
  };
  const failure = new Error('loop outlining callback'), events = [], frames = [];
  let entries, reenter = false, throwing = false;
  const run = (token, input, steps) => {
    frames.push({token, remaining: steps, polls: 0, limit: steps + 1});
    try { return entries[token](input); }
    finally { frames.pop(); }
  };
  const exports = new WebAssembly.Instance(new WebAssembly.Module(bytes), {m: {
    tick(token) {
      const frame = frames.at(-1);
      assert.equal(token, frame.token, 'Reentry retains the active loop identity.');
      assert.ok(++frame.polls <= frame.limit, 'The loop obeys its host countdown.');
      const active = frame.remaining-- > 0;
      events.push(['tick', token, active]);
      return Number(active);
    },
    hook(value) {
      events.push(['hook', value]);
      if (throwing) throw failure;
      if (reenter) {
        reenter = false;
        const token = entries.length - 1;
        assert.deepEqual(run(token, -1n, 3), expected(-1n, 3, token).value);
      }
      return BigInt.asIntN(64, value + 17n);
    },
  }}).exports;
  entries = outlineNames.map(name => exports[name]);
  for (const token of entries.keys()) {
    for (const input of outlineInputs) {
      for (const steps of [0, 1, 3]) {
        const reference = expected(input, steps, token);
        events.length = 0;
        assert.deepEqual(run(token, input, steps), reference.value, 'Each backedge observes the preceding loop write.');
        assert.deepEqual(events, reference.trace, 'Loop callback values and order remain observable.');
      }
    }
    const outer = expected(0n, 1, token), inner = expected(-1n, 3, entries.length - 1);
    events.length = 0;
    reenter = true;
    assert.deepEqual(run(token, 0n, 1), outer.value);
    assert.deepEqual(events, [...outer.trace.slice(0, 2), ...inner.trace, ...outer.trace.slice(2)],
      'Reentry preserves the loop-carried state of both activations.');
    events.length = 0;
    throwing = true;
    assert.throws(() => run(token, 0n, 3), error => error === failure);
    assert.deepEqual(events, expected(0n, 3, token).trace.slice(0, 2));
    throwing = false;
    events.length = 0;
    const recovery = expected(-1n, 3, token);
    assert.deepEqual(run(token, -1n, 3), recovery.value, 'The loop remains usable after a callback throws.');
    assert.deepEqual(events, recovery.trace);
  }
};

const checkOutlining = (bytes, count) => {
  assert.ok(WebAssembly.validate(bytes), 'Every outlining variant must validate.');
  const folded = input => outlineOperands(count).reduce((value, operand) => value ^ operand, input);
  const returned = input => BigInt.asIntN(64, folded(input) + 17n);
  const failure = new Error('outlining callback'), events = [];
  let entries, reenter = false, throwing = false;
  const exports = new WebAssembly.Instance(new WebAssembly.Module(bytes), {m: {
    hook(value) {
      events.push(value);
      if (throwing) throw failure;
      if (reenter) {
        reenter = false;
        assert.deepEqual(entries.at(-1)[1](-1n), [returned(-1n), entries.length - 1]);
      }
      return BigInt.asIntN(64, value + 17n);
    },
  }}).exports;
  entries = outlineNames.map(name => [name, exports[name]]);
  for (const [i, [, entry]] of entries.entries()) {
    for (const input of outlineInputs) {
      events.length = 0;
      assert.deepEqual(entry(input), [returned(input), i]);
      assert.deepEqual(events, [folded(input)], 'The callback sees the complete fold exactly once.');
    }
    events.length = 0;
    reenter = true;
    assert.deepEqual(entry(0n), [returned(0n), i]);
    assert.deepEqual(events, [folded(0n), folded(-1n)], 'Reentry preserves each activation.');
    events.length = 0;
    throwing = true;
    assert.throws(() => entry(0n), error => error === failure);
    assert.deepEqual(events, [folded(0n)]);
    throwing = false;
    assert.deepEqual(entry(-1n), [returned(-1n), i], 'The entry remains usable after a callback throws.');
  }
};

const linkedControlFixture = `(module
  (type $pair (func (param i32 i64) (result i32 i64)))
  (tag $signal (param i32))
  (global $effects (export "effects") (mut i32) (i32.const 0))
  (func (export "sharedExit") (param i32) (result i32)
    local.get 0 i32.const 2 i32.eq
    if $outer (result i32) i32.const 41
    else
      local.get 0 global.set $effects
      block $inner (result i32)
        i32.const 99 i32.const 42 local.get 0 br_table $inner $outer
      end
    end)
  (func (export "typedLoop") (param i32 i64) (result i32 i64)
    local.get 0 local.get 1
    block (type $pair)
      loop $again (type $pair)
        i64.const 2 i64.add
        local.get 0 i32.const 1 i32.sub local.tee 0 br_if $again
      end
    end)
  (func (export "fallback") (param i32 i32 externref) (result i32)
    block $out (result i32)
      i32.const 30 local.get 0 if (result externref) ref.null extern
      else
        global.get $effects i32.const 1 i32.add global.set $effects
        i32.const 40 local.get 1 if (result externref) ref.null extern
        else local.get 2 end ref.is_null br_if $out
        drop local.get 2
      end ref.is_null br_if $out
      i32.const 1 i32.add
    end)
  (func (export "mirror") (param i32 i32 externref) (result i32)
    block $out (result i32)
      i32.const 60 local.get 0 if (result externref)
        global.get $effects i32.const 1 i32.add global.set $effects
        i32.const 70 local.get 1 i32.const 8 i32.lt_s if (result externref)
          local.get 2
        else ref.null extern end ref.is_null br_if $out
        drop local.get 2
      else ref.null extern end ref.is_null br_if $out
      i32.const 1 i32.add
    end)
  (func (export "targetedFallback") (param i32 i32 externref) (result i32)
    block $out (result i32)
      i32.const 50 local.get 0 if $join (result externref) ref.null extern
      else
        local.get 2 local.get 1 br_if $join drop ref.null extern
      end ref.is_null br_if $out
      i32.const 1 i32.add
    end)
  (func (export "fold") (param i32) (result i32)
    block $a (result i32) block $b
      block $c (result i32) block $d
        block $e (result i32) block $f
          i32.const 91 local.get 0 i32.const 3 i32.eq br_if $a
          local.get 0 i32.const 4 i32.eq br_if $c
          local.get 0 i32.const 5 i32.eq br_if 6
          try_table (catch $signal $e)
            local.get 0 i32.const 6 i32.eq if i32.const 74 throw $signal end
          end
          local.get 0 br_table $b $d $f
        end
        global.get $effects i32.const 1 i32.add global.set $effects local.get 0
        end br $c
      end
      global.get $effects i32.const 1 i32.add global.set $effects local.get 0
      end br $a
    end
    global.get $effects i32.const 1 i32.add global.set $effects local.get 0
    end i32.const 1 i32.add)
  (func (export "surplus") (param i32) (result i32)
    block $a (result i32)
      i32.const 12
      block $b
        block $c (result i32) block $d
          i32.const 33 local.get 0 br_if $c
          local.get 0 br_if $b br $d
        end i32.const 29 return
        end br $a
      end i32.const 29 return
    end i32.const 1 i32.add)
  (func (export "differentEffects") (param i32) (result i32)
    block $a (result i32) block $b
      block (result i32) block $d
        local.get 0 br_if $b br $d
      end i32.const 15 global.set $effects local.get 0
      end br $a
    end i32.const 16 global.set $effects local.get 0
    end)
  (func (export "differentTargets") (param i32) (result i32)
    block (result i32)
      block $a (result i32) block $b
        block (result i32) block $d
          local.get 0 br_if $b br $d
        end
        i32.const 32 i32.const 1 br_if 2 i32.const 4 i32.add
        end br $a
      end
      i32.const 32 i32.const 1 br_if 2 i32.const 4 i32.add
      end i32.const 1 i32.add
    end i32.const 2 i32.add)
  (func (export "loopTrap") (param i32 i32) (result i32)
    block $exit
      loop $again
        local.get 0 i32.eqz br_if $exit
        local.get 0 i32.const 1 i32.sub local.set 0 br $again
      end unreachable
    end
    block $exit
      loop $again
        local.get 1 i32.const 1 i32.eq br_if $exit
        local.get 1 i32.const 1 i32.sub local.tee 1 i32.const 0 i32.gt_s br_if $again
      end unreachable
    end local.get 0)
  (func (export "invert") (param i32) (result i32)
    block $out (result i32)
      block $inner (result i32)
        global.get $effects i32.const 1 i32.add global.set $effects
        i32.const 61 local.get 0 br_if $inner br $out
      end
      i32.const 20 i32.add
    end)
  (func (export "terminal") (param i32) (result i32)
    block (result i32) i32.const 17 local.get 0 br_if 0 end
    return)
  (func (export "pair") (param i32 i64 i32) (result i32 i64)
    local.get 0 local.get 1
    block $outer (type $pair) block $middle (type $pair) block $inner (type $pair)
      i64.const 4 i64.add local.get 2 br_if $outer br $inner unreachable
    end end end)
  (func (export "table") (param i32) (result i32)
    block $outer (result i32)
      block $inner (result i32)
        block loop i32.const 19 local.get 0 br_table $inner $outer end end
        unreachable
      end
      i32.const 10 i32.add
    end)
  (func (export "implicit") (result i32)
    block loop i32.const 59 br 2 end end unreachable)
  (func (export "loop") (param i32) (result i32)
    block $out
      loop $again
        block
          global.get $effects i32.const 1 i32.add global.set $effects
          local.get 0 i32.eqz br_if $out
          local.get 0 i32.const 1 i32.sub local.set 0 br $again
        end
        unreachable
      end
    end
    global.get $effects)
  (func (export "handler") (param i32) (result i32)
    block $out (result i32)
      block
        try_table (catch $signal $out)
          i32.const 73 local.get 0 br_if $out
          i32.const 81 throw $signal
        end
      end
      unreachable
    end)
  (func (export "nullBranch") (param externref) (result i32)
    block $out (result i32)
      block i32.const 3 local.get 0 br_on_null $out drop drop end
      i32.const 5
    end)
  (func (export "nonNullBranch") (param externref) (result externref)
    block $out (result externref)
      block local.get 0 br_on_non_null $out end
      ref.null extern
    end)
  (func $value (param i32) (result (ref null eq))
    local.get 0 if (result (ref null eq)) i32.const 46 ref.i31 else ref.null eq end)
  (func (export "castBranch") (param i32) (result i32)
    block $out (result (ref i31))
      block local.get 0 call $value br_on_cast $out (ref null eq) (ref i31) drop end
      i32.const 61 ref.i31
    end
    i31.get_s)
  (func (export "castFailBranch") (param i32) (result i32)
    block $out (result (ref null eq))
      block local.get 0 call $value br_on_cast_fail $out (ref null eq) (ref i31) drop end
      i32.const 72 ref.i31
    end
    ref.is_null))`;

const rejectedControlFixture = `(module
  (type $pair (func (param i32 i64) (result i32 i64)))
  (func (export "discardAtBranch") (result i32)
    i32.const 1 block i32.const 2 br 0 end return unreachable)
  (func (export "discardAtReturn") (result i32)
    i32.const 2 i32.const 3 return)
  (func (export "discardAtInversion") (param i32) (result i32)
    block $out (result i32)
      block $inner (result i32)
        i32.const 9 i32.const 17 local.get 0 br_if $inner br $out
      end
      i32.const 1 i32.add
    end)
  ;; Inverting to BR_IF $out would make the inner result nullable.
  (func (export "widenAtInversion") (param i32) (result i32)
    block $out (result (ref null i31))
      block $inner (result (ref i31))
        i32.const 5 ref.i31 local.get 0 br_if $inner br $out
      end
      drop ref.null i31
    end ref.is_null)
  ;; Only the first arm can fall through. The other drops a surplus value.
  (func (export "mixed") (param i32) (result i32 i64)
    i32.const 3 i64.const 4 local.get 0
    if (type $pair)
      i64.const 1 i64.add br 0
    else
      drop i32.const 6 i64.const 7 br 0
    end)
  (func (export "backedge") (param i32) (result i32)
    block $out
      loop $again
        local.get 0 i32.eqz br_if $out
        local.get 0 i32.const 1 i32.sub local.set 0 br $again
      end
    end local.get 0)
  (func (export "nested") (result i32)
    block loop block i32.const 17 drop end end end i32.const 19))`;

const [mode, pathname, optimizedPath, sharedPath, operandCount] = process.argv.slice(2);
if (mode === 'prepare') {
  const bytes = fixture();
  check(bytes);
  await fs.writeFile(pathname, bytes);
  for (const [suffix, options, valid] of [
    ['foreign', {tagName: 'foreign'}, true],
    ['payload', {payload: true}, true],
    ['catch', {catchIndex: 1}, false],
  ]) {
    const malformed = fixture(options);
    assert.equal(WebAssembly.validate(malformed), valid);
    await fs.writeFile(pathname + '.' + suffix, malformed);
  }
  console.log('Native linker fixture: original transfer behavior and malformed inputs prepared.');
} else if (mode === 'verify') {
  const entries = check(await fs.readFile(pathname));
  for (const [type, inputs] of [['i32', [-2147483648, -1, 0, 1, 2147483647]],
    ['i64', [-(1n << 63n), -1n, 0n, 1n, (1n << 63n) - 1n]]]) {
    for (const [index, relation] of comparisonNames.entries()) for (const first of inputs) for (const second of inputs) {
      let left = first, right = second;
      const actual = entries[`numeric-${(type === 'i32' ? 0 : comparisonNames.length) + index}`](left, right);
      if (relation.endsWith('_u')) {
        const width = type === 'i32' ? 32 : 64;
        left = BigInt.asUintN(width, BigInt(left)); right = BigInt.asUintN(width, BigInt(right));
      }
      const expected = {eq: left === right, ne: left !== right, lt: left < right,
        gt: left > right, le: left <= right, ge: left >= right}[relation.split('_')[0]];
      assert.equal(actual, Number(expected));
    }
  }
  for (const input of [-2147483648, -1, 0, 1, 2147483647])
    assert.equal(entries[`numeric-${comparisonNames.length * 2}`](input), BigInt(input >>> 0));
  console.log('Native module linker: linked catches, propagation, function calls and recovery pass.');
} else if (mode === 'prepare-counters') {
  await fs.writeFile(pathname, counterFixture);
} else if (mode === 'verify-counters') {
  checkCounters(await fs.readFile(pathname));
  console.log('Native module linker: linked immediate counter steps, promotion, generic effects and recovery pass.');
} else if (mode === 'prepare-optimizer') {
  await fs.writeFile(pathname, optimizerFixture);
} else if (mode === 'verify-optimizer') {
  const original = await fs.readFile(pathname), optimized = await fs.readFile(optimizedPath);
  checkOptimized(original);
  checkOptimized(optimized);
  assert.ok(optimized.length < original.length, 'Shared optimization must reduce the complete copy and join fixture.');
  console.log('Native module optimizer: copies and joins shrink; writes, control, callbacks, landing pads and references retain behavior.');
} else if (mode === 'prepare-outlining') {
  await fs.writeFile(pathname, outliningFixture(Number(optimizedPath)));
} else if (mode === 'prepare-outlining-loops') {
  await fs.writeFile(pathname, outliningLoopFixture(Number(optimizedPath)));
} else if (mode === 'prepare-call-pairs' || mode === 'prepare-call-pairs-unary') {
  await fs.writeFile(pathname, mode.endsWith('-unary') ? unaryCallPairFixture : callPairFixture);
} else if (mode === 'verify-call-pairs' || mode === 'verify-call-pairs-unary') {
  const plain = await fs.readFile(pathname), shared = await fs.readFile(optimizedPath);
  const check = mode.endsWith('-unary') ? checkUnaryCallPairs : checkCallPairs;
  for (const bytes of [plain, shared]) check(bytes);
  assert.ok(shared.length < plain.length, 'Sharing call pairs must reduce the complete module.');
  console.log(mode.endsWith('-unary')
    ? 'Native module optimizer: shared calls and unary tests preserve operands and private locals.'
    : 'Native module optimizer: shared calls preserve operands, traps, effects, and handler continuations.');
} else if (mode === 'prepare-linked-restores') {
  const restore = 'local.get $a call $restore';
  const check = (name, body) => `(func (export "${name}")
    (param $a externref) (param $b externref) (param $flag i32) (result i32)
    ${body} global.get $root)`;
  const clobber = (name, body) => check(name, `${restore} ${body} ${restore}`);
  // Model an immutable context, its active root and the identity of the
  // cached object. A bad context must trap on its first use.
  await fs.writeFile(pathname, `(module
    (type $context (struct (field i32)))
    (type $effect (func))
    (global $root (export "root") (mut i32) (i32.const 0))
    (global $cache (export "cache") (mut externref) (ref.null extern))
    (global $retry (mut i32) (i32.const 0))
    (tag $stop)
    (table 1 funcref) (elem (i32.const 0) $mutate)
    (func $restore (export "native-restore-environment") (param externref)
      local.get 0 any.convert_extern ref.cast (ref $context) struct.get $context 0 global.set $root
      local.get 0 global.set $cache)
    (func $capture (export "native-environment") (result externref)
      global.get $root struct.new $context extern.convert_any global.set $cache global.get $cache)
    (func $mutate i32.const -1 global.set $root)
    (func $tail return_call $mutate)
    (func $cycle (param i32)
      local.get 0 if local.get 0 i32.const 1 i32.sub call $next else call $mutate end)
    (func $next (param i32) local.get 0 call $cycle)
    (func $divide (param i32) i32.const 1 local.get 0 i32.div_s drop)
    ${check('join', `local.get $flag if local.get $b local.tee $a call $restore
                     else ${restore} end i32.const 0 local.set $flag ${restore}`)}
    ${check('capture', `local.get $flag if call $capture local.set $a
                        else call $capture local.tee $a drop end ${restore}`)}
    ${clobber('divide', 'local.get $flag call $divide')}
    ${clobber('set', 'local.get $b local.set $a')}
    ${clobber('tee', 'local.get $b local.tee $a drop')}
    ${clobber('write', 'i32.const -1 global.set $root')}
    ${clobber('replaceCache', 'local.get $b global.set $cache')}
    ${clobber('direct', 'call $mutate')}
    ${clobber('tail', 'call $tail')}
    ${clobber('cycle', 'i32.const 2 call $next')}
    ${clobber('indirect', 'i32.const 0 call_indirect (type $effect)')}
    ${clobber('reference', 'ref.func $mutate call_ref $effect')}
    ${clobber('other', 'local.get $flag if local.get $b call $restore end')}
    ${clobber('unknown', 'local.get $b local.get $a local.get $flag select (result externref) call $restore')}
    ${clobber('branch', `block $join local.get $flag if call $mutate br $join end
                         call $mutate ${restore} end`)}
    ${clobber('handler', `block $caught try_table (catch $stop $caught)
                           local.get $flag if call $mutate throw $stop end end end`)}
    ${check('trySafe', `block $caught try_table (catch $stop $caught)
                        ${restore} ${restore} local.get $flag if throw $stop end end end`)}
    ;; Only a throw reaches $caught. Its outgoing branch must invalidate
    ;; the ordinary edge's known context at $join.
    ${clobber('catchJoin', `block $join
      local.get $flag i32.eqz br_if $join
      block $caught
        try_table (catch $stop $caught) call $mutate throw $stop end
        unreachable
      end
      local.get $b local.set $a br $join
    end`)}
    ${check('nestedHandler', `${restore} block $caught
      try_table $outer (catch $stop $caught)
        try_table (catch_all $outer)
          local.get $flag if local.get $b local.set $a call $mutate throw $stop end
        end
      end
      ${restore}
    end`)}
    ${check('retry', `local.get $flag global.set $retry ${restore}
      loop $again
        ${restore}
        try_table (catch $stop $again)
          global.get $retry if
            i32.const 0 global.set $retry local.get $b local.set $a call $mutate throw $stop
          end
        end
      end`)}
    ${check('loop', `${restore} loop $again ${restore}
      local.get $flag if call $mutate i32.const 0 local.set $flag br $again end end`)})`);
} else if (mode === 'verify-linked-restores') {
  for (const file of [pathname, optimizedPath]) {
    const {instance: {exports: entries}} = await WebAssembly.instantiate(await fs.readFile(file));
    const {root, cache} = entries;
    root.value = 13;
    const a = entries['native-environment']();
    root.value = 29;
    const b = entries['native-environment']();
    // Replacing the slot with a valid context must not hide an earlier trap.
    assert.throws(() => entries.set({}, b, 0), WebAssembly.RuntimeError);
    assert.throws(() => entries.tee(a, null, 0), WebAssembly.RuntimeError);
    assert.throws(() => entries.divide(a, b, 0), WebAssembly.RuntimeError);
    assert.throws(() => entries.trySafe(null, b, 1), WebAssembly.RuntimeError);
    assert.equal(entries.divide(a, b, 1), 13);
    for (const flag of [0, 1]) {
      assert.equal(entries.join(a, b, flag), flag ? 29 : 13);
      assert.equal(cache.value, flag ? b : a);
      root.value = 41;
      assert.equal(entries.capture(a, b, flag), 41);
      root.value = 0;
      entries['native-restore-environment'](cache.value);
      assert.equal(root.value, 41);
      for (const name of ['catchJoin', 'nestedHandler', 'retry']) {
        assert.equal(entries[name](a, b, flag), flag ? 29 : 13, name);
        assert.equal(cache.value, flag ? b : a, name);
      }
      for (const name of ['set', 'tee', 'write', 'replaceCache', 'direct', 'tail', 'cycle',
                          'indirect', 'reference', 'other', 'unknown', 'branch', 'handler', 'trySafe', 'loop']) {
        const replaced = name === 'set' || name === 'tee';
        assert.equal(entries[name](a, b, flag), replaced ? 29 : 13, name);
        assert.equal(cache.value, replaced ? b : a, name);
      }
    }
  }
} else if (mode === 'prepare-linked-copies') {
  const loop = (name, update) => `(func (export "${name}") (param i32 i32) (result i32 i32 i32)
    (local $saved i32) (local $sum i32)
    local.get 1 local.get 0 local.set $saved
    loop $again
      local.get $sum local.get $saved i32.add local.set $sum
      ${update}
      local.get 1 i32.const 1 i32.sub local.tee 1 br_if $again
    end
    i32.const -3 local.set 0 local.get $sum local.get 0)`;
  await fs.writeFile(pathname, `(module
    (type $box (struct (field (mut i32))))
    (tag $stop)
    (func $maybe (param i32) local.get 0 if throw $stop end)
    ;; Only a write inside the loop can reach the next iteration's read.
    ${loop('stable', '')}
    ${loop('clobber', 'i32.const 91 local.set 0')}
    (func (export "nullable") (param externref externref) (result externref) (local externref)
      local.get 0 local.tee 2 ref.is_null
      if (result externref) local.get 1 else local.get 2 end)
    (func (export "alias") (param i32 i32) (result i32 i32) (local (ref null $box) (ref null $box))
      local.get 0 struct.new $box local.tee 2 local.set 3
      local.get 3 struct.get $box 0
      local.get 2 local.get 1 struct.set $box 0
      local.get 3 struct.get $box 0)
    ;; The unreachable END after BR supplies no second entry to the handler.
    (func (export "pair") (param i64 i32) (result i64 i64 i64) (local i64)
      local.get 0 i64.const 1 i64.add local.tee 0 local.tee 2
      block $done (result i64)
        block $caught
          try_table (catch $stop $caught) local.get 1 call $maybe end
          local.get 2 br $done
        end
        local.get 2 i64.const 1 i64.add
      end local.get 0)
    (func (export "side") (param i32 i32 i32) (result i32)
      block $done block $copy local.get 0 br_table $done $copy end
        local.get 1 local.set 2
      end local.get 2)
    (func (export "overwrite") (param i32 i32 i32) (result i32)
      local.get 1 local.set 2 local.get 0 if i32.const -1 local.set 2 end local.get 2)
    (func (export "bypass") (param i32 i32 i32) (result i32)
      block $caught
        try_table (catch $stop $caught)
          local.get 0 call $maybe local.get 1 local.set 2
        end
      end local.get 2)
    (func (export "handler") (param i32 i32 i32) (result i32)
      local.get 1 local.set 2
      block $caught
        try_table (catch $stop $caught)
          local.get 0 if i32.const 91 local.set 1 i32.const 1 call $maybe unreachable end
          local.get 2 return
        end unreachable
      end local.get 2)
    ;; A -> B -> C cannot redirect C to A after A changes. Then swap A and C.
    (func (export "chain") (param i32 i32 i32) (result i32 i32 i32 i32)
      local.get 0 local.set 1 local.get 1 local.set 2
      i32.const 91 local.set 0 local.get 0 local.get 2
      local.get 0 local.set 1 local.get 2 local.set 0 local.get 1 local.set 2
      local.get 0 local.get 2)
    (func (export "initialized") (param i32) (result i32 i32) (local (ref $box) (ref $box) anyref)
      local.get 0 struct.new $box local.tee 1 local.set 2
      local.get 2 local.set 3 local.get 2 struct.get $box 0
      local.get 3 ref.cast (ref $box) struct.get $box 0)
    (func (export "clear") (param externref externref externref) (result externref externref externref)
      ref.null extern local.tee 0 local.tee 1 local.set 2 local.get 0 local.get 1 local.get 2)
    ;; A search ending after the first read has only a partial proof.
    (func (export "distant") (param i32 i32) (result i32 i32)
      local.get 0 local.set 1 local.get 1 ${'nop '.repeat(1024)}
      i32.const -1 local.set 0 local.get 1))`);
} else if (mode === 'verify-linked-copies') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    for (const name of ['stable', 'clobber']) {
      for (const n of [1, 4]) assert.deepEqual(entries[name](7, n), [n, 7 * n, -3]);
    }
    const a = {}, b = {};
    for (const value of [null, a, false, 0]) assert.equal(entries.nullable(value, b), value ?? b);
    assert.deepEqual(entries.alias(11, -7), [11, -7]);
    for (const flag of [0, 1]) {
      assert.deepEqual(entries.pair(8n, flag), [9n, flag ? 10n : 9n, 9n]);
      assert.equal(entries.side(flag, 17, 29), flag ? 17 : 29);
      assert.equal(entries.overwrite(flag, 17, 29), flag ? -1 : 17);
      assert.equal(entries.bypass(flag, 17, 29), flag ? 29 : 17);
      assert.equal(entries.handler(flag, 17, 29), 17);
    }
    assert.deepEqual(entries.chain(7, 17, 29), [91, 7, 7, 91]);
    assert.deepEqual(entries.initialized(-7), [-7, -7]);
    assert.deepEqual(entries.clear(a, b, 0), [null, null, null]);
    assert.deepEqual(entries.distant(7, 17), [7, 7]);
  }
} else if (mode === 'prepare-linked-exits') {
  const step = (name, transfer, prefix = '') => `(func $${name} (export "${name}") (type $step)
    local.get 0 i32.eqz if i32.const 37 i64.const -1 return end
    local.get 0 i32.const 1 i32.and if local.get 0 i32.const 1 i32.sub ${transfer} end
    ${prefix} local.get 0 i32.const 1 i32.sub ${transfer})`;
  const finish = terminal => `
    local.get 0 if i32.const 3 call $observe drop ${terminal} end
    i32.const 1 call $observe drop
    i32.const 3 call $observe drop ${terminal}`;
  const tuple = 'local.get 1 i64.extend_i32_s local.get 1 call $observe';
  const guarded = 'local.get 1 call $observe i32.const 10 i32.add return';
  const checks = (tail, start = 1) => [0, 1, 2].map(n =>
    `local.get 0 i32.const ${start + n} i32.eq if ${tail} return end`).join('\n');
  await fs.writeFile(pathname, `(module
    (type $step (func (param i32) (result i32 i64)))
    (tag $fail (export "fail") (param i32))
    (global $ticks (export "ticks") (mut i32) (i32.const 0))
    (func $observe (param i32) (result i32)
      global.get $ticks i32.const 1 i32.add global.set $ticks
      local.get 0 i32.const 0 i32.lt_s if local.get 0 throw $fail end local.get 0)
    ;; Catches use the enclosing depth. Only the two function targets
    ;; in this table cross the boundary to a wider depth encoding.
    (func (export "guards") (param i32 i32) (result i32)
      try_table (catch $fail 0) local.get 0 call $observe drop end
      ${checks('i32.const 0')}
      block $inner (result i32)
        ${'block '.repeat(126)}
        local.get 0 i32.eqz if i32.const 0 return end
        i32.const 41 local.get 1 br_table 127 $inner 127
        ${'end unreachable '.repeat(126)}
      end local.get 0 i32.add)
    ;; One return discards a surplus value. The other path changes
    ;; the argument and falls through with exactly the result tuple.
    (func (export "tuple") (param i32 i32) (result i64 i32)
      local.get 0 if i32.const 71 ${tuple} return end
      i32.const 5 local.set 1 ${tuple})
    (func (export "cast") (param i32 externref i32) (result eqref)
      i32.const 74 ref.i31 local.get 1 br_on_null 0 drop drop
      local.get 2 if (result eqref) local.get 2 ref.i31 else ref.null eq end
      br_on_cast 0 eqref (ref i31) drop
      ${checks('i32.const 31 ref.i31')}
      ${checks('i32.const 43 ref.i31', 4)}
      i32.const 43 ref.i31)
    (func (export "void") (param i32 i32)
      loop $again
        i32.const 1 call $observe drop
        local.get 0 i32.const 1 i32.sub local.tee 0 if br $again end
      end
      local.get 1 i32.const 1 i32.eq if return end
      local.get 1 i32.const 2 i32.eq if br 1 end
      local.get 1 if br 0 end
      local.get 1 i32.const 3 i32.eq if i32.const 1 call $observe drop return end
      i32.const 1 call $observe drop
      i32.const 1 call $observe drop)
    (table 1 funcref) (elem (i32.const 0) func $indirect)
    ${step('direct', 'return_call $direct')}
    ;; The final indirect transfer discards an operand below its argument and selector.
    ${step('indirect', 'i32.const 0 return_call_indirect (type $step)', 'i32.const 77')}
    ${step('reference', 'ref.func $reference return_call_ref $step')}
    (func (export "trap") (param i32) ${finish('unreachable')})
    (func (export "rethrow") (param i32) (local $saved exnref)
      block $caught (result exnref)
        try_table (catch_all_ref $caught) local.get 0 throw $fail end unreachable
      end local.set $saved ${finish('local.get $saved throw_ref')})
    (func (export "handler") (param i32 i32) (result i32)
      block $caught (result i32)
        try_table (catch $fail $caught) local.get 0 if ${guarded} end end
        ${guarded}
      end i32.const 1 i32.add)
    ;; The common bytes need an incoming operand or an initialization
    ;; that is only known inside the original control frame.
    (func (export "input") (param i32) (result i32)
      i32.const 19 local.get 0 if (param i32) (result i32)
        i32.const 7 i32.sub i32.const 3 i32.mul return
      end i32.const 11 i32.sub i32.const 7 i32.sub i32.const 3 i32.mul)
    (func (export "initialized") (param i32 externref) (result externref) (local (ref extern))
      local.get 1 ref.as_non_null local.set 2 ${checks('local.get 2')} ref.null extern)
    (func (export "simd") (param i32) (result i32)
      ${checks('v128.const i32x4 7 11 13 15 i32x4.extract_lane 1')} i32.const 37))`);
} else if (mode === 'verify-linked-exits') {
  for (const file of [pathname, optimizedPath]) {
    const {instance: {exports: entries}} = await WebAssembly.instantiate(await fs.readFile(file));
    const {ticks, fail} = entries, ref = {};
    const raised = n => error => error instanceof WebAssembly.Exception &&
      error.is(fail) && error.getArg(fail, 0) === n;
    for (const n of [-1, 0, 1, 2, 3, 4, 5, 6, 7]) {
      for (const target of [0, 1, 2]) {
        assert.equal(entries.guards(n, target), n < 0 ? n : n <= 3 ? 0 : target === 1 ? 41 + n : 41);
      }
      const matched = n >= 1 && n <= 3;
      assert.equal(entries.cast(n, null, 17), 74);
      assert.equal(entries.cast(n, ref, 17), 17);
      assert.equal(entries.cast(n, ref, 0), matched ? 31 : 43);
      assert.equal(entries.initialized(n, ref), matched ? ref : null);
      assert.equal(entries.simd(n), matched ? 11 : 37);
    }
    assert.throws(() => entries.initialized(0, null), WebAssembly.RuntimeError);
    for (const flag of [0, 1]) {
      for (const name of ['trap', 'rethrow']) {
        ticks.value = 0;
        assert.throws(() => entries[name](flag), name === 'trap' ? WebAssembly.RuntimeError : raised(flag));
        assert.equal(ticks.value, flag ? 1 : 2);
      }
      ticks.value = 0;
      assert.deepEqual(entries.tuple(flag, 13), flag ? [13n, 13] : [5n, 5]);
      assert.equal(ticks.value, 1);
      assert.equal(entries.input(flag), flag ? 36 : 3);
      assert.equal(entries.handler(flag, 4), 14);
      if (flag) assert.equal(entries.handler(flag, -5), -4);
      else assert.throws(() => entries.handler(flag, -5), raised(-5));
      assert.equal(ticks.value, 3);
    }
    for (const n of [0, 1, 2, 3]) {
      ticks.value = 0;
      entries.void(4, n);
      assert.equal(ticks.value, n === 0 ? 6 : n === 3 ? 5 : 4);
    }
    for (const name of ['direct', 'indirect', 'reference']) assert.deepEqual(entries[name](125000), [37, -1n]);
  }
} else if (mode === 'prepare-linked-operands') {
  await fs.writeFile(pathname, `(module
    (tag $stop)
    (global $ticks (export "ticks") (mut i32) (i32.const 0))
    (func $produce (param i32) (result i32)
      global.get $ticks i32.const 1 i32.add global.set $ticks
      local.get 0 i32.const 1 i32.eq if throw $stop end
      i32.const 84 local.get 0 i32.div_s)
    (func $consume (param i32 i32 i32) (result i32)
      local.get 0 i32.const 2 i32.eq if throw $stop end
      local.get 1 local.get 2 i32.sub)
    ;; Only the handler needs the assignment. A throw in $produce still sees the old value.
    (func (export "transfer") (param $which i32) (param i32) (result i32) (local $x i32)
      local.get 1 local.set $x
      block $caught
        try_table (catch $stop $caught)
          local.get $which call $produce local.set $x
          local.get $which i32.const 100 local.get $x call $consume return
        end unreachable
      end local.get $x)
    (func (export "live") (param $x i32) (param $y i32) (result i32 i32 externref i32 i32)
      i32.const 91
      local.get $x local.get $y i32.const 2 i32.mul i32.sub local.set $x
      local.get $y ref.null extern i32.const 80 local.get $x i32.sub local.get $x)
    ;; The first reload also supplies the next assignment.
    (func (export "dead") (param i32 i32) (result i32 i32) (local $x i32)
      local.get 0 local.set $x local.get 1 local.get $x
      local.set 0 i32.const 21 local.get 0 i32.sub)
    ;; Moving any of these reads too early changes its value.
    (func (export "mutate") (param i32 i32) (result i32 i32 i32 i32 i32 i32)
      i32.const 13 local.tee 0 i32.const 3 i32.add local.set 1 local.get 0 local.get 1
      i32.const 33 i32.const 45 local.set 0 local.set 1 local.get 0 local.get 1
      i32.const 4 call $produce local.set 1 global.get $ticks local.get 1)
    (func (export "inherited") (param i32 i32 i32) (result i32 i32)
      local.get 0 block (param i32) (result i32 i32)
        i32.const 5 i32.sub local.set 0 local.get 1 local.get 0
        local.get 2 br_if 0
        local.set 1 i32.const 17 local.get 1 i32.sub
      end)
    (func (export "refs") (param externref) (result externref externref externref externref)
      (local $x (ref extern))
      local.get 0 ref.as_non_null local.set $x ref.null extern local.get $x
      ref.null extern local.set 0 local.get $x local.get 0)
    (func $pair (result i32 i32) i32.const 17 i32.const 19)
    (func (export "multiple") (result i32 i32 i32) (local i32)
      call $pair local.set 0 i32.const 23 local.get 0))`);
} else if (mode === 'verify-linked-operands') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.deepEqual(entries.live(31, 7), [91, 7, null, 63, 17]);
    assert.deepEqual(entries.dead(12, 35), [35, 9]);
    assert.deepEqual(entries.inherited(31, 7, 1), [7, 26]);
    assert.deepEqual(entries.inherited(31, 7, 0), [7, -9]);
    assert.throws(() => entries.refs(null), WebAssembly.RuntimeError);
    const ref = {};
    assert.deepEqual(entries.refs(ref), [null, ref, ref, null]);
    assert.deepEqual(entries.multiple(), [17, 23, 19]);
    assert.deepEqual(entries.mutate(5, 6), [13, 16, 45, 33, 1, 21]);
    assert.throws(() => entries.transfer(0, 37), WebAssembly.RuntimeError);
    assert.equal(entries.ticks.value, 2);
    for (const [which, result] of [[1, 37], [2, 42], [3, 72]]) {
      const before = entries.ticks.value;
      assert.equal(entries.transfer(which, 37), result);
      assert.equal(entries.ticks.value - before, 1);
    }
  }
} else if (mode === 'prepare-linked-tails') {
  const sample = (name, body, tail = 'i32.const 41 return') => `(func (export "${name}") (param i32) (result i32)
    block $out block $next ${body} end ${tail} end i32.const 42)`;
  await fs.writeFile(pathname, `(module
    (tag $stop)
    (global $ticks (export "ticks") (mut i32) (i32.const 0))
    (func $tick (param i32)
      global.get $ticks i32.const 1 i32.add global.set $ticks
      local.get 0 if throw $stop end)
    ;; Moving the last branch across the nested scopes widens its depth operand.
    (func (export "direct") (param i32) (result i32)
      block $result (result i32)
        block block $next
          ${'block '.repeat(127)} i32.const 19 local.get 0 br_if $result br $next
          ${'end '.repeat(127)} unreachable
        end i32.const 23 br $result
        end unreachable
      end)
    (func (export "conditional") (param i32 i32) (result i32) (local $i i32)
      block $caught
        try_table (catch $stop $caught)
          block $result (result i32)
            block block $next
              loop $again
                local.get $i i32.const 1 i32.add local.tee $i i32.const 2 i32.lt_u br_if $again
                i32.const 17 local.get 0 br_if $next br $result
              end unreachable
            end local.get 1 call $tick i32.const 40 local.get $i i32.add br $result
            end unreachable
          end return
        end unreachable
      end i32.const 99)
    ;; Removing both nested scopes changes the owner of the inner branch.
    (func (export "nested") (param i32) (result i32)
      block $result (result i32)
        block $caught block $next block $early
          try_table (catch $stop $caught)
            local.get 0 i32.eqz if throw $stop end
          end
          local.get 0 i32.const 1 i32.eq br_if $next br $early
        end i32.const 77 br $result
        end i32.const 88 br $result
        end i32.const 65
      end i32.const 9 i32.add)
    ;; Both incorrect moves would validate, but change the return value or handler.
    (func (export "prefix") (result i32)
      block i32.const 51 block $next i32.const 52 br $next end return end unreachable)
    (func (export "handler") (result i32)
      block $caught
        try_table (catch $stop $caught)
          block $inner block $next
            try_table (catch $stop $inner) br $next end unreachable
          end i32.const 1 call $tick i32.const 71 return
          end i32.const 72 return
        end unreachable
      end i32.const 73)
    ${sample('table', 'local.get 0 i32.const 1 i32.eq br_if $next local.get 0 br_table $next $out')}
    ${sample('caught', `try_table (catch $stop $next) local.get 0 i32.eqz if throw $stop end end
                       local.get 0 i32.const 1 i32.eq br_if $next br $out`)}
    ${sample('fallIn', 'local.get 0 br_if $next nop')}
    ${sample('fallOut', 'local.get 0 br_if $next i32.const 43 return', 'nop')}
    ${sample('interior', 'block br $next end i32.const 43 return', 'local.get 0 br_if $out i32.const 41 return')}
    ${sample('chain', 'block block $first local.get 0 br_if $first i32.const 43 return end br $next end unreachable')})`);
} else if (mode === 'verify-linked-tails') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.equal(entries.prefix(), 51);
    assert.equal(entries.handler(), 73);
    assert.equal(entries.ticks.value, 1);
    for (const x of [0, 1, 7, -3]) {
      assert.equal(entries.direct(x), x ? 19 : 23);
      assert.equal(entries.nested(x), x === 0 ? 74 : x === 1 ? 97 : 86);
      for (const fail of [0, 1]) {
        const before = entries.ticks.value;
        assert.equal(entries.conditional(x, fail), x ? (fail ? 99 : 42) : 17);
        assert.equal(entries.ticks.value - before, x ? 1 : 0);
      }
      assert.equal(entries.table(x), x === 0 || x === 1 ? 41 : 42);
      assert.equal(entries.caught(x), x === 0 || x === 1 ? 41 : 42);
      assert.equal(entries.fallIn(x), 41);
      assert.equal(entries.fallOut(x), x ? 42 : 43);
      assert.equal(entries.interior(x), x ? 42 : 41);
      assert.equal(entries.chain(x), x ? 41 : 43);
    }
  }
} else if (mode === 'prepare-linked-dispatch') {
  const jump = id => `i32.const ${id} local.set $pc br $again`;
  const tick = 'local.get $n i32.const 1 i32.add local.set $n';
  const finish = 'local.get $n return';
  // Put targets before their predecessors. State zero starts execution.
  function dispatch(name, cases, {before = '', header = '', after = 'i32.const -90',
                                  param = '$x', table} = {}) {
    const labels = cases.map((_, i) => '$c' + i);
    return `(func (export "${name}") (param ${param} i32) (result i32)
      ${param === '$pc' ? '' : '(local $pc i32)'} (local $n i32)
      ${before}
      loop $again
        ${header}
        block $default
          ${labels.map(label => 'block ' + label).join(' ')}
          local.get $pc br_table ${table ?? labels.join(' ') + ' $default'}
          ${cases.slice().reverse().map(code => 'end\n' + code).join('\n')}
        end
      end
      ${after})`;
  }
  await fs.writeFile(pathname, `(module
    (tag $stop)
    (func $raise throw $stop)
    ${dispatch('chain', Array.from({length: 130}, (_, i) => tick + ' ' + (i === 129 ? finish : jump(i + 1))))}
    ${dispatch('forward', [
      `local.get $x if i64.const 777 ${tick} ${jump(1)} end i32.const 30 br $out`,
      `${tick} i32.const 40 br $out`
    ], {before: 'block $out (result i32)', after: 'unreachable end local.get $n i32.add'})}
    ${dispatch('parameter', [jump(1), 'i32.const 45 return', 'i32.const 46 return'], {param: '$pc'})}
    ${dispatch('read', [jump(1), 'br $default'], {after: 'local.get $pc'})}
    ${dispatch('header', [jump(1), finish], {header: tick})}
    ${dispatch('alias', [jump(2), 'i32.const 11 return'], {table: '$c0 $c1 $c1 $default'})}
    ${dispatch('fallthrough', [`local.get $x if ${jump(2)} end ${jump(1)}`, tick + ' ' + finish, tick])}
    ${dispatch('second', [`local.get $x if ${jump(2)} end ${jump(1)}`, tick + ' ' + finish, tick + ' br $c1'])}
    ${dispatch('handler', [`try_table (catch $stop $default) ${jump(1)} end unreachable`,
                            'call $raise i32.const 77 return'],
      {before: 'block $caught try_table (catch $stop $caught)', after: 'i32.const 55 return end end i32.const 56'})}
    ${dispatch('reentry', [tick + ' ' + jump(1), 'br $out'], {
      before: 'loop $outer block $out',
      after: 'end local.get $x if i32.const 0 local.set $x br $outer end end local.get $n'
    })}
    ${dispatch('trap', [jump(1), 'i32.const 20 local.get $x i32.div_s return'])})`);
} else if (mode === 'verify-linked-dispatch') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.equal(entries.chain(0), 130);
    assert.equal(entries.forward(0), 30);
    assert.equal(entries.forward(1), 42);
    assert.equal(entries.parameter(2), 46);
    assert.equal(entries.parameter(-1), -90);
    assert.equal(entries.read(0), 1);
    assert.equal(entries.header(0), 2);
    assert.equal(entries.alias(0), 11);
    for (const x of [0, 1]) {
      assert.equal(entries.fallthrough(x), x + 1);
      assert.equal(entries.second(x), x + 1);
    }
    assert.equal(entries.handler(0), 56);
    assert.equal(entries.reentry(1), 1);
    assert.throws(() => entries.trap(0), WebAssembly.RuntimeError);
    assert.equal(entries.trap(4), 5);
  }
} else if (mode === 'prepare-linked-loops') {
  const steps = (slot, label, prefix = '') => Array.from({length: 8}, (_, i) => `
    local.get ${slot} i32.const ${i} i32.eq if
      i64.const 91 ${prefix} call $tick i32.const ${i + 1} local.set ${slot} br ${label}
    end`).join('\n');
  await fs.writeFile(pathname, `(module
    (tag $stop)
    (global $ticks (mut i32) (i32.const 0))
    (global $limit (mut i32) (i32.const 0))
    (func $tick
      global.get $ticks i32.const 1 i32.add global.set $ticks
      global.get $ticks global.get $limit i32.eq if throw $stop end)
    (func (export "nested") (param $a i32) (param $early i32) (param $limit i32)
          (result i32 i32 i32) (local $b i32)
      i32.const 0 global.set $ticks local.get $limit global.set $limit
      block $done
        try_table (catch $stop $done)
          loop $outer
            loop $inner
              local.get $b local.get $early i32.eq br_if $done
              ${steps('$b', '$inner')}
              ${steps('$a', '$outer', 'i32.const 0 local.set $b')}
            end
          end
        end
      end
      local.get $a local.get $b global.get $ticks)
    (func (export "handler") (param $n i32) (result i32 i32)
      i32.const 0 global.set $ticks i32.const 4 global.set $limit
      block $caught
        loop $again
          try_table (catch $stop $caught)
            ${steps('$n', '$again')}
          end
        end
      end
      local.get $n global.get $ticks)
    (func (export "mixed") (param $n i32) (result i32)
      i32.const 0 global.set $limit
      loop $again
        local.get $n i32.eqz if
          i32.const 1 local.set $n i32.const 1 br_if $again
        end
        local.get $n i32.const 1 i32.eq if
          i32.const 2 local.set $n i32.const 0 br_table $again $again
        end
        try_table (catch $stop $again)
          local.get $n i32.const 2 i32.eq if
            i32.const 3 local.set $n throw $stop
          end
        end
        ${steps('$n', '$again')}
      end
      local.get $n))`);
} else if (mode === 'verify-linked-loops') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.deepEqual(entries.nested(0, -1, 0), [8, 8, 80]);
    assert.deepEqual(entries.nested(0, 0, 0), [0, 0, 0]);
    assert.deepEqual(entries.nested(2, 5, 0), [2, 5, 5]);
    assert.deepEqual(entries.nested(0, -1, 9), [0, 0, 9]);
    assert.deepEqual(entries.nested(0, -1, 11), [1, 1, 11]);
    assert.deepEqual(entries.handler(0), [3, 4]);
    assert.deepEqual(entries.handler(7), [8, 1]);
    assert.equal(entries.mixed(0), 8);
  }
} else if (mode === 'prepare-linked-storage') {
  const discardStore = (name, write) => `(func (export "${name}") (param i32) (result i32)
    (local $unused i32)
    block $caught
      try_table (catch $fail $caught)
        call $increment ${write}
        local.get 0 call $maybe-throw
        i32.const 17 return
      end
      unreachable
    end
    i32.const 31)`;
  // Every short index has at least four uses. Moving the counter pays
  // only when both export aliases count alongside its three instructions.
  const slots = Array.from({length: 127}, (_, i) => `$slot${i}`);
  await fs.writeFile(pathname, `(module
    (global $host (export "host") (mut i32) (i32.const 19))
    ${slots.map(slot => `(global ${slot} i64 (i64.const -1))`).join('\n')}
    (global $counter (export "counter") (export "alias") (mut i32) (i32.const 23))
    (func (export "sum") (result i64)
      i64.const 0
      ${slots.map(slot => `global.get ${slot} i64.add\n`.repeat(4)).join('')})
    (func (export "bump") (result i32)
      global.get $counter i32.const 1 i32.add global.set $counter
      global.get $counter global.get $host i32.add)
    (tag $fail)
    (tag $stop)
    (type $thrower (func (param i32)))
    (func $maybe-throw (export "maybe-throw") (type $thrower)
      local.get 0 if throw $fail end)
    (table 1 funcref) (elem (i32.const 0) $maybe-throw)
    (func (export "retain") (param i32 externref) (result externref externref)
      (local $saved externref) (local $first externref)
      block $caught
        try_table (catch $fail $caught)
          local.get 1 local.set $saved
          local.get 0 call $maybe-throw
          local.get $saved local.set $first
        end
      end
      local.get $first local.get $saved)
    (func (export "keepAcross") (param i32 i32) (result i32) (local $saved i32)
      block $done (result i32)
        i32.const 45 local.set $saved
        local.get 0 local.get 1 br_if $done
        drop local.get $saved
      end)
    ;; An older operand supplies a branch argument, even though the saved
    ;; local has the same type. A retained operand must never obscure it.
    (func (export "olderArgument") (param i32 i32) (result i32) (local $saved i32)
      block $done (result i32)
        local.get 0 i32.const 45 local.set $saved
        local.get 1 br_if $done
        local.get $saved i32.add
      end)
    (func (export "olderReference") (param i32 externref) (result i32 externref) (local $saved i32)
      block $done (result i32 externref)
        local.get 0 i32.const 29 local.set $saved
        local.get 1 br_on_non_null $done
        local.get $saved i32.add ref.null extern
      end)
    (func (export "writtenOperand") (param i32 i32) (result i32 i32) (local i32)
      i32.const 7 local.tee 0 i32.const 8 i32.add local.set 2
      local.get 0 local.get 2 i32.sub
      i32.const 13 local.tee 0 i32.const 2 i32.mul local.set 2
      local.get 1 local.get 2 i32.sub)
    (func (export "merge") (param i32 externref externref) (result externref)
      local.get 0 if
        local.get 0 i32.const 1 i32.eq if
          ref.null extern local.set 1
        else
          local.get 2 local.set 1
        end
      else
        local.get 1 local.set 1
      end
      local.get 1)
    (func (export "skipStore") (param i32 i32) (result i32)
      local.get 0 if $join
        i32.const 91 local.get 0 i32.const 1 i32.eq br_if $join
        local.set 1
      else
        i32.const 7 local.set 1
      end
      local.get 1)
    (func (export "overwrite") (param i32 i32) (result i32)
      (local $saved i32)
      local.get 0 local.set $saved
      local.get 1 local.tee $saved drop
      local.get $saved)
    (func $increment (result i32)
      global.get $host i32.const 1 i32.add global.set $host global.get $host)
    ${discardStore('deadSet', 'local.set $unused')}
    ${discardStore('deadTee', 'local.tee $unused i32.const 3 i32.add global.set $host')}
    (func (export "discard") (param i32) (result i32)
      local.get 0 local.tee 0 drop
      ref.null extern drop i64.const 77 drop
      i32.const 100 call $increment local.tee 0 i32.sub
      call $increment local.tee 0 drop)
    (func (export "trap") (param i32)
      i32.const 1 local.get 0 i32.div_s local.tee 0 drop)
    (func (export "backedge") (param i32) (result i32)
      (local $n i32)
      loop $again
        local.get $n i32.const 1 i32.add local.tee $n global.set $host
        local.get 0 i32.const 1 i32.sub local.set 0
        local.get 0 br_if $again
      end
      global.get $host)
    (func (export "landing") (param i32 i32) (result i32)
      (local $saved i32)
      block $caught
        try_table (catch $fail $caught)
          local.get 0 local.tee $saved drop
          local.get 1 ref.func $maybe-throw call_ref $thrower
          i32.const 7 return
        end
      end
      local.get $saved)
    ;; No extra locals to coalesce. Only the handler sees the assignment.
    (func (export "saveResult") (param i32 i32) (result i32)
      block $caught
        try_table (catch $fail $caught)
          call $increment local.tee 0 drop
          local.get 1 call $maybe-throw
          i32.const 7 return
        end
      end
      local.get 0)
    ;; Only exceptional exits read these locals. The second call can
    ;; still expose $saved after $other receives a different value.
    (func (export "handlerWrites") (param $which i32) (result i32)
      (local $saved i32) (local $other i32)
      block $outer
        try_table (catch $stop $outer)
          block $inner
            try_table (catch $fail $inner)
              i32.const 11 local.set $saved
              local.get $which i32.const 1 i32.eq call $maybe-throw
              i32.const 12 local.tee $saved i32.const 10 i32.add local.set $other
              local.get $which i32.const 2 i32.eq i32.const 0 call_indirect (type $thrower)
              local.get $which i32.const 3 i32.eq if throw $stop end
              i32.const -1 return
            end
            unreachable
          end
          local.get $saved return
        end
        unreachable
      end
      local.get $other)
    ;; The write occurs after the first throw. Only the rethrow can expose it.
    (func (export "rethrow") (param i32) (result i32)
      (local $saved i32)
      block $outer (result exnref)
        try_table (catch_ref $fail $outer)
          block $inner (result exnref)
            try_table (catch_all_ref $inner) throw $fail end unreachable
          end
          local.get 0 i32.const 1 i32.add local.set $saved
          throw_ref
        end unreachable
      end
      drop local.get $saved)
    ;; Many distinct landings exercise conservative liveness when the
    ;; optimizer cannot afford edges from every call to every handler.
    (func (export "manyHandlers") (param $which i32) (result i32)
      (local $saved i32)
      ${Array.from({length: storageHandlerCount}, (_, i) => `
        block $next
          block $caught
            try_table (catch $fail $caught)
              i32.const ${100 + i} local.set $saved
              local.get $which i32.const ${i} i32.eq call $maybe-throw
            end
            br $next
          end
          local.get $saved return
        end`).join('')}
      i32.const -1)
    (func (export "handlerLoop") (param i32) (result i32)
      (local $staged i32) (local $saved i32)
      local.get 0 local.set $staged
      loop $again
        global.get $host i32.eqz if local.get $saved return end
        try_table (catch $fail $again)
          i32.const 0 global.set $host
          local.get $staged local.tee $saved call $maybe-throw
        end
      end
      i32.const -1)
    (func (export "branch-read") (param i32 externref) (result i32)
      (local $saved i32)
      block $read (result externref)
        local.get 0 local.tee $saved drop
        local.get 1 br_on_non_null $read
        i32.const 7 return
      end
      drop local.get $saved)
    (func (export "clear") (param externref externref externref) (result externref externref)
      ref.null extern local.tee 0 local.tee 1 drop
      ref.null extern local.tee 2 local.tee 2 local.set 2
      local.get 1 local.get 2)
    (func (export "initialize") (param externref) (result externref)
      (local $saved (ref extern))
      local.get 0 ref.as_non_null local.tee $saved return
      local.get $saved drop)
    (func (export "crossing") (param i32 i32) (result i32)
      (local $x i32) (local $y i32)
      local.get 0 local.set $x
      local.get 1 local.set $y
      local.get $x global.set $host
      local.get $y)
    (func (export "nested") (param i32 i32 i32) (result i32)
      (local $x i32) (local $y i32)
      local.get 0 local.set $x
      local.get 1 local.set $y
      block $caught
        try_table (catch $fail $caught)
          local.get 2 call $maybe-throw
          i32.const 5 if br $caught end
        end
      end
      local.get $y global.set $host
      local.get $x)
    (func (export "arms") (param i32 i32 i32) (result i32 i32)
      (local $x i32) (local $y i32)
      local.get 0 local.set $x
      local.get 1 local.set $y
      local.get 2 if
        i32.const 7 local.set $x
      else
        i32.const 11 local.tee $y drop
      end
      local.get $x local.get $y)
    (func (export "block-inherited") (param i32 i32) (result i32 i32)
      (local $saved i32)
      local.get 0 local.get 1 local.set $saved
      block (param i32)
        local.get 0 i32.eqz br_if 0
        global.set $host
      end
      local.get $saved global.get $host)
    (func (export "consumes-inherited") (param i32 i32) (result i32 i32)
      (local $saved i32)
      local.get 0 local.get 1 local.set $saved
      i32.const 2 i32.add
      local.get $saved)
    (func (export "vector-inherited") (param i32 i32) (result i32 i32)
      (local $saved i32)
      local.get 0 local.get 1 local.set $saved
      i32x4.splat i32x4.neg i32x4.extract_lane 1
      local.get $saved))`);
} else if (mode === 'verify-linked-storage') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.equal(entries.sum(), -127n * 4n);
    // Two JS wrappers may refer to the same mutable Wasm global.
    entries.counter.value = 41;
    assert.equal(entries.alias.value, 41);
    entries.alias.value = 23;
    assert.equal(entries.bump(), 43);
    entries.host.value = 91;
    assert.equal(entries.bump(), 116);
    assert.equal(entries.host.value, 91);
    entries.alias.value = 12;
    assert.equal(entries.counter.value, 12);
    assert.equal(entries.bump(), 104);
    assert.equal(entries.alias.value, 13);
    const value = {};
    assert.deepEqual(entries.retain(0, value), [value, value]);
    assert.deepEqual(entries.retain(1, value), [null, value]);
    assert.equal(entries.keepAcross(9, 0), 45);
    assert.equal(entries.keepAcross(9, 1), 9);
    assert.equal(entries.olderArgument(9, 0), 54);
    assert.equal(entries.olderArgument(9, 1), 9);
    assert.deepEqual(entries.olderReference(9, null), [38, null]);
    assert.deepEqual(entries.olderReference(9, value), [9, value]);
    assert.deepEqual(entries.writtenOperand(77, 11), [-8, -15]);
    const replacement = {};
    assert.equal(entries.merge(0, value, replacement), value);
    assert.equal(entries.merge(1, value, replacement), null);
    assert.equal(entries.merge(2, value, replacement), replacement);
    assert.equal(entries.skipStore(0, 17), 7);
    assert.equal(entries.skipStore(1, 17), 17);
    assert.equal(entries.skipStore(2, 17), 91);
    assert.equal(entries.overwrite(19, 91), 91);
    entries.host.value = 7;
    assert.equal(entries.discard(30), 92);
    assert.equal(entries.host.value, 9);
    assert.throws(() => entries.trap(0), WebAssembly.RuntimeError);
    assert.equal(entries.backedge(5), 5);
    assert.equal(entries.landing(91, 0), 7);
    assert.equal(entries.landing(91, 1), 91);
    entries.host.value = 11;
    assert.equal(entries.saveResult(91, 0), 7);
    assert.equal(entries.saveResult(91, 1), 13);
    assert.equal(entries.host.value, 13);
    for (const flag of [0, 1]) {
      entries.host.value = 7;
      assert.equal(entries.deadSet(flag), flag ? 31 : 17);
      assert.equal(entries.host.value, 8);
      assert.equal(entries.deadTee(flag), flag ? 31 : 17);
      assert.equal(entries.host.value, 12);
    }
    for (const [which, result] of [[0, -1], [1, 11], [2, 12], [3, 22]]) {
      assert.equal(entries.handlerWrites(which), result);
    }
    assert.equal(entries.rethrow(41), 42);
    for (let i = 0; i < storageHandlerCount; i++) assert.equal(entries.manyHandlers(i), 100 + i);
    assert.equal(entries.manyHandlers(-1), -1);
    entries.host.value = 1;
    assert.equal(entries.handlerLoop(37), 37);
    assert.equal(entries.handlerLoop(37), 0);
    entries.host.value = 1;
    assert.equal(entries.handlerLoop(0), -1);
    assert.equal(entries['branch-read'](91, null), 7);
    assert.equal(entries['branch-read'](91, value), 91);
    assert.deepEqual(entries.clear(value, value, value), [null, null]);
    assert.equal(entries.initialize(value), value);
    assert.equal(entries.crossing(19, 91), 91);
    assert.equal(entries.host.value, 19);
    for (const flag of [0, 1]) {
      entries.host.value = 0;
      assert.equal(entries.nested(19, 91, flag), 19);
      assert.equal(entries.host.value, 91);
      assert.deepEqual(entries.arms(19, 91, flag), flag ? [7, 91] : [19, 11]);
    }
    assert.deepEqual(entries['block-inherited'](19, 91), [91, 19]);
    assert.deepEqual(entries['block-inherited'](0, 37), [37, 19]);
    assert.deepEqual(entries['consumes-inherited'](19, 91), [21, 91]);
    assert.deepEqual(entries['vector-inherited'](19, 91), [-19, 91]);
  }
  console.log('Native module optimizer: linked storage preserves global identity, operand order, and exception-visible locals.');
} else if (mode === 'prepare-linked-table') {
  await fs.writeFile(pathname, `(module
    (table (export "table") 1 funcref)
    (global (mut i32) (i32.const 7))
    (func $read (export "read") (result i32) global.get 0)
    (func (export "set") (param i32) local.get 0 global.set 0)
    (elem (i32.const 0) func $read))`);
} else if (mode === 'verify-linked-table') {
  for (const path of [pathname, optimizedPath]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(await fs.readFile(path))).exports;
    assert.equal(entries.table.get(0), entries.read);
    assert.equal(entries.read(), 7);
    entries.set(53);
    assert.equal(entries.table.get(0)(), 53);
  }
} else if (mode === 'prepare-linked-slots' || mode === 'verify-linked-slots') {
  // The cheapest short slot has two exports, two reads and one write.
  // The new immutable declaration costs six bytes. Only SMALL's i31
  // prefixes put it over that threshold. Neither PROTECTED nor the
  // comparison operands in BOUNDS should tip a tie into a global load.
  const slots = Array.from({length: 127}, (_, i) => i + 1);
  const tie = 5 + 6, wide = 16, protectedUses = 24;
  if (mode === 'prepare-linked-slots') {
    await fs.writeFile(pathname, `(module
      (global $counter (export "counter") (export "alias") (mut i32) (i32.const -65))
      ${slots.map(i => `(global $s${i} i32 (i32.const ${i}))`).join('\n')}
      (func (export "sum") (result i32) i32.const 0
        ${slots.map(i => `global.get $s${i} i32.add\n`.repeat(6)).join('')})
      (func (export "bump") (param i32) (result i32)
        global.get $counter local.get 0 i32.add global.set $counter global.get $counter)
      (func (export "small") (param i32) (result i32 i32 (ref extern))
        local.get 0 ${'i32.const -65 i32.add '.repeat(tie)}
        i32.const -65 ref.i31 i31.get_u
        i32.const -65 ref.i31 extern.convert_any)
      (func (export "wide") (param i64) (result i64)
        local.get 0 ${'i64.const -65 i64.add '.repeat(wide)})
      (func (export "tie") (result i32) i32.const 0 ${'i32.const 101 i32.add '.repeat(tie)})
      (func (export "bounds") (param i32 i64) (result i32 i32 i64)
        local.get 0 i32.const 101 i32.lt_u
        local.get 1 i64.const 101 i64.ge_s
        local.get 1 ${'i64.const 101 i64.add '.repeat(tie)})
      (func (export "protected") (result i32) i32.const 0 ${'i32.const 101 i32.add '.repeat(protectedUses)}))`);
  } else {
    const original = await fs.readFile(pathname), compact = await fs.readFile(optimizedPath);
    assert.ok(compact.length < original.length, 'Short constants must repay the displaced globals.');
    for (const bytes of [original, compact]) {
      const e = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
      assert.equal(e.counter.value, -65);
      e.alias.value = 42;
      assert.equal(e.bump(7), 49);
      assert.equal(e.counter.value, 49);
      assert.equal(e.alias.value, 49);
      assert.equal(e.sum(), slots.reduce((sum, i) => sum + 6 * i, 0));
      assert.deepEqual(e.small(13), [13 - 65 * tie, 2 ** 31 - 65, -65]);
      assert.equal(e.wide(13n), 13n - 65n * BigInt(wide));
      assert.equal(e.tie(), 101 * tie);
      assert.deepEqual(e.bounds(100, 101n), [1, 1, BigInt(101 * (tie + 1))]);
      assert.deepEqual(e.bounds(-1, -1n), [0, 0, BigInt(101 * tie - 1)]);
      assert.equal(e.protected(), 101 * protectedUses);
    }
  }
} else if (mode === 'prepare-linked-constants') {
  const constants = [
    ['integer', 'i32', 'i32.const 2147483647'],
    ['wide', 'i64', 'i64.const -9223372036854775808'],
    ['immediate', 'i32', 'i32.const -1073741824 ref.i31 i31.get_s'],
    ['external-minimum', '(ref extern)', 'i32.const -1073741824 ref.i31 extern.convert_any'],
    ['external-maximum', '(ref extern)', 'i32.const 1073741823 ref.i31 extern.convert_any'],
    ['external-zero', '(ref extern)', 'i32.const 0 ref.i31 extern.convert_any'],
    ['f32-bits', 'i32', 'f32.const nan:0x412345 i32.reinterpret_f32'],
    ['f64-bits', 'i64', 'f64.const -nan:0x8123456789abc i64.reinterpret_f64'],
    ['negative-zero', 'f64', 'f64.const -0'],
  ];
  await fs.writeFile(pathname, `(module
    (func (export "mixed") (param externref) (result externref i32)
      local.get 0 any.convert_extern extern.convert_any
      i32.const -1073741824 ref.i31 extern.convert_any
      any.convert_extern ref.cast (ref i31)
      i32.const -1073741824 ref.i31 ref.eq)
    ${constants.map(([entry, result, instructions]) => `
      (func (export "${entry}") (result ${Array(16).fill(result).join(' ')})
        ${(instructions + '\n').repeat(16)})`).join('\n')})`);
} else if (mode === 'verify-linked-constants') {
  const original = await fs.readFile(pathname), compact = await fs.readFile(optimizedPath);
  assert.ok(compact.length < original.length, 'The constant pool must repay the complete module cost.');
  for (const bytes of [original, compact]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
    for (const [entry, value] of [
      ['integer', 2147483647], ['wide', -(1n << 63n)], ['immediate', -1073741824],
      ['external-minimum', -1073741824], ['external-maximum', 1073741823], ['external-zero', 0],
      ['f32-bits', 0x7fc12345], ['f64-bits', BigInt.asIntN(64, 0xfff8123456789abcn)],
      ['negative-zero', -0],
    ]) {
      assert.deepEqual(entries[entry](), Array(16).fill(value), entry);
    }
    for (const reference of [null, {}, 0, -17]) {
      const [returned, equal] = entries.mixed(reference);
      assert.equal(returned, reference);
      assert.equal(equal, 1);
    }
  }
  console.log('Native module optimizer: pooled constants preserve integer values, i31 representation, signed zero, and NaN bits.');
} else if (mode === 'prepare-linked-structured') {
  const repeat = emit => Array.from({length: regionCount}, (_, i) => emit(i)).join('\n');
  await fs.writeFile(pathname, `(module
    (tag $fail (export "fail") (param i32))
    (global $count (export "count") (mut i32) (i32.const 0))
    (func $observe (param externref) (result externref)
      global.get $count i32.const 1 i32.add global.set $count local.get 0)
    (func $select (export "select") (param i32 i32 externref externref) (result i32 i64 i32 externref)
      (local $seen externref)
      ;; Keep the first result below both block arguments. Test a fresh
      ;; reference once, then use that same local in the selected arm.
      i32.const 77 i64.const -4294967297 i32.const 13
      ${repeat(i => `
        local.get ${2 + i % 2} call $observe local.tee $seen ref.is_null
        if (param i64 i32) (result i64 i32)
          local.get ${i % 2} local.get ${i % 2} i32.mul i32.add
        else
          local.get $seen ref.as_non_null call $observe drop
          local.get ${1 - i % 2} i32.sub global.get $count i32.add
        end`)}
      local.get $seen)
    (func $blocks (export "blocks") (param i32 i64) (result i64)
      local.get 1
      ${repeat(() => `
        block $out (param i64) (result i64)
          block $inner (param i64) (result i64)
            i64.const 7 i64.sub local.get 0 br_table $inner $out
          end
          i64.const 11 i64.add
        end`)})
    (func $leave (export "leave") (param i32) (result i32) (local $n i32)
      block $done (result i32)
        ${repeat(() => `
          local.get $n i32.const 1 i32.add local.set $n
          local.get $n local.get 0 i32.eq if
            i32.const 100 local.get $n i32.add br $done
          else
            local.get $n i32.const 1 i32.add local.set $n
          end`)}
        local.get $n
      end)
    (func $raise (param i32) (result i32)
      ref.null extern call $observe drop
      local.get 0 i32.const 0 i32.lt_s if local.get 0 throw $fail end
      local.get 0)
    (func $caught (export "caught") (param i32) (result i32)
      block $caught (result i32)
        try_table (catch $fail $caught)
          i32.const 0
          ${repeat(() => `
            local.get 0 if (result i32)
              local.get 0 i32.const 5 i32.sub call $raise
            else i32.const 17 end i32.add`)}
          return
        end unreachable
      end i32.const 100 i32.add)
    (func $tail (export "tail") (param i32) (result i32)
      block $caught (result i32)
        try_table (catch $fail $caught)
          local.get 0 i32.eqz if i32.const 42 return end
          ${repeat(i => `
            local.get 0 i32.const ${i + 2} i32.rem_s i32.eqz if
              local.get 0 i32.const 1 i32.sub return_call $tail
            end`)}
          local.get 0 i32.const 0 i32.lt_s if local.get 0 return_call $raise end
          local.get 0 i32.const 1 i32.sub return_call $tail
        end unreachable
      end))`);
} else if (mode === 'verify-linked-structured') {
  for (const file of [pathname, optimizedPath]) {
    const {instance} = await WebAssembly.instantiate(await fs.readFile(file));
    const {select, blocks, leave, caught, tail, count, fail} = instance.exports;
    for (const args of [[-2, 5, null, {}], [7, 3, {}, null], [2, 8, {}, {}]]) {
      count.value = 0;
      let sum = 13, calls = 0;
      for (let i = 0; i < regionCount; i++) {
        calls++;
        if (args[2 + i % 2] === null) sum += args[i % 2] ** 2;
        else sum += ++calls - args[1 - i % 2];
      }
      const [prefix, wide, value, seen] = select(...args);
      assert.deepEqual([prefix, wide, value, count.value], [77, -4294967297n, sum, calls]);
      assert.equal(seen, args[2 + (regionCount - 1) % 2]);
    }
    for (const flag of [0, 1, -1]) {
      assert.equal(blocks(flag, -31n), -31n + BigInt(regionCount * (flag ? -7 : 4)));
    }
    assert.equal(leave(5), 105);
    assert.equal(leave(6), 2 * regionCount);
    count.value = 0;
    assert.equal(caught(0), regionCount * 17);
    assert.equal(caught(2), 97);
    assert.equal(count.value, 1);
    assert.equal(caught(8), regionCount * 3);
    assert.equal(count.value, regionCount + 1);
    assert.equal(tail(125000), 42);
    assert.throws(() => tail(-1), error =>
      error instanceof WebAssembly.Exception && error.is(fail) && error.getArg(fail, 0) === -1);
  }
} else if (mode === 'prepare-linked-call-chains') {
  const operands = 'local.get 0 call $next local.get 1';
  await fs.writeFile(pathname, `(module
    (tag $fail (param i32))
    (global $count (export "count") (mut i32) (i32.const 0))
    (func $next (param i32) (result i32 i32)
      global.get $count i32.const 1 i32.add global.set $count
      local.get 0 i32.const 0 i32.lt_s if local.get 0 throw $fail end
      local.get 0 local.get 0 i32.const 2 i32.add)
    (func $combine (param i32 i32 i32) (result i32)
      local.get 0 local.get 1 i32.sub local.get 2 i32.add)
    (func (export "nested") (param i32 i32) (result i32)
      ${(`${operands} call $combine drop\n`).repeat(suffixCallCount)}
      ${operands} return_call $combine)
    ;; NEXT can throw before the tail transfer leaves this handler.
    (func (export "caught") (param i32 i32) (result i32)
      block $caught (result i32)
        try_table (catch $fail $caught)
          ${operands} return_call $combine
        end unreachable
      end i32.const 100 i32.add))`);
} else if (mode === 'verify-linked-call-chains') {
  for (const file of [pathname, optimizedPath]) {
    const {instance} = await WebAssembly.instantiate(await fs.readFile(file));
    const {nested, caught, count} = instance.exports;
    assert.equal(nested(7, 17), 15);
    assert.equal(count.value, suffixCallCount + 1);
    assert.equal(caught(13, 9), 7);
    assert.equal(caught(-3, 5), 97);
    assert.equal(count.value, suffixCallCount + 3);
  }
} else if (mode === 'prepare-linked-call-suffixes') {
  const suffix = `global.get $counter i32.const 314 ref.i31
    ref.null eq extern.convert_any global.get $argument any.convert_extern ref.as_non_null`;
  await fs.writeFile(pathname, `(module
    (type $box (struct (field i32)))
    (global $counter (mut i32) (i32.const 0))
    (global $argument (export "argument") (mut externref) (ref.null extern))
    (tag $fail (export "fail") (param i32))
    (func $step (param i32) (result i32)
      global.get $counter i32.const 1 i32.add global.set $counter
      local.get 0 i32.const 1 i32.sub)
    ;; No constant suffix on its own. Alternate caller slots while keeping
    ;; the same argument types, including repeated reads and a mutable load.
    (func $mix (param i32 i32 i32 i32 i32) (result i32)
      local.get 0 local.get 1 i32.mul local.get 2 i32.add
      local.get 3 i32.sub local.get 4 i32.add)
    (func $mixed (export "mixed") (param i32 i32) (result i32)
      i32.const 1 global.set $counter
      ${Array.from({length: suffixCallCount}, (_, i) => `
        i32.const 1234 local.get ${i % 2} global.get $counter local.get ${1 - i % 2}
        local.get ${i % 2} call $mix global.set $counter`).join('\n')}
      i32.const 1234 local.get 1 global.get $counter local.get 0 local.get 1 return_call $mix)
    (func $loop (param (ref $box) i32 i32 (ref i31) externref (ref any)) (result i32 i32 externref)
      local.get 4 ref.is_null i32.eqz if unreachable end
      local.get 1 i32.const 0 i32.lt_s if local.get 2 throw $fail end
      local.get 1 i32.eqz if
        local.get 0 struct.get $box 0 local.get 2 local.get 3 i31.get_s i32.add
        local.get 5 extern.convert_any return
      end
      local.get 0 local.get 1 call $step ${suffix} return_call $loop)
    (func $normal (param (ref $box) i32) (result i32 i32 externref)
      ${(`local.get 0 local.get 1 ${suffix} call $loop drop drop drop\n`).repeat(suffixCallCount)}
      local.get 0 local.get 1 ${suffix} return_call $loop)
    (func (export "direct") (param i32 i32) (result i32 i32 externref)
      i32.const 17 global.set $counter
      local.get 0 struct.new $box local.get 1 ${suffix} return_call $loop)
    (func (export "normal") (param i32 i32) (result i32 i32 externref)
      i32.const 17 global.set $counter
      local.get 0 struct.new $box local.get 1 return_call $normal))`);
} else if (mode === 'verify-linked-call-suffixes') {
  for (const file of [pathname, optimizedPath]) {
    const {instance} = await WebAssembly.instantiate(await fs.readFile(file));
    const {normal, direct, fail, argument, mixed} = instance.exports;
    let expected = 1;
    for (let i = 0; i < suffixCallCount; i++) expected += i % 2 ? 1235 * 5 - 2 : 1235 * 2 - 5;
    assert.equal(mixed(2, 5), expected + 1235 * 5 - 2);
    // The suffix must trap before the callee can throw its exception.
    assert.throws(() => normal(9, -1), WebAssembly.RuntimeError);
    const reference = {};
    argument.value = reference;
    const [box, sum, returned] = normal(42, 3);
    assert.deepEqual([box, sum], [42, 17 + (1 + suffixCallCount) * 3 + 314]);
    assert.equal(returned, reference);
    assert.deepEqual(direct(71, 125000), [71, 17 + 125000 + 314, reference]);
    assert.throws(() => normal(9, -1), error =>
      error instanceof WebAssembly.Exception && error.is(fail) && error.getArg(fail, 0) === 17);
    assert.deepEqual(normal(2, 0), [2, 331, reference]);
  }
} else if (mode === 'prepare-linked-gc-conversions') {
  const conversions = [
    ['test', 'ref.test (ref $box)', 'i32'],
    ['testNull', 'ref.test (ref null $box)', 'i32'],
    ['cast', 'ref.cast (ref $box) extern.convert_any', 'externref'],
    ['castNull', 'ref.cast (ref null $box) extern.convert_any', 'externref'],
    ['small', 'ref.cast (ref i31) extern.convert_any', 'externref'],
  ];
  // Force a multi-byte signed heap type for $box.
  await fs.writeFile(pathname, `(module
    ${'(type (func))\n'.repeat(64)}
    (type $box (struct))
    (func (export "box") (result externref) struct.new $box extern.convert_any)
    (func (export "number") (result externref) i32.const 5 ref.i31 extern.convert_any)
    (func (export "classify") (param externref) (result i32 i32 i32 i32 i32 i32)
      (local $saved anyref)
      local.get 0 any.convert_extern local.tee $saved ref.test (ref $box)
      local.get $saved ref.test (ref null $box)
      local.get $saved ref.test (ref i31)
      ${'local.get $saved ref.test (ref $box)\n'.repeat(3)})
    ${conversions.map(([name, ops, type]) =>
      `(func (export "${name}") (param externref) (result ${Array(32).fill(type).join(' ')})
        ${('local.get 0 any.convert_extern ' + ops + '\n').repeat(32)})`).join('\n')})`);
} else if (mode === 'verify-linked-gc-conversions') {
  const original = await fs.readFile(pathname), compact = await fs.readFile(optimizedPath);
  assert.ok(compact.length < original.length, 'Sharing conversions must reduce the complete module.');
  for (const bytes of [original, compact]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
    const box = entries.box(), number = entries.number();
    for (const input of [null, {}, number, box]) {
      const expected = +(input === box);
      assert.deepEqual(entries.classify(input),
        [expected, +(input === box || input === null), +(input === number), expected, expected, expected]);
      assert.deepEqual(entries.test(input), Array(32).fill(+(input === box)));
      assert.deepEqual(entries.testNull(input), Array(32).fill(+(input === box || input === null)));
      for (const [cast, valid] of [[entries.cast, input === box],
                                  [entries.castNull, input === box || input === null],
                                  [entries.small, input === number]]) {
        if (valid) {
          for (const result of cast(input)) assert.equal(result, input);
        } else {
          assert.throws(() => cast(input), WebAssembly.RuntimeError);
        }
      }
    }
  }
} else if (mode === 'prepare-linked-gc-reads') {
  const cast = 'local.get 0 any.convert_extern ref.cast (ref $box)';
  const read = `${cast} struct.get_s $box 0`;
  const readers = [
    ['signed', 'any.convert_extern ref.cast (ref $box) struct.get_s $box 0'],
    ['unsigned', 'any.convert_extern ref.cast (ref null $box) struct.get_u $box 0'],
    ['inner', 'call $bridge ref.cast (ref $box) struct.get $box 1 struct.get $inner 0'],
    ['innerRef', 'call $bridge ref.cast (ref $box) struct.get $box 1 extern.convert_any', '(ref extern)'],
    ['reference', 'any.convert_extern ref.cast (ref $box) struct.get $box 2 extern.convert_any', 'externref'],
    ['length', 'any.convert_extern ref.cast (ref $array) array.len'],
    ['i31', 'any.convert_extern ref.cast (ref i31) i31.get_s'],
  ];
  await fs.writeFile(pathname, `(module
    (type $inner (struct (field i32)))
    (type $box (struct (field (mut i8)) (field (ref $inner)) (field (mut anyref))))
    (type $array (array (mut i64)))
    (func $bridge (param externref) (result anyref) local.get 0 any.convert_extern)
    (func (export "box") (param i32 i32) (result externref)
      local.get 0 local.get 1 struct.new $inner ref.null any struct.new $box extern.convert_any)
    (func (export "store") (param externref externref)
      local.get 0 call $bridge ref.cast (ref $box)
      local.get 1 any.convert_extern struct.set $box 2)
    (func (export "array") (param i32) (result externref)
      local.get 0 array.new_default $array extern.convert_any)
    (func (export "small") (param i32) (result externref)
      local.get 0 ref.i31 extern.convert_any)
    (func $write (export "write") (param externref i32)
      local.get 0 call $bridge ref.cast (ref $box)
      local.get 1 struct.set $box 0)
    (func (export "change") (param externref i32) (result i32 i32 i32)
      ${read}
      local.get 0 local.get 1 call $write
      ${read}
      ${cast} i32.const 77 struct.set $box 0
      ${read})
    (func (export "replace") (param externref externref) (result i32)
      (local $sum i32) (local $again i32)
      ${read} local.set $sum
      loop $next
        local.get $sum ${read} i32.add local.set $sum
        local.get 1 local.set 0
        local.get $again i32.eqz local.tee $again br_if $next
      end
      local.get $sum ${read} i32.add)
    (global $stage (export "stage") (mut i32) i32.const 0)
    (func (export "checked") (param anyref i32)
      i32.const 1 global.set $stage
      local.get 1 if
        local.get 0 ref.cast (ref $box) drop
      end
      local.get 0 ref.cast (ref null $box) drop
      i32.const 2 global.set $stage
      ${'local.get 0 ref.cast (ref $box) drop\n'.repeat(4)}
      i32.const 3 global.set $stage)
    (func (export "boxSmall") (param i32) (result ${Array(16).fill('(ref extern)').join(' ')})
      ${'local.get 0 ref.i31 extern.convert_any\n'.repeat(16)})
    ${readers.map(([name, ops, type = 'i32']) =>
      `(func (export "${name}") (param externref) (result ${Array(16).fill(type).join(' ')})
        ${('local.get 0 ' + ops + '\n').repeat(16)})`).join('\n')})`);
} else if (mode === 'verify-linked-gc-reads') {
  const original = await fs.readFile(pathname), compact = await fs.readFile(optimizedPath);
  assert.ok(compact.length < original.length, 'Sharing GC reads must reduce the complete module.');
  for (const bytes of [original, compact]) {
    const module = new WebAssembly.Module(bytes);
    assert.deepEqual(WebAssembly.Module.exports(module),
      WebAssembly.Module.exports(new WebAssembly.Module(original)));
    const entries = new WebAssembly.Instance(module).exports;
    const box = entries.box(-7, 43), array = entries.array(5), small = entries.small(-19);
    for (const [name, input, value] of [
      ['signed', box, -7], ['unsigned', box, 249], ['inner', box, 43],
      ['length', array, 5], ['i31', small, -19], ['reference', box, null],
    ]) {
      for (const bad of [null, {}, name === 'length' ? box : array]) {
        assert.throws(() => entries[name](bad), WebAssembly.RuntimeError, name);
      }
      assert.deepEqual(entries[name](input), Array(16).fill(value), name);
    }
    entries.write(box, 91);
    assert.deepEqual(entries.signed(box), Array(16).fill(91), 'Reads observe live fields.');
    assert.deepEqual(entries.change(box, -3), [91, -3, 77]);
    assert.equal(entries.replace(box, entries.box(5, 0)), 2 * (77 + 5));
    assert.throws(() => entries.replace(box, array), WebAssembly.RuntimeError);
    for (const [bad, early, stage] of [[null, 1, 1], [null, 0, 2], [array, 0, 1]]) {
      assert.throws(() => entries.checked(bad, early), WebAssembly.RuntimeError);
      assert.equal(entries.stage.value, stage);
      entries.checked(box, early);
      assert.equal(entries.stage.value, 3);
    }
    const [inner, ...others] = entries.innerRef(box);
    for (const result of others) assert.equal(result, inner);
    for (const value of [{}, array, small, null]) {
      entries.store(box, value);
      for (const result of entries.reference(box)) assert.equal(result, value);
    }
    for (const input of [-1073741824, 1073741823, 1073741824, -1, 0]) {
      assert.deepEqual(entries.boxSmall(input), Array(16).fill((input << 1) >> 1));
    }
  }
  console.log('Native module optimizer: shared GC reads preserve field types, signedness, traps, and live reads.');
} else if (mode === 'prepare-linked-ifs') {
  const surplus = (name, instructions) => `(func (export "${name}") (param i32) (result i32)
    i32.const 77
    block $join block $alternate
      ${instructions} local.get 0 br_if $alternate br $join
    end end return)`;
  await fs.writeFile(pathname, `(module
    (type $bytes (array (mut i8)))
    (type $refs (array (mut funcref)))
    (data $data "a")
    (elem $elements funcref (ref.null func))
    (tag $exception (param i32))
    (global $calls (export "calls") (mut i32) (i32.const 0))
    (func (export "oneArm") (param i32 i32 i32) (result i32)
      block $done (result i32)
        block $skip
          try_table (catch $exception $done) local.get 1 call $maybe end
          local.get 0 br_if $skip
          i32.const 0 call $maybe
          local.get 2 br_if $skip
          i32.const 17 return
        end i32.const 29
      end)
    ;; Replacing this block with IF could validate yet return the discarded 5.
    (func (export "oneArmSurplus") (param i32) (result i32)
      i32.const 77
      block i32.const 5 local.get 0 br_if 0 unreachable end return)
    (func (export "firstReference") (param externref externref) (result externref) (local externref)
      block $result (result externref)
        block
          local.get 0 local.tee 2 ref.is_null i32.eqz if local.get 2 br $result end
        end
        local.get 1
      end)
    (func (export "testReference") (param externref) (result i32)
      block $done
        local.get 0 ref.is_null i32.eqz if
          local.get 0 ref.is_null if unreachable end
          ;; This branch discards the extra reference.
          local.get 0 ref.is_null i32.eqz if local.get 0 br $done end
        end
        i32.const 11 return
      end
      i32.const 17)
    (func $maybe (param i32)
      global.get $calls i32.const 1 i32.add global.set $calls
      local.get 0 if i32.const 43 throw $exception end)
    ;; Evaluate the test before the shared effects. A transfer from the
    ;; prefix still lands in the enclosing handler and sees the local write.
    (func (export "prefix") (param i32 i32) (result i32)
      block $caught (result i32)
        try_table (catch $exception $caught)
          local.get 0 if (result i32)
            i32.const 5 local.set 0 local.get 1 call $maybe i32.const 11
          else
            i32.const 5 local.set 0 local.get 1 call $maybe i32.const 17
          end return
        end unreachable
      end local.get 0 i32.add)
    ;; The common SET consumes the IF parameter. Hoisting it would consume
    ;; the predicate instead, which has exactly the same Wasm type.
    (func (export "prefixInput") (param i32) (result i32)
      i32.const 7 local.get 0 if (param i32) (result i32)
        local.set 0 local.get 0 i32.const 1 i32.add
      else
        local.set 0 local.get 0 i32.const 2 i32.add
      end)
    (func (export "nested") (param i32 i32) (result i32 i32)
      block $done (result i32 i32)
        local.get 0 i32.eqz if (result i32 i32)
          i32.const 0 call $maybe
          local.get 1 i32.eqz if (result i32)
            i32.const 13 i32.const 17 br $done
          else i32.const 19 end
          i32.const 23
        else local.get 0 local.get 1 end
      end)
    (func (export "empty") (param i32 f64) (result i32)
      (local $mask i32)
      local.get 0 i32.eqz if else i32.const 1 local.set $mask end
      local.get 0 i32.const 0 i32.lt_s if else
        local.get $mask i32.const 2 i32.or local.set $mask
      end
      local.get 1 f64.const 0 f64.lt if else
        local.get $mask i32.const 4 i32.or local.set $mask
      end
      local.get 0 i32.eqz if local.get $mask i32.const 8 i32.or local.set $mask end
      local.get $mask)
    (func (export "pair") (param f64 f64 i32) (result i32 f64)
      block $handler (result i32)
        block $join (result i32 f64)
          block $alternate
            try_table (catch $exception $handler) local.get 2 call $maybe end
            local.get 0 local.get 1 f64.lt br_if $alternate
            i32.const 17 f64.const -0 br $join
          end i32.const 29 f64.const 0
        end return
      end f64.const 1)
    (func (export "catchJoin") (param i32) (result i32)
      block $join (result i32)
        block $alternate
          try_table (catch $exception $join) local.get 0 call $maybe end
          local.get 0 br_if $alternate i32.const 17 br $join
        end i32.const 29
      end)
    (func (export "joinTuple") (param i32 i32) (result i32 (ref i31) i64)
      i32.const 77
      block $outer (result (ref i31) i64)
        block $join (result (ref i31) i64)
          local.get 0 if
            local.get 1 if
              i32.const 3 ref.i31 i64.const -11
              local.get 1 i32.const 1 i32.sub br_table $join $outer
            end
            i32.const 7 ref.i31 i64.const -5 br $join
          end
          local.get 1 if i32.const 5 ref.i31 i64.const 19 br $join end
          i32.const 17 ref.i31 i64.const 13
        end
        i64.const 1 i64.add
      end)
    ;; The first handler needs the parent before the IF opens. The second
    ;; must still skip the addition after becoming part of the ELSE arm.
    (func (export "joinRetained") (param i32 i32 i32) (result i32)
      block $outer (result i32)
        block $join (result i32)
          try_table (catch $exception $join) local.get 0 call $maybe end
          local.get 1 if i32.const 11 br $join end
          try_table (catch $exception $outer) local.get 2 call $maybe end
          i32.const 17
        end
        i32.const 1 i32.add
      end)
    (func (export "joinGuard") (param i32 i32) (result i32 i32 i32 i32 i32) (local $n i32)
      block $join (result i32)
        local.get 0 if $skip local.get 1 br_if $skip i32.const 7 br $join end
        i32.const 11
      end
      block $join (result i32)
        local.get 0 if nop else i32.const 13 br $join end
        i32.const 17
      end
      block $join (result i32)
        i32.const 19 local.get 0 if i32.const 23 br $join end
      end
      block $join (result i32)
        local.get 0 if i32.const 29 i32.const 31 br $join end
        i32.const 37
      end
      loop $again
        local.get $n i32.const 1 i32.add local.set $n
        local.get 1 if i32.const 0 local.set 1 br $again end
      end local.get $n)
    (func (export "falseSurplus") (param i32) (result i32)
      i32.const 100
      block $join (result i32)
        block $alternate local.get 0 br_if $alternate i32.const 5 i32.const 7 br $join end
        i32.const 11
      end i32.add)
    ${surplus('data', 'i32.const 5 i32.const 1 array.new_default $bytes i32.const 0 i32.const 0 i32.const 1 array.init_data $bytes $data')}
    ${surplus('element', 'i32.const 5 i32.const 1 array.new_default $refs i32.const 0 i32.const 0 i32.const 1 array.init_elem $refs $elements')}
    ${surplus('simd', 'v128.const i32x4 5 0 0 0 i32x4.extract_lane 0')})`);
} else if (mode === 'verify-linked-ifs') {
  for (const file of [pathname, optimizedPath]) {
    const {instance: {exports: entries}} = await WebAssembly.instantiate(await fs.readFile(file));
    for (const value of [null, 0, false, undefined, {}]) {
      const fallback = {};
      assert.equal(entries.firstReference(value, fallback), value === null ? fallback : value);
      assert.equal(entries.testReference(value), value === null ? 11 : 17);
    }
    for (const [left, right] of [[NaN, 1], [1, NaN], [0, -0], [-Infinity, Infinity]]) {
      assert.deepEqual(entries.pair(left, right, 0), left < right ? [29, 0] : [17, -0]);
      assert.deepEqual(entries.pair(left, right, 1), [43, 1]);
    }
    assert.deepEqual(entries.joinTuple(0, 0), [77, 17, 14n]);
    assert.deepEqual(entries.joinTuple(0, 1), [77, 5, 20n]);
    assert.deepEqual(entries.joinTuple(1, 0), [77, 7, -4n]);
    assert.deepEqual(entries.joinTuple(1, 1), [77, 3, -10n]);
    assert.deepEqual(entries.joinTuple(1, 2), [77, 3, -11n]);
    assert.equal(entries.joinRetained(1, 1, 1), 44);
    assert.equal(entries.joinRetained(0, 1, 1), 12);
    assert.equal(entries.joinRetained(0, 0, 1), 43);
    assert.equal(entries.joinRetained(0, 0, 0), 18);
    const before = entries.calls.value;
    for (const test of [0, 1, -3]) {
      assert.equal(entries.catchJoin(test), test ? 43 : 17);
      assert.equal(entries.falseSurplus(test), test ? 111 : 107);
      for (const entry of [entries.data, entries.element, entries.simd]) assert.equal(entry(test), 77);
    }
    assert.equal(entries.calls.value - before, 3);
    for (const test of [0, 1, -3]) {
      const count = entries.calls.value;
      assert.equal(entries.prefix(test, 0), test ? 11 : 17);
      assert.equal(entries.prefix(test, 1), 48);
      assert.equal(entries.calls.value - count, 2);
      assert.equal(entries.prefixInput(test), test ? 8 : 9);
      if (test) assert.equal(entries.oneArmSurplus(test), 77);
      else assert.throws(() => entries.oneArmSurplus(test), WebAssembly.RuntimeError);
      for (const other of [0, -2]) {
        assert.deepEqual(entries.joinGuard(test, other),
          [test && !other ? 7 : 11, test ? 17 : 13, test ? 23 : 19, test ? 31 : 37, other ? 2 : 1]);
        const calls = entries.calls.value;
        assert.deepEqual(entries.nested(test, other), test ? [test, other] : other ? [19, 23] : [13, 17]);
        assert.equal(entries.calls.value - calls, test ? 0 : 1);
        const start = entries.calls.value;
        assert.equal(entries.oneArm(test, 0, other), test || other ? 29 : 17);
        assert.equal(entries.calls.value - start, test ? 1 : 2);
        assert.equal(entries.oneArm(test, 1, other), 43);
        assert.equal(entries.calls.value - start, test ? 2 : 3);
      }
      for (const value of [-1, 0, NaN]) {
        assert.equal(entries.empty(test, value), (test ? 1 : 8) | (test < 0 ? 0 : 2) | (value < 0 ? 0 : 4));
      }
    }
  }
} else if (mode === 'prepare-linked-control' || mode === 'prepare-rejected-control') {
  await fs.writeFile(pathname, mode === 'prepare-linked-control' ? linkedControlFixture : rejectedControlFixture);
} else if (mode === 'verify-linked-control' || mode === 'verify-rejected-control') {
  const original = await fs.readFile(pathname), compact = await fs.readFile(optimizedPath);
  assert.ok(compact.length < original.length, 'Admitted control-flow rewrites must reduce the complete module.');
  for (const bytes of [original, compact]) {
    const entries = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
    if (mode === 'verify-rejected-control') {
      assert.equal(entries.discardAtBranch(), 1);
      assert.equal(entries.discardAtReturn(), 3);
      assert.equal(entries.discardAtInversion(0), 17);
      assert.equal(entries.discardAtInversion(-1), 18);
      assert.equal(entries.widenAtInversion(0), 0);
      assert.equal(entries.widenAtInversion(1), 1);
      assert.deepEqual(entries.mixed(1), [3, 5n]);
      assert.deepEqual(entries.mixed(0), [6, 7n]);
      assert.equal(entries.backedge(3), 0);
      assert.equal(entries.nested(), 19);
    } else {
      assert.equal(entries.invert(0), 61);
      assert.equal(entries.invert(9), 81);
      assert.equal(entries.effects.value, 2);
      assert.equal(entries.terminal(0), 17);
      assert.equal(entries.terminal(-3), 17);
      assert.deepEqual(entries.pair(14, 25n, 0), [14, 29n]);
      assert.deepEqual(entries.pair(-2, 3n, 7), [-2, 7n]);
      assert.equal(entries.table(0), 29);
      assert.equal(entries.table(1), 19);
      assert.equal(entries.implicit(), 59);
      assert.equal(entries.loop(7), 10);
      assert.deepEqual([0, 1, 2, 3, 4, 5, 6].map(entries.fold), [1, 2, 3, 92, 92, 91, 75]);
      assert.equal(entries.effects.value, 13);
      assert.equal(entries.surplus(0), 29);
      assert.equal(entries.surplus(1), 34);
      assert.equal(entries.differentEffects(0), 0);
      assert.equal(entries.effects.value, 15);
      assert.equal(entries.differentEffects(1), 1);
      assert.equal(entries.effects.value, 16);
      assert.equal(entries.differentTargets(0), 35);
      assert.equal(entries.differentTargets(1), 32);
      assert.equal(entries.loopTrap(4, 2), 0);
      assert.throws(() => entries.loopTrap(2, 0), WebAssembly.RuntimeError);
      assert.equal(entries.handler(0), 81);
      assert.equal(entries.handler(-2), 73);
      const subject = { subject: true };
      assert.equal(entries.nullBranch(null), 3);
      assert.equal(entries.nullBranch(subject), 5);
      assert.equal(entries.nonNullBranch(null), null);
      assert.equal(entries.nonNullBranch(subject), subject);
      assert.equal(entries.castBranch(0), 61);
      assert.equal(entries.castBranch(1), 46);
      assert.equal(entries.castFailBranch(0), 1);
      assert.equal(entries.castFailBranch(1), 0);
      assert.equal(entries.sharedExit(0), 42);
      assert.equal(entries.sharedExit(1), 42);
      assert.equal(entries.sharedExit(2), 41);
      assert.equal(entries.effects.value, 1);
      assert.deepEqual(entries.typedLoop(3, 5n), [3, 11n]);
      assert.equal(entries.fallback(1, 1, subject), 30);
      assert.equal(entries.effects.value, 1);
      assert.equal(entries.fallback(0, 1, subject), 40);
      assert.equal(entries.fallback(0, 0, null), 40);
      assert.equal(entries.fallback(0, 0, subject), 31);
      assert.equal(entries.effects.value, 4);
      assert.equal(entries.targetedFallback(1, 1, subject), 50);
      assert.equal(entries.targetedFallback(0, 0, subject), 50);
      assert.equal(entries.targetedFallback(0, 1, subject), 51);
      assert.equal(entries.mirror(0, 1, subject), 60);
      assert.equal(entries.effects.value, 4);
      assert.equal(entries.mirror(-2, 8, subject), 70);
      assert.equal(entries.mirror(1, -1, null), 70);
      assert.equal(entries.mirror(1, 7, subject), 61);
      assert.equal(entries.effects.value, 7);
    }
  }
  console.log('Native module optimizer: linked control-flow compaction preserves values, effects, and branch targets.');
} else if (mode === 'verify-helper-layout') {
  const original = new WebAssembly.Module(await fs.readFile(pathname));
  const expected = WebAssembly.Module.exports(original);
  for (const file of [pathname, optimizedPath, sharedPath]) {
    const module = file === pathname ? original : new WebAssembly.Module(await fs.readFile(file));
    assert.deepEqual(WebAssembly.Module.exports(module), expected);
    const entries = new WebAssembly.Instance(module).exports;
    for (const input of [-7, 0, 19, 2147483647]) {
      assert.equal(entries.call(input), (input + 11 + 3 + 17) | 0);
      assert.equal(entries.tail(input), (input + 3) | 0);
    }
    assert.equal(entries.implicit.get(0)(), undefined);
    assert.equal(entries.table.get(0)(), 77);
    assert.equal(entries.table.get(1), entries.call);
    assert.equal(entries.table.get(2), entries.tail);
    assert.equal(entries.held.value(), 88);
    assert.equal(entries.reference(), entries.taken);
    assert.equal(entries.taken(), 99);
    assert.equal(entries.coldAlias, entries.cold);
    assert.equal(entries.cold(), 17);
    assert.equal(entries.minimum.value, -(1n << 63n));
    assert.equal(entries.minimumAlias.value, entries.minimum.value);
    const subject = { subject: true }, other = { other: true };
    const [taken, absent] = entries.nullGet(null);
    assert.equal(taken, 37);
    assert.equal(absent, null);
    const [fallthrough, kept] = entries.nullGet(subject);
    assert.equal(fallthrough, 41);
    assert.equal(kept, subject);
    const [teeTaken, teeAbsent, cleared] = entries.nullTee(null, other);
    assert.equal(teeTaken, 46);
    assert.equal(teeAbsent, null);
    assert.equal(cleared, null);
    const [teeFallthrough, teeKept, assigned] = entries.nullTee(subject, other);
    assert.equal(teeFallthrough, 50);
    assert.equal(teeKept, subject);
    assert.equal(assigned, subject);
    const [differentTaken, differentAbsent] = entries.nullDifferent(null, other);
    assert.equal(differentTaken, 51);
    assert.equal(differentAbsent, null);
    const [differentFallthrough, selected] = entries.nullDifferent(subject, other);
    assert.equal(differentFallthrough, 53);
    assert.equal(selected, other);
  }
  console.log('Native module optimizer: compact helper indices and null branches preserve calls, references, and label values.');
} else if (mode === 'verify-outlining' || mode === 'verify-outlining-loops') {
  const original = await fs.readFile(pathname), plain = await fs.readFile(optimizedPath);
  const shared = await fs.readFile(sharedPath), count = Number(operandCount);
  const loops = mode === 'verify-outlining-loops';
  for (const bytes of [original, plain, shared]) (loops ? checkOutliningLoops : checkOutlining)(bytes, count);
  assert.ok(plain.length < original.length, 'Local simplification must shorten the repeated fold.');
  assert.ok(shared.length < plain.length, 'Sharing must reduce the complete module after local simplification.');
  console.log(`Native module optimizer: ${count}-operand ${loops ? 'loop ' : ''}folds share after simplification; values, callbacks, reentry and recovery pass.`);
} else throw new Error('Expected a native linker or optimizer preparation/verification mode.');
