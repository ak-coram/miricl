import assert from 'node:assert/strict';

export function checkFixedRankLayouts(vm, value, clone, backingSlot, reject) {
  const width = value('array-dimension-limit');
  const limit = Number(vm.javascript.integer(width));
  const short = value("(make-array 1 :element-type '(unsigned-byte 14) :initial-element 13)");
  for (const rank of [2, 3]) {
    const shape = rank === 2 ? '2 3' : '2 3 4';
    const array = value(`(make-array '(${shape}) :element-type '(unsigned-byte 14) :initial-element 19)`);
    const subscripts = Array(rank).fill('0').join(' ');
    const reader = value(`(compile-native '(lambda (a) (aref a ${subscripts})))`);
    const writer = value(`(compile-native '(lambda (a) (setf (aref a ${subscripts}) 1)))`);
    const bounds = value(`(compile-native '(lambda (a) (array-in-bounds-p a ${subscripts})))`);
    const call = (fn, a) => vm.vm['native-call1'](fn, a);
    const incomplete = clone(array, fields => {fields[backingSlot] = short;});
    reject(() => call(reader, incomplete));
    reject(() => call(writer, incomplete));
    assert.equal(vm.javascript.integer(call(reader, array)), 19n);
    assert.equal(vm.javascript.integer(vm.vm['native-aref-i31-index'](short, 0)), 13n);

    // A forged zero-sized shape can wrap to zero if three valid dimensions
    // are multiplied at machine width. Requesting the first cell must fail.
    const overflowing = rank === 2 ? [1 << 20, 1 << 20] : [1 << 22, 1 << 22, 1 << 20];
    const type = vm.vm['core-object-type'](array);
    const read = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
    const dimensions = vm.vm[read](array)[7];
    const dimensionType = vm.vm['core-object-type'](dimensions);
    const setDimension = vm.vm[`core-set:${dimensionType}`];
    for (const bad of [overflowing, [limit, ...Array(rank - 1).fill(0)]]) {
      const newShape = vm.vm[`core-new:${dimensionType}`](rank);
      bad.forEach((extent, axis) => setDimension(newShape, axis, extent));
      const malformed = clone(array, fields => {fields[7] = newShape;});
      for (const access of [reader, writer, bounds]) reject(() => call(access, malformed));
      assert.equal(vm.javascript.integer(call(reader, array)), 19n);
    }

    // A valid cons delivers its private CAR to the compiled application.
    // Even an earlier out-of-range integer cannot hide this invalid operand.
    const prefix = rank === 2 ? '-1' : '-1 0';
    const predicate = value(`(compile-native '(lambda (a cell)
      (array-in-bounds-p a ${prefix} (car cell))))`);
    const badCell = vm.vm['native-cons'](dimensions, null);
    reject(() => vm.vm['native-call2'](predicate, array, badCell));
    assert.equal(vm.vm['native-call2'](predicate, array, vm.vm['native-cons'](value('0'), null)), null);
  }
}
