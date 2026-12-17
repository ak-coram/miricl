// The two namespaces share a mutable binding within one ESM graph.
let reading = () => 0;
const clock = {
  default: 'initial',
  value: undefined,
  // Bundlers forward live exports through namespace accessors.
  reads: 0,
  get reading() { ++this.reads; return reading; },
  tick(callback) {
    const next = reading() + 1;
    reading = () => next;
    clock.value = next;
    return callback(next);
  },
  detached() { return this === undefined; },
  Position: class { constructor(value) { this.value = value; } },
};
const observer = {clock, current: () => reading()};
await Promise.resolve();
export default [clock, observer];
