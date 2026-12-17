// The editor may list this installed package without executing this file.
require('node:fs').writeFileSync(__dirname + '/initialized', '');
module.exports = value => value + 1;
module.exports.count = 20;
module.exports.reads = 0;
Object.defineProperty(module.exports, 'double', {
  enumerable: true,
  get() { this.reads++; return 2 * this.count; },
});
