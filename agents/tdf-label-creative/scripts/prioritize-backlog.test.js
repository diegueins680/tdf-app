const assert = require('node:assert/strict');
const fs = require('node:fs');
const test = require('node:test');
const vm = require('node:vm');

test('ICE factors use explicit base 10 and their product is the displayed score', () => {
  const backlog = '### IDEA-001: Example\n- **ICE Score:** Impact 08 / Confidence 09 / Ease 010';
  const script = fs.readFileSync(require.resolve('./prioritize-backlog'), 'utf8');
  let output = '';
  vm.runInNewContext(script, {
    __dirname,
    require: name => name === 'fs' ? { existsSync: () => true, readFileSync: () => backlog } : require(name),
    console: { log: line => { output += line + '\n'; } },
    parseInt(value, radix) {
      assert.equal(radix, 10);
      return Number.parseInt(value, radix);
    },
  });
  assert.match(output, /ICE: 8 × 9 × 10 = 720/);
});
