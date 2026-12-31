const assert = require('node:assert/strict');
const fs = require('node:fs');
const test = require('node:test');
const vm = require('node:vm');

test('the generator parses padded backlog IDs explicitly in base 10', () => {
  const source = fs.readFileSync(require.resolve('./generate-ideas'), 'utf8');
  let appended = '';
  const backlog = {
    existsSync: () => true,
    readFileSync: () => '### IDEA-009: Latest\n### IDEA-002: Earlier',
    appendFileSync: (_, section) => { appended += section; },
  };

  vm.runInNewContext(source, {
    __dirname,
    require: name => name === 'fs' ? backlog : require(name),
    parseInt(value, radix) {
      assert.equal(radix, 10);
      return Number.parseInt(value, radix);
    },
  });
  assert.equal(appended.match(/### IDEA-(\d+):/)?.[1], '010');
});
