import { needsAccountName } from './AccountNamePrompt';

describe('needsAccountName', () => {
  it('asks fans and customers still named with the placeholder', () => {
    expect(needsAccountName('Cuenta TDF', ['fan'])).toBe(true);
    expect(needsAccountName('  Cuenta TDF ', ['Customer'])).toBe(true);
  });

  it('does not ask people who already chose a name', () => {
    expect(needsAccountName('María José', ['fan'])).toBe(false);
    expect(needsAccountName('Cuenta TDF Sessions', ['fan'])).toBe(false);
  });

  it('does not ask accounts that cannot save a fan profile', () => {
    expect(needsAccountName('Cuenta TDF', ['admin'])).toBe(false);
    expect(needsAccountName('Cuenta TDF', [])).toBe(false);
  });
});
