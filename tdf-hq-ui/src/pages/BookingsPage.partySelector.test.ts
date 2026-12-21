import { readFileSync } from 'node:fs';

describe('BookingsPage party relationships', () => {
  const source = readFileSync(new URL('./BookingsPage.tsx', import.meta.url), 'utf8');

  it('uses the server-backed selector instead of downloading the Party directory', () => {
    expect(source).toContain('<PartySelector');
    expect(source).not.toMatch(/Parties\.list\s*\(/);
    expect(source).not.toMatch(/displayName\.toLowerCase\(\).*partyId/s);
  });

  it('persists only canonical Party IDs from selected options', () => {
    expect(source).toContain('setCustomerPartyId(party?.partyId ?? null)');
    expect(source).toContain('setEngineerPartyId(party?.partyId ?? null)');
    expect(source).toContain('El texto escrito no se guarda como cliente.');
  });

  it('uses the server-enforced engineer eligibility context', () => {
    expect(source).toContain("context: 'booking_engineer', kind: 'person'");
  });

  it('restores the canonical Trial Lessons student from booking prefill', () => {
    expect(source).toContain('setCustomerPartyId(parsed.customer.partyId)');
    expect(source).toContain("secondaryLabel: 'Alumno de Trial Lessons'");
  });
});

describe('BookingsPage edit dialog honesty', () => {
  const source = readFileSync(new URL('./BookingsPage.tsx', import.meta.url), 'utf8');

  it('locks client and rooms while editing because the update request cannot carry them', () => {
    expect(source).toContain("disabled: mode === 'edit'");
    expect(source).toContain("disabled={mode === 'edit'}");
    expect(source).toContain('Para cambiar cliente o salas, crea una sesión nueva o duplica esta.');
    const updateBody = source.slice(source.indexOf('ubTitle: title.trim()'), source.indexOf('ubEngineerName: engineerName.trim() || null'));
    expect(updateBody).not.toMatch(/PartyId: customerPartyId|ResourceIds/);
  });

  it('announces a drag or resize and offers to undo it', () => {
    expect(source).toContain('message: `Sesión movida a ${movedTo}`');
    expect(source).toContain('onClick={undoMove}');
    expect(source).toContain('Deshacer');
  });

  it('keeps the duplicate step explicit and shows its error inside the duplicate dialog', () => {
    expect(source).toContain('{duplicateError && <Alert severity="error">{duplicateError}</Alert>}');
    expect(source).not.toContain("setFormError('Elige una fecha/hora válida para duplicar.')");
    expect(source).toMatch(/onClick=\{confirmDuplicate\}>\s*Continuar/);
  });

  it('guards the session form against accidental dismissal', () => {
    expect(source).toContain('onClose={bookingDialogGuard.handleDialogClose}');
    expect(source).toContain('{bookingDialogGuard.discardDialog}');
  });
});
