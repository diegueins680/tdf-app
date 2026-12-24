import { describe, expect, it } from '@jest/globals';
import type { ManagedDirectoryProfile } from '../api/directory';
import {
  isAgeAssuranceRefusal, presetProfileKind, profileCompletenessScore, profileKindChangeAllowed, profileKindLabel,
  profilePublishErrorMessage, profilePublishGaps, profileSaveErrorMessage,
} from './directoryProfileHelp';

// A brand as the create form leaves it: a city, on-site work and a short bio.
const brand = (overrides: Partial<ManagedDirectoryProfile> = {}) => ({
  kind: 'brand', bio: 'Ropa hecha a mano', experienceSummary: null, portfolio: [], professionIds: [], serviceOfferingIds: [],
  serviceAreas: [{ countryId: 'ec', cityId: 'quito' }], onsite: true, remote: false, availableToTravel: false,
  instrumentIds: [], genreIds: [], languages: [], links: [], equipmentSummary: null, moderationStatus: 'allowed',
  ...overrides,
}) as ManagedDirectoryProfile;

const refusal = (status: number, message: string) => Object.assign(new Error(message), { status });
const incomplete = refusal(409, 'profile does not meet the declared publication completeness, location, or moderation preconditions');
const underage = refusal(403, 'age assurance or approved guardian consent is required');

describe('directory profile publication help', () => {
  it('scores a profile as the server does', () => {
    expect(profileCompletenessScore(brand())).toBe(0.45);
    expect(profileCompletenessScore(brand({ bio: 'x'.repeat(40) }))).toBe(0.6);
    expect(profileCompletenessScore(brand({ experienceSummary: 'Diez años cosiendo ropa' }))).toBe(0.55);
    expect(profileCompletenessScore(brand({ professionIds: ['p'], genreIds: ['g'], links: [{ label: 'IG', url: 'https://example.org' }], bio: 'x'.repeat(40), portfolio: [{ itemType: 'other', title: 't', url: '/x' }] }))).toBe(1);
  });

  it('names what a brand with a short description still has to add', () => {
    expect(profilePublishGaps(brand())).toEqual([
      'escribe una biografía de al menos 40 caracteres (ahora tiene 17)',
      'cuenta tu experiencia en un par de frases o agrega un enlace al portafolio',
      'elige una profesión o un servicio',
    ]);
    expect(profilePublishGaps(brand({ bio: 'x'.repeat(40) }))).toEqual([]);
    const message = profilePublishErrorMessage(incomplete, brand());
    expect(message).toContain('biografía de al menos 40 caracteres (ahora tiene 17)');
    expect(message).toContain('Toca «Editar»');
    expect(message).not.toMatch(/completeness|preconditions/);
  });

  it('asks for a city or explains a moderation hold instead of guessing', () => {
    expect(profilePublishErrorMessage(incomplete, brand({ serviceAreas: [] }))).toContain('elige al menos una ciudad');
    expect(profilePublishErrorMessage(incomplete, brand({ moderationStatus: 'under_review' }))).toContain('TDF está revisando este perfil');
    expect(profilePublishErrorMessage(incomplete, brand({ bio: 'x'.repeat(60) }))).toContain('guarda los datos otra vez');
  });

  it('tells an account without the adult declaration to confirm it first', () => {
    expect(isAgeAssuranceRefusal(underage)).toBe(true);
    expect(isAgeAssuranceRefusal(incomplete)).toBe(false);
    expect(profilePublishErrorMessage(underage, brand())).toBe('Para publicar, confirma primero que eres mayor de edad.');
  });

  it('never shows raw server text for other refusals', () => {
    expect(profilePublishErrorMessage(refusal(409, 'undeclared profile transition'), brand())).toBe('Este cambio choca con otro más reciente. Actualiza la página e inténtalo de nuevo.');
    expect(profilePublishErrorMessage(refusal(500, 'boom'), brand())).toBe('Tuvimos un problema. Inténtalo de nuevo en unos minutos.');
  });
});

describe('directory profile type', () => {
  it('reads the type a link asks for and ignores anything the form does not offer', () => {
    expect(presetProfileKind(new URLSearchParams('tipo=brand'))).toBe('brand');
    expect(presetProfileKind(new URLSearchParams('tipo=BAND'))).toBe('band');
    expect(presetProfileKind(new URLSearchParams('tipo=admin'))).toBeNull();
    expect(presetProfileKind(new URLSearchParams(''))).toBeNull();
  });

  it('names each type in Spanish', () => {
    expect(profileKindLabel('brand')).toBe('Marca');
    expect(profileKindLabel('person')).toBe('Persona');
    expect(profileKindLabel('something-new')).toBe('Perfil');
  });

  it('knows a saved person profile cannot become a brand and says so', () => {
    expect(profileKindChangeAllowed('person', 'brand')).toBe(false);
    expect(profileKindChangeAllowed('person', 'artist')).toBe(true);
    expect(profileKindChangeAllowed('band', 'brand')).toBe(true);
    const message = profileSaveErrorMessage(refusal(409, 'changing between a personal and organizational subject requires an audited reconciliation'));
    expect(message).toContain('no se puede convertir en marca');
    expect(message).not.toContain('choca con otro');
  });
});
