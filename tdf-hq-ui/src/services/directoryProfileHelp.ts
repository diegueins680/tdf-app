import type { ManagedDirectoryProfile } from '../api/directory';
import { friendlyErrorMessage, rawErrorMessage } from '../api/errorMessage';

// MKT-BRAND-TOUR-001: what a profile holder reads when the directory refuses
// to publish or to change a profile. The server answers in English for staff;
// these helpers say in Spanish what is missing and what to do next.

type ProfileKind = ManagedDirectoryProfile['kind'];

/**
 * The profile types the form offers, each with the name it shows, in the
 * form's order. The directory (`directory_profile.profile_kind`) is the
 * authority for the codes; this is only how they are worded.
 */
export const PROFILE_KIND_CHOICES: readonly (readonly [kind: ProfileKind, label: string])[] = [['person','Persona'],['artist','Artista'],['band','Banda'],['project','Proyecto'],['organization','Organización'],['company','Empresa'],['venue','Venue'],['studio','Estudio'],['agency','Agencia'],['label','Sello'],['distributor','Distribuidora'],['school','Escuela'],['brand','Marca']];

const UNKNOWN_PROFILE_KIND_LABEL = 'Perfil';

/** The profile type as the form names it. */
export function profileKindLabel(kind: string): string {
  return PROFILE_KIND_CHOICES.find(([value]) => value === kind)?.[1] ?? UNKNOWN_PROFILE_KIND_LABEL;
}

/**
 * A profile stands for a person (person, artist) or for an organisation (every
 * other type). The server refuses to move a saved profile across that line.
 */
export const isPersonalProfileKind = (kind: string): boolean => kind === 'person' || kind === 'artist';

/** Whether a saved profile of type `from` may be changed to type `to`. */
export const profileKindChangeAllowed = (from: string, to: string): boolean =>
  isPersonalProfileKind(from) === isPersonalProfileKind(to);

export const PROFILE_KIND_LOCKED_HELP = 'Un perfil de persona o artista no se puede convertir en marca, banda u organización, ni al revés. Si necesitas otro tipo, crea un perfil nuevo.';

/** The link parameter that asks the create form to open with a type chosen. */
export const PROFILE_KIND_PARAM = 'tipo';

/**
 * The profile type a link asks for (`?tipo=brand`), or null when the link
 * names none or one the form does not offer.
 */
export function presetProfileKind(params: URLSearchParams): ProfileKind | null {
  const requested = params.get(PROFILE_KIND_PARAM)?.trim().toLowerCase() ?? '';
  return PROFILE_KIND_CHOICES.find(([value]) => value === requested)?.[0] ?? null;
}

/** The server publishes a profile from this score upwards. */
export const PUBLISH_MIN_SCORE = 0.5;
export const PUBLISH_MIN_BIO_LENGTH = 40;
const MIN_EXPERIENCE_LENGTH = 20;

type PublishFacts = Pick<ManagedDirectoryProfile,
  'bio' | 'experienceSummary' | 'portfolio' | 'professionIds' | 'serviceOfferingIds' | 'serviceAreas'
  | 'onsite' | 'remote' | 'availableToTravel' | 'instrumentIds' | 'genreIds' | 'languages' | 'links'
  | 'equipmentSummary' | 'moderationStatus'>;

const trimmedLength = (value: string | null | undefined) => (value ?? '').trim().length;

/**
 * The completeness score as the server computes it when a profile is saved
 * (`completeness_score` in the directory): a base of 0.20 plus a part for each
 * kind of information present.
 */
export function profileCompletenessScore(profile: PublishFacts): number {
  const hundredths = 20
    + (trimmedLength(profile.bio) >= PUBLISH_MIN_BIO_LENGTH ? 15 : 0)
    + (trimmedLength(profile.experienceSummary) >= MIN_EXPERIENCE_LENGTH || profile.portfolio.length > 0 ? 10 : 0)
    + (profile.professionIds.length > 0 || profile.serviceOfferingIds.length > 0 ? 20 : 0)
    + (profile.serviceAreas.length > 0 || profile.remote ? 15 : 0)
    + (profile.onsite || profile.remote || profile.availableToTravel ? 10 : 0)
    + (profile.instrumentIds.length > 0 || profile.genreIds.length > 0 ? 5 : 0)
    + (profile.languages.length > 0 || profile.links.length > 0 || profile.equipmentSummary != null ? 5 : 0);
  return Math.min(100, hundredths) / 100;
}

/**
 * What the holder can add so the score reaches the publication minimum, most
 * useful first; any one of them is enough for a profile that already has a
 * city and a way of working. Empty when the profile already has enough.
 */
export function profilePublishGaps(profile: PublishFacts): string[] {
  const gaps: string[] = [];
  if (profileCompletenessScore(profile) >= PUBLISH_MIN_SCORE) return gaps;
  const bioLength = trimmedLength(profile.bio);
  if (bioLength < PUBLISH_MIN_BIO_LENGTH) {
    gaps.push(`escribe una biografía de al menos ${PUBLISH_MIN_BIO_LENGTH} caracteres (ahora tiene ${bioLength})`);
  }
  if (trimmedLength(profile.experienceSummary) < MIN_EXPERIENCE_LENGTH && profile.portfolio.length === 0) {
    gaps.push('cuenta tu experiencia en un par de frases o agrega un enlace al portafolio');
  }
  if (profile.professionIds.length === 0 && profile.serviceOfferingIds.length === 0) {
    gaps.push('elige una profesión o un servicio');
  }
  return gaps;
}

export const isAgeAssuranceRefusal = (error: unknown): boolean =>
  /age assurance|guardian consent/i.test(rawErrorMessage(error));

const readStatus = (error: unknown): number | null => {
  const status = (error as { status?: unknown } | null)?.status;
  return typeof status === 'number' ? status : null;
};

/** One Spanish sentence for a refused "Publicar", naming what is missing. */
export function profilePublishErrorMessage(error: unknown, profile: PublishFacts): string {
  if (isAgeAssuranceRefusal(error)) {
    return 'Para publicar, confirma primero que eres mayor de edad.';
  }
  if (readStatus(error) === 409 && /completeness|moderation/i.test(rawErrorMessage(error))) {
    if (profile.moderationStatus !== 'allowed') {
      return 'TDF está revisando este perfil y todavía no se puede publicar. Escríbenos si necesitas ayuda.';
    }
    if (profile.serviceAreas.length === 0 && !profile.remote) {
      return 'Todavía no se puede publicar: falta la ciudad. Toca «Editar» y elige al menos una ciudad.';
    }
    const gaps = profilePublishGaps(profile);
    if (gaps.length === 1) return `Todavía no se puede publicar: falta un poco de información. Toca «Editar» y ${gaps[0]}.`;
    if (gaps.length > 1) {
      return `Todavía no se puede publicar: falta un poco de información. Toca «Editar» y completa al menos una de estas cosas: ${gaps.join('; ')}.`;
    }
    return 'Todavía no se puede publicar este perfil. Toca «Editar», guarda los datos otra vez y vuelve a intentarlo.';
  }
  return friendlyErrorMessage(error, 'No pudimos publicar el perfil. Inténtalo de nuevo.');
}

/** One Spanish sentence for a refused save of the profile form. */
export function profileSaveErrorMessage(error: unknown): string {
  if (/personal and organizational subject/i.test(rawErrorMessage(error))) {
    return `${PROFILE_KIND_LOCKED_HELP} Deja el tipo como estaba para guardar.`;
  }
  return friendlyErrorMessage(error);
}
